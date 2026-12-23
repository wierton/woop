package woop.core

import chisel3._
import chisel3.util._
import woop.configs.conf

object CacheLine {
  def word(line: UInt, addr: UInt): UInt =
    line.asTypeOf(Vec(4, UInt(32.W)))(addr(3, 2))

  def merge(line: UInt, req: MemReq): UInt = {
    val bytes = Cat((3 to 0 by -1).map(i => Fill(8, req.strb(i))))
    val mask = (bytes.pad(128) << Cat(req.addr(3, 2), 0.U(5.W)))(127, 0)
    (line & ~mask) | (Fill(4, req.data) & mask)
  }
}

// S0 reads the next set while S1 compares tags and writes the previous set.
class CacheBank(sets: Int, ways: Int) extends Module {
  require(isPow2(sets) && isPow2(ways) && ways > 1)
  private val indexBits = log2Ceil(sets)
  private val tagBits = 32 - indexBits - 4
  val io = IO(new Bundle {
    val addr = Input(UInt(32.W))
    val readAddr = Input(UInt(32.W))
    val snoop = Flipped(Valid(UInt(32.W)))
    val lookup = Input(Bool())
    val hit = Output(Bool())
    val byIndex = Input(Bool())
    val way = Output(UInt(log2Ceil(ways).W))
    val dirty = Output(Bool())
    val lineAddr = Output(UInt(32.W))
    val line = Output(UInt(128.W))
    val writeWay = Input(UInt(log2Ceil(ways).W))
    val write = Input(Bool())
    val writeData = Input(UInt(128.W))
    val writeDirty = Input(Bool())
    val drop = Input(Bool())
    val clear = Input(Bool())
  })

  val index = io.addr(indexBits + 3, 4)
  val tag = io.addr(31, indexBits + 4)
  val valid = RegInit(VecInit(Seq.fill(ways)(0.U(sets.W))))
  val ram = Seq.fill(ways)(SyncReadMem(sets, UInt((tagBits + 129).W)))
  val readIndex = io.readAddr(indexBits + 3, 4)
  val writeEntry = Cat(io.writeDirty, tag, io.writeData)
  // Bypass same-way, same-set collisions independently of FPGA RAM mode.
  val forwarded = RegEnable(writeEntry, io.write)
  val lines = VecInit(ram.zipWithIndex.map { case (way, w) =>
    val collision = io.write && io.writeWay === w.U && readIndex === index
    val entry = way.read(readIndex, io.lookup && !collision)
    Mux(RegNext(collision, false.B), forwarded, entry)
  })
  val present = VecInit(valid.map(_(index))).asUInt
  val hits = VecInit((0 until ways).map { w =>
    present(w) && lines(w)(127 + tagBits, 128) === tag
  })
  io.hit := hits.asUInt.orR
  // Prefer invalid ways. The first allocation initializes the round-robin pointer.
  val next = Mem(sets, UInt(log2Ceil(ways).W))
  val victim = Mux(present.andR, next(index), PriorityEncoder(~present))
  io.way := Mux(io.byIndex, tag(log2Ceil(ways)-1, 0), Mux(io.hit, OHToUInt(hits), victim))
  val selected = lines(io.way)
  io.line := selected(127, 0)
  io.lineAddr := Cat(selected(127 + tagBits, 128), index, 0.U(4.W))
  io.dirty := present(io.way) && selected(128 + tagBits)
  for (w <- 0 until ways) {
    val chosen = io.writeWay === w.U
    when (chosen && io.write) {
      ram(w).write(index, writeEntry)
    }
    when (io.clear) {
      valid(w) := 0.U
    }.elsewhen (io.snoop.valid) {
      valid(w) := valid(w).bitSet(io.snoop.bits(indexBits + 3, 4), false.B)
    }.elsewhen (chosen && (io.write || io.drop)) {
      valid(w) := valid(w).bitSet(index, io.write)
    }
  }
  when (io.write) { next(index) := io.writeWay + 1.U }
}

class ICache extends CacheBank(conf.nICacheSets, conf.nICacheWays)
class DCache extends CacheBank(conf.nDCacheSets, conf.nDCacheWays)
class L2Cache extends CacheBank(conf.nL2CacheSets, conf.nL2CacheWays)
