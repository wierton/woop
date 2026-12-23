package woop.core

import chisel3._
import chisel3.util._
import woop.consts._

class LineRequest extends Bundle {
  val req = new MemReq
  val posted = Bool()
}

// S0 and S1 advance together on a hit. A miss keeps its metadata until
// the shared L2 returns, without blocking hits on the other L1 port.
class L1Pipeline(instruction: Boolean) extends Module {
  val io = IO(new Bundle {
    val cpu = Flipped(new MemIO)
    val lower = Decoupled(new LineRequest)
    val returned = Flipped(Valid(UInt(128.W)))
    val clear = Input(Bool())
    val snoop = Flipped(Valid(UInt(32.W)))
    val hit = Output(Bool())
    val busy = Output(Bool())
    val trace = Valid(new StoreTrace)
  })
  val bank = if (instruction) Module(new ICache) else Module(new DCache)
  val in = io.cpu.req
  val out = io.cpu.resp
  val valid = RegInit(false.B)
  val req = RegEnable(in.bits, in.fire)
  val waiting = RegInit(false.B)
  val cached = req.is_cached && req.addr < "h08000000".U
  val store = req.func === MX_WR
  val hit = valid && !waiting && cached && bank.io.hit
  val post = hit && store
  val local = hit && (!store || io.lower.ready)

  // A write hit enters the ordered L2 pipeline before it can retire.
  // Read misses and uncached accesses always wait for a response.
  io.lower.valid := valid && !waiting && (!hit || store)
  io.lower.bits.req := req
  io.lower.bits.req.is_cached := cached
  io.lower.bits.posted := post
  when (io.lower.fire && !post) { waiting := true.B }
  when (io.returned.valid) {
    assert(waiting)
    waiting := false.B
  }

  val merged = CacheLine.merge(bank.io.line, req)
  val line = Mux(waiting, io.returned.bits, Mux(store, merged, bank.io.line))
  val result = Mux(cached, CacheLine.word(line, req.addr), line(31, 0))
  val complete = local || io.returned.valid
  // Capture a result once on backpressure. No repeated stores or refills.
  val held = RegInit(false.B)
  val saved = RegEnable(result, complete && !out.ready)
  when (complete) { held := !out.ready }
  when (out.fire) { held := false.B }
  out.valid := held || complete
  out.bits.data := Mux(held, saved, result)
  in.ready := (!valid && !held) || out.fire
  when (complete) { valid := false.B }
  when (in.fire) { valid := true.B }
  io.busy := valid || held

  bank.io.addr := req.addr
  bank.io.readAddr := Mux(in.fire, in.bits.addr, req.addr)
  bank.io.lookup := in.fire || (valid && !waiting && !complete)
  bank.io.byIndex := false.B
  bank.io.clear := io.clear
  bank.io.snoop <> io.snoop
  bank.io.drop := io.lower.fire && !cached && bank.io.hit
  val missWay = RegEnable(bank.io.way, io.lower.fire)
  bank.io.writeWay := Mux(waiting, missWay, bank.io.way)
  bank.io.write := (post && io.lower.fire) || (io.returned.valid && cached)
  bank.io.writeData := line
  bank.io.writeDirty := false.B

  io.hit := local
  io.trace.valid := out.fire && store && req.addr < "h08000000".U
  io.trace.bits.addr := req.addr & "hfffffffc".U
  io.trace.bits.data := Mux(cached, out.bits.data, req.data)
  io.trace.bits.strb := Mux(cached, 15.U, req.strb)
}
