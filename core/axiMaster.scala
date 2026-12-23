package woop.core

import chisel3._
import chisel3.util._
import woop.configs.conf
import woop.consts._

// Blocking AXI4 master. One ID, INCR reads, independent AW and W handshakes.
// The hierarchy holds the request stable through the final R or B transfer.
class AXIMaster(instruction: Boolean) extends Module {
  val io = IO(new Bundle {
    val start = Input(Bool())
    val req = Input(new MemReq)
    val writeLine = Input(UInt(128.W))
    val burst = Input(Bool())
    val bus = new AXI4IO(conf.xprlen)
    val done = Output(Bool())
    val line = Output(UInt(128.W))
    val error = Output(Bool())
  })
  val idle :: address :: read :: write :: response :: Nil = Enum(5)
  val state = RegInit(idle)
  val awSent = RegInit(false.B)
  val wSent = RegInit(false.B)
  val beat = RegInit(0.U(2.W))
  val words = Reg(Vec(4, UInt(32.W)))
  val failed = RegInit(false.B)
  val bus = io.bus
  val req = io.req
  val size = Mux(req.len === ML_4, 2.U, req.len)
  for (a <- Seq(bus.ar, bus.aw)) {
    a.id := 0.U
    a.addr := Mux(io.burst, req.addr & "hfffffff0".U, req.addr)
    a.size := Mux(io.burst, 2.U, size)
    a.len := Mux(io.burst, 3.U, 0.U)
    a.burst := 1.U
    a.lock := false.B
    a.cache := Mux(req.is_cached, 2.U, 0.U)
    a.prot := (if (instruction) 4.U else 0.U)
    a.region := 0.U
    a.qos := 0.U
    a.user := 0.U
  }
  // Present AR on the launch cycle. The address state holds it across stalls.
  bus.ar.valid := state === address || (io.start && req.func === MX_RD)
  bus.r.ready := state === read
  bus.aw.valid := state === write && !awSent
  bus.w.valid := state === write && !wSent
  bus.w.data := Mux(io.burst, io.writeLine.asTypeOf(Vec(4, UInt(32.W)))(beat), req.data)
  bus.w.strb := Mux(io.burst, 15.U, req.strb)
  bus.w.last := !io.burst || beat === 3.U
  bus.w.user := 0.U
  bus.b.ready := state === response

  val result = WireDefault(words)
  result(beat) := bus.r.data
  io.line := result.asUInt
  io.done := (bus.r.fire && bus.r.last) || bus.b.fire
  io.error := failed || (bus.r.fire && bus.r.resp.orR) || (bus.b.fire && bus.b.resp.orR)
  when (io.start) {
    assert(state === idle)
    state := Mux(req.func === MX_WR, write, address)
    beat := 0.U
    failed := false.B
  }
  when (bus.ar.fire) { state := read }
  when (bus.r.fire) {
    assert(bus.r.id === 0.U && bus.r.last === (beat === bus.ar.len))
    words(beat) := bus.r.data
    beat := beat + 1.U
    failed := failed || bus.r.resp.orR
    when (bus.r.last) { state := idle }
  }
  when (bus.aw.fire) { awSent := true.B }
  when (bus.w.fire) {
    beat := beat + 1.U
    wSent := bus.w.last
  }
  when ((awSent || bus.aw.fire) && (wSent || (bus.w.fire && bus.w.last))) {
    awSent := false.B
    wSent := false.B
    state := response
  }
  when (bus.b.fire) {
    assert(bus.b.id === 0.U)
    state := idle
  }
}
