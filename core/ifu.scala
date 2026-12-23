package woop
package core

import chisel3._
import chisel3.util._
import woop.consts._
import woop.configs._
import woop.utils._

class IFU extends Module {
  val io = IO(new Bundle {
    val imem = new MemIO
    val iaddr = new TLBTransaction
    val fu_out = DecoupledIO(new IFU_IDU_IO)
    val br_flush = Flipped(ValidIO(new FlushIO))
    val ex_flush = Flipped(ValidIO(new FlushIO))
    val can_log_now = Input(Bool())
  })

  // init to be valid, the first instruction
  val pc = RegInit(UInt(conf.xprlen.W), conf.start_addr)
  val pc_misaligned = pc(1, 0) =/= 0.U
  val s0_bad_if = RegInit(N)
  pc := MuxCase(pc, Seq(
    io.ex_flush.valid -> io.ex_flush.bits.br_target,
    io.br_flush.valid -> io.br_flush.bits.br_target,
    io.iaddr.req.fire -> (pc + 4.U)))
  when (io.ex_flush.valid) {
    s0_bad_if := N
  } .elsewhen (io.iaddr.req.valid && pc(1, 0) =/= 0.U) {
    s0_bad_if := Y
  }

  /* stage 1: synchronize */
  io.iaddr.req.valid := Y && !io.ex_flush.valid && !io.br_flush.valid && !s0_bad_if
  io.iaddr.req.bits.func := MX_RD
  io.iaddr.req.bits.len := ML_4
  io.iaddr.req.bits.is_aligned  := Y
  io.iaddr.req.bits.vaddr := pc
  val translatedPC = RegEnable(pc, 0.U(32.W), io.iaddr.req.fire)
  val pending = RegInit(false.B)
  val discard = RegInit(false.B)
  val fetchPC = Reg(UInt(32.W))
  val exception = Reg(new CP0Exception)
  val fault = exception.et =/= ET_None
  val translationFault = io.iaddr.resp.bits.ex.et =/= ET_None

  // Keep exactly one instruction in flight, including a taken branch's
  // delay slot. Redirects flush the following translation in the TLB.
  io.iaddr.resp.ready := !pending && !io.ex_flush.valid &&
    (translationFault || io.imem.req.ready)
  io.imem.req.valid := !pending && io.iaddr.resp.valid &&
    !io.ex_flush.valid && !translationFault
  io.imem.req.bits.is_cached := io.iaddr.resp.bits.is_cached
  io.imem.req.bits.addr := io.iaddr.resp.bits.paddr
  io.imem.req.bits.len := ML_4
  io.imem.req.bits.func := MX_RD
  io.imem.req.bits.strb := "b1111".U
  io.imem.req.bits.data := 0.U

  when (io.iaddr.resp.fire) {
    pending := true.B
    fetchPC := translatedPC
    exception := io.iaddr.resp.bits.ex
  }
  // AXI cannot cancel an accepted read. Drain it after an exception
  // without presenting its response to the redirected instruction stream.
  val killed = discard || io.ex_flush.valid
  io.imem.resp.ready := pending && !fault && (io.fu_out.ready || killed)
  io.fu_out.valid := pending && !killed && (fault || io.imem.resp.valid)
  io.fu_out.bits.pc := fetchPC
  io.fu_out.bits.instr := Mux(fault, 0.U, io.imem.resp.bits.data)
  io.fu_out.bits.ex := exception
  when (pending && io.ex_flush.valid) { discard := true.B }
  when (io.imem.resp.fire || (pending && fault && (io.fu_out.ready || killed))) {
    pending := false.B
    discard := false.B
  }

  if (conf.log_IFU) {
    when (io.can_log_now) { dump() }
  }

  def dump():Unit = {
    printv(this, "IFU")
    printv(io.imem, "IFU.imem")
    printv(io.iaddr, "IFU.iaddr")
    printv(io.fu_out, "IFU.fu_out")
    printv(io.br_flush, "IFU.br_flush")
    printv(io.ex_flush, "IFU.ex_flush")
  }
}

