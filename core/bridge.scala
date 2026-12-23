package woop
package core

import chisel3._
import chisel3.util._
import woop.consts._
import woop.configs._

import woop.utils._

class AddrSpace(start:UInt, end:UInt) {
  val st = start
  val ed = end
}

class MemCrossbar(m:Int, nAddrSpace:Array[AddrSpace]) extends Module {
  val n = nAddrSpace.length
  val io = IO(new Bundle {
    val in = Vec(m, Flipped(new MemIO))
    val out = Vec(n, new MemIO)
  })

  val in_valids = Reverse(Cat(for (i <- 0 until m) yield io.in(i).req.valid))
  val in_readys = Reverse(Cat(for (i <- 0 until m) yield io.in(i).req.ready))
  val in_valids_1H = BitsOneWay(in_valids)
  val has_req = (in_valids_1H & in_readys).orR

  val reqing = RegEnable(Y, N, has_req)
  val resping = RegInit(N)
  val working = reqing || resping

  val cached_in_valids_1H = RegEnable(in_valids_1H, 0.U.asTypeOf(in_valids_1H), has_req)
  val cached_in_req = RegEnable(Mux1H(for (i <- 0 until m) yield in_valids_1H(i) -> io.in(i).req.bits), 0.U.asTypeOf(new MemReq), has_req)
  val cached_out_valids = RegEnable(Reverse(Cat(for (i <- 0 until n) yield
      nAddrSpace(i).st <= cached_in_req.addr &&
      cached_in_req.addr < nAddrSpace(i).ed
    )), 0.U(n.W), has_req)

  val has_resp = Cat(for (i <- 0 until n) yield io.out(i).resp.valid).orR

  for (i <- 0 until m) {
    io.in(i).req.ready := !working && in_valids_1H(i)
    io.in(i).resp.valid := has_resp && resping && cached_in_valids_1H(i)
    io.in(i).resp.bits := Mux1H(for (i <- 0 until n) yield
      cached_out_valids(i) -> io.out(i).resp.bits)

    when (io.in(i).resp.fire) { resping := N }
  }

  val out_req_fire = for (i <- 0 until n) yield io.out(i).req.fire
  assert (AtMost1H(out_req_fire:_*))
  for (i <- 0 until n) {
    io.out(i).resp.ready := resping
    io.out(i).req.valid := reqing && cached_out_valids(i)
    io.out(i).req.bits  := cached_in_req
    when (io.out(i).req.fire) {
      reqing := N
      resping := Y
    }
  }

  /* no matched output */
  when (reqing && !cached_out_valids.orR) { reqing := N }

  dump("crossbar")

  def dump(msg:String) = {
    printv(this, msg)
    for (i <- 0 until io.in.size) {
      printv(io.in(i), msg+".io.in."+i)
    }
    for (i <- 0 until io.out.size) {
      printv(io.out(i), msg+".io.out."+i)
    }
  }
}

