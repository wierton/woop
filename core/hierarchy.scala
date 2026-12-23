package woop.core

import chisel3._
import chisel3.util._
import woop.consts._
import woop.configs.conf

class CacheEvents extends Bundle {
  val iHit, dHit, l2Hit, refill, writeback, bypass, store = Bool()
  val fetchStep, loadStep, storeStep = Bool()
}

// A store becomes architecturally visible before a dirty line reaches DDR.
class StoreTrace extends Bundle {
  val addr = UInt(32.W)
  val data = UInt(32.W)
  val strb = UInt(4.W)
}

class MemoryHierarchy extends Module {
  val io = IO(new Bundle {
    val fetch = Flipped(new MemIO)
    val data = Flipped(new MemIO)
    val imem = new AXI4IO(32)
    val dmem = new AXI4IO(32)
    val control = Flipped(Decoupled(new CacheControl))
    val events = Output(new CacheEvents)
    val trace = Valid(new StoreTrace)
  })
  require(conf.nICacheWayBytes == 16 && conf.nDCacheWayBytes == 16)
  val i = Module(new L1Pipeline(true))
  val d = Module(new L1Pipeline(false))
  val l2 = Module(new L2Cache)
  val idle :: lookup :: spill :: spilling :: issue :: waiting :: Nil = Enum(6)
  val state = RegInit(idle)
  val req = Reg(new MemReq)
  val isData = RegInit(false.B)
  val maintenance = RegInit(false.B)
  val byIndex = RegInit(false.B)
  val store = req.func === MX_WR
  val cached = req.is_cached
  def inDDR(addr: UInt): Bool = addr < "h08000000".U

  i.io.cpu <> io.fetch
  d.io.cpu <> io.data
  io.trace <> d.io.trace
  val posted = RegInit(false.B)
  val fromL2 = state === lookup && cached && l2.io.hit
  // A posted hit writes the previous set while accepting the next request.
  val available = state === idle || (fromL2 && posted)
  val takeD = d.io.lower.valid
  io.control.ready := available && !d.io.busy && !io.data.req.valid
  val control = io.control.fire
  d.io.lower.ready := available
  i.io.lower.ready := available && !takeD && !control
  val accept = d.io.lower.fire || i.io.lower.fire
  val incoming = Mux(takeD, d.io.lower.bits.req, i.io.lower.bits.req)
  val addr = Mux(control, io.control.bits.addr, incoming.addr)
  val direct = accept && !inDDR(incoming.addr)
  val drop = state === lookup && !cached && (byIndex || l2.io.hit)
  val evict = state === lookup && l2.io.dirty && (drop || (cached && !l2.io.hit))
  val victimAddr = RegEnable(l2.io.lineAddr, evict)
  val victimLine = RegEnable(l2.io.line, evict)

  // Dirty victims always use the data port, even on an instruction miss.
  val writeback = state === spill || state === spilling
  val useData = Mux(direct, takeD, isData || writeback)
  val busReq = WireDefault(req)
  when (writeback) {
    busReq.addr := victimAddr
    busReq.func := MX_WR
    busReq.is_cached := true.B
  }.elsewhen (cached) {
    busReq.func := MX_RD
  }
  val iMaster = Module(new AXIMaster(true))
  val dMaster = Module(new AXIMaster(false))
  io.imem <> iMaster.io.bus
  io.dmem <> dMaster.io.bus
  for (m <- Seq(iMaster, dMaster)) {
    m.io.req := Mux(direct, incoming, busReq)
    m.io.burst := !direct && (cached || writeback)
    m.io.writeLine := victimLine
  }
  val start = direct || state === issue || state === spill
  iMaster.io.start := start && !useData
  dMaster.io.start := start && useData
  val done = iMaster.io.done || dMaster.io.done
  val error = Mux(useData, dMaster.io.error, iMaster.io.error)
  val returned = Mux(useData, dMaster.io.line, iMaster.io.line)
  val refill = state === waiting && done && cached && !error
  val bypass = state === waiting && done && !cached
  val source = Mux(fromL2, l2.io.line, returned)
  val updated = Mux(store, CacheLine.merge(source, req), source)

  val complete = fromL2 || (state === waiting && done)
  for (port <- Seq(i, d)) {
    port.io.clear := control
    port.io.returned.bits := Mux(cached, updated, returned)
  }
  i.io.returned.valid := complete && !isData
  d.io.returned.valid := complete && isData && !posted
  // Conservative I-side invalidation avoids adding a second tag read port.
  i.io.snoop.valid := d.io.lower.fire && incoming.func === MX_WR && inDDR(addr)
  i.io.snoop.bits := addr
  d.io.snoop := 0.U.asTypeOf(d.io.snoop)

  l2.io.addr := req.addr
  l2.io.readAddr := addr
  l2.io.lookup := (accept && !direct) || control
  l2.io.snoop := 0.U.asTypeOf(l2.io.snoop)
  l2.io.clear := false.B
  l2.io.byIndex := byIndex
  l2.io.drop := drop
  val fillWay = RegEnable(l2.io.way, state === lookup)
  l2.io.writeWay := Mux(state === lookup, l2.io.way, fillWay)
  l2.io.write := refill || (fromL2 && store)
  l2.io.writeData := updated
  l2.io.writeDirty := store

  when (state === lookup) { state := Mux(evict, spill, Mux(maintenance, idle, issue)) }
  when (state === spill) { state := spilling }
  when (state === spilling && done) { state := Mux(maintenance, idle, issue) }
  when (state === issue) { state := waiting }
  when (done) { assert(!error, "AXI memory access failed") }
  when (complete) { state := idle }
  when (accept || control) {
    req := incoming
    req.addr := addr
    req.is_cached := !control && incoming.is_cached && inDDR(addr)
    isData := takeD
    posted := takeD && d.io.lower.bits.posted
    maintenance := control
    byIndex := control && io.control.bits.op === 0.U
    state := Mux(direct, waiting, lookup)
  }

  // Count a one-cycle hit only if both sides actually transferred.
  val fetchStep = RegNext(io.fetch.req.fire, false.B) && io.fetch.resp.fire && i.io.hit
  val dataStep = RegNext(io.data.req.fire, false.B) && io.data.resp.fire && d.io.hit
  val wasStore = RegNext(io.data.req.bits.func === MX_WR)
  io.events.fetchStep := fetchStep
  io.events.loadStep := dataStep && !wasStore
  io.events.storeStep := dataStep && wasStore
  io.events.iHit := i.io.hit
  io.events.dHit := d.io.hit
  io.events.l2Hit := fromL2
  io.events.refill := refill
  io.events.writeback := writeback && done
  io.events.bypass := bypass
  io.events.store := complete && store
}
