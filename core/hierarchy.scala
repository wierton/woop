package woop.core

import chisel3._
import chisel3.util._
import woop.consts._
import woop.configs.conf

class CacheEvents extends Bundle {
  val iHit, dHit, l2Hit, refill, writeback, bypass, store = Bool()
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
  val i = Module(new ICache)
  val d = Module(new DCache)
  val l2 = Module(new L2Cache)
  val idle :: first :: second :: spill :: spilling :: issue :: waiting :: Nil = Enum(7)
  val state = RegInit(idle)
  val req = Reg(new MemReq)
  val isData = RegInit(false.B)
  val maintenance = RegInit(false.B)
  val byIndex = RegInit(false.B)
  val store = req.func === MX_WR
  val cached = req.is_cached
  def inDDR(addr: UInt): Bool = addr < "h08000000".U

  // Buffer the delay slot and its result independently. A stalled decode
  // stage must never block an older load or store from accessing L2.
  val fetch = Queue(io.fetch.req, 1, flow = true)
  val iResult = Module(new Queue(new MemResp, 1, flow = true))
  val dResult = Module(new Queue(new MemResp, 1))
  io.fetch.resp <> iResult.io.deq
  io.data.resp <> dResult.io.deq
  val wantI = fetch.valid && iResult.io.enq.ready
  // An older data operation has priority. Never gate its ready on speculative fetch.
  val takeD = io.data.req.valid && dResult.io.enq.ready
  io.control.ready := state === idle && !io.data.req.valid
  val control = io.control.fire
  fetch.ready := state === idle && wantI && !takeD && !control
  io.data.req.ready := state === idle && takeD
  val accept = fetch.fire || io.data.req.fire
  val incoming = Mux(takeD, io.data.req.bits, fetch.bits)
  val addr = Mux(control, io.control.bits.addr, incoming.addr)
  // ROM and device accesses cannot alias a cached line. Start the AXI
  // transaction on acceptance instead of waiting for both cache stages.
  val direct = accept && !inDDR(incoming.addr)
  when (accept || control) {
    req := incoming
    req.addr := addr
    req.is_cached := !control && incoming.is_cached && inDDR(addr)
    isData := takeD
    maintenance := control
    byIndex := control && io.control.bits.op === 0.U
    state := Mux(direct, waiting, first)
  }

  val l1Hit = Mux(isData, d.io.hit, i.io.hit)
  val fromL1 = state === first && cached && !store && l1Hit
  val probeL2 = state === first && !fromL1 && (maintenance || inDDR(req.addr))
  val fromL2 = state === second && cached && l2.io.hit
  val drop = state === second && !cached && (byIndex || l2.io.hit)
  val evict = state === second && l2.io.dirty && (drop || (cached && !l2.io.hit))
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
    m.io.burst := cached || writeback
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
  val line = Mux(fromL1, Mux(isData, d.io.line, i.io.line), updated)
  val result = Mux(cached, CacheLine.word(line, req.addr), returned(31, 0))

  // L1 writes go through to L2. Invalidate instruction aliases on stores.
  // An uncached DDR access drains a matching dirty line before bypassing.
  i.io.lookup := accept && !direct && (!takeD || incoming.func === MX_WR)
  d.io.lookup := accept && !direct && takeD
  l2.io.lookup := probeL2
  for (bank <- Seq(i, d, l2)) {
    bank.io.addr := Mux(state === idle, addr, req.addr)
    bank.io.byIndex := false.B
    bank.io.writeData := updated
    bank.io.writeDirty := false.B
    bank.io.clear := false.B
  }
  i.io.drop := state === first && !maintenance && store && i.io.hit
  d.io.drop := state === first && !maintenance && !cached && d.io.hit
  for (bank <- Seq(i, d)) {
    bank.io.clear := control
    val selected = RegEnable(bank.io.way, state === first)
    bank.io.writeWay := Mux(bank.io.drop, bank.io.way, selected)
  }
  i.io.write := (fromL2 || refill) && !isData
  d.io.write := (fromL2 || refill) && isData
  l2.io.byIndex := byIndex
  l2.io.drop := drop
  l2.io.writeWay := Mux(state === second, l2.io.way, RegEnable(l2.io.way, state === second))
  l2.io.write := refill || (fromL2 && store)
  l2.io.writeDirty := store

  when (state === first) { state := Mux(probeL2, second, issue) }
  when (state === second) { state := Mux(evict, spill, Mux(maintenance, idle, issue)) }
  when (state === spill) { state := spilling }
  when (state === spilling && done) { state := Mux(maintenance, idle, issue) }
  when (state === issue) { state := waiting }
  when (done) { assert(!error, "AXI memory access failed") }
  val complete = fromL1 || fromL2 || (state === waiting && done)
  when (complete) { state := idle }
  iResult.io.enq.valid := complete && !isData
  dResult.io.enq.valid := complete && isData
  iResult.io.enq.bits.data := result
  dResult.io.enq.bits.data := result

  io.trace.valid := io.data.resp.fire && RegEnable(store && inDDR(req.addr), dResult.io.enq.fire)
  io.trace.bits.addr := RegEnable(req.addr & "hfffffffc".U, dResult.io.enq.fire)
  io.trace.bits.data := RegEnable(Mux(cached, result, req.data), dResult.io.enq.fire)
  io.trace.bits.strb := RegEnable(Mux(cached, 15.U, req.strb), dResult.io.enq.fire)
  io.events.iHit := fromL1 && !isData
  io.events.dHit := fromL1 && isData
  io.events.l2Hit := fromL2
  io.events.refill := refill
  io.events.writeback := writeback && done
  io.events.bypass := bypass
  io.events.store := complete && store
}
