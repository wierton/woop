package woop
package core

import chisel3._
import chisel3.util._
import woop.configs._
import woop.utils._
import woop.consts._

class Divider extends Module {
  val io = IO(Flipped(new DividerIO))
  val dividend = io.data_dividend_tdata.asSInt
  val divisor = io.data_divisor_tdata.asSInt
  // Signed division now produces an extra bit. The divider port carries 40 bits.
  val quotient = (dividend / divisor).asUInt(39, 0)
  val remainder = (dividend % divisor).asUInt
  require(quotient.getWidth == 40)
  require(remainder.getWidth == 40)
  val pipe = Pipe(io.data_dividend_tvalid && io.data_divisor_tvalid,
    Cat(quotient, remainder), conf.div_stages)

  io.data_dividend_tready := Y
  io.data_divisor_tready := Y
  io.data_dout_tvalid := pipe.valid
  io.data_dout_tdata := pipe.bits
}

class Multiplier extends Module {
  val io = IO(Flipped(new MultiplierIO))
  val a = io.data_a.asSInt
  val b = io.data_b.asSInt
  val pipe = Pipe(Y, (a * b).asUInt, conf.mul_stages)

  io.data_dout := pipe.bits
}

// Both FPGA projects consume the same two AXI4 interfaces.
class loongson_top extends Module {
  val io = IO(new Bundle {
    val imem = new AXI4IO(32)
    val dmem = new AXI4IO(32)
    val divider = new DividerIO
    val multiplier = new MultiplierIO
    val commit = new CommitIO
  })

  val core = Module(new Core)
  val memory = Module(new MemoryHierarchy)
  core.io.can_log_now := false.B
  memory.io.fetch <> core.io.imem
  memory.io.data <> core.io.dmem
  memory.io.control <> core.io.cacheControl
  io.imem <> memory.io.imem
  io.dmem <> memory.io.dmem
  core.io.divider <> io.divider
  core.io.multiplier <> io.multiplier
  io.commit <> core.io.commit
}

class zedboard_top extends loongson_top

class verilator_top extends Module {
  val io = IO(new Bundle {
    val imem = new AXI4IO(32)
    val dmem = new AXI4IO(32)
    val commit = new CommitIO
    val can_log_now = Input(Bool())
    val trace = Valid(new StoreTrace)
    val events = Output(new CacheEvents)
  })
  val core = Module(new Core)
  val memory = Module(new MemoryHierarchy)
  core.io.can_log_now := io.can_log_now
  memory.io.fetch <> core.io.imem
  memory.io.data <> core.io.dmem
  memory.io.control <> core.io.cacheControl
  io.imem <> memory.io.imem
  io.dmem <> memory.io.dmem
  core.io.divider <> Module(new Divider).io
  core.io.multiplier <> Module(new Multiplier).io
  io.commit <> core.io.commit
  io.trace <> memory.io.trace
  io.events := memory.io.events
}

// Only the simulation harness contains DPI devices.
class Device extends ExtModule {
  val clock = IO(Input(Clock()))
  val reset = IO(Input(Bool()))
  val axi = IO(Flipped(new AXI4IO(32)))
}

class simulation_top extends Module {
  val io = IO(new Bundle {
    val commit = new CommitIO
    val trace = Valid(new StoreTrace)
    val can_log_now = Input(Bool())
  })
  val cpu = Module(new verilator_top)
  cpu.io.can_log_now := io.can_log_now
  io.commit <> cpu.io.commit
  io.trace <> cpu.io.trace
  for (port <- Seq(cpu.io.imem, cpu.io.dmem)) {
    val device = Module(new Device)
    device.clock := clock
    device.reset := reset.asBool
    device.axi <> port
  }
  val e = cpu.io.events
  val counts = Seq(e.iHit, e.dHit, e.l2Hit, e.refill, e.writeback, e.bypass, e.store).map { event =>
    val count = RegInit(0.U(64.W))
    when (event) { count := count + 1.U }
    count
  }
  when (io.can_log_now) {
    printf("I=%d D=%d L2=%d refill=%d writeback=%d bypass=%d store=%d\n", counts: _*)
  }
}

object Main {
  def main(args: Array[String]): Unit = {
    require(args.length == 2, "Expected a top module and an output path")
    val constructor = Class.forName("woop.core." + args.head).getConstructor()
    val rtl = _root_.circt.stage.ChiselStage.emitSystemVerilog(
      constructor.newInstance().asInstanceOf[Module],
      firtoolOpts = Array("--default-layer-specialization=enable")
    )
    java.nio.file.Files.writeString(java.nio.file.Path.of(args(1)), rtl)
  }
}
