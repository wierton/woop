# woop

**A MIPS32 processor written in Chisel, with instruction-by-instruction differential testing against NEMU.**

Run a MIPS binary on the Verilated core and inspect the first instruction where it diverges from the reference model. The same build supports CPU tests, privileged instruction tests and application benchmarks.

[Quick start](#quick-start) · [Memory system](#memory-system) · [Run tests](#run-tests) · [Debug a mismatch](#debug-a-mismatch) · [Explore the core](#explore-the-core)

```mermaid
flowchart LR
    A[Chisel] --> B[SystemVerilog] --> C[Verilator]
    D[MIPS ELF] --> C
    D --> E[NEMU]
    C -->|Commit state| F[DiffTop]
    E -->|Reference state| F
    F --> G[Good trap or first mismatch]
```

## Quick start

Already have the sibling repositories and a built `nemu.so`? Run these commands **from the woop directory**. The Makefiles locate the other repositories relative to `$PWD`.

```sh
make -j4 UNCORE=verilator run-add
grep 'HIT GOOD TRAP' output/cputests/add/npc.out
```

The first command generates RTL, builds the simulator, compiles the test and runs it. The second checks the simulator's verdict.

### Set up a new workspace

Use Linux on x86-64 with JDK 17, an sbt launcher, GNU Make, GCC/G++, Verilator and the `mips-linux-gnu-` cross toolchain. The native build also needs Flex, Bison, ncurses, Readline, SDL 1.2 development files and the Perl implementation of `rename`.

The build pins [sbt 2.1.4](project/build.properties), [Scala 2.13.18 and Chisel 7.17.0](build.sbt). The first build downloads JVM dependencies and the matching `firtool`. The simulation results below used Verilator 5.032.

Clone the four repositories into one directory. woop uses `nexus-am` for applications and CPU tests, `mipstest` for assembly tests and `nemu-mips32` for the reference model.

```sh
git clone git@github.com:wierton/woop.git
git clone git@github.com:nju-mips/nemu-mips32.git
git clone git@github.com:nju-mips/nexus-am.git
git clone git@github.com:nju-mips/mipstest.git

cd nemu-mips32
make -C kconfig conf
make interrupt_jit_defconfig
make -j4
test -f build/nemu.so

cd ../woop
make -j4 UNCORE=verilator run-add
grep 'HIT GOOD TRAP' output/cputests/add/npc.out
```

The defconfig command replaces NEMU's `.config`. Skip it when reusing an existing compatible build. On a headless machine, set `export SDL_VIDEODRIVER=dummy` before running the simulator.

## Memory system

The [processor tops](core/top.scala) for Verilator, Loongson and ZedBoard expose the same two 32-bit AXI4 master ports. Instruction fills use `io_imem`. Data fills, stores and dirty evictions use `io_dmem`. Both ports use 3-bit IDs, with ID zero and one outstanding external transaction across the hierarchy.

```mermaid
flowchart LR
    F[Fetch] --> I[L1 I-cache]
    M[Load / store] --> D[L1 D-cache]
    I --> L[Shared L2]
    D --> L
    L --> A[io_imem AXI4]
    L --> B[io_dmem AXI4]
    F -->|Uncached| A
    M -->|Uncached| B
```

| Cache | Capacity | Geometry | Write policy |
| --- | ---: | --- | --- |
| L1 instruction | 16 KiB | 256 sets × 4 ways | Invalidate the indexed set on a DDR store |
| L1 data | 16 KiB | 256 sets × 4 ways | Write through to L2, allocate on store |
| Unified L2 | 64 KiB | 1024 sets × 4 ways | Write back dirty victims |

Each 16-byte line uses one four-beat AXI4 INCR burst (`AxLEN=3`, `AxSIZE=2`). Stores merge byte lanes in L2. The controller writes back a dirty victim before reusing its way. KSEG1 and uncached TLB mappings bypass allocation. Uncached DDR aliases drain matching dirty lines first. Boot ROM and device accesses use single beats.

The [L1 pipelines](core/l1.scala) perform synchronous RAM reads in S0 and compare tags in S1. A hit can return in the same cycle that the port accepts its next request. Fetch and LSU traffic can each sustain one hit per cycle. The LSU keeps writeback metadata in request order. A forwarding path handles back-to-back stores and loads to the same line.

A miss stalls its own port while the other L1 can continue serving read hits. L2 accepts consecutive write-through stores on hits and gives data requests priority over fetch misses. Store hits can retire once L2 accepts them. An L2 miss still blocks subsequent L2 requests until its refill completes. Cache maintenance conservatively clears both L1s and drains the selected L2 entry. The simulation checks AXI response errors with assertions. Hardware bus-error exceptions and coherence with external DMA are outside the current implementation.

Only [the simulation harness](core/top.scala) connects the AXI4 ports to [Device.v](uncore/verilator/Device.v). The adapter handles independent address and data handshakes, bursts and backpressure. The C++ memory model still receives one aligned word access at a time. Differential testing checks the architectural store at commit, independently of when L2 writes the line back.

### Exercise the memory system

```sh
./tests/check-ports.sh
make UNCORE=verilator test-axi
make -j4 UNCORE=verilator test-pipeline
make -j4 UNCORE=verilator run-axi-cache
make -j4 UNCORE=verilator AXI_STALL=1 run-axi-cache
```

The [port check](tests/check-ports.sh) generates and lints all three CPU tops, then compares the AXI signal declarations. The [adapter test](tests/axi.sv) sends W before AW and AW before W, then stalls B and R. The [MIPS test](tests/cache.S) forces a dirty eviction, checks all four words, mixes byte and halfword stores, crosses cached and uncached aliases and executes patched instructions.

The [pipeline test](tests/pipeline.S) warms the caches, streams stores and loads, and checks a partial store followed by a load from the same word. It requires at least 16 consecutive one-cycle hits in each category (fetch, load, store and simultaneous instruction/data access). Each sample requires an accepted request in the previous cycle and a completed hit on the current cycle. The simulator reports the longest runs in `npc.out`.

Use `AXI_STALL=1` with any Verilator workload for deterministic channel delays. The stalled simulator has a separate build directory. Check the `Cache hits` line in `npc.out` for hit, refill, writeback, bypass and store counts at the trap.

## Run tests

| Workload | Command | Last verified result |
| --- | --- | --- |
| C programs | `make -j4 UNCORE=verilator run-cputests` | 34/34 passed |
| Integer instructions | `make UNCORE=verilator run-insttest` | Passed |
| Exceptions | `make UNCORE=verilator run-extest` | Passed |
| Interrupts | `make UNCORE=verilator run-intrtest` | Passed |
| Address translation | `make UNCORE=verilator run-tlbtest` | Passed |
| MicroBench | `make UNCORE=verilator INPUT=TEST run-microbench` | 10/10 kernels passed |

These 39 standard simulator runs used `nemu-mips32` at `80d32dd`, `nexus-am` at `3b7a1ff` and `mipstest` at `c49109f`. The core has no FPU, so `fputest` is outside this set.

Run the whole set with one command.

```sh
make -j4 UNCORE=verilator INPUT=TEST run-cputests \
  run-insttest run-extest run-intrtest run-tlbtest run-microbench
```

**Choosing a backend.** `UNCORE=verilator` runs the RTL and checks it against NEMU. `UNCORE=nemu` runs the workload on the reference model alone. Set the backend explicitly when your shell already exports `UNCORE`.

**Choosing a workload.** Use `run-div` to isolate a CPU test or `compile-insttest` to build an image without starting the simulator. Dhrystone is available as `run-dhrystone`. MicroBench defaults to `TEST` on Verilator and `REF` on NEMU. Each input size has its own build directory. Use the same input when comparing backends.

```sh
make UNCORE=verilator INPUT=TEST run-microbench
make UNCORE=nemu      INPUT=TEST run-microbench
```

## Debug a mismatch

[DiffTop](uncore/verilator/diff_top.cpp) advances NEMU on each valid RTL commit. It compares the PC, instruction word and general-purpose registers, and checks recorded stores. It synchronizes the CP0 Count value on reads and skips the state comparison for `syscall` and `eret`.

If a test aborts, start with the final lines of its `npc.out`. They contain the reference state and the first differing value. Use the reported PC to find the instruction in the disassembly.

```sh
tail -40 output/insttest/npc.out
less output/insttest/insttest.S
```

| Artifact | Location |
| --- | --- |
| CPU RTL with AXI4 ports | `output/verilator/verilator_top.sv` |
| Simulation harness and CPU RTL | `output/verilator/simulation_top.sv` |
| Simulator | `output/verilator/emulator` |
| CPU test ELF, disassembly and log | `output/cputests/<name>/` |
| Assembly test or application ELF, disassembly and log | `output/<name>/` |

## Explore the core

Start with [Core](core/core.scala) for the pipeline wiring and [configs.scala](core/configs.scala) for the reset vector, cache geometry and execution latencies.

| Area | Implementation |
| --- | --- |
| Fetch and memory | [IFU](core/ifu.scala) · [Cache banks](core/cache.scala) · [Hierarchy](core/hierarchy.scala) · [AXI4 master](core/axiMaster.scala) |
| Decode, issue and register dependencies | [IDU](core/idu.scala) · [ISU](core/isu.scala) · [Register file](core/rf.scala) |
| Execution and writeback | [EXU](core/exu.scala) · [MSU](core/msu.scala) · [Load/store](core/lsu.scala) · [Multiply/divide](core/mdu.scala) |
| Exceptions and virtual memory | [EHU](core/ehu.scala) · [CP0](core/cp0.scala) · [TLB](core/tlb.scala) |

[The top-level wrappers](core/top.scala) support Verilator, Loongson and ZedBoard. Generate SystemVerilog for a single target without building a simulator or running Vivado.

```sh
make UNCORE=verilator output/verilator/verilator_top.sv
make UNCORE=loongson output/loongson/loongson_top.sv
make UNCORE=zedboard output/zedboard/zedboard_top.sv
```

RTL generation has been checked for all three targets. The regression results above cover Verilator simulation only. FPGA synthesis and board operation remain unverified.

## License

See [LICENSE](LICENSE) for the Sodor license terms.
