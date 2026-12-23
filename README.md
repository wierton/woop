# woop

**A MIPS32 processor written in Chisel, with instruction-by-instruction differential testing against NEMU.**

Run a MIPS binary on the Verilated core and inspect the first instruction where it diverges from the reference model. The same build supports CPU tests, privileged instruction tests and application benchmarks.

[Quick start](#quick-start) · [Run tests](#run-tests) · [Debug a mismatch](#debug-a-mismatch) · [Explore the core](#explore-the-core)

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

## Run tests

| Workload | Command | Last verified result |
| --- | --- | --- |
| C programs | `make -j4 UNCORE=verilator run-cputests` | 34/34 passed |
| Integer instructions | `make UNCORE=verilator run-insttest` | Passed |
| Exceptions | `make UNCORE=verilator run-extest` | Passed |
| Interrupts | `make UNCORE=verilator run-intrtest` | Passed |
| Address translation | `make UNCORE=verilator run-tlbtest` | Passed |
| MicroBench | `make UNCORE=verilator INPUT=TEST run-microbench` | 10/10 kernels passed |

These 39 simulator runs used `nemu-mips32` at `80d32dd`, `nexus-am` at `3b7a1ff` and `mipstest` at `c49109f`. The core has no FPU, so `fputest` is outside this set.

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
| Generated RTL | `output/verilator/verilator_top.sv` |
| Simulator | `output/verilator/emulator` |
| CPU test ELF, disassembly and log | `output/cputests/<name>/` |
| Assembly test or application ELF, disassembly and log | `output/<name>/` |

## Explore the core

Start with [Core](core/core.scala) for the pipeline wiring and [configs.scala](core/configs.scala) for the reset vector, cache geometry and execution latencies.

| Area | Implementation |
| --- | --- |
| Fetch and instruction cache | [IFU](core/ifu.scala) · [I-cache](core/icache.scala) |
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
