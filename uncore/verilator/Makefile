.PHONY: run-% project update clean

EMU_OBJ_DIR    := $(CORE_OBJ_DIR)$(if $(filter 1,$(AXI_STALL)),/stall)
EMU_TOP_MODULE := simulation_top
EMU_TOP_V      := $(CORE_OBJ_DIR)/$(EMU_TOP_MODULE).sv
EMU_SRC_DIR    := $(abspath uncore/$(UNCORE))
EMU_PREFIX     := $(UNCORE)_top
EMU_MK         := $(EMU_OBJ_DIR)/$(EMU_PREFIX).mk
EMU_BIN        := $(EMU_OBJ_DIR)/emulator
EMU_LIB_V      != find $(EMU_SRC_DIR) -name "*.v"
EMU_CXXFILES   != find $(EMU_SRC_DIR) -name "*.cpp"

ifeq ($(ASAN),1)
ASAN_CFLAGS := -fsanitize=address,undefined -Wformat -Werror=format-security -Werror=array-bounds
ASAN_LDFLAGS := -fsanitize=address,undefined
endif

EMU_CFLAGS := -I. -I $(MIPS32_NEMU_HOME)/include $(ASAN_CFLAGS)
EMU_LDFLAGS := $(MIPS32_NEMU_LIB) -lpthread -lreadline -lSDL $(ASAN_LDFLAGS)

$(EMU_BIN): $(EMU_MK) $(EMU_CXXFILES)
	@echo + $(EMU_BIN)
	@cd $(@D) && $(MAKE) -s -f $(notdir $<)
	@touch $<

$(EMU_MK): $(EMU_TOP_V) $(EMU_CXXFILES) $(EMU_LIB_V)
	@mkdir -p $(@D)
	@verilator $(if $(filter 1,$(AXI_STALL)),-DWOOP_AXI_STALL) -Wno-lint --cc --exe \
	  --top-module $(EMU_TOP_MODULE) \
	  -o $(notdir $(EMU_BIN)) -Mdir $(@D) \
	  -CFLAGS "$(EMU_CFLAGS)" -LDFLAGS "$(EMU_LDFLAGS)" \
	  --prefix $(EMU_PREFIX) $^ 

project: $(EMU_BIN)

run-%: project compile-%
	@cd $($*_OBJDIR) && \
	  ln -sf $(abspath $(EMU_BIN)) emulator && \
	  ./emulator -b -e ./$*.elf 2> npc.out

update: $(EMU_MK)
	@rm -rf $(EMU_BIN)
	@echo + $(EMU_BIN)
	@cd $(dir $(EMU_BIN)) && $(MAKE) -s -f $(notdir $<)
	@touch $<

clean:
	rm -Irf $(OBJ_DIR)/$(UNCORE)

axi-cache_OBJDIR := $(OBJ_DIR)/axi-cache
.PHONY: compile-axi-cache
compile-axi-cache: $(axi-cache_OBJDIR)/axi-cache.elf

$(axi-cache_OBJDIR)/axi-cache.elf: tests/cache.S tests/cache.ld
	@mkdir -p $(@D)
	@$(CROSS_COMPILE)as -EL -mips32 -o $(@D)/axi-cache.o $<
	@$(CROSS_COMPILE)ld -EL -T tests/cache.ld -o $@ $(@D)/axi-cache.o
	@$(CROSS_COMPILE)objdump -d $@ > $(@D)/axi-cache.S

.PHONY: test-axi
test-axi: $(CORE_OBJ_DIR)/axi-test/Vaxi_test
	@$<

$(CORE_OBJ_DIR)/axi-test/Vaxi_test: tests/axi.sv tests/sram.cpp uncore/verilator/Device.v
	@mkdir -p $(@D)
	@verilator --binary --timing -DWOOP_AXI_STALL --top-module axi_test \
	  -Mdir $(@D) $(abspath $^)

pipeline_OBJDIR := $(OBJ_DIR)/pipeline
.PHONY: compile-pipeline test-pipeline
compile-pipeline: $(pipeline_OBJDIR)/pipeline.elf

$(pipeline_OBJDIR)/pipeline.elf: tests/pipeline.S tests/pipeline.ld
	@mkdir -p $(@D)
	@$(CROSS_COMPILE)as -EL -mips32 -o $(@D)/pipeline.o $<
	@$(CROSS_COMPILE)ld -EL -T tests/pipeline.ld -o $@ $(@D)/pipeline.o
	@$(CROSS_COMPILE)objdump -d $@ > $(@D)/pipeline.S

test-pipeline: run-pipeline
	@grep 'HIT GOOD TRAP' $(pipeline_OBJDIR)/npc.out
	@awk -F '[= ]+' '/^L1 consecutive/ { print; ok = ($$6 >= 16 && $$8 >= 16 && $$10 >= 16 && $$12 >= 16) } END { exit !ok }' $(pipeline_OBJDIR)/npc.out
