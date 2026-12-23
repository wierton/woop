SCALA_DIR   := core
SCALA_FILES != find $(SCALA_DIR) -name "*.scala"

CORE_OBJ_DIR := $(OBJ_DIR)/$(UNCORE)
CORE_TOP_MODULE ?= $(UNCORE)_top
CORE_TOP_V := $(CORE_OBJ_DIR)/$(CORE_TOP_MODULE).sv

$(CORE_OBJ_DIR)/%.sv: $(SCALA_FILES) build.sbt project/build.properties rules/core.mk
	@mkdir -p $(@D)
	@$(SBT) "run $* $(abspath $@)"
	@sed -Ei 's/(io_[id]mem_(aw|ar|r|w|b))_/\1/g' $@
	@sed -i 1i'`define RANDOMIZE_GARBAGE_ASSIGN' $@
	@sed -i 1i'`define RANDOMIZE_INVALID_ASSIGN' $@
	@sed -i 1i'`define RANDOMIZE_REG_INIT' $@
	@sed -i 1i'`define RANDOMIZE_MEM_INIT' $@
