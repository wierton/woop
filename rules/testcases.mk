include rules/test-template.mk

# for microbench
ifeq ($(UNCORE),nemu)
export INPUT ?= REF
else
export INPUT ?= TEST
endif

AM_TESTS   != ls $(AM_HOME)/tests
AM_TESTS   := $(filter-out cputest,$(AM_TESTS))
AM_APPS    != ls $(AM_HOME)/apps
MIPS_TESTS != ls $(MIPS_TEST_HOME)
CPUTESTS   != find $(AM_HOME)/tests/cputest -name "*.c"
CPUTESTS   := $(basename $(notdir $(CPUTESTS)))

# INPUT changes compiler flags. Keep each image and its objects together.
MICROBENCH_DIR := $(AM_HOME)/apps/microbench
MICROBENCH_BUILD := $(MICROBENCH_DIR)/build/$(INPUT)
MICROBENCH_FLAGS := --eval="DST_DIR := $(MICROBENCH_BUILD)/obj" \
                    --eval="BINARY := $(MICROBENCH_BUILD)/microbench-$(ARCH)"
$(eval $(call test_template,$(MICROBENCH_DIR),microbench,,$(MICROBENCH_FLAGS),$(MICROBENCH_BUILD)))

# AM apps
AM_APPS := $(filter-out microbench,$(AM_APPS))
$(foreach app,$(AM_APPS),$(eval $(call test_template,$(AM_HOME)/apps/$(app),$(app),)))

# AM tests
$(foreach app,$(AM_TESTS),$(eval $(call test_template,$(AM_HOME)/tests/$(app),$(app),)))

# mipstest
$(foreach app,$(MIPS_TESTS),$(eval $(call test_template,$(MIPS_TEST_HOME)/$(app),$(app),)))

# nanos
# $(eval $(call test_template,$(NANOS_HOME),nanos,))

# cputests
$(foreach c,$(CPUTESTS),$(eval $(call test_template,$(AM_HOME)/tests/cputest,$(c),$(OBJ_DIR)/cputests/$(c),ALL=$(c))))

.PHONY: clean-cputests run-cputests

clean-cputests:
	@make -s -C $(AM_HOME)/tests/cputest clean

run-cputests: $(foreach c,$(CPUTESTS),run-$(c))
