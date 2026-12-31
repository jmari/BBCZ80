# Makefile - Compila BBC BASIC (.BAS / .BBC) a ejecutables MSX-DOS 2 (.COM)
# Requisitos: Python 3 + z88dk-z80asm en Docker

SRC_DIR    ?= $(abspath ../src)
DOCKER_IMG ?= z88dk/z88dk
DOCKER_RUN  = docker run --rm -i -u $(shell id -u):$(shell id -g) \
              -v "$(CURDIR):/work" \
              -v "$(SRC_DIR):/bbcsrc:ro" \
              -w /work $(DOCKER_IMG)
AS          = $(DOCKER_RUN) z88dk-z80asm -I/bbcsrc

PYTHON  ?= python3
BBC2Z80 ?= ./bbc2z80.py
FLAGS   ?=
#FLAGS ?= --str-size 128

PROGS   ?= DEMO DEMO2 DEMO3 DEMO4 TTXBROWSER PARALLAX
TARGETS  = $(addsuffix .COM,$(PROGS))
RUNTIMES = $(wildcard runtime.asm runtime_grx.asm runtime_io.asm runtime_net.asm runtime_str.asm runtime_fp.asm) $(SRC_DIR)/math.asm

.PHONY: all clean

all: $(TARGETS)

%.asm: %.BAS $(BBC2Z80)
	$(PYTHON) $(BBC2Z80) $(FLAGS) $< -o $@

%.asm: %.BBC $(BBC2Z80)
	$(PYTHON) $(BBC2Z80) $(FLAGS) $< -o $@

%.COM: %.asm $(RUNTIMES)
	$(AS) -s -m -l -mz80 -b -o$@ $<

clean:
	rm -f $(addsuffix .asm,$(PROGS)) $(addsuffix .COM,$(PROGS)) \
	      $(addsuffix .map,$(PROGS)) $(addsuffix .lis,$(PROGS)) \
	      $(addsuffix .sym,$(PROGS)) $(addsuffix .o,$(PROGS))