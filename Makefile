SRC = $(wildcard *.hs)
INPUT = $(wildcard *.input)
EXAMPLE = $(wildcard *.example)
OUTPUT = $(INPUT:%.input=build/%.output)
ALL = $(SRC:%.hs=%) $(SRC:%.hs=%.input) $(OUTPUT) $(EXAMPLE:%.example=build/%.example.output)
FLAGS = -O2
YEAR = 2026
PACKAGES = "split containers"

define DAY_TEMPLATE
#!/usr/bin/env runghc
module Main where

main = interact (unlines . sequence [part1] . lines)

part1 = ("Part 1: " ++) . show
endef

export DAY_TEMPLATE

all: build $(ALL)

build:
	@mkdir -p $@

watch:
	@while true; do make -q -s || make -s; sleep 1; done

%.input:
	@[ "${AOC_COOKIE}" ] && curl -s -H "cookie: ${AOC_COOKIE}" https://adventofcode.com/$(YEAR)/day/$(shell echo $* | sed -r 's/.*day0?([0-9]+).*/\1/')/input > $@ || exit 0

day%.hs:
	@[ ! -f "$@" ] && echo "$$DAY_TEMPLATE" >> $@

build/%.output: % %.input
	@./$< < $*.input > $@ && cat $@

build/%.example.output: % %.example
	@grep -v Part $*.example | ./$< 1> $@
	@grep Part $*.example | diff -u - $@ && echo $* example is valid

%:: %.hs
	@ghc -v0 -outputdir build $(FLAGS) -o $@ $<

.PHONY: install clean watch bench
install:
	@mkdir -p build
	@cabal v2-install --package-env=build --package-db=clear --package-db=global --lib "$(PACKAGES)"
clean:
	@rm -rf build

bench:
	$(foreach input,$(wildcard *.input), \
		hyperfine --warmup 3 "./$(basename $(input))" --input "$(input)";)
