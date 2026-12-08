.DEFAULT_GOAL := run

ODIN   := odin
GALAC  := ./galac
FILE   ?= main.gala
ARGS   ?=

GALA_FILES := $(shell find . -type f -name '*.gala')
ODIN_FILES := $(shell find . -type f -name '*.odin')

LD_PATH = LD_LIBRARY_PATH=.:$${LD_LIBRARY_PATH}

RAYLIB := -l:libraylib.so.620 -l:lib/stb_image.o

.PHONY: all build run debug clean

all: run

build: prog

run: prog
	$(LD_PATH) ./prog $(ARGS)

prog: $(GALA_FILES) $(FILE) galac
	$(GALAC) $(FILE) -o:$@ $(RAYLIB)

debug: $(GALA_FILES) $(FILE) galac
	$(GALAC) $(FILE) -o:prog -debug $(RAYLIB)
	$(LD_PATH) ./prog $(ARGS)

galac: $(ODIN_FILES)
	$(ODIN) build . -out:$@ -debug

clean:
	rm -f galac prog
