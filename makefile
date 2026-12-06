.DEFAULT_GOAL := run

ODIN   := odin
GALAC  := ./galac
FILE   ?= main.gala
ARGS   ?=

LD_PATH = LD_LIBRARY_PATH=.:$${LD_LIBRARY_PATH}

RAYLIB := -l:libraylib.so.620 -l:lib/stb_image.o

.PHONY: all build run debug clean

all: run

build: prog

run: prog
	$(LD_PATH) ./prog $(ARGS)

prog: $(FILE) *.gala galac
	$(GALAC) $(FILE) -o:$@ $(RAYLIB)

debug: $(FILE) *.gala galac
	$(GALAC) $(FILE) -o:prog -debug $(RAYLIB)
	$(LD_PATH) ./prog $(ARGS)

galac: $(wildcard *.odin)
	$(ODIN) build . -out:$@ -debug

clean:
	rm -f galac prog
