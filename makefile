# // ASTRA-6.2 Build the compiler separately from programs and tests.
.DEFAULT_GOAL := all
ODIN ?= odin
FILE ?= src/examples/main.gala
ARGS ?=
ifeq ($(OS),Windows_NT)
    PYTHON ?= python
    EXE := .exe
    TARGET := windows
    RAYLIB ?= -l:src/lib/raylib.lib -l:winmm -l:user32 -l:gdi32 -l:opengl32 -l:shell32
else
    PYTHON ?= python3
    TARGET := linux
    RAYLIB ?= -l:src/lib/libraylib.so.620
    LD_PATH := LD_LIBRARY_PATH="./src/lib$${LD_LIBRARY_PATH:+:$$LD_LIBRARY_PATH}"
endif

ifeq ($(OS),Windows_NT)
    GALAC := dist\galac.exe
    PROG := dist\prog.exe
else
    GALAC := ./dist/galac
    PROG := ./dist/prog
endif

.PHONY: all compiler galac galac.exe build run debug test list-tests clean
all: compiler
galac galac.exe: compiler

compiler: $(GALAC)
	$(PYTHON) build.py stage

$(GALAC): $(wildcard src/*.odin) makefile
	$(PYTHON) -c "import os; os.makedirs('dist', exist_ok=True)"
	$(ODIN) build src -out:$@ -debug

# FILE and flags can change even when the source is older than prog.
build: compiler
	$(GALAC) build "$(FILE)" -o:$(PROG) -target:$(TARGET) $(RAYLIB)

run: build
	$(LD_PATH) $(PROG) $(ARGS)

debug: compiler
	$(GALAC) build "$(FILE)" -o:$(PROG) -target:$(TARGET) -debug $(RAYLIB)
	$(LD_PATH) $(PROG) $(ARGS)

test: compiler
	$(PYTHON) tests/run.py --galac $(GALAC)

list-tests:
	$(PYTHON) tests/run.py --list

clean:
	$(PYTHON) build.py clean
