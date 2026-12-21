.DEFAULT_GOAL := run

ODIN := odin
FILE ?= main.gala
ARGS ?=

# Recursive wildcard, independent of the operating system.
rwildcard = $(foreach d,$(wildcard $(1)*),\
    $(call rwildcard,$d/,$2) $(filter $(subst *,%,$2),$d))

GALA_FILES := $(call rwildcard,./,*.gala)
ODIN_FILES := $(call rwildcard,./,*.odin)

ifeq ($(OS),Windows_NT)
    EXE := .exe
    TARGET := windows
    LD_PATH :=
    RAYLIB ?= -l:lib/raylib.lib -l:winmm -l:user32 -l:gdi32 -l:opengl32 -l:shell32
    CLEAN := cmd /C del /Q
else
    EXE :=
    TARGET := linux
    LD_PATH := LD_LIBRARY_PATH=.:$${LD_LIBRARY_PATH}
    RAYLIB ?= -l:libraylib.so.620 # -l:lib/stb_image.o
    CLEAN := rm -f
endif

GALAC := ./galac$(EXE)
PROG  := prog$(EXE)

.PHONY: all build run debug clean

all: run

build: $(PROG)

run: $(PROG)
	$(LD_PATH) ./$(PROG) $(ARGS)

$(PROG): $(GALA_FILES) $(FILE) galac$(EXE)
	$(GALAC) build $(FILE) -o:$@ -target:$(TARGET) $(RAYLIB)

debug: $(GALA_FILES) $(FILE) galac$(EXE)
	$(GALAC) build $(FILE) -o:$(PROG) -target:$(TARGET) -debug $(RAYLIB)
	$(LD_PATH) ./$(PROG) $(ARGS)

galac$(EXE): $(ODIN_FILES)
	$(ODIN) build . -out:$@ -debug

clean:
	$(CLEAN) galac$(EXE) prog$(EXE)