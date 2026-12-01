build: galac
	./galac main.gala -o:prog # -l:libraylib.so.620 -l:lib/stb_image.o
all: build
	LD_LIBRARY_PATH=. ./prog
run: build
	LD_LIBRARY_PATH=. ./prog
debug: galac
	./galac main.gala -o:prog -l:libraylib.so.620 -l:lib/stb_image.o -debug
	LD_LIBRARY_PATH=. ./prog
tour: galac tour.gala
	./galac tour.gala -o:tour -l:lib/stb_image.o -debug
	.LD_LIBRARY_PATH=. /tour
test: galac tests/test_language.gala
	./galac tests/test_language.gala -l:lib/stb_image.o -o:test -debug
	LD_LIBRARY_PATH=. ./test

galac: *.odin
	odin build . -out:galac -debug
