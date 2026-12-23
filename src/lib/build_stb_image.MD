stb_image v2.34 — Gala bindings

Files:
  stb_image.h       Original stb_image single-header library
  stb_image_impl.c  Defines STB_IMAGE_IMPLEMENTATION exactly once
  stb_image.o       Compiled x86-64 Linux ELF relocatable object
  stb_image.gala    Gala extern declarations and constants

Build:
  gcc -O2 -fPIC -c stb_image_impl.c -o stb_image.o

Use:
  Put stb_image.gala and stb_image.o where your Gala project can find them.
  The Gala binding imports ./core_posix.gala, following the convention in
  the supplied rl.gala; adjust that import if your project layout differs.
  The binding's @link path is relative to stb_image.gala.

Link dependency:
  stb_image uses libm for pow()/ldexp() in its HDR/gamma paths. Ensure the
  final executable links against libm (typically add -lm to the native link
  command). The object file itself is not a complete executable/library.

Memory ownership:
  stbi_load(), stbi_load_16(), and stbi_loadf() return library-allocated
  buffers. Release each successful result with stbi_image_free(). Do not
  use free() or an allocator from Gala on those pointers.

Pixel layout:
  Pixels are tightly packed, top-left first, with interleaved channels.
  For RGB/RGBA output, each pixel contains 3/4 consecutive bytes.
  Pass desired_channels=0 to preserve the source channel count, or 1..4
  to request a specific output layout.

Target:
  x86-64 Linux, System V ABI. Recompile the .o for another target/ABI.

