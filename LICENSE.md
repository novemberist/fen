MIT License

Copyright (c) 2026 Alexander Koppe

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.

---

Scope: This license covers everything in this repository except the files named
below.

Third-party files in this repository keep their own licenses:

- `assets/fonts/LiberationSans-Regular.ttf` and the font atlas
  `assets/fonts/mono.png` (rendered from Liberation Mono): SIL Open Font
  License 1.1, see `assets/fonts/LiberationSans-LICENSE.txt`.
- `assets/fonts/AdwaitaSans-Regular.ttf`, `assets/fonts/AdwaitaSans-Italic.ttf`
  and `assets/fonts/AdwaitaMono-Regular.ttf` (Adwaita Sans and Adwaita Mono,
  from the Fedora packages `adwaita-sans-fonts` and `adwaita-mono-fonts`,
  version 51.0): SIL Open Font License 1.1, see
  `assets/fonts/Adwaita-LICENSE.txt`. These are variable fonts; the engine uses
  their default instance and reads no variation axes.
- `shaders/smaa.glsl` (SMAA.hlsl from https://github.com/iryoku/smaa) and the
  lookup tables `assets/smaa/area_tex.rg8` and `assets/smaa/search_tex.r8`
  (from its `Textures/AreaTex.h` and `Textures/SearchTex.h`): SMAA license
  (MIT-style), Copyright (C) 2013 Jorge Jimenez, Jose I. Echevarria, Belen
  Masia, Fernando Navarro, Diego Gutierrez, see `assets/smaa/LICENSE`.
- `shaders/third_party/cortao/` (the CORTAO kernels) and the lookup table
  `assets/cortao/24x24x16x16_R16_UNORM.bin`: MIT License, Copyright (c) 2026
  Daniel Isheden, see `shaders/third_party/cortao/LICENSE` and
  `assets/cortao/LICENSE`.
- Fennel (`fennel.lua`, copied into an installation as `vendor/fennel.lua`, not
  part of this repository): MIT License, Copyright (c) Calvin Rose and
  contributors; an installation carries the text as
  `vendor/fennel-LICENSE.txt`.
- fortran-sdl3 (the Fortran interface to SDL3 from
  https://github.com/interkosmos/fortran-sdl3, fetched at build time into
  `build/dependencies/`, not part of this repository; the source archive of a
  release carries it as `vendor/fortran-sdl3/` with its `LICENCE`), compiled
  statically into the program `fen` and into the program of every package: ISC
  License, text below.
- The interface icons `assets/icons/*.svg` and the application icon
  `packaging/linux/io.github.novemberist.fen.svg` are own drawings under the MIT
  license of this repository; no third-party icon theme is included.

---

fortran-sdl3: ISC License

Copyright (c) 2026, Philipp Engel

Permission to use, copy, modify, and/or distribute this software for any purpose
with or without fee is hereby granted, provided that the above copyright notice
and this permission notice appear in all copies.

THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES WITH
REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF MERCHANTABILITY AND
FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY SPECIAL, DIRECT,
INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES WHATSOEVER RESULTING FROM LOSS
OF USE, DATA OR PROFITS, WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER
TORTIOUS ACTION, ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF
THIS SOFTWARE.
