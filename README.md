CamlPDF
=======

CamlPDF is an OCaml library for reading, writing and modifying PDF files. It is
the basis of the "Cpdf" PDF command line tool for which [source](https://github.com/johnwhitington/cpdf-source) and [binaries](https://github.com/coherentgraphics/cpdf-binaries). 

Cpdf licenses for commercial use may be obtained at [http://www.coherentpdf.com/](http://www.coherentpdf.com/).


License
---

Copyright Coherent Graphics Ltd 2007 - 2026. Released under the LGPL with
special linking exception. See "LICENSE" for details.

See also original copyright and/or license statements in rijndael-alg-fst*,
sha2*, miniz*, pdfafmdata.ml, pdfcmapdata.ml, pdfpredefinedcmaps.ml, and
compressor.

The predefined CMaps in [compressor/cmaps](compressor/cmaps), compiled into
pdfpredefinedcmaps.ml, are from Adobe's
[cmap-resources](https://github.com/adobe-type-tools/cmap-resources), Copyright
1990-2023 Adobe, and are distributed under the BSD 3-clause licence in
[compressor/cmaps/LICENSE.md](compressor/cmaps/LICENSE.md).

To Build
---

If downloading from Github, obtain the correct source. This means choosing the
tag for a particular version, such as "v2.9.4". The head of the master branch
is unstable.

CamlPDF requires OCaml 5.1 or later.

1. Run "make". This will build camlpdf.a, camlpdf.cma, camlpdf.cmxa and the
   documentation (in doc/camlpdf/html).

2. If your environment has "ocamlfind", "make install" will install the
   library. Otherwise, use the built outputs as you will.

Alternatively, you can install the latest version with

```
opam install camlpdf
```

Documentation
---

The API documentation, which is built by the makefile in doc/camlpdf/html, can
also be accessed online at
[http://www.coherentpdf.com/camlpdf](http://www.coherentpdf.com/camlpdf).

The file [introduction_to_camlpdf.pdf](introduction_to_camlpdf.pdf) will help
the beginner.

Some level of knowledge of the PDF file format itself, which is large, may be
required. Useful texts are the author's book:

[http://shop.oreilly.com/product/0636920021483.do](http://shop.oreilly.com/product/0636920021483.do)

and the ISO standard for PDF:

[https://www.pdfa-inc.org/product/iso-32000-2-pdf-2-0-bundle-sponsored-access/](https://www.pdfa-inc.org/product/iso-32000-2-pdf-2-0-bundle-sponsored-access/)

Acknowledgments
---

The files [miniz.c](miniz.c) and [miniz.h](miniz.h) are a very slightly
modified amalgamated release (currently 3.1.2) of the miniz zlib implementation
by Rich Geldreich, available here:

[https://github.com/richgel999/miniz](https://github.com/richgel999/miniz)

The files [flatestubs.c](flatestubs.c), [pdfflate.ml](pdfflate.ml) and
[pdfflate.mli](pdfflate.mli) are a slightly modified version of some parts of
CamlZip by Xavier Leroy. The originals are available here:

[http://pauillac.inria.fr/~xleroy/software.html](http://pauillac.inria.fr/~xleroy/software.html)

The file [rijndael-alg-fst.c](rijndael-alg-fst.c) was written by Vincent
Rijmen, Antoon Bosselaers and Paulo Barreto.

The file [sha2.c](sha2.c) was written by Olivier Gay.

[OCamlMakefile](OCamlMakefile) was written by Markus Mottl. It is available
here:

[http://mmottl.github.io/ocaml-makefile/](http://mmottl.github.io/ocaml-makefile/)

Sponsorship
---

CamlPDF is free to use under the LGPL with linking exception, including in
commercial software. If it is useful to you, please consider
[sponsoring its development](https://github.com/sponsors/johnwhitington) on
GitHub.
