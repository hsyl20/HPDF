# Run the demos and the tests

This guide shows how to run the test suite and the demo programs of
HPDF. Get the source of HPDF first, and run the commands in its
directory.

```
$ git clone https://github.com/hsyl20/HPDF.git
$ cd HPDF
```

## Run the tests

```
$ cabal test all
```

Some tests need a TrueType font. They look for DejaVu Sans or Noto Sans
in the usual system locations. To use another font, set an environment
variable:

```
$ HPDF_TEST_TTF=/path/to/font.ttf cabal test all
```

`HPDF_TEST_TTF_MONO` does the same for the tests that need a monospaced
font. When a font is not found, the tests that need it are skipped. On a
CI machine (the `CI` variable is set), they fail.

## Run the demos

```
$ cabal run HPDF-Demo           # writes demo.pdf
$ cabal run HPDF-Unicode-Demo   # writes unicode.pdf
$ cabal run HPDF-PDFA-Demo      # writes pdfa.pdf
$ cabal run HPDF-Tagged-Demo    # writes tagged.pdf
$ cabal run HPDF-Sign-Demo -- key.pem certificates.pem
$ cabal run HPDF-Rewrite-Demo -- in.pdf out.pdf
```

Run `HPDF-Demo` in the directory of the source: it reads
`Test/logo.jpg`.

The Unicode, PDF/A and tagged demos look for DejaVu Sans or Noto Sans in
the usual system locations. The PDF/A and tagged demos also look for an
sRGB ICC profile, for example the profile of colord:
`/usr/share/color/icc/colord/sRGB.icc`. To give the files:

```
$ cabal run HPDF-PDFA-Demo -- font.ttf sRGB.icc
```

For the key and the certificates of the signature demo, see
[Sign a document](sign.md).

The arguments and the output of each demo are in
[Demo programs](../reference/demos.md).
