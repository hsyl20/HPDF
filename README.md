[![Hackage](https://img.shields.io/hackage/v/HPDF.svg)](https://hackage.haskell.org/package/HPDF)
[![Master CI badge](https://github.com/hsyl20/HPDF/actions/workflows/ci.yml/badge.svg?branch=master)](https://github.com/hsyl20/HPDF/actions/workflows/ci.yml?query=branch%3Amaster)

# HPDF

A Haskell library that makes PDF documents, and that reads and changes
PDF files.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF

main :: IO ()
main = do
  Right helvetica <- mkStdFont Helvetica
  writePdf "hello.pdf" standardDocInfo (PDFRect 0 0 595 842) $ do
    page <- addPage Nothing
    drawWithPage page $ do
      drawText $ text (PDFFont helvetica 24) 50 770 "Hello, PDF!"
      strokeColor red
      stroke (Rectangle (50 :+ 600) (250 :+ 720))
```

## Features

- **Documents**: pages, outlines, links, notes, page transitions,
  compression, object streams.
- **Graphics**: shapes, paths, colours (RGB, gray, CMYK), patterns,
  shadings, transparency.
- **Images**: JPEG and PNG.
- **Text**: the standard fonts, Type 1 fonts, and embedded TrueType
  fonts with Unicode text.
- **Typesetting**: paragraphs with the line breaking of TeX,
  hyphenation, styles, and text in columns and pages.
- **Layers**: content that the user can show or hide.
- **Standards**: PDF/A-2 and PDF/A-3 with attached files (Factur-X),
  tagged PDF, PDF/UA-1.
- **Security**: digital signatures, and encryption with AES-256.
- **PDF files**: read, repair, change, write and update files that
  exist; change their layers; read their structure tree.

The full list is in [Features][features].

## Documentation

The documentation is in the [docs][docs] directory. It has four parts:

| Part | Purpose | Start here |
|------|---------|------------|
| Tutorials | To learn HPDF | [Make your first document][tutorial] |
| How-to guides | To do a task | [The list of the guides][how-to] |
| Reference | To find a fact | [Features][features] |
| Explanation | To understand HPDF | [The builder and the files][explanation] |

The API documentation is on [Hackage](https://hackage.haskell.org/package/HPDF).

## Demos and tests

```
$ cabal test all
$ cabal run HPDF-Demo    # writes demo.pdf
```

See [Run the demos and the tests][tests].

[docs]: https://github.com/hsyl20/HPDF/blob/master/docs/README.md
[tutorial]: https://github.com/hsyl20/HPDF/blob/master/docs/tutorials/first-document.md
[how-to]: https://github.com/hsyl20/HPDF/blob/master/docs/README.md#how-to-guides
[features]: https://github.com/hsyl20/HPDF/blob/master/docs/reference/features.md
[explanation]: https://github.com/hsyl20/HPDF/blob/master/docs/explanation/builder-and-files.md
[tests]: https://github.com/hsyl20/HPDF/blob/master/docs/how-to/run-demos-and-tests.md
