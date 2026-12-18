# HPDF documentation

HPDF is a Haskell library that makes PDF documents and that reads and
changes PDF files.

The documentation has four parts. Each part has a different purpose.

| Part | Purpose | Use it when |
|------|---------|-------------|
| [Tutorials](#tutorials) | To learn | You start with HPDF |
| [How-to guides](#how-to-guides) | To do a task | You know what you want to do |
| [Reference](#reference) | To find a fact | You need the details of a feature |
| [Explanation](#explanation) | To understand | You want to know why HPDF works as it does |

The API documentation is on
[Hackage](https://hackage.haskell.org/package/HPDF). This documentation
is for HPDF 1.9.

## Tutorials

Do the tutorials in this order. Each tutorial is a full program.

1. [Make your first document](tutorials/first-document.md): pages,
   shapes, text and an outline.
2. [Typeset text](tutorials/typeset-text.md): paragraphs, styles and
   columns.
3. [Change a PDF file](tutorials/change-a-file.md): read a file, add a
   layer, write the file and update the file.

## How-to guides

Many examples of the guides are parts of a program. They use these
imports:

```haskell
import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import System.Exit (die)
```

In these examples, `font` is an `AnyFont`, and `page` is a page of the
document.

### Draw the content of a page

- [Draw graphics](how-to/draw-graphics.md): shapes, paths, line styles,
  colours and transformations.
- [Use patterns, shadings and transparency](how-to/use-patterns-shadings-transparency.md)
- [Write text](how-to/write-text.md): standard fonts, Type 1 fonts, text
  objects and labels.
- [Use Unicode text with a TrueType font](how-to/use-unicode-fonts.md)
- [Flow text in columns and pages](how-to/flow-text.md)
- [Add images](how-to/add-images.md): JPEG, PNG and raw images, and
  drawings that you use again.

### Make a document

- [Add navigation](how-to/add-navigation.md): outlines, links, notes,
  page transitions and viewer preferences.
- [Use layers](how-to/use-layers.md): content that the user can show or
  hide.
- [Make a PDF/A document with attached files](how-to/make-pdfa.md)
- [Make a tagged PDF document](how-to/make-tagged-pdf.md): PDF/UA and
  the level A of PDF/A.
- [Sign a document](how-to/sign.md)
- [Encrypt a document](how-to/encrypt.md)
- [Build large documents](how-to/build-large-documents.md): memory,
  other effects, and a document that you build in steps.

### Work with PDF files

- [Read and write PDF files](how-to/read-and-write-files.md)
- [Update a PDF file](how-to/update-files.md): incremental updates and
  more signatures.
- [Change the layers of a file](how-to/change-layers-of-a-file.md)
- [Read the structure tree of a file](how-to/read-structure-of-a-file.md)

### Work on HPDF

- [Run the demos and the tests](how-to/run-demos-and-tests.md)

## Reference

- [Features](reference/features.md): each feature, its module and its
  main functions.
- [Modules](reference/modules.md): the modules of the library.
- [Problems of a document](reference/problems.md): what stops the
  rendering of a document.
- [Formats and limits](reference/limits.md): the PDF versions, the
  algorithms, the limits of the reader, and what HPDF does not do.
- [Demo programs](reference/demos.md)

## Explanation

- [The builder and the files](explanation/builder-and-files.md): the two
  parts of the library.
- [The rendering of a document](explanation/rendering.md)
- [Drawings and memory](explanation/drawings-and-memory.md)
- [Fonts](explanation/fonts.md)
- [The typesetting model](explanation/typesetting.md)
- [PDF/A, PDF/UA and tagged PDF](explanation/standards.md)
- [Signatures, updates, encryption and permissions](explanation/security.md)
- [PDF viewers](explanation/viewers.md)
