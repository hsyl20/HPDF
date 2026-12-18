# The builder and the files

HPDF has two parts. The builder makes new documents. The file module
reads and changes PDF files that exist. This page explains the two
parts, and how they work together.

## The builder

The builder is `Graphics.PDF` and the modules that it exports. You write
a program that describes a document: pages, drawings, fonts, layers.
HPDF then renders the document to bytes.

The builder has three levels of actions.

| Level | Type | What it describes |
|-------|------|-------------------|
| Document | `PDF a`, or `PDFT m a` | The pages and the objects of the document |
| Page content | `Draw a` | The graphics and the text of a page, a form or a pattern |
| Text | `PDFText a`, `TM ps s a`, `Para s a` | A text object, a typeset text, a paragraph |

An action of a level runs in the level above it. `drawText` runs a
`PDFText` action in a `Draw` action. `drawWithPage` runs a `Draw` action
in a `PDF` action.

The split has a reason. An object of the document, such as a font, an
image, a layer or a pattern, exists one time and has a reference. Many
pages can use it. Thus you make it at the document level, and you use
its reference at the page level.

### The builder is a state

A `PDF` action changes a `PdfBuilder`: the table of the objects, the
pages, the drawings that are not written yet, the outline. `PDF` is a
state monad on this builder, and `PDFT m` adds the effects of another
monad `m`.

The builder is a plain value. This is why the step by step interface
exists: `stepPDF` runs an action on a builder and returns the new
builder. You can keep a builder, render it, and continue.

### What the builder cannot do

The builder only adds to a document. It cannot read a document, and it
cannot change an object after it made it. For these tasks, HPDF has the
file module.

## The files

`Graphics.PDF.File` sees a PDF file at a lower level. A `PdfFile` is the
objects of a file as values: dictionaries, arrays, numbers, strings,
streams. The reader gives you this value, and the writer makes a file
from it.

There is no monad. To change a file is to change a value: you replace
objects in a map. The functions for the layers and for the structure
tree are functions from a `PdfFile` to a `PdfFile`.

This level is general: it can express each change of a file. It is also
low: you must know the PDF format to change the objects yourself. The
layer functions do the common tasks for you.

## How the two parts work together

The bytes that the builder renders are a PDF file, and the file module
can read them. Some features are steps after the rendering for this
reason.

```
PDF action --render--> bytes --encrypt--> bytes --sign--> bytes
                         |
                         +--read--> PdfFile --change--> PdfFile --write or update--> bytes
```

- **Encryption** needs random bytes, and the rendering is pure. Thus
  `encryptPdf` takes the rendered bytes: it reads them, encrypts the
  objects and writes them again.
- **Signing** needs the final bytes of the file, because the signature
  covers them. Thus `signPdfWith` is the last step. The builder only
  reserves the space of the signature.
- **A second signature** must not change the bytes that the first
  signature covers. Thus it is an incremental update of the file, and
  not a feature of the builder.

The two parts share some types. The options of a layer
(`LayerOptions`) and the types of a structure tree (`StructType`) are
the same in the builder and in the file module.

## Related

- [The rendering of a document](rendering.md)
- [Signatures, updates, encryption and permissions](security.md)
- [Make your first document](../tutorials/first-document.md) and
  [Change a PDF file](../tutorials/change-a-file.md): the two parts in
  practice.
