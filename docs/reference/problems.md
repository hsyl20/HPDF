# Problems of a document

A document can ask for something that HPDF cannot write correctly. This
is a problem of the document. HPDF finds the problems when it renders
the document, and it does not write a document that has problems.

## What each function does

| Function | With a problem |
|----------|----------------|
| `renderPdfE`, `renderPdfTE`, `buildPdfE` | Returns `Left` with the list of the problems |
| `renderPdf`, `renderPdfT`, `buildPdf` | Calls `error` |
| `writePdf`, `writePdfT` | Raises an `IOError`, and writes no file |

Each problem is a line of text. The message of the exception starts with
`HPDF: the document cannot be rendered:`.

## All documents

| Problem | Correction |
|---------|------------|
| The document has no page | Add a page |
| The document has more than one signature field | Add the next signatures to the file: see [Sign a document](../how-to/sign.md) |
| A signature field has an empty name, or a reserved size that is not above 0 | Correct `sigFieldName` or `sigSize` |
| `pdfaTitle` and `documentTitle` are two different titles | Set only one, or the same text |

A number that is not finite (NaN, Infinity) in a drawing is an error:
the rendering raises an exception, and `writePdf` leaves no file.

## Layers

| Problem | Correction |
|---------|------------|
| A layer starts or ends while a path is open | Put the path and its painting operator in the same `inLayer` |
| A layer, a condition, an XObject or an annotation uses a layer of another document | Make the layer in the same `PDF` action |
| A condition has a `LayerAnd` or a `LayerOr` with no condition | Give one condition at least |
| An XObject is already in a layer | Use a layer condition |
| A zoom has a minimum below 0, or a maximum that is not above the minimum | Correct the zoom |
| The layer panel is not as viewers show it | Correct the panel |
| A radio group has more than one visible layer | Hide the other layers |
| Two configurations have the same name, or a configuration has an empty name or the name `Default` | Change the name |

## PDF/A

These problems are for a document that calls `setPDFA`.

| Problem | Correction |
|---------|------------|
| The part is not 2 or 3, or the conformance level is not A or B | Use `pdfa3b`, and change `pdfaPart` or `pdfaConformance` |
| A font is not embedded (a standard 14 font) | Use a TrueType or a Type 1 font |
| The output intent is not an RGB, a CMYK or a gray ICC profile | Give a correct profile |
| The document uses a device colour that the profile does not permit | Use the colours of the profile: see [Make a PDF/A document](../how-to/make-pdfa.md) |
| The document has a text annotation | Remove it: it has no appearance stream |
| An attached file has no MIME type | Set `afMimeType` |
| A PDF/A-2 document has an attached file | Use part 3 |
| The prefix or a property name of an XMP extension is not an XML name | Correct the name |
| A layer has a usage (print, export, zoom, language), or a configuration applies the usage | Remove the usage |
| A layer panel does not have all the layers | Add the layers to the panel |
| The level A has no structure tree, or content that is not tagged | Tag the document: see [Make a tagged PDF document](../how-to/make-tagged-pdf.md) |

The link annotations of a PDF/A document get the Print flag. This is not
a problem: HPDF sets the flag.

## Tagged PDF and PDF/UA

| Problem | Applies to |
|---------|------------|
| Tagged content is in a form XObject or in a pattern | All tagged documents |
| Tagged content contains an artifact or other tagged content, or an artifact contains tagged content | All tagged documents |
| Tagged content, an artifact or an actual text starts or ends while a path is open | All tagged documents |
| A type of the document (`Custom`) has an empty name, the name of a standard type, or two different standard types | All tagged documents |
| A structure element of another document is used | All tagged documents |
| A `RowSpan` or a `ColSpan` is below 1, or a `BBox` has a number that is not finite | All tagged documents |
| The document has no structure tree | PDF/UA, PDF/A level A |
| Content is not tagged and is not an artifact | PDF/UA, PDF/A level A |
| The document has no title or no language, or the language is not a language tag | PDF/UA |
| A font is not embedded | PDF/UA |
| An annotation is not tagged, is in an element of the wrong type, or has no text | PDF/UA |
| A figure or a formula has no alternative text | PDF/UA |
| The first numbered heading is not `H1`, the headings skip a level, or the document has `H` and numbered headings | PDF/UA |
| An element is in an element of the wrong type: the parts of a table, of a list or of a table of contents | PDF/UA |
| A table, a row, a list, a list item or a table of contents has content that is not in its children | PDF/UA |
| A table has more than one `Caption`, `THead` or `TFoot`, or it has a `THead` or a `TFoot` and no `TBody` | PDF/UA |
| An element has more than one `H` child | PDF/UA |
| A `TH` element has no `Scope` attribute | PDF/UA |
| The rows of a table do not have the same number of columns, or cells overlap | PDF/UA |
| A `Caption` is not the first child of its element (the first or the last child of a table) | PDF/UA |
| A layer has a usage | PDF/UA |
| The document has a signature field | PDF/UA |

## Functions that return `Left`

The functions that work after the rendering, and the functions of
`Graphics.PDF.File`, do not use the list of the problems. Each one
returns `Left` with a reason:

| Function | Reasons |
|----------|---------|
| `signPdf`, `signPdfWith` | No signature field, a document that is already signed, a signature that is longer than `sigSize` |
| `addSignatureField` | A name that the file has, an empty name, a name with a ".", a page that the file does not have, a field that is not signed, a PDF/UA file |
| `encryptPdf`, `encryptPdfFile` | A password that is not correct, a PDF/A document, a PDF/UA document without `permExtractForAccessibility`, restricted permissions, a signed document |
| `readPdfFile` and the other readers | A file that is not correct and that cannot be repaired, a limit, a wrong password |
| `updatePdfFile` | A repaired file, no catalog, a lower version, an `Encrypt` entry, restricted permissions, a certified file |
| `readLayers` and the other layer functions | No catalog, an object that is not a layer, a page that the file does not have, a zoom that is not correct |
| `removeLayer` | The reasons of the other layer functions, a reference to an object of another generation, a condition that has the layer and a /VE that HPDF cannot read, a /Contents element that is not a reference to a stream, a stream that cannot be decoded, hidden content that HPDF cannot remove (see [Change the layers of a file](../how-to/change-layers-of-a-file.md)) |
| `readStructure` | A tree with a loop or a shared element, a tree that is larger than the limits |
