# Demo programs

The package has six executables. Their sources are in the `Test`
directory. To run them, see
[Run the demos and the tests](../how-to/run-demos-and-tests.md).

| Executable | Source | Arguments | Output |
|------------|--------|-----------|--------|
| `HPDF-Demo` | `Test/test.hs` | None | `demo.pdf` |
| `HPDF-Unicode-Demo` | `Test/unicode.hs` | `[font.ttf]` | `unicode.pdf` |
| `HPDF-PDFA-Demo` | `Test/pdfa.hs` | `[font.ttf] [sRGB.icc]` | `pdfa.pdf` |
| `HPDF-Tagged-Demo` | `Test/tagged.hs` | `[font.ttf] [sRGB.icc]` | `tagged.pdf` |
| `HPDF-Sign-Demo` | `Test/sign.hs` | `key.pem certificates.pem` | Four signed files |
| `HPDF-Rewrite-Demo` | `Test/rewrite.hs` | A command | A file, or a listing |

## HPDF-Demo

Writes `demo.pdf`: one example of each feature of the page content.

- Typesetting: styles, justification, new lines, text in a circle,
  containers, text boxes.
- Shapes, line styles, and a drawing that is used again.
- Patterns, shadings, soft masks and transparency groups.
- A JPEG image and a raw image.
- Link and text annotations, with transformations.
- Text encodings, with the Symbol and ZapfDingbats fonts.
- Layers.
- A Penrose tiling.

The document has an outline, and it is not compressed.

## HPDF-Unicode-Demo

Writes `unicode.pdf`: text in French, German, Polish, Czech, Greek,
Russian and Ukrainian, with an embedded TrueType font.

## HPDF-PDFA-Demo

Writes `pdfa.pdf`: a PDF/A-3b document with an embedded font, an
attached CSV file, two layers with a second configuration, and a link.

## HPDF-Tagged-Demo

Writes `tagged.pdf`: a document that is PDF/A-3a and PDF/UA-1. It has:

- headings, and a paragraph on two pages;
- a list and a table;
- a figure with an alternative text;
- a link, and a type of the document;
- headers and footers that are artifacts.

## HPDF-Sign-Demo

| File | Content |
|------|---------|
| `signed.pdf` | A signed document |
| `encrypted-signed.pdf` | The same document, encrypted, then signed. The passwords are `user` and `owner` |
| `signed-twice.pdf` | `signed.pdf` with a second signature in an incremental update |
| `encrypted-signed-twice.pdf` | `encrypted-signed.pdf` with a second signature |

## HPDF-Rewrite-Demo

| Command | Effect |
|---------|--------|
| `in.pdf out.pdf` | Reads a file and writes it again |
| `layers in.pdf` | Lists the layers, the panel, the radio groups and the configurations |
| `hide in.pdf LAYER out.pdf` | Hides a layer |
| `remove in.pdf LAYER out.pdf` | Removes a layer and its content |
| `page in.pdf PAGE NAME out.pdf` | Puts a page in a new layer that is hidden |
| `structure in.pdf` | Prints the structure tree |

`LAYER` is the object number of a layer, as `layers` lists it. `PAGE` is
the index of a page: 0 is the first page.
