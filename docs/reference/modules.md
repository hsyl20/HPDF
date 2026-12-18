# Modules

The public modules of the library. The types and the functions of each
module are on [Hackage](https://hackage.haskell.org/package/HPDF).

## The builder

`Graphics.PDF` exports all the modules of this table.

| Module | Content |
|--------|---------|
| `Graphics.PDF` | The `PDF` and `PDFT` monads, the rendering functions, the step by step interface, and the common types |
| `Graphics.PDF.Document` | Pages, page transitions, document information, viewer preferences, the `Draw` monad, form XObjects |
| `Graphics.PDF.Shapes` | Paths, shapes and line styles |
| `Graphics.PDF.Colors` | Colours and constant transparency |
| `Graphics.PDF.Coordinates` | Points, angles and matrices |
| `Graphics.PDF.Text` | Text objects and text parameters |
| `Graphics.PDF.Typesetting` | Paragraphs, styles, line breaking and containers |
| `Graphics.PDF.Typesetting.StandardStyle` | The standard styles. `Graphics.PDF.Typesetting` exports all its definitions |
| `Graphics.PDF.Fonts.Font` | The `IsFont` class, `AnyFont` and `PDFFont` |
| `Graphics.PDF.Fonts.StandardFont` | The 14 standard fonts |
| `Graphics.PDF.Fonts.Type1` | Type 1 fonts and AFM metrics |
| `Graphics.PDF.Fonts.TrueType` | Embedded TrueType fonts with Unicode text |
| `Graphics.PDF.Image` | JPEG, PNG and raw images |
| `Graphics.PDF.Pattern` | Tiling patterns |
| `Graphics.PDF.Shading` | Axial, radial and functional shadings |
| `Graphics.PDF.Transparency` | Soft masks and transparency groups |
| `Graphics.PDF.Navigation` | Outlines |
| `Graphics.PDF.Annotation` | Link and text annotations |
| `Graphics.PDF.Action` | Actions |
| `Graphics.PDF.OptionalContent` | Layers |

## Modules that you import separately

| Module | Content | Import |
|--------|---------|--------|
| `Graphics.PDF.Structure` | Tagged PDF and PDF/UA | With `Graphics.PDF hiding (Note)` |
| `Graphics.PDF.Archive` | PDF/A, attached files, Factur-X metadata | Not qualified |
| `Graphics.PDF.Signature` | Signature fields and signing | Not qualified |
| `Graphics.PDF.Encryption` | Encryption of a rendered document | Not qualified |
| `Graphics.PDF.File` | Reading, writing and updating PDF files; their layers and their structure tree | Qualified |
| `Graphics.PDF.Expression` | The operators of calculator functions | Qualified |
| `Graphics.PDF.Fonts.FontTypes` | The types of the font structures | Not qualified |
| `Graphics.PDF.Typesetting.WritingSystem` | Writing systems and hyphenation | Not qualified |
| `Graphics.PDF.Documentation` | A short introduction, as Haddock documentation | No functions |

## Internal modules

The library also exposes its internal modules, for example
`Graphics.PDF.Draw` and the modules below `Graphics.PDF.LowLevel`. You
can import them, but their interfaces can change in a minor version.
The file `HPDF.cabal` gives the list of the internal modules.

## Language extension

Most text arguments are `Data.Text.Text` values. Use the
`OverloadedStrings` extension to write them as string literals.
