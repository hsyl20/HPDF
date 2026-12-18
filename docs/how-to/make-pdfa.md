# Make a PDF/A document with attached files

PDF/A is the standard for documents that are kept for a long time. This
guide shows how to make a PDF/A-3b or a PDF/A-2b document, and how to
attach files to it.

The functions are in `Graphics.PDF.Archive`.

You need:

- a TrueType font, because PDF/A needs embedded fonts;
- an ICC profile, for example the sRGB profile of colord
  (`/usr/share/color/icc/colord/sRGB.icc`).

## Make a PDF/A-3b document

Call `setPDFA` one time in the `PDF` action. Render the document with
`renderPdfE`, which gives the problems of a document that cannot
conform.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF
import Graphics.PDF.Archive
import qualified Data.ByteString.Lazy as BL

main :: IO ()
main = do
  Right ttf <- readTrueTypeFont "DejaVuSans.ttf"
  icc <- BL.readFile "sRGB.icc"
  let info = standardDocInfo { author = "A. Writer" }
      doc = do
        setPDFA (pdfa3b icc) { pdfaTitle = "Report" }
        font <- mkTrueTypeFont ttf
        page <- addPage Nothing
        drawWithPage page $ drawText $ text (PDFFont font 12) 50 350 "A PDF/A-3b document"
  case renderPdfE info (PDFRect 0 0 600 400) doc of
    Left problems -> mapM_ putStrLn problems
    Right bytes -> BL.writeFile "pdfa.pdf" bytes
```

`setPDFA` adds the XMP metadata, the output intent with the ICC profile,
and the identifier of the file.

## Attach a file

`embedAssociatedFile` embeds a file and associates it with the document.
Give the name, the MIME type and the bytes of the file.

```haskell
_ <- embedAssociatedFile (associatedFile "data.csv" "text/csv" csvBytes)
       { afRelationship = Data, afDescription = "The data of the report" }
```

| Field of `AssociatedFile` | Meaning |
|---------------------------|---------|
| `afName` | The name of the file |
| `afMimeType` | The MIME type. A PDF/A document must have it |
| `afRelationship` | `Source`, `Data`, `Alternative`, `Supplement` or `Unspecified` |
| `afDescription` | A description. Empty for none |
| `afCreationDate`, `afModDate` | PDF dates, for example `D:20261106120000+01'00'` |
| `afContents` | The bytes of the file |

A document that is not PDF/A can have attached files too. A PDF/A-2
document cannot.

## Make a Factur-X or ZUGFeRD invoice

A Factur-X invoice is a PDF/A-3 document with the XML of the invoice.
Attach the XML as `factur-x.xml`, and add the Factur-X metadata with the
conformance level of the invoice.

```haskell
invoice :: BL.ByteString -> BL.ByteString -> PDF ()
invoice icc xml = do
  setPDFA (pdfa3b icc) { pdfaTitle = "Invoice 42", pdfaExtensions = [facturXExtension "BASIC"] }
  _ <- embedAssociatedFile (associatedFile "factur-x.xml" "text/xml" xml) { afRelationship = Alternative }
  ...
```

The levels are `MINIMUM`, `BASIC WL`, `BASIC`, `EN 16931` and
`EXTENDED`. `facturXExtensionFor` sets the document type, the file name
and the version too.

HPDF does not make and does not check the XML of the invoice.

## Add your own metadata

`pdfaExtensions` takes a list of `XMPExtension`: an XMP schema with
properties that have a text value. HPDF writes the properties in the
metadata, with the description of the schema that PDF/A needs.

```haskell
let project = XMPExtension
      { xmpSchemaName = "Project schema"
      , xmpNamespace = "http://example.org/project/1.0/"
      , xmpPrefix = "prj"
      , xmpProperties =
          [XMPProperty "Reference" "Text" "external" "The reference of the project" "P-42"]
      }
setPDFA (pdfa3b icc) { pdfaExtensions = [project] }
```

The fields of `XMPProperty` are the name, the value type, the category
(`external` or `internal`), the description and the value.

## Make a PDF/A-2b document

```haskell
setPDFA (pdfa3b icc) { pdfaPart = 2 }
```

## Use a CMYK or a gray profile

The ICC profile can be an RGB, a CMYK or a gray profile. The profile
decides the colours that the document can use:

| Profile | Colours and images that the document can use |
|---------|-----------------------------------------------|
| RGB | `Rgb`, `Hsv`, `Gray`, RGB images |
| CMYK | `Cmyk`, `Gray`, CMYK images |
| Gray | `Gray` |

For a profile that is not sRGB, set `pdfaOutputCondition` to the
identifier of its output condition.

## Find the problems

A PDF/A document with a problem is not written. `renderPdfE` gives the
list of the problems. For example, a standard font gives:

```
PDF/A: the font Helvetica is not embedded; use an embedded (TrueType) font
```

`writePdf` raises an exception, and writes no file. The full list is in
[Problems of a document](../reference/problems.md).

HPDF does not check all the rules of PDF/A. Check the result with a
validator, for example veraPDF.

## Related

- [Make a tagged PDF document](make-tagged-pdf.md): PDF/A-2a and
  PDF/A-3a.
- [PDF/A, PDF/UA and tagged PDF](../explanation/standards.md)
- `cabal run HPDF-PDFA-Demo` writes `pdfa.pdf`: see
  [Demo programs](../reference/demos.md).
