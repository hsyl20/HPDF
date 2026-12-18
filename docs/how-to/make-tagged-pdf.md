# Make a tagged PDF document

A tagged PDF document has a structure tree: headings, paragraphs, lists,
tables and figures. A screen reader reads the content in the order of
the tree. This guide shows how to tag a document, and how to make it
PDF/UA-1 or PDF/A level A.

The functions are in `Graphics.PDF.Structure`. `Graphics.PDF` does not
export this module, because its type names are short (`P`, `H1`, `L`).
Import the two modules:

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF hiding (Note)
import Graphics.PDF.Structure
```

`Note` is also the name of an icon of a text annotation, thus hide the
one that you do not use.

## Tag the content

`newStructElement` makes an element of the tree, under a parent. `tagged`
draws the content of an element.

```haskell
doc :: AnyFont -> PDF ()
doc font = do
  root <- newStructElement Document defaultStructOptions Nothing
  title <- newStructElement H1 defaultStructOptions (Just root)
  para <- newStructElement P defaultStructOptions (Just root)
  page <- addPage Nothing
  drawWithPage page $ do
    tagged title $ drawText (text (PDFFont font 16) 50 350 "Title")
    tagged para $ drawText (text (PDFFont font 10) 50 320 "A paragraph.")
```

- The children of an element are in the order of the program.
- An element can have content on more than one page: call `tagged` with
  the same element on each page.
- Use `tagged` in the drawing of a page. In a form XObject, tag the
  `drawXObject` and not the content of the form.

## Mark the content that is not in the structure

A page number, a header or a decoration is an artifact. A screen reader
does not read it.

```haskell
artifact ArtifactFooter $ drawText (text (PDFFont font 8) 290 20 "1")
artifact ArtifactLayout $ stroke (Line 50 340 550 340)
```

The kinds are `ArtifactPagination`, `ArtifactHeader`, `ArtifactFooter`,
`ArtifactWatermark`, `ArtifactLayout`, `ArtifactPage` and
`ArtifactOther`.

## Give a figure an alternative text

```haskell
figure <- newStructElement Figure defaultStructOptions
  { structAlt = Just "A blue square", structAttributes = [BBox 300 100 380 180] } (Just root)
drawWithPage page $
  tagged figure $ do
    fillColor (Rgb 0.2 0.4 0.8)
    fill (Rectangle (300 :+ 100) (380 :+ 180))
```

| Field of `StructOptions` | Use |
|--------------------------|-----|
| `structTitle` | A title of the element |
| `structLanguage` | The language of the content, for example `fr-FR` |
| `structAlt` | A text that replaces the content: a figure, a formula |
| `structActualText` | The text of the content, for example for a hyphenated word |
| `structExpansion` | The expansion of an abbreviation |
| `structAttributes` | `Scope`, `RowSpan`, `ColSpan`, `Numbering`, `BBox` |

## Make a list

A list (`L`) has items (`LI`). Each item has a label (`Lbl`) and a body
(`LBody`).

```haskell
list <- newStructElement L defaultStructOptions { structAttributes = [Numbering ListDecimal] } (Just root)
forM_ (zip [1 :: Int ..] ["First", "Second"]) $ \(i, t) -> do
  item <- newStructElement LI defaultStructOptions (Just list)
  label <- newStructElement Lbl defaultStructOptions (Just item)
  body <- newStructElement LBody defaultStructOptions (Just item)
  let y = 300 - 14 * fromIntegral i
  drawWithPage page $ do
    tagged label $ drawText (text (PDFFont font 10) 50 y (T.pack (show i ++ ".")))
    tagged body $ drawText (text (PDFFont font 10) 66 y t)
```

## Make a table

A table (`Table`) has rows (`TR`). A row has header cells (`TH`) and
data cells (`TD`). Give each header cell its scope.

```haskell
table <- newStructElement Table defaultStructOptions (Just root)
forM_ (zip [0 :: Int ..] [["Type", "Tag"], ["Heading", "H1"]]) $ \(r, cells) -> do
  row <- newStructElement TR defaultStructOptions (Just table)
  forM_ (zip [0 :: Int ..] cells) $ \(c, t) -> do
    cell <- if r == 0
      then newStructElement TH defaultStructOptions { structAttributes = [Scope ScopeColumn] } (Just row)
      else newStructElement TD defaultStructOptions (Just row)
    drawWithPage page $
      tagged cell $ drawText (text (PDFFont font 10) (50 + 100 * fromIntegral c) (200 - 16 * fromIntegral r) t)
```

## Tag a link

Put a link in a `Link` element, with the text of the link. Make the
element after the text that comes before it in the paragraph.

```haskell
link <- newStructElement Link defaultStructOptions (Just para)
drawWithPage page $ do
  tagged link $ drawText (text (PDFFont font 10) 150 120 "page 1")
  taggedAnnotation link (PDFLink "Go to the first page" [148, 116, 186, 132] firstPage 0 300 False)
```

Use `taggedAnnotation` in place of `newAnnotation`.

## Use your own types

`Custom` makes a type of the document, with the standard type that it
is. HPDF writes the role map.

```haskell
remark <- newStructElement (Custom "Remark" Note) defaultStructOptions (Just root)
```

## Give the text of a ligature or of a hyphenated word

`actualText` gives the text that a tool extracts, when it is not the
text of the glyphs.

```haskell
tagged para $ actualText "document" $ drawText (text (PDFFont font 10) 50 300 "docu-")
```

## Make a PDF/UA-1 document

Call `setPDFUA` one time. The document also needs a title, a language
and embedded fonts.

```haskell
main :: IO ()
main = do
  Right ttf <- readTrueTypeFont "DejaVuSans.ttf"
  let info = standardDocInfo { documentTitle = "Report", documentLanguage = "en-GB" }
  case renderPdfE info (PDFRect 0 0 600 400) (setPDFUA >> mkTrueTypeFont ttf >>= doc) of
    Left problems -> mapM_ putStrLn problems
    Right bytes -> BL.writeFile "tagged.pdf" bytes
```

`renderPdfE` gives the problems that HPDF finds. Examples are content
that is not tagged and is not an artifact, a figure with no alternative
text, and headings that skip a level.

## Make a PDF/A-2a or PDF/A-3a document

Set the conformance level to A. The document must be tagged in the same
way.

```haskell
setPDFA (pdfa3b icc) { pdfaConformance = "A" }
```

A document can be PDF/A level A and PDF/UA-1.

## Limits

- HPDF cannot tag a signature field. A PDF/UA document cannot be signed.
- An encrypted PDF/UA document must have the permission
  `permExtractForAccessibility`.

## Related

- [PDF/A, PDF/UA and tagged PDF](../explanation/standards.md)
- [Read the structure tree of a file](read-structure-of-a-file.md)
- `cabal run HPDF-Tagged-Demo` writes a PDF/A-3a and PDF/UA-1 document
  that veraPDF validates: see [Demo programs](../reference/demos.md).
