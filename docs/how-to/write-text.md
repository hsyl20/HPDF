# Write text

This guide shows how to get a font and how to write text at a position.
For paragraphs, see [Flow text in columns and pages](flow-text.md).

## Get a standard font

The 14 standard fonts need no file: HPDF has their metrics. `mkStdFont`
is an `IO` action that gives an `Either`.

```haskell
Right helvetica <- mkStdFont Helvetica
```

| Family | Names |
|--------|-------|
| Helvetica | `Helvetica`, `Helvetica_Bold`, `Helvetica_Oblique`, `Helvetica_BoldOblique` |
| Times | `Times_Roman`, `Times_Bold`, `Times_Italic`, `Times_BoldItalic` |
| Courier | `Courier`, `Courier_Bold`, `Courier_Oblique`, `Courier_BoldOblique` |
| Symbols | `Symbol`, `ZapfDingbats` |

A standard font is not embedded in the document. `Symbol` and
`ZapfDingbats` have their own characters. The other fonts have only the
characters of the MacRoman encoding of PDF: for example, they have `é`
and `œ`, and they do not have `ý` or `€`. For other characters, or for
PDF/A, see
[Use Unicode text with a TrueType font](use-unicode-fonts.md).

## Write one line

`text` writes one line at a position. `PDFFont` is a font and a size.

```haskell
oneLine :: AnyFont -> Draw ()
oneLine font = drawText $ text (PDFFont font 12) 50 350 "One line of text"
```

The position is the start of the baseline of the text.

## Control the text

A `PDFText` action gives more control. `drawText` runs it in a `Draw`
action.

```haskell
textObject :: AnyFont -> Draw ()
textObject font = do
  let f = PDFFont font 12
  drawText $ do
    setFont f
    textStart 50 300
    leading (getHeight font 12)
    renderMode FillText
    displayText "The first line"
    startNewLine
    charSpace 2
    displayText "The second line, with more space"
```

| Function | Effect |
|----------|--------|
| `setFont` | Sets the font and the size |
| `textStart` | Sets the position of the first line |
| `leading` | Sets the distance between two lines |
| `startNewLine` | Goes to the next line |
| `displayText` | Shows a text |
| `charSpace`, `wordSpace` | Add space between the characters, between the words |
| `textScale` | Sets the horizontal scale, in percent |
| `rise` | Moves the baseline up or down |
| `renderMode` | Fills, strokes or hides the text, or adds it to the clip path |
| `setTextMatrix` | Sets the matrix of the text |

`wordSpace` has no effect with a TrueType font: the operator of PDF
applies only to fonts with codes of one byte.

The text has the fill colour and the stroke colour of the graphics
state. Set them with `fillColor` and `strokeColor` before `drawText`.

## Measure a text

`textWidth` gives the width of a text. `getHeight` and `getDescent` give
the height and the descent of a font at a size.

```haskell
  let t = "Underlined"
  drawText $ text f 50 250 t
  stroke (Line 50 248 (50 + textWidth f t) 248)
```

## Put a label next to a point

`drawTextBox` typesets a small text and puts its box next to a point.
The orientation gives the place of the box.

| Orientation | The box is |
|-------------|------------|
| `N` | Below the point, and centred on it |
| `S` | Above the point, and centred on it |
| `E`, `W` | On the right or on the left of the point, at the same height |
| `NE`, `NW` | Below the point, on the right or on the left |
| `SE`, `SW` | Above the point, on the right or on the left |

```haskell
label :: AnyFont -> Draw ()
label font = do
  let style = Font (PDFFont font 10) black black
      (box, draw) = drawTextBox 300 200 150 100 N NormalParagraph style $
        paragraph (txt "A label below the point (300, 200)")
  draw
  strokeColor red
  stroke box
```

The arguments are the point, the maximum width and height, the
orientation, the two styles and the text. The result is the rectangle
of the box and the drawing.

## Use a Type 1 font

A Type 1 font has two files: the font program (PFB) and its metrics
(AFM). The font is embedded in the document.

```haskell
main :: IO ()
main = do
  Right structure <- readType1Font "font.pfb" "font.afm"
  writePdf "type1.pdf" standardDocInfo (PDFRect 0 0 600 400) $ do
    font <- mkType1Font structure
    page <- addPage Nothing
    drawWithPage page $ drawText $ text (PDFFont font 12) 50 350 "A Type 1 font"
```

`readType1FontWithEncoding` reads the font with an encoding that you
give: `AdobeStandardEncoding`, `ZapfDingbatsEncoding`, or
`OtherEncoding` with a map from glyph names to characters.
`unionEncodings` joins two encodings. `parseAfmData` and
`mkType1FontStructure` do the same work from bytes that are in memory.

## Related

- [Fonts](../explanation/fonts.md): the kinds of fonts and their limits.
- [Typeset text](../tutorials/typeset-text.md)
