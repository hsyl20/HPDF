# Use Unicode text with a TrueType font

The standard fonts for text have only the characters of the MacRoman
encoding. This guide shows how to write other scripts (Greek, Cyrillic,
Latin Extended) with a TrueType font that is embedded in the document.

## Embed a font

Read the font file in `IO`, and make the font in the `PDF` action.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF

main :: IO ()
main = do
  Right ttf <- readTrueTypeFont "DejaVuSans.ttf"
  writePdf "unicode.pdf" standardDocInfo (PDFRect 0 0 600 400) $ do
    font <- mkTrueTypeFont ttf
    page <- addPage Nothing
    drawWithPage page $
      drawText $ text (PDFFont font 12) 50 350 "Ça déçoit · Καλημέρα · Привіт"
```

The font is an `AnyFont`: use it as a standard font, with `text`,
`displayText` and the typesetting functions.

`parseTrueTypeFont` reads a font from bytes that are in memory.

## Embed the whole font

By default, the document has only the glyphs that it shows (a subset of
the font). To embed the whole font file:

```haskell
font <- mkTrueTypeFontWith EmbedWhole ttf
```

## Find the characters that a font does not have

A character with no glyph in the font is not shown correctly.
`trueTypeCharacters` gives the characters that the font has.

```haskell
missing :: TrueTypeFontData -> T.Text -> [Char]
missing ttf t = filter (`notElem` trueTypeCharacters ttf) (T.unpack t)
```

## Use the font in a `PDFT` action

`mkTrueTypeFont` is a `PDF` action. In `PDFT m`, lift it:

```haskell
font <- liftPDF (mkTrueTypeFont ttf)
```

## Limits

- Only TrueType outlines are accepted. An OpenType font with CFF
  outlines gives `Left`.
- There is no shaping: one character is one glyph. Scripts that need
  shaping (Arabic, Indic scripts) do not render correctly.
- There is no kerning.
- A control character and a soft hyphen (U+00AD) show no glyph.

## Related

- [Fonts](../explanation/fonts.md): how the font is written in the
  document.
- [Make a PDF/A document](make-pdfa.md): PDF/A needs embedded fonts.
- `cabal run HPDF-Unicode-Demo` writes `unicode.pdf`: see
  [Demo programs](../reference/demos.md).
