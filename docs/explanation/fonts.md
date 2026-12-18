# Fonts

HPDF has three kinds of fonts. This page explains what each kind is, how
it is written in the document, and why the kinds have different limits.

## Three kinds of fonts

| Kind | Where the font program is | Made in |
|------|---------------------------|---------|
| Standard 14 fonts | In the viewer | `IO` (`mkStdFont`) |
| Type 1 fonts | In the document | `IO`, then `PDF` (`mkType1Font`) |
| TrueType fonts | In the document | `IO`, then `PDF` (`mkTrueTypeFont`) |

All three give an `AnyFont`. The text and typesetting functions work
with each kind in the same way, through the `IsFont` class. This class
gives the metrics of the font, and the glyph of each character.

## Standard fonts: small, but limited

Each PDF viewer supplies the 14 standard fonts, or fonts with the same
metrics. The document has only the name of the font. HPDF has the
metrics of the fonts (AFM files), and does not need a font file.

A document with standard fonts is small, and it needs no font. But:

- The font is not in the document. The viewer can use a different font
  with the same metrics, thus the look can change. PDF/A and PDF/UA
  forbid such fonts for this reason.
- A text string has one byte for each glyph, thus a font shows 256
  glyphs at most. HPDF writes these fonts with the MacRoman encoding of
  PDF, except Symbol and ZapfDingbats. A font has only the characters of
  its encoding: with MacRoman, `é` and `œ`, but not `ý` or `€`.

## Embedded fonts: the same look everywhere

A Type 1 or TrueType font program is in the document, thus each viewer
shows the same glyphs.

A font program is an object of the document. This is why you make the
font in the `PDF` action: the action adds the object, and gives you a
font that refers to it. The object is written one time, and all the
pages share it.

## TrueType fonts and Unicode

A TrueType font is written as a composite font (Type 0, with a
CIDFontType2 descendant and the Identity-H encoding). A text string has
two bytes for each glyph: the number of the glyph in the font. A font
can thus show all its glyphs, and not only 256.

Two consequences:

- The bytes of the text are glyph numbers, and not characters. To copy
  or to search the text, a viewer needs a table from glyphs to
  characters. HPDF writes it: the ToUnicode CMap.
- The word spacing operator of PDF applies only to codes of one byte.
  `wordSpace` has no effect with a TrueType font. The typesetting does
  not use this operator, thus justified text is correct.

### Subsets

A font file can be large: more than 700 KB for DejaVu Sans. A document
usually shows a small part of its glyphs. By default, HPDF embeds a
subset: only the glyphs that the document shows.

The subset is made when the document is rendered, because the glyphs
that the document shows are known only then. The numbers of the glyphs
do not change, thus the page contents that are already written stay
correct. The name of the font gets a tag of six letters
(`ABCDEF+DejaVuSans`), as the standard requires for a subset.

### No shaping

HPDF maps one character to one glyph. It does not shape the text: no
ligatures, no contextual forms, no reordering. It also does not use the
kerning tables of a TrueType font.

Scripts where a character has one form are correct: Latin, Greek,
Cyrillic. Scripts that need shaping, such as Arabic and the Indic
scripts, do not render correctly.

## Encodings of Type 1 fonts

A Type 1 font names its glyphs (`a`, `eacute`). An encoding maps the
glyph names to characters. HPDF uses the Adobe standard encoding by
default. You can give another encoding, for example for a font that you
changed in a font editor.

## Related

- [Write text](../how-to/write-text.md)
- [Use Unicode text with a TrueType font](../how-to/use-unicode-fonts.md)
- [Formats and limits](../reference/limits.md)
