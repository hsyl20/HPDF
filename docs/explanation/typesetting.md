# The typesetting model

HPDF typesets text as TeX does: with boxes, glue and penalties. This
page explains the model, and how the styles fit in it.

## Two ways to write text

A `PDFText` action writes text at a position that you give. You decide
where each line starts. This is sufficient for a label or a title.

For paragraphs, you want HPDF to decide where the lines break. This is
the task of the typesetting monad `TM`.

## Boxes, glue and penalties

The typesetting sees a paragraph as a list of items.

| Item | What it is |
|------|------------|
| Box | Something with a width, a height and a descent that cannot be cut: a glyph, or a drawing |
| Glue | A space with a natural size, which can become larger or smaller |
| Kern | A space with a fixed size, where the line cannot break |
| Penalty | A place where the line can break, with a cost |

`glue 8 0.33 0` is a glue of 8 points with a dilatation factor of 0.33
and a compression factor of 0. The space between two words is a glue.
To justify a line, the typesetting makes the glue of the line larger or
smaller.

A box can be any drawing. `mkDrawBox` makes a box from a `Draw` action,
and the box goes in a line as a letter does.

## Line breaking

HPDF does not fill a line and then start the next one. It looks at the
full paragraph, and it chooses the set of breaks with the lowest total
cost. This is the algorithm of Knuth and Plass, which TeX uses.

The cost of a line depends on how much its glue changes. Penalties add
to the cost: for example, a break at a hyphen costs more than a break at
a space. The settings of the typesetting monad
(`setFirstPassTolerance`, `setHyphenPenaltyValue`, `setLinePenalty`)
have the names and the meanings of the TeX parameters.

Hyphenation uses the patterns of the `hyphenation` package. A soft
hyphen in the text is also a possible break.

## Horizontal and vertical mode

The same items exist in two directions.

- In a paragraph (`Para`), the items are side by side: glyphs, word
  spaces, kerns. This is the horizontal mode.
- In the typesetting monad (`TM`), the items are one above the other:
  paragraphs, and vertical glue between them. This is the vertical mode.

`MonadStyle` is the class of the two monads. `addBox`, `glue` and
`unstyledGlue` work in each mode. This is why `glue 8 0.33 0` is a
vertical space between two paragraphs, and a horizontal space in a
paragraph.

The result of a text is a list of vertical boxes (`VBox`). A container
puts them in a rectangle, from the top, until the rectangle is full.
The boxes that stay are the input of the next container. Text in columns
and on many pages is built on this.

## Styles

A style says how the text looks. There are two kinds.

- A **text style** (the `Style` class) gives the font, the colours and
  the spacing of a sequence of words. It can also draw. `sentenceStyle`
  and `wordStyle` get the rectangle of a sentence or of a word. They can
  draw a background or a frame.
- A **paragraph style** (the `ParagraphStyle` class) gives the geometry
  of a paragraph: the width and the position of each line. A paragraph
  style can thus set text in a circle or around a figure. It can also
  draw around the paragraph.

`StandardStyle` and `StandardParagraphStyle` are sufficient for plain
text. For other effects, make your own types and their instances.
`Test/test.hs` has examples.

### Why styles are compared with `ComparableStyle`

The typesetting groups the glyphs that have the same style in one
sequence, and writes the sequence with one font selection.

A style can have data that does not change the layout. Examples are the
colour of a frame, and a state that changes from word to word. Two such
styles are different values, but their text has the same font and the
same size. `isSameStyleAs` compares only what counts for the layout.
This is why the class is not `Eq`.

## Related

- [Typeset text](../tutorials/typeset-text.md)
- [Flow text in columns and pages](../how-to/flow-text.md)
