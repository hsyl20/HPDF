# Flow text in columns and pages

This guide shows how to put a typeset text in more than one rectangle.
The rectangles can be the columns of a page, on as many pages as the
text needs.

To learn the typesetting functions first, do the tutorial
[Typeset text](../tutorials/typeset-text.md).

## Fill a list of rectangles

`displayFormattedTextIn` fills the rectangles in order. It returns the
result of the text and the boxes that did not fit.

```haskell
((), rest) <- drawWithPage page $
  displayFormattedTextIn [left, right] NormalParagraph normal story
```

`displayFormattedText` takes one rectangle. It does not draw the text
that does not fit, and it does not return it.

## Continue in another place

`displayBoxes` draws boxes in a list of rectangles, and returns the
boxes that did not fit. Use it for the next page:

```haskell
rest' <- drawWithPage page2 $ displayBoxes NormalParagraph [left, right] rest
```

A paragraph that is cut between two rectangles continues at the line
where it stopped.

## Add pages until the text ends

`getBoxes` typesets a text and gives its boxes. A loop then adds a page
while there are boxes.

```haskell
type Boxes = [VBox StandardParagraphStyle StandardStyle]

flow :: [Rectangle] -> Boxes -> PDF Int
flow columns = go 0
  where
    go n [] = return n
    go n boxes
      | n >= 1000 = error "the text needs more than 1000 pages"
      | otherwise = do
          page <- addPage Nothing
          rest <- drawWithPage page (displayBoxes NormalParagraph columns boxes)
          go (n + 1) rest

document :: StandardStyle -> PDF Int
document normal =
  flow [left, right] (getBoxes NormalParagraph normal story)
```

The result is the number of pages. The limit on the number of pages is
necessary: when a line of the text is higher than each rectangle,
`displayBoxes` returns the same boxes each time, and the loop does not
end.

## Change the line breaking

These functions are in the typesetting monad. They apply to the
paragraphs that follow.

| Function | Effect |
|----------|--------|
| `setJustification` | Sets the alignment of the lines |
| `setFirstPassTolerance`, `setSecondPassTolerance` | Set how bad a line can be, in the first pass and in the second pass of the line breaking |
| `setHyphenPenaltyValue`, `setHyphenDemerit` | Set the cost of a hyphen, and of two hyphens in sequence |
| `setLinePenalty`, `setFitnessDemerit` | Set the cost of a line, and of two lines with very different spacing |
| `setBaseLineSkip`, `setLineSkip`, `setLineSkipLimit` | Set the distance between the lines |
| `setWritingSystem` | Sets the hyphenation: `Latin` with a hyphenator of the `hyphenation` package, or `UnknownWritingSystem` for no hyphenation |

`Latin` and `UnknownWritingSystem` are in
`Graphics.PDF.Typesetting.WritingSystem`. `Graphics.PDF` does not export
this module: import it. The default is `Latin` with the hyphenator of
American English.

In a paragraph:

- `forceNewLine` starts a new line.
- `kern` adds a space where the line cannot break.
- `addPenalty` makes a break more or less probable at a place.
- A soft hyphen (U+00AD) in the text is a place where the line can
  break.

## Put a drawing in a line

A drawing can be a box of a line, like a letter. `mkDrawBox` makes a box
from a `Draw` action, and `addBox` adds it with its width, height and
descent.

```haskell
paragraph $ do
  txt "A red square "
  addBox (mkDrawBox (fillColor red >> fill (Rectangle (0 :+ 0) (8 :+ 8)))) 8 8 0
  txt " in a line."
```

## Fill a container by hand

`displayBoxes` uses containers. You can use them directly when you need
the height of the text that was put in a rectangle.

```haskell
let boxes = getBoxes NormalParagraph normal story
    container = mkContainer 50 790 495 400 0
    (draw, filled, rest) = fillContainer (defaultVerState NormalParagraph) container boxes
    Rectangle (x0 :+ y0) (x1 :+ y1) = containerContentRectangle filled
```

`mkContainer` takes the x and y of the top left corner, the width, the
height and a tolerance. A paragraph does not start when the content ends
nearer to the bottom of the container than the tolerance. `draw` is the
`Draw` action of the text, and `rest` is the list of the boxes that did
not fit.

## Related

- [The typesetting model](../explanation/typesetting.md)
- [Write text](write-text.md): a label next to a point.
