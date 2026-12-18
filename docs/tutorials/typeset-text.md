# Typeset text

In this tutorial, you typeset paragraphs. HPDF breaks the lines,
justifies the text and hyphenates the words. Then you put the text in
two columns and on a second page.

Do [Make your first document](first-document.md) first. Use the same
project, and add `text` to its `build-depends`.

## 1. Write a story

A text is a value of the typesetting monad `TM`. It does not have a
position: you give the position when you display the text.

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Graphics.PDF
import qualified Data.Text as T

type Story = TM StandardParagraphStyle StandardStyle ()

lorem :: T.Text
lorem = "Lorem ipsum dolor sit amet, consectetur adipisicing elit, sed do \
        \eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim \
        \ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut \
        \aliquip ex ea commodo consequat. "

story :: StandardStyle -> StandardStyle -> Story
story normal bold = do
  setJustification FullJustification
  paragraph $ do
    setStyle bold
    txt "The first paragraph. "
    setStyle normal
    txt lorem
  glue 8 0.33 0
  paragraph $ do
    txt "The second paragraph."
    forceNewLine
    txt "A new line in the same paragraph. "
    txt lorem
```

- `paragraph` makes a paragraph. `txt` adds text to the paragraph.
- `setStyle` changes the style of the text that follows.
- `forceNewLine` starts a new line.
- `glue 8 0.33 0` between two paragraphs is a vertical space of 8
  points. The space can become larger: the second number is how much.
- `setJustification` sets the alignment: `FullJustification`,
  `LeftJustification`, `RightJustification` or `Centered`.

`StandardStyle` and `StandardParagraphStyle` are the styles that HPDF
supplies. A `StandardStyle` is a font, a stroke colour and a fill
colour.

## 2. Display the story in a rectangle

```haskell
main :: IO ()
main = do
  Right times <- mkStdFont Times_Roman
  Right timesBold <- mkStdFont Times_Bold
  let normal = Font (PDFFont times 11) black black
      bold = Font (PDFFont timesBold 11) black black
      a4 = PDFRect 0 0 595 842
      one = Rectangle (50 :+ 600) (545 :+ 790)
  writePdf "typeset.pdf" standardDocInfo a4 $ do
    page1 <- addPage Nothing
    drawWithPage page1 $
      displayFormattedText one NormalParagraph normal (story normal bold)
```

Run the program and open `typeset.pdf`. The two paragraphs are at the
top of the page. The lines have the same width, and the first words are
bold.

`displayFormattedText` takes the rectangle of the text, the default
paragraph style, the default text style, and the story. The text starts
at the top of the rectangle.

## 3. Put a long text in two columns

`displayFormattedText` does not draw the text that does not fit in its
rectangle. `displayFormattedTextIn` takes a list of rectangles. It fills
the rectangles in order, and it returns the boxes that did not fit.

Add two rectangles and a long story to the `let`:

```haskell
      left = Rectangle (50 :+ 300) (287 :+ 560)
      right = Rectangle (307 :+ 300) (545 :+ 560)
      long = mapM_ (const (story normal bold >> glue 8 0.33 0)) [1 :: Int .. 6]
```

Add this after the first drawing:

```haskell
    ((), rest) <- drawWithPage page1 $
      displayFormattedTextIn [left, right] NormalParagraph normal long
```

Run the program. The long story fills the left column, then the right
column. The end of the story is not on the page: it is in `rest`.

## 4. Continue on the next page

`displayBoxes` draws boxes in a list of rectangles. Give it `rest`:

```haskell
    page2 <- addPage Nothing
    rest' <- drawWithPage page2 $
      displayBoxes NormalParagraph [one, left, right] rest
    if null rest' then return () else error "the text needs a third page"
```

Run the program. The story continues on the second page, at the line
where it stopped. A paragraph that is cut between two rectangles is not
started again.

## What you learned

- A story is a value of `TM`: paragraphs, text, styles and glue.
- `displayFormattedText` displays a story in one rectangle.
- `displayFormattedTextIn` and `displayBoxes` display a story in more
  than one rectangle, and return the boxes that did not fit.

## Next steps

- [Change a PDF file](change-a-file.md): the next tutorial.
- [Flow text in columns and pages](../how-to/flow-text.md): a loop that
  adds pages until the text ends.
- [The typesetting model](../explanation/typesetting.md): boxes, glue
  and your own styles.
