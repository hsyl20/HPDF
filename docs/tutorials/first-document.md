# Make your first document

In this tutorial, you make a PDF document with two pages. The document
has shapes, text and an outline. You need GHC and cabal.

## 1. Make a project

This documentation is for HPDF 1.9. When Hackage does not have this
version, the project must take HPDF from its repository.

Make a directory with these three files.

`cabal.project`:

```cabal
packages: .

source-repository-package
  type: git
  location: https://github.com/hsyl20/HPDF.git
```

`first.cabal`:

```cabal
cabal-version: 2.4
name:          first
version:       0.1

executable first
  main-is:          First.hs
  build-depends:    base, HPDF
  default-language: Haskell2010
```

`First.hs`:

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Graphics.PDF

main :: IO ()
main = do
  let a4 = PDFRect 0 0 595 842
  writePdf "first.pdf" standardDocInfo a4 $ do
    _ <- addPage Nothing
    return ()
```

Run the program:

```
$ cabal run first
```

The program writes `first.pdf`. Open the file in a PDF viewer. You see
one empty page.

- `writePdf` renders a document and writes the file.
- `standardDocInfo` is the default information of a document.
- `PDFRect 0 0 595 842` is the default size of the pages. The unit is
  the point: 1/72 inch. This size is A4.
- The last argument is a `PDF` action. It builds the document.
- `addPage Nothing` adds a page that has the default size.

## 2. Draw shapes

Replace the `PDF` action with this one:

```haskell
  writePdf "first.pdf" standardDocInfo a4 $ do
    page1 <- addPage Nothing
    drawWithPage page1 $ do
      strokeColor (Rgb 0.8 0 0)
      setWidth 2
      stroke (Rectangle (50 :+ 600) (250 :+ 720))
      fillColor (Rgb 0.2 0.4 0.8)
      fill (Circle 400 660 60)
```

Run the program again. The page has a red rectangle and a blue disc.

- `drawWithPage` draws on a page. Its second argument is a `Draw`
  action.
- The origin of the coordinates is the bottom left corner of the page.
  The y axis goes up.
- A point is a complex number: `50 :+ 600` is the point with x = 50 and
  y = 600.
- `stroke` draws the outline of a shape. `fill` paints the inside.

## 3. Write text

Text needs a font. The 14 standard fonts of PDF are always available.
Get a font before `writePdf`, and draw a line of text:

```haskell
main :: IO ()
main = do
  Right helvetica <- mkStdFont Helvetica
  let a4 = PDFRect 0 0 595 842
  writePdf "first.pdf" standardDocInfo a4 $ do
    page1 <- addPage Nothing
    drawWithPage page1 $ do
      drawText $ text (PDFFont helvetica 24) 50 770 "My first document"
      strokeColor (Rgb 0.8 0 0)
      setWidth 2
      stroke (Rectangle (50 :+ 600) (250 :+ 720))
      fillColor (Rgb 0.2 0.4 0.8)
      fill (Circle 400 660 60)
```

`PDFFont helvetica 24` is the font at a size of 24 points. `text` writes
one line at a position. The `OverloadedStrings` extension makes the
string a `Text` value.

## 4. Add a second page and transformations

Add this after the drawing of the first page:

```haskell
    page2 <- addPage Nothing
    drawWithPage page2 $ do
      drawText $ text (PDFFont helvetica 12) 50 770 "This is the second page."
      withNewContext $ do
        applyMatrix (translate (300 :+ 400))
        applyMatrix (rotate (Degree 30))
        fillColor (Rgb 0.9 0.7 0.1)
        fill (Rectangle ((-60) :+ (-40)) (60 :+ 40))
```

The second page has a rectangle that is turned by 30 degrees.

- `applyMatrix` changes the coordinates of the drawings that follow.
- `withNewContext` saves the graphics state, and restores the state
  after its drawing. The transformations and the colours do not go out
  of it.

## 5. Add an outline and information

An outline is the table of contents that a viewer shows in a panel.
`newSection` adds an entry that goes to the last page. Give the document
an author and a title too. This is the full program:

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Graphics.PDF

main :: IO ()
main = do
  Right helvetica <- mkStdFont Helvetica
  let a4 = PDFRect 0 0 595 842
      info = standardDocInfo { author = "A. Writer", documentTitle = "My first document" }
  writePdf "first.pdf" info a4 $ do
    page1 <- addPage Nothing
    newSection "Shapes" Nothing Nothing $
      drawWithPage page1 $ do
        drawText $ text (PDFFont helvetica 24) 50 770 "My first document"
        strokeColor (Rgb 0.8 0 0)
        setWidth 2
        stroke (Rectangle (50 :+ 600) (250 :+ 720))
        fillColor (Rgb 0.2 0.4 0.8)
        fill (Circle 400 660 60)
    page2 <- addPage Nothing
    newSection "A second page" Nothing Nothing $
      drawWithPage page2 $ do
        drawText $ text (PDFFont helvetica 12) 50 770 "This is the second page."
        withNewContext $ do
          applyMatrix (translate (300 :+ 400))
          applyMatrix (rotate (Degree 30))
          fillColor (Rgb 0.9 0.7 0.1)
          fill (Rectangle ((-60) :+ (-40)) (60 :+ 40))
```

Run the program, and open the outline panel of the viewer. The panel has
two entries. Each entry goes to its page.

## What you learned

- A `PDF` action builds a document, and `writePdf` writes the file.
- `addPage` adds a page, and `drawWithPage` draws on the page.
- A `Draw` action has shapes, colours, text and transformations.
- `newSection` makes the outline.

Keep `first.pdf`: the third tutorial uses the file.

## Next steps

- [Typeset text](typeset-text.md): the next tutorial.
- [Draw graphics](../how-to/draw-graphics.md): more shapes and styles.
- [The builder and the files](../explanation/builder-and-files.md): how
  the `PDF` and `Draw` actions work together.
