# Build large documents

This guide shows how to keep the memory low for a document with many
pages. It also shows how to do other effects while you build a document,
and how to build a document in steps.

In the examples, `rect` is the default size of the pages: a `PDFRect`.

## Use less memory

`drawWithPage` is lazy: the document keeps each drawing until it is
rendered. For a document with many pages, use `drawWithPage'`. It
evaluates the drawing to bytes immediately.

```haskell
manyPages :: AnyFont -> PDF ()
manyPages font =
  forM_ [1 :: Int .. 1000] $ \n -> do
    page <- addPage Nothing
    drawWithPage' page $
      drawText $ text (PDFFont font 12) 50 350 (T.pack ("Page " ++ show n))
```

In tests with 300 pages of text, `drawWithPage'` needed 2 to 8 times
less memory than `drawWithPage`. The difference increases with the
quantity of text on a page.

A drawing of `drawWithPage'` cannot use a value that depends on its
result, or on the result of a later drawing. See
[Drawings and memory](../explanation/drawings-and-memory.md).

## Write the total number of pages

A lazy drawing can use a value that the program computes after it. Build
the document with `stepPDF`, and use the result in the drawings:

```haskell
totalPages :: AnyFont -> BL.ByteString
totalPages font = buildPdf builder
  where
    (total, builder) = stepPDF (go 1) (emptyPdfBuilder standardDocInfo rect)
    go :: Int -> PDF Int
    go n = do
      page <- addPage Nothing
      drawWithPage page $
        drawText $ text (PDFFont font 10) 280 20 (T.pack (show n ++ " / " ++ show total))
      if n < 5 then go (n + 1) else return n
```

Use `drawWithPage` for the drawings that show the total. With
`drawWithPage'`, the program fails with `<<loop>>` when the total depends
on the result of this drawing or of a later drawing. An example is a
drawing that returns the text that did not fit, in a program that adds
pages until the text ends.

## Do other effects while you build the document

`PDF` is pure: it is `PDFT Identity`. To read files or to do other
effects in the middle of the document, use `PDFT` on your monad, with
`writePdfT` or `renderPdfT`.

```haskell
import Control.Monad.IO.Class (liftIO)

withEffects :: IO ()
withEffects =
  writePdfT "effects.pdf" standardDocInfo rect $ do
    Right jpeg <- liftIO (readJpegFile "logo.jpg")
    image <- createPDFJpeg jpeg
    page <- addPage Nothing
    drawWithPage page (drawXObject image)
```

Most functions work in `PDFT m` for each monad `m`. Some are `PDF`
actions: `mkTrueTypeFont`, `setPDFA`, `embedAssociatedFile`. Use
`liftPDF` for them:

```haskell
font <- liftPDF (mkTrueTypeFont ttf)
```

`liftPDF` is the method of the `MonadPDF` class, as `liftIO` is the
method of `MonadIO`. Thus it also works in a transformer on top of
`PDFT`, such as `ReaderT` or `StateT`, without `lift`.

## Build a document in steps

A `PdfBuilder` is a plain value. `emptyPdfBuilder` makes the builder of
an empty document. `stepPDF` runs a `PDF` action on a builder and gives
the new builder. `buildPdf` renders the document of a builder.

```haskell
steps :: AnyFont -> BL.ByteString
steps font =
  let b0 = emptyPdfBuilder standardDocInfo rect
      (page, b1) = stepPDF (addPage Nothing) b0
      ((), b2) = stepPDF (drawWithPage page (drawText (text (PDFFont font 12) 50 350 "Text"))) b1
  in buildPdf b2
```

You can keep a builder between two calls, render it at any time, and
continue after that. `stepPDFT` is the same function for `PDFT m`.
`buildPdfE` gives the problems of the document as a `Left`.

## Make the file smaller, or readable by old readers

Two fields of `PDFDocumentInfo` control the size of the file. The two
are `True` in `standardDocInfo`.

| Field | Effect |
|-------|--------|
| `compressed` | The streams are compressed with zlib |
| `objectStreams` | The objects are compressed together, with a cross-reference stream (PDF 1.5). Only with `compressed` |

A reader of PDF 1.4 needs a cross-reference table:

```haskell
standardDocInfo { objectStreams = False }
```

To look at the content of a document in a text editor:

```haskell
standardDocInfo { compressed = False }
```

Share the drawings and the images that you use on many pages: see
[Add images](add-images.md).

## Related

- [Drawings and memory](../explanation/drawings-and-memory.md)
- [The rendering of a document](../explanation/rendering.md)
