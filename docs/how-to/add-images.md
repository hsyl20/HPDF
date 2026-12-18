# Add images

This guide shows how to put JPEG, PNG and raw images in a document, and
how to use the same drawing on many pages.

## Add a JPEG or a PNG image

Read the file in `IO`. Make the image object in the `PDF` action, and
draw it with `drawXObject`.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF

main :: IO ()
main = do
  Right jpeg <- readJpegFile "logo.jpg"
  Right png <- readPngFile "icon.png"
  writePdf "images.pdf" standardDocInfo (PDFRect 0 0 600 400) $ do
    photo <- createPDFJpeg jpeg
    icon <- createPDFPng png
    page <- addPage Nothing
    drawWithPage page $ do
      drawXObject photo
      withNewContext $ do
        applyMatrix (translate (400 :+ 250))
        drawXObject icon
```

`drawXObject` draws the image at the origin of the coordinates. One
pixel is one point. Use `applyMatrix` to move and to scale the image.

- A JPEG image is not decoded: the bytes of the file go to the document.
  `readJpegDataURL` reads an image from a data URL
  (`data:image/jpeg;base64,...`).
- A PNG image keeps its transparency: an alpha channel, a palette with
  alpha values, or one transparent colour. `parsePng` reads an image
  from bytes that are in memory.
- A file that is not correct gives `Left` with a reason.

## Draw an image with a given width

`jpegBounds` and `pngBounds` give the width and the height in pixels.

```haskell
let (w, _h) = pngBounds png
drawWithPage page $ withNewContext $ do
  applyMatrix (translate (400 :+ 250))
  applyMatrix (scale (100 / fromIntegral w) (100 / fromIntegral w))
  drawXObject icon
```

The image is 100 points wide, and it keeps its proportions.

## Add an image from pixels

`createPDFRawImageFromARGB` makes an image from a vector of pixels. Each
pixel is a 32-bit word: `0x00RRGGBB`. The alpha byte is not used.

```haskell
import qualified Data.Vector.Unboxed as U

let pixels = U.generate (64 * 64) (\i -> if even (i `div` 8) then 0x00FF0000 else 0x000000FF)
raw <- createPDFRawImageFromARGB 64 64 False pixels
```

The arguments are the width, the height, the interpolation and the
pixels. `createPDFRawImageFromByteString` takes RGB bytes that are
already encoded with a filter of PDF (`PDFFilter`).

## Use the same drawing on many pages

A form XObject is a drawing that the document has one time. Draw it on
each page with `drawXObject`. The document is smaller.

```haskell
forms :: PDFReference PDFPage -> PDFReference PDFPage -> PDF ()
forms page1 page2 = do
  logo <- createPDFXForm 0 0 100 100 $ do
    fillColor blue
    fill (Circle 50 50 50)
  forM_ [page1, page2] $ \page ->
    drawWithPage page $ withNewContext $ do
      applyMatrix (translate (480 :+ 280))
      drawXObject logo
```

The arguments of `createPDFXForm` are the box of the drawing (left,
bottom, right, top) and the drawing.

An image object is shared in the same way: make it one time, and draw it
on each page.

## Related

- [Draw graphics](draw-graphics.md): transformations.
- [Build large documents](build-large-documents.md): read the images
  while you build the document.
- [Make a PDF/A document](make-pdfa.md): the colour space of an image
  must agree with the output intent.
