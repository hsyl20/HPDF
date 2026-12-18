# Change a PDF file

In this tutorial, you read a PDF file, look at its objects, and put a
page in a layer. Then you write the result in two ways: as a new file,
and as an update of the file.

You need `first.pdf` from [Make your first document](first-document.md).
Add `bytestring` and `containers` to the `build-depends` of the project.

## 1. Read the file

`Graphics.PDF.File` is the module for files. Its constructors have short
names (`String`, `Integer`), thus import it qualified.

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap as IM
import qualified Graphics.PDF.File as F
import System.Exit (die)

main :: IO ()
main = do
  file <- F.readPdfFile "first.pdf" >>= either die return
  putStrLn ("version: " ++ show (F.pdfVersion file))
  putStrLn ("objects: " ++ show (IM.size (F.pdfObjects file)))
  putStrLn ("pages: " ++ show (length (F.pdfPages file)))
```

Run the program. It prints:

```
version: (1,5)
objects: 13
pages: 2
```

`readPdfFile` gives `Left` with a reason when it cannot read the file.
A `PdfFile` is a plain value: the version, the trailer, and a map of the
objects.

## 2. Look at an object

The trailer of a file refers to the catalog, which is the root of the
document. Add this to `main`:

```haskell
  case F.dictLookup "Root" (F.pdfTrailer file) of
    Just root -> print (F.resolveValue file root)
    Nothing -> die "no catalog"
```

The program prints the catalog: a dictionary with `Pages`, `Outlines`
and other keys. `resolveValue` follows a reference (`Ref`) to its
object.

## 3. Put the first page in a layer

A layer is content that the user can show or hide. Add a layer that is
hidden, and put the content of the first page in the layer. The pages
are numbered from 0.

```haskell
  (layer, file1) <- either die return $
    F.addLayer "Page 1" F.defaultLayerOptions { F.layerVisible = False } file
  file2 <- either die return (F.putPageInLayer layer 0 file1)
  F.writePdfFile "first-layer.pdf" file2
```

Run the program and open `first-layer.pdf`. The first page is empty.
Open the layer panel of the viewer, and show the layer "Page 1": the
content comes back.

Each function gives a new `PdfFile`. `writePdfFile` writes all the
objects in a new file.

## 4. Write an incremental update

An incremental update keeps the bytes of the file, and adds the changes
after them. Read the file as a `PdfSource`, make the same change, and
write the update:

```haskell
  source <- F.readPdfSource "" "first.pdf" >>= either die return
  let old = F.sourceFile source
  (layer', new1) <- either die return (F.addLayer "Page 1" F.defaultLayerOptions old)
  new2 <- either die return (F.putPageInLayer layer' 0 new1)
  bytes <- F.updatePdfFile source new2 >>= either die return
  BL.writeFile "first-updated.pdf" bytes
```

The first argument of `readPdfSource` is the password of the file. It is
empty for a file that is not encrypted.

Run the program. `first-updated.pdf` starts with all the bytes of
`first.pdf`. The objects that changed come after them. This time the
layer is visible, and the viewer shows it in its layer panel.

## What you learned

- `readPdfFile` gives the objects of a file as a value, and
  `writePdfFile` writes a value as a file.
- The layer functions change a `PdfFile`.
- `readPdfSource` and `updatePdfFile` write the changes as an
  incremental update.

## Next steps

- [Read and write PDF files](../how-to/read-and-write-files.md)
- [Update a PDF file](../how-to/update-files.md)
- [Signatures, updates, encryption and permissions](../explanation/security.md):
  why an update keeps the signatures of a file.
