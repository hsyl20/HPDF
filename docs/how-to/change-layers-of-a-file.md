# Change the layers of a file

This guide shows how to list, change, add and remove the layers
(optional content) of a PDF file that exists.

The functions are in `Graphics.PDF.File`. First read the file: see
[Read and write PDF files](read-and-write-files.md).

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Graphics.PDF.File as F

file <- F.readPdfFile "in.pdf" >>= either die return
```

Each function gives a new `PdfFile`, or `Left` with a reason. Write the
result with `F.writePdfFile`, or as an incremental update.

## List the layers

```haskell
layers <- either die return (F.readLayers file)
forM_ (F.fileLayers layers) $ \(n, name, options) ->
  putStrLn (show n ++ " " ++ T.unpack name ++ " " ++ show (F.layerVisible options))
```

A layer is identified by its object number. `FileLayers` has:

| Field | Content |
|-------|---------|
| `fileLayers` | The object number, the name and the options of each layer |
| `filePanel` | The layer panel of the default configuration |
| `fileRadioGroups` | The radio groups of the default configuration |
| `fileConfigs` | The other configurations |

A file with no layers gives empty lists.

## Change the layers

Change the `FileLayers` value, and write it with `writeLayers`. This
example hides all the layers.

```haskell
let hidden = layers { F.fileLayers = [ (n, t, o { F.layerVisible = False }) | (n, t, o) <- F.fileLayers layers ] }
file1 <- either die return (F.writeLayers hidden file)
```

You can change the names, the options, the panel, the radio groups and
the configurations. The options are the same as the options of the
builder: see [Use layers](use-layers.md).

`writeLayers` writes only the objects that change. An incremental update
of a signed file thus keeps the signatures.

## Add a layer

`addLayer` gives the object number of the new layer and the new file.

```haskell
(n, file2) <- either die return (F.addLayer "Page 1" F.defaultLayerOptions file1)
```

## Put a page in a layer

`putPageInLayer` puts all the content of a page in a layer.
`putAnnotationsInLayer` does the same for the annotations of the page.
The first page is 0.

```haskell
file3 <- either die return (F.putPageInLayer n 0 file2 >>= F.putAnnotationsInLayer n 0)
```

## Remove a layer and its content

`removeLayer` removes a layer and the content that is visible only with
it. Its second argument is the object number of the layer.

```haskell
file4 <- either die return (F.removeLayer F.defaultLimits n file3)
```

The content that is removed is:

- the marked content of the layer in the pages, the forms, the patterns,
  the Type 3 glyphs and the appearances;
- the XObjects and the annotations that are in the layer.

The content of a condition (OCMD) that is false when the layer is off,
for all the states of the other layers, is removed too. The other
conditions that have the layer stay, and the removal writes them again
without the layer.

The removal keeps the graphics state that the hidden content sets, as a
viewer does: the content that stays looks the same.

`removeLayer` gives `Left` for a file on which viewers do not agree.
Then it cannot make sure that no viewer shows the hidden content:

- a reference whose generation is not the generation of its object;
- a condition that has the layer and a visibility expression (/VE)
  that HPDF cannot read;
- a page whose /Contents has an element that is not a reference to a
  stream.

It also gives `Left` for hidden content that it cannot remove without a
change of the content that stays: for example, hidden text inside a
text object (`BT` ... `ET`), because its removal would move the text
after it.

When the file is tagged, `removeLayer` also changes the structure tree.
The kids that refer to the removed content leave the tree, and so do the
elements that become empty.

## Related

- [Read the structure tree of a file](read-structure-of-a-file.md)
- [Update a PDF file](update-files.md)
- `cabal run HPDF-Rewrite-Demo` lists, hides and removes the layers of a
  file: see [Demo programs](../reference/demos.md).
