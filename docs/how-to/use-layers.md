# Use layers

A layer is content that the user, or the viewer, can show or hide. PDF
calls it optional content. This guide shows how to make layers in a
document that you build.

For the layers of a file that exists, see
[Change the layers of a file](change-layers-of-a-file.md).

The functions are in `Graphics.PDF.OptionalContent`, which
`Graphics.PDF` exports.

## Draw in a layer

`createLayer` makes a layer with a name. `inLayer` draws in the layer.

```haskell
{-# LANGUAGE OverloadedStrings #-}
layers :: AnyFont -> PDF ()
layers font = do
  grid <- createLayer "Grid" defaultLayerOptions
  hidden <- createLayer "Notes" defaultLayerOptions { layerVisible = False }
  page <- addPage Nothing
  drawWithPage page $ do
    inLayer grid $ withNewContext $ do
      strokeColor (Gray 0.6)
      mapM_ (\x -> stroke (Line x 50 x 350)) [50, 100 .. 550]
    inLayer hidden $ drawText (text (PDFFont font 12) 60 360 "A note")
```

A layer does not save the graphics state. Use `withNewContext` in the
layer when the drawing changes a colour or a line style.

A layer can have content on many pages.

## Set the options of a layer

| Field of `LayerOptions` | Effect |
|-------------------------|--------|
| `layerVisible` | The layer is visible when the document opens |
| `layerLocked` | The user cannot change the state of the layer |
| `layerPrint` | The layer is visible, or not, when the document is printed |
| `layerExport` | The layer is visible, or not, when the document is exported |
| `layerZoom` | The layer is visible from a minimum magnification, up to a maximum |
| `layerLanguage` | The layer is visible when the viewer has this language |

A watermark that is printed and that is not on the screen:

```haskell
watermark <- createLayer "Watermark" defaultLayerOptions { layerVisible = False, layerPrint = Just True }
```

A detail that is visible from a magnification of 200 %:

```haskell
detail <- createLayer "Detail" defaultLayerOptions { layerZoom = Just (2, Nothing) }
```

The same text in two languages:

```haskell
english <- createLayer "English" defaultLayerOptions { layerLanguage = Just (LayerLanguage "en" True) }
french <- createLayer "French" defaultLayerOptions { layerVisible = False, layerLanguage = Just (LayerLanguage "fr" False) }
```

Not all the viewers apply the print, export, zoom and language options:
see [PDF viewers](../explanation/viewers.md).

## Make content depend on more than one layer

`createLayerCondition` makes a condition on layers. Use it with
`inLayer` as a layer.

```haskell
both <- createLayerCondition (LayerAnd [LayerOn grid, LayerOn detail])
drawWithPage page $
  inLayer both $ drawText (text (PDFFont font 2) 52 52 "a detail of the grid")
```

A condition is made of `LayerOn`, `LayerNot`, `LayerAnd` and `LayerOr`.

## Put an image, a form or an annotation in a layer

`layerXObject` puts an image or a form in a layer everywhere it is
drawn. `layerAnnotation` puts an annotation in a layer.

```haskell
stamp <- createPDFXForm 0 0 50 50 (fill (Circle 25 25 25))
layerXObject watermark stamp
drawWithPage page $ do
  drawXObject stamp
  newAnnotation (layerAnnotation grid (TextAnnotation "A note on the grid" [300, 300, 320, 320] Note))
```

## Set the layer panel

By default, the panel of the viewer lists the layers. `setLayerPanel`
gives the order, the groups and the labels.

```haskell
setLayerPanel
  [ LayerLabel "Languages" [LayerEntry english [], LayerEntry french []]
  , LayerEntry grid [LayerEntry detail []]
  , LayerEntry watermark [] ]
```

## Make a radio group

In a radio group, one layer at most is visible. When the user shows a
layer of the group, the viewer hides the other layers.

```haskell
addRadioGroup [english, french]
```

## Add another configuration

A configuration is a set of states of the layers. The viewer can show
the document with it in place of the default configuration.

```haskell
addLayerConfig (layerConfig "French") { configVisible = [grid, french] }
```

## Find the problems

A wrong use of the layers is a problem of the document. Two examples
are a layer that cuts a path, and a zoom with a maximum that is not
above the minimum. `renderPdfE` gives the problems as a `Left`. See
[Problems of a document](../reference/problems.md).

## Related

- [Make a PDF/A document](make-pdfa.md): a PDF/A document can have
  layers, but not the print, export, zoom and language options.
- `cabal run HPDF-Demo` writes a page with layers: see
  [Demo programs](../reference/demos.md).
