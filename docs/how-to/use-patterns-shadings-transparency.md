# Use patterns, shadings and transparency

This guide shows how to fill a shape with a pattern or with a shading,
and how to paint with a soft mask.

All the functions are in `Graphics.PDF`.

## Fill a shape with a pattern

A tiling pattern is a small drawing that is repeated. Make the pattern
in the `PDF` action, and use it in a `Draw` action.

```haskell
patterns :: PDFReference PDFPage -> PDF ()
patterns page = do
  plain <- createUncoloredTiling 0 0 20 20 20 20 ConstantSpacing $
    stroke (Ellipse 0 0 20 20)
  coloured <- createColoredTiling 0 0 20 20 20 20 ConstantSpacing $ do
    strokeColor blue
    stroke (Ellipse 0 0 20 20)
  drawWithPage page $ do
    setUncoloredFillPattern plain (Rgb 1 0 0)
    fill (Rectangle (0 :+ 0) (300 :+ 200))
    setColoredFillPattern coloured
    fill (Rectangle (300 :+ 0) (600 :+ 200))
```

The arguments of the two functions are:

1. the box of the tile: left, bottom, right, top;
2. the horizontal step and the vertical step;
3. the type of tiling;
4. the drawing.

- A coloured pattern has its own colours.
- An uncoloured pattern has no colour: you give the colour when you use
  the pattern. The same pattern can thus have many colours.
- `setColoredStrokePattern` and `setUncoloredStrokePattern` set the
  pattern of the outlines.
- The type of tiling is `ConstantSpacing`, `NoDistortion` or
  `ConstantSpacingAndFaster`.

## Fill a shape with a shading

A shading is a change of colour. `paintWithShading` paints a shading in
a path. Give the path with `addShape`, and not with `stroke` or `fill`.

```haskell
shadings :: PDFReference PDFPage -> PDF ()
shadings page = do
  rainbow <- createFunction1Object $
    Sampled1 (listArray (0, 3) [(1, 0, 0), (1, 0, 1), (0, 0, 1), (0, 1, 1)])
  waves <- createFunction2Object $ calculator2 $ \x y ->
    (1 - x, 0.5 * (1 + Expr.sinDeg (1800 * Expr.sqrt (x * x + y * y))), 1 - y)
  drawWithPage page $ do
    -- from one colour to another one, on an axis
    paintWithShading
      (AxialShading 0 200 300 400 (ColorFunction1 RGBSpace (Interpolated1 1 (1, 0, 0) (0, 0, 1))))
      (addShape (Rectangle (0 :+ 200) (300 :+ 400)))
    -- the colours of a table, between two circles
    paintWithShading
      (RadialShading 450 300 10 450 300 100 (ColorFunction1 RGBSpace (GlobalFunction1 rainbow)))
      (addShape (Circle 450 300 100))
    -- a colour for each point, from a function of x and y
    paintWithShading
      (FunctionalShading (Matrix 100 0 0 100 250 50) (ColorFunction2 RGBSpace (GlobalFunction2 waves)))
      (addShape (Rectangle (250 :+ 50) (350 :+ 150)))
```

This example needs two more imports:

```haskell
import Data.Array (listArray)
import qualified Graphics.PDF.Expression as Expr
```

| Shading | Arguments |
|---------|-----------|
| `AxialShading` | The two points of the axis (x0, y0, x1, y1), and a colour function |
| `RadialShading` | The first circle (x, y, radius), the second circle, and a colour function |
| `FunctionalShading` | A matrix from the unit square to the page, and a colour function of two numbers |

A colour function has a colour space (`GraySpace`, `RGBSpace` or
`CMYKSpace`) and a function:

- `Interpolated1 n a b` goes from the colour `a` to the colour `b`, with
  the exponent `n`. An exponent of 1 is linear.
- `Stitched1` and `linearStitched` join functions on parts of the
  interval.
- `Sampled1` and `Sampled2` are tables of colours.
- `calculator1` and `calculator2` are functions that you write with the
  operators of `Graphics.PDF.Expression`. The viewer computes them.

A table and a calculator function are objects of the document. Make
them with `createFunction1Object` or `createFunction2Object`, and use
them with `GlobalFunction1` or `GlobalFunction2`.

`applyShading` paints a shading in the current clip path.

## Paint with a soft mask

A soft mask makes a drawing more or less transparent at each point. The
mask is a drawing in gray: white is opaque, and black is transparent.

```haskell
transparency :: PDFReference PDFPage -> PDF ()
transparency page = do
  let box = Rectangle (100 :+ 100) (300 :+ 300)
  mask <- createSoftMask box $
    paintWithShading
      (AxialShading 100 100 300 300 (ColorFunction1 GraySpace (Interpolated1 1 1 0)))
      (addShape box)
  drawWithPage page $
    paintWithTransparency mask $ do
      fillColor green
      fill box
```

## Make a group transparent as one object

When you paint shapes that overlap with `setFillAlpha`, each shape is
transparent, and you see the shapes through each other. A transparency
group is painted as one object.

```haskell
  group <- createTransparencyGroup RGBSpace box $ do
    fillColor red
    fill (Circle 170 200 60)
    fillColor blue
    fill (Circle 230 200 60)
  drawWithPage page $
    withNewContext $ do
      setFillAlpha 0.5
      drawXObject group
```

## Related

- [Draw graphics](draw-graphics.md)
- [PDF viewers](../explanation/viewers.md): not all the viewers show
  these features in the same way.
- [Make a PDF/A document](make-pdfa.md): PDF/A limits the colour
  spaces.
