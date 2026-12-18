# Draw graphics

This guide shows how to draw shapes and paths in a `Draw` action, and
how to set their styles, colours and coordinates.

All the functions are in `Graphics.PDF`. Use a `Draw` action with
`drawWithPage`:

```haskell
drawWithPage page shapes
```

## Draw a shape

A shape is a value. `stroke` draws its outline, `fill` paints its
inside, and `fillAndStroke` does the two.

```haskell
shapes :: Draw ()
shapes = do
  strokeColor red
  stroke (Line 10 10 200 10)
  stroke (Rectangle (10 :+ 20) (200 :+ 120))
  fillColor (Rgb 0.2 0.4 0.8)
  fill (Ellipse 220 20 400 120)
  fillAndStroke (RoundRectangle 16 16 420 20 580 120)
  fill (Circle 100 250 50)
  stroke (Polygon [200 :+ 200, 300 :+ 200, 250 :+ 300, 200 :+ 200])
```

| Shape | Arguments |
|-------|-----------|
| `Line` | x and y of the start, x and y of the end |
| `Rectangle` | Bottom left point, top right point |
| `Ellipse` | Left, bottom, right, top of its box |
| `Circle` | x and y of the centre, radius |
| `RoundRectangle` | Width and height of the corners, then left, bottom, right, top |
| `Arc` | x and y of the start, x and y of the end: a quarter of an ellipse |
| `Polygon` | The list of the points |

`fillEO` and `fillAndStrokeEO` fill with the even-odd rule. A `Line`
cannot be filled.

## Draw a path

Make a path from lines and curves, then paint it:

```haskell
paths :: Draw ()
paths = do
  beginPath (320 :+ 200)
  lineto (420 :+ 200)
  curveto (460 :+ 240) (460 :+ 280) (420 :+ 300)
  closePath
  fillAndStrokePath
```

- `beginPath` and `moveto` start a path at a point.
- `lineto` and `addLineToPath` add a line. `addPolygonToPath` adds
  many lines.
- `curveto` and `addBezierCubic` add a cubic Bézier curve: two control
  points and the end point.
- `arcto` adds an arc of a circle: the angle and the centre.
- `closePath` adds a line to the start of the path.
- `strokePath`, `fillPath`, `fillAndStrokePath`, `fillPathEO` and
  `fillAndStrokePathEO` paint the path.

`addShape` adds a shape to the current path and does not paint it.

## Set the style of the lines

```haskell
lineStyles :: Draw ()
lineStyles = withNewContext $ do
  setWidth 4
  setLineCap RoundCap
  setLineJoin RoundJoin
  setDash (DashPattern [6, 3] 0)
  stroke (Line 10 350 300 350)
  setNoDash
```

- `setLineCap` takes `ButtCap`, `RoundCap` or `SquareCap`.
- `setLineJoin` takes `MiterJoin`, `RoundJoin` or `BevelJoin`.
  `setMiterLimit` sets the limit of a miter join.
- `DashPattern [6, 3] 0` is a dash of 6 points and a gap of 3 points,
  with a phase of 0.

## Set the colours

`strokeColor` sets the colour of the outlines. `fillColor` sets the
colour of the insides.

```haskell
fillColor (Rgb 1 0.5 0)       -- red, green, blue: 0 to 1
fillColor (Hsv 200 0.8 0.9)   -- hue (0 to 360), saturation, value
fillColor (Gray 0.5)          -- 0 is black, 1 is white
fillColor (Cmyk 0 0.8 1 0)    -- cyan, magenta, yellow, black
```

An `Hsv` colour is written as an RGB colour. `black`, `white`, `red`,
`green` and `blue` are RGB colours.

`setFillAlpha` and `setStrokeAlpha` make the paint transparent: 0 is
fully transparent, and 1 is opaque.

```haskell
setFillAlpha 0.4
```

## Keep a change local

`withNewContext` saves the graphics state, runs a drawing, and restores
the state. Use it to limit a colour, a line style, a transformation or
a clip path to a drawing.

## Move, turn and scale

`applyMatrix` changes the coordinates of the drawings that follow.

```haskell
transforms :: Draw ()
transforms = withNewContext $ do
  applyMatrix (translate (300 :+ 200))
  applyMatrix (rotate (Degree 30))
  applyMatrix (scale 2 1)
  stroke (Rectangle ((-20) :+ (-10)) (20 :+ 10))
```

The rectangle is scaled first, then turned, then moved: the last matrix
applies first to the shape. An angle is `Degree` or `Radian`. `Matrix a
b c d e f` is a matrix with the six numbers of PDF.

## Clip

`setAsClipPath` makes the current path the clip path: the drawings that
follow are visible only in it. Use `withNewContext` to end the clip.

```haskell
clipping :: Draw ()
clipping = withNewContext $ do
  addShape (Circle 500 300 40)
  setAsClipPath
  fillColor green
  fill (Rectangle (460 :+ 300) (540 :+ 340))
```

`setAsClipPathEO` uses the even-odd rule.

## Related

- [Use patterns, shadings and transparency](use-patterns-shadings-transparency.md)
- [Add images](add-images.md): a drawing that you use on many pages.
- [Problems of a document](../reference/problems.md): a number that is
  not finite stops the rendering.
