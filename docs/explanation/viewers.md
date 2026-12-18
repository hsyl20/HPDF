# PDF viewers

A PDF file is a description of a document. A viewer decides how to show
it. This page explains why the same file can look or behave differently
in two viewers, and what to do about it.

## The viewers do not support the same features

The PDF format is large, and it has many extensions. No viewer supports
all of it in the same way. The viewers on phones and tablets usually
support a smaller set of features than the viewers on desktop computers.

The basic content is safe: text, shapes, colours, images, outlines and
links. The differences are in the complex features, and in the features
that need the viewer to act.

| Feature | What can differ |
|---------|-----------------|
| Layers: print, export, zoom, language | Acrobat applies all of them. Ghostscript applies the print state. poppler applies none |
| Layer panel, radio groups, configurations | Not all the viewers have a layer panel |
| Transparency, soft masks, shadings | A simple viewer can show them wrongly, or not at all |
| Page transitions | They are for the presentation mode of a viewer |
| Text annotations | The icon and the window of the note depend on the viewer |
| Signatures | Not all the viewers show and check them |
| Standard fonts | The viewer supplies the font, which can be a substitute |

## Layers that the viewer sets

The usage of a layer (print, export, zoom, language) is a request to the
viewer. An example is "hide this layer on the screen, and show it on
paper". A viewer that does not know the request ignores it, and shows
the initial state of the layer.

Choose the initial state with this in mind. A watermark that is "hidden,
but printed" is not printed by a viewer that ignores the usage. When the
content must be on paper, do not use a layer for it.

PDF/A and PDF/UA forbid the usage of layers. HPDF reports it as a
problem of the document.

## What to do

- Test a document in more than one viewer when it uses the features of
  the table. Include a viewer of the kind that your readers use.
- Use embedded fonts when the look of the text is important.
- For a document that must look the same everywhere and for a long
  time, use PDF/A: see [PDF/A, PDF/UA and tagged PDF](standards.md).
- For a reader of PDF 1.4, write a cross-reference table: see
  [Build large documents](../how-to/build-large-documents.md).

## Related

- [Use layers](../how-to/use-layers.md)
- [Use patterns, shadings and transparency](../how-to/use-patterns-shadings-transparency.md)
- [Formats and limits](../reference/limits.md)
