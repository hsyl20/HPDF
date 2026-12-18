# Drawings and memory

HPDF has two functions that draw on a page: `drawWithPage`, which is
lazy, and `drawWithPage'`, which is strict. This page explains the
difference, and when each one is the correct choice.

## A drawing is kept until the rendering

The content of a page is compressed and written when the document is
rendered. Until then, the builder keeps the drawings of each page.

The question is in which form it keeps them.

## The lazy drawing

`drawWithPage` keeps a drawing as a computation that is not evaluated.
The advantage is that a drawing can use a value that the program knows
only later.

The usual example is the total number of pages. The footer of the first
page shows "1 / 12", but the program knows "12" only after the last
page. With a lazy drawing, the footer refers to the result of the full
`PDF` action. The value is computed when the document is rendered, and
at that time it is known.

The cost is memory. A computation that is not evaluated keeps all the
data that it refers to: the text, the typesetting boxes, the closures
of the `Draw` monad. This is many times the size of the content that it
writes.

## The strict drawing

`drawWithPage'` evaluates the drawing to bytes immediately. The builder
keeps only these bytes, and the data of the drawing can be freed.

In tests with 300 pages of text, the strict drawing needed 2 to 8 times
less memory than the lazy drawing. The difference increases with the
quantity of text on a page.

The cost is the other side of the same property. The builder evaluates
a strict drawing before it gives the result of the drawing to the
program. Thus a strict drawing cannot use a value that depends on its
result, or on the result of a later drawing.

An example is a footer with the total number of pages, in a program that
adds pages until the text ends. Each drawing returns the text that did
not fit, thus the total depends on the results of the drawings. With a
strict footer, the program fails with `<<loop>>`.

## Which one to use

- Use `drawWithPage'` for a document with many pages. It is the correct
  default for a program that makes large reports.
- Use `drawWithPage` when a drawing needs a value that the program
  computes later, and for small documents.
- You can use the two in one document. For example, draw the body of
  each page with `drawWithPage'`, and its footer with `drawWithPage`.

## More than one drawing on a page

You can draw on a page more than one time. Each drawing is added to the
content of the page, after the drawings that are there. The cost of a
drawing does not depend on the number of drawings that the page has.

The graphics state of a drawing continues in the next drawing of the
same page. Use `withNewContext` when a drawing must not change the state
of the next one.

## Related

- [Build large documents](../how-to/build-large-documents.md)
- [The rendering of a document](rendering.md)
