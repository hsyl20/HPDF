# The rendering of a document

The rendering makes the bytes of a PDF file from a builder. This page
explains what occurs at this step, and why HPDF refuses to write some
documents.

In HPDF, "rendering" is the step from the builder to the bytes of a
file. It is not the display of a page on a screen.

## Work that waits for the rendering

Some parts of a document can be written only when all the document is
known. HPDF does them when it renders the document.

- **Page contents.** The drawings of a page are joined and compressed.
- **Font subsets.** A TrueType font keeps only the glyphs that the
  document shows. HPDF knows them only at the end.
- **Metadata.** A PDF/A or PDF/UA document gets its XMP metadata. A
  PDF/A document also gets its output intent and its file identifier.
- **Layers and structure.** The catalog gets the list of the layers and
  the structure tree.
- **Checks.** HPDF looks for the problems of the document.

This is why a call such as `setPDFA` or `setPDFUA` can be anywhere in
the `PDF` action: it only records a request.

## A document with problems is not written

A document can ask for something that HPDF cannot write correctly.
Examples are a PDF/A document with a font that is not embedded, a layer
that cuts a path, and a PDF/UA document with content that is not tagged.

HPDF could write such a file. But the file would be wrong in a way that
you do not see. A viewer shows the PDF/A document correctly, and a
validator rejects it months later. HPDF thus treats a problem as a
failure of the rendering. No function writes a document that has
problems.

The functions with an `E` in their name (`renderPdfE`) return the
problems as a list of messages. Use them when a document depends on
data that you do not control. The other functions stop the program:
they are for documents that are correct by construction.

HPDF checks what it can check with a low cost. It does not check all the
rules of PDF/A and PDF/UA. A validator is still necessary.

## The same document gives the same bytes

The rendering is a pure function. A document has no creation date and no
random identifier. The file identifier of a PDF/A document is a hash of
its objects.

Thus you can compare two renderings byte by byte, in a test or in a
build that must be reproducible. The steps after the rendering use
random bytes: the encryption, the signatures and the incremental
updates.

## Object streams

In PDF 1.5, the objects that are not streams can be compressed together
in object streams. A compressed cross-reference stream then gives the
place of each object. The document is then smaller. In tests with 2,000
pages of text, it had 65 % to 75 % of the bytes. With 2,000 empty pages,
it had 30 % of the bytes.

A reader of PDF 1.4 does not know object streams.

### In a document that the builder renders

HPDF writes object streams by default. Two kinds of objects stay
outside: the streams, and the signature dictionaries. A signature
dictionary must be at a known place in the file, because `signPdfWith`
writes the signature in it after the rendering.

For a reader of PDF 1.4, set `objectStreams` to `False`. A document
that is not compressed (`compressed` is `False`) has no object streams.

### In a file that `Graphics.PDF.File` writes

`writePdfFile` also writes object streams by default. More kinds of
objects stay outside, because the objects come from a file that HPDF did
not make:

- the streams, and the signature dictionaries;
- an object whose generation is not 0;
- an object whose value is only a reference to another object;
- all the objects of a file that `encryptPdfFile` encrypted: the writer
  does not have the key of the file.

Two kinds of files get no object streams, and a cross-reference table: a
PDF/A-1 file, and a file whose object numbers or generations are too
large.

For a reader of PDF 1.4, set `renderObjectStreams` to `False`. See
[Read and write PDF files](../how-to/read-and-write-files.md).

## Numbers

HPDF writes a real number with five decimals at most, and with no zeros
at the end. It writes the number that is nearest to the exact value.

A number that is not finite (NaN, Infinity) is not a PDF number. A
drawing with such a number is an error of the program, and the rendering
raises an exception.

## Related

- [Problems of a document](../reference/problems.md)
- [Drawings and memory](drawings-and-memory.md)
- [Build large documents](../how-to/build-large-documents.md)
