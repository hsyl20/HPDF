# PDF/A, PDF/UA and tagged PDF

PDF/A and PDF/UA are standards that limit what a PDF document can
contain. This page explains what they are for, how they relate to tagged
PDF, and what HPDF does for them.

## PDF/A: a document for the long term

A PDF/A document must look the same in many years, on software that
does not exist yet. Thus it cannot depend on anything outside the file.

| Rule | Reason |
|------|--------|
| All the fonts are embedded | The font of a viewer can change |
| The colours have a defined meaning (an output intent with an ICC profile) | "Red" on one device is not "red" on another device |
| The document has XMP metadata | Tools can read what the document is, without the page content |
| No encryption | A password can be lost |

PDF/A has parts and conformance levels.

- The **part** is the version of the standard. Part 2 is based on
  PDF 1.7. Part 3 is the same, and it permits attached files of any
  type. HPDF writes the parts 2 and 3.
- The **level** is how much the document says about its content.
  Level B ("basic") is about the look. Level A ("accessible") also
  requires a structure tree.

Part 3 is the base of the hybrid invoices (Factur-X, ZUGFeRD). Such an
invoice is a PDF/A-3 document for the person, with the XML of the
invoice for the software.

## Tagged PDF: a document with a structure

A page content is a list of drawing operators. It says where each glyph
is, and not what the text is: a title, a paragraph, a cell of a table.
The order of the operators can also be different from the order of
reading.

A tagged document adds a structure tree, apart from the pages. The tree
has elements with types: `Document`, `H1`, `P`, `Table`, `Figure`. The
leaves of the tree refer to parts of the page contents.

The link between the tree and a page is marked content. In the page
content, a sequence of operators is enclosed in marks that have a
number (the MCID). An element of the tree lists the numbers of its
content. `tagged` writes the marks and records the numbers.

With the tree, a screen reader can read the document in the correct
order and say "heading" or "table". A tool can also extract the text
with its structure.

### Artifacts

Not all the content is part of the text: page numbers, headers,
decorative lines. A screen reader must not read them. Such content is
marked as an artifact, and it is not in the tree.

In a document that conforms, each part of the content is tagged or is an
artifact. HPDF reads the page contents at the rendering to check this.

### The order of the tree

The order of the tree is the order of the calls in your program.
`newStructElement` adds an element after the content that its parent
already has. The order of the drawing operators on the page does not
count. You can thus draw a page in any order, and still give the
reading order.

## PDF/UA: a document that all can use

PDF/UA-1 is the standard for accessible documents. It requires a tagged
document, and it adds rules on the tree:

- the document has a title and a language;
- a figure has an alternative text;
- the headings do not skip a level;
- the parts of a table and of a list are in the correct elements;
- each annotation is in the tree.

HPDF checks these rules at the rendering.

## How the standards relate

```
PDF/A-2b, PDF/A-3b      fonts, colours, metadata
PDF/A-2a, PDF/A-3a      the same, and a structure tree
PDF/UA-1                a structure tree with more rules, a title, a language
```

A document can conform to PDF/A level A and to PDF/UA-1 at the same
time. The demo `HPDF-Tagged-Demo` writes such a document.

## What HPDF checks, and what it does not check

HPDF checks the rules that it can check with a low cost when it renders
the document. A problem stops the rendering: see
[The rendering of a document](rendering.md).

HPDF does not check all the rules. Some rules are about features that
HPDF writes only when you ask for them: for example transparency in a
PDF/A document. Some rules need a person: only a person can say that an
alternative text describes its figure.

Use a validator such as veraPDF for the rules of the format, and a
review by a person for the quality of the tags.

## Related

- [Make a PDF/A document with attached files](../how-to/make-pdfa.md)
- [Make a tagged PDF document](../how-to/make-tagged-pdf.md)
- [Problems of a document](../reference/problems.md)
