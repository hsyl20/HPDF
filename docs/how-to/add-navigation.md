# Add navigation

This guide shows how to add an outline, links, notes and page
transitions to a document. It also shows how to set what the viewer
shows when it opens the document.

## Add an outline

The outline is the table of contents in the panel of a viewer.
`newSection` adds an entry that goes to the last page that was added.
`newSectionWithPage` adds an entry that goes to a given page. The
sections that you add in the contents of a section are its children.

```haskell
navigation :: AnyFont -> PDF ()
navigation font = do
  page1 <- addPage Nothing
  page2 <- addPage Nothing
  newSectionWithPage "Chapter 1" (Just blue) (Just BoldOutline) page1 $ do
    newSectionWithPage "Section 1.1" Nothing (Just ItalicOutline) page2 $
      return ()
```

The second and the third arguments are the colour and the style of the
entry: `NormalOutline`, `ItalicOutline` or `BoldOutline`. A section
returns the result of its contents.

## Add a link

An annotation is added in a `Draw` action, with `newAnnotation`. Its
rectangle is a list of four numbers: left, bottom, right, top. The
transformations of the drawing apply to the rectangle.

A link to a page of the document:

```haskell
drawWithPage page1 $ do
  drawText $ text (PDFFont font 12) 50 350 "Go to the second page"
  newAnnotation (PDFLink "Go to the second page" [48, 346, 180, 362] page2 0 400 False)
```

The arguments of `PDFLink` are:

1. the text of the link;
2. the rectangle;
3. the page;
4. the x and y of the destination on this page;
5. the border: `True` draws a border around the rectangle.

A link to a web page:

```haskell
import Data.Maybe (fromJust)
import Network.URI (parseURI)

newAnnotation (URLLink "Go to the web site" [48, 296, 160, 312]
                 (fromJust (parseURI "https://www.haskell.org")) True)
```

The link does not draw its text. Draw the text with `drawText`.

## Add a note

A text annotation is a note with an icon. The reader opens it to read
its text.

```haskell
newAnnotation (TextAnnotation "A note for the reader" [300, 300, 320, 320] Note)
```

The icons are `Note`, `Paragraph`, `NewParagraph`, `Key`, `Comment`,
`Help` and `Insert`. A PDF/A document cannot have a text annotation.

## Add a page transition

`addPageWithTransition` adds a page with a display duration and a
transition. A viewer uses them in a presentation.

```haskell
page <- addPageWithTransition Nothing (Just 5) (Just (PDFTransition 1 (Wipe LeftToRight)))
```

The page is shown for 5 seconds. The transition lasts 1 second. The
styles are `Split`, `Blinds`, `Box`, `Wipe`, `Dissolve` and `Glitter`.

## Set the information and the viewer preferences

`PDFDocumentInfo` has the information of the document. Change the
fields of `standardDocInfo`:

```haskell
info :: PDFDocumentInfo
info = standardDocInfo
  { author = "A. Writer"
  , subject = "An example"
  , documentTitle = "The title"
  , documentLanguage = "en-GB"
  , pageMode = UseOutlines
  , pageLayout = OneColumn
  , viewerPreferences = standardViewerPrefs { displayDoctitle = True, fitWindow = True }
  }
```

| Field | Values |
|-------|--------|
| `pageMode` | `UseNone`, `UseOutlines` (the outline panel is open), `UseThumbs`, `FullScreen` |
| `pageLayout` | `SinglePage`, `OneColumn`, `TwoColumnLeft`, `TwoColumnRight`, `TwoPageLeft`, `TwoPageRight` |
| `viewerPreferences` | `hideToolbar`, `hideMenuBar`, `hideWindowUI`, `fitWindow`, `centerWindow`, `displayDoctitle`, `nonFullScreenPageMode` |

Always start from `standardDocInfo`, and do not use the constructor: a
new version of HPDF can add fields to the record.

## Related

- [Use layers](use-layers.md): an annotation in a layer.
- [Make a tagged PDF document](make-tagged-pdf.md): an annotation in the
  structure tree.
