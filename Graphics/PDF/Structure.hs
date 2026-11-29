{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE BangPatterns #-}
---------------------------------------------------------
-- |
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- Tagged PDF: the structure tree of a document (headings, paragraphs,
-- lists, tables, figures...). A screen reader reads the content in the
-- order of the tree, and a tool can extract the text with its structure.
--
-- > doc <- newStructElement Document defaultStructOptions Nothing
-- > h1 <- newStructElement H1 defaultStructOptions (Just doc)
-- > p <- newStructElement P defaultStructOptions (Just doc)
-- > page <- addPage Nothing
-- > drawWithPage page $ do
-- >   tagged h1 $ drawText (text font 10 380 "Title")
-- >   tagged p $ drawText (text font 10 360 "A paragraph.")
-- >   artifact ArtifactFooter $ drawText (text font 280 10 "1")
--
-- All the content of a page must be tagged or be an artifact for PDF/UA
-- ('setPDFUA') and for the level A of PDF/A.
--
-- "Graphics.PDF" does not export this module, because the structure
-- types have short names (P, H1, L, Link...). Import it together with
-- "Graphics.PDF". Its 'Note' is also the name of an icon of a text
-- annotation: use @import Graphics.PDF hiding (Note)@ for the structure
-- type.
---------------------------------------------------------
module Graphics.PDF.Structure
  ( -- * Structure elements
    StructElement
  , newStructElement
  , StructType(..)
  , StructOptions(..)
  , defaultStructOptions
  , StructAttribute(..)
  , TableScope(..)
  , ListNumbering(..)
    -- * Content
  , tagged
  , taggedAnnotation
  , ArtifactKind(..)
  , artifact
  , actualText
    -- * PDF/UA
  , setPDFUA
  ) where

import Control.Monad.Reader (asks)
import Control.Monad (when)
import Control.Monad.State (gets)
import qualified Data.IntMap as IM
import qualified Data.Text as T
import Data.Binary.Builder (Builder, toLazyByteString)
import qualified Data.ByteString.Lazy.Char8 as C
import Graphics.PDF.LowLevel.Types
import Graphics.PDF.LowLevel.Serializer
import Graphics.PDF.LowLevel.Structure
import Graphics.PDF.Draw
import Graphics.PDF.Pages (supply, updateObject)
import Graphics.PDF.Annotation (newAnnotation)
import Graphics.PDF.Archive (escapeName, pdfTextString)

-- Note [Structure tree]
-- ~~~~~~~~~~~~~~~~~~~~~
-- A tagged document has a tree of structure elements (ISO 32000-1,
-- 14.7). Marked content with an identifier (MCID) connects the content of
-- a page to an element:
--
--   /P <</MCID 3>> BDC ... EMC                          on page 12
--   << /Type /StructElem /S /P /Pg 12 0 R /K [3] >>      the element
--
-- The parent tree of the root gives the element of each MCID of a page
-- (key /StructParents of the page), and the element of each annotation
-- (key /StructParent of the annotation).
--
-- The children of an element are in the order of the program:
--
-- * 'newStructElement' makes a child of the parent when it is called
--   (event 'ElementMade').
-- * 'tagged' and 'taggedAnnotation' record a mark in the state of the
--   stream ('structMarks'). After the drawing, 'drawWithPage' records the
--   new marks of the page as one event ('PageMarks').
--
-- When the document is saved, the tree is made from the events
-- (Graphics.PDF.LowLevel.StructureTree).
--
-- A drawing can be lazy (see Note [Memory of the drawings] in
-- Graphics.PDF.Document). Thus:
--
-- * with 'drawWithPage', the list of the marks of an event is lazy. The
--   key of an annotation is known in the drawing, because the annotation
--   dictionary has it: the environment of the drawing gives the first key
--   ('structKeyBase'), and the next key ('stNextKey') is lazy too.
-- * with 'drawWithPage'', the marks and the number of keys of the drawing
--   are evaluated, so that no thunk keeps an old drawing state.
-- * 'newStructElement', 'tagged' and 'taggedAnnotation' evaluate the event
--   or the mark that they make: a thunk would keep an old builder or
--   drawing state until the document is saved. Only the key and the text
--   of an annotation stay lazy: the text can use a value that is known
--   after the drawing, as with 'Graphics.PDF.Annotation.newAnnotation'.
--
-- A document with no element records no event.
--
-- A form XObject or a pattern is not on one page, so its marked content
-- cannot have an MCID of a page. HPDF does not support the other method
-- (/StructParents of the form, and MCR with /Stm): this is a problem of
-- the document. Tag the 'drawXObject' on the page: the form is then one
-- content item.

-- Note [Marked content and MCIDs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- * The MCIDs of a page start at 0. They continue in the next drawings of
--   the page ('nextMcid' stays in the state of the stream). Thus the
--   parent tree has an array for each page, with one element for each
--   MCID.
-- * A sequence with an MCID cannot contain another sequence with an MCID
--   (ISO 32000-1, 14.7.4.2). An artifact is not real content: it cannot
--   contain tagged content, and tagged content cannot contain it
--   (ISO 14289-1, 7.1). Thus 'tagged' in 'tagged' or in 'artifact', and
--   'artifact' in 'tagged', are problems of the document. An artifact can
--   contain an artifact. An artifact in a form XObject that tagged content
--   draws is found when the document is saved (see Note [Tagged content check]
--   in Graphics.PDF.LowLevel.StructureTree).
-- * 'actualText' is a /Span sequence with /ActualText and no MCID: it is
--   not in the structure, and it can be anywhere.
-- * As for a layer, the sequence cannot cut a path: the painting
--   operator must follow the path. See Note [Optional content] in
--   Graphics.PDF.OptionalContent.

-- | A structure element of the document.
data StructElement = StructElement !Int StructType

-- | Make a structure element: the last child of the parent, or of the
-- root for 'Nothing'. Its content comes from 'tagged' and
-- 'taggedAnnotation', and from its children.
--
-- The children of an element are in the order of the program: an
-- element comes after the content of its parent that is drawn before it
-- is made. Thus make a link after the text of the paragraph that comes
-- before the link.
newStructElement :: Monad m => StructType -> StructOptions -> Maybe StructElement -> PDFT m StructElement
newStructElement t o parent_element = do
  !n <- supply
  st0 <- gets structure
  -- a parent of another document can give a cycle of /P entries
  case parent_element of
    Just (StructElement p pt) | foreignElement st0 p pt ->
      modifyStrict $ \s -> s {documentProblems = documentProblems s ++
        ["a structure element of another document is used as a parent (object " ++ show p ++ ")"]}
    _ -> return ()
  let !event = ElementMade n (fmap (\(StructElement p _) -> p) parent_element)
  modifyStrict $ \s -> s {structure = let st = structure s in st
    { stElements = IM.insert n (t, o) (stElements st)
    , stEvents = event : stEvents st }}
  return (StructElement n t)

-- | Draw the content of a structure element: marked content with an MCID.
-- An element can have more than one sequence of content, on one page or
-- on several pages: for example a paragraph that continues on the next
-- page.
--
-- Use it in a drawing of a page ('drawWithPage'). HPDF does not support it
-- in a form XObject: tag the 'drawXObject' instead.
-- See Note [Marked content and MCIDs]
tagged :: StructElement -> Draw a -> Draw a
tagged (StructElement n t) m = do
  ss <- gets streamStructure
  let !mcid = nextMcid ss
      !mark = MarkContent n t mcid
  set_structure ss { structMarks = mark : structMarks ss
                   , markCount = markCount ss + 1
                   , nextMcid = mcid + 1 }
  marked_sequence InTagged
    (mconcat [serialize "\n/", serialize (escapeName (T.unpack (structTypeName t))), serialize " <</MCID ", serialize (show mcid), serialize ">> BDC"])
    m

set_structure :: StreamStructure -> Draw ()
set_structure ss = modifyStrict $ \s -> s {streamStructure = ss}

-- | The kinds of artifacts: content that is not real content of the
-- document (ISO 32000-1, 14.8.2.2).
data ArtifactKind
  = ArtifactPagination -- ^ Pagination: for example a page number (@/Pagination@)
  | ArtifactHeader -- ^ The header of a page (@/Pagination /Header@)
  | ArtifactFooter -- ^ The footer of a page (@/Pagination /Footer@)
  | ArtifactWatermark -- ^ A watermark (@/Pagination /Watermark@)
  | ArtifactLayout -- ^ Layout: for example a rule between two columns (@/Layout@)
  | ArtifactPage -- ^ The marks of a printer, for example crop marks (@/Page@)
  | ArtifactOther -- ^ An artifact with no type
  deriving (Eq, Show)

-- | Draw an artifact: content that is not in the structure, for example a
-- page number or a decoration. A screen reader does not read it.
-- See Note [Marked content and MCIDs]
artifact :: ArtifactKind -> Draw a -> Draw a
artifact k m = do
  ss <- gets streamStructure
  set_structure ss {streamArtifacts = True}
  marked_sequence InArtifact (serialize ("\n/Artifact " ++ properties)) m
 where
  properties = case k of
    ArtifactPagination -> "<</Type /Pagination>> BDC"
    ArtifactHeader -> "<</Type /Pagination /Subtype /Header>> BDC"
    ArtifactFooter -> "<</Type /Pagination /Subtype /Footer>> BDC"
    ArtifactWatermark -> "<</Type /Pagination /Subtype /Watermark>> BDC"
    ArtifactLayout -> "<</Type /Layout>> BDC"
    ArtifactPage -> "<</Type /Page>> BDC"
    ArtifactOther -> "BMC"

-- | A sequence of tagged content or an artifact.
-- See Note [Marked content and MCIDs]
marked_sequence :: Marked -> Builder -> Draw a -> Draw a
marked_sequence kind start m = do
  outer <- gets (openMarked . streamStructure)
  let what = if kind == InArtifact then "an artifact (artifact)" else "tagged content (tagged)"
      -- an artifact can contain an artifact
      nested = case (kind, outer) of
        (_, Outside) -> False
        (InArtifact, InArtifact) -> False
        _ -> True
  when nested $ modifyStrict $ \s -> s {streamProblems =
    (what ++ " is in tagged content" ++ (if kind == InArtifact then "" else " or in an artifact")
     ++ ": marked content with an MCID cannot contain an artifact or other marked content with an MCID, "
     ++ "and an artifact cannot contain marked content with an MCID")
    : streamProblems s}
  set_marked kind
  a <- markedContent what start m
  set_marked outer
  return a
 where
  set_marked x = modifyStrict $ \s -> s {streamStructure = (streamStructure s) {openMarked = x}}

-- | Draw text whose text is not the text of the glyphs: for example a
-- ligature, or a hyphenated word. A screen reader and the text extraction
-- use the actual text (@/Span <</ActualText ...>> BDC@). This is not a
-- structure element: it can be in tagged content.
actualText :: T.Text -> Draw a -> Draw a
actualText t =
  markedContent "an actual text (actualText)"
    (mconcat [serialize "\n/Span <</ActualText ", toPDF (pdfTextString t), serialize ">> BDC"])

-- | An annotation in a structure element. PDF/UA needs it for each
-- annotation: a link in a 'Link' element with the text of the link, a
-- form field in a 'Form' element, another annotation in an 'Annot'
-- element. A link must have a text (@/Contents@); another annotation
-- can have it, or the 'structAlt' of its element. A link to the first page:
--
-- > link <- newStructElement Link defaultStructOptions (Just p)
-- > drawWithPage page $ do
-- >   tagged link $ drawText (text font 10 10 "page 1")
-- >   taggedAnnotation link (PDFLink "Go to the first page" [10, 8, 40, 20] firstPage 0 300 False)
taggedAnnotation :: (PdfObject a, AnnotationObject a) => StructElement -> a -> Draw ()
taggedAnnotation (StructElement n t) a = do
  base <- asks structKeyBase
  ss <- gets streamStructure
  let !used = usedKeys ss
      -- lazy: see Note [Structure tree]
      key = base + used
      PDFName subtype = annotationType a
      -- the empty text strings: literal, hexadecimal, and UTF-16BE with a
      -- byte order mark
      -- lazy: the text can use a value that is known after the drawing
      no_text = toLazyByteString (toPDF (annotationContent a)) `elem` map C.pack ["()", "<>", "<FEFF>", "(\254\255)"]
      !mark = MarkAnnotation n t key subtype no_text
  set_structure ss { usedKeys = used + 1
                   , structMarks = mark : structMarks ss
                   , markCount = markCount ss + 1 }
  newAnnotation (TaggedAnnotation key a)

-- | An annotation in a structure element, with its key in the parent tree
-- (@/StructParent@). See 'taggedAnnotation'. The key is lazy:
-- see Note [Structure tree]
data TaggedAnnotation a = TaggedAnnotation Int a

instance AnnotationObject a => PdfObject (TaggedAnnotation a) where
  toPDF = toPDF . dictFromList . annotationDict

instance AnnotationObject a => PdfLengthInfo (TaggedAnnotation a) where

instance AnnotationObject a => AnnotationObject (TaggedAnnotation a) where
  -- The annotation adds its object, with the other effects that it needs.
  -- Then the object gets the dictionary with /StructParent.
  addAnnotation annotation@(TaggedAnnotation key a) = do
    PDFReference r <- addAnnotation a
    updateObject (PDFReference r) annotation
    modifyStrict $ \s -> s {structure = let st = structure s in st {stAnnotations = IM.insert key r (stAnnotations st)}}
    return (PDFReference r)
  annotationType (TaggedAnnotation _ a) = annotationType a
  annotationContent (TaggedAnnotation _ a) = annotationContent a
  annotationRect (TaggedAnnotation _ a) = annotationRect a
  annotationDict (TaggedAnnotation key a) =
    filter ((/= PDFName "StructParent") . fst) (annotationDict a) ++ [entry "StructParent" (PDFInteger key)]
  annotationToGlobalCoordinates (TaggedAnnotation key a) =
    TaggedAnnotation key <$> annotationToGlobalCoordinates a

-- | Write the document as PDF/UA-1 (ISO 14289-1), a document for
-- accessibility. Call it once, anywhere in the 'PDF' action. The document
-- needs a title and a language ('documentTitle' and 'documentLanguage'),
-- embedded fonts, and a structure tree with all the content. An encrypted
-- PDF/UA document must permit the extraction for accessibility:
-- 'Graphics.PDF.Encryption.encryptPdf' refuses to encrypt it without
-- 'Graphics.PDF.Encryption.permExtractForAccessibility'. HPDF cannot tag
-- the field of a signature yet, so a PDF/UA document cannot be signed:
-- 'Graphics.PDF.Signature.addSignature' is a problem of the document, and
-- 'Graphics.PDF.Signature.addSignatureField' refuses a PDF/UA file.
-- See Note [PDF/UA] in Graphics.PDF.LowLevel.StructureTree
setPDFUA :: Monad m => PDFT m ()
setPDFUA = modifyStrict $ \s -> s {structure = (structure s) {stUniversal = True}}
