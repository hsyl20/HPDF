{-# LANGUAGE OverloadedStrings #-}
-- | The structure tree (tagged PDF) of the builder.
-- See Note [Structure tree] in Graphics.PDF.Structure
module Tests.Structure (tests) where

import Test.Tasty (TestTree, testGroup)
import Tests.Common
import Graphics.PDF hiding (Note)
import Graphics.PDF.Structure
import Graphics.PDF.Archive (PDFA(..), pdfa3b, setPDFA, xmpPacket)
import Graphics.PDF.Signature (addSignature, addSignatureField, signature)
import Graphics.PDF.Encryption (Encryption(..), Permissions(..), encryptPdf, noPermissions)
import qualified Graphics.PDF.File as F
import Control.Monad (forM_, replicateM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap.Strict as IM
import qualified Data.List as List
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Either (isRight)

tests :: TestTree
tests = testGroup "Structure"
  [ test "markedContent" test_markedContent
  , test "treeOnTwoPages" test_treeOnTwoPages
  , test "taggedAnnotations" test_taggedAnnotations
  , test "pdfaAnnotation" test_pdfaAnnotation
  , test "optionsAndRoles" test_optionsAndRoles
  , test "structureProblems" test_structureProblems
  , test "universalAccessibility" test_universalAccessibility
  , test "universalProblems" test_universalProblems
  , test "pdfaLevelA" test_pdfaLevelA
  , test "lazyDrawings" test_lazyDrawings
  , test "strictDrawingAfterLazyOnes" test_strictDrawingAfterLazyOnes
  , test "universalTablesAndLists" test_universalTablesAndLists
  , test "encryptedUniversalDocument" test_encryptedUniversalDocument
  , test "signedUniversalFile" test_signedUniversalFile
  , test "noStructure" test_noStructure
  ]

info :: PDFDocumentInfo
info = standardDocInfo {documentTitle = "Tagged", documentLanguage = "en-GB"}

-- | The document, read back. With object streams or with a
-- cross-reference table.
render :: Bool -> PDF () -> IO F.PdfFile
render os = render_with info {objectStreams = os}

render_with :: PDFDocumentInfo -> PDF a -> IO F.PdfFile
render_with i doc = parsed (renderPdfE i (PDFRect 0 0 200 200) (doc >> return ()))

-- | The XMP metadata of a document
metadata_of :: F.PdfFile -> IO BS.ByteString
metadata_of f = case F.dictLookup "Metadata" (catalog f) of
  Just (F.Ref m _) | Just (F.Stream _ bytes) <- F.getObject f m -> return bytes
  other -> assertFailure ("metadata: " ++ show other)

problems :: PDFDocumentInfo -> PDF a -> [String]
problems i doc = either id (const []) (renderPdfE i (PDFRect 0 0 200 200) (doc >> return ()))

-- | The document has a problem that contains this text
has_problem_in :: PDFDocumentInfo -> String -> PDF a -> IO ()
has_problem_in i p doc = assertBoolVerbose (show (p, problems i doc)) (any (p `List.isInfixOf`) (problems i doc))

has_problem :: String -> PDF a -> IO ()
has_problem = has_problem_in info

no_problem :: PDFDocumentInfo -> PDF a -> IO ()
no_problem i doc = assertEqual [] (problems i doc)

-- | The problems of a PDF/UA document
ua_problems :: PDF a -> [String]
ua_problems doc = problems info (setPDFUA >> doc)

-- | A PDF/UA document has a problem that contains this text
has_ua_problem :: String -> PDF a -> IO ()
has_ua_problem p doc = has_problem p (setPDFUA >> doc)

-- | The only annotation of a page
annotation_of :: F.PdfFile -> Int -> IO Int
annotation_of f p = case look f "Annots" (object_dict f p) of
  F.Array [F.Ref a _] -> return a
  other -> assertFailure ("annots: " ++ show other)

-- | A new page with this drawing
page_with :: Draw a -> PDF a
page_with d = do
  page <- addPage Nothing
  drawWithPage page d

object_dict :: F.PdfFile -> Int -> F.Dict
object_dict f n = case F.getObject f n of
  Just (F.Plain (F.Dict d)) -> d
  Just (F.Stream d _) -> d
  _ -> M.empty

root :: F.PdfFile -> F.Dict
root f = asDict f (look f "StructTreeRoot" (catalog f))

-- | The structure elements of this type
elements :: F.PdfFile -> BS.ByteString -> [Int]
elements f s = [ n | (n, (_, F.Plain (F.Dict d))) <- IM.toList (F.pdfObjects f)
                   , M.lookup "Type" d == Just (F.Name "StructElem"), M.lookup "S" d == Just (F.Name s) ]

element :: F.PdfFile -> BS.ByteString -> IO Int
element f s = case elements f s of
  [n] -> return n
  ns -> assertFailure ("element " ++ show s ++ ": " ++ show ns)

ref :: Int -> F.Value
ref n = F.Ref n 0

int :: Int -> F.Value
int = F.Integer . toInteger

pages :: F.PdfFile -> [Int]
pages f = map fst (F.pdfPages f)

first_page :: F.PdfFile -> Int
first_page f = case pages f of { p : _ -> p; [] -> 0 }

-- | The decoded content of a page
page_content :: F.PdfFile -> Int -> IO BS.ByteString
page_content f p = case F.dictLookup "Contents" (object_dict f p) of
  Just (F.Ref c _) | Just (F.Stream d bytes) <- F.getObject f c -> either assertFailure return (F.decodeStream maxBound d bytes)
  other -> assertFailure ("contents: " ++ show other)

has :: BS.ByteString -> BS.ByteString -> IO ()
has needle content = assertBoolVerbose (show (needle, content)) (needle `BS.isInfixOf` content)

line :: Draw ()
line = stroke (Line 0 0 100 100)

-- | MCIDs from 0 on each page, over two drawings; artifacts and actual
-- text.
test_markedContent :: IO ()
test_markedContent = forM_ [False, True] $ \os -> do
  f <- render os $ do
    p <- newStructElement P defaultStructOptions Nothing
    page <- addPage Nothing
    drawWithPage page $ do
      tagged p line
      artifact ArtifactFooter line
      artifact ArtifactOther line
    drawWithPage page $ tagged p (actualText "fi" line)
    page2 <- addPage Nothing
    drawWithPage page2 $ tagged p line
  [one, two] <- mapM (page_content f) (pages f)
  has "/P <</MCID 0>> BDC" one
  has "/P <</MCID 1>> BDC" one
  has "/Artifact <</Type /Pagination /Subtype /Footer>> BDC" one
  has "/Artifact BMC" one
  has "/Span <</ActualText (fi)>> BDC" one
  assertEqual 5 (length (occurrences "EMC" one))
  has "/P <</MCID 0>> BDC" two

-- | The tree: kids in the order of the program, an element on two pages,
-- the parent tree.
test_treeOnTwoPages :: IO ()
test_treeOnTwoPages = forM_ [False, True] $ \os -> do
  f <- render os $ do
    doc <- newStructElement Document defaultStructOptions Nothing
    h1 <- newStructElement H1 defaultStructOptions (Just doc)
    page <- addPage Nothing
    drawWithPage page $ tagged h1 line
    p <- newStructElement P defaultStructOptions (Just doc)
    drawWithPage page $ tagged p line
    sect <- newStructElement Sect defaultStructOptions (Just doc)
    page2 <- addPage Nothing
    drawWithPage page2 $ tagged p line
    _ <- newStructElement Div defaultStructOptions (Just sect)
    return ()
  [doc, h1, p, sect, divi] <- mapM (element f) ["Document", "H1", "P", "Sect", "Div"]
  let [page, page2] = pages f
      r = root f
      root_ref = F.dictLookup "StructTreeRoot" (catalog f)
  assertEqual (F.Dict (M.fromList [("Marked", F.Bool True)])) (look f "MarkInfo" (catalog f))
  assertEqual (F.Array [ref doc]) (look f "K" r)
  assertEqual (F.Array [ref h1, ref p, ref sect]) (look f "K" (object_dict f doc))
  assertEqual root_ref (F.dictLookup "P" (object_dict f doc))
  assertEqual (Just (ref doc)) (F.dictLookup "P" (object_dict f h1))
  assertEqual (F.Array [int 0]) (look f "K" (object_dict f h1))
  assertEqual (Just (ref page)) (F.dictLookup "Pg" (object_dict f h1))
  -- the paragraph continues on the second page
  assertEqual (F.Array [int 1, F.Dict (M.fromList [("Type", F.Name "MCR"), ("Pg", ref page2), ("MCID", int 0)])])
              (look f "K" (object_dict f p))
  assertEqual (Just (ref page)) (F.dictLookup "Pg" (object_dict f p))
  assertEqual (F.Array [ref divi]) (look f "K" (object_dict f sect))
  assertEqual F.Null (look f "K" (object_dict f divi))
  assertEqual F.Null (look f "Pg" (object_dict f divi))
  assertEqual (int 0) (look f "StructParents" (object_dict f page))
  assertEqual (int 1) (look f "StructParents" (object_dict f page2))
  assertEqual F.Null (look f "Tabs" (object_dict f page))
  assertEqual (F.Array [int 0, F.Array [ref h1, ref p], int 1, F.Array [ref p]])
              (look f "Nums" (asDict f (look f "ParentTree" r)))
  assertEqual (int 2) (look f "ParentTreeNextKey" r)

-- | An annotation in a Link element: /StructParent, /OBJR, /Tabs
test_taggedAnnotations :: IO ()
test_taggedAnnotations = forM_ [False, True] $ \os -> do
  f <- render os $ do
    link <- newStructElement Link defaultStructOptions Nothing
    page <- addPage Nothing
    drawWithPage page $ do
      tagged link line
      taggedAnnotation link (PDFLink "top" [0, 0, 100, 100] page 0 200 False)
    page2 <- addPage Nothing
    drawWithPage page2 $ taggedAnnotation link (PDFLink "top" [0, 0, 50, 50] page 0 200 False)
  link <- element f "Link"
  let [page, page2] = pages f
  a1 <- annotation_of f page
  a2 <- annotation_of f page2
  assertEqual (int 0) (look f "StructParent" (object_dict f a1))
  assertEqual (int 1) (look f "StructParent" (object_dict f a2))
  assertEqual (F.Name "S") (look f "Tabs" (object_dict f page))
  assertEqual (F.Name "S") (look f "Tabs" (object_dict f page2))
  let objr a p = F.Dict (M.fromList [("Type", F.Name "OBJR"), ("Pg", ref p), ("Obj", ref a)])
  assertEqual (F.Array [int 0, objr a1 page, objr a2 page2]) (look f "K" (object_dict f link))
  -- the keys of the annotations come first; the page with content after
  assertEqual (int 2) (look f "StructParents" (object_dict f page))
  assertEqual F.Null (look f "StructParents" (object_dict f page2))
  assertEqual (F.Array [int 0, ref link, int 1, ref link, int 2, F.Array [ref link]])
              (look f "Nums" (asDict f (look f "ParentTree" (root f))))
  assertEqual (int 3) (look f "ParentTreeNextKey" (root f))
  -- two drawings of one page, with an annotation in each
  g <- render os $ do
    link <- newStructElement Link defaultStructOptions Nothing
    page <- addPage Nothing
    drawWithPage page $ taggedAnnotation link (PDFLink "a" [0, 0, 10, 10] page 0 200 False)
    page2 <- addPage Nothing
    drawWithPage page2 $ taggedAnnotation link (PDFLink "b" [0, 0, 10, 10] page 0 200 False)
    drawWithPage page $ taggedAnnotation link (PDFLink "c" [0, 0, 10, 10] page 0 200 False)
  let parents = [ (look g "Contents" d, look g "StructParent" d)
                | (_, (_, F.Plain (F.Dict d))) <- IM.toList (F.pdfObjects g), M.lookup "Subtype" d == Just (F.Name "Link") ]
  assertEqual [(utf16 "a", int 0), (utf16 "b", int 1), (utf16 "c", int 2)] (List.sortOn show parents)
  assertEqual (int 3) (look g "ParentTreeNextKey" (root g))

-- | In a PDF/A document, the annotation has the Print flag and its key
test_pdfaAnnotation :: IO ()
test_pdfaAnnotation = do
  let doc = do
        setPDFA (pdfa3b fakeIcc)
        link <- newStructElement Link defaultStructOptions Nothing
        page <- addPage Nothing
        drawWithPage page $ taggedAnnotation link (PDFLink "top" [0, 0, 100, 100] page 0 200 False)
  f <- render_with info doc
  a <- annotation_of f (first_page f)
  assertEqual (int 0) (look f "StructParent" (object_dict f a))
  assertEqual (int 4) (look f "F" (object_dict f a))

-- | Options, attributes, role map, /ID of a note, /Lang, title
test_optionsAndRoles :: IO ()
test_optionsAndRoles = forM_ [False, True] $ \os -> do
  f <- render os $ do
    let remark = Custom "Remark" Note
    fig <- newStructElement Figure defaultStructOptions
             { structTitle = Just "Figure 1", structLanguage = Just "fr-FR", structAlt = Just "Une ligne"
             , structActualText = Just "/", structExpansion = Just "e"
             , structAttributes = [BBox 0 0 100 100] } Nothing
    th <- newStructElement TH defaultStructOptions {structAttributes = [Scope ScopeColumn, ColSpan 2]} Nothing
    l <- newStructElement L defaultStructOptions {structAttributes = [Numbering ListDecimal]} Nothing
    note <- newStructElement remark defaultStructOptions Nothing
    _ <- newStructElement (Custom "Aside" remark) defaultStructOptions Nothing
    page <- addPage Nothing
    drawWithPage page $ mapM_ (`tagged` line) [fig, th, l, note]
  [fig, th, l, note, aside] <- mapM (element f) ["Figure", "TH", "L", "Remark", "Aside"]
  let d = object_dict f fig
  assertEqual (F.String "Figure 1") (look f "T" d)
  assertEqual (F.String "fr-FR") (look f "Lang" d)
  assertEqual (F.String "Une ligne") (look f "Alt" d)
  assertEqual (F.String "/") (look f "ActualText" d)
  assertEqual (F.String "e") (look f "E" d)
  assertEqual (F.Dict (M.fromList [("O", F.Name "Layout"), ("BBox", F.Array (map int [0, 0, 100, 100]))])) (look f "A" d)
  assertEqual (F.Dict (M.fromList [("O", F.Name "Table"), ("Scope", F.Name "Column"), ("ColSpan", int 2)]))
              (look f "A" (object_dict f th))
  assertEqual (F.Dict (M.fromList [("O", F.Name "List"), ("ListNumbering", F.Name "Decimal")]))
              (look f "A" (object_dict f l))
  assertEqual (F.Dict (M.fromList [("Remark", F.Name "Note"), ("Aside", F.Name "Remark")])) (look f "RoleMap" (root f))
  -- a note has an /ID, which the /IDTree gives
  [note_id, aside_id] <- mapM (\n -> case look f "ID" (object_dict f n) of
                                     F.String s -> return s
                                     other -> assertFailure (show other)) [note, aside]
  assertEqual (F.Array (concat [ [F.String i, ref n] | (i, n) <- List.sortOn fst [(note_id, note), (aside_id, aside)] ]))
              (look f "Names" (asDict f (look f "IDTree" (root f))))
  assertEqual F.Null (look f "ID" (object_dict f fig))
  assertEqual (F.String "en-GB") (look f "Lang" (catalog f))
  assertEqual (utf16 "Tagged") (look f "Title" (infoDict f))
  -- the role map has the types that a type of the document is
  g <- render os $ do
    aside <- newStructElement (Custom "Aside" (Custom "Remark" Note)) defaultStructOptions Nothing
    page <- addPage Nothing
    drawWithPage page (tagged aside line)
  assertEqual (F.Dict (M.fromList [("Remark", F.Name "Note"), ("Aside", F.Name "Remark")])) (look g "RoleMap" (root g))

-- | The problems of the structure in all the documents
test_structureProblems :: IO ()
test_structureProblems = do
  has_problem "is in tagged content" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with $ tagged p (tagged p line)
  has_problem "is in tagged content" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with $ artifact ArtifactOther (tagged p line)
  has_problem "is in tagged content" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with $ tagged p (artifact ArtifactLayout line)
  -- an artifact can contain an artifact
  no_problem info $ do
    _ <- newStructElement P defaultStructOptions Nothing
    page_with $ artifact ArtifactHeader (artifact ArtifactLayout line)
  -- actualText and layers can be in tagged content
  no_problem info $ do
    p <- newStructElement P defaultStructOptions Nothing
    layer <- createLayer "Layer" defaultLayerOptions
    page_with $ tagged p (actualText "x" (inLayer layer line))
  has_problem "a path is open" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with $ do
      beginPath (0 :+ 0)
      tagged p (lineto (10 :+ 10))
      strokePath
  has_problem "a path is open" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with $ do
      tagged p (beginPath (0 :+ 0) >> lineto (10 :+ 10))
      strokePath
  has_problem "form XObject or a pattern is not supported" $ do
    p <- newStructElement P defaultStructOptions Nothing
    form <- createPDFXForm 0 0 10 10 (tagged p line)
    page_with (drawXObject form)
  -- the fix: tag the Do
  no_problem info $ do
    p <- newStructElement Figure defaultStructOptions Nothing
    form <- createPDFXForm 0 0 10 10 line
    page_with (tagged p (drawXObject form))
  -- elements of another document, with and without elements in this one
  -- object 51 of another document: this document does not have it
  let other = fst (stepPDF (replicateM_ 50 (newStructElement P defaultStructOptions Nothing)
                            >> newStructElement P defaultStructOptions Nothing)
                           (emptyPdfBuilder standardDocInfo (PDFRect 0 0 200 200)))
  has_problem "a structure element of another document" $ page_with (tagged other line)
  has_problem "a structure element of another document" $ do
    _ <- newStructElement P defaultStructOptions Nothing
    page_with (tagged other line)
  has_problem "a structure element of another document" $ do
    _ <- newStructElement P defaultStructOptions (Just other)
    page_with line
  -- the number of an element of another document is an element of this
  -- document, of another type
  let h1 = fst (stepPDF (newStructElement H1 defaultStructOptions Nothing) (emptyPdfBuilder standardDocInfo (PDFRect 0 0 200 200)))
  -- used before the first element of this document
  has_problem "a structure element of another document is used" $ do
    page_with (tagged other line)
    p <- newStructElement P defaultStructOptions Nothing
    page_with (tagged p line)
  has_problem "a structure element of another document is used (object 1)" $ do
    _ <- newStructElement P defaultStructOptions Nothing
    page_with (tagged h1 line)
  -- a parent of another document: a cycle of /P
  has_problem "a structure element of another document is used as a parent" $ do
    _ <- newStructElement P defaultStructOptions Nothing
    -- the number of h1 is the P of this document
    p <- newStructElement P defaultStructOptions (Just h1)
    _ <- newStructElement Span defaultStructOptions (Just p)
    page_with line
  has_problem "the element TD has a RowSpan or a ColSpan below 1" $ do
    td <- newStructElement TD defaultStructOptions {structAttributes = [ColSpan 0]} Nothing
    page_with (tagged td line)
  has_problem "an actual text (actualText) starts or ends while a path is open" $
    page_with (beginPath (0 :+ 0) >> actualText "x" (lineto (10 :+ 10) >> strokePath))
  has_problem "is given as two different types" $ do
    _ <- newStructElement (Custom "Remark" Note) defaultStructOptions Nothing
    _ <- newStructElement (Custom "Remark" P) defaultStructOptions Nothing
    page_with line
  -- the first and the last standard types too
  forM_ ["P", "Document", "Form"] $ \name -> has_problem "is a standard type" $ do
    _ <- newStructElement (Custom name Span) defaultStructOptions Nothing
    page_with line
  has_problem "has a BBox with a number that is not finite" $ do
    fig <- newStructElement Figure defaultStructOptions {structAttributes = [BBox 0 (0 / 0) 1 1]} Nothing
    page_with (tagged fig line)
  has_problem "has a BBox with a number that is not finite" $ do
    fig <- newStructElement Figure defaultStructOptions {structAttributes = [BBox 0 0 (1 / 0) 1]} Nothing
    page_with (tagged fig line)
  forM_ ["Artifact", "OC"] $ \n -> has_problem "is the tag of an artifact or of a layer" $ do
    _ <- newStructElement (Custom n P) defaultStructOptions Nothing
    page_with line
  has_problem "has a NUL character" $ do
    _ <- newStructElement (Custom "a\0b" Span) defaultStructOptions Nothing
    page_with line
  has_problem "is longer than 127 bytes in UTF-8" $ do
    _ <- newStructElement (Custom (T.replicate 64 "\233") Span) defaultStructOptions Nothing
    page_with line
  -- 63 two-byte characters are 126 bytes
  no_problem info $ do
    s <- newStructElement (Custom (T.replicate 63 "\233") Span) defaultStructOptions Nothing
    page_with (tagged s line)
  has_problem "empty name" $ do
    _ <- newStructElement (Custom "" Span) defaultStructOptions Nothing
    page_with line
  -- no PDF/UA: untagged content and annotations are permitted
  no_problem standardDocInfo $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with $ do
      tagged p line
      line
      newAnnotation (TextAnnotation "note" [0, 0, 10, 10] Key)

-- | A correct PDF/UA document, and what it has
test_universalAccessibility :: IO ()
test_universalAccessibility = forM_ [False, True] $ \os -> do
  f <- render os $ do
    setPDFUA
    doc <- newStructElement Document defaultStructOptions Nothing
    h1 <- newStructElement H1 defaultStructOptions (Just doc)
    h2 <- newStructElement H2 defaultStructOptions (Just doc)
    fig <- newStructElement Figure defaultStructOptions {structAlt = Just "A line"} (Just doc)
    link <- newStructElement Link defaultStructOptions (Just doc)
    _ <- newStructElement H2 defaultStructOptions (Just doc)
    _ <- newStructElement H1 defaultStructOptions (Just doc)
    page <- addPage Nothing
    drawWithPage page $ do
      mapM_ (`tagged` line) [h1, h2, fig, link]
      taggedAnnotation link (PDFLink "top" [0, 0, 100, 100] page 0 200 False)
      artifact ArtifactPagination line
  assertEqual (F.Bool True) (look f "DisplayDocTitle" (asDict f (look f "ViewerPreferences" (catalog f))))
  xmp <- metadata_of f
  has "<pdfuaid:part>1</pdfuaid:part>" xmp
  has "<dc:title><rdf:Alt><rdf:li xml:lang=\"x-default\">Tagged</rdf:li></rdf:Alt></dc:title>" xmp
  has "<dc:language><rdf:Bag><rdf:li>en-GB</rdf:li></rdf:Bag></dc:language>" xmp
  assertBoolVerbose "no pdfaid" (not ("pdfaid" `BS.isInfixOf` xmp))
  -- the extension schemas are for PDF/A
  assertBoolVerbose "no extension schema" (not ("pdfaExtension" `BS.isInfixOf` xmp))
  -- PDF/UA-1 is for PDF 1.7
  assertEqual (1, 7) (F.pdfVersion f)

-- | The problems of a PDF/UA document. See Note [PDF/UA] in
-- Graphics.PDF.LowLevel.StructureTree
test_universalProblems :: IO ()
test_universalProblems = do
  Right helvetica <- mkStdFont Helvetica
  let ua d = setPDFUA >> d
      tagged_page = do
        p <- newStructElement P defaultStructOptions Nothing
        page_with (tagged p line)
  assertEqual [] (ua_problems tagged_page)
  has_problem_in info {documentTitle = ""} "no title" (ua tagged_page)
  has_problem_in info {documentLanguage = ""} "no language" (ua tagged_page)
  -- the title of PDF/A is the title too
  assertEqual [] (problems info {documentTitle = ""} (ua (setPDFA (pdfa3b fakeIcc) {pdfaTitle = "Tagged"} >> tagged_page)))
  has_ua_problem "page 2: content is not tagged and is not an artifact (the operator S)" $ do
    tagged_page
    page_with line
  has_ua_problem "the operator Do" $ do
    tagged_page
    form <- createPDFXForm 0 0 10 10 line
    p <- newStructElement P defaultStructOptions Nothing
    -- a layer is not a tag
    layer <- createLayer "Layer" defaultLayerOptions
    page_with $ do
      tagged p line
      inLayer layer (drawXObject form)
  -- a layer in tagged content is tagged content
  assertEqual [] $ ua_problems $ do
    p <- newStructElement P defaultStructOptions Nothing
    layer <- createLayer "Layer" defaultLayerOptions
    page_with (tagged p (inLayer layer line))
  has_ua_problem "a Text annotation is not tagged" $ do
    tagged_page
    page_with $ artifact ArtifactOther line >> newAnnotation (TextAnnotation "note" [0, 0, 10, 10] Key)
  has_ua_problem "the element Figure has no alternative text" $ do
    fig <- newStructElement Figure defaultStructOptions Nothing
    page_with (tagged fig line)
  has_ua_problem "the element Equation (Formula) has no alternative text" $ do
    formula <- newStructElement (Custom "Equation" Formula) defaultStructOptions Nothing
    page_with (tagged formula line)
  -- an empty /Alt is no alternative text
  has_ua_problem "the element Figure has no alternative text" $ do
    fig <- newStructElement Figure defaultStructOptions {structAlt = Just ""} Nothing
    page_with (tagged fig line)
  has_ua_problem "a Text annotation has no text" $ do
    a <- newStructElement Annot defaultStructOptions {structAlt = Just ""} Nothing
    page_with (tagged a line >> taggedAnnotation a (TextAnnotation "" [0, 0, 10, 10] Key))
  assertEqual [] $ ua_problems $ do
    fig <- newStructElement Figure defaultStructOptions {structActualText = Just "x"} Nothing
    page_with (tagged fig line)
  has_ua_problem "H and numbered headings" $ do
    h <- newStructElement H defaultStructOptions Nothing
    h1 <- newStructElement H1 defaultStructOptions Nothing
    page_with (tagged h line >> tagged h1 line)
  -- H alone is correct
  assertEqual [] $ ua_problems $ do
    h <- newStructElement H defaultStructOptions Nothing
    page_with (tagged h line >> artifact ArtifactOther line)
  -- a sequence with a dictionary and no MCID is not tagged content
  has_ua_problem "page 1: content is not tagged" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with (tagged p line >> actualText "x" line)
  has_ua_problem "PDF/UA: the document needs a structure tree" $ page_with (artifact ArtifactOther line)
  -- an artifact in a form that tagged content draws, also through a form
  has_ua_problem "has an artifact and is drawn in tagged content" $ do
    inner <- createPDFXForm 0 0 10 10 (artifact ArtifactLayout line)
    form <- createPDFXForm 0 0 10 10 (drawXObject inner)
    p <- newStructElement Figure defaultStructOptions {structAlt = Just "x"} Nothing
    page_with (tagged p (drawXObject form))
  -- in an artifact, it is correct
  assertEqual [] $ ua_problems $ do
    form <- createPDFXForm 0 0 10 10 (artifact ArtifactLayout line)
    p <- newStructElement P defaultStructOptions Nothing
    page_with (tagged p line >> artifact ArtifactOther (drawXObject form))
  -- the type of the element of an annotation, and its text
  has_ua_problem "a Link annotation is in a P element, not in a Link element" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page <- addPage Nothing
    drawWithPage page (tagged p line >> taggedAnnotation p (PDFLink "top" [0, 0, 10, 10] page 0 200 False))
  has_ua_problem "a Text annotation is in a P element, not in an Annot element" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with (tagged p line >> taggedAnnotation p (TextAnnotation "note" [0, 0, 10, 10] Key))
  assertEqual [] $ ua_problems $ do
    a <- newStructElement Annot defaultStructOptions Nothing
    page_with (tagged a line >> taggedAnnotation a (TextAnnotation "note" [0, 0, 10, 10] Key))
  -- an annotation other than a link can have the text of its element
  assertEqual [] $ ua_problems $ do
    a <- newStructElement Annot defaultStructOptions {structAlt = Just "A note"} Nothing
    page_with (tagged a line >> taggedAnnotation a (TextAnnotation "" [0, 0, 10, 10] Key))
  has_ua_problem "a Text annotation has no text" $ do
    a <- newStructElement Annot defaultStructOptions Nothing
    page_with (tagged a line >> taggedAnnotation a (TextAnnotation "" [0, 0, 10, 10] Key))
  -- a link needs its text, also with /Alt on its element
  has_ua_problem "a Link annotation has no text" $ do
    link <- newStructElement Link defaultStructOptions {structAlt = Just "top"} Nothing
    page <- addPage Nothing
    drawWithPage page (tagged link line >> taggedAnnotation link (PDFLink "" [0, 0, 10, 10] page 0 200 False))
  has_ua_problem "a Link annotation has no text" $ do
    link <- newStructElement Link defaultStructOptions Nothing
    page <- addPage Nothing
    drawWithPage page (tagged link line >> taggedAnnotation link (PDFLink "" [0, 0, 10, 10] page 0 200 False))
  has_ua_problem "a form field is not tagged: HPDF cannot tag the field of a signature" $ do
    tagged_page
    page <- addPage Nothing
    drawWithPage page (artifact ArtifactOther line)
    addSignature page signature
  -- H: one for each element
  has_ua_problem "an element has more than one H child" $ do
    doc <- newStructElement Document defaultStructOptions Nothing
    h <- newStructElement H defaultStructOptions (Just doc)
    h' <- newStructElement H defaultStructOptions (Just doc)
    page_with (tagged h line >> tagged h' line)
  assertEqual [] $ ua_problems $ do
    doc <- newStructElement Document defaultStructOptions Nothing
    hs <- mapM (\_ -> newStructElement Sect defaultStructOptions (Just doc) >>= newStructElement H defaultStructOptions . Just) [1 :: Int, 2]
    page_with (mapM_ (`tagged` line) hs)
  -- PDF/UA forbids /AS: no usage of a layer
  has_ua_problem "PDF/UA: the layer \"Print\" has a usage" $ do
    layer <- createLayer "Print" defaultLayerOptions {layerPrint = Just True}
    p <- newStructElement P defaultStructOptions Nothing
    page_with (tagged p (inLayer layer line))
  -- a language tag
  has_problem_in info {documentLanguage = "en_GB"} "the language \"en_GB\" is not a language tag" (ua tagged_page)
  has_ua_problem "the language \"fr FR\" is not a language tag" $ do
    p <- newStructElement P defaultStructOptions {structLanguage = Just "fr FR"} Nothing
    page_with (tagged p line)
  forM_ ["en-G_B", "englishes", "en-"] $ \l ->
    has_problem_in info {documentLanguage = l} "is not a language tag" (ua tagged_page)
  assertEqual [] $ ua_problems $ do
    p <- newStructElement P defaultStructOptions {structLanguage = Just "zh-Hant-TW"} Nothing
    page_with (tagged p line)
  -- a Form element needs a widget
  has_ua_problem "the element Form needs the field of a form" $ do
    form <- newStructElement Form defaultStructOptions Nothing
    page_with (tagged form line)
  has_ua_problem "the first numbered heading is H2" $ do
    h <- newStructElement H2 defaultStructOptions Nothing
    page_with (tagged h line)
  -- the order of the tree, not the order of the creation
  has_ua_problem "the heading H3 follows the heading H1" $ do
    doc <- newStructElement Document defaultStructOptions Nothing
    sect1 <- newStructElement Sect defaultStructOptions (Just doc)
    sect2 <- newStructElement Sect defaultStructOptions (Just doc)
    h3 <- newStructElement H3 defaultStructOptions (Just sect2)
    h1 <- newStructElement H1 defaultStructOptions (Just sect1)
    page_with (tagged h1 line >> tagged h3 line)
  has_ua_problem "PDF/UA: the font Helvetica is not embedded" $ do
    p <- newStructElement P defaultStructOptions Nothing
    page_with $ tagged p $ drawText $ text (PDFFont helvetica 10) 0 0 "x"

-- | Tables and lists in a PDF/UA document. See Note [PDF/UA] in
-- Graphics.PDF.LowLevel.StructureTree
test_universalTablesAndLists :: IO ()
test_universalTablesAndLists = do
  let el t p = newStructElement t defaultStructOptions (Just p)
      el_with t as p = newStructElement t defaultStructOptions {structAttributes = as} (Just p)
      th = el_with TH [Scope ScopeColumn]
      -- a table whose rows have these cells (row span, column span)
      table rows = do
        tbl <- newStructElement Table defaultStructOptions Nothing
        cells <- concat <$> mapM (\row -> do
          tr <- el TR tbl
          mapM (\(r, c) -> el_with TD [RowSpan r, ColSpan c] tr) row) rows
        page_with (mapM_ (`tagged` line) cells)
        return tbl
  assertEqual [] (ua_problems (table [[(1, 1), (1, 1)], [(1, 2)]]))
  -- the first cell spans two rows
  assertEqual [] (ua_problems (table [[(2, 1), (1, 1)], [(1, 1)], [(1, 1), (1, 1)]]))
  has_ua_problem "the rows of a table do not have the same number of columns: 2 1" (table [[(1, 1), (1, 1)], [(1, 1)]])
  has_ua_problem "the rows of a table do not have the same number of columns: 2 3" (table [[(2, 1), (1, 1)], [(1, 1), (1, 1)]])
  -- a cell that spans rows after the last row
  has_ua_problem "the rows of a table do not have the same number of columns: 2 2 1" (table [[(1, 1), (1, 1)], [(3, 1), (1, 1)]])
  -- cells that overlap, with the same number of columns
  has_ua_problem "cells of a table overlap" (table [[(1, 1), (2, 1), (1, 1)], [(1, 2), (1, 1)]])
  -- the cells above stay in the order of their columns: the cell of the
  -- third row goes after them, and overlaps nothing
  assertBoolVerbose "no overlap" $ not $ any ("overlap" `List.isInfixOf`) $
    ua_problems (table [[(3, 1), (1, 1), (3, 1), (1, 1)], [(2, 1)], [(1, 2)]])
  -- a large span costs nothing
  assertEqual [] (ua_problems (table [[(1, maxBound)], [(1, maxBound)]]))
  assertEqual [] (ua_problems (table [[(2, 10 ^ (12 :: Int)), (1, 1)], [(1, 1)]]))
  -- a large row span after the last row: one width for each span
  has_ua_problem "the rows of a table do not have the same number of columns: 2 1" (table [[(maxBound, 1), (1, 1)]])
  has_ua_problem "the rows of a table do not have the same number of columns: 3 2 1" (table [[(3, 1), (2, 1), (1, 1)]])
  has_ua_problem "do not have the same number of columns" (table [[(1, maxBound)], [(1, maxBound - 1)]])
  -- the rows of THead and TBody
  assertEqual [] $ ua_problems $ do
    tbl <- newStructElement Table defaultStructOptions Nothing
    cells <- mapM (\section -> el section tbl >>= el TR >>= th) [THead, TBody]
    page_with (mapM_ (`tagged` line) cells)
  has_ua_problem "the rows of a table do not have the same number of columns: 2 1" $ do
    tbl <- newStructElement Table defaultStructOptions Nothing
    head_row <- el THead tbl >>= el TR
    body_row <- el TBody tbl >>= el TR
    cells <- sequence [th head_row, th head_row, el TD body_row]
    page_with (mapM_ (`tagged` line) cells)
  has_ua_problem "a P element is in a Table element" $ do
    tbl <- table [[(1, 1)]]
    p <- el P tbl
    page_with (tagged p line)
  has_ua_problem "a Table element has content" $ do
    tbl <- table [[(1, 1)]]
    page_with (tagged tbl line)
  has_ua_problem "a TR element is not in a Table, THead, TBody or TFoot element" $ do
    tr <- newStructElement TR defaultStructOptions Nothing
    td <- el TD tr
    page_with (tagged td line)
  has_ua_problem "a TD element is not in a TR element" $ do
    td <- newStructElement TD defaultStructOptions Nothing
    page_with (tagged td line)
  has_ua_problem "a P element is in an L element" $ do
    l <- newStructElement L defaultStructOptions Nothing
    p <- el P l
    page_with (tagged p line)
  has_ua_problem "an LBody element is not in an LI element" $ do
    l <- newStructElement L defaultStructOptions Nothing
    body <- el LBody l
    page_with (tagged body line)
  assertEqual [] $ ua_problems $ do
    l <- newStructElement L defaultStructOptions Nothing
    li <- el LI l
    parts <- mapM (`el` li) [Lbl, LBody]
    page_with (mapM_ (`tagged` line) parts)
  -- a Lbl can be in a TOCI or in a Note
  assertEqual [] $ ua_problems $ do
    toc <- newStructElement TOC defaultStructOptions Nothing
    toci <- el TOCI toc
    note <- newStructElement Note defaultStructOptions Nothing
    parts <- sequence [el Lbl toci, el Reference toci, el Lbl note, el P note]
    page_with (mapM_ (`tagged` line) parts)
  -- the place and the number of some children
  let with_kids t kids = do
        parent <- newStructElement t defaultStructOptions Nothing
        es <- mapM (\k -> if k == TR then el TR parent >>= el TD else el k parent) kids
        page_with (mapM_ (`tagged` line) es)
  has_ua_problem "the Caption of an L element is not its first child" (with_kids L [LI, Caption])
  has_ua_problem "the Caption of a TOC element is not its first child" (with_kids TOC [TOCI, Caption])
  assertEqual [] (ua_problems (with_kids TOC [Caption, TOCI]))
  has_ua_problem "the Caption of a Table element is not its first or its last child" (with_kids Table [TR, Caption, TR])
  assertEqual [] (ua_problems (with_kids Table [TR, TR, Caption]))
  has_ua_problem "a Table element has more than one Caption" (with_kids Table [Caption, TR, Caption])
  has_ua_problem "a Table element has more than one THead" $ do
    tbl <- newStructElement Table defaultStructOptions Nothing
    cells <- mapM (\section -> el section tbl >>= el TR >>= th) [THead, THead, TBody]
    page_with (mapM_ (`tagged` line) cells)
  has_ua_problem "a Table element has a THead or a TFoot, and no TBody" $ do
    tbl <- newStructElement Table defaultStructOptions Nothing
    cells <- mapM (\section -> el section tbl >>= el TR >>= th) [THead, TFoot]
    page_with (mapM_ (`tagged` line) cells)
  has_ua_problem "a Table element has a THead or a TFoot, and no TBody" $ do
    tbl <- newStructElement Table defaultStructOptions Nothing
    cells <- mapM (\section -> el section tbl >>= el TR >>= th) [TFoot]
    page_with (mapM_ (`tagged` line) cells)
  has_ua_problem "a P element is in a TOC element" (with_kids TOC [P])
  has_ua_problem "a TOCI element is not in a TOC element" $ do
    toci <- newStructElement TOCI defaultStructOptions Nothing
    page_with (tagged toci line)
  has_ua_problem "a TH element has no Scope attribute" $ do
    tbl <- newStructElement Table defaultStructOptions Nothing
    cell <- el TR tbl >>= el TH
    page_with (tagged cell line)

-- | PDF/A level A: a structure tree, all the content tagged, and the
-- pdfuaid extension schema with PDF/UA. The title of 'xmpPacket', and
-- two different titles
test_pdfaLevelA :: IO ()
test_pdfaLevelA = do
  let level_a = setPDFA (pdfa3b fakeIcc) {pdfaConformance = "A"}
  has_problem "needs a structure tree" (level_a >> page_with line)
  has_problem "content is not tagged" $ do
    level_a
    p <- newStructElement P defaultStructOptions Nothing
    page_with (tagged p line >> line)
  let doc = do
        level_a
        setPDFUA
        p <- newStructElement P defaultStructOptions Nothing
        page_with (tagged p line)
  assertEqual [] (problems info doc)
  xmp <- render_with info doc >>= metadata_of
  has "<pdfaid:conformance>A</pdfaid:conformance>" xmp
  has "<pdfaSchema:prefix>pdfuaid</pdfaSchema:prefix>" xmp
  has "<pdfuaid:part>1</pdfuaid:part>" xmp
  assertEqual 1 (length (occurrences "<pdfuaid:part>" xmp))
  -- xmpPacket takes the title of the document when pdfaTitle is empty
  let packet = BL.toStrict (xmpPacket (pdfa3b fakeIcc) info "HPDF")
  has "<rdf:li xml:lang=\"x-default\">Tagged</rdf:li>" packet
  -- two titles
  has_problem "two different titles" (setPDFA (pdfa3b fakeIcc) {pdfaTitle = "Other"} >> page_with line)

-- | A drawing that uses a value known after it, with the structure.
-- See Note [Memory of the drawings] in Graphics.PDF.Document
test_lazyDrawings :: IO ()
test_lazyDrawings = do
  let pages_with :: StructElement -> Int -> Int -> PDF Int
      pages_with p total k = do
        page <- addPage Nothing
        more <- drawWithPage page $ do
          tagged p (stroke (Line 0 0 (fromIntegral k) (fromIntegral total)))
          taggedAnnotation p (PDFLink "top" [0, 0, fromIntegral total, 10] page 0 200 False)
          return (k < 3)
        if more then pages_with p total (k + 1) else return k
      document = do
        p <- newStructElement P defaultStructOptions Nothing
        pages_with p n 1
      (n, builder) = stepPDF document (emptyPdfBuilder standardDocInfo {compressed = False} (PDFRect 0 0 300 200))
  assertEqual 3 n
  f <- parsed (buildPdfE builder)
  p <- element f "P"
  assertEqual 6 (case look f "K" (object_dict f p) of { F.Array ks -> length ks; _ -> 0 })
  -- the text of a tagged link can use a value known after the drawing:
  -- a table of contents with the number of pages
  let toc :: StructElement -> Int -> Int -> PDF Int
      toc link total k = do
        page <- addPage Nothing
        more <- drawWithPage page $ do
          tagged link line
          taggedAnnotation link (PDFLink (T.pack ("page " ++ show k ++ " of " ++ show total)) [0, 0, 10, 10] page 0 200 False)
          return (k < 3)
        if more then toc link total (k + 1) else return k
      (m, toc_builder) = stepPDF (newStructElement Link defaultStructOptions Nothing >>= \link -> toc link m 1)
                                 (emptyPdfBuilder standardDocInfo (PDFRect 0 0 300 200))
  assertEqual 3 m
  g <- parsed (buildPdfE toc_builder)
  assertEqual 3 (length (pages g))
  -- the same keys with the strict drawings
  let strict = do
        el <- newStructElement P defaultStructOptions Nothing
        forM_ [1 :: Int, 2, 3] $ \k -> do
          page <- addPage Nothing
          drawWithPage' page $ do
            tagged el (stroke (Line 0 0 (fromIntegral k) 3))
            taggedAnnotation el (PDFLink "top" [0, 0, 3, 10] page 0 200 False)
  assertEqual (buildPdfE builder) (renderPdfE standardDocInfo {compressed = False} (PDFRect 0 0 300 200) strict)

-- | A strict drawing does not run the lazy drawings of the other pages,
-- in a document with a structure
test_strictDrawingAfterLazyOnes :: IO ()
test_strictDrawingAfterLazyOnes = do
  let go :: StructElement -> Int -> Int -> PDF Int
      go p total k = do
        lazy_page <- addPage Nothing
        drawWithPage lazy_page $ when (total > 1) $ tagged p (stroke (Line 0 0 (fromIntegral total) 1))
        page <- addPage Nothing
        more <- drawWithPage' page $ do
          tagged p line
          taggedAnnotation p (PDFLink "top" [0, 0, 10, 10] page 0 200 False)
          return (k < 3)
        if more then go p total (k + 1) else return k
      document = do
        p <- newStructElement P defaultStructOptions Nothing
        go p n 1
      (n, builder) = stepPDF document (emptyPdfBuilder standardDocInfo (PDFRect 0 0 300 200))
  assertEqual 3 n
  f <- parsed (buildPdfE builder)
  assertEqual 6 (length (pages f))

-- | A document with no element has no structure
test_noStructure :: IO ()
test_noStructure = do
  f <- render False (addPage Nothing >>= \page -> drawWithPage page line)
  assertEqual F.Null (look f "StructTreeRoot" (catalog f))
  assertEqual F.Null (look f "MarkInfo" (catalog f))
  assertEqual F.Null (look f "StructParents" (object_dict f (first_page f)))
  -- no tab order without structure
  h <- render False (addPage Nothing >>= \page -> drawWithPage page (newAnnotation (PDFLink "top" [0, 0, 10, 10] page 0 200 False)))
  assertEqual F.Null (look h "Tabs" (object_dict h (first_page h)))
  -- the title and the language are for all the documents
  assertEqual (F.String "en-GB") (look f "Lang" (catalog f))
  assertEqual (utf16 "Tagged") (look f "Title" (infoDict f))
  assertEqual F.Null (look f "Metadata" (catalog f))
  -- 'standardDocInfo' has no language and no title: no /Lang, no /Title
  assertEqual T.empty (documentTitle standardDocInfo)
  g <- parsed (renderPdfE standardDocInfo (PDFRect 0 0 200 200) (addPage Nothing >> return ()))
  assertEqual F.Null (look g "Lang" (catalog g))
  assertEqual F.Null (look g "Title" (infoDict g))

-- | A PDF/UA document needs the permission to extract for accessibility
-- (ISO 14289-1, 7.16)
test_encryptedUniversalDocument :: IO ()
test_encryptedUniversalDocument = do
  let doc = setPDFUA >> newStructElement P defaultStructOptions Nothing >>= \p -> page_with (tagged p line)
      with_permissions ps = Encryption "" "owner" ps False
  bytes <- either (assertFailure . show) return (renderPdfE info (PDFRect 0 0 200 200) doc)
  refused <- encryptPdf (with_permissions noPermissions) bytes
  assertEqual (Left "a PDF/UA file needs the permission to extract for accessibility (permExtractForAccessibility)") refused
  accepted <- encryptPdf (with_permissions noPermissions {permExtractForAccessibility = True}) bytes
  assertBoolVerbose "encrypted" (isRight accepted)

-- | HPDF cannot tag the field of a signature, so it does not sign a
-- PDF/UA file that it read
test_signedUniversalFile :: IO ()
test_signedUniversalFile = do
  let doc ua = do
        when ua setPDFUA
        p <- newStructElement P defaultStructOptions Nothing
        page_with (tagged p line)
  universal <- render_with info (doc True)
  assertEqual (Left "the file is PDF/UA: HPDF cannot tag the field of a signature yet")
              (fmap (const ()) (addSignatureField signature 1 universal))
  other <- render_with info (doc False)
  assertBoolVerbose "signed" (isRight (addSignatureField signature 1 other))

-- | A text string in UTF-16BE, with a byte order mark
utf16 :: T.Text -> F.Value
utf16 t = F.String (BS.pack [0xFE, 0xFF] <> TE.encodeUtf16BE t)
