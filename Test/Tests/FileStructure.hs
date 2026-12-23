{-# LANGUAGE OverloadedStrings #-}
-- | The structure tree of a file that is read, and its change when a
-- layer is removed. See Note [Structure of a file] in
-- Graphics.PDF.File.Structure
module Tests.FileStructure (tests) where

import Test.Tasty (TestTree, testGroup)
import Tests.Common
import Graphics.PDF hiding (Note)
import Graphics.PDF.Structure
import qualified Graphics.PDF.File as F
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap.Strict as IM
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Either (isLeft)

tests :: TestTree
tests = testGroup "FileStructure"
  [ test "treeOfTheBuilder" test_treeOfTheBuilder
  , test "handMadeTrees" test_handMadeTrees
  , test "treeProblems" test_treeProblems
  , test "removeTaggedContent" test_removeTaggedContent
  , test "removeFormContent" test_removeFormContent
  , test "directRoot" test_directRoot
  , test "hiddenForm" test_hiddenForm
  , test "hiddenImage" test_hiddenImage
  , test "sharedContentStream" test_sharedContentStream
  , test "incrementalUpdate" test_incrementalUpdate
  , test "structureWithoutTheLayer" test_structureWithoutTheLayer
  , test "unreadableTreeStays" test_unreadableTreeStays
  , test "sharedTreeNodes" test_sharedTreeNodes
  , test "emptyLeafKeepsLimits" test_emptyLeafKeepsLimits
  , test "catalogGeneration" test_catalogGeneration
  , test "hiddenFormNotDecoded" test_hiddenFormNotDecoded
  , test "removedAnnotationAppearance" test_removedAnnotationAppearance
  , test "referenceGeneration" test_referenceGeneration
  , test "contentHiddenInTaggedContent" test_contentHiddenInTaggedContent
  , test "streamsOfRemovedStreams" test_streamsOfRemovedStreams
  , test "leafNotSorted" test_leafNotSorted
  ]

------------------------------------------------------------------------
-- Functions

-- | The objects of the structure tree: the elements, the root, the
-- nodes of /ParentTree, and the array objects
structure_objects :: F.PdfFile -> IM.IntMap (Int, F.Object)
structure_objects f = IM.filter structural (F.pdfObjects f)
  where
    structural (_, F.Plain (F.Dict d)) = M.lookup "Type" d `elem` map (Just . F.Name) ["StructElem", "StructTreeRoot"]
                                         || M.member "Nums" d
    structural (_, F.Plain (F.Array _)) = True
    structural _ = False

-- | A tree, with the page indexes and without the object numbers
data Tree = Node T.Text (Maybe F.StructType) [Tree] | Mcid (Maybe Int) Int | Obj
  deriving (Eq, Show)

shape :: F.PdfFile -> F.StructNode -> Tree
shape f n = Node (F.nodeType n) (F.nodeStandardType n) (map kid (F.nodeKids n))
  where
    indexes = IM.fromList (zip (pages f) [0 ..])
    kid k = case k of
      F.KidElement e -> shape f e
      F.KidContent p _ m -> Mcid (p >>= \x -> IM.lookup x indexes) m
      F.KidObject _ _ -> Obj

structure :: F.PdfFile -> IO F.FileStructure
structure = either assertFailure return . F.readStructure F.defaultLimits

shapes :: F.PdfFile -> IO [Tree]
shapes f = map (shape f) . F.structureRoots <$> structure f

-- | Set an object of a file
with_object :: Int -> F.Object -> F.PdfFile -> F.PdfFile
with_object n o f = f {F.pdfObjects = IM.insert n (0, o) (F.pdfObjects f)}

-- | Set an entry of the dictionary of an object (a dictionary or a
-- stream)
with_entry :: Int -> BS.ByteString -> F.Value -> F.PdfFile -> F.PdfFile
with_entry n k v f = f {F.pdfObjects = IM.insert n (change (F.pdfObjects f IM.! n)) (F.pdfObjects f)}
  where
    change (g, F.Plain (F.Dict d)) = (g, F.Plain (F.Dict (M.insert k v d)))
    change (g, F.Stream d s) = (g, F.Stream (M.insert k v d) s)
    change other = error ("with_entry: not a dictionary: " ++ show other)

the_layer :: F.PdfFile -> IO Int
the_layer f = case F.fileLayers <$> F.readLayers f of
  Right [(n, _, _)] -> return n
  other -> assertFailure ("layers: " ++ show other)

------------------------------------------------------------------------
-- Reading

test_treeOfTheBuilder :: IO ()
test_treeOfTheBuilder = forM_ [False, True] $ \os -> do
  f <- renderTagged os $ do
    doc <- newStructElement Document defaultStructOptions Nothing
    h1 <- newStructElement H1 defaultStructOptions {structTitle = Just "Title", structLanguage = Just "fr-FR"} (Just doc)
    page <- addPage Nothing
    drawWithPage page $ tagged h1 line
    p <- newStructElement P defaultStructOptions {structAttributes = attributes} (Just doc)
    drawWithPage page $ tagged p line
    fig <- newStructElement Figure defaultStructOptions {structAlt = Just "A line", structActualText = Just "line", structExpansion = Just "a line"} (Just doc)
    drawWithPage page $ tagged fig line
    remark <- newStructElement (Custom "Remark" Note) defaultStructOptions (Just doc)
    link <- newStructElement Link defaultStructOptions (Just remark)
    page2 <- addPage Nothing
    drawWithPage page2 $ do
      tagged p line
      tagged link line
      taggedAnnotation link (PDFLink "top" [0, 0, 100, 100] page 0 200 False)
  s <- structure f
  assertEqual (Just "en-GB") (F.structureLanguage s)
  assertEqual [("Remark", "Note")] (F.structureRoleMap s)
  assertEqual [ Node "Document" (Just F.Document)
                  [ Node "H1" (Just F.H1) [Mcid (Just 0) 0]
                  , Node "P" (Just F.P) [Mcid (Just 0) 1, Mcid (Just 1) 0]
                  , Node "Figure" (Just F.Figure) [Mcid (Just 0) 2]
                  , Node "Remark" (Just F.Note) [Node "Link" (Just F.Link) [Mcid (Just 1) 1, Obj]] ] ]
              (map (shape f) (F.structureRoots s))
  h1 <- element f "H1"
  link <- element f "Link"
  let [document] = F.structureRoots s
      [F.KidElement h1_node, F.KidElement p_node, F.KidElement fig_node, F.KidElement remark_node] = F.nodeKids document
      [page, page2] = pages f
  assertEqual (Just h1) (F.nodeObject h1_node)
  assertEqual (Just "Title") (F.nodeTitle h1_node)
  assertEqual (Just "fr-FR") (F.nodeLanguage h1_node)
  assertEqual (Just "A line") (F.nodeAlt fig_node)
  assertEqual (Just "line") (F.nodeActualText fig_node)
  assertEqual (Just "a line") (F.nodeExpansion fig_node)
  assertEqual Nothing (F.nodeExpansion h1_node)
  -- the attributes; the /ID of a note
  assertEqual attributes (F.nodeAttributes p_node)
  assertEqual [] (F.nodeAttributes h1_node)
  assertBool (F.nodeId remark_node /= Nothing)
  assertEqual Nothing (F.nodeId h1_node)
  assertEqual [F.KidContent (Just page) Nothing 0] (F.nodeKids h1_node)
  a <- case M.lookup "Annots" (dictOf f page2) of
    Just (F.Array [F.Ref a _]) -> return a
    other -> assertFailure ("/Annots: " ++ show other)
  assertEqual [F.KidContent (Just page2) Nothing 1, F.KidObject (Just page2) a]
              [ k | (n, k) <- kids_of s, n == Just link ]
  where
    attributes = [F.Scope F.ScopeRow, F.RowSpan 2, F.ColSpan 3, F.Numbering F.ListUpperRoman, F.BBox 0 0 100 50.5]
    kids_of s = concatMap walk (F.structureRoots s)
    walk n = [ (F.nodeObject n, k) | k <- F.nodeKids n ] ++ concat [ walk e | F.KidElement e <- F.nodeKids n ]

-- | A file with the catalog 1, the pages 2, the page 4 (its content is
-- 5), and the structure tree root 3 with these entries. The other
-- objects are given.
tree_file :: [(BS.ByteString, F.Value)] -> [(Int, F.Object)] -> F.PdfFile
tree_file root others = F.PdfFile (1, 7) (M.fromList [("Root", ref 1)])
  (IM.fromList [ (n, (0, o)) | (n, o) <- base ++ others ]) Nothing
  where
    base =
      [ (1, plain [("Type", F.Name "Catalog"), ("Pages", ref 2), ("StructTreeRoot", ref 3)])
      , (2, plain [("Type", F.Name "Pages"), ("Kids", F.Array [ref 4]), ("Count", int 1)])
      , (3, plain (("Type", F.Name "StructTreeRoot") : root))
      , (4, plain [("Type", F.Name "Page"), ("Parent", ref 2), ("Contents", ref 5)])
      , (5, F.Stream (M.fromList [("Length", int 0)]) "")
      ]

test_handMadeTrees :: IO ()
test_handMadeTrees = do
  -- /K with one kid; an MCID
  one <- shapes (tree_file [("K", ref 10)] [(10, plain [("S", F.Name "P"), ("Pg", ref 4), ("K", int 7)])])
  assertEqual [Node "P" (Just F.P) [Mcid (Just 0) 7]] one
  -- the page of a parent; an MCR in a form; an OBJR; null and a
  -- reference to no object are ignored. The /Type of the MCR is in a
  -- separate object
  let mcr = dict [("Type", ref 9), ("Stm", ref 6), ("MCID", int 0)]
      objr = dict [("Type", F.Name "OBJR"), ("Obj", ref 8)]
  s <- structure (tree_file [("K", F.Array [ref 10])]
         [ (10, plain [("S", F.Name "Div"), ("Pg", ref 4), ("K", F.Array [ref 11])])
         , (11, plain [("S", F.Name "Span"), ("K", F.Array [mcr, int 3, F.Null, ref 99, objr])])
         , (6, stream [("Subtype", F.Name "Form")] ""), (8, plain [("Type", F.Name "Annot")]), (9, F.Plain (F.Name "MCR")) ])
  [F.KidElement span_node] <- return (concatMap F.nodeKids (F.structureRoots s))
  assertEqual [F.KidContent (Just 4) (Just 6) 0, F.KidContent (Just 4) Nothing 3, F.KidObject (Just 4) 8]
              (F.nodeKids span_node)
  -- an /S in a separate object
  typed <- shapes (tree_file [("K", ref 10)] [(10, plain [("S", ref 12), ("Pg", ref 4), ("K", int 7)]), (12, F.Plain (F.Name "P"))])
  assertEqual [Node "P" (Just F.P) [Mcid (Just 0) 7]] typed
  -- a type of the role map in a separate object
  mapped <- shapes (tree_file [("K", ref 10), ("RoleMap", dict [("Chapter", ref 13)])]
    [(10, plain [("S", F.Name "Chapter")]), (13, F.Plain (F.Name "Sect"))])
  assertEqual [Node "Chapter" (Just F.Sect) []] mapped
  -- a reference to a null object is ignored, and a reference to an
  -- integer is an MCID
  indirect <- shapes (tree_file [("K", ref 10)]
    [(10, plain [("S", F.Name "P"), ("Pg", ref 4), ("K", F.Array [ref 13, ref 14])]), (13, F.Plain F.Null), (14, F.Plain (int 5))])
  assertEqual [Node "P" (Just F.P) [Mcid (Just 0) 5]] indirect
  -- /K in an array object; a direct element
  direct <- shapes (tree_file [("K", ref 12)] [(12, F.Plain (F.Array [dict [("S", F.Name "Sect")]]))])
  assertEqual [Node "Sect" (Just F.Sect) []] direct
  -- the role map: a chain, and loops. In a loop, each type stops at
  -- itself; a type before a loop stops at the first type of the loop
  roles <- shapes (tree_file
    [ ("K", F.Array (map ref [10 .. 15]))
    , ("RoleMap", dict [ ("A", F.Name "B"), ("B", F.Name "A"), ("X", F.Name "C"), ("C", F.Name "P"), ("P", F.Name "P")
                       , ("Q", F.Name "Span"), ("Span", F.Name "Q"), ("Y", F.Name "Span") ]) ]
    [ (10, plain [("S", F.Name "A")]), (11, plain [("S", F.Name "X")]), (12, plain [("S", F.Name "P")])
    , (13, plain [("S", F.Name "Q")]), (14, plain [("S", F.Name "Span")]), (15, plain [("S", F.Name "Y")]) ])
  assertEqual [ Node "A" Nothing [], Node "X" (Just F.P) [], Node "P" (Just F.P) []
              , Node "Q" Nothing [], Node "Span" (Just F.Span) [], Node "Y" (Just F.Span) [] ] roles
  -- a long chain of the role map is followed one time
  let long = 100000 :: Int
      role i = T.pack ("T" ++ show i)
      chain_roles = dict ([ (C.pack ("T" ++ show i), F.Name (C.pack ("T" ++ show (i + 1)))) | i <- [0 .. long - 1] ]
                          ++ [(C.pack ("T" ++ show long), F.Name "P")])
  chained <- shapes (tree_file [("K", F.Array [ref 10, ref 11]), ("RoleMap", chain_roles)]
    [(10, plain [("S", F.Name (C.pack (T.unpack (role 0))))]), (11, plain [("S", F.Name (C.pack (T.unpack (role (long - 1)))))])])
  assertEqual [Node (role 0) Nothing [], Node (role (long - 1)) (Just F.P) []] chained
  -- /A: an array with a revision number; an owner that HPDF does not
  -- know, and values that are not correct, are ignored; an owner in a
  -- separate object; /ID
  let table = dict [("O", F.Name "Table"), ("Scope", F.Name "Both"), ("RowSpan", int 0), ("ColSpan", int 2)]
      layout = dict [("O", ref 12), ("BBox", F.Array [int 0, F.Real 5 1, int 2, int 3]), ("Placement", F.Name "Block")]
      other = dict [("O", F.Name "Print"), ("Scope", F.Name "Row")]
      list = dict [("O", F.Name "List"), ("ListNumbering", F.Name "Hebrew")]
  attributed <- structure (tree_file [("K", ref 10)]
    [(10, plain [("S", F.Name "TH"), ("ID", F.String "x1"), ("A", F.Array [table, int 1, layout, other, list])]), (12, F.Plain (F.Name "Layout"))])
  [node] <- return (F.structureRoots attributed)
  assertEqual [F.Scope F.ScopeBoth, F.ColSpan 2, F.BBox 0 0.5 2 3] (F.nodeAttributes node)
  assertEqual (Just "x1") (F.nodeId node)
  -- no tree
  let no_tree = with_object 1 (plain [("Type", F.Name "Catalog"), ("Pages", ref 2)]) (tree_file [] [])
  empty <- structure no_tree
  assertEqual (F.FileStructure [] [] Nothing) empty

test_treeProblems :: IO ()
test_treeProblems = do
  let refused limits root others = assertBoolVerbose (show root) (isLeft (F.readStructure limits (tree_file root others)))
      d = F.defaultLimits
  -- a loop, and an element two times
  refused d [("K", ref 10)] [(10, plain [("S", F.Name "P"), ("K", ref 11)]), (11, plain [("S", F.Name "P"), ("K", ref 10)])]
  refused d [("K", F.Array [ref 10, ref 10])] [(10, plain [("S", F.Name "P")])]
  -- no /S, a kid that is a string, a negative MCID, an MCR with no MCID
  refused d [("K", ref 10)] [(10, plain [("K", int 0)])]
  refused d [("K", ref 10)] [(10, plain [("S", F.Name "P"), ("K", F.String "x")])]
  refused d [("K", ref 10)] [(10, plain [("S", F.Name "P"), ("K", F.Integer (-1))])]
  refused d [("K", ref 10)] [(10, plain [("S", F.Name "P"), ("K", dict [("Type", F.Name "MCR")])])]
  -- an MCID at the root
  refused d [("K", int 0)] []
  -- the depth and the number of kids
  let chain = [(10, plain [("S", F.Name "Div"), ("K", ref 11)]), (11, plain [("S", F.Name "Div"), ("K", ref 12)]), (12, plain [("S", F.Name "P")])]
  refused d {F.limitDepth = 2} [("K", ref 10)] chain
  refused d {F.limitObjects = 2} [("K", ref 10)] chain
  assertBool (not (isLeft (F.readStructure d {F.limitDepth = 3, F.limitObjects = 3} (tree_file [("K", ref 10)] chain))))
  -- null kids are kids for the limit
  let nulls = [(10, plain [("S", F.Name "P"), ("K", F.Array [F.Null, F.Null])])]
  refused d {F.limitObjects = 2} [("K", ref 10)] nulls
  assertBool (not (isLeft (F.readStructure d {F.limitObjects = 3} (tree_file [("K", ref 10)] nulls))))
  -- an array object of /K in two elements
  refused d [("K", F.Array [ref 10, ref 11])]
    [(10, plain [("S", F.Name "P"), ("K", ref 12)]), (11, plain [("S", F.Name "P"), ("K", ref 12)]), (12, F.Plain (F.Array [int 0]))]
  -- an array object of /A in two elements: its entries are kids of each
  -- element for the limit (2 elements and 2 entries)
  let shared_a = [ (10, plain [("S", F.Name "TH"), ("A", ref 12)]), (11, plain [("S", F.Name "TH"), ("A", ref 12)])
                 , (12, F.Plain (F.Array [dict [("O", F.Name "Table"), ("ColSpan", int 2)]])) ]
  refused d {F.limitObjects = 3} [("K", F.Array [ref 10, ref 11])] shared_a
  shared <- either assertFailure return (F.readStructure d {F.limitObjects = 4} (tree_file [("K", F.Array [ref 10, ref 11])] shared_a))
  assertEqual [[F.ColSpan 2], [F.ColSpan 2]] (map F.nodeAttributes (F.structureRoots shared))
  -- a chain of the role map longer than the limit
  let chain_of limits = map F.nodeStandardType . F.structureRoots <$> either assertFailure return (F.readStructure limits
        (tree_file [("K", ref 10), ("RoleMap", dict [("A", F.Name "B"), ("B", F.Name "C"), ("C", F.Name "P")])]
                   [(10, plain [("S", F.Name "A")])]))
  chain_of d {F.limitDepth = 2} >>= assertEqual [Nothing]
  chain_of d {F.limitDepth = 3} >>= assertEqual [Just F.P]

------------------------------------------------------------------------
-- Removal of a layer

-- | Elements in a layer leave the tree, and the elements that become
-- empty too
test_removeTaggedContent :: IO ()
test_removeTaggedContent = forM_ [False, True] $ \os -> do
  f <- renderTagged os $ do
    l <- createLayer "Draft" defaultLayerOptions
    doc <- newStructElement Document defaultStructOptions Nothing
    a <- newStructElement P defaultStructOptions (Just doc)
    b <- newStructElement Quote defaultStructOptions (Just doc)
    s <- newStructElement Sect defaultStructOptions (Just doc)
    c <- newStructElement Span defaultStructOptions (Just s)
    d <- newStructElement H1 defaultStructOptions (Just doc)
    link <- newStructElement Link defaultStructOptions (Just doc)
    note <- newStructElement Note defaultStructOptions (Just doc)
    page <- addPage Nothing
    drawWithPage page $ do
      tagged a line
      inLayer l $ do
        tagged b line
        tagged c line
        tagged d line
        tagged link line
        tagged note line
      taggedAnnotation link (layerAnnotation l (PDFLink "top" [0, 0, 100, 100] page 0 200 False))
    page2 <- addPage Nothing
    drawWithPage page2 $ tagged d line
  layer <- the_layer f
  [a, d, b, c, s, link, note] <- mapM (element f) ["P", "H1", "Quote", "Span", "Sect", "Link", "Note"]
  g <- either assertFailure return (F.removeLayer F.defaultLimits layer f)
  trees <- shapes g
  assertEqual [Node "Document" (Just F.Document) [Node "P" (Just F.P) [Mcid (Just 0) 0], Node "H1" (Just F.H1) [Mcid (Just 1) 0]]] trees
  -- the elements leave the file
  forM_ [b, c, s, link, note] $ \n -> assertEqual Nothing (F.getObject g n)
  let [page, page2] = pages g
  assertEqual (Just (F.Array [F.Dict (M.fromList [("Type", F.Name "MCR"), ("Pg", ref page2), ("MCID", int 0)])]))
              (M.lookup "K" (dictOf g d))
  -- /ParentTree: the page has a, then nulls; the annotation key goes
  let root = asDict g (look g "StructTreeRoot" (catalog g))
      nums = look g "Nums" (asDict g (look g "ParentTree" root))
      key_of p = look g "StructParents" (dictOf g p)
  case nums of
    F.Array [k, v, k2, v2] -> do
      assertEqual [key_of page, key_of page2] [k, k2]
      assertEqual (F.Array (ref a : replicate 5 F.Null)) (F.resolveValue g v)
      assertEqual (F.Array [ref d]) (F.resolveValue g v2)
    other -> assertFailure ("/Nums: " ++ show other)
  -- /IDTree without the note
  assertEqual (F.Array []) (look g "Names" (asDict g (look g "IDTree" root)))

-- | An MCR in a form XObject, an annotation, /ParentTree with a leaf and
-- /Limits, /IDTree with a leaf
test_removeFormContent :: IO ()
test_removeFormContent = do
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 form_file)
  trees <- shapes g
  assertEqual [Node "Div" (Just F.Div) [Node "Span" (Just F.Span) [Mcid (Just 0) 1], Node "Link" (Just F.Link) [Mcid (Just 0) 1]]] trees
  assertEqual Nothing (F.getObject g 11)
  assertEqual (Just (F.Array [ref 12, ref 13])) (M.lookup "K" (dictOf g 10))
  -- /K in an array object: the array changes, and its null goes
  assertEqual (F.getObject form_file 12) (F.getObject g 12)
  assertEqual (Just (F.Plain (F.Array [mcr 1]))) (F.getObject g 14)
  -- the link keeps its content, and its annotation goes
  assertEqual (Just (F.Array [int 1])) (M.lookup "K" (dictOf g 13))
  assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 13], int 1, F.Array [F.Null, ref 12]])) (M.lookup "Nums" (dictOf g 21))
  assertEqual (Just (F.Array [int 0, int 1])) (M.lookup "Limits" (dictOf g 21))
  assertEqual (Just (dict [("Names", F.Array [F.String "b", ref 12])])) (M.lookup "IDTree" (dictOf g 3))
  -- the other objects do not change
  assertEqual (F.getObject form_file 2) (F.getObject g 2)

-- | The same file, with /StructTreeRoot in the catalog
test_directRoot :: IO ()
test_directRoot = do
  let objects = F.pdfObjects form_file
      Just (_, F.Plain root) = IM.lookup 3 objects
      Just (_, F.Plain (F.Dict cat)) = IM.lookup 1 objects
      direct = form_file {F.pdfObjects = IM.insert 1 (0, F.Plain (F.Dict (M.insert "StructTreeRoot" root cat))) (IM.delete 3 objects)}
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 direct)
  trees <- shapes g
  assertEqual [Node "Div" (Just F.Div) [Node "Span" (Just F.Span) [Mcid (Just 0) 1], Node "Link" (Just F.Link) [Mcid (Just 0) 1]]] trees
  let root' = asDict g (look g "StructTreeRoot" (catalog g))
  assertEqual (dict [("Names", F.Array [F.String "b", ref 12])]) (look g "IDTree" root')
  assertEqual (Just (ref 10)) (M.lookup "K" root')

-- | A form whose own /OC is the layer: its Do goes, and all its MCIDs
-- leave the tree
test_hiddenForm :: IO ()
test_hiddenForm = do
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 (with_entry 6 "OC" (ref 9) form_file))
  trees <- shapes g
  assertEqual [Node "Div" (Just F.Div) [Node "Link" (Just F.Link) [Mcid (Just 0) 1]]] trees
  forM_ [11, 12] $ \n -> assertEqual Nothing (F.getObject g n)
  assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 13], int 1, F.Array [F.Null, F.Null]])) (M.lookup "Nums" (dictOf g 21))

-- | An image whose own /OC is the layer, in a Figure by an OBJR: its Do
-- goes, and the Figure and its /ParentTree key go
test_hiddenImage :: IO ()
test_hiddenImage = do
  let content = "/Im Do"
      image = F.Stream (M.fromList [ ("Type", F.Name "XObject"), ("Subtype", F.Name "Image"), ("Width", int 1), ("Height", int 1)
                                   , ("ColorSpace", F.Name "DeviceGray"), ("BitsPerComponent", int 8), ("OC", ref 9)
                                   , ("StructParent", int 3), ("Length", int 1) ]) "\0"
      figure = plain [ ("Type", F.Name "StructElem"), ("S", F.Name "Figure"), ("P", ref 10), ("Pg", ref 4)
                     , ("K", dict [("Type", F.Name "OBJR"), ("Obj", ref 40)]) ]
      with_image = with_object 5 (stream [] content) . with_object 40 image . with_object 15 figure
                 . with_entry 4 "Resources" (dict [("XObject", dict [("Im", ref 40)])])
                 . with_entry 10 "K" (F.Array [ref 13, ref 15])
                 . with_entry 21 "Nums" (F.Array [int 0, F.Array [F.Null, ref 13], int 3, ref 15])
                 $ form_file
  before <- shapes with_image
  assertEqual [Node "Div" (Just F.Div) [Node "Link" (Just F.Link) [Obj, Mcid (Just 0) 1], Node "Figure" (Just F.Figure) [Obj]]] before
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 with_image)
  trees <- shapes g
  -- the link keeps its MCID, and its annotation goes
  assertEqual [Node "Div" (Just F.Div) [Node "Link" (Just F.Link) [Mcid (Just 0) 1]]] trees
  assertEqual Nothing (F.getObject g 15)
  assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 13]])) (M.lookup "Nums" (dictOf g 21))

-- | Two pages with one content stream: the MCIDs leave the tree of the
-- two pages
test_sharedContentStream :: IO ()
test_sharedContentStream = do
  let page k = plain [ ("Type", F.Name "Page"), ("Parent", ref 2), ("Contents", ref 5), ("StructParents", int k)
                       , ("Resources", dict [("Properties", dict [("L", ref 9)])]) ]
      element p m = plain [("Type", F.Name "StructElem"), ("S", F.Name "P"), ("P", ref 3), ("Pg", ref p), ("K", int m)]
      content = "/OC /L BDC /P <</MCID 0>> BDC 0 0 m 1 1 l S EMC EMC /P <</MCID 1>> BDC 0 0 m 1 1 l S EMC"
      f = tree_file
        [ ("K", F.Array [ref 11, ref 12, ref 13, ref 14])
        , ("ParentTree", dict [("Nums", F.Array [int 0, F.Array [ref 11, ref 12], int 1, F.Array [ref 13, ref 14]])]) ]
        [ (1, plain [ ("Type", F.Name "Catalog"), ("Pages", ref 2), ("StructTreeRoot", ref 3)
                    , ("OCProperties", dict [("OCGs", F.Array [ref 9]), ("D", dict [("Order", F.Array [ref 9])])]) ])
        , (2, plain [("Type", F.Name "Pages"), ("Kids", F.Array [ref 4, ref 7]), ("Count", int 2)])
        , (4, page 0), (7, page 1)
        , (5, stream [] content)
        , (9, plain [("Type", F.Name "OCG"), ("Name", F.String "L")])
        , (11, element 4 0), (12, element 4 1), (13, element 7 0), (14, element 7 1) ]
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 f)
  trees <- shapes g
  assertEqual [Node "P" (Just F.P) [Mcid (Just 0) 1], Node "P" (Just F.P) [Mcid (Just 1) 1]] trees
  forM_ [11, 13] $ \n -> assertEqual Nothing (F.getObject g n)
  assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 12], int 1, F.Array [F.Null, ref 14]]))
              (M.lookup "Nums" (asDict g (look g "ParentTree" (dictOf g 3))))
  -- the two pages share one array object of /Annots: its annotation in
  -- the layer leaves the tree
  let annotated = with_entry 4 "Annots" (ref 8) . with_entry 7 "Annots" (ref 8)
                . with_object 8 (F.Plain (F.Array [ref 30]))
                . with_object 30 (plain [("Type", F.Name "Annot"), ("Subtype", F.Name "Link"), ("OC", ref 9), ("StructParent", int 2)])
                . with_object 15 (plain [("Type", F.Name "StructElem"), ("S", F.Name "Link"), ("P", ref 3), ("K", dict [("Type", F.Name "OBJR"), ("Obj", ref 30)])])
                . with_entry 3 "K" (F.Array [ref 11, ref 12, ref 13, ref 14, ref 15])
                $ f
  h <- either assertFailure return (F.removeLayer F.defaultLimits 9 annotated)
  assertEqual trees =<< shapes h
  assertEqual Nothing (F.getObject h 15)
  assertEqual (Just (F.Plain (F.Array []))) (F.getObject h 8)

-- | An incremental update after the removal writes only the objects that
-- change: not the elements that stay as they are
test_incrementalUpdate :: IO ()
test_incrementalUpdate = do
  bytes <- either (assertFailure . show) (return . BL.toStrict) $
    renderPdfE taggedInfo {objectStreams = False} (PDFRect 0 0 200 200) $ do
      l <- createLayer "Draft" defaultLayerOptions
      doc <- newStructElement Document defaultStructOptions Nothing
      a <- newStructElement P defaultStructOptions (Just doc)
      b <- newStructElement Quote defaultStructOptions (Just doc)
      page <- addPage Nothing
      drawWithPage page $ do
        tagged a line
        inLayer l (tagged b line)
  source <- either assertFailure return (F.parsePdfSource F.defaultLimits "" bytes)
  let f = F.sourceFile source
  layer <- the_layer f
  [a, b, doc] <- mapM (element f) ["P", "Quote", "Document"]
  g <- either assertFailure return (F.removeLayer F.defaultLimits layer f)
  updated <- F.updatePdfFile source g >>= either assertFailure (return . BL.toStrict)
  let appended = BS.drop (BS.length bytes) updated
      written n = ("\n" <> C.pack (show n) <> " 0 obj") `BS.isInfixOf` appended
  assertBool (BS.isPrefixOf bytes updated)
  -- the document changes (its kid b goes); a stays as it is
  assertBool (written doc)
  assertBool (not (written a))
  assertBool (not (written b))
  h <- either assertFailure return (F.parsePdfFile updated)
  trees <- shapes h
  assertEqual [Node "Document" (Just F.Document) [Node "P" (Just F.P) [Mcid (Just 0) 0]]] trees

mcr :: Int -> F.Value
mcr m = dict [("Type", F.Name "MCR"), ("Stm", ref 6), ("MCID", int m)]

-- | A file with the layer 9, a page with the MCIDs 0 (in the layer, by
-- a name of /Properties) and 1, a form 6 with the MCIDs 0 (in the layer)
-- and 1, the elements Div 10 (P 11, Span 12, Link 13), and the annotation
-- 30 in the layer
form_file :: F.PdfFile
form_file = tree_file
  [ ("K", ref 10), ("ParentTree", dict [("Kids", F.Array [ref 21])]), ("ParentTreeNextKey", int 3)
  , ("IDTree", dict [("Kids", F.Array [ref 20])]) ]
  [ (1, plain [ ("Type", F.Name "Catalog"), ("Pages", ref 2), ("StructTreeRoot", ref 3)
              , ("OCProperties", dict [("OCGs", F.Array [ref 9]), ("D", dict [("Order", F.Array [ref 9])])]) ])
  , (4, plain [ ("Type", F.Name "Page"), ("Parent", ref 2), ("Contents", ref 5), ("StructParents", int 0)
              , ("Annots", F.Array [ref 30])
              , ("Resources", dict [ ("Properties", dict [("L", ref 9), ("MC0", dict [("MCID", int 0)])])
                                   , ("XObject", dict [("Fm", ref 6)]) ]) ])
  , (5, stream [] "/OC /L BDC /P /MC0 BDC 0 0 m 1 1 l S EMC EMC /Link <</MCID 1>> BDC 0 0 m 1 1 l S EMC /Fm Do")
  , (6, stream [ ("Type", F.Name "XObject"), ("Subtype", F.Name "Form"), ("BBox", F.Array (map int [0, 0, 10, 10]))
               , ("StructParents", int 1), ("Resources", dict [("Properties", dict [("L", ref 9)])]) ]
               "/OC /L BDC /Span <</MCID 0>> BDC 0 0 m 1 1 l S EMC EMC /Span <</MCID 1>> BDC 0 0 m 1 1 l S EMC")
  , (9, plain [("Type", F.Name "OCG"), ("Name", F.String "L")])
  , (10, plain [("Type", F.Name "StructElem"), ("S", F.Name "Div"), ("P", ref 3), ("K", F.Array [ref 11, ref 12, ref 13])])
  , (11, plain [("Type", F.Name "StructElem"), ("S", F.Name "P"), ("P", ref 10), ("Pg", ref 4), ("K", F.Array [int 0]), ("ID", F.String "a")])
  , (12, plain [("Type", F.Name "StructElem"), ("S", F.Name "Span"), ("P", ref 10), ("Pg", ref 4), ("K", ref 14), ("ID", F.String "b")])
  , (13, plain [ ("Type", F.Name "StructElem"), ("S", F.Name "Link"), ("P", ref 10), ("Pg", ref 4)
               , ("K", F.Array [dict [("Type", F.Name "OBJR"), ("Obj", ref 30)], int 1]) ])
  , (14, F.Plain (F.Array [mcr 0, mcr 1, F.Null]))
  , (20, plain [("Names", F.Array [F.String "a", ref 11, F.String "b", ref 12]), ("Limits", F.Array [F.String "a", F.String "b"])])
  , (21, plain [ ("Nums", F.Array [int 0, F.Array [ref 11, ref 13], int 1, F.Array [ref 12, ref 12], int 2, ref 13])
               , ("Limits", F.Array [int 0, int 2]) ])
  , (30, plain [ ("Type", F.Name "Annot"), ("Subtype", F.Name "Link"), ("Rect", F.Array (map int [0, 0, 1, 1]))
               , ("OC", ref 9), ("StructParent", int 2) ])
  ]

-- | A layer with no tagged content: the structure does not change
test_structureWithoutTheLayer :: IO ()
test_structureWithoutTheLayer = forM_ [False, True] $ \os -> do
  f <- renderTagged os $ do
    l <- createLayer "Draft" defaultLayerOptions
    doc <- newStructElement Document defaultStructOptions Nothing
    a <- newStructElement P defaultStructOptions (Just doc)
    page <- addPage Nothing
    drawWithPage page $ do
      tagged a line
      inLayer l line
  layer <- the_layer f
  g <- either assertFailure return (F.removeLayer F.defaultLimits layer f)
  assertBool (not (IM.null (structure_objects f)))
  assertEqual (structure_objects f) (structure_objects g)
  -- the content changes
  assertBool (F.pdfObjects f /= F.pdfObjects g)

-- | A tree with a loop stays as it is, and the layer is removed
test_unreadableTreeStays :: IO ()
test_unreadableTreeStays = do
  let looped = with_object 13 (plain [("S", F.Name "P"), ("K", F.Array [ref 10])]) form_file
  assertBool (isLeft (F.readStructure F.defaultLimits looped))
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 looped)
  assertEqual Nothing (F.getObject g 9)
  forM_ [3, 10, 11, 12, 13, 14, 20, 21] $ \n -> assertEqual (F.getObject looped n) (F.getObject g n)

-- | A node or an array that is two times in /ParentTree or /IDTree: the
-- tree stays as it is, and the layer is removed. A tree whose nodes
-- share their kids at each level is not read again for each path
test_sharedTreeNodes :: IO ()
test_sharedTreeNodes = do
  let with_root = with_entry 3
      deep = [ (n, plain [("Kids", F.Array [ref (n + 1), ref (n + 1)])]) | n <- [40 .. 99] ]
             ++ [(100, F.Plain (F.Dict (dictOf form_file 21)))]
      with_deep f = foldr (uncurry with_object) f deep
      cases =
        [ with_root "ParentTree" (dict [("Kids", F.Array [ref 21, ref 21])]) form_file
        , with_root "IDTree" (dict [("Kids", F.Array [ref 20, ref 20])]) form_file
        , with_root "ParentTree" (dict [("Kids", F.Array [ref 40])]) (with_deep form_file)
        , with_root "IDTree" (dict [("Kids", F.Array [ref 40])]) (with_deep form_file) ]
  forM_ cases $ \f -> do
    g <- either assertFailure return (F.removeLayer F.defaultLimits 9 f)
    assertEqual Nothing (F.getObject g 9)
    forM_ [3, 10, 11, 12, 13, 14, 20, 21] $ \n -> assertEqual (F.getObject f n) (F.getObject g n)

-- | A leaf of /ParentTree whose entries all leave keeps its /Limits
test_emptyLeafKeepsLimits :: IO ()
test_emptyLeafKeepsLimits = do
  let two_leaves = with_object 21 (plain [("Nums", F.Array [int 0, F.Array [ref 11, ref 13], int 1, F.Array [ref 12, ref 12]]), ("Limits", F.Array [int 0, int 1])])
                 . with_object 22 (plain [("Nums", F.Array [int 2, ref 13]), ("Limits", F.Array [int 2, int 2])])
                 . with_entry 3 "ParentTree" (dict [("Kids", F.Array [ref 21, ref 22])])
                 $ form_file
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 two_leaves)
  assertEqual (dict [("Nums", F.Array []), ("Limits", F.Array [int 2, int 2])]) (F.Dict (dictOf g 22))
  assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 13], int 1, F.Array [F.Null, ref 12]])) (M.lookup "Nums" (dictOf g 21))

-- | A /Root whose generation is not the one of the catalog refers to
-- null: the file has no catalog
test_catalogGeneration :: IO ()
test_catalogGeneration = do
  let wrong f = f {F.pdfTrailer = M.insert "Root" (F.Ref 1 1) (F.pdfTrailer f)}
  empty <- structure (wrong form_file)
  assertEqual (F.FileStructure [] [] Nothing) empty
  assertBool (isLeft (F.readLayers (wrong form_file)))
  assertBool (isLeft (F.removeLayer F.defaultLimits 9 (wrong form_file)))

-- | The appearance of a removed annotation is a form in the layer, whose
-- data cannot be decoded: the form is not decoded, and the tree is
-- pruned
test_hiddenFormNotDecoded :: IO ()
test_hiddenFormNotDecoded = do
  let appearance = stream [ ("Type", F.Name "XObject"), ("Subtype", F.Name "Form"), ("BBox", F.Array (map int [0, 0, 1, 1]))
                          , ("OC", ref 9), ("Filter", F.Name "FlateDecode") ] "not zlib data"
      f = with_object 31 appearance (with_entry 30 "AP" (dict [("N", ref 31)]) form_file)
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 f)
  trees <- shapes g
  assertEqual [Node "Div" (Just F.Div) [Node "Span" (Just F.Span) [Mcid (Just 0) 1], Node "Link" (Just F.Link) [Mcid (Just 0) 1]]] trees
  assertEqual Nothing (F.getObject g 11)

-- | The MCIDs of the appearance stream of a removed annotation are
-- removed, except when an annotation that stays uses the same stream.
-- An annotation can be a reference or a dictionary in /Annots
test_removedAnnotationAppearance :: IO ()
test_removedAnnotationAppearance = do
  let appearance = stream [ ("Type", F.Name "XObject"), ("Subtype", F.Name "Form"), ("BBox", F.Array (map int [0, 0, 1, 1]))
                          , ("StructParents", int 3) ] "/Span <</MCID 0>> BDC 0 0 m 1 1 l S EMC"
      f = with_object 40 appearance
        . with_entry 30 "AP" (dict [("N", dict [("On", ref 40)])])
        . with_object 15 (plain [ ("Type", F.Name "StructElem"), ("S", F.Name "Span"), ("P", ref 10), ("Pg", ref 4)
                                , ("K", dict [("Type", F.Name "MCR"), ("Stm", ref 40), ("MCID", int 0)]) ])
        . with_entry 10 "K" (F.Array [ref 11, ref 12, ref 13, ref 15])
        . with_entry 21 "Nums" (F.Array [ int 0, F.Array [ref 11, ref 13], int 1, F.Array [ref 12, ref 12], int 2, ref 13
                                        , int 3, F.Array [ref 15] ])
        $ form_file
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 f)
  assertEqual Nothing (F.getObject g 15)
  assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 13], int 1, F.Array [F.Null, ref 12], int 3, F.Array [F.Null]]))
              (M.lookup "Nums" (dictOf g 21))
  -- the annotation 31 stays, and it uses the same stream
  let shared = with_object 31 (plain [ ("Type", F.Name "Annot"), ("Subtype", F.Name "Square"), ("Rect", F.Array (map int [0, 0, 1, 1]))
                                     , ("AP", dict [("N", ref 40)]) ])
             . with_entry 4 "Annots" (F.Array [ref 30, ref 31])
             $ f
  h <- either assertFailure return (F.removeLayer F.defaultLimits 9 shared)
  assertEqual (F.getObject shared 15) (F.getObject h 15)
  -- the annotation that stays is a dictionary in /Annots
  let direct = with_entry 4 "Annots" (F.Array [ ref 30, dict [ ("Type", F.Name "Annot"), ("Subtype", F.Name "Square")
                                                             , ("Rect", F.Array (map int [0, 0, 1, 1])), ("AP", dict [("N", ref 40)]) ] ]) f
  i <- either assertFailure return (F.removeLayer F.defaultLimits 9 direct)
  assertEqual (F.getObject direct 15) (F.getObject i 15)
  -- the removed annotation is a dictionary in /Annots
  let removed_direct = with_entry 4 "Annots" (F.Array [ ref 30, dict [ ("Type", F.Name "Annot"), ("Subtype", F.Name "Square"), ("OC", ref 9)
                                                                     , ("Rect", F.Array (map int [0, 0, 1, 1])), ("AP", dict [("N", ref 40)]) ] ])
                     . with_entry 30 "AP" (dict [])
                     $ f
  j <- either assertFailure return (F.removeLayer F.defaultLimits 9 removed_direct)
  assertEqual Nothing (F.getObject j 15)

-- | A reference to an object of another generation, or to a null
-- object, is a reference to null: an OBJR kid with such an /Obj is
-- ignored, and a /Pg or a /Stm with such a reference is as if it is not
-- there. An element kid and a /K with such a reference are ignored kids
test_referenceGeneration :: IO ()
test_referenceGeneration = do
  let generation = with_entry 13 "K" (F.Array [dict [("Type", F.Name "OBJR"), ("Obj", F.Ref 30 1)], int 1])
                 . with_entry 11 "Pg" (F.Ref 4 1)
                 $ form_file
      null_object = with_entry 13 "K" (F.Array [dict [("Type", F.Name "OBJR"), ("Obj", ref 50)], int 1])
                  . with_entry 11 "Pg" (ref 50)
                  . with_object 50 (F.Plain F.Null)
                  $ form_file
  forM_ [generation, null_object] $ \f -> do
    trees <- shapes f
    assertEqual [Node "Div" (Just F.Div) [ Node "P" (Just F.P) [Mcid Nothing 0]
                                         , Node "Span" (Just F.Span) [Mcid (Just 0) 0, Mcid (Just 0) 1]
                                         , Node "Link" (Just F.Link) [Mcid (Just 0) 1] ]] trees
  s <- structure (with_object 14 (F.Plain (F.Array [dict [("Type", F.Name "MCR"), ("Stm", ref 50), ("MCID", int 0)]]))
                    (with_object 50 (F.Plain F.Null) form_file))
  assertEqual [[F.KidContent (Just 4) Nothing 0]]
              [ F.nodeKids e | r <- F.structureRoots s, F.KidElement e <- F.nodeKids r, F.nodeType e == "Span" ]
  -- a kid 12 1 R: the element 12 has the generation 0. The kid is
  -- ignored, and removeLayer refuses the file
  let kid = with_entry 10 "K" (F.Array [ref 11, ref 12, ref 13, F.Ref 12 1]) form_file
  assertEqual (map (shape form_file) . F.structureRoots <$> F.readStructure F.defaultLimits form_file)
              (map (shape kid) . F.structureRoots <$> F.readStructure F.defaultLimits kid)
  assertEqual (Left "the object 10 refers to 12 1 R, but the generation of the object 12 is not 1")
              (() <$ F.removeLayer F.defaultLimits 9 kid)
  -- a /K 14 1 R: the array object 14 has the generation 0. The element
  -- has no kid
  span_kids <- shapes (with_entry 12 "K" (F.Ref 14 1) form_file)
  assertEqual [Node "Div" (Just F.Div) [ Node "P" (Just F.P) [Mcid (Just 0) 0]
                                       , Node "Span" (Just F.Span) []
                                       , Node "Link" (Just F.Link) [Obj, Mcid (Just 0) 1] ]] span_kids

-- | Tagged content whose drawing is all in the layer: its sequence stays
-- in the content, with no drawing, and its element leaves the tree. An
-- element whose content is only in part in the layer stays
test_contentHiddenInTaggedContent :: IO ()
test_contentHiddenInTaggedContent = forM_ [False, True] $ \os -> do
  f <- renderTagged os $ do
    l <- createLayer "Draft" defaultLayerOptions
    doc <- newStructElement Document defaultStructOptions Nothing
    a <- newStructElement P defaultStructOptions (Just doc)
    fig <- newStructElement Figure defaultStructOptions {structAlt = Just "a photo"} (Just doc)
    page <- addPage Nothing
    drawWithPage page $ do
      tagged a (line >> inLayer l line)
      tagged fig (inLayer l line)
  layer <- the_layer f
  fig <- element f "Figure"
  g <- either assertFailure return (F.removeLayer F.defaultLimits layer f)
  trees <- shapes g
  assertEqual [Node "Document" (Just F.Document) [Node "P" (Just F.P) [Mcid (Just 0) 0]]] trees
  assertEqual Nothing (F.getObject g fig)

-- | A stream that only a removed stream uses, through its resources, is
-- removed too: the form 42, from the appearance of the removed annotation
-- 30, or from the hidden form 6. A form that a page also uses stays. So
-- does the form 42 when the walk of the resources stops at its limit
test_streamsOfRemovedStreams :: IO ()
test_streamsOfRemovedStreams = do
  let bbox = ("BBox", F.Array (map int [0, 0, 1, 1]))
      inner = stream [("Type", F.Name "XObject"), ("Subtype", F.Name "Form"), bbox, ("StructParents", int 3)]
                     "/Span <</MCID 0>> BDC 0 0 m 1 1 l S EMC"
      outer = stream [("Type", F.Name "XObject"), ("Subtype", F.Name "Form"), bbox, ("Resources", dict [("XObject", dict [("In", ref 42)])])]
                     "/In Do"
      with_inner = with_object 42 inner
        . with_object 15 (plain [ ("Type", F.Name "StructElem"), ("S", F.Name "Span"), ("P", ref 10), ("Pg", ref 4)
                                , ("ActualText", F.String "secret"), ("K", dict [("Type", F.Name "MCR"), ("Stm", ref 42), ("MCID", int 0)]) ])
        . with_entry 10 "K" (F.Array [ref 11, ref 12, ref 13, ref 15])
        . with_entry 21 "Nums" (F.Array [ int 0, F.Array [ref 11, ref 13], int 1, F.Array [ref 12, ref 12], int 2, ref 13
                                        , int 3, F.Array [ref 15] ])
      appearance = with_object 41 outer . with_entry 30 "AP" (dict [("N", ref 41)]) . with_inner $ form_file
      hidden = with_entry 6 "Resources" (dict [("Properties", dict [("L", ref 9)]), ("XObject", dict [("In", ref 42)])])
             . with_entry 6 "OC" (ref 9) . with_inner $ form_file
  forM_ [(appearance, ref 12), (hidden, F.Null)] $ \(f, span_kid) -> do
    g <- either assertFailure return (F.removeLayer F.defaultLimits 9 f)
    assertEqual Nothing (F.getObject g 15)
    -- the /ActualText of the removed element is not in the file
    assertBool (not ("secret" `isInfixOf` show (F.pdfObjects g)))
    assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 13], int 1, F.Array [F.Null, span_kid], int 3, F.Array [F.Null]]))
                (M.lookup "Nums" (dictOf g 21))
  -- the page also uses the form 42
  let shown = with_entry 4 "Resources" (dict [ ("Properties", dict [("L", ref 9), ("MC0", dict [("MCID", int 0)])])
                                             , ("XObject", dict [("Fm", ref 6), ("In", ref 42)]) ]) appearance
  h <- either assertFailure return (F.removeLayer F.defaultLimits 9 shown)
  assertEqual (F.getObject shown 15) (F.getObject h 15)
  -- the walk of the resources of the page reads more values than
  -- 'limitObjects': only the appearance 41 is a removed stream, and the
  -- form 42 stays
  let states = dict [ (C.pack ("G" ++ show i), dict []) | i <- [1 .. 200 :: Int] ]
      large = with_entry 4 "Resources" (dict [ ("Properties", dict [("L", ref 9), ("MC0", dict [("MCID", int 0)])])
                                             , ("XObject", dict [("Fm", ref 6)]), ("ExtGState", states) ]) appearance
  k <- either assertFailure return (F.removeLayer F.defaultLimits {F.limitObjects = 100} 9 large)
  assertEqual (F.getObject large 15) (F.getObject k 15)
  assertEqual (Just (F.Array [int 0, F.Array [F.Null, ref 13], int 1, F.Array [F.Null, ref 12], int 3, F.Array [ref 15]]))
              (M.lookup "Nums" (dictOf k 21))
  -- with the default limits, the form 42 is a removed stream
  k' <- either assertFailure return (F.removeLayer F.defaultLimits 9 large)
  assertEqual Nothing (F.getObject k' 15)

-- | A leaf of /ParentTree whose keys are not sorted, with a value after
-- the last pair: the new /Limits are the smallest and the largest key,
-- and the value stays
test_leafNotSorted :: IO ()
test_leafNotSorted = do
  let f = with_entry 21 "Nums" (F.Array [int 1, F.Array [ref 12, ref 12], int 2, ref 13, int 0, F.Array [ref 11, ref 13], F.Name "x"])
            form_file
  g <- either assertFailure return (F.removeLayer F.defaultLimits 9 f)
  assertEqual (Just (F.Array [int 1, F.Array [F.Null, ref 12], int 0, F.Array [F.Null, ref 13], F.Name "x"])) (M.lookup "Nums" (dictOf g 21))
  assertEqual (Just (F.Array [int 0, int 1])) (M.lookup "Limits" (dictOf g 21))
