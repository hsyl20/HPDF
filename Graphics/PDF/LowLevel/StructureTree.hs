---------------------------------------------------------
-- |
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- The structure tree of a document when it is saved: the objects, and the
-- problems. See Note [Structure tree] in Graphics.PDF.Structure
---------------------------------------------------------
module Graphics.PDF.LowLevel.StructureTree
  ( structureProblems
  , writeStructure
  ) where

import Control.Monad (forM_)
import Control.Monad.State (gets)
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as B
import qualified Data.IntMap as IM
import qualified Data.IntSet as IS
import qualified Data.List as List
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as S
import Graphics.PDF.LowLevel.Types
import Graphics.PDF.LowLevel.Serializer (serialize)
import Graphics.PDF.LowLevel.Structure
import Graphics.PDF.Draw
import Graphics.PDF.Pages (supply, updateObject, addPageEntries)
import Graphics.PDF.Archive (escapeName, pdfTextString)
import qualified Graphics.PDF.File.Object as F
import Graphics.PDF.File.Content (Operation(..), foldOperations)

-- Note [PDF/UA]
-- ~~~~~~~~~~~~~
-- A PDF/UA-1 document (ISO 14289-1) has these parts, which HPDF writes:
--
-- * the identification in the metadata (pdfuaid:part 1). A PDF/A document
--   also describes the pdfuaid schema in its metadata, because PDF/A
--   permits only the schemas that it defines or that the document
--   describes;
-- * /ViewerPreferences /DisplayDocTitle true.
--
-- HPDF writes these parts for each tagged document, and PDF/UA needs
-- them: /MarkInfo /Marked true, /Tabs /S on each page with annotations,
-- and an /ID for each Note element.
--
-- These are problems of the document:
--
-- * no structure element, no title, or no language (catalog /Lang);
-- * a font that is not embedded;
-- * content that is not tagged and is not an artifact, and an artifact in
--   tagged content (see Note [Tagged content check]);
-- * an annotation that is not tagged ('taggedAnnotation'). HPDF cannot tag
--   the field of a signature yet, so a PDF/UA document cannot be signed;
-- * a link with no text (/Contents); another annotation (not a form
--   field) with no /Contents and no /Alt on its element; an annotation in
--   an element of the wrong type: a link in Link, a form field (Widget) in
--   Form, another annotation in Annot;
-- * a figure or a formula with no /Alt and no /ActualText (an empty /Alt
--   is no /Alt);
-- * a /Lang that is not a language tag (en-GB);
-- * a Form element: it needs the field of a form, which HPDF cannot tag
--   yet;
-- * a layer with a usage, or a configuration that applies the usage:
--   PDF/UA forbids /AS (see Note [Optional content in PDF/A] in
--   Graphics.PDF.OptionalContent);
-- * H with H1..H6 in one document, two H children of one element, a first
--   numbered heading that is not H1, or a numbered heading that skips a
--   level (H1 then H3);
-- * a table, a list or a table of contents with children of the wrong
--   types:
--
--     Table: TR, THead, TBody, TFoot, Caption    TR: TH, TD
--     THead, TBody, TFoot: TR                    L: L, LI, Caption
--     LI: Lbl, LBody                             TOC: TOC, TOCI, Caption
--
--   or with content that is not in these children;
-- * a TR that is not in a Table, THead, TBody or TFoot; a TH or a TD that
--   is not in a TR; a THead, TBody or TFoot that is not in a Table; an LI
--   that is not in an L; an LBody that is not in an LI; a TOCI that is
--   not in a TOC. The parent of the other elements is not checked (a Lbl
--   can be in an LI, a TOCI or a Note);
-- * a Caption that is not the first child of an L or a TOC, or the first
--   or the last child of a Table; more than one Caption, THead or TFoot in
--   a Table; a THead or a TFoot with no TBody;
-- * a TH with no Scope attribute (HPDF has no /Headers; this is stricter
--   than veraPDF, which checks only a TH that has a TD in its row or its
--   column), a table whose rows do not have the same number of columns
--   (with RowSpan and ColSpan), or a table with cells that overlap.
--
-- The other rules of PDF/UA (the order of the content, the text of /Alt,
-- the meaning of the headers of a table...) need a person to check them.

-- Note [Tagged content check]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- PDF/UA and the level A of PDF/A need all the content of a page in the
-- structure or in an artifact. The drawing functions do not know where
-- they are, so the check reads the content of each page with the
-- tokenizer of Graphics.PDF.File.Content. An operator that paints (a path
-- painting operator, a text-showing operator, Do, sh or an inline image)
-- must be in a sequence with an MCID or in an /Artifact sequence:
--
--   /P <</MCID 0>> BDC BT ... Tj ET EMC         correct
--   /OC /O1a BDC 0 0 m 10 10 l S EMC            a problem: a layer is not a tag
--
-- The content of a form XObject is the content of the Do that draws it.
-- Thus a form with an artifact (also in a form that it draws) cannot be
-- drawn in tagged content: this is an artifact in tagged content.

-- | A child of a structure element.
data Kid
  = KidElement !Int
  | KidContent !Int !Int -- ^ Page and MCID
  | KidAnnotation !Int !Int -- ^ Page and key of the annotation

-- | The tree that the events give.
data StructTree = StructTree
  { tree_roots :: [Int] -- ^ Most recent first
  , tree_kids :: IM.IntMap [Kid] -- ^ Most recent first
  , tree_parents :: IM.IntMap Int
  , tree_pages :: IM.IntMap (IM.IntMap Int) -- ^ The element of each MCID of each page
  , tree_annotations :: IM.IntMap Int -- ^ The element of each key of an annotation
  }

-- | See Note [Structure tree] in Graphics.PDF.Structure
build_tree :: StructureState -> StructTree
build_tree st = List.foldl' step (StructTree [] IM.empty IM.empty IM.empty IM.empty) (reverse (stEvents st))
 where
  step t (ElementMade n Nothing) = t {tree_roots = n : tree_roots t}
  step t (ElementMade n (Just p)) = (add_kid p (KidElement n) t) {tree_parents = IM.insert n p (tree_parents t)}
  step t (PageMarks page marks) = List.foldl' (mark page) t marks
  mark page t (MarkContent e _ mcid) =
    (add_kid e (KidContent page mcid) t) {tree_pages = IM.insertWith IM.union page (IM.singleton mcid e) (tree_pages t)}
  mark page t (MarkAnnotation e _ key _ _) =
    (add_kid e (KidAnnotation page key) t) {tree_annotations = IM.insert key e (tree_annotations t)}
  add_kid e k t = t {tree_kids = IM.insertWith (++) e [k] (tree_kids t)}

kids_of :: StructTree -> Int -> [Kid]
kids_of t n = reverse (IM.findWithDefault [] n (tree_kids t))

-- | The elements in the order of the tree.
pre_order :: StructTree -> [Int]
pre_order t = foldr go [] (reverse (tree_roots t))
  where go n acc = n : foldr go acc [ m | KidElement m <- kids_of t n ]

-- | The problems of the structure, and of PDF/UA and of the level A of
-- PDF/A. The title of a PDF/UA document is checked with the other titles,
-- in 'Graphics.PDF.saveObjects'. Call it before
-- 'Graphics.PDF.createStreams', which removes the streams.
-- See Note [PDF/UA]
structureProblems :: PdfBuilder -> [String]
structureProblems s = concat
  [ [ "tagged content (tagged or taggedAnnotation) in a form XObject or a pattern is not supported: tag the drawXObject on the page"
    | any (\(p, (ds, _)) -> isNothing p && marks_of ds > 0) (IM.elems (streams s)) ]
    -- an element of another document has a number that this document does
    -- not have, or that is an element of another type
  , [ "a structure element of another document is used (object " ++ show n ++ ")"
    | n <- IS.toList (IS.fromList [ e | (e, t) <- used_elements, foreignElement st e t ]) ]
    -- the drawings record no event while the document has no element
  , [ "a structure element of another document is used"
    | sum [ marks_of ds | (Just _, (ds, _)) <- IM.elems (streams s) ] > length used_elements ]
  , type_problems
  , [ "the element " ++ name_of n ++ " has a RowSpan or a ColSpan below 1"
    | (n, (_, o)) <- IM.toList elements, any below_one (structAttributes o) ]
  , [ "the element " ++ name_of n ++ " has a BBox with a number that is not finite"
    | (n, (_, o)) <- IM.toList elements, BBox a b c d <- structAttributes o
    , any (\x -> isNaN x || isInfinite x) [a, b, c, d] ]
  , [ "PDF/A: the level A needs a structure tree (newStructElement and tagged)" | level_a, IM.null elements ]
  , [ "PDF/UA: the document needs a structure tree (newStructElement and tagged)" | ua, IM.null elements ]
  , [ "page " ++ show i ++ ": " ++ why | level_a || ua, (i, why) <- untagged_content s ]
  , if not ua then [] else nubOrd $ concat
      [ [ "PDF/UA: the document has no language (documentLanguage)" | T.null (documentLanguage (docInfo s)) ]
      , [ "PDF/UA: the language " ++ show l ++ " is not a language tag (for example en-GB)"
        | l <- documentLanguage (docInfo s) : [ l | (_, o) <- IM.elems elements, Just l <- [structLanguage o] ]
        , not (T.null l), not (language_tag l) ]
      , [ "PDF/UA: the element " ++ type_label t ++ " needs the field of a form (a widget), and HPDF cannot tag it yet"
        | (t, _) <- IM.elems elements, standardOf t == Form ]
      , untagged_annotations
      , annotation_problems
      , [ "PDF/UA: the element " ++ type_label t ++ " has no alternative text (structAlt or structActualText)"
        | (t, o) <- IM.elems elements, standardOf t `elem` [Figure, Formula]
        , no_alt o, isNothing (structActualText o) ]
      , heading_problems
      , table_and_list_problems
      ]
  ]
 where
  st = structure s
  ua = stUniversal st
  level_a = maybe False ((== "A") . pdfaConformance) (pdfaSettings s)
  elements = stElements st
  tree = build_tree st
  marks_of = markCount . streamStructure
  -- the parents are checked when an element is made ('newStructElement')
  used_elements =
    [ case m of { MarkContent e t _ -> (e, t); MarkAnnotation e t _ _ _ -> (e, t) }
    | PageMarks _ ms <- stEvents st, m <- ms ]
  -- an empty /Alt is no alternative text (ISO 14289-1, 7.3)
  no_alt o = maybe True T.null (structAlt o)
  below_one a = case a of { RowSpan k -> k < 1; ColSpan k -> k < 1; _ -> False }
  types = [ t | (t, _) <- IM.elems elements ]
  std n = standardOf . fst <$> IM.lookup n elements
  name_of n = maybe "?" (type_label . fst) (IM.lookup n elements)
  -- the annotations: see Note [PDF/UA]
  annotation_marks = [ (e, subtype, no_text) | PageMarks _ ms <- stEvents st, MarkAnnotation e _ _ subtype no_text <- ms ]
  annotation_problems =
       [ "PDF/UA: " ++ article subtype ++ " annotation is in " ++ article (name_of e) ++ " element, not in " ++ article want ++ " element"
       | (e, subtype, _) <- annotation_marks, Just t <- [std e]
       , let want = case subtype of { "Link" -> "Link"; "Widget" -> "Form"; _ -> "Annot" }
       , structTypeName t /= T.pack want ]
    -- a link needs /Contents (7.18.5); another annotation can have /Alt
    -- on its element (7.18.1)
    ++ [ "PDF/UA: " ++ article subtype ++ " annotation has no text (/Contents" ++ (if subtype == "Link" then ")" else ", or structAlt of its element)")
       | (e, subtype, True) <- annotation_marks, subtype /= "Widget"
       , subtype == "Link" || maybe True (no_alt . snd) (IM.lookup e elements) ]
  untagged_annotations =
    [ if subtype == "Widget"
        then "PDF/UA: a form field is not tagged: HPDF cannot tag the field of a signature yet, so a PDF/UA document cannot be signed"
        else "PDF/UA: " ++ article subtype ++ " annotation is not tagged (taggedAnnotation)"
    | (Just _, (ds, _)) <- IM.elems (streams s)
    , let all_types = M.fromListWith (+) [ (n, 1 :: Int) | a <- annots ds, let PDFName n = annotationType a ]
          tagged_types = M.fromListWith (+) [ (n, 1 :: Int) | MarkAnnotation _ _ _ n _ <- structMarks (streamStructure ds) ]
    , (subtype, k) <- M.toList all_types, k > M.findWithDefault 0 subtype tagged_types ]
  -- tables and lists: see Note [PDF/UA]
  table_and_list_problems = concat
    [ [ "PDF/UA: " ++ article (name_of m) ++ " element is in " ++ article (name_of n) ++ " element"
      | n <- IM.keys elements, Just t <- [std n], Just allowed <- [lookup t child_rules]
      , KidElement m <- kids_of tree n, Just u <- [std m], u `notElem` allowed ]
    , [ "PDF/UA: " ++ article (name_of n) ++ " element has content: its content must be in its children"
      | n <- IM.keys elements, Just t <- [std n], Just _ <- [lookup t child_rules]
      , any (\k -> case k of { KidElement _ -> False; _ -> True }) (kids_of tree n) ]
    , [ "PDF/UA: " ++ article (name_of n) ++ " element is not in " ++ article (one_of (map (T.unpack . structTypeName) allowed)) ++ " element"
      | n <- IM.keys elements, Just t <- [std n], Just allowed <- [lookup t parent_rules]
      , maybe True (`notElem` allowed) (IM.lookup n (tree_parents tree) >>= std) ]
    -- the place and the number of some children
    , [ "PDF/UA: the Caption of " ++ article (name_of n) ++ " element is not its first child"
      | n <- IM.keys elements, std n `elem` [Just L, Just TOC], captions n /= [] && captions n /= [0] ]
    , [ "PDF/UA: the Caption of a Table element is not its first or its last child"
      | n <- IM.keys elements, std n == Just Table, let k = length (element_kids n) - 1
      , any (`notElem` [0, k]) (captions n) ]
    , [ "PDF/UA: a Table element has more than one " ++ T.unpack (structTypeName t)
      | n <- IM.keys elements, std n == Just Table, t <- [Caption, THead, TFoot], count_of t n > 1 ]
    , [ "PDF/UA: a Table element has a THead or a TFoot, and no TBody"
      | n <- IM.keys elements, std n == Just Table, count_of THead n + count_of TFoot n > 0, count_of TBody n == 0 ]
    -- the headers of a table: HPDF has no /Headers, so a TH needs /Scope
    , [ "PDF/UA: a TH element has no Scope attribute"
      | (n, (_, o)) <- IM.toList elements, std n == Just TH, null [ () | Scope _ <- structAttributes o ] ]
    , concat
      [ [ "PDF/UA: the rows of a table do not have the same number of columns: " ++ unwords (map show ws)
        | length (List.nub ws) > 1 ]
        ++ [ "PDF/UA: cells of a table overlap (RowSpan and ColSpan)" | overlap ]
      | n <- IM.keys elements, std n == Just Table, let (ws, overlap) = table_layout (map cells (table_rows n)) ]
    ]
  one_of names = case reverse names of
    l : r@(_ : _) -> List.intercalate ", " (reverse r) ++ " or " ++ l
    _ -> concat names
  child_rules =
    [ (Table, [TR, THead, TBody, TFoot, Caption]), (THead, [TR]), (TBody, [TR]), (TFoot, [TR])
    , (TR, [TH, TD]), (L, [L, LI, Caption]), (LI, [Lbl, LBody]), (TOC, [TOC, TOCI, Caption]) ]
  parent_rules =
    [ (TR, [Table, THead, TBody, TFoot]), (TH, [TR]), (TD, [TR]), (THead, [Table]), (TBody, [Table])
    , (TFoot, [Table]), (LI, [L]), (LBody, [LI]), (TOCI, [TOC]) ]
  element_kids n = [ m | KidElement m <- kids_of tree n ]
  -- the places of the Caption children
  captions n = [ i | (i, m) <- zip [0 :: Int ..] (element_kids n), std m == Just Caption ]
  count_of t n = length [ () | m <- element_kids n, std m == Just t ]
  table_rows n = concat
    [ if std m == Just TR then [m] else [ r | KidElement r <- kids_of tree m, std r == Just TR ]
    | KidElement m <- kids_of tree n, std m `elem` map Just [TR, THead, TBody, TFoot] ]
  cells r = [ spans c | KidElement c <- kids_of tree r, std c `elem` [Just TH, Just TD] ]
  -- a span below 1 is a problem of its own: here it is 1
  spans c = let as = maybe [] (structAttributes . snd) (IM.lookup c elements)
            in ( last (1 : [ max 1 (toInteger k) | RowSpan k <- as ]), last (1 : [ max 1 (toInteger k) | ColSpan k <- as ]) )
  type_label t@(Custom n _) = T.unpack n ++ " (" ++ T.unpack (structTypeName (standardOf t)) ++ ")"
  type_label t = T.unpack (structTypeName t)
  customs = concatMap custom_types types
  type_problems =
       [ "the structure type " ++ show n ++ " is given as two different types" | (n, ts) <- M.toList by_name, length ts > 1 ]
    ++ [ "the structure type " ++ show n ++ " is a standard type: it cannot be a type of the document"
       | n <- M.keys by_name, isJust (standardStructType n) ]
    ++ [ "a structure type of the document has an empty name" | M.member T.empty by_name ]
    -- the tags of an artifact and of a layer
    ++ [ "the structure type " ++ show n ++ " is the tag of an artifact or of a layer: it cannot be a type of the document"
       | n <- M.keys by_name, n `elem` [T.pack "Artifact", T.pack "OC"] ]
    -- ISO 32000-1, 7.3.5 (no NUL), and the limit of PDF/A (ISO 19005-2, 6.1.13)
    ++ [ "the name of the structure type " ++ show n ++ " has a NUL character" | n <- M.keys by_name, T.any (== '\0') n ]
    ++ [ "the name of the structure type " ++ show n ++ " is longer than 127 bytes in UTF-8"
       | n <- M.keys by_name, S.length (TE.encodeUtf8 n) > 127 ]
  by_name = M.map Set.toList (M.fromListWith Set.union [ (n, Set.singleton (structTypeName t)) | (n, t) <- customs ])
  types_in_order = mapMaybe (\n -> fst <$> IM.lookup n elements) (pre_order tree)
  levels = mapMaybe headingLevel types_in_order
  heading_problems =
       [ "PDF/UA: the document has H and numbered headings (H1 to H6)"
       | any ((== H) . standardOf) types_in_order, not (null levels) ]
    ++ [ "PDF/UA: an element has more than one H child: use Sect elements, or H1 to H6"
       | siblings <- tree_roots tree : [ [ m | KidElement m <- ks ] | ks <- IM.elems (tree_kids tree) ]
       , length (filter ((== Just H) . std) siblings) > 1 ]
    ++ [ "PDF/UA: the first numbered heading is H" ++ show l ++ ", not H1" | l : _ <- [levels], l /= 1 ]
    ++ [ "PDF/UA: the heading H" ++ show b ++ " follows the heading H" ++ show a ++ ": a level is skipped"
       | (a, b) <- zip levels (drop 1 levels), b > a + 1 ]

-- | The pages (from 1) whose content has an operator that paints outside
-- the structure and outside an artifact, or that draws a form with an
-- artifact in tagged content. See Note [Tagged content check]
untagged_content :: PdfBuilder -> [(Int, String)]
untagged_content s =
  [ (i, why)
  | (i, (_, (ds, drawings))) <- zip [1 :: Int ..] (sortOn fst [ (p, x) | (Just p, x) <- IM.elems (streams s) ])
  , Just why <- [check (form_names ds) (reverse drawings)] ]
 where
  form_names ds = M.fromList [ (C.pack n, r) | (PDFReference r, n) <- M.toList (xobjects ds) ]
  -- the forms with an artifact, also in a form that they draw
  forms = IM.fromList [ (k, [ r | PDFReference r <- M.keys (xobjects ds) ]) | (k, (Nothing, (ds, _))) <- IM.toList (streams s) ]
  artifact_forms = closure (IS.fromList [ k | (k, (Nothing, (ds, _))) <- IM.toList (streams s), streamArtifacts (streamStructure ds) ])
  closure known =
    let known' = IS.union known (IM.keysSet (IM.filter (any (`IS.member` known)) forms))
    in if IS.size known' == IS.size known then known else closure known'
  -- one drawing at a time: a drawing has whole sequences, because
  -- 'tagged', 'artifact' and 'inLayer' are brackets
  check _ [] = Nothing
  check names (d : ds) = case foldOperations value_depth (step names) [] (B.toStrict d) of
    Left e -> Just ("the content cannot be read: " ++ e)
    Right (Left why) -> Just why
    Right (Right _) -> check names ds
  -- the stack of the open sequences: the innermost sequence of tagged
  -- content or of an artifact that covers each one
  step names stack op
    | o == bmc = Right (push (if operationOperands op == [F.Name artifact_name] then InArtifact else Outside))
    | o == bdc = Right (push (covers (operationOperands op)))
    | o == emc = Right (drop 1 stack)
    | o == do_op, covered == InTagged, [F.Name n] <- operationOperands op
    , Just r <- M.lookup n names, IS.member r artifact_forms =
        Left ("the form XObject /" ++ C.unpack n ++ " has an artifact and is drawn in tagged content: an artifact cannot be in tagged content")
    | Set.member o painting, covered == Outside = Left ("content is not tagged and is not an artifact (the operator " ++ C.unpack o ++ ")")
    | otherwise = Right stack
   where
    o = operationOperator op
    covered = case stack of { c : _ -> c; [] -> Outside }
    push k = (if covered == Outside then k else covered) : stack
  covers [F.Name tag, F.Dict d]
    | tag == artifact_name = InArtifact
    | isJust (F.dictLookup (C.pack "MCID") d) = InTagged
  covers [F.Name tag, _] | tag == artifact_name = InArtifact
  covers _ = Outside
  -- HPDF writes no deep value in a content stream
  value_depth = 32
  artifact_name = C.pack "Artifact"
  bmc = C.pack "BMC"
  bdc = C.pack "BDC"
  emc = C.pack "EMC"
  do_op = C.pack "Do"
  painting = Set.fromList (map C.pack ["S", "s", "f", "F", "f*", "B", "B*", "b", "b*", "sh", "Do", "BI", "Tj", "TJ", "'", "\""])

-- | The number of columns of each row of a table, and if cells overlap.
-- A cell is (rows, columns). A cell that spans rows takes columns in the
-- next rows, also after the last row. The columns are intervals: a large
-- span costs nothing. The intervals of the cells above stay sorted by
-- their first column, so a row is placed in one pass.
table_layout :: [[(Integer, Integer)]] -> ([Integer], Bool)
table_layout = go []
 where
  go [] [] = ([], False)
  -- after the last row: one width for each number of rows that cells
  -- still span, not one for each row (a span can be very large)
  go carried [] = ([ occupied [ x | x@(_, _, r) <- carried, r >= k ] | k <- List.nub (List.sort [ r | (_, _, r) <- carried ]) ], False)
  go carried (row : rows) =
    let (placed, overlap) = place carried 0 row
        both = merge carried placed
        (ws, o) = go (next both) rows
    in (occupied both : ws, overlap || o)
  merge xs [] = xs
  merge [] ys = ys
  merge xs@(x@(a, _, _) : xs') ys@(y@(c, _, _) : ys')
    | a <= c = x : merge xs' ys
    | otherwise = y : merge xs ys'
  next xs = [ (a, b, r - 1) | (a, b, r) <- xs, r > 1 ]
  occupied xs = sum [ b - a + 1 | (a, b, _) <- xs ]
  place _ _ [] = ([], False)
  place carried col cells@((rows, cols) : rest) =
    -- the cells above that end before this column do not matter any more
    case dropWhile (\(_, b, _) -> b < col) carried of
      later@((a, b, _) : _) | a <= col -> place later (b + 1) cells
      later -> let end = col + cols - 1
                   overlap = not (null (takeWhile (\(a, _, _) -> a <= end) later))
                   (ps, o) = place later (end + 1) rest
               in ((col, end, rows) : ps, overlap || o)

-- | Write the structure tree: the elements, the root, and the
-- /StructParents of the pages. Gives the entries of the catalog. Call it
-- after 'Graphics.PDF.createStreams', which writes the annotations (and
-- the /Tabs of their pages), and before 'Graphics.PDF.Pages.addPages',
-- which writes the pages.
writeStructure :: Monad m => PDFT m [(PDFName, AnyPdfObject)]
writeStructure = do
  st <- gets structure
  if IM.null (stElements st) then return [] else do
    let tree = build_tree st
        elements = stElements st
        annotation_refs = stAnnotations st
        -- the keys of the annotations are from 0 to stNextKey - 1
        first_key = stNextKey st
        page_keys = zip (IM.keys (tree_pages tree)) [first_key ..]
    root <- supply
    forM_ page_keys $ \(p, k) -> addPageEntries [entry "StructParents" (PDFInteger k)] (PDFReference p)
    forM_ (IM.toList elements) $ \(n, (t, o)) ->
      updateObject (ref n) (element_dict tree annotation_refs (IM.findWithDefault root n (tree_parents tree)) n t o)
    let page_entries =
          [ (k, AnyPdfObject [ maybe (AnyPdfObject PdfNull) (AnyPdfObject . ref) (IM.lookup mcid mcids)
                             | mcid <- [0 .. maybe (-1) fst (IM.lookupMax mcids)] ])
          | (p, k) <- page_keys, let mcids = IM.findWithDefault IM.empty p (tree_pages tree) ]
        annotation_entries =
          [ (k, AnyPdfObject (ref e)) | (k, e) <- IM.toList (tree_annotations tree), IM.member k annotation_refs ]
        nums = sortOn fst (annotation_entries ++ page_entries)
        role_map = M.toList (M.fromList [ (n, structTypeName t) | (u, _) <- IM.elems elements, (n, t) <- custom_types u ])
        ids = sortOn fst [ (note_id n, n) | (n, (t, _)) <- IM.toList elements, standardOf t == Note ]
    updateObject (ref root) . dictFromList $
         [ entry "Type" (PDFName "StructTreeRoot")
         , entry "K" (map ref (reverse (tree_roots tree)))
         , entry "ParentTree" (dictFromList [entry "Nums" (concat [ [AnyPdfObject (PDFInteger k), v] | (k, v) <- nums ])])
         , entry "ParentTreeNextKey" (PDFInteger (first_key + length page_keys)) ]
      ++ [ entry "RoleMap" (dictFromList [ entry (name n) (PDFName (name t)) | (n, t) <- role_map ]) | not (null role_map) ]
      ++ [ entry "IDTree" (dictFromList [entry "Names" (concat [ [AnyPdfObject (toAsciiString i), AnyPdfObject (ref n)] | (i, n) <- ids ])])
         | not (null ids) ]
    return [ entry "MarkInfo" (dictFromList [entry "Marked" True])
           , entry "StructTreeRoot" (ref root) ]

-- | A language tag as veraPDF checks it (ISO 14289-1, 7.2): letters,
-- then parts of letters and digits after "-", each one of 1 to 8
-- characters. Example: en-GB.
language_tag :: T.Text -> Bool
language_tag l = case T.splitOn (T.pack "-") l of
  first : rest -> part isAsciiLetter first && all (part (\c -> isAsciiLetter c || isDigit c)) rest
  [] -> False
 where
  part ok p = T.length p >= 1 && T.length p <= 8 && T.all ok p
  isAsciiLetter c = isAsciiUpper c || isAsciiLower c

-- | A name with "a" or "an" before it. The structure types that are
-- read as letters (H1, LI...) take the article of the first letter.
article :: String -> String
article w
  | take 1 w `elem` map (: []) "AEIOUaeiou" = "an " ++ w
  | takeWhile (`notElem` ", ") w `elem` ["H", "H1", "H2", "H3", "H4", "H5", "H6", "L", "LI", "LBody", "RB", "RT", "RP"] = "an " ++ w
  | otherwise = "a " ++ w

-- | The types of the document in a type, with the type that each one is.
custom_types :: StructType -> [(T.Text, StructType)]
custom_types (Custom n t) = (n, t) : custom_types t
custom_types _ = []

ref :: Int -> PDFReference PDFDictionary
ref = PDFReference

-- | The null object.
data PdfNull = PdfNull

instance PdfObject PdfNull where
  toPDF _ = serialize "null"

instance PdfLengthInfo PdfNull where

name :: T.Text -> String
name = escapeName . T.unpack

note_id :: Int -> String
note_id n = "note" ++ show n

-- | The dictionary of an element.
element_dict :: StructTree -> IM.IntMap Int -> Int -> Int -> StructType -> StructOptions -> PDFDictionary
element_dict tree annotation_refs parent_element n t o = dictFromList $
     [ entry "Type" (PDFName "StructElem")
     , entry "S" (PDFName (name (structTypeName t)))
     , entry "P" (ref parent_element) ]
  ++ [ entry "Pg" (ref p) | Just p <- [page] ]
  ++ [ entry "K" values | not (null values) ]
  ++ text "T" structTitle ++ text "Lang" structLanguage ++ text "Alt" structAlt
  ++ text "ActualText" structActualText ++ text "E" structExpansion
  ++ attributes (structAttributes o)
  ++ [ entry "ID" (toAsciiString (note_id n)) | standardOf t == Note ]
 where
  kids = kids_of tree n
  page = case [ p | KidContent p _ <- kids ] of { p : _ -> Just p; [] -> Nothing }
  values = mapMaybe kid_value kids
  kid_value (KidElement m) = Just (AnyPdfObject (ref m))
  kid_value (KidContent p mcid)
    | Just p == page = Just (AnyPdfObject (PDFInteger mcid))
    | otherwise = Just (AnyPdfObject (dictFromList
        [entry "Type" (PDFName "MCR"), entry "Pg" (ref p), entry "MCID" (PDFInteger mcid)]))
  kid_value (KidAnnotation p key) = (\r -> AnyPdfObject (dictFromList
    [entry "Type" (PDFName "OBJR"), entry "Pg" (ref p), entry "Obj" (ref r)])) <$> IM.lookup key annotation_refs
  text k f = [ entry k (pdfTextString x) | Just x <- [f o] ]

-- | The attributes, one dictionary for each owner.
attributes :: [StructAttribute] -> [(PDFName, AnyPdfObject)]
attributes as = case dicts of
  [] -> []
  [d] -> [entry "A" d]
  ds -> [entry "A" ds]
 where
  dicts = [ dictFromList (entry "O" (PDFName owner) : es)
          | owner <- ["Table", "List", "Layout"]
          , let es = [ e | (o, e) <- map attribute as, o == owner ]
          , not (null es) ]
  attribute a = case a of
    Scope s -> ("Table", entry "Scope" (PDFName (case s of { ScopeRow -> "Row"; ScopeColumn -> "Column"; ScopeBoth -> "Both" })))
    RowSpan k -> ("Table", entry "RowSpan" (PDFInteger k))
    ColSpan k -> ("Table", entry "ColSpan" (PDFInteger k))
    Numbering l -> ("List", entry "ListNumbering" (PDFName (case l of
      { ListNone -> "None"; ListDisc -> "Disc"; ListCircle -> "Circle"; ListSquare -> "Square"; ListDecimal -> "Decimal"
      ; ListUpperRoman -> "UpperRoman"; ListLowerRoman -> "LowerRoman"; ListUpperAlpha -> "UpperAlpha"; ListLowerAlpha -> "LowerAlpha" })))
    BBox x0 y0 x1 y1 -> ("Layout", entry "BBox" (map AnyPdfObject [x0, y0, x1, y1]))

