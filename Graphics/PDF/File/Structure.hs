---------------------------------------------------------
-- |
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- The structure tree (tagged PDF) of a PDF file that is read: list it,
-- and keep it correct when content is removed.
---------------------------------------------------------
module Graphics.PDF.File.Structure
  ( FileStructure(..)
  , StructNode(..)
  , StructKid(..)
  , readStructure
  , pruneStructure
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, when)
import Control.Monad.State.Strict (StateT, evalStateT, execStateT, get, state, gets, lift, modify')
import qualified Data.ByteString as S
import qualified Data.IntMap.Lazy as IML
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as List
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (Void, absurd)
import Graphics.PDF.File.Common
import Graphics.PDF.File.Content (Operation(..), foldOperations, contentStreams, pageResources, resourcesOwner, streamData, pageContent, markedProperties, paintingOperators)
import Graphics.PDF.File.Object
import Graphics.PDF.File.Parse (Limits(..))
import Graphics.PDF.File.Text (decodeTextString)
import Graphics.PDF.LowLevel.Structure (StructType, standardStructType, StructAttribute(..), attributeKey, scopeName, numberingName)

-- Note [Structure of a file]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The structure tree is the /StructTreeRoot of the catalog (PDF 32000-1,
-- 14.7.2). Its /K, and the /K of each element, is one kid or an array of
-- kids. A kid of /StructTreeRoot must be an element ('readStructure'
-- accepts only an element there). A kid of an element is one of these:
--
--   12 0 R                                an element (/S, /P, /K ...)
--   3                                     an MCID in the content of /Pg
--   << /Type /MCR /Pg 5 0 R /MCID 3 >>    an MCID in the content of a page
--   << /Type /MCR /Stm 9 0 R /MCID 0 >>   an MCID in a form XObject
--   << /Type /OBJR /Obj 14 0 R >>         an annotation or an XObject
--
-- An MCID can also be a reference to an integer object.
--
-- The page of a kid is its /Pg, or else the /Pg of the nearest element
-- above it. A reference to null is a reference to an object that does
-- not exist, to an object of another generation (PDF 32000-1, 7.3.10),
-- or to a null object. A null kid, a reference to null, and an OBJR whose
-- /Obj is a reference to null are ignored. A /Pg or a /Stm that is a
-- reference to null is as if it is not there.
--
-- 'readStructure' reads the tree:
--
-- * /RoleMap gives the standard type of a type of the document. The chain
--   of the role map is followed until a type that is not in the role
--   map, or a type that comes again (a loop). The standard type is then
--   this last type, if it is standard. For example, with
--   /Foo /Bar /Bar /Foo, the type Foo has no standard type, and with
--   /P /P, the type P is P. A chain longer than 'limitDepth' gives no
--   standard type.
-- * /A gives the attributes that HPDF writes (the type StructAttribute):
--   the other attributes, and the values that are not correct, are
--   ignored.
--
-- The tree can come from another person's file, thus the walk of the
-- tree has limits. These trees give 'Left':
--
-- * an element that is two times in the tree (a loop or a shared kid);
-- * an array object of /K that two elements share;
-- * a tree deeper than 'limitDepth';
-- * a tree with more kids than 'limitObjects'. The ignored kids, and the
--   entries of /A, are kids for this limit. An array object of /A can be
--   shared: its entries are kids of each element that has it;
-- * an element with no /S;
-- * a kid that is not one of the kinds above.
--
-- Thus the work of the walk is in proportion to the size of the file, and
-- 'limitObjects' is its maximum.
--
-- 'pruneStructure' keeps the tree correct after a change that removes
-- content (Note [Removal of a layer] in Graphics.PDF.File.LayerRemoval).
-- It compares the file before and after the change, to find the removed
-- content:
--
-- * The removed MCIDs: for each page whose content changes, the MCIDs of
--   its content before (the BDC operands, an inline dictionary or a name
--   of /Properties) that are not in its content after. The same for each
--   other stream that changes (a form XObject, for the MCRs with /Stm).
--   An MCID whose sequence has an operator that paints before the change
--   (a path painting operator, a text-showing operator, Do, sh or an
--   inline image), and none after, is removed too. For example, when the
--   change removes the layer L from this content, the sequence of MCID 0
--   stays, but it is empty:
--
--     /P <</MCID 0>> BDC /OC /L BDC 0 0 m 1 1 l S EMC EMC
--
-- * The removed annotations: the annotations that are in the /Annots of
--   a page before the change, and in the /Annots of no page after it.
-- * The removed streams. The comparison cannot find a form or an image
--   that the change hides with its own /OC: the stream of the XObject
--   does not change, only the Do operators that paint it go. Thus the
--   caller also gives these XObjects. For 'removeLayer', they are the
--   XObjects whose /OC is a hidden target: the layer, or a condition that
--   is false when the layer is off (Note [Removal of a layer] in
--   Graphics.PDF.File.LayerRemoval). The appearance streams (/AP) of the
--   removed annotations are removed streams too. So is each stream that a
--   removed stream uses through its resources (an XObject, a tiling
--   pattern, a soft mask, a glyph of a Type 3 font), and each stream that
--   this stream uses. But a stream that the pages or the annotations that
--   stay also use (directly, or through the resources of streams that are
--   not hidden XObjects) is not a removed stream, except a hidden
--   XObject. Thus there are two walks of the resources: from the pages
--   and the annotations that stay, in the file after the change, and
--   from the removed streams, in the file before the change. Each walk
--   reads each object one time, and 'limitObjects' values at most. When a
--   walk stops at this limit, the removed streams are at most the hidden
--   XObjects and the appearance streams of the removed annotations that
--   no annotation that stays uses.
--
-- Then:
--
-- * The kids that refer to the removed MCIDs, to the MCIDs of the removed
--   streams (without a decode of these streams), and to the removed
--   annotations and streams (OBJR), leave the tree. An element that has
--   no kid after this leaves its parent and the file, and its parent can
--   then become empty too. An element that had no kid before stays. When
--   the kids of an element change, its ignored kids go too.
-- * /ParentTree: in the array of a page or a stream, the removed MCIDs
--   and the references to the removed elements become null. All the
--   entries of the array of a removed stream become null. The key of a
--   removed annotation or stream (its /StructParent), and a key whose
--   value is a removed element, are removed. The /Limits of a leaf that
--   changes are calculated again, from its smallest and its largest key.
--   The /Limits of the nodes above it can then be larger than necessary,
--   which is correct for a search. A leaf with no entry keeps its
--   /Limits. In a /Nums that is not correct, the values after the last
--   pair of an integer key and a value stay as they are.
-- * /IDTree: when it has a removed element, it becomes one leaf with the
--   other entries.
--
-- Only the objects that change are written, thus an incremental update
-- writes a small part of the tree. The walk of the pruning has the limits
-- of 'readStructure', and it reads each node and each array of
-- /ParentTree and /IDTree one time. When the walk stops (a limit, an
-- object in two places, a kid that is not correct), the full tree stays
-- as it is. The pruning does not check /S, or that a kid of
-- /StructTreeRoot is an element: it prunes such a kid as a kid of an
-- element. A page or a stream whose content cannot be decoded keeps the
-- kids that refer to its MCIDs.
--
-- A form XObject whose Do is removed only in a hidden marked-content
-- sequence is not removed: the form can be shown on other pages. Thus the
-- kids that refer to its MCIDs stay.

-- | The structure tree of a file. See Note [Structure of a file]
data FileStructure = FileStructure
  { structureRoots :: [StructNode] -- ^ The elements of the /K of /StructTreeRoot
  , structureRoleMap :: [(T.Text, T.Text)] -- ^ /RoleMap: a type of the document, and the type that it maps to
  , structureLanguage :: Maybe T.Text -- ^ The language of the document (the /Lang of the catalog)
  } deriving (Eq, Show)

-- | A structure element
data StructNode = StructNode
  { nodeObject :: Maybe Int -- ^ The object number of the element. Nothing: the element is a direct dictionary
  , nodeType :: T.Text -- ^ The type (/S)
  , nodeStandardType :: Maybe StructType -- ^ The standard type, through /RoleMap. Nothing: the type is not standard
  , nodeTitle :: Maybe T.Text -- ^ /T
  , nodeLanguage :: Maybe T.Text -- ^ /Lang
  , nodeAlt :: Maybe T.Text -- ^ /Alt
  , nodeActualText :: Maybe T.Text -- ^ /ActualText
  , nodeExpansion :: Maybe T.Text -- ^ /E: the expansion of an abbreviation
  , nodeId :: Maybe S.ByteString -- ^ /ID
  , nodeAttributes :: [StructAttribute]
    -- ^ The attributes of /A that 'StructAttribute' has. The other
    -- attributes are ignored
  , nodeKids :: [StructKid]
  } deriving (Eq, Show)

-- | A kid of a structure element
data StructKid
  = KidElement StructNode -- ^ An element
  | KidContent (Maybe Int) (Maybe Int) Int
    -- ^ Marked content: the object number of its page (/Pg), of its
    -- stream when it is not the content of the page (/Stm), and its MCID
  | KidObject (Maybe Int) Int
    -- ^ An object (/OBJR): the object number of its page, and of the
    -- object (an annotation or an XObject)
  deriving (Eq, Show)

------------------------------------------------------------------------
-- The kids

-- | A kid, as it is in the file: an element that is not read yet, or a
-- kid that is not an element
data Kid
  = Element (Maybe Int) Dict -- ^ The object number (Nothing: a direct dictionary), and the element
  | Leaf StructKid -- ^ Marked content or an object: 'KidContent' or 'KidObject'
  | NoKid -- ^ null, or a reference to null

-- | The kid that a value of /K is. The second argument is the page of
-- the element
kid_of :: PdfFile -> Maybe Int -> Value -> Either String Kid
kid_of f page v = case v of
  Null -> Right NoKid
  Integer m -> content m
  Ref _ _ -> case refObject f v of
    Just (n, o) -> case o of
      Plain (Dict d) -> dict (Just n) d
      Plain (Integer m) -> content m
      _ -> Left ("the kid " ++ show n ++ " of a structure element is not a dictionary or an MCID")
    Nothing -> Right NoKid
  Dict d -> dict Nothing d
  _ -> Left "a kid of a structure element is not an element, an MCID, an MCR or an OBJR"
  where
    content m = Leaf . KidContent page Nothing <$> mcid_of m
    dict n d
      | look "Type" d == Just (Name (key "MCR")) = case resolveValue f <$> look "MCID" d of
          Just (Integer m) -> Leaf . KidContent (element_page f page d) (reference_of f "Stm" d) <$> mcid_of m
          _ -> Left "an MCR has no /MCID"
      | look "Type" d == Just (Name (key "OBJR")) = case look "Obj" d of
          Just o@(Ref _ _) -> Right (maybe NoKid (Leaf . KidObject (element_page f page d)) (refNumber f o))
          _ -> Left "an OBJR has no /Obj"
      | otherwise = Right (Element n d)
    mcid_of m = maybe (Left ("an MCID is not correct: " ++ show m)) Right (mcid m)

-- | The page of an element, an MCR or an OBJR: its /Pg, or else the page
-- of its parent (the second argument)
element_page :: PdfFile -> Maybe Int -> Dict -> Maybe Int
element_page f page d = reference_of f "Pg" d <|> page

-- | The largest integer that a reader must accept (PDF 32000-1, C.2): the
-- largest MCID, and the largest number of rows or columns of a cell
max_integer :: Integer
max_integer = 2147483647

-- | An MCID: an integer from 0 to 'max_integer'
mcid :: Integer -> Maybe Int
mcid m
  | m >= 0 && m <= max_integer = Just (fromInteger m)
  | otherwise = Nothing

-- | The object number of the reference at this key of a dictionary.
-- 'Nothing' when the key is not there, or for a reference to null
reference_of :: PdfFile -> String -> Dict -> Maybe Int
reference_of f k d = look k d >>= refNumber f

-- | The values of /K: one kid, or an array
kid_values :: PdfFile -> Dict -> [Value]
kid_values f d = case look "K" d of
  Nothing -> []
  Just v -> fromMaybe [v] (asArray f v)

-- | The /StructTreeRoot: its value in the catalog, and its dictionary
structure_root :: PdfFile -> Maybe (Int, Value, Dict)
structure_root f = do
  (c, catalog) <- either (const Nothing) Just (fileCatalog f)
  v <- look "StructTreeRoot" catalog
  d <- asDict f v
  return (c, v, d)

------------------------------------------------------------------------
-- The walk

-- | The state of a walk in the tree: the objects that are read (the
-- elements and the /K arrays, and in the pruning also the nodes and the
-- arrays of /ParentTree and /IDTree), and the number of kids that can
-- still be read. See Note [Structure of a file]
data Walk = Walk
  { walk_seen :: !IS.IntSet
  , walk_budget :: !Int
  }

type Walking = StateT Walk (Either String)

new_walk :: Limits -> Walk
new_walk limits = Walk IS.empty (limitObjects limits)

-- | Count kids against the limit of the walk
count_kids :: Limits -> Int -> Walking ()
count_kids limits n = do
  budget <- gets walk_budget
  when (budget < n) $ lift (Left ("the structure tree has more than " ++ show (limitObjects limits) ++ " kids"))
  modify' (\w -> w {walk_budget = budget - n})

-- | Read an object one time in the walk: an object that comes again gives
-- 'Left'. The first argument names the object in the error
see_once :: String -> Int -> Walking ()
see_once what n = do
  seen <- gets walk_seen
  when (IS.member n seen) $ lift (Left (what ++ " " ++ show n ++ " is two times in the structure tree"))
  modify' (\w -> w {walk_seen = IS.insert n seen})

-- | Visit the arrays of an element, or of the root: its /K array object
-- is read one time, and the entries of its /A are kids for the limit
visit_arrays :: Limits -> PdfFile -> Dict -> Walking ()
visit_arrays limits f d = do
  case look "K" d >>= refObject f of
    Just (n, Plain (Array _)) -> see_once "the array" n
    _ -> return ()
  forM_ (look "A" d >>= asArray f) (count_kids limits . length)

-- | The next kid of an element: it is a kid for the limit, and an element
-- and its arrays are read one time. The third argument is the page of
-- the element
next_kid :: Limits -> PdfFile -> Maybe Int -> Value -> Walking Kid
next_kid limits f page v = do
  k <- lift (kid_of f page v)
  count_kids limits 1
  case k of
    Element n d -> forM_ n (see_once "the structure element") >> visit_arrays limits f d
    _ -> return ()
  return k

too_deep :: Limits -> Either String a
too_deep limits = Left ("the structure tree is deeper than " ++ show (limitDepth limits))

------------------------------------------------------------------------
-- Reading

-- | The structure tree of a file. A file with no catalog, or with no
-- /StructTreeRoot, has an empty tree. The first argument gives the
-- maximum depth of the tree ('limitDepth') and the maximum number of its
-- kids ('limitObjects'). See Note [Structure of a file]
readStructure :: Limits -> PdfFile -> Either String FileStructure
readStructure limits f = case structure_root f of
  Nothing -> Right (FileStructure [] [] language)
  Just (_, _, root) -> do
    let roles = case look "RoleMap" root >>= asDict f of
          Just m -> [ (name_text k, name_text t) | (k, Name t) <- M.toList m ]
          Nothing -> []
        standards = standard_types (limitDepth limits) (M.fromList roles)
        standard_of t = fromMaybe (standardStructType t) (M.lookup t standards)
    roots <- evalStateT (visit_arrays limits f root >> forM (kid_values f root) (root_kid standard_of)) (new_walk limits)
    return (FileStructure (concat roots) roles language)
  where
    language = either (const Nothing) (text_of "Lang" . snd) (fileCatalog f)
    -- the text strings of the objects, each decoded one time: elements
    -- can share a string object
    strings = IML.mapMaybe (\(_, o) -> case o of
                               Plain (String s) -> Just (decodeTextString s)
                               _ -> Nothing) (pdfObjects f)
    text_of k d = case look k d of
      Just (String s) -> Just (decodeTextString s)
      Just v@(Ref _ _) -> refNumber f v >>= \n -> IM.lookup n strings
      _ -> Nothing
    root_kid standard_of v = do
      k <- next_kid limits f Nothing v
      case k of
        NoKid -> return []
        Element n d -> (: []) <$> element standard_of (limitDepth limits) Nothing n d
        Leaf _ -> lift (Left "a kid of /StructTreeRoot is not a structure element")
    element standard_of depth page n d = do
      when (depth <= 0) $ lift (too_deep limits)
      typ <- case look "S" d of
        Just (Name s) -> return (name_text s)
        _ -> lift (Left ("a structure element has no /S" ++ maybe "" (\m -> ": " ++ show m) n))
      let page' = element_page f page d
      kids <- forM (kid_values f d) $ \v -> do
        k <- next_kid limits f page' v
        case k of
          NoKid -> return []
          Element m e -> (: []) . KidElement <$> element standard_of (depth - 1) page' m e
          Leaf l -> return [l]
      return StructNode
        { nodeObject = n
        , nodeType = typ
        , nodeStandardType = standard_of typ
        , nodeTitle = text_of "T" d
        , nodeLanguage = text_of "Lang" d
        , nodeAlt = text_of "Alt" d
        , nodeActualText = text_of "ActualText" d
        , nodeExpansion = text_of "E" d
        , nodeId = case resolveValue f <$> look "ID" d of
            Just (String s) -> Just s
            _ -> Nothing
        , nodeAttributes = attributes_of f d
        , nodeKids = concat kids
        }

-- | The attributes of an element that 'StructAttribute' has: /Scope,
-- /RowSpan and /ColSpan of the owner /Table, /ListNumbering of /List,
-- /BBox of /Layout. /A is a dictionary, or an array of dictionaries and
-- revision numbers. A value that is not correct is ignored
attributes_of :: PdfFile -> Dict -> [StructAttribute]
attributes_of f d = concatMap owner_attributes dicts
  where
    dicts = case resolveValue f <$> look "A" d of
      Just (Dict a) -> [a]
      Just (Array xs) -> [ a | x <- xs, Just a <- [asDict f x] ]
      _ -> []
    owner_attributes a = case look "O" a of
      Just (Name o) -> [ attribute | ((owner, k), parse) <- readers, TE.encodeUtf8 owner == o
                                   , Just v <- [resolveValue f <$> dictLookup (TE.encodeUtf8 k) a]
                                   , Just attribute <- [parse v] ]
      _ -> []
    -- the owner and the key of each attribute come from 'attributeKey',
    -- as in the builder
    readers =
      [ (attributeKey sample, parse)
      | (sample, parse) <-
          [ (Scope minBound, fmap Scope . named scopeName)
          , (RowSpan 1, fmap RowSpan . span_of)
          , (ColSpan 1, fmap ColSpan . span_of)
          , (Numbering minBound, fmap Numbering . named numberingName)
          , (BBox 0 0 0 0, bbox) ] ]
    span_of v = case v of
      Integer k | k >= 1 && k <= max_integer -> Just (fromInteger k)
      _ -> Nothing
    bbox v = case v of
      Array xs@[_, _, _, _] | Just [x0, y0, x1, y1] <- mapM (valueNumber . resolveValue f) xs -> Just (BBox x0 y0 x1 y1)
      _ -> Nothing

-- | The value of an enumeration whose name is this PDF name (the first
-- argument gives the name of each value). 'Nothing' for another value
named :: (Enum a, Bounded a) => (a -> T.Text) -> Value -> Maybe a
named name_of v = case v of
  Name n -> lookup (name_text n) [ (name_of x, x) | x <- [minBound .. maxBound] ]
  _ -> Nothing

-- | The standard type of each type of the role map. A chain is followed
-- one time: the types of a chain reuse the result of the next type. A
-- chain longer than the first argument gives no standard type. See Note
-- [Structure of a file]
standard_types :: Int -> M.Map T.Text T.Text -> M.Map T.Text (Maybe StructType)
standard_types depth roles = M.map final (List.foldl' (\memo t -> follow memo [] Set.empty t) M.empty (M.keys roles))
  where
    -- the result of a type: its standard type, and the length of its chain
    final (r, n) = if n > depth then Nothing else r
    -- path: the types of the chain from the start, the last one first;
    -- on_path: the same types, as a set
    follow memo path on_path t
      | Just r <- M.lookup t memo = unwind memo path r
      | Set.member t on_path =
          -- a loop: each type of the loop stops at itself
          let (rest, from_t) = break (== t) path
              loop = t : rest
              k = length loop
              memo' = List.foldl' (\m u -> M.insert u (standardStructType u, k) m) memo loop
          in unwind memo' (drop 1 from_t) (standardStructType t, k)
      | Just t' <- M.lookup t roles = follow memo (t : path) (Set.insert t on_path) t'
      | otherwise = unwind memo path (standardStructType t, 0)
    -- each type of the path gets the result of the next type, with one
    -- more step
    unwind memo path (r, n) = fst (List.foldl' (\(m, l) u -> (M.insert u (r, l + 1) m, l + 1)) (memo, n) path)

-- | The text of a name: UTF-8, or else Latin-1
name_text :: S.ByteString -> T.Text
name_text s = either (const (TE.decodeLatin1 s)) id (TE.decodeUtf8' s)

------------------------------------------------------------------------
-- Removed content

-- | What a change removes. See Note [Structure of a file]
data Removed = Removed
  { removed_mcids :: IM.IntMap IS.IntSet
    -- ^ The removed MCIDs of each page or stream: the MCIDs that leave
    -- its content, and the MCIDs whose sequence no longer paints
  , removed_streams :: IS.IntSet
    -- ^ The streams that the change no longer shows: the hidden
    -- XObjects, the appearance streams of the removed annotations, and
    -- the streams that only these streams use. All their MCIDs leave
  , removed_objects :: IS.IntSet -- ^ The annotations that leave the /Annots of all the pages, and the removed streams
  }

-- | True when the change removes nothing: no MCID and no object. The
-- removed streams are also removed objects, thus this function does not
-- examine them separately
nothing_removed :: Removed -> Bool
nothing_removed r = IM.null (removed_mcids r) && IS.null (removed_objects r)

-- | Is a kid of marked content removed? The arguments are the page and
-- the stream of the kid, and its MCID
removed_mcid :: Removed -> Maybe Int -> Maybe Int -> Int -> Bool
removed_mcid removed page stream m = case stream of
  Just s | IS.member s (removed_streams removed) -> True
  _ -> maybe False (IS.member m) ((stream <|> page) >>= \o -> IM.lookup o (removed_mcids removed))

-- | The MCIDs of a decoded content stream, with the /Properties of its
-- resources: all its MCIDs, and the MCIDs whose sequence has an operator
-- that paints
content_mcids :: Limits -> PdfFile -> Dict -> S.ByteString -> Either String (IS.IntSet, IS.IntSet)
content_mcids limits f resources bytes =
  (\(all_mcids, painted, _) -> (all_mcids, painted)) . either absurd id
    <$> foldOperations (limitDepth limits) step (IS.empty, IS.empty, []) bytes
  where
    properties = fromMaybe M.empty (look "Properties" resources >>= asDict f)
    -- the stack of the open sequences: for each open sequence, the MCID
    -- of the innermost MCID sequence that contains it (Nothing: no such
    -- sequence)
    step :: (IS.IntSet, IS.IntSet, [Maybe Int]) -> Operation -> Either Void (IS.IntSet, IS.IntSet, [Maybe Int])
    step (all_mcids, painted, stack) op
      | o == key "BDC" = Right $ case new_mcid of
          Just n -> (IS.insert n all_mcids, painted, Just n : stack)
          Nothing -> (all_mcids, painted, open : stack)
      | o == key "BMC" = Right (all_mcids, painted, open : stack)
      | o == key "EMC" = Right (all_mcids, painted, drop 1 stack)
      | Set.member o paintingOperators, Just n <- open = Right (all_mcids, IS.insert n painted, stack)
      | otherwise = Right (all_mcids, painted, stack)
      where
        o = operationOperator op
        open = case stack of
          x : _ -> x
          [] -> Nothing
        new_mcid = do
          (_, v) <- markedProperties properties (operationOperands op)
          Integer m <- resolveValue f <$> (asDict f v >>= look "MCID")
          mcid m

-- | What the change from the first file to the second one removes. The
-- second argument is the XObjects that the change no longer shows
removed_content :: Limits -> IS.IntSet -> PdfFile -> PdfFile -> Removed
removed_content limits hidden before after = Removed
  { removed_mcids = IM.filter (not . IS.null) (IM.fromList (pages ++ streams))
  , removed_streams = gone
  , removed_objects = IS.union gone removed_annotations
  }
  where
    -- the streams that the change no longer shows: the hidden XObjects,
    -- the appearance streams of the removed annotations, and the streams
    -- that these streams use, except the streams that the pages and the
    -- annotations that stay also use without a hidden XObject
    base = IS.union hidden (appearances before removed_annotations)
    kept_appearances = appearances after (all_annotations after)
    owners = IS.fromList [ o | p <- page_numbers, Just o <- [resourcesOwner after p] ]
    shown_from = [ (Resources, r) | o <- IS.toList owners, Just r <- [objectDict after o >>= look "Resources"] ]
                 ++ [ (UsedStream, reference after m) | m <- IS.toList kept_appearances ]
    gone
      | IS.null base = IS.empty
      | otherwise = case used_streams (limitObjects limits) after hidden shown_from of
          Just shown ->
            let used = used_streams (limitObjects limits) before IS.empty [ (UsedStream, reference before m) | m <- IS.toList base ]
            -- when the walk of the removed streams stops at its limit, the
            -- removed streams are only those of 'base'
            in IS.union hidden (IS.difference (fromMaybe base used) shown)
          Nothing -> IS.union hidden (IS.difference base kept_appearances)
    page_numbers = map fst (pdfPages after)
    -- the content streams of each page. Each stream object is compared
    -- one time: pages can share streams
    streams_of f p = maybe [] (contentStreams f) (objectDict f p)
    page_streams = IS.fromList (concat [ streams_of before p ++ streams_of after p | p <- page_numbers ])
    changed_objects = IS.filter (\n -> IM.lookup n (pdfObjects before) /= IM.lookup n (pdfObjects after)) page_streams
    changed_pages = [ p | p <- page_numbers, let old = streams_of before p
                        , old /= streams_of after p || any (`IS.member` changed_objects) old ]
    changed_streams =
      [ n | (n, (_, Stream _ old)) <- IM.toList (pdfObjects before)
          , not (IS.member n page_streams), not (IS.member n gone)
          , case IM.lookup n (pdfObjects after) of
              Just (_, Stream _ new) -> old /= new
              _ -> False ]
    -- an MCID leaves when its sequence leaves, or when its sequence
    -- painted and no longer paints. A page or a stream whose content
    -- cannot be decoded keeps the kids that refer to its MCIDs
    difference old new = case (old, new) of
      (Right (all_old, painted_old), Right (all_new, painted_new)) ->
        IS.union (IS.difference all_old all_new) (IS.difference painted_old painted_new)
      _ -> IS.empty
    pages = [ (p, difference (page_mcids before p) (page_mcids after p)) | p <- changed_pages ]
    streams = [ (n, difference (stream_mcids before n) (stream_mcids after n)) | n <- changed_streams ]
    page_mcids f p = do
      (_, bytes) <- pageContent (limitStream limits) f (fromMaybe M.empty (objectDict f p))
      content_mcids limits f (pageResources f p) bytes
    stream_mcids f n = do
      bytes <- streamData (limitStream limits) f n
      let resources = fromMaybe M.empty (objectDict f n >>= look "Resources" >>= asDict f)
      content_mcids limits f resources bytes
    -- the annotations that leave the /Annots of all the pages. An
    -- annotation that stays on another page is still shown
    removed_annotations = IS.difference (all_annotations before) (all_annotations after)
    -- the annotations of all the pages, with each array object of /Annots
    -- read one time
    all_annotations f = IS.fromList
      [ n | v <- distinct [ v | p <- page_numbers, Just d <- [objectDict f p], Just v <- [look "Annots" d] ]
          , Just a <- [asArray f v], Ref n _ <- a ]
    -- the streams of the appearances of annotations: the /N, /R and /D of
    -- /AP are a stream, or a dictionary of streams (one for each state).
    -- An object that annotations share is read one time
    appearances f ns = IS.fromList
      [ m | v <- distinct [ v | d <- aps, k <- ["N", "R", "D"], Just v <- [look k d] ], m <- streams_of_appearance f v ]
      where
        aps = [ d | v <- distinct [ v | n <- IS.toList ns, Just a <- [objectDict f n], Just v <- [look "AP" a] ]
                  , Just d <- [asDict f v] ]
    streams_of_appearance f v = case refObject f v of
      Just (m, Stream _ _) -> [m]
      _ -> [ m | Just d <- [asDict f v], Just (m, Stream _ _) <- map (refObject f) (M.elems d) ]

-- | A value that the walk of 'used_streams' reads
data Use
  = Resources -- ^ A resource dictionary
  | Entries Use -- ^ A dictionary of resources of one kind, such as /XObject
  | UsedStream -- ^ An XObject, a tiling pattern, a soft mask or a glyph
  | GraphicsState -- ^ An entry of /ExtGState
  | SoftMask -- ^ The /SMask of a graphics state
  | Font -- ^ An entry of /Font

-- | The streams that these values use, these streams included: the
-- XObjects, the tiling patterns, the soft masks of the graphics states
-- and the glyphs of the Type 3 fonts, then the streams that their own
-- resources use. Each object is read one time, and the objects of the
-- third argument are not read. 'Nothing' when the walk reads more values
-- than the first argument
used_streams :: Int -> PdfFile -> IS.IntSet -> [(Use, Value)] -> Maybe IS.IntSet
used_streams limit f excluded = go excluded IS.empty 0
  where
    go seen found count todo = case todo of
      [] -> Just found
      (use, v) : rest
        | count >= limit -> Nothing
        | Ref _ _ <- v -> case refObject f v of
            Just (n, o) | not (IS.member n seen) -> read_value (IS.insert n seen) found (count + 1) use (Just n) o rest
            _ -> go seen found (count + 1) rest
        | otherwise -> read_value seen found (count + 1) use Nothing (Plain v) rest
    read_value seen found count use n o rest = case (use, o) of
      (UsedStream, Stream d _) | Just m <- n ->
        go seen (IS.insert m found) count (entries Resources (look "Resources" d) ++ rest)
      (Resources, Plain (Dict d)) ->
        go seen found count (concat [ entries (Entries u) (look k d) | (k, u) <- kinds ] ++ rest)
      (Entries u, Plain (Dict d)) -> go seen found count ([ (u, x) | x <- M.elems d ] ++ rest)
      (GraphicsState, Plain (Dict d)) -> go seen found count (entries SoftMask (look "SMask" d) ++ rest)
      (SoftMask, Plain (Dict d)) -> go seen found count (entries UsedStream (look "G" d) ++ rest)
      (Font, Plain (Dict d)) | look "Subtype" d == Just (Name (key "Type3")) ->
        go seen found count (entries Resources (look "Resources" d) ++ entries (Entries UsedStream) (look "CharProcs" d) ++ rest)
      _ -> go seen found count rest
    entries u = maybe [] (\x -> [(u, x)])
    kinds = [("XObject", UsedStream), ("Pattern", UsedStream), ("ExtGState", GraphicsState), ("Font", Font)]

-- | The values without a second reference to an object: the first one
-- stays
distinct :: [Value] -> [Value]
distinct = go IS.empty
  where
    go seen vs = case vs of
      [] -> []
      v@(Ref n _) : rest
        | IS.member n seen -> go seen rest
        | otherwise -> v : go (IS.insert n seen) rest
      v : rest -> v : go seen rest

------------------------------------------------------------------------
-- Pruning

-- | The state of the pruning: the file, and the elements that leave the
-- tree. It runs in a walk of the tree ('Walking'), which also reads each
-- node and each array of /ParentTree and /IDTree one time
type Pruning = StateT (PdfFile, IS.IntSet) Walking

-- | The new value of a part of the tree
data Change a
  = Same -- ^ No change. A change in an object does not change the reference to it
  | New a

is_same :: Change a -> Bool
is_same c = case c of
  Same -> True
  New _ -> False

-- | The value after a change
changed :: a -> Change a -> a
changed old c = case c of
  Same -> old
  New x -> x

-- | What the pruning does with a kid of an element, or with an entry of
-- /ParentTree
data Pruned
  = Keep -- ^ The value stays, with no change of the value
  | Ignore -- ^ An ignored kid: it stays, but it goes when the other kids change
  | Drop -- ^ The value goes
  | Replace Value -- ^ The new value

-- | The value after the pruning, when the kids or the entries change:
-- then an ignored kid goes
pruned :: Value -> Pruned -> Maybe Value
pruned old r = case r of
  Keep -> Just old
  Replace v -> Just v
  Ignore -> Nothing
  Drop -> Nothing

-- | The pruning does not change the values
unchanged :: [Pruned] -> Bool
unchanged = all (\r -> case r of { Keep -> True; Ignore -> True; _ -> False })

failed :: Either String a -> Pruning a
failed = lift . lift

-- | Change the file, as 'modifyDict' or 'modifyArray' do
with_file :: (PdfFile -> (Value, PdfFile)) -> Pruning Value
with_file g = state (\(f, gone) -> let (v, f') = g f in (v, (f', gone)))

-- | Change a value with 'modifyDict' or 'modifyArray'. The reference to an
-- object stays the same: it is 'Same'
rewrite :: Value -> (PdfFile -> (Value, PdfFile)) -> Pruning (Change Value)
rewrite v g = do
  v' <- with_file g
  return $ case v of
    Ref _ _ -> Same
    _ -> New v'

-- | A rewrite, as the result of a kid or an entry
replaced :: Change Value -> Pruned
replaced c = case c of
  Same -> Keep
  New v -> Replace v

-- | Read a node or an array of /ParentTree or /IDTree (the first
-- argument) one time in the walk. A direct value is in one place only
once :: String -> Value -> Pruning ()
once tree v = case v of
  Ref n _ -> lift (see_once (tree ++ ": the object") n)
  _ -> return ()

-- | The second file, with its structure tree without the kids that refer
-- to the content that the change from the first file removes. The second
-- argument is the XObjects that the change no longer shows. 'Left' when
-- the walk stops: then the caller keeps the tree as it is. See Note
-- [Structure of a file]
pruneStructure :: Limits -> IS.IntSet -> PdfFile -> PdfFile -> Either String PdfFile
pruneStructure limits hidden before after = case structure_root after of
  Just (_, _, root) | not (nothing_removed removed) ->
    let run = prune_root root >> prune_trees limits removed before root
    in fst <$> evalStateT (execStateT run (after, IS.empty)) (new_walk limits)
  _ -> Right after
  where
    removed = removed_content limits hidden before after
    prune_root root = do
      lift (visit_arrays limits after root)
      r <- prune_kids (limitDepth limits) Nothing root
      case r of
        Same -> return ()
        New kept -> do
          k_v <- with_file (\f -> new_kids f root kept)
          modify' (\(f, gone) -> (set_root "K" k_v f, gone))
      -- the removed elements leave the file
      modify' (\(f, gone) -> (f {pdfObjects = IM.withoutKeys (pdfObjects f) gone}, gone))
    -- the new kids of an element. When they change, the ignored kids go
    -- too
    prune_kids :: Int -> Maybe Int -> Dict -> Pruning (Change [Value])
    prune_kids depth page d = do
      f <- gets fst
      let page' = element_page f page d
          values = kid_values f d
      results <- forM values (prune_kid depth page')
      return $ if unchanged results then Same
               else New [ v | (old, r) <- zip values results, Just v <- [pruned old r] ]
    prune_kid :: Int -> Maybe Int -> Value -> Pruning Pruned
    prune_kid depth page v = do
      f <- gets fst
      k <- lift (next_kid limits f page v)
      case k of
        NoKid -> return Ignore
        Leaf (KidContent p s m) | removed_mcid removed p s m -> return Drop
        Leaf (KidObject _ o) | IS.member o (removed_objects removed) -> return Drop
        Leaf _ -> return Keep
        Element n d -> do
          when (depth <= 0) $ failed (too_deep limits)
          r <- prune_kids (depth - 1) page d
          case r of
            Same -> return Keep
            New [] -> do
              forM_ n $ \m -> modify' (\(g, gone) -> (g, IS.insert m gone))
              return Drop
            New kept -> do
              k_v <- with_file (\g -> new_kids g d kept)
              replaced <$> rewrite v (\g -> modifyDict g v (M.insert (key "K") k_v))

-- | Set an entry of /StructTreeRoot
set_root :: String -> Value -> PdfFile -> PdfFile
set_root k x f = case structure_root f of
  Nothing -> f
  Just (catalog, root_v, _) ->
    let (root_v', g) = modifyDict f root_v (M.insert (key k) x)
    in case root_v of
         Ref _ _ -> g
         _ -> modifyObject catalog (M.insert (key "StructTreeRoot") root_v') g

-- | The new /K of an element: in the array object of /K when it has one
new_kids :: PdfFile -> Dict -> [Value] -> (Value, PdfFile)
new_kids f d kept = case look "K" d of
  Just v | Just _ <- asArray f v -> modifyArray f v (const kept)
  _ -> case kept of
    [x] -> (x, f)
    xs -> (Array xs, f)

-- | /ParentTree and /IDTree without the removed content and elements.
-- After the limits, the arguments are the removed content, the file
-- before the change, and the /StructTreeRoot. The state has the file
-- after the pruning of the kids, and the removed elements. See Note
-- [Structure of a file]
prune_trees :: Limits -> Removed -> PdfFile -> Dict -> Pruning ()
prune_trees limits removed before root = do
  (f0, gone) <- get
  let gone_ref v = case v of
        Ref n _ -> IS.member n gone
        _ -> False
      -- the key of an owner of MCIDs (/StructParents)
      owner_key n = case resolveValue f0 <$> (objectDict f0 n >>= look "StructParents") of
        Just (Integer k) -> Just k
        _ -> Nothing
      mcid_keys = M.fromListWith IS.union [ (k, ms) | (n, ms) <- IM.toList (removed_mcids removed), Just k <- [owner_key n] ]
      form_keys = Set.fromList [ k | n <- IS.toList (removed_streams removed), Just k <- [owner_key n] ]
      -- the keys of the removed annotations and XObjects (/StructParent)
      object_keys = Set.fromList
        [ k | n <- IS.toList (removed_objects removed)
            , Just (Integer k) <- [resolveValue before <$> (objectDict before n >>= look "StructParent")] ]
      -- an entry of /ParentTree
      entry k v
        | Set.member k object_keys || gone_ref v = return Drop
        | otherwise = do
            xs_m <- gets (\(f, _) -> asArray f v)
            case xs_m of
              Nothing -> return Keep
              Just xs -> do
                once "/ParentTree" v
                let ms = M.findWithDefault IS.empty k mcid_keys
                    all_gone = Set.member k form_keys
                    hit i x = x /= Null && (all_gone || IS.member i ms || gone_ref x)
                if not (or (zipWith hit [0 ..] xs)) then return Keep
                  else replaced <$> rewrite v (\g -> modifyArray g v (zipWith (\i x -> if hit i x then Null else x) [0 ..]))
      -- a node of /ParentTree
      node depth v
        | depth <= (0 :: Int) = failed (too_deep limits)
        | otherwise = do
            d_m <- gets (\(f, _) -> asDict f v)
            case d_m of
              Nothing -> return Same
              Just d -> do
                mapM_ (once "/ParentTree") (v : [ x | Just x <- [look "Nums" d, look "Kids" d] ])
                f <- gets fst
                nums_c <- maybe (return Same) (leaf d) (look "Nums" d >>= asArray f)
                f1 <- gets fst
                kids_c <- case look "Kids" d of
                  Just kids_v | Just kids <- asArray f1 kids_v -> do
                    rs <- mapM (node (depth - 1)) kids
                    if all is_same rs then return Same
                      else rewrite kids_v (\g -> modifyArray g kids_v (const (zipWith changed kids rs)))
                  _ -> return Same
                let d' = case kids_c of
                      Same -> changed d nums_c
                      New kids_v' -> M.insert (key "Kids") kids_v' (changed d nums_c)
                if is_same nums_c && is_same kids_c then return Same
                  else rewrite v (\g -> modifyDict g v (const d'))
      -- a leaf: its /Nums and its /Limits. A leaf with no entry keeps its
      -- /Limits, which a reader can need to search the tree. The values
      -- after the last pair of a key and a value stay
      leaf d nums = do
        let pairs (Integer k : x : rest) = let (ps, after_pairs) = pairs rest in ((k, x) : ps, after_pairs)
            pairs rest = ([], rest)
            (old, tail_values) = pairs nums
        results <- forM old (uncurry entry)
        if unchanged results then return Same else do
          let new = [ (k, y) | ((k, x), r) <- zip old results, Just y <- [pruned x r] ]
              nums' = concat [ [Integer k, x] | (k, x) <- new ] ++ tail_values
              nums_v = fromMaybe (Array []) (look "Nums" d)
              new_limits = case map fst new of
                keys@(_ : _) | M.member (key "Limits") d -> Just (Array [Integer (minimum keys), Integer (maximum keys)])
                _ -> Nothing
          nums_c <- rewrite nums_v (\g -> modifyArray g nums_v (const nums'))
          return $ case (nums_c, new_limits) of
            (Same, Nothing) -> Same
            _ -> New (maybe id (M.insert (key "Limits")) new_limits (M.insert (key "Nums") (changed nums_v nums_c) d))
      -- the entries of /IDTree
      names depth v
        | depth <= (0 :: Int) = failed (too_deep limits)
        | otherwise = do
            d_m <- gets (\(f, _) -> asDict f v)
            case d_m of
              Nothing -> return []
              Just d -> do
                mapM_ (once "/IDTree") (v : [ x | Just x <- [look "Names" d, look "Kids" d] ])
                f <- gets fst
                let pairs (String n : x : rest) = (n, x) : pairs rest
                    pairs _ = []
                below <- mapM (names (depth - 1)) (fromMaybe [] (look "Kids" d >>= asArray f))
                return (maybe [] pairs (look "Names" d >>= asArray f) ++ concat below)
  forM_ (look "ParentTree" root) $ \v -> do
    c <- node (limitDepth limits) v
    case c of
      Same -> return ()
      New v' -> modify' (\(f, s) -> (set_root "ParentTree" v' f, s))
  -- /IDTree, as one leaf without the removed elements
  case look "IDTree" root of
    Just v | not (IS.null gone) -> do
      entries <- names (limitDepth limits) v
      let kept = List.sortOn fst [ e | e@(_, x) <- entries, not (gone_ref x) ]
      when (length kept /= length entries) $
        modify' (\(f, s) -> (set_root "IDTree" (Dict (M.singleton (key "Names") (Array (concat [ [String n, x] | (n, x) <- kept ])))) f, s))
    _ -> return ()
