---------------------------------------------------------
-- |
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- The removal of a layer of a PDF file that is read, with the content
-- that is visible only with it.
---------------------------------------------------------
module Graphics.PDF.File.LayerRemoval
  ( removeLayer
  ) where

import qualified Codec.Compression.Zlib as Z
import Control.Monad (foldM, forM_, when)
import Control.Monad.State.Strict (StateT, execStateT, get, put, lift, modify')
import qualified Data.ByteString as S
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as L
import qualified Data.IntMap.Lazy as IML
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as List
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Monoid (Any(..))
import Control.Applicative ((<|>))
import Graphics.PDF.File.Common
import Graphics.PDF.File.Content
import Graphics.PDF.File.Layers
import Graphics.PDF.File.Object
import Graphics.PDF.File.Parse (Limits(..))
import Graphics.PDF.File.Structure (pruneStructure)
import Graphics.PDF.File.Write (largestNumber)
import Graphics.PDF.LowLevel.OptionalContent

-- Note [Removal of a layer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'removeLayer' removes the content that is visible only when the layer
-- is visible, then the layer:
--
-- * A file where a reference has another generation than its object is
--   refused. Viewers do not agree on such a reference: some read null
--   (PDF 32000-1, 7.3.10), some read the object. The removal reads null,
--   thus it would not clean the object, and a viewer of the second type
--   would show its hidden content when the layer is gone.
-- * A target (/OC) is hidden when it is the layer, or a condition (/OCMD)
--   that is false when the layer is off, for all the states of the other
--   layers (a hidden condition). A condition is evaluated with three
--   values (on, off, unknown): the layer is off, the other layers are
--   unknown.
-- * In each content stream: the marked-content sequences of a hidden
--   target, and the Do of an XObject whose /OC is a hidden target, are
--   removed (Note [Removal of hidden content] in Graphics.PDF.File.Content).
--   The streams are those of the pages (the streams of /Contents are read
--   as one, because a sequence can cross them), of the form XObjects and
--   their soft masks, of the tiling patterns, of the glyphs of Type 3
--   fonts, and of the appearances of the annotations that stay. One walk
--   of the resources finds them, each one with the chain of resource
--   dictionaries of its content (Note [Streams that resources use] in
--   Graphics.PDF.File.Content). The chain of an appearance ends with the
--   resources of the page of its annotation. The walk reads each object
--   one time for each kind of use, and it has no other limit.
-- * A sequence or a Do is removed when one dictionary of its chain gives
--   a hidden target for its name. Poppler uses the first dictionary of
--   the chain that has the name, but the removal does not use the order:
--   a viewer that reads another dictionary of the chain must not show the
--   hidden content. The walk gives the set of these names for each chain
--   ('hidden_names'), built one dictionary at a time, thus the work does
--   not grow as the square of the depth of nested forms. The names of a
--   dictionary object are found one time, also when many streams share
--   it, and the streams that share one /Resources object on one chain
--   share one set (Note [Streams that resources use] in
--   Graphics.PDF.File.Content).
-- * A stream that two places use in the same kind of use is cleaned one
--   time, with the chain of the first place. When only the chain of the
--   other place gives a hidden target for a name, a viewer shows this
--   content in the other place after the removal. The same occurs for a
--   form that the content of another form paints with a name that only an
--   outer dictionary has (Note [Streams that resources use] in
--   Graphics.PDF.File.Content).
-- * A stream that changes is compressed again with Flate. The new content
--   of a page goes in its first stream, or in a new stream when another
--   page, a resource or an appearance uses the first stream. The other
--   streams of /Contents leave the file, except the streams that another
--   page, a resource or an appearance uses.
-- * Each content is read with the resources of the file before the
--   removal: pages and streams can share resources, and their /Properties
--   change only after all the content is clean.
-- * An annotation whose /OC is a hidden target, or whose normal
--   appearance has only forms with such an /OC (one form, or one form for
--   each state), leaves /Annots.
-- * A /VE is read only when it is an array, as Poppler does: else the
--   condition is read with its /OCGs. A file with a condition that has
--   the layer (in /VE or in /OCGs), and whose /VE the removal cannot
--   read, is refused: a /VE with an operand that is not an OCG (for
--   example a reference to an object that does not exist), an array that
--   is not an operation, more than 50 nested arrays, or more than 10000
--   nodes. The removal would read such a condition with its /OCGs, or as
--   visible, but Poppler reads all the /VE: it reads an operand or an
--   array of the first two types, and a part that is deeper than 50
--   nested arrays, as true. For example, when X is not an OCG,
--   /VE [/And L X] is hidden when L is off, and its content would show
--   when L is gone. A condition can be an object, or a dictionary in
--   another value (for example in /Properties). The references of /OCGs
--   to objects that are not OCGs are ignored (PDF 32000-1, 8.11.2.2).
-- * A condition that has the layer, and that is not hidden, is written
--   again with the layer replaced by "off": an object, or a dictionary in
--   another value. When it is then always true, its /OCGs, /P and /VE
--   are removed: a condition without /OCGs has no effect (PDF 32000-1,
--   8.11.2.2). Poppler hides a condition whose /OCGs is empty. An array
--   object that conditions share is read one time.
-- * The entries of /Properties that refer to a hidden target are
--   removed, the references to the layer leave /OCProperties (its
--   children in a panel take its place), and the OCG is removed.
-- * The structure tree loses the kids that refer to the removed content
--   (its MCIDs), to the removed annotations, to the XObjects whose own
--   /OC is a hidden target, and to the streams that only these XObjects
--   and annotations use. The elements that become empty leave the
--   tree, and /ParentTree and /IDTree lose their entries. See
--   Note [Structure of a file] in Graphics.PDF.File.Structure.


data Tri = On | Off | Unknown deriving (Eq, Show)

and3, or3 :: [Tri] -> Tri
and3 xs
  | Off `elem` xs = Off
  | all (== On) xs = On
  | otherwise = Unknown
or3 xs
  | On `elem` xs = On
  | all (== Off) xs = Off
  | otherwise = Unknown

not3 :: Tri -> Tri
not3 On = Off
not3 Off = On
not3 Unknown = Unknown

-- | An expression of a condition, with: its value when the layer is off
-- and the other layers are not known; whether it has the layer; its
-- number of nodes. These are calculated one time for each part of the
-- expression
data Expr = Expr
  { expr :: LayerExpr Int
  , expr_state :: Tri
  , expr_layer :: Bool
  , expr_size :: Int
  }

-- | What the removal needs of a condition (OCMD): is it hidden, is it
-- refused, and its expression when it is written again (it has the layer
-- and it is not hidden). A condition that refers to no OCG has no effect:
-- it is visible
data Condition = Condition
  { condition_hidden :: !Bool
  , condition_refused :: !Bool
  , condition_rewrite :: !(Maybe Expr)
  }

-- | The conditions (OCMD) of a file, for a layer (the first argument):
-- the reading of a dictionary whose /Type is /OCMD, else Nothing. A
-- condition is refused when it has the layer (in /VE or in /OCGs) and a
-- /VE that the removal cannot read: a part that is not an expression of
-- OCGs, more than 50 nested arrays, or more than 10000 nodes. See Note
-- [Removal of a layer]. Conditions can share array objects: one result of
-- @conditions layer file@ reads each array object one time, for /OCGs,
-- and for each depth of /VE. Thus use one result for all the conditions
-- of a file
conditions :: Int -> PdfFile -> Dict -> Maybe Condition
conditions layer f = \d -> if not (is_ocmd d) then Nothing else
  let ve_value = ve_of d
      ve_expr = ve_value >>= visibility max_depth
      ocgs = ocgs_condition d
      e = ve_expr <|> ocgs
      hidden = maybe False ((== Off) . expr_state) e
  in Just Condition
       { condition_hidden = hidden
       , condition_refused = case ve_value of
           Just v | isNothing ve_expr -> maybe False expr_layer ocgs || reaches v
           _ -> False
       , condition_rewrite = case e of
           Just x | expr_layer x, not hidden -> Just x
           _ -> Nothing
       }
  where
    is_ocmd = hasName f "Type" "OCMD"
    is_ocg = isOcg f
    -- a /VE is read only when it is an array, as Poppler does: else /OCGs
    ve_of d = case look "VE" d of
      Just v | isJust (asArray f v) -> Just v
      _ -> Nothing
    ocgs_condition d = case look "OCGs" d of
        Just v@(Ref _ _) -> case refObject f v of
          Just (n, Plain (Array _)) -> IML.lookup n ocg_arrays >>= ($ policy)
          Just (n, _) | is_ocg n -> policy_expr [n] policy
          _ -> Nothing
        v -> policy_expr (filter is_ocg (references f v)) policy
      where
        policy = case resolveValue f <$> look "P" d of
          Just (Name p) | Just q <- policyFromName (C.unpack p) -> q
          _ -> AnyOn
    -- the references to OCGs: the other ones are ignored (PDF 32000-1,
    -- 8.11.2.2)
    ocg_arrays = IML.mapMaybe (\(_, o) -> case o of
                   Plain (Array xs) -> Just (policies [ n | Just n <- map (refNumber f) xs, is_ocg n ])
                   _ -> Nothing) (pdfObjects f)
    -- the condition of each policy for these OCGs, each one calculated
    -- one time
    policies ns =
      let any_on = policy_expr ns AnyOn
          all_on = policy_expr ns AllOn
          any_off = policy_expr ns AnyOff
          all_off = policy_expr ns AllOff
      in \p -> case p of
           AnyOn -> any_on
           AllOn -> all_on
           AnyOff -> any_off
           AllOff -> all_off
    policy_expr ns p
      | null ns = Nothing
      | otherwise = Just $ case p of
          AnyOn -> operation LayerOr or3 (map leaf ns)
          AllOn -> operation LayerAnd and3 (map leaf ns)
          AnyOff -> operation LayerOr or3 (map (negation . leaf) ns)
          AllOff -> operation LayerAnd and3 (map (negation . leaf) ns)
    leaf n = Expr (LayerOn n) (if n == layer then Off else Unknown) (n == layer) 1
    negation e = Expr (LayerNot (expr e)) (not3 (expr_state e)) (expr_layer e) (1 + expr_size e)
    operation make combine es =
      Expr (make (map expr es)) (combine (map expr_state es)) (any expr_layer es) (1 + sum (map expr_size es))
    -- a visibility expression has 50 nested arrays and 10000 nodes at
    -- most. Nothing: the removal cannot read the expression. The array
    -- objects can be shared: the expression of each one, at each depth, is
    -- calculated one time
    max_depth = 51 :: Int
    visibility depth v
      | depth <= 0 = Nothing
      | otherwise = case v of
          Array xs -> array_visibility depth xs
          Ref _ _ -> case refObject f v of
            Just (n, Plain (Array _)) -> case drop (depth - 1) (IML.findWithDefault [] n ve_arrays) of
              e : _ -> e
              [] -> Nothing
            Just (n, _) | is_ocg n -> Just (leaf n)
            _ -> Nothing
          _ -> Nothing
    ve_arrays = IML.mapMaybe (\(_, o) -> case o of
                  Plain (Array xs) -> Just [ array_visibility k xs | k <- [1 .. max_depth] ]
                  _ -> Nothing) (pdfObjects f)
    array_visibility depth xs = bounded =<< case xs of
      [Name op, x] | op == key "Not" -> negation <$> visibility (depth - 1) x
      Name op : ys@(_ : _)
        | op == key "And" -> operation LayerAnd and3 <$> mapM (visibility (depth - 1)) ys
        | op == key "Or" -> operation LayerOr or3 <$> mapM (visibility (depth - 1)) ys
      _ -> Nothing
    bounded e = if expr_size e > 10000 then Nothing else Just e
    -- a /VE that the removal cannot read refers to the layer, at any
    -- depth: the array objects that reach the layer are found one time,
    -- with a walk back from the layer
    reaches v = case v of
      Ref _ _ -> maybe False (\n -> n == layer || IS.member n reaching) (refNumber f v)
      Array xs -> any reaches xs
      _ -> False
    reaching = walk_back IS.empty [layer]
    walk_back seen todo = case todo of
      [] -> seen
      n : rest ->
        let new = IS.difference (IM.findWithDefault IS.empty n containers) seen
        in walk_back (IS.union seen new) (IS.toList new ++ rest)
    -- the array objects that refer to each object
    containers = IM.fromListWith IS.union
      [ (m, IS.singleton n) | (n, (_, Plain (Array xs))) <- IM.toList (pdfObjects f), m <- refs_in xs ]
    refs_in = concatMap $ \x -> case x of
      Ref _ _ -> maybe [] pure (refNumber f x)
      Array ys -> refs_in ys
      _ -> []

-- | The expression with the layer off: a constant, or an expression
-- without the layer
without_layer :: Int -> LayerExpr Int -> Either Bool (LayerExpr Int)
without_layer layer e = case e of
  LayerOn n -> if n == layer then Left False else Right (LayerOn n)
  LayerNot x -> either (Left . not) (Right . LayerNot) (without_layer layer x)
  LayerAnd xs -> combine False LayerAnd (map (without_layer layer) xs)
  LayerOr xs -> combine True LayerOr (map (without_layer layer) xs)
  where
    -- 'absorbing' is the constant that decides the result (False for And)
    combine absorbing make rs
      | Left absorbing `elem` rs = Left absorbing
      | otherwise = case [ x | Right x <- rs ] of
          [] -> Left (not absorbing)
          [x] -> Right x
          xs -> Right (make xs)

-- | The OCMD of an expression, with the keys of the old OCMD that are not
-- the condition
ocmd_dict :: PdfFile -> Dict -> LayerExpr Int -> Dict
ocmd_dict f old e =
  let base = foldr M.delete old (map key ["OCGs", "P", "VE"])
      ocgs = Array (map (reference f) (nubInts (foldr (:) [] e)))
  in case conditionPolicy e of
       Just p -> M.insert (key "OCGs") ocgs (M.insert (key "P") (Name (key (policyName p))) base)
       Nothing -> M.insert (key "OCGs") ocgs (M.insert (key "VE") (ve e) base)
  where
    ve x = case x of
      LayerOn n -> reference f n
      LayerNot y -> Array [Name (key "Not"), ve y]
      LayerAnd ys -> Array (Name (key "And") : map ve ys)
      LayerOr ys -> Array (Name (key "Or") : map ve ys)

-- | The file with each condition that has the layer, and that is not
-- hidden, written again without the layer: a condition object, or a
-- condition in another value. And: does a condition of the file have a
-- /VE (the file then needs PDF 1.6). The second argument reads a
-- condition ('conditions'), and the third one gives the reading of each
-- condition object. Only the objects that have a condition are copied.
-- See Note [Removal of a layer]
rewrite_conditions :: Int -> (Dict -> Maybe Condition) -> IM.IntMap Condition -> PdfFile -> (PdfFile, Bool)
rewrite_conditions layer condition objects f = (f {pdfObjects = IM.union changed (pdfObjects f)}, uses_ve)
  where
    (uses_ve, changed) = IM.foldlWithKey' change (False, IM.empty) (pdfObjects f)
    change (ve, acc) n (gen, o) =
      let (Any ve', o') = rewrite_object n o
          ve'' = ve || ve'
          -- a new object is made in full
          acc' = maybe acc (\x -> force_object x `seq` IM.insert n (gen, x) acc) o'
      in ve'' `seq` acc' `seq` (ve'', acc')
    force_object o = case o of
      Plain v -> force_value v
      Stream d _ -> force_value (Dict d)
    force_value v = case v of
      Array xs -> foldr (\x rest -> force_value x `seq` rest) () xs
      Dict d -> M.foldr (\x rest -> force_value x `seq` rest) () d
      _ -> v `seq` ()
    ve_key = key "VE"
    condition_keys = map key ["OCGs", "P", "VE"]
    -- Nothing: the value does not change. An object with no condition is
    -- only read
    rewrite_object n o = case o of
      Plain (Dict d) | Just c <- IM.lookup n objects -> fmap Plain <$> rewrite_ocmd d (condition_rewrite c)
      Plain v | has_condition v -> fmap Plain <$> rewrite_value v
      Stream d s | has_condition (Dict d) -> fmap (`Stream` s) <$> rewrite_dict d
      _ -> (mempty, Nothing)
    has_condition v = case v of
      Dict d -> isJust (condition d) || M.foldr (\x rest -> has_condition x || rest) False d
      Array xs -> any has_condition xs
      _ -> False
    rewrite_value v = case v of
      Dict d
        | Just c <- condition d -> rewrite_ocmd d (condition_rewrite c)
        | otherwise -> fmap Dict <$> rewrite_dict d
      Array xs -> fmap Array <$> rewrite_list xs
      _ -> (mempty, Nothing)
    rewrite_ocmd d r = case r of
      -- the new condition is made in full when it is made, not after the
      -- whole object: the reading of each condition is then released. The
      -- conditions in its other values are written again first ('without'
      -- writes /OCGs, /P and /VE again)
      Just e -> let rest = foldr M.delete d condition_keys
                    (Any a, d_changed) = rewrite_dict rest
                    new = without e (fromMaybe rest d_changed)
                in a `seq` force_value (Dict new) `seq` (Any (M.member ve_key new || a), Just (Dict new))
      Nothing -> let (a, d_changed) = rewrite_dict d in (Any (M.member ve_key d) <> a, Dict <$> d_changed)
    rewrite_dict d = (\changed_values -> if M.null changed_values then Nothing else Just (M.union changed_values d))
      <$> M.traverseMaybeWithKey (const rewrite_value) d
    rewrite_list xs = (\rs -> if all isNothing rs then Nothing else Just (zipWith fromMaybe xs rs))
      <$> traverse rewrite_value xs
    -- when the condition is then always true, it gets no /OCGs: it then
    -- has no effect (PDF 32000-1, 8.11.2.2)
    without e d = case without_layer layer (expr e) of
      Right e' -> ocmd_dict f d e'
      Left _ -> foldr M.delete d condition_keys

-- | The removal changes the file
type Remove = StateT PdfFile (Either String)

-- | What the layer hides: the hidden targets (values of /OC: a reference
-- to the layer or to a hidden condition, or a direct hidden condition),
-- and the XObjects whose own /OC is a hidden target. The removal and the
-- pruning of the structure tree use the same set of XObjects. See Note
-- [Removal of a layer]
data Hide = Hide
  { hide_target :: Value -> Bool
  , hide_xobjects :: IS.IntSet
  }

-- | Remove a layer and the content that is visible only when it is
-- visible, and keep the structure tree correct. The first argument gives
-- the limits of the decoded streams ('limitStream'), of the depth of the
-- values and of the structure tree ('limitDepth'), and of the number of
-- kids of the tree and of the values that the pruning of the tree reads
-- in the resources ('limitObjects'). It refuses a file where a reference
-- has another generation than its object, and a file with a condition
-- that has the layer and a /VE that it cannot read. See Note [Removal of a
-- layer]
removeLayer :: Limits -> Int -> PdfFile -> Either String PdfFile
removeLayer limits layer f0 = do
  layerCheck f0 layer
  layers <- readLayers f0
  let -- one reader for all the conditions: it reads each shared array
      -- one time. Each condition object is read one time
      condition0 = conditions layer f0
      -- (the strict map makes each reading now: it then does not keep
      -- its dictionary)
      readings = IM.mapMaybe (\(_, o) -> case o of
                                Plain (Dict d) -> condition0 d
                                _ -> Nothing) (pdfObjects f0)
      hidden_ocmds = IM.keysSet (IM.filter condition_hidden readings)
      hidden_target v = case v of
        Ref n g -> exists f0 n g && (n == layer || IS.member n hidden_ocmds)
        Dict d -> maybe False condition_hidden (condition0 d)
        _ -> False
      hide = Hide hidden_target (IS.fromList
        [ n | (n, (_, Stream d _)) <- IM.toList (pdfObjects f0), Just oc <- [look "OC" d], hidden_target oc ])
      pages = map fst (pdfPages f0)
      -- how many pages use each content stream
      content_uses = IM.fromListWith (+) [ (n, 1 :: Int) | p <- pages, Just d <- [objectDict f0 p], n <- contentStreams f0 d ]
      -- the /Annots of the pages, each array object one time
      annots = [ PageAnnots p v xs (filter (not . hidden_annotation hide f0) xs)
               | (p, v) <- pageAnnots f0 pages, let xs = fromMaybe [] (asArray f0 v) ]
      -- the streams that the resources of the pages and the appearances
      -- of the annotations that stay use. An appearance has the resources
      -- of its page outside its own
      starts = shownStarts f0 pages [ (resourcesOwner f0 (annots_page a), annotationAppearances f0 (annots_kept a)) | a <- annots ]
  -- a reference of another generation, or a condition with the layer
  -- whose /VE the removal cannot read: viewers do not agree on them
  forM_ (file_refusal f0 readings condition0) Left
  -- the walk reads each object one time for each use: no other limit
  let (used, holders) = fromMaybe ([], IM.empty) (resourceStreams (hidden_names hide f0) maxBound f0 IS.empty starts)
      -- the hidden names of the resources of each page: those of the
      -- object that has them
      page_names p = maybe mempty (\o -> IM.findWithDefault mempty o holders) (resourcesOwner f0 p)
      used_set = IS.fromList (map usedObject used)
      -- another page, a resource or an appearance uses the stream
      shared_stream n = IM.findWithDefault 0 n content_uses > 1 || IS.member n used_set
      -- the /Properties of the objects that have the resources of the
      -- pages, of the Type 3 fonts and of the used streams, each one time
      properties = Set.fromList [ t | o <- IM.keys holders ++ map usedObject used
                                    , Just r <- [objectDict f0 o >>= look "Resources"]
                                    , Just t <- [properties_target f0 o r] ]
  f1 <- flip execStateT f0 $ do
    mapM_ (clean_page limits hide f0 page_names shared_stream) pages
    mapM_ (clean_used limits hide) used
    mapM_ clean_annots annots
    -- the /Properties after all the content
    mapM_ (clean_properties hide) (Set.toList properties)
  -- the conditions that have the layer, and that are not hidden. The
  -- cleaning does not change the values that the conditions read: one
  -- reader for the two files
  let (f2, uses_ve) = rewrite_conditions layer condition0 readings f1
  -- the layer leaves /OCProperties
  let without l = l
        { fileLayers = [ x | x@(n, _, _) <- fileLayers l, n /= layer ]
        , filePanel = remove_item <$> filePanel l
        , fileRadioGroups = filter (not . null) (map (filter (/= layer)) (fileRadioGroups l))
        , fileConfigs = [ c { configVisible = filter (/= layer) (configVisible c)
                            , configLocked = filter (/= layer) (configLocked c)
                            , configPanel = remove_item <$> configPanel c
                            , configRadioGroups = filter (not . null) (map (filter (/= layer)) (configRadioGroups c)) }
                        | c <- fileConfigs l ]
        }
      remove_item = concatMap item
      item (LayerEntry n kids)
        | n == layer = remove_item kids
        | otherwise = [LayerEntry n (remove_item kids)]
      item (LayerLabel t kids) = [LayerLabel t (remove_item kids)]
  f3 <- remove_from_properties layer (without layers) f2
  let f3' = f3 {pdfObjects = IM.delete layer (pdfObjects f3)}
      -- a structure tree that the pruning cannot walk stays as it is
      f4 = either (const f3') id (pruneStructure limits (hide_xobjects hide) f0 f3')
  return f4 {pdfVersion = maximum ([pdfVersion f4] ++ [ (1, 6) | uses_ve ])}

-- | Write /OCProperties without the layer: the OCG is no longer in /OCGs,
-- in the arrays of /D and of the configurations, and in /AS
remove_from_properties :: Int -> FileLayers -> PdfFile -> Either String PdfFile
remove_from_properties layer new f = do
  (cat, ocp_value) <- ocProperties f
  case ocp_value of
    Nothing -> return f
    Just ocp_v -> do
      let drop_ref =filter (\v -> case v of Ref n _ -> n /= layer; _ -> True)
          (ocgs_v, f1) = case asDict f ocp_v >>= look "OCGs" of
            Just v -> modifyArray f v drop_ref
            Nothing -> (Array [], f)
          (ocp1, f2) = modifyDict f1 ocp_v (M.insert (key "OCGs") ocgs_v)
          -- the configurations, /D: their arrays without the layer
          clean_config g c = M.mapWithKey (clean_key g) c
          clean_key g k v
            | k `elem` map key ["ON", "OFF", "Locked"] = Array (drop_ref (fromMaybe [] (asArray g v)))
            | k == key "RBGroups" = Array [ Array (drop_ref (fromMaybe [] (asArray g x))) | x <- fromMaybe [] (asArray g v) ]
            | k == key "AS" = Array [ Dict (M.adjust (\o -> Array (drop_ref (fromMaybe [] (asArray g o)))) (key "OCGs") a)
                                    | x <- fromMaybe [] (asArray g v), Just a <- [asDict g x] ]
            | otherwise = v
          d_v = fromMaybe (Dict M.empty) (asDict f2 ocp1 >>= look "D")
          (d_v', f3) = modifyDict f2 d_v $ \d ->
            maybe (M.delete (key "Order")) (M.insert (key "Order") . Array . orderValues f2) (filePanel new)
              (clean_config f2 d)
          (ocp2, f4) = modifyDict f3 ocp1 (M.insert (key "D") d_v')
          configs = fromMaybe [] (asDict f4 ocp2 >>= look "Configs" >>= asArray f4)
          -- the configurations that 'readLayers' read are the dictionaries
          -- of /Configs, in their order; the other values stay
          config_value (g, cs) v = case (asDict g v, cs) of
            (Just _, c : rest) ->
              let (v', g') = modifyDict g v (\d -> maybe (M.delete (key "Order")) (M.insert (key "Order") . Array . orderValues g)
                                                     (configPanel c) (clean_config g d))
              in ((g', rest), v')
            _ -> ((g, cs), v)
          ((f5, _), config_values) = List.mapAccumL config_value (f4, fileConfigs new) configs
          (ocp3, f6)
            | null configs = (ocp2, f5)
            | otherwise = modifyDict f5 ocp2 (M.insert (key "Configs") (Array config_values))
      return (modifyObject cat (M.insert (key "OCProperties") ocp3) f6)

-- | The first value of the file (in the trailer or in an object) that
-- makes the removal refuse the file: a reference to an object of another
-- generation, or a refused condition (OCMD). The second argument gives
-- the reading of each condition object, and the third one reads another
-- condition ('conditions'). One walk reads all the values
file_refusal :: PdfFile -> IM.IntMap Condition -> (Dict -> Maybe Condition) -> Maybe String
file_refusal f objects condition = listToMaybe [ p holder | (holder, ps) <- holders, p <- ps ]
  where
    holders = ("the trailer", problems (M.elems (pdfTrailer f)))
      : [ ("the object " ++ show m, object_problems m o) | (m, (_, o)) <- IM.toList (pdfObjects f) ]
    object_problems m o = case o of
      Plain (Dict d) | Just c <- IM.lookup m objects -> [ condition_text | condition_refused c ] ++ problems (M.elems d)
      Plain v -> problems [v]
      Stream d _ -> problems [Dict d]
    -- the problems of the values and of the values in them, in order. A
    -- text is made only for the first problem
    problems vs = [ p | v <- foldr values [] vs, Just p <- [problem v] ]
    values v rest = v : case v of
      Array xs -> foldr values rest xs
      Dict d -> foldr values rest (M.elems d)
      _ -> rest
    problem v = case v of
      Ref n gen | other n gen -> Just $ \holder ->
        holder ++ " refers to " ++ show n ++ " " ++ show gen ++ " R, but the generation of the object " ++ show n ++ " is not " ++ show gen
      Dict d | Just c <- condition d, condition_refused c -> Just condition_text
      _ -> Nothing
    condition_text holder = holder ++ " has a condition (OCMD) that has the layer, and whose /VE the removal cannot read"
    other n gen = case IM.lookup n (pdfObjects f) of
      Just (gen', _) -> gen /= gen'
      Nothing -> False

-- | Remove the hidden content of a page. The third argument is the file
-- before the removal: the content is read in it. The fourth argument
-- gives the hidden names of the resources of a page. The fifth argument
-- tells if another page, a resource or an appearance uses a stream: the
-- removal does not change or delete such a stream. See Note [Removal of a
-- layer]
clean_page :: Limits -> Hide -> PdfFile -> (Int -> HiddenNames) -> (Int -> Bool) -> Int -> Remove ()
clean_page limits hide f0 page_names shared_stream p = forM_ (objectDict f0 p) $ \page -> do
  (contents, joined) <- lift (pageContent (limitStream limits) f0 page)
  result <- lift (remove_hidden limits hide (page_names p) joined)
  case (result, contents) of
    (Just new, first : others) -> do
      g <- get
      -- the first stream gets the content, when it is not shared: else a
      -- new stream
      let shared = shared_stream first
          target = if shared then largestNumber g + 1 else first
          g1 | shared = g {pdfObjects = IM.insert target (0, Stream M.empty S.empty) (pdfObjects g)}
             | otherwise = g
          g2 = modifyObject p (M.insert (key "Contents") (reference g1 target)) (replace_data target new g1)
          -- the other streams that are not shared
          others_alone = [ n | n <- others, n /= first, not (shared_stream n) ]
      put g2 {pdfObjects = foldr IM.delete (pdfObjects g2) others_alone}
    _ -> return ()

-- | The /Annots of a page
data PageAnnots = PageAnnots
  { annots_page :: Int -- ^ The object number of the page
  , annots_value :: Value -- ^ The /Annots value
  , annots_all :: [Value] -- ^ Its annotations
  , annots_kept :: [Value] -- ^ The annotations that stay
  }

-- | Remove the hidden annotations from the /Annots of a page
clean_annots :: PageAnnots -> Remove ()
clean_annots a =
  when (length (annots_kept a) /= length (annots_all a)) $ modify' $ \g ->
    let (v', g') = modifyArray g (annots_value a) (const (annots_kept a))
    in modifyObject (annots_page a) (M.insert (key "Annots") v') g'

-- | An annotation whose /OC is hidden, or whose normal appearance has only
-- hidden forms (one form, or one form for each state)
hidden_annotation :: Hide -> PdfFile -> Value -> Bool
hidden_annotation hide f v = case asDict f v of
  Just a -> maybe False (hide_target hide) (look "OC" a) || hidden_appearance a
  Nothing -> False
  where
    hidden_appearance a = case appearanceStreams f <$> (look "AP" a >>= asDict f >>= look "N") of
      Just forms@(_ : _) -> all (`IS.member` hide_xobjects hide) forms
      _ -> False

-- | Remove the hidden content of a stream that resources use (see
-- 'resourceStreams'). Its hidden names come from the resources of the
-- file before the removal
clean_used :: Limits -> Hide -> UsedStream HiddenNames -> Remove ()
clean_used limits hide u = forM_ (usedContent u) $ \names -> do
  let n = usedObject u
  g <- get
  content <- lift (streamData (limitStream limits) g n)
  result <- lift (remove_hidden limits hide names content)
  forM_ result (modify' . replace_data n)

-- | The names of a chain of resource dictionaries that give a hidden
-- target in one dictionary of the chain: the names of /Properties, and
-- the names of /XObject (an XObject whose /OC is a hidden target). A
-- viewer can read any dictionary of the chain, thus a name is hidden when
-- one dictionary hides it. See Note [Streams that resources use] in
-- Graphics.PDF.File.Content
data HiddenNames = HiddenNames
  { hidden_properties :: Set.Set S.ByteString
  , hidden_xobject_names :: Set.Set S.ByteString
  }

-- | The names of a chain: the names of its dictionaries
instance Semigroup HiddenNames where
  HiddenNames a b <> HiddenNames c d = HiddenNames (Set.union a c) (Set.union b d)

instance Monoid HiddenNames where
  mempty = HiddenNames Set.empty Set.empty

-- | The key of a step of the hidden names of a resource dictionary (see
-- 'resourceStreams'): the dictionary object, or its /Properties, or its
-- /XObject
data NamesKey = PropertiesKey PartKey | XObjectKey PartKey deriving (Eq, Ord)

-- | What the hidden names of a /Properties or /XObject depend on: the
-- dictionary object, or the resources object that has the dictionary, or
-- else the names (a dictionary in another value, or no dictionary)
data PartKey = PartObject Int | PartIn Int | PartNames (Set.Set S.ByteString) deriving (Eq, Ord)

-- | The hidden names of a resource dictionary, or of a reference to it,
-- as steps for 'resourceStreams': one for /Properties and one for
-- /XObject. The step of a part that is a dictionary object comes first:
-- many chains can then share it, and the step of a part that is a
-- dictionary in the value adds only its own names. The steps of a
-- dictionary object are calculated one time, also when many streams
-- share it
hidden_names :: Hide -> PdfFile -> Value -> [(NamesKey, HiddenNames)]
hidden_names hide f v = case v of
  Ref _ _ -> fromMaybe [] (refNumber f v >>= flip IML.lookup steps_memo)
  _ -> maybe [] (dict_steps Nothing) (asDict f v)
  where
    -- the steps of a resource dictionary, in the object (the first
    -- argument) or in another value
    dict_steps holder d =
      let (pk, ps) = part holder property_names properties_memo (look "Properties" d)
          (xk, xs) = part holder xobject_names xobjects_memo (look "XObject" d)
          steps = [ (pk, (PropertiesKey pk, HiddenNames ps Set.empty)), (xk, (XObjectKey xk, HiddenNames Set.empty xs)) ]
          shared k = case k of
            PartObject _ -> True
            _ -> False
      in [ step | (k, step) <- steps, shared k ] ++ [ step | (k, step) <- steps, not (shared k) ]
    -- the names of a /Properties or /XObject value: a dictionary, or a
    -- reference to a dictionary object
    part holder direct memo w = case w of
      Just r@(Ref _ _) | Just n <- refNumber f r -> (PartObject n, IML.findWithDefault Set.empty n memo)
      Just (Dict e) -> let ns = direct e in (maybe (PartNames ns) PartIn holder, ns)
      _ -> (PartNames Set.empty, Set.empty)
    -- the names whose value is a hidden target, or an XObject whose /OC
    -- is a hidden target
    property_names = M.keysSet . M.filter (hide_target hide)
    xobject_names = M.keysSet . M.filter (maybe False (`IS.member` hide_xobjects hide) . refNumber f)
    -- a lazy value for each dictionary object: each one is calculated
    -- when it is first used
    memo_of g = IML.mapMaybe (\(_, o) -> case o of
                                Plain (Dict d) -> Just (g d)
                                _ -> Nothing) (pdfObjects f)
    steps_memo = IML.mapMaybeWithKey (\n (_, o) -> case o of
                                         Plain (Dict d) -> Just (dict_steps (Just n) d)
                                         _ -> Nothing) (pdfObjects f)
    properties_memo = memo_of property_names
    xobjects_memo = memo_of xobject_names

-- | The content without its hidden content, or Nothing. The third
-- argument is the hidden names of the resources of the content
remove_hidden :: Limits -> Hide -> HiddenNames -> S.ByteString -> Either String (Maybe S.ByteString)
remove_hidden limits hide names content = do
  ops <- contentOperations (limitDepth limits) content
  let hidden = Hidden
        { hiddenSequence = \operands -> case operands of
            [Name tag, Name n] -> tag == key "OC" && Set.member n (hidden_properties names)
            -- an inline dictionary of properties
            [Name tag, d@(Dict _)] -> tag == key "OC" && hide_target hide d
            _ -> False
        , hiddenXObject = (`Set.member` hidden_xobject_names names)
        }
  removeHiddenContent hidden content ops

-- | Replace the data of a stream, compressed with Flate
replace_data :: Int -> S.ByteString -> PdfFile -> PdfFile
replace_data n new f = f {pdfObjects = IM.adjust change n (pdfObjects f)}
  where
    -- a copy: the result of zlib is a part of a larger buffer
    compressed = S.copy (L.toStrict (Z.compress (L.fromStrict new)))
    change (gen, Stream d _) =
      let d' = M.insert (key "Filter") (Name (key "FlateDecode"))
             . M.insert (key "Length") (Integer (fromIntegral (S.length compressed)))
             . flip (foldr M.delete) (map key ["DecodeParms", "DL"])
             $ d
      in (gen, Stream d' compressed)
    change other = other

-- | Where the cleaning of /Properties writes, for the resources (the
-- third argument) of an object (the second argument): an object, and the
-- keys to its /Properties dictionary. Nothing: no /Properties
properties_target :: PdfFile -> Int -> Value -> Maybe (Int, [S.ByteString])
properties_target f owner r = asDict f r >>= \rd -> case look "Properties" rd of
  Just p@(Ref _ _) -> (\n -> (n, [])) <$> refNumber f p
  Just (Dict _) -> case r of
    Ref _ _ -> (\n -> (n, [key "Properties"])) <$> refNumber f r
    _ -> Just (owner, [key "Resources", key "Properties"])
  _ -> Nothing

-- | Remove the entries of a /Properties dictionary ('properties_target')
-- that refer to a hidden target
clean_properties :: Hide -> (Int, [S.ByteString]) -> Remove ()
clean_properties hide (n, path) = do
  f <- get
  -- the file changes only when /Properties has a hidden entry
  let props = objectDict f n >>= \d -> foldM (\e k -> case M.lookup k e of
                                                Just (Dict x) -> Just x
                                                _ -> Nothing) d path
  when (maybe False (any (hide_target hide)) props) $
    put (modifyObject n (at_path path (M.filter (not . hide_target hide))) f)
  where
    at_path ks g d = case ks of
      [] -> g d
      k : rest -> M.adjust (\v -> case v of
                              Dict e -> Dict (at_path rest g e)
                              _ -> v) k d
