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
import Control.Monad (forM_, unless, when)
import Control.Monad.State.Strict (StateT, execStateT, gets, lift, modify')
import qualified Data.ByteString as S
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as L
import qualified Data.IntMap.Lazy as IML
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as List
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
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
--   fonts, and of the appearances of the annotations. Each stream is read
--   one time. A stream that changes is compressed again with Flate. The
--   new content of a page goes in its first stream, or in a new stream
--   when another page uses the first stream.
-- * An annotation whose /OC is a hidden target, or whose normal
--   appearance is a form with such an /OC, leaves /Annots.
-- * A condition that has the layer, and that is not hidden, is written
--   again with the layer replaced by "off". When it is then always true,
--   its /OCGs is empty, which makes it visible. The references of a
--   condition to objects that are not OCGs are ignored (PDF 32000-1,
--   8.11.2.2), and a visibility expression has a limit of 10000 nodes.
--   An array object that conditions share is read one time.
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

-- | The conditions (OCMD) of a file, for a layer (the first argument):
-- the expression of each OCMD. Nothing: the OCMD refers to no OCG, thus
-- it has no effect (it is visible). Conditions can share array objects: one
-- result of @conditions layer file@ reads each array object one time,
-- for /OCGs, and for each depth of /VE. Thus use one result for all the
-- conditions of a file
conditions :: Int -> PdfFile -> (Dict -> Maybe Expr)
conditions layer f = condition
  where
    condition d = case look "VE" d of
      Just ve | Just e <- visibility max_depth ve -> Just e
      _ -> case look "OCGs" d of
        Just v@(Ref _ _) -> case refObject f v of
          Just (n, Plain (Array _)) -> IML.lookup n ocg_arrays >>= ($ policy)
          Just (n, _) | isOcg f n -> policy_expr [n] policy
          _ -> Nothing
        v -> policy_expr (filter (isOcg f) (references f v)) policy
      where
        policy = case look "P" d of
          Just (Name p) | Just q <- policyFromName (C.unpack p) -> q
          _ -> AnyOn
    -- the references to OCGs: the other ones are ignored (PDF 32000-1,
    -- 8.11.2.2)
    ocg_arrays = IML.mapMaybe (\(_, o) -> case o of
                   Plain (Array xs) -> Just (policies [ n | Just n <- map (refNumber f) xs, isOcg f n ])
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
    -- a visibility expression has a depth of 64 and 10000 nodes at most.
    -- The array objects can be shared: the expression of each one, at
    -- each depth, is calculated one time
    max_depth = 64 :: Int
    visibility depth v
      | depth <= 0 = Nothing
      | otherwise = case v of
          Array xs -> array_visibility depth xs
          Ref _ _ -> case refObject f v of
            Just (n, Plain (Array _)) -> IML.lookup n ve_arrays >>= \at -> case drop (depth - 1) at of
              e : _ -> e
              [] -> Nothing
            Just (n, _) | isOcg f n -> Just (leaf n)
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

-- | The state of the removal: the file, and the streams that are read
data Removal = Removal
  { removal_file :: !PdfFile
  , removal_seen :: !IS.IntSet
  }

type Remove = StateT Removal (Either String)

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
-- kids of the tree and of the values of the resource walks
-- ('limitObjects'). See Note [Removal of a layer]
removeLayer :: Limits -> Int -> PdfFile -> Either String PdfFile
removeLayer limits layer f0 = do
  layerCheck f0 layer
  layers <- readLayers f0
  let ocmds = IM.fromList [ (n, d) | (n, (_, Plain (Dict d))) <- IM.toList (pdfObjects f0)
                                   , look "Type" d == Just (Name (key "OCMD")) ]
      -- one reader for all the conditions: it reads each shared array
      -- one time
      condition0 = conditions layer f0
      ocmd_state d = maybe On expr_state (condition0 d)
      hidden_ocmds = IM.keysSet (IM.filter ((== Off) . ocmd_state) ocmds)
      hidden_target v = case v of
        Ref n g -> exists f0 n g && (n == layer || IS.member n hidden_ocmds)
        Dict d | look "Type" d == Just (Name (key "OCMD")) -> ocmd_state d == Off
        _ -> False
      hide = Hide hidden_target (IS.fromList
        [ n | (n, (_, Stream d _)) <- IM.toList (pdfObjects f0), Just oc <- [look "OC" d], hidden_target oc ])
      pages = map fst (pdfPages f0)
      -- how many pages use each content stream
      content_uses = IM.fromListWith (+) [ (n, 1 :: Int) | p <- pages, Just d <- [objectDict f0 p], n <- contentStreams f0 d ]
  Removal f1 _ <- execStateT (mapM_ (clean_page limits hide content_uses) pages) (Removal f0 IS.empty)
  -- the conditions that have the layer, and that are not hidden
  let condition1 = conditions layer f1
      f2 = List.foldl' (\g (n, d) -> case condition1 d of
                      Just e | expr_layer e, not (IS.member n hidden_ocmds) ->
                        case without_layer layer (expr e) of
                          Right e' -> modifyObject n (const (ocmd_dict g d e')) g
                          Left _ -> modifyObject n (M.insert (key "OCGs") (Array []) . flip (foldr M.delete) (map key ["P", "VE"])) g
                      _ -> g)
                  f1 (IM.toList ocmds)
      uses_ve = or [ M.member (key "VE") d | (n, _) <- IM.toList ocmds, Just d <- [objectDict f2 n] ]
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

-- | Remove the hidden content of a page, of its resources and of its
-- annotations. See Note [Removal of a layer]
clean_page :: Limits -> Hide -> IM.IntMap Int -> Int -> Remove ()
clean_page limits hide content_uses p = do
  f <- gets removal_file
  case objectDict f p of
    Nothing -> return ()
    Just page -> do
      let resources = pageResources f p
      (contents, joined) <- lift (pageContent (limitStream limits) f page)
      result <- lift (remove_hidden limits hide f resources joined)
      case (result, contents) of
        (Just new, first : others) -> do
          g <- gets removal_file
          -- the first stream gets the content, when no other page uses
          -- it: else a new stream
          let shared = IM.findWithDefault 0 first content_uses > 1
              target = if shared then largestNumber g + 1 else first
              g1 | shared = g {pdfObjects = IM.insert target (0, Stream M.empty S.empty) (pdfObjects g)}
                 | otherwise = g
              g2 = modifyObject p (M.insert (key "Contents") (reference g1 target)) (replace_data target new g1)
              -- the other streams, when no other page uses them
              others_alone = [ n | n <- others, IM.lookup n content_uses == Just 1, n /= first ]
          set_file g2 {pdfObjects = foldr IM.delete (pdfObjects g2) others_alone}
        _ -> return ()
      -- the annotations
      clean_annotations limits hide p
      -- the resources, then their /Properties
      clean_resources limits hide resources
      forM_ (resourcesOwner f p) (clean_properties hide)

-- | Remove the annotations whose /OC is hidden, and clean the appearances
-- of the others
clean_annotations :: Limits -> Hide -> Int -> Remove ()
clean_annotations limits hide p = do
  f <- gets removal_file
  forM_ (objectDict f p >>= look "Annots") $ \annots_v -> do
    let elements = fromMaybe [] (asArray f annots_v)
        annotation v = asDict f v
        -- the annotation, or its normal appearance (a form with /OC)
        hidden v = case annotation v of
          Just a -> maybe False (hide_target hide) (look "OC" a) || hidden_appearance a
          Nothing -> False
        hidden_appearance a = case look "AP" a >>= asDict f >>= look "N" of
          Just (Ref n _) -> hidden_form n
          Just other | Just states <- asDict f other, not (M.null states) ->
            and [ case s of
                    Ref n _ -> hidden_form n
                    _ -> False
                | s <- M.elems states ]
          _ -> False
        hidden_form n = IS.member n (hide_xobjects hide)
        kept = filter (not . hidden) elements
    when (length kept /= length elements) $ do
      let (annots_v', g) = modifyArray f annots_v (const kept)
      set_file (modifyObject p (M.insert (key "Annots") annots_v') g)
    forM_ kept $ \v -> forM_ (annotation v >>= look "AP" >>= asDict f) $ \ap ->
      forM_ (M.elems ap) $ \appearance -> case appearance of
        Ref n _ -> clean_stream limits hide M.empty n
        _ -> forM_ (asDict f appearance) $ \states ->
               forM_ [ n | Ref n _ <- M.elems states ] (clean_stream limits hide M.empty)

-- | Clean the streams that resources use: the form XObjects, the soft
-- masks of the graphics states, the tiling patterns, the glyphs of the
-- Type 3 fonts
clean_resources :: Limits -> Hide -> Dict -> Remove ()
clean_resources limits hide resources = do
  f <- gets removal_file
  let entries k = maybe [] M.elems (look k resources >>= asDict f)
      stream_dict n = case IM.lookup n (pdfObjects f) of
        Just (_, Stream d _) -> Just d
        _ -> Nothing
  forM_ (entries "XObject") $ \v -> case v of
    Ref n _ | Just d <- stream_dict n, look "Subtype" d == Just (Name (key "Form")) -> clean_stream limits hide resources n
    _ -> return ()
  forM_ (entries "Pattern") $ \v -> case v of
    Ref n _ | Just d <- stream_dict n, look "PatternType" d == Just (Integer 1) -> clean_stream limits hide resources n
    _ -> return ()
  forM_ (entries "ExtGState") $ \v -> forM_ (asDict f v >>= look "SMask" >>= asDict f >>= look "G") $ \g -> case g of
    Ref n _ -> clean_stream limits hide resources n
    _ -> return ()
  forM_ (entries "Font") $ \v -> forM_ (asDict f v) $ \font ->
    when (look "Subtype" font == Just (Name (key "Type3"))) $ do
      let own = look "Resources" font >>= asDict f
          font_resources = fromMaybe resources own
      forM_ [ n | Just procs <- [look "CharProcs" font >>= asDict f], Ref n _ <- M.elems procs ] $
        clean_stream_resources limits hide font_resources False
      -- the resources of the font, one time for all its glyphs
      forM_ own (clean_resources limits hide)

-- | Clean a stream with its own resources, or with these resources when
-- it has none. A stream is cleaned one time.
clean_stream :: Limits -> Hide -> Dict -> Int -> Remove ()
clean_stream limits hide inherited n = do
  f <- gets removal_file
  let own = case IM.lookup n (pdfObjects f) of
        Just (_, Stream d _) -> look "Resources" d >>= asDict f
        _ -> Nothing
  clean_stream_resources limits hide (fromMaybe inherited own) (isJust own) n
  forM_ own (const (clean_properties hide n))

-- | Clean a stream with these resources. The last argument tells if the
-- resources are the own resources of the stream: then the streams that
-- they use are cleaned too. Else the caller cleans them, one time.
clean_stream_resources :: Limits -> Hide -> Dict -> Bool -> Int -> Remove ()
clean_stream_resources limits hide resources own n = do
  seen <- gets removal_seen
  unless (IS.member n seen) $ do
    modify' (\r -> r {removal_seen = IS.insert n (removal_seen r)})
    f <- gets removal_file
    case IM.lookup n (pdfObjects f) of
      Just (_, Stream _ _) -> do
        content <- lift (streamData (limitStream limits) f n)
        result <- lift (remove_hidden limits hide f resources content)
        forM_ result $ \new -> modify' (\r -> r {removal_file = replace_data n new (removal_file r)})
        when own (clean_resources limits hide resources)
      _ -> return ()

-- | The content without its hidden content, or Nothing
remove_hidden :: Limits -> Hide -> PdfFile -> Dict -> S.ByteString -> Either String (Maybe S.ByteString)
remove_hidden limits hide f resources content = do
  ops <- contentOperations (limitDepth limits) content
  let properties = fromMaybe M.empty (look "Properties" resources >>= asDict f)
      xobjects = fromMaybe M.empty (look "XObject" resources >>= asDict f)
      hidden = Hidden
        { hiddenSequence = \operands -> case markedProperties properties operands of
            Just (tag, v) -> tag == key "OC" && hide_target hide v
            Nothing -> False
        , hiddenXObject = \n -> case M.lookup n xobjects of
            Just (Ref x _) -> IS.member x (hide_xobjects hide)
            _ -> False
        }
  removeHiddenContent hidden content ops

-- | Replace the data of a stream, compressed with Flate
replace_data :: Int -> S.ByteString -> PdfFile -> PdfFile
replace_data n new f = f {pdfObjects = IM.adjust change n (pdfObjects f)}
  where
    compressed = L.toStrict (Z.compress (L.fromStrict new))
    change (gen, Stream d _) =
      let d' = M.insert (key "Filter") (Name (key "FlateDecode"))
             . M.insert (key "Length") (Integer (fromIntegral (S.length compressed)))
             . flip (foldr M.delete) (map key ["DecodeParms", "DL"])
             $ d
      in (gen, Stream d' compressed)
    change other = other

-- | Remove the entries of /Properties of the resources of an object that
-- refer to a hidden target
clean_properties :: Hide -> Int -> Remove ()
clean_properties hide owner = do
  f <- gets removal_file
  forM_ (objectDict f owner >>= look "Resources") $ \resources_v -> do
    let clean_resources_dict g rd = case look "Properties" rd of
          Just props_v ->
            let (props_v', g') = modifyDict g props_v (M.filter (not . hide_target hide))
            in (M.insert (key "Properties") props_v' rd, g')
          Nothing -> (rd, g)
    case resources_v of
      Ref r _ -> case objectDict f r of
        Just rd -> let (rd', g) = clean_resources_dict f rd in set_file (modifyObject r (const rd') g)
        Nothing -> return ()
      Dict rd -> let (rd', g) = clean_resources_dict f rd in set_file (modifyObject owner (M.insert (key "Resources") (Dict rd')) g)
      _ -> return ()

set_file :: PdfFile -> Remove ()
set_file g = modify' (\r -> r {removal_file = g})
