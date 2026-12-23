---------------------------------------------------------
-- |
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- The content of a page, the operations of a content stream with their
-- places in the stream, and the removal of the content that a layer
-- hides.
---------------------------------------------------------
module Graphics.PDF.File.Content
  ( Operation(..)
  , contentOperations
  , foldOperations
  , Hidden(..)
  , removeHiddenContent
    -- * Content streams
  , resourcesOwner
  , pageResources
  , contentReferences
  , contentStreams
  , streamData
  , pageContent
  , markedProperties
  , paintingOperators
    -- * Streams that resources use
  , WalkStart(..)
  , UsedStream(..)
  , resourceStreams
  , shownStarts
  , pageAnnots
  , appearanceStreams
  , annotationAppearances
  ) where

import Data.Void (Void, absurd)
import qualified Data.ByteString as S
import qualified Data.ByteString.Char8 as C
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Set as Set
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Graphics.PDF.File.Common (look, objectDict, asDict, asArray, refNumber, refObject, distinct, distinctOn, reference, hasName)
import Graphics.PDF.File.Filter (decodeStream)
import Graphics.PDF.File.Lexer
import Graphics.PDF.File.Object
import Graphics.PDF.File.Write (renderValue)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as L

-- Note [Content streams]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- A content stream is a list of operations: operands, then an operator
-- (PDF 32000-1, 7.8.2):
--
--   0 0 m 10 10 l S /OC /L1 BDC BT /F1 12 Tf (Hi) Tj ET EMC
--
-- 'contentOperations' reads the operations of a decoded stream with the
-- lexer of the values. Each operation keeps its place: from its first
-- operand to the end of its operator. The bytes between the operations
-- (white space, comments) are not in an operation. Thus a change cuts the
-- bytes of some operations and keeps all the other bytes.
--
-- An inline image is one operation "BI": from BI to EI. Its data is
-- binary. Its end is given by /L or /Length (PDF 2.0) when the image
-- dictionary has it, or else it is the first EI that has white space
-- before it, and white space, a delimiter or the end of the stream after
-- it (as most readers do).
--
-- A stream that the lexer cannot read (for example a "}" or a value that
-- is nested too deep) gives Left.

-- | An operation of a content stream. See Note [Content streams]
data Operation = Operation
  { operationStart :: !Int -- ^ The offset of the first byte: the first operand, or the operator
  , operationEnd :: !Int -- ^ The offset after the last byte of the operator
  , operationOperator :: !S.ByteString -- ^ The operator. An inline image is one operation, "BI"
  , operationOperands :: [Value] -- ^ The operands, or the entries of an inline image
  } deriving (Eq, Show)

-- | The operations of a decoded content stream. The argument is the depth
-- that the values can have. See Note [Content streams]
contentOperations :: Int -> S.ByteString -> Either String [Operation]
contentOperations depth bytes =
  either absurd reverse <$> foldOperations depth (\acc op -> Right (op : acc) :: Either Void [Operation]) [] bytes

-- | A strict left fold over the operations of a decoded content stream.
-- The function stops the fold with 'Left'. The fold does not keep the
-- operations that it read. See Note [Content streams]
foldOperations :: Int -> (s -> Operation -> Either r s) -> s -> S.ByteString -> Either String (Either r s)
foldOperations depth step initial bytes = fst <$> runParser (go initial) bytes 0
  where
    go acc = acc `seq` do
      skipBlanks
      done <- atEnd
      if done then return (Right acc) else do
        op <- operation
        case step acc op of
          Left r -> return (Left r)
          Right acc' -> go acc'
    -- the operands, then the operator
    operation = do
      start <- getPos
      operands start []
    operands start acc = do
      skipBlanks
      mb <- peekByte
      case mb of
        Nothing -> failAt "operands with no operator at the end of the content"
        Just w | isRegular w -> do
          t <- regularToken
          case simple_value t of
            Just v -> operands start (v : acc)
            Nothing
              | t == C.pack "BI" -> inline_image start
              | otherwise -> do
                  end <- getPos
                  return (Operation start end t (reverse acc))
        Just _ -> do
          v <- valueWith depth
          operands start (v : acc)
    -- BI, the entries of the image, ID, the data, EI
    inline_image start = do
      entries <- image_entries []
      data_start <- (+ 1) <$> getPos
      let size = case [ n | (Name k, Integer n) <- pairs entries, k == C.pack "L" || k == C.pack "Length" ] of
            n : _ | n >= 0, n <= toInteger (S.length bytes - data_start) -> Just (fromInteger n)
            _ -> Nothing
      end <- case size of
        Just n -> do
          setPos (data_start + n)
          keyword "EI"
          getPos
        Nothing -> case image_end bytes data_start of
          Just e -> return e
          Nothing -> failAt "an inline image has no EI"
      setPos end
      return (Operation start end (C.pack "BI") entries)
    image_entries acc = do
      skipBlanks
      mb <- peekByte
      case mb of
        Nothing -> failAt "an inline image has no ID"
        Just w | isRegular w -> do
          t <- regularToken
          case simple_value t of
            Just v -> image_entries (v : acc)
            Nothing
              | t == C.pack "ID" -> return (reverse acc)
              | otherwise -> failAt ("unexpected keyword in an inline image: " ++ show (C.unpack (S.take 40 t)))
        Just _ -> do
          v <- valueWith depth
          image_entries (v : acc)
    pairs (k : v : rest) = (k, v) : pairs rest
    pairs _ = []

-- | A number, true, false or null
simple_value :: S.ByteString -> Maybe Value
simple_value t
  | t == C.pack "true" = Just (Bool True)
  | t == C.pack "false" = Just (Bool False)
  | t == C.pack "null" = Just Null
  | otherwise = case numberToken t of
      Just (Left n) -> Just (Integer n)
      Just (Right (m, e)) -> Just (Real m e)
      Nothing -> Nothing

-- | The offset after the EI of an inline image whose data starts at this
-- offset. See Note [Content streams]
image_end :: S.ByteString -> Int -> Maybe Int
image_end bytes = search
  where
    search from = case S.breakSubstring (C.pack "EI") (S.drop from bytes) of
      (before, rest)
        | S.null rest -> Nothing
        | otherwise ->
            let at = from + S.length before
                ok_before = at > 0 && isBlank (S.index bytes (at - 1))
                ok_after = at + 2 >= S.length bytes || not (isRegular (S.index bytes (at + 2)))
            in if ok_before && ok_after then Just (at + 2) else search (at + 1)

-- | What a removal hides: the marked-content sequences (from the operands
-- of BDC) and the XObjects (from the name of Do).
data Hidden = Hidden
  { hiddenSequence :: [Value] -> Bool
  , hiddenXObject :: S.ByteString -> Bool
  }


-- Note [Removal of hidden content]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'removeHiddenContent' removes the marked-content sequences that a layer
-- hides, and the Do of the XObjects that it hides. Hidden content still
-- changes the graphics state (PDF 32000-1, 8.11.3.2), thus a sequence is
-- not removed as a whole. In a sequence:
--
-- * these operations are removed: the paths that are painted, the text
--   objects (BT ... ET), Do, sh, the inline images, MP, DP, the marked
--   content in the sequence, and the q ... Q blocks that end in the
--   sequence (they change nothing after their Q);
-- * these operations stay: the operations of the graphics state and of
--   the colours, the text state of the removed text objects (Tc Tw Tz TL
--   Tf Tr Ts, and the Tw and Tc of "), a clipping path (its painting
--   operator becomes n), a q whose Q is after the sequence, and a Q of a
--   q that is before the sequence.
--
--   q 1 0 0 rg /OC /L1 BDC 0 1 0 rg 0 0 10 10 re f q 2 w Q EMC 5 5 m 9 9 l S Q
--   q 1 0 0 rg
--   0 1 0 rg 5 5 m 9 9 l S Q
--
-- A q that is open at the end of the sequence keeps its operations of the
-- graphics state, which apply until its Q. Illustrator writes such
-- sequences:
--
--   /OC /MC0 BDC q 0 0 10 10 re W n /GS0 gs q ... f Q EMC Q
--   q
--   0 0 10 10 re
--   W
--   n
--   /GS0 gs Q
--
-- A path that starts before the sequence and is painted in it ends with n:
--
--   0 0 m /OC /L1 BDC 10 10 l S EMC      0 0 m n
--
-- These sequences give Left:
--
-- * a sequence inside a text object that shows text: its text moves the
--   text that comes after it, and the font metrics are necessary to keep
--   this;
-- * a text object that clips (a text rendering mode from 4 to 7, Tr):
--   its clipping path stays after ET, and only its glyphs give it;
-- * a sequence with no EMC, a sequence that has an ET, or a BT with no
--   end;
-- * a path that starts in the sequence and is not painted in it.

-- | The operators that paint: the path painting operators (not n, which
-- ends a path with no paint), the text-showing operators, Do, sh, and
-- BI (an inline image)
paintingOperators :: Set.Set S.ByteString
paintingOperators = Set.fromList (path_painting ++ text_showing ++ object_painting)

-- | The operators that end a path
painting :: [S.ByteString]
painting = C.pack "n" : path_painting

-- | The operators that end a path and paint it
path_painting :: [S.ByteString]
path_painting = map C.pack ["S", "s", "f", "F", "f*", "B", "B*", "b", "b*"]

-- | The operators that paint an XObject, a shading or an inline image
object_painting :: [S.ByteString]
object_painting = map C.pack ["Do", "sh", "BI"]

path_construction :: [S.ByteString]
path_construction = map C.pack ["m", "l", "c", "v", "y", "h", "re"]

text_showing :: [S.ByteString]
text_showing = map C.pack ["Tj", "TJ", "'", "\""]

text_positioning :: [S.ByteString]
text_positioning = map C.pack ["Td", "TD", "Tm", "T*"]

-- | The operations that are removed in a sequence, outside of a path and
-- a text object. See Note [Removal of hidden content]
removed_in_sequence :: [S.ByteString]
removed_in_sequence = object_painting ++ map C.pack ["MP", "DP"]

-- | The state of the content around the hidden sequences
data Outside = Outside
  { out_cursor :: !Int -- ^ The offset after the last byte that is in the output or removed
  , out_chunks :: [S.ByteString] -- ^ The output, last chunk first
  , out_text :: !Bool -- ^ A text object is open
  , out_path :: !Bool -- ^ A path is open: its painting operator is not read yet
  , out_modes :: [Integer] -- ^ The text rendering mode (Tr), with one value for each q that is open
  , out_changed :: !Bool
  }

-- | A hidden sequence that is being removed
data Sequence = Sequence
  { seq_depth :: !Int -- ^ The marked-content sequences that are open in it, with itself
  , seq_blocks :: [[S.ByteString]] -- ^ The q ... Q blocks that are open in it, the last one first, with the bytes that stay in each (last chunk first)
  , seq_text :: !Bool -- ^ A text object (BT) is open in it
  , seq_in_text :: !Bool -- ^ It starts inside a text object
  , seq_path :: [Operation] -- ^ The path that is being built, last operation first
  , seq_clip :: !Bool -- ^ The path is a clipping path (W or W*)
  , seq_outer_path :: !Bool -- ^ A path that starts before the sequence is open
  }

-- | The content without the hidden content, or Nothing when nothing is
-- hidden. See Note [Removal of hidden content]
removeHiddenContent :: Hidden -> S.ByteString -> [Operation] -> Either String (Maybe S.ByteString)
removeHiddenContent hidden bytes ops = go ops (Outside 0 [] False False [0] False) Nothing
  where
    slice a b = S.take (b - a) (S.drop a bytes)
    op_bytes o = slice (operationStart o) (operationEnd o)
    keep o = [C.pack "\n", op_bytes o]

    go [] st Nothing
      | out_changed st = Right (Just (S.concat (reverse (S.drop (out_cursor st) bytes : out_chunks st))))
      | otherwise = Right Nothing
    go [] _ (Just _) = Left "a hidden marked-content sequence has no EMC"
    go (o : rest) st Nothing
      | op == C.pack "BDC" && hiddenSequence hidden (operationOperands o) =
          go rest (cut o st) (Just (Sequence 1 [] False (out_text st) [] False (out_path st)))
      | op == C.pack "Do", [Name n] <- operationOperands o, hiddenXObject hidden n = go rest (cut o st) Nothing
      | otherwise = go rest (track o st) Nothing
      where op = operationOperator o
    go (o : rest) st (Just s) = do
      (kept, s') <- in_sequence o (track o st) s
      let st' = (track o st) { out_cursor = operationEnd o, out_chunks = reverse kept ++ out_chunks st }
          -- after the sequence: the path that is still open
          st'' = case s' of
            Nothing -> st' {out_path = seq_outer_path s}
            Just _ -> st'
      go rest st'' s'

    -- remove an operation: the bytes before it go to the output
    cut o st = st { out_cursor = operationEnd o
                  , out_chunks = slice (out_cursor st) (operationStart o) : out_chunks st
                  , out_changed = True }

    -- the state that the operations change, in and out of a sequence
    track o st
      | op == C.pack "BT" = st {out_text = True}
      | op == C.pack "ET" = st {out_text = False}
      | op `elem` path_construction || op == C.pack "W" || op == C.pack "W*" = st {out_path = True}
      | op `elem` painting = st {out_path = False}
      | op == C.pack "q" = st {out_modes = take 1 (out_modes st) ++ out_modes st}
      | op == C.pack "Q" = st {out_modes = case out_modes st of
                                 _ : m : ms -> m : ms
                                 ms -> ms}
      | op == C.pack "Tr", [Integer m] <- operationOperands o = st {out_modes = m : drop 1 (out_modes st)}
      | otherwise = st
      where op = operationOperator o

    -- the bytes that stay: in the q ... Q block that is open, or else in
    -- the output
    stay chunks s = case seq_blocks s of
      block : others -> Right ([], Just s {seq_blocks = (reverse chunks ++ block) : others})
      [] -> Right (chunks, Just s)

    -- an operation of a hidden sequence: the bytes that stay in the
    -- output, and the new state of the sequence (Nothing: the sequence
    -- ends). The state of the content is the one after the operation.
    in_sequence o st s
      | marked_start = Right ([], Just s {seq_depth = seq_depth s + 1})
      | op == C.pack "EMC" =
          if seq_depth s > 1 then Right ([], Just s {seq_depth = seq_depth s - 1})
          else if seq_text s then Left "a BT of a hidden marked-content sequence has no ET in it"
          else if not (null (seq_path s)) then Left "a path of a hidden marked-content sequence is not painted"
          -- the q ... Q blocks that are still open stay: their Q is after
          -- the sequence
          else Right (concatMap reverse (reverse (seq_blocks s)), Nothing)
      | op `elem` path_construction = Right ([], Just s {seq_path = o : seq_path s})
      | op == C.pack "W" || op == C.pack "W*" = Right ([], Just s {seq_path = o : seq_path s, seq_clip = True})
      | op `elem` painting =
          let s' = s {seq_path = [], seq_clip = False, seq_outer_path = False}
          in if seq_clip s
               then stay (concatMap keep (reverse (seq_path s)) ++ [C.pack "\nn"]) s'
               -- a path that starts before the sequence ends here
               else if seq_outer_path s then stay [C.pack "\nn"] s'
               else Right ([], Just s')
      | op == C.pack "q" = Right ([], Just s {seq_blocks = reverse (keep o) : seq_blocks s})
      | op == C.pack "Q" = case seq_blocks s of
          -- a block that ends in the sequence: it changes nothing
          _ : others -> Right ([], Just s {seq_blocks = others})
          -- the Q of a q that is before the sequence
          [] -> Right (keep o, Just s)
      | op == C.pack "BT" =
          if seq_in_text s then Left "a hidden marked-content sequence has a BT in a text object"
          else Right ([], Just s {seq_text = True})
      | op == C.pack "ET" =
          if seq_text s then Right ([], Just s {seq_text = False})
          else Left "a hidden marked-content sequence has the end of its text object (ET) in it"
      | op `elem` text_showing =
          if seq_in_text s
            then Left "a hidden marked-content sequence in a text object shows text: its removal would move the text after it"
            else if take 1 (out_modes st) >= [4]
              then Left "a hidden text object clips (a text rendering mode from 4 to 7): its glyphs give the clipping path"
              -- " sets the word spacing and the character spacing
              else case (op == C.pack "\"", operationOperands o) of
                (True, [aw, ac, _]) -> stay [C.pack "\n", value aw, C.pack " Tw ", value ac, C.pack " Tc"] s
                _ -> Right ([], Just s)
      | op `elem` text_positioning = if seq_in_text s then stay (keep o) s else Right ([], Just s)
      | op `elem` removed_in_sequence = Right ([], Just s)
      -- the graphics state, the colours, the text state, and the other
      -- operations: they stay
      | otherwise = stay (keep o) s
      where
        op = operationOperator o
        marked_start = op == C.pack "BDC" || op == C.pack "BMC"
        value = L.toStrict . B.toLazyByteString . renderValue

------------------------------------------------------------------------
-- Content streams

-- | The object whose dictionary has the resources of a page: the page, or
-- a /Pages node above it. A /Resources that is not a dictionary (for
-- example a reference to null, see 'refObject') is ignored, and the
-- resources come from the node above, as Poppler does (PDF 32000-1,
-- 7.3.9: an entry whose value is null is not there)
resourcesOwner :: PdfFile -> Int -> Maybe Int
resourcesOwner f = go (64 :: Int) IS.empty
  where
    go depth seen n
      | depth <= 0 || IS.member n seen = Nothing
      | otherwise = case objectDict f n of
          Just d | isJust (look "Resources" d >>= asDict f) -> Just n
                 | Just p <- look "Parent" d >>= refNumber f -> go (depth - 1) (IS.insert n seen) p
          _ -> Nothing

-- | The resources of a page: its own, or those of a /Pages node above
-- it. Empty when it has none
pageResources :: PdfFile -> Int -> Dict
pageResources f n = fromMaybe M.empty (resourcesOwner f n >>= objectDict f >>= look "Resources" >>= asDict f)

-- | The streams of /Contents of a page: a stream, or an array of streams
contentReferences :: PdfFile -> Dict -> [Value]
contentReferences f page = case look "Contents" page of
  Just v | Just xs <- asArray f v -> xs
  Just v@(Ref _ _) -> [v]
  _ -> []

-- | The decoded data of a stream. The first argument is the limit of
-- the decoded bytes
streamData :: Int -> PdfFile -> Int -> Either String S.ByteString
streamData limit f n = case IM.lookup n (pdfObjects f) of
  Just (_, Stream d bytes) -> case decodeStream limit d bytes of
    Right s -> Right s
    Left e -> Left ("the stream " ++ show n ++ " cannot be decoded: " ++ e)
  _ -> Left ("the object " ++ show n ++ " is not a stream")

-- | The object numbers of the content streams of a page (its /Contents).
-- A reference to null (see 'refObject') is ignored
contentStreams :: PdfFile -> Dict -> [Int]
contentStreams f page = mapMaybe (refNumber f) (contentReferences f page)

-- | The content of a page: the object numbers of its streams, and their
-- decoded data as one content. A marked-content sequence can cross the
-- streams, thus they are read as one. The first argument is the limit of
-- the decoded bytes of one stream. An element of /Contents that is not a
-- reference to a stream (for example an integer, or a reference to null,
-- see 'refObject') gives an error: viewers do not agree on such a page
-- (Poppler draws it blank, Ghostscript draws the streams before this
-- element)
pageContent :: Int -> PdfFile -> Dict -> Either String ([Int], S.ByteString)
pageContent limit f page = do
  streams <- mapM stream_number (contentReferences f page)
  datas <- mapM (streamData limit f) streams
  return (streams, S.intercalate (C.pack "\n") datas)
  where
    stream_number v = case (v, refObject f v) of
      (_, Just (n, Stream _ _)) -> Right n
      (Ref n g, _) -> Left ("/Contents refers to " ++ show n ++ " " ++ show g ++ " R, which is not a stream")
      _ -> Left "/Contents has an element that is not a reference to a stream"

-- | The tag and the properties of a BDC operation (its operands): an
-- inline dictionary, or the value of a name in /Properties (the first
-- argument)
markedProperties :: Dict -> [Value] -> Maybe (S.ByteString, Value)
markedProperties properties operands = case operands of
  [Name tag, d@(Dict _)] -> Just (tag, d)
  [Name tag, Name n] -> (,) tag <$> M.lookup n properties
  _ -> Nothing

------------------------------------------------------------------------
-- Streams that resources use

-- Note [Streams that resources use]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A content stream can paint other content streams through its
-- resources: the form XObjects, the tiling patterns, the forms of the soft
-- masks (the /SMask of an /ExtGState) and the glyphs of the Type 3 fonts
-- (in /Font, or in the /Font of an /ExtGState). Each of these streams can
-- have its own /Resources, with more such streams. 'resourceStreams'
-- finds them all with one walk.
--
-- The content of such a stream finds a name (for example the name of a
-- BDC operation in /Properties) in a chain of resource dictionaries, the
-- innermost first:
--
-- * a form, a pattern or a soft mask: its own /Resources, then the chain
--   where the walk found it;
-- * a glyph: its own /Resources, then the /Resources of its font, then
--   the chain where the walk found the font;
-- * an appearance stream of an annotation: its own /Resources, then the
--   resources of the page of the annotation (a 'StartStream' gives them).
--
-- A dictionary that is not there is not in the chain. Poppler looks for
-- the name in each dictionary of the chain, in this order, and draws an
-- annotation with the resources of its page. Ghostscript also reads the
-- /Resources of a glyph before those of its font.
--
-- The walk does not give the chain itself: it gives a value that it
-- builds one dictionary at a time (see 'resourceStreams'). For example,
-- the removal of a layer builds the set of the names that give a hidden
-- target. A chain can have one dictionary for each level of nested
-- forms: a list of the dictionaries, read again for each name, would make
-- the work grow as the square of the depth.
--
-- Many streams can share one /Resources object, or /Resources
-- dictionaries that refer to one shared /Properties object. Thus the
-- caller gives the value of a resource dictionary as steps, each one with
-- a key that tells what the value depends on. For example, the removal of
-- a layer gives one step for /Properties and one for /XObject, and the
-- key of a step that reads a dictionary object is its object number. The
-- walk adds the steps to a chain one after the other, and keeps the new
-- chain that each step gives ('WalkChain'). When it adds a step with the
-- same key to the same chain again, it uses the chain that it kept. Thus
-- the value of a shared step on a chain is calculated one time.
--
-- The walk reads each object one time for each kind of use ('Use'): an
-- object can be a font on a page and a form on another page. A form, a
-- pattern and a soft mask are one kind of use, an image and a glyph are
-- other kinds. Thus a stream can come two times, for example as a glyph
-- and as a form. A stream that two places use in the same kind of use
-- comes one time, with the chain of the place that the walk finds first.
-- The walk follows the resource dictionaries, not the operations of the
-- content: when the content of form A paints form B with a name that
-- only the page has, B gets the chain where the walk found it (B, then
-- the page), but a viewer reads B, then A, then the page.

-- | Where a walk of 'resourceStreams' starts
data WalkStart
  = StartResources Int
    -- ^ An object that has the resources of pages (see 'resourcesOwner')
  | StartStream Int (Maybe Int)
    -- ^ The object number of a stream, such as an appearance stream or a
    -- hidden XObject, and the object whose resources are outside its own
    -- /Resources, if any (for an appearance: the owner of the resources
    -- of its page)

-- | A stream that resources use
data UsedStream a = UsedStream
  { usedObject :: Int -- ^ The object number of the stream
  , usedContent :: Maybe a
    -- ^ For a content stream (a form XObject, a tiling pattern, the form of
    -- a soft mask, a glyph of a Type 3 font): the value of the chain of
    -- resource dictionaries of its content (see 'resourceStreams').
    -- 'Nothing' for another stream, such as an image
  }

-- | A value that the walk of 'resourceStreams' reads
data Use
  = Resources -- ^ A resource dictionary
  | Entries Use -- ^ A dictionary of resources of one kind, such as /XObject
  | XObject -- ^ An entry of /XObject: a form or an image
  | ContentStream
    -- ^ A tiling pattern, the form of a soft mask, a 'StartStream'. A form
    -- XObject also has this use in the set of the objects that are read
  | Glyph -- ^ An entry of /CharProcs: a glyph of a Type 3 font
  | GraphicsState -- ^ An entry of /ExtGState
  | SoftMask -- ^ The /SMask of a graphics state
  | Font -- ^ An entry of /Font
  deriving (Eq, Ord)

-- | A chain of resource dictionaries in a walk of 'resourceStreams': an
-- identity, and the value of the chain
data WalkChain a = WalkChain ChainId a

data ChainId = TopChain | InnerChain Int deriving (Eq, Ord)

-- | The state of a walk of 'resourceStreams'
data WalkState k a = WalkState
  { walk_seen :: Set.Set (Int, Use)
    -- ^ The objects read, for each use
  , walk_pushes :: M.Map (ChainId, k) (WalkChain a)
    -- ^ The chain that a step with a key makes on a chain
  , walk_owners :: IM.IntMap (WalkChain a)
    -- ^ The chain of each object whose resources a start uses
  , walk_fonts :: IM.IntMap a
    -- ^ The value of the chain of each Type 3 font object with a
    -- /Resources entry
  , walk_next :: Int
    -- ^ The identity of the next chain
  }

-- | The streams that resources use, in the order of the walk, each one
-- with the value of the chain of resources of its content. The first
-- argument gives the steps of a resource dictionary (or of a reference to
-- it): each one a key and a value, added to the chain in this order, and
-- no step for a value that is not a dictionary. Two steps with the same
-- key must have the same value: on a chain, the walk uses the value of
-- the first one. The value of a chain is the value of its innermost step
-- combined with the value of the chain outside it, and it is calculated
-- one time for each key on each chain. Each object is read through
-- 'refObject'. The objects of the fourth argument are not read. 'Nothing'
-- when the walk reads more values than the second argument. See
-- Note [Streams that resources use]
--
-- The walk also gives the value of the chain of each object whose
-- resources a start uses (the object of 'StartResources', and the second
-- one of 'StartStream'), empty when the object has no /Resources, and of
-- each Type 3 font object with a /Resources entry
resourceStreams :: (Monoid a, Ord k) => (Value -> [(k, a)]) -> Int -> PdfFile -> IS.IntSet -> [WalkStart] -> Maybe ([UsedStream a], IM.IntMap a)
resourceStreams names limit f excluded = begin (WalkState Set.empty M.empty IM.empty IM.empty 0) []
  where
    top = WalkChain TopChain mempty
    -- the chain of each start, then the walk. Each value to read has the
    -- chain where the walk found it
    begin st todo ws = case ws of
      [] -> go st [] 0 (reverse todo)
      StartResources o : rest ->
        let (st', chain) = owner_chain st o
        in begin st' (maybe todo (\v -> (chain, Resources, v) : todo) (owner_resources o)) rest
      StartStream n owner : rest ->
        let (st', chain) = maybe (st, top) (owner_chain st) owner
        in begin st' ((chain, ContentStream, reference f n) : todo) rest
    owner_resources o = objectDict f o >>= look "Resources"
    -- the chain of the resources of an object, one time for each object
    owner_chain st o = case IM.lookup o (walk_owners st) of
      Just chain -> (st, chain)
      Nothing ->
        let (st', chain) = maybe (st, top) (\v -> push st v top) (owner_resources o)
        in (st' {walk_owners = IM.insert o chain (walk_owners st')}, chain)
    go st found count todo = case todo of
      [] -> Just (reverse found, IM.union (IM.map (\(WalkChain _ a) -> a) (walk_owners st)) (walk_fonts st))
      (chain, use, v) : rest
        | count >= limit -> Nothing
        | Ref _ _ <- v -> case refObject f v of
            Just (n, o) | not (IS.member n excluded), not (Set.member (n, seen_use use o) (walk_seen st)) ->
              read_value st {walk_seen = Set.insert (n, seen_use use o) (walk_seen st)} found (count + 1) chain use (Just n) o rest
            _ -> go st found (count + 1) rest
        | otherwise -> read_value st found (count + 1) chain use Nothing (Plain v) rest
    read_value st found count chain use n o rest = case (use, o) of
      (XObject, Stream d _) | Just m <- n ->
        if is_form d
          then content_stream m d
          else go st (UsedStream m Nothing : found) count rest
      (ContentStream, Stream d _) | Just m <- n -> content_stream m d
      (Glyph, Stream d _) | Just m <- n -> content_stream m d
      -- the chain of a resource dictionary starts with this dictionary
      (Resources, Plain (Dict d)) ->
        go st found count (concat [ entries chain (Entries u) (look k d) | (k, u) <- kinds ] ++ rest)
      (Entries u, Plain (Dict d)) -> go st found count ([ (chain, u, x) | x <- M.elems d ] ++ rest)
      -- the /SMask of a graphics state, and its /Font: an array [font size]
      -- (PDF 32000-1, 8.4.5)
      (GraphicsState, Plain (Dict d)) ->
        let font = take 1 (fromMaybe [] (look "Font" d >>= asArray f))
        in go st found count (entries chain SoftMask (look "SMask" d) ++ [ (chain, Font, x) | x <- font ] ++ rest)
      (SoftMask, Plain (Dict d)) -> go st found count (entries chain ContentStream (look "G" d) ++ rest)
      (Font, Plain (Dict d)) | hasName f "Subtype" "Type3" d ->
        let own = look "Resources" d
            (st', font_chain@(WalkChain _ value)) = push_own own
            st'' = case (n, own) of
              (Just m, Just _) -> add_font m value st'
              _ -> st'
        in go st'' found count (entries font_chain Resources own ++ entries font_chain (Entries Glyph) (look "CharProcs" d) ++ rest)
      _ -> go st found count rest
      where
        -- a content stream, then the streams that its own resources use
        content_stream m d =
          let own = look "Resources" d
              (st', stream_chain@(WalkChain _ value)) = push_own own
          in go st' (UsedStream m (Just value) : found) count (entries stream_chain Resources own ++ rest)
        -- the chain with the own /Resources of a stream or a font first
        push_own = maybe (st, chain) (\v -> push st v chain)
    -- the chain with a /Resources value first: its steps, one after the
    -- other
    push st v chain = foldl step (st, chain) (names v)
    step (st, WalkChain c value) (k, a) = case M.lookup (c, k) (walk_pushes st) of
      Just known -> (st, known)
      Nothing ->
        let new = WalkChain (InnerChain (walk_next st)) (a <> value)
        in (st {walk_pushes = M.insert (c, k) new (walk_pushes st), walk_next = walk_next st + 1}, new)
    add_font m value st = st {walk_fonts = IM.insert m value (walk_fonts st)}
    entries chain u = maybe [] (\x -> [(chain, u, x)])
    -- a form XObject is read as a pattern or a soft mask is read: one use.
    -- An image is another use, thus a stream that is an image XObject is
    -- read again as a pattern, a soft mask or a glyph
    seen_use use o = case (use, o) of
      (XObject, Stream d _) | is_form d -> ContentStream
      _ -> use
    is_form = hasName f "Subtype" "Form"
    kinds = [("XObject", XObject), ("Pattern", ContentStream), ("ExtGState", GraphicsState), ("Font", Font)]

-- | The streams of a value of /AP (/N, /R or /D): a stream, or a
-- dictionary of streams, one for each state. A reference to null (see
-- 'refObject') is ignored
appearanceStreams :: PdfFile -> Value -> [Int]
appearanceStreams f v = case refObject f v of
  Just (m, Stream _ _) -> [m]
  _ -> [ m | Just d <- [asDict f v], Just (m, Stream _ _) <- map (refObject f) (M.elems d) ]

-- | The appearance streams of annotations (dictionaries, or references to
-- them): the streams of the /N, /R and /D of their /AP (see
-- 'appearanceStreams'). An object that annotations share is read one time
annotationAppearances :: PdfFile -> [Value] -> IS.IntSet
annotationAppearances f annotations = IS.fromList
  [ m | v <- distinct f [ v | d <- aps, k <- ["N", "R", "D"], Just v <- [look k d] ], m <- appearanceStreams f v ]
  where
    aps = [ d | v <- distinct f [ v | a <- distinct f annotations, Just ad <- [asDict f a], Just v <- [look "AP" ad] ]
              , Just d <- [asDict f v] ]

-- | The /Annots values of these pages (arrays, or references to them),
-- each one with its page, without the references to null, and with each
-- array object one time, with the first page that has it (see
-- 'distinctOn')
pageAnnots :: PdfFile -> [Int] -> [(Int, Value)]
pageAnnots f pages = distinctOn f snd [ (p, v) | p <- pages, Just d <- [objectDict f p], Just v <- [look "Annots" d] ]

-- | The starts of a walk of 'resourceStreams' from what pages and
-- annotations show: the resources of the pages, and the appearance
-- streams of the annotations (the third argument, see
-- 'annotationAppearances'). Each set of appearance streams comes with the
-- object whose resources are outside their own /Resources (see
-- 'StartStream'): for an annotation, the owner of the resources of its
-- page
shownStarts :: PdfFile -> [Int] -> [(Maybe Int, IS.IntSet)] -> [WalkStart]
shownStarts f pages appearances =
  [ StartResources o | o <- IS.toList (IS.fromList (mapMaybe (resourcesOwner f) pages)) ]
  ++ [ StartStream m owner | (owner, ms) <- appearances, m <- IS.toList ms ]
