---------------------------------------------------------
-- |
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- Read and change the values of a PDF file: the keys of a dictionary,
-- the references to objects, the catalog.
---------------------------------------------------------
module Graphics.PDF.File.Common
  ( key
  , look
  , asDict
  , asArray
  , references
  , exists
  , reference
  , refObject
  , refNumber
  , objectDict
  , fileCatalog
  , modifyObject
  , modifyDict
  , modifyArray
  ) where

import qualified Data.ByteString as S
import qualified Data.ByteString.Char8 as C
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Graphics.PDF.File.Object

-- | The bytes of a name of a dictionary key
key :: String -> S.ByteString
key = C.pack

-- | The value of a key, as 'dictLookup'
look :: String -> Dict -> Maybe Value
look k = dictLookup (key k)

-- | A dictionary, or a reference to a dictionary
asDict :: PdfFile -> Value -> Maybe Dict
asDict f v = case resolveValue f v of
  Dict d -> Just d
  _ -> Nothing

-- | An array, or a reference to an array
asArray :: PdfFile -> Value -> Maybe [Value]
asArray f v = case resolveValue f v of
  Array a -> Just a
  _ -> Nothing

-- | The object numbers of the references of an array to objects of the
-- file. A reference to null (see 'refObject') is ignored.
references :: PdfFile -> Maybe Value -> [Int]
references f v = [ n | Just a <- [v >>= asArray f], Just n <- map (refNumber f) a ]

-- | The object exists, with this generation, and it is not a null object
exists :: PdfFile -> Int -> Int -> Bool
exists f n g = isJust (refObject f (Ref n g))

-- | The object number and the object of a reference to an object of the
-- file. A reference to null gives 'Nothing': a reference to an object
-- that does not exist, to an object of another generation, or to a null
-- object (PDF 32000-1, 7.3.10)
refObject :: PdfFile -> Value -> Maybe (Int, Object)
refObject f v = case v of
  Ref n g | Just (g', o) <- IM.lookup n (pdfObjects f), g == g', not (is_null o) -> Just (n, o)
  _ -> Nothing
  where
    is_null o = case o of
      Plain Null -> True
      _ -> False

-- | The object number of a reference, as 'refObject'
refNumber :: PdfFile -> Value -> Maybe Int
refNumber f = fmap fst . refObject f

-- | A reference to an object, with the generation of the object
reference :: PdfFile -> Int -> Value
reference f n = Ref n (maybe 0 fst (IM.lookup n (pdfObjects f)))

-- | Change the dictionary of an object (a dictionary or a stream)
modifyObject :: Int -> (Dict -> Dict) -> PdfFile -> PdfFile
modifyObject n g f = f {pdfObjects = IM.adjust change n (pdfObjects f)}
  where
    change (gen, Plain (Dict d)) = (gen, Plain (Dict (g d)))
    change (gen, Stream d s) = (gen, Stream (g d) s)
    change other = other

-- | Change a dictionary that is a value: in its object when the value is
-- a reference to it, or else in the value
modifyDict :: PdfFile -> Value -> (Dict -> Dict) -> (Value, PdfFile)
modifyDict f v g
  | Just (n, Plain (Dict _)) <- refObject f v = (v, modifyObject n g f)
  | Dict d <- v = (Dict (g d), f)
  | otherwise = (Dict (g M.empty), f)

-- | Change an array that is a value, as 'modifyDict' does
modifyArray :: PdfFile -> Value -> ([Value] -> [Value]) -> (Value, PdfFile)
modifyArray f v g
  | Just (n, Plain (Array a)) <- refObject f v =
      (v, f {pdfObjects = IM.adjust (\(gen, _) -> (gen, Plain (Array (g a)))) n (pdfObjects f)})
  | Array a <- v = (Array (g a), f)
  | otherwise = (Array (g []), f)

-- | The object number and the dictionary of the catalog. The /Root of
-- the trailer must be a reference to a dictionary object of the file,
-- with its generation (PDF 32000-1, 7.3.10)
fileCatalog :: PdfFile -> Either String (Int, Dict)
fileCatalog f = case M.lookup (key "Root") (pdfTrailer f) >>= refObject f of
  Just (n, Plain (Dict d)) -> Right (n, d)
  _ -> Left "the file has no catalog"

-- | The dictionary of an object: a dictionary, or the dictionary of a
-- stream
objectDict :: PdfFile -> Int -> Maybe Dict
objectDict f n = case IM.lookup n (pdfObjects f) of
  Just (_, Plain (Dict d)) -> Just d
  Just (_, Stream d _) -> Just d
  _ -> Nothing
