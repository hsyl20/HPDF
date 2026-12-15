{-# LANGUAGE DeriveDataTypeable #-}
---------------------------------------------------------
-- |
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- The types of the structure tree (tagged PDF).
---------------------------------------------------------
module Graphics.PDF.LowLevel.Structure
  ( StructType(..)
  , structTypeName
  , standardStructType
  , standardOf
  , headingLevel
  , StructOptions(..)
  , defaultStructOptions
  , StructAttribute(..)
  , TableScope(..)
  , ListNumbering(..)
  , attributeKey
  , scopeName
  , numberingName
  ) where

import Data.Data (Data, dataTypeConstrs, dataTypeOf, fromConstr, toConstr)
import qualified Data.Map.Strict as M
import qualified Data.Text as T

-- | The type of a structure element: a standard type of ISO 32000-1,
-- 14.8.4, or a type of the document that the role map gives as a
-- standard type.
data StructType
  -- grouping
  = Document | Part | Art | Sect | Div | BlockQuote | Caption | TOC | TOCI | Index
  | NonStruct | Private
  -- paragraphs and headings
  | P | H | H1 | H2 | H3 | H4 | H5 | H6
  -- lists
  | L | LI | Lbl | LBody
  -- tables
  | Table | TR | TH | TD | THead | TBody | TFoot
  -- inline elements
  | Span | Quote | Note | Reference | BibEntry | Code | Link | Annot
  | Ruby | RB | RT | RP | Warichu | WT | WP
  -- illustrations
  | Figure | Formula | Form
  -- | A type of the document (its name), and the type that it is
  -- (@/RoleMap@). Example: @Custom "Remark" Note@.
  | Custom T.Text StructType
  deriving (Eq, Ord, Show, Data)

-- | The standard types: the constructors other than 'Custom'. They come
-- from the declaration, so that a new type cannot be missing here.
standard_types :: [StructType]
standard_types = [ fromConstr c | c <- dataTypeConstrs (dataTypeOf Document), c /= custom ]
  where custom = toConstr (Custom T.empty Document)

-- | The name of the type (@/S@).
structTypeName :: StructType -> T.Text
structTypeName (Custom n _) = n
structTypeName t = T.pack (show t)

standard_names :: M.Map T.Text StructType
standard_names = M.fromList [ (structTypeName t, t) | t <- standard_types ]

-- | The standard type that has this name.
standardStructType :: T.Text -> Maybe StructType
standardStructType n = M.lookup n standard_names

-- | The standard type of a type: the type itself, or the type that the
-- role map gives.
standardOf :: StructType -> StructType
standardOf (Custom _ t) = standardOf t
standardOf t = t

-- | The level of a numbered heading (H1 to H6).
headingLevel :: StructType -> Maybe Int
headingLevel t = lookup (standardOf t) (zip [H1, H2, H3, H4, H5, H6] [1 ..])

-- | The options of a structure element.
data StructOptions = StructOptions
  { structTitle :: Maybe T.Text -- ^ A title (@/T@)
  , structLanguage :: Maybe T.Text -- ^ The language of the content (@/Lang@), for example @fr-FR@
  , structAlt :: Maybe T.Text -- ^ A text that replaces the content (@/Alt@), for a figure, a formula or an annotation
  , structActualText :: Maybe T.Text -- ^ The text of the content (@/ActualText@), for example for a hyphenated word
  , structExpansion :: Maybe T.Text -- ^ The expansion of an abbreviation (@/E@)
  , structAttributes :: [StructAttribute] -- ^ Attributes (@/A@)
  } deriving (Eq, Show)

-- | No option.
defaultStructOptions :: StructOptions
defaultStructOptions = StructOptions Nothing Nothing Nothing Nothing Nothing []

-- | An attribute of a structure element, with its standard owner
-- (ISO 32000-1, 14.8.5).
data StructAttribute
  = Scope TableScope -- ^ The cells of a header cell (TH): owner @/Table@
  | RowSpan Int -- ^ The rows of a cell: owner @/Table@
  | ColSpan Int -- ^ The columns of a cell: owner @/Table@
  | Numbering ListNumbering -- ^ The numbering of a list (L): owner @/List@
  | BBox Double Double Double Double -- ^ The rectangle of a figure (left, bottom, right, top), in the coordinates of the page: owner @/Layout@
  deriving (Eq, Show)

-- | The cells of a header cell.
data TableScope = ScopeRow | ScopeColumn | ScopeBoth deriving (Eq, Show, Enum, Bounded)

-- | The numbering of a list.
data ListNumbering
  = ListNone | ListDisc | ListCircle | ListSquare | ListDecimal
  | ListUpperRoman | ListLowerRoman | ListUpperAlpha | ListLowerAlpha
  deriving (Eq, Show, Enum, Bounded)

-- | The owner (@/O@) and the key of an attribute.
attributeKey :: StructAttribute -> (T.Text, T.Text)
attributeKey a = case a of
  Scope _ -> (T.pack "Table", T.pack "Scope")
  RowSpan _ -> (T.pack "Table", T.pack "RowSpan")
  ColSpan _ -> (T.pack "Table", T.pack "ColSpan")
  Numbering _ -> (T.pack "List", T.pack "ListNumbering")
  BBox {} -> (T.pack "Layout", T.pack "BBox")

-- | The name of a scope (@/Scope@).
scopeName :: TableScope -> T.Text
scopeName s = T.pack $ case s of
  ScopeRow -> "Row"
  ScopeColumn -> "Column"
  ScopeBoth -> "Both"

-- | The name of a numbering (@/ListNumbering@).
numberingName :: ListNumbering -> T.Text
numberingName l = T.pack $ case l of
  ListNone -> "None"
  ListDisc -> "Disc"
  ListCircle -> "Circle"
  ListSquare -> "Square"
  ListDecimal -> "Decimal"
  ListUpperRoman -> "UpperRoman"
  ListLowerRoman -> "LowerRoman"
  ListUpperAlpha -> "UpperAlpha"
  ListLowerAlpha -> "LowerAlpha"
