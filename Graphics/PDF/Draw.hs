{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE Rank2Types #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}
---------------------------------------------------------
-- |
-- Copyright   : (c) 2006-2016, alpheccar.org
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- PDF API for Haskell
---------------------------------------------------------
module Graphics.PDF.Draw(
 -- * Draw monad
   Draw
 , PDFStream(..)
 , withNewContext
 , DrawState(..)
 , DrawEnvironment(..)
 , readDrawST 
 , writeDrawST 
 , modifyDrawST 
 , DrawTuple()
 , penPosition
 , supplyName
 , emptyDrawing
-- , writeCmd
 , runDrawing
 , setResource
 , registerResource
 , emptyEnvironment
 , PDFXForm
 , PDFXObject(..)
 , AnyPdfXForm
 , pdfDictMember
 -- PDF types
 , PDF
 , PDFT(..)
 , MonadPDF(..)
 , PDFPage(..)
 , PDFPages(..)
 , PdfBuilder(..)
 , PDFCatalog(..)
 , Pages(..)
 , PDFDocumentPageMode(..)
 , PDFDocumentPageLayout(..)
 , PDFViewerPreferences(..)
 , PDFDocumentInfo(..)
 -- ** PDF/A
 , PDFA(..)
 , XMPExtension(..)
 , XMPProperty(..)
 -- ** Page transitions
 , PDFTransition(..)
 , PDFTransStyle(..)
 , PDFTransDirection(..)
 , PDFTransDimension(..)
 , PDFTransDirection2(..)
 -- ** Outlines
 , PDFOutline(..)
 , OutlineStyle(..)
 , PDFOutlineEntry(..)
 , Destination(..)
 , Outline
 , OutlineLoc(..)
 , Tree(..)
 , OutlineCtx(..)
 , AnnotationObject(..)
 , Color(..)
 , hsvToRgb
 , OutlineData
 , AnyAnnotation(..)
 , AnnotationStyle(..)
 , PDFShading(..)
 , ColorSpace(..)
 , colorSpaceName
 , calculator1
 , calculator2
 , ColorFunction1(..)
 , ColorFunction2(..)
 , Function1(..)
 , Function2(..)
 , Global
 , Local
 , linearStitched
 , FunctionObject(FunctionObject, FunctionStream)
 , rsrcFromCalculator
 , rsrcFromInterpolated
 , rsrcFromSampled
 , rsrcFromStitched
 , ColorTuple
 , domain1Dict
 , domain2Dict
 , SoftMask(..)
 , getRgbColor
 , emptyDrawState
 , Matrix(..)
 , identity
 , applyMatrix
 , currentMatrix
 , multiplyCurrentMatrixWith
 , PDFGlobals(..)
 -- ** Optional content
 , OptionalContentRef(..)
 , OptionalContentState(..)
 , emptyOptionalContent
 -- ** Structure
 , StructMark(..)
 , StreamStructure(..)
 , emptyStreamStructure
 , Marked(..)
 , markedContent
 , StructEvent(..)
 , StructureState(..)
 , emptyStructure
 , foreignElement
 ) where

#if !MIN_VERSION_base(4,8,0)
import Data.Monoid
#endif

import qualified Data.Map.Strict as M
import qualified Data.IntMap as IM
import qualified Data.IntSet as IS
import qualified Data.Set as Set
import qualified Data.Binary.Builder as BU
import qualified Data.ByteString.Lazy as B
import qualified Data.ByteString.Lazy.Char8 as C
import qualified Data.Array as Array
import Data.Array (Array)

import Control.Monad.ST
import Data.STRef

import Control.Monad.Writer.Class
import Control.Monad.Reader.Class
import Control.Monad.State
import qualified Control.Monad.State.Strict as Strict (StateT)
import qualified Control.Monad.Writer.Lazy as Lazy (WriterT)
import qualified Control.Monad.Writer.Strict as Strict (WriterT)
import qualified Control.Monad.RWS.Lazy as Lazy (RWST)
import qualified Control.Monad.RWS.Strict as Strict (RWST)
import Control.Monad.Reader (ReaderT)
import Control.Monad.Except (ExceptT)
import Control.Monad.Cont (ContT)
import Control.Monad.Trans.Maybe (MaybeT)
import Control.Monad.Trans.Identity (IdentityT)
import Control.Monad (when)
import Data.Functor.Identity (Identity, runIdentity)
#if !MIN_VERSION_base(4,13,0)
import Control.Monad.Fail (MonadFail)
#endif

import qualified Graphics.PDF.Expression as Expr
import Graphics.PDF.Expression (PDFExpression)
import Graphics.PDF.Coordinates
import Graphics.PDF.LowLevel.Types
import Graphics.PDF.LowLevel.Serializer
import Graphics.PDF.Resources
import Graphics.PDF.Data.PDFTree(PDFTree)
import qualified Data.Text as T
import Graphics.PDF.Fonts.Font(PDFFont(..))
import Graphics.PDF.LowLevel.OptionalContent (LayerOptions, LayerItem, LayerConfig)
import Graphics.PDF.LowLevel.Structure (StructType, StructOptions)

import Text.Printf (printf)

data AnnotationStyle = AnnotationStyle !(Maybe Color)

class AnnotationObject a where
    addAnnotation :: Monad m => a -> PDFT m (PDFReference a)
    annotationType :: a -> PDFName
    annotationContent :: a -> AnyPdfObject
    annotationRect :: a -> [PDFFloat]
    -- | The entries of the annotation dictionary
    annotationDict :: a -> [(PDFName,AnyPdfObject)]
    annotationToGlobalCoordinates :: a -> Draw a
    annotationToGlobalCoordinates = return
    
data AnyAnnotation = forall a.(PdfObject a,AnnotationObject a) => AnyAnnotation a

instance PdfObject AnyAnnotation where
    toPDF (AnyAnnotation a) = toPDF a
instance PdfLengthInfo AnyAnnotation where

instance AnnotationObject AnyAnnotation where
    addAnnotation (AnyAnnotation a) = do
        PDFReference r <- addAnnotation a
        return (PDFReference r)
    annotationType (AnyAnnotation a) = annotationType a
    annotationContent (AnyAnnotation a) = annotationContent a
    annotationRect (AnyAnnotation a) = annotationRect a
    annotationDict (AnyAnnotation a) = annotationDict a
    

-- | A PDF color. Each component is between 0 and 1, but the hue of 'Hsv',
-- which is an angle in degrees.
--
-- See Note [Device colours]
data Color = Rgb !Double !Double !Double -- ^ Red, green, blue (DeviceRGB)
           | Hsv !Double !Double !Double -- ^ Hue (0 to 360), saturation, value. It is written as an RGB colour
           | Gray !Double -- ^ 0 is black, 1 is white (DeviceGray)
           | Cmyk !Double !Double !Double !Double -- ^ Cyan, magenta, yellow, black (DeviceCMYK)
           deriving(Eq,Ord)

-- Note [Device colours]
-- ~~~~~~~~~~~~~~~~~~~~~
-- 'Graphics.PDF.Colors.fillColor' and 'Graphics.PDF.Colors.strokeColor'
-- write a colour with the operators of its device colour space:
--
--   Rgb 1 0 0         "1 0 0 rg"        Hsv is written as Rgb
--   Gray 0.5          "0.5 g"
--   Cmyk 0 1 1 0      "0 1 1 0 k"
--
-- A CMYK colour is for a printer: a reader converts it for a screen, and
-- the result depends on the reader.
--
-- The colour of an outline is always an RGB colour: PDF has no other form
-- for it (PDF 32000-1, 12.3.3). There, a gray is written as an RGB colour
-- with three equal components, and a CMYK colour is converted with the
-- simple formula of PDF 32000-1, 10.3.5 (red = 1 - min 1 (cyan + black)),
-- which does not use a colour profile.
--
-- The colour that paints an uncoloured pattern
-- ('Graphics.PDF.Pattern.setUncoloredFillPattern') keeps its device colour
-- space: the colour space of the pattern is [/Pattern /DeviceGray],
-- [/Pattern /DeviceRGB] or [/Pattern /DeviceCMYK].
--
-- A shading has its own colour space ('GraySpace', 'RGBSpace',
-- 'CMYKSpace'), with a function that gives the colours.
--
-- A PDF/A document can use only the device colour spaces that its output
-- intent permits. Thus each stream records the device colour spaces of its
-- colour operators ('deviceColours'). See Note [Device colours in a PDF/A
-- document] in Graphics.PDF.

data DrawState = DrawState {
                   supplyNames :: [String]
                ,  rsrc :: PDFResource
                ,  strokeAlphas :: M.Map StrokeAlpha String
                ,  fillAlphas :: M.Map FillAlpha String
                ,  theFonts :: M.Map PDFFont String
                ,  xobjects :: M.Map (PDFReference AnyPdfXForm) String
                ,  otherRsrcs :: PDFDictionary
                ,  annots :: [AnyAnnotation]
                ,  patterns :: M.Map (PDFReference AnyPdfPattern) String
                ,  colorSpaces :: M.Map PDFColorSpace String
                ,  shadings :: M.Map PDFShading String
                ,  softMasks :: M.Map SoftMask String
                ,  matrix :: [Matrix]
                ,  usedGlyphs :: M.Map String IS.IntSet -- ^ Glyph ids shown with each subset font, by font name
                ,  unembeddedFonts :: Set.Set String -- ^ Names of the fonts used whose program is not in the document
                ,  streamFont :: Maybe PDFFont -- ^ Font of the graphics state. See Note [Font of a text object] in Graphics.PDF.Text
                ,  deviceColours :: !DeviceColours -- ^ Device colour spaces of the colour operators of the stream. See Note [Device colours]
                ,  layerNames :: M.Map OptionalContentRef String -- ^ Names of the layers and conditions in /Properties. See Note [Optional content] in Graphics.PDF.OptionalContent
                ,  pathOpen :: !Bool -- ^ A path is being built: its painting operator is not written yet
                ,  streamProblems :: [String] -- ^ Problems of the stream, most recent first: they are problems of the document
                ,  streamStructure :: {-# NOUNPACK #-} !StreamStructure -- ^ The structure (tagged PDF) in the stream. See Note [Structure tree] in Graphics.PDF.Structure
                }

-- | The structure (tagged PDF) in a stream. One field of 'DrawState', so
-- that a drawing with no structure copies one pointer. NOUNPACK:
-- -funbox-strict-fields would unpack it, and a drawing would then copy all
-- its fields.
-- See Note [Structure tree] in Graphics.PDF.Structure
data StreamStructure = StreamStructure
  { structMarks :: [StructMark] -- ^ The marked content of the structure, most recent first
  , markCount :: !Int -- ^ The length of structMarks
  , nextMcid :: !Int -- ^ The next marked-content identifier of the page
  , openMarked :: !Marked -- ^ The innermost sequence of tagged content or of an artifact that is open
  , streamArtifacts :: !Bool -- ^ The stream has an artifact
  , usedKeys :: !Int -- ^ The keys of the parent tree that the annotations of the stream use
  }

emptyStreamStructure :: StreamStructure
emptyStreamStructure = StreamStructure [] 0 0 Outside False 0

-- | The innermost sequence of tagged content or of an artifact.
data Marked = Outside | InTagged | InArtifact deriving (Eq)

-- | Marked content of the structure in a stream, with the element and its
-- type (to find an element of another document).
-- See Note [Structure tree] in Graphics.PDF.Structure
data StructMark
  = MarkContent !Int StructType !Int -- ^ A structure element and the marked-content identifier (MCID)
  | MarkAnnotation !Int StructType Int String Bool
    -- ^ A structure element, the key of an annotation in the parent tree,
    -- its subtype, and if it has no text (/Contents). The key is lazy:
    -- see Note [Structure tree] in Graphics.PDF.Structure

-- | A reference to an optional content group (a layer) or to an optional
-- content membership dictionary (a condition), as a resource of a stream.
newtype OptionalContentRef = OptionalContentRef Int deriving (Eq, Ord)

instance PdfResourceObject OptionalContentRef where
  toRsrc (OptionalContentRef n) = AnyPdfObject (PDFReference n :: PDFReference PDFDictionary)

-- | The layers of a document, the panel, the radio groups and the
-- configurations. See Note [Optional content] in Graphics.PDF.OptionalContent
data OptionalContentState = OptionalContentState
  { ocLayers :: [(Int, T.Text, LayerOptions)] -- ^ Object number, name and options of each layer, most recent first
  , ocPanel :: Maybe [LayerItem Int] -- ^ The panel of the default configuration ('Nothing': all the layers)
  , ocRadioGroups :: [[Int]] -- ^ Radio groups of the default configuration, most recent first
  , ocConfigs :: [LayerConfig Int] -- ^ Alternative configurations, most recent first
  , ocKnown :: !IS.IntSet -- ^ Object numbers of the layers and of the conditions
  , ocVisibilityExpressions :: !Bool -- ^ A condition has a visibility expression (/VE, PDF 1.6)
  }

emptyOptionalContent :: OptionalContentState
emptyOptionalContent = OptionalContentState [] Nothing [] [] IS.empty False

-- | What changes the structure tree, in the order of the program.
-- See Note [Structure tree] in Graphics.PDF.Structure
data StructEvent
  = ElementMade !Int !(Maybe Int) -- ^ A structure element, and its parent ('Nothing': the root)
  | PageMarks !Int [StructMark] -- ^ A page, and the marked content of one drawing, in order. The list is lazy
                                --   because the drawing is lazy (see Note [Memory of the drawings] in Graphics.PDF.Document)

-- | The structure tree of a document. See Note [Structure tree] in
-- Graphics.PDF.Structure
data StructureState = StructureState
  { stElements :: !(IM.IntMap (StructType, StructOptions)) -- ^ The elements, by object number
  , stEvents :: [StructEvent] -- ^ Most recent first
  , stNextKey :: Int -- ^ The next key of the parent tree. Lazy: it depends on the drawings
  , stAnnotations :: !(IM.IntMap Int) -- ^ The object number of the annotation of each key
  , stUniversal :: !Bool -- ^ The document is PDF/UA-1
  }

emptyStructure :: StructureState
emptyStructure = StructureState IM.empty [] 0 IM.empty False

-- | The element is not an element of this document: this document has no
-- element with its number, or has an element of another type.
foreignElement :: StructureState -> Int -> StructType -> Bool
foreignElement st n t = fmap fst (IM.lookup n (stElements st)) /= Just t

data DrawEnvironment = DrawEnvironment {
                        streamId :: Int
                     ,  xobjectBoundD :: IM.IntMap (PDFFloat,PDFFloat)
                     ,  structKeyBase :: Int -- ^ The key of the parent tree for the annotation at usedKeys = 0. Lazy. See Note [Structure tree] in Graphics.PDF.Structure
                     }   

data DrawTuple s
   = DrawTuple {  drawEnvironment    :: DrawEnvironment
               ,  drawStateRef  :: STRef s DrawState
               ,  builderRef :: STRef s BU.Builder
               ,  penPosition :: STRef s Point
               }
    
emptyEnvironment :: DrawEnvironment
emptyEnvironment = DrawEnvironment 0 IM.empty 0

class PDFGlobals m where
    bounds :: PDFXObject a => PDFReference a -> m (PDFFloat,PDFFloat)
    
-- | The drawing monad
newtype Draw a = Draw {unDraw :: forall s. DrawTuple s -> ST s a }

instance Applicative Draw where
    pure x = Draw $ \_env -> return x
    df <*> af = Draw $ \env -> do
       f <- unDraw df env
       a <- unDraw af env
       return $ f a


instance Monad Draw where
    m >>= f  = Draw $ \env -> do
                          a <- unDraw m env
                          unDraw (f a) env

instance MonadReader DrawEnvironment Draw where
   ask       = Draw $ \env -> return (drawEnvironment env)
   local f m = Draw $ \env -> let drawenv' = f (drawEnvironment env)
                                  env' = env { drawEnvironment = drawenv' }
                               in unDraw m env' 

instance MonadState DrawState Draw where
    get    = Draw $ \env -> readSTRef  (drawStateRef env)
    put st = Draw $ \env -> writeSTRef (drawStateRef env) st

instance MonadWriter BU.Builder Draw where
    tell bu  = Draw $ \env -> modifySTRef' (builderRef env) (`mappend` bu)
    listen m = Draw $ \env -> do
                 a <- unDraw m env
                 w <- readSTRef (builderRef env)
                 return (a,w)
    pass   m = Draw $ \env -> do
                 (a, f) <- unDraw m env
                 modifySTRef (builderRef env) f
                 return a

instance Functor Draw where
     fmap f = \m -> do { a <- m; return (f a) }

instance MonadPath Draw where
    recordDeviceColours c = modifyStrict $ \s -> s {deviceColours = deviceColours s <> c}

readDrawST :: (forall s. DrawTuple s -> STRef s a) -> Draw a
readDrawST   f   = Draw $ \env -> readSTRef   (f env) 

writeDrawST :: (forall s. DrawTuple s -> STRef s a) -> a -> Draw ()
writeDrawST  f x = Draw $ \env -> writeSTRef  (f env) x 

modifyDrawST :: (forall s. DrawTuple s -> STRef s a) -> (a -> a) -> Draw ()
modifyDrawST f g = Draw $ \env -> modifySTRef (f env) g

-- | A PDF stream object
data PDFStream =
    PDFStream
        !BU.Builder
        !Bool
        !(Either (PDFReference MaybeLength) PDFLength)
        !PDFDictionary

instance PdfObject PDFStream where
  toPDF (PDFStream s c l d) = 
      mconcat   $ [ toPDF dict
                  , serialize "\nstream"
                  , newline
                  , s
                  , newline
                  , serialize "endstream"]
   where
      compressedStream False = []
      compressedStream True = if not (pdfDictMember (PDFName "Filter") d) then [entry "Filter" [PDFName $ "FlateDecode"]] else []
      lenDict = dictFromList $ [either (entry "Length") (entry "Length") l] ++ compressedStream c
      dict = pdfDictUnion lenDict d

instance PdfLengthInfo PDFStream where 
  pdfLengthInfo (PDFStream s _ el _) =
      either
        (\ref -> Just (PDFLength . B.length . BU.toLazyByteString $ s, ref))
        (const Nothing)
        el

-- | An empty drawing
emptyDrawing :: Draw ()
emptyDrawing = return ()
  
-- | is member of the dictionary
pdfDictMember :: PDFName -> PDFDictionary -> Bool
pdfDictMember k (PDFDictionary d)  = M.member k d

-- | Get a new resource name
supplyName :: Draw String
supplyName = do
    xs <- gets supplyNames -- infinite list
    case xs of
      x : rest -> do
        modifyStrict $ \s -> s {supplyNames = rest}
        return x
      [] -> error "supplyName: the list of names has no end"
    
emptyDrawState :: Int -> DrawState
emptyDrawState ref = 
    let names = (map (("O" ++ (show ref)) ++ ) $ [replicate k ['a'..'z'] | k <- [1..]] >>= sequence) in
    DrawState names emptyRsrc M.empty M.empty M.empty M.empty emptyDictionary []  M.empty M.empty M.empty M.empty [identity] M.empty Set.empty Nothing mempty M.empty False [] emptyStreamStructure

-- | Execute the drawing commands to get a new state and an uncompressed PDF stream
runDrawing :: Draw a -> DrawEnvironment -> DrawState -> (a,DrawState,BU.Builder)
runDrawing drawing environment drawState 
    = runST $ do
        dRef <- newSTRef drawState
        bRef <- newSTRef mempty
        posRef <- newSTRef 0
        let tuple = DrawTuple { drawEnvironment = environment
                              , drawStateRef    = dRef
                              , builderRef      = bRef
                              , penPosition     = posRef
                              } 
        a <- unDraw drawing tuple
        drawSt <- readSTRef (drawStateRef tuple)
        builder <- readSTRef (builderRef tuple)
        return (a, drawSt, builder)
     
pushMatrixStack :: Matrix -> Draw ()
pushMatrixStack m = do
    modifyStrict $ \s -> s {matrix = m : matrix s}
    
popMatrixStack :: Draw ()
popMatrixStack = do
    modifyStrict $ \s -> s {matrix = drop 1 (matrix s)}
    

multiplyCurrentMatrixWith :: Matrix -> Draw ()
multiplyCurrentMatrixWith m' = modifyStrict $ \s -> s {matrix = multiply_top (matrix s)}
  where
    multiply_top (m:l) = (m' * m) : l
    -- the stack starts with the identity matrix
    multiply_top [] = [m']

    
currentMatrix :: Draw Matrix
currentMatrix = gets matrix >>= return . top
  where
    top (m:_) = m
    -- the stack starts with the identity matrix
    top [] = identity
      
-- | Draw in a new drawing context without perturbing the previous context
-- that is restored after the draw       
withNewContext :: Draw a -> Draw a
withNewContext m = do
    tell . serialize $ "\nq"
    pushMatrixStack identity
    font <- gets streamFont
    a <- m
    -- Q ends a path that is not painted: see Note [Optional content] in
    -- Graphics.PDF.OptionalContent
    modifyStrict $ \s -> s {streamFont = font, pathOpen = False}
    popMatrixStack
    tell . serialize $ "\nQ"
    return a
    
-- | Marked content: the operator that starts it, the drawing, and EMC.
-- The first argument is the name of the sequence in a problem message.
-- The problem occurs when the sequence starts or ends while a path is
-- open: the sequence cuts the path, or the path is not painted. See Note
-- [Optional content] in Graphics.PDF.OptionalContent
markedContent :: String -> BU.Builder -> Draw a -> Draw a
markedContent what start m = do
    open_before <- gets pathOpen
    tell start
    a <- m
    open_after <- gets pathOpen
    tell . serialize $ "\nEMC"
    when (open_before || open_after) $
      modifyStrict $ \s -> s {streamProblems = cut : streamProblems s}
    return a
  where
    cut = what ++ " starts or ends while a path is open: it cuts the path, or the path is not painted. "
          ++ "The painting operator of a path must be in the same marked content as the path"

-- | Set a resource in the resource dictionary
setResource :: (Ord a, PdfResourceObject a) => String -- ^ Dict name
            -> a -- ^ Resource value
            -> M.Map a String -- ^ Old cache value
            -> Draw (String,M.Map a String) -- ^ New cache value
setResource dict values oldCache = do
    case M.lookup values oldCache of
        Nothing -> do
             newName <- supplyName
             modifyStrict $ \s -> s { rsrc = addResource (PDFName dict) (PDFName newName) (toRsrc values) (rsrc s)}
             return (newName,M.insert values newName oldCache)
        Just n -> return (n,oldCache)

-- ToDo: setter and getter could be replaced by an Accessor or a Lens
registerResource ::
    (Ord a, PdfResourceObject a) =>
    String ->
    (DrawState -> M.Map a String) ->
    (M.Map a String -> DrawState -> DrawState) ->
    a -> Draw String
registerResource dict getMap setMap resource = do
    oldMap <- gets getMap
    (newName,newMap) <- setResource dict resource oldMap
    modifyStrict $ setMap newMap
    return newName


instance PDFGlobals Draw where
    bounds (PDFReference r) = getBoundInDraw r
    
instance Monad m => PDFGlobals (PDFT m) where
    bounds (PDFReference r) = getBoundInPDF r
    
-- | A PDF Xobject which can be drawn
class PDFXObject a where
    drawXObject :: PDFReference a -> Draw ()
    
    privateDrawXObject :: PDFReference a -> Draw ()
    privateDrawXObject (PDFReference r) = do
        newName <-
            registerResource "XObject"
                xobjects (\newMap s -> s { xobjects = newMap })
                (PDFReference r)
        tell . mconcat  $ [ serialize "\n/" 
                          , serialize newName
                          , serialize " Do"
                          ]
    drawXObject = privateDrawXObject
    
-- | An XObject
data AnyPdfXForm = forall a. (PDFXObject a,PdfObject a) => AnyPdfXForm a
instance PdfObject AnyPdfXForm where
    toPDF (AnyPdfXForm a) = toPDF a
instance PdfLengthInfo AnyPdfXForm where

instance PDFXObject AnyPdfXForm

data PDFXForm
instance PDFXObject PDFXForm
instance PdfObject PDFXForm where
    toPDF _ = noPdfObject
instance PdfLengthInfo PDFXForm where

instance PdfResourceObject (PDFReference PDFXForm) where
    toRsrc = AnyPdfObject
    
instance PdfResourceObject (PDFReference AnyPdfXForm) where
    toRsrc = AnyPdfObject
    

-- | Get the bounds for an xobject
getBoundInDraw :: Int -- ^ Reference
         -> Draw (PDFFloat,PDFFloat)  
getBoundInDraw ref = do
    theBounds <- asks xobjectBoundD
    return $ IM.findWithDefault (0.0,0.0) ref theBounds
 
-- | Get the bounds for an xobject
getBoundInPDF :: Monad m
              => Int -- ^ Reference
              -> PDFT m (PDFFloat,PDFFloat)
getBoundInPDF ref = do
    theBounds <- gets xobjectBound
    return $ IM.findWithDefault (0.0,0.0) ref theBounds
   
-----------
--
-- PDF types
--
------------

-- | The PDF Catalog
data PDFCatalog = PDFCatalog 
                   !(Maybe (PDFReference PDFOutline))
                   !(PDFReference PDFPages)
                   !PDFDocumentPageMode
                   !PDFDocumentPageLayout
                   !PDFViewerPreferences
                   ![(PDFName, AnyPdfObject)] -- Other entries (Metadata, OutputIntents, AF, Names)

-- | The PDF state
data PdfBuilder = PdfBuilder { supplySrc :: !Int -- ^ Supply of unique identifiers
                         , objects :: !(IM.IntMap AnyPdfObject) -- ^ Dictionary of PDF objects
                         , pages :: !Pages -- ^ Pages
                         , streams :: !(IM.IntMap ((Maybe (PDFReference PDFPage)),(DrawState,[B.ByteString]))) -- ^ Content of the streams: the bytes of each drawing, the last drawing first. See Note [Memory of the drawings] in Graphics.PDF.Document
                         , catalog :: !(PDFReference PDFCatalog) -- ^ Reference to the PDF catalog
                         , defaultRect :: !PDFRect -- ^ Default page size
                         , docInfo :: !PDFDocumentInfo -- ^ Document infos
                         , outline :: Maybe Outline -- ^ Root outline
                         , currentPage :: Maybe (PDFReference PDFPage) -- ^ Reference to the current page used to create outlines
                         , xobjectBound :: !(IM.IntMap (PDFFloat,PDFFloat)) -- ^ Width and height of xobjects
                         , firstOutline :: [Bool] -- ^ Used to improve the outline API
                         , fontFinalizers :: [M.Map String IS.IntSet -> PDF ()] -- ^ Run when the document is saved, with the glyph ids every stream used per font name (font subsetting)
                         , fontObjects :: M.Map B.ByteString Int -- ^ Font dictionaries that are written as objects. See Note [Font dictionaries are indirect objects] in Graphics.PDF
                         , pdfaSettings :: Maybe PDFA -- ^ Write the document as PDF/A (see "Graphics.PDF.Archive")
                         , associatedFiles :: [(T.Text, String, PDFReference PDFDictionary)] -- ^ Embedded files: name, MIME type and file specification, most recent first
                         , signatureValues :: [Int] -- ^ Signature dictionaries. See Note [Signature of a document] in Graphics.PDF.Signature
                         , signatureFields :: [Int] -- ^ Signature fields that are written
                         , documentProblems :: [String] -- ^ Why the document does not conform to what was asked of it (PDF/A, PDF/UA, the structure, the layers...), found when it is saved
                         , optionalContent :: !OptionalContentState -- ^ Layers. See Note [Optional content] in Graphics.PDF.OptionalContent
                         , structure :: {-# NOUNPACK #-} !StructureState -- ^ The structure tree. See Note [Structure tree] in Graphics.PDF.Structure
                         }
                         
-- | A PDF Page object
#ifndef __HADDOCK__
data PDFPage = PDFPage 
          !(Maybe (PDFReference PDFPages)) --  Reference to parent
          !(PDFRect) -- Media box
          !(PDFReference PDFStream) -- Reference to content
          !(Maybe (PDFReference PDFResource)) -- Reference to resources
          !(Maybe PDFFloat) -- Optional duration
          !(Maybe PDFTransition) -- Optional transition
          ![AnyPdfObject] -- Annotation array
          ![(PDFName, AnyPdfObject)] -- Other entries (StructParents, Tabs)
#else
data PDFPage
#endif

instance Show PDFPage where
    show _ = "PDFPage"
    
-- | List of all pages
newtype Pages = Pages (PDFTree PDFPage)

-- | PDF Pages
#ifndef __HADDOCK__
data PDFPages = PDFPages 
              !Int
              !(Maybe (PDFReference PDFPages)) -- Reference to parent 
              [Either (PDFReference PDFPages) (PDFReference PDFPage)]
#else
data PDFPages
#endif

-- | A PDF Transition
data PDFTransition = PDFTransition !PDFFloat !PDFTransStyle  
  deriving(Eq)


-- | Dimension of a transition
data PDFTransDimension = Horizontal | Vertical 
 deriving(Eq)


instance Show PDFTransDimension where
    show Horizontal = "H"
    show Vertical = "V"

-- | Direction of a transition
data PDFTransDirection = Inward | Outward deriving(Eq)

instance Show PDFTransDirection where
    show Inward = "I"
    show Outward = "O"

-- | Direction of a transition
data PDFTransDirection2 = LeftToRight
                        | BottomToTop -- ^ Wipe only
                        | RightToLeft -- ^ Wipe only
                        | TopToBottom
                        | TopLeftToBottomRight -- ^ Glitter only
                        deriving(Eq)

-- Note [The PDF monad transformer]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A document is built by actions on a PdfBuilder (object table, pages, pending
-- streams, outline...). PDFT m is StateT PdfBuilder m. The base monad m lets
-- the user interleave other effects with the construction of the document:
--
--   foo :: PDFT IO ()
--   foo = do
--     Right jpg <- liftIO (readJpegFile "map.jpg")
--     img <- createPDFJpeg jpg
--     ...
--
-- PDF is the pure case: PDFT Identity. The library functions are typed
-- "Monad m => PDFT m a" so that they work in every stack. They only use
-- MonadState PdfBuilder, so this generalization is free.
--
-- liftPDF runs a monomorphic PDF action in a different monad. It is the
-- method of the MonadPDF class, as liftIO is the method of MonadIO. PDFT m
-- is an instance, and so are these monad transformers on top of an instance:
-- ReaderT, ExceptT, MaybeT, IdentityT, ContT and the lazy and strict StateT,
-- WriterT and RWST. Thus liftPDF needs no explicit lift in a stack that has
-- PDFT below these transformers:
--
--   bar :: StateT Int (PDFT IO) ()
--   bar = do
--     page <- liftPDF (addPage Nothing)
--     ...
--
-- Graphics.PDF exports PdfBuilder as a type only. Its fields carry invariants
-- (e.g. supplySrc is above every key of objects and streams). The internal
-- module Graphics.PDF.Draw exports the fields: code that builds or modifies a
-- PdfBuilder directly must keep the invariants.

-- | The PDF monad transformer. See Note [The PDF monad transformer].
newtype PDFT m a = PDFT {unPDFT :: StateT PdfBuilder m a}
  deriving (Functor, Applicative, Monad, MonadState PdfBuilder, MonadTrans, MonadIO, MonadFail)

-- | The PDF Monad
type PDF = PDFT Identity

-- | The monads that can run a pure 'PDF' action: 'PDFT' and the monad
-- transformer stacks that have a 'PDFT' below. It has the same function for
-- 'PDF' as 'MonadIO' has for 'IO'.
--
-- An instance for a transformer @t@ on top of such a monad is:
--
-- > instance MonadPDF m => MonadPDF (t m) where
-- >   liftPDF = lift . liftPDF
--
-- See Note [The PDF monad transformer].
class (Monad m) => MonadPDF m where
  -- | Run a pure 'PDF' action in the monad
  liftPDF :: PDF a -> m a

instance (Monad m) => MonadPDF (PDFT m) where
  liftPDF (PDFT m) = PDFT (mapStateT (return . runIdentity) m)

instance MonadPDF m => MonadPDF (ReaderT r m) where
  liftPDF = lift . liftPDF

instance MonadPDF m => MonadPDF (ExceptT e m) where
  liftPDF = lift . liftPDF

instance MonadPDF m => MonadPDF (MaybeT m) where
  liftPDF = lift . liftPDF

instance MonadPDF m => MonadPDF (IdentityT m) where
  liftPDF = lift . liftPDF

instance MonadPDF m => MonadPDF (ContT r m) where
  liftPDF = lift . liftPDF

instance MonadPDF m => MonadPDF (StateT s m) where
  liftPDF = lift . liftPDF

instance MonadPDF m => MonadPDF (Strict.StateT s m) where
  liftPDF = lift . liftPDF

instance (Monoid w, MonadPDF m) => MonadPDF (Lazy.WriterT w m) where
  liftPDF = lift . liftPDF

instance (Monoid w, MonadPDF m) => MonadPDF (Strict.WriterT w m) where
  liftPDF = lift . liftPDF

instance (Monoid w, MonadPDF m) => MonadPDF (Lazy.RWST r w s m) where
  liftPDF = lift . liftPDF

instance (Monoid w, MonadPDF m) => MonadPDF (Strict.RWST r w s m) where
  liftPDF = lift . liftPDF

-- | Transition style
data PDFTransStyle = Split PDFTransDimension PDFTransDirection
                   | Blinds PDFTransDimension 
                   | Box  PDFTransDirection
                   | Wipe PDFTransDirection2
                   | Dissolve 
                   | Glitter PDFTransDirection2
                   deriving(Eq)

-- | Document metadata
data PDFDocumentInfo = PDFDocumentInfo {
                     author :: T.Text
                   , subject :: T.Text
                   , pageMode :: PDFDocumentPageMode
                   , pageLayout :: PDFDocumentPageLayout
                   , viewerPreferences :: PDFViewerPreferences
                   , compressed :: Bool
                   , objectStreams :: Bool
                     -- ^ Object streams and a cross-reference stream (PDF
                     -- 1.5): a smaller file. Only with 'compressed'. True by
                     -- default. See Note [Object streams of a document] in
                     -- Graphics.PDF
                   , documentTitle :: T.Text
                     -- ^ The title (Info @/Title@, and the metadata of a
                     -- PDF/A or PDF/UA document); empty for none
                   , documentLanguage :: T.Text
                     -- ^ The language of the document (catalog @/Lang@),
                     -- for example @en-GB@; empty for none
                   }


-- | What a PDF/A document declares and embeds besides its pages. Set it
-- with 'Graphics.PDF.Archive.setPDFA'.
data PDFA = PDFA {
    pdfaPart :: !Int -- ^ PDF/A part: 3, or 2 for a document without embedded files
  , pdfaConformance :: !String -- ^ conformance level: @B@, or @A@ for a tagged document (see "Graphics.PDF.Structure")
  , pdfaTitle :: !T.Text -- ^ document title (Info @/Title@ and @dc:title@); empty for none. 'documentTitle' gives the title of any document; when the two are set, they must be the same
  , pdfaOutputProfile :: !B.ByteString -- ^ the ICC profile of the output intent: an RGB profile such as sRGB, a CMYK profile or a gray profile
  , pdfaOutputCondition :: !T.Text -- ^ its @OutputConditionIdentifier@, e.g. @sRGB IEC61966-2.1@
  , pdfaExtensions :: [XMPExtension] -- ^ XMP properties outside the predefined schemas, with their PDF/A extension schema description
  }

-- | An XMP schema outside the ones PDF/A predefines: its properties are
-- written in the metadata, and described in a PDF/A extension schema.
data XMPExtension = XMPExtension {
    xmpSchemaName :: !T.Text -- ^ human-readable name of the schema
  , xmpNamespace :: !T.Text -- ^ namespace URI
  , xmpPrefix :: !T.Text -- ^ preferred prefix
  , xmpProperties :: [XMPProperty]
  }

-- | One simple (text-valued) property of an 'XMPExtension'.
data XMPProperty = XMPProperty {
    xmpPropName :: !T.Text
  , xmpPropValueType :: !T.Text -- ^ e.g. @Text@
  , xmpPropCategory :: !T.Text -- ^ @external@ or @internal@
  , xmpPropDescription :: !T.Text
  , xmpPropValue :: !T.Text
  }

-- | Document page mode
data PDFDocumentPageMode = UseNone
                       | UseOutlines
                       | UseThumbs
                       | FullScreen
                       deriving(Eq,Show)

-- | Document page layout
data PDFDocumentPageLayout = SinglePage
                           | OneColumn
                           | TwoColumnLeft
                           | TwoColumnRight
                           | TwoPageLeft
                           | TwoPageRight
                           deriving(Eq,Show)

-- | Viewer preferences
data PDFViewerPreferences = PDFViewerPreferences { hideToolbar :: Bool -- ^ To hide the toolbar
                          , hideMenuBar :: Bool -- ^ To hide the menubar
                          , hideWindowUI :: Bool -- ^ To hide the window
                          , fitWindow :: Bool -- ^ Fit window to screen
                          , centerWindow :: Bool -- ^ Center window on screen
                          , displayDoctitle :: Bool -- ^ Display the docu,ent title
                          , nonFullScreenPageMode :: PDFDocumentPageMode -- ^ Display mode when exiting the full screen mode
                          }

data PDFOutline = PDFOutline !(PDFReference PDFOutlineEntry) !(PDFReference PDFOutlineEntry)

instance PdfObject PDFOutline where
 toPDF (PDFOutline first lasto) = toPDF $ dictFromList $ [
    entry "Type" (PDFName $ "Outlines")
  , entry "First" first
  , entry "Last" lasto
  ]

instance PdfLengthInfo PDFOutline where

data OutlineStyle = NormalOutline
                  | ItalicOutline
                  | BoldOutline
                  deriving(Eq)

data PDFOutlineEntry = PDFOutlineEntry !PDFString 
                              !(PDFReference PDFOutlineEntry) -- Parent
                              !(Maybe (PDFReference PDFOutlineEntry)) -- Prev
                              !(Maybe (PDFReference PDFOutlineEntry)) -- Next
                              !(Maybe (PDFReference PDFOutlineEntry)) -- First
                              !(Maybe (PDFReference PDFOutlineEntry)) -- Last
                              Int -- Count of descendent (negative)
                              Destination
                              Color --
                              OutlineStyle 

data Destination = Destination !(PDFReference PDFPage) deriving(Eq,Show)

-- Outline types without a position pointer. The true outline is the derivative
type OutlineData = (PDFString,Maybe Color, Maybe OutlineStyle,Destination)
type Outline = OutlineLoc OutlineData

data Tree a = Node a [Tree a]

data OutlineCtx a = Top | Child { value :: a
                                , parent :: OutlineCtx a 
                                , lefts :: [Tree a]
                                , rights :: [Tree a]
                                }
                                

data OutlineLoc  a = OutlineLoc (Tree a) (OutlineCtx a)

instance PdfObject PDFViewerPreferences where
  toPDF (PDFViewerPreferences ht hm hwui fw cw ddt nfspm ) = toPDF $ dictFromList $
   [ entry "HideToolbar" ht
   , entry "HideMenubar" hm
   , entry "HideWindowUI" hwui
   , entry "FitWindow" fw
   , entry "CenterWindow" cw
   , entry "DisplayDocTitle" ddt
   , entry "NonFullScreenPageMode" (PDFName . show $ nfspm)
   ]

instance PdfLengthInfo PDFViewerPreferences where


instance Show PDFTransStyle where
   show (Split _ _) = "Split"
   show (Blinds _) = "Blinds"
   show (Box _) = "Box"
   show (Wipe _) = "Wipe"
   show (Dissolve) = "Dissolve"
   show (Glitter _) = "Glitter"

instance PdfObject PDFTransition where
 toPDF (PDFTransition d t) = toPDF $ dictFromList $
   [ entry "Type" (PDFName "Trans")
   , entry "S" (PDFName (show t))
   , entry "D" d
   ] ++ optionalDm t ++ optionalM t ++ optionalDi t
  where
    optionalDm (Split a _) = [ entry "Dm" (PDFName (show a))]
    optionalDm (Blinds a) = [ entry "Dm" (PDFName (show a))]
    optionalDm _ = []
    optionalM (Split _ a) = [ entry "M" (PDFName (show a))]
    optionalM (Box a) = [ entry "M" (PDFName (show a))]
    optionalM _ = []    
    optionalDi (Wipe a) = [ entry "Di" (floatDirection a)]
    optionalDi (Glitter a)  = [ entry "Di" (floatDirection a)]
    optionalDi _ = []  

instance PdfLengthInfo PDFTransition where

-- PDF Pages

instance PdfObject PDFPages where
 toPDF (PDFPages c Nothing l) = toPDF $ dictFromList $
  [ entry "Type" (PDFName "Pages")
  , entry "Kids" l
  , entry "Count" (PDFInteger $ c)
  ]
 toPDF (PDFPages c (Just theParent) l) = toPDF $ dictFromList $
  [ entry "Type" (PDFName "Pages")
  , entry "Parent" theParent
  , entry "Kids" l
  , entry "Count" (PDFInteger $ c)
  ]

instance PdfLengthInfo PDFPages where


instance PdfObject PDFPage where
 toPDF (PDFPage (Just theParent) box content theRsrc d t theAnnots extra) = toPDF $ dictFromList $
  [ entry "Type" (PDFName "Page")
  , entry "Parent" theParent
  , entry "MediaBox" box
  , entry "Contents" content
  , case theRsrc of
      Just res -> entry "Resources" res
      Nothing -> entry "Resources" emptyDictionary
  ] ++ (maybe [] (\x -> [entry "Dur" x]) d)
  ++ (maybe [] (\x -> [entry "Trans" x]) t)
  ++ ((\x -> if null x then [] else [entry "Annots" x]) theAnnots)
  ++ extra
 toPDF (PDFPage Nothing _ _ _ _ _ _ _) = noPdfObject

instance PdfLengthInfo PDFPage where

-- Main objects in a PDF document

instance PdfObject PDFCatalog where
 toPDF (PDFCatalog outlines lPages pgMode pgLayout viewerPrefs extra) = toPDF $ dictFromList $
   [ entry "Type" (PDFName "Catalog")
   , entry "Pages" lPages
   , entry "PageMode" (PDFName . show $ pgMode)
   , entry "PageLayout" (PDFName . show $ pgLayout)
   , entry "ViewerPreferences" viewerPrefs
   ] ++ (maybe [] (\x -> [entry "Outlines" x]) outlines)
   ++ extra

instance PdfLengthInfo PDFCatalog where

instance PdfObject OutlineStyle where
   toPDF NormalOutline = toPDF (PDFInteger 0)
   toPDF ItalicOutline = toPDF (PDFInteger 1)
   toPDF BoldOutline = toPDF (PDFInteger 2)

instance PdfLengthInfo OutlineStyle where

instance PdfObject PDFOutlineEntry where
 toPDF (PDFOutlineEntry title theParent prev next first theLast count dest color style) = 
     toPDF $ dictFromList $ [
        entry "Title" title
        , entry "Parent" theParent
        ]
      ++
      maybe [] (\x -> [entry "Prev" x]) prev
      ++
      maybe [] (\x -> [entry "Next" x]) next
      ++
      maybe [] (\x -> [entry "First" x]) first
      ++
      maybe [] (\x -> [entry "Last" x]) theLast
      ++
      [ entry "Count" (PDFInteger count)
      , entry "Dest" dest
      , entry "C" color
      , entry "F" style
      ]

instance PdfLengthInfo PDFOutlineEntry where


instance PdfObject Destination where
  toPDF (Destination r) = toPDF                [ AnyPdfObject r
                                               , AnyPdfObject . PDFName $ "Fit"
                                               ]

instance PdfLengthInfo Destination where

                                              
-- | The colour as an array of three RGB components.
-- See Note [Device colours]
instance PdfObject Color where
   toPDF c = let (r,g,b) = getRgbColor c in toPDF [r,g,b]

instance PdfLengthInfo Color where

-- Degree for a transition direction
floatDirection :: PDFTransDirection2 -> PDFFloat
floatDirection LeftToRight = 0
floatDirection BottomToTop = 90
floatDirection RightToLeft = 180 
floatDirection TopToBottom = 270
floatDirection TopLeftToBottomRight = 315


hsvToRgb :: (Double,Double,Double) -> (Double,Double,Double)
hsvToRgb (h,s,v) =
  let hi = fromIntegral (floor (h / 60) `mod` 6 :: Int) :: Double
      f = h/60 - hi
      p = v * (1-s)
      q = v * (1 - f*s)
      t = v * (1 - (1-f)*s) in
 case hi of
      0 -> (v,t,p)
      1 -> (q,v,p)
      2 -> (p,v,t)
      3 -> (p,q,v)
      4 -> (t,p,v)
      5 -> (v,p,q)
      _ -> error "Hue value incorrect"

getRgbColor :: Color -> (PDFFloat,PDFFloat,PDFFloat) 
getRgbColor (Rgb r g b) = (r, g, b)  
getRgbColor (Hsv h s v) = let (r,g,b) = hsvToRgb (h,s,v) in (r, g, b)  
-- See Note [Device colours]
getRgbColor (Gray g) = (g, g, g)
getRgbColor (Cmyk c m y k) = (1 - min 1 (c + k), 1 - min 1 (m + k), 1 - min 1 (y + k))

type FloatRGB  = (PDFFloat, PDFFloat, PDFFloat)
type FloatCMYK = (PDFFloat, PDFFloat, PDFFloat, PDFFloat)

class ColorTuple a where
    rgbHex :: a -> String
    colorComponents :: a -> [PDFFloat]
    colorDimensions :: f a e -> Int

instance ColorTuple PDFFloat where
    rgbHex c = printf "%02X" (byteFromFloat c)
    colorComponents c = [c]
    colorDimensions _ = 1

instance (a ~ PDFFloat, b ~ PDFFloat, c ~ PDFFloat) => ColorTuple (a,b,c) where
    rgbHex (r,g,b) =
        printf "%02X%02X%02X"
            (byteFromFloat r) (byteFromFloat g) (byteFromFloat b)
    colorComponents (r,g,b) = [r,g,b]
    colorDimensions _ = 3

instance
    (a ~ PDFFloat, b ~ PDFFloat, c ~ PDFFloat, d ~ PDFFloat) =>
        ColorTuple (a,b,c,d) where
    rgbHex (c,m,y,k) =
        printf "%02X%02X%02X%02X"
            (byteFromFloat c) (byteFromFloat m)
            (byteFromFloat y) (byteFromFloat k)
    colorComponents (c,m,y,k) = [c,m,y,k]
    colorDimensions _ = 4

byteFromFloat :: PDFFloat -> Int
byteFromFloat x = round $ min 255 $ max 0 $ x*255

pdfStreamFromLazyByteString :: C.ByteString -> PDFDictionary -> PDFStream
pdfStreamFromLazyByteString stream dict =
    PDFStream
        (BU.fromLazyByteString stream)
        False
        (Right . PDFLength . B.length $ stream)
        dict

data FunctionObject a e =
      FunctionObject (PDFReference PDFDictionary)
    | FunctionStream (PDFReference PDFStream)
    deriving (Eq, Ord)

rsrcFromSampled ::
    (ColorTuple a) =>
    PDFDictionary ->
    ((i, i) -> [Int]) -> Array i a -> PDFStream
rsrcFromSampled domain computeSizes arr =
    pdfStreamFromLazyByteString
        ((C.pack $ concatMap rgbHex $ Array.elems arr)
            <>
            C.pack " >")
        (pdfDictUnion domain . dictFromList $
           [entry "FunctionType" (PDFInteger 0),
            entry "Size" (computeSizes $ Array.bounds arr),
            entry "BitsPerSample" (PDFInteger 8),
            entry "Filter" (PDFName "ASCIIHexDecode")
            ])

-- | Interpolation function
rsrcFromInterpolated ::
    (ColorTuple a) =>
    PDFDictionary -> PDFFloat -> a -> a -> PDFDictionary
rsrcFromInterpolated domain n a b =
    pdfDictUnion domain . dictFromList $
                            [ entry "FunctionType" (PDFInteger 2)
                            , entry "C0" (colorComponents a)
                            , entry "C1" (colorComponents b)
                            , entry "N" n
                            ]

rsrcFromStitched ::
    (ColorTuple a, Expr.Result e) =>
    PDFDictionary ->
    Function1 Local a e -> [(PDFFloat, Function1 Local a e)] -> PDFDictionary
rsrcFromStitched domain part parts =
    let funcs = part : map snd parts in
    pdfDictUnion domain . dictFromList $
        [ entry "FunctionType" (PDFInteger 3)
        , entry "Bounds" (map fst parts)
        , entry "Encode" (concatMap (const [0,1::Int]) funcs)
        , entry "Functions" (map toRsrc funcs)
        ]

rsrcFromCalculator ::
    (Expr.Function f) => PDFDictionary -> f -> PDFStream
rsrcFromCalculator domain f =
    pdfStreamFromLazyByteString
        (C.cons '{' $ C.snoc (Expr.serialize f) '}')
        (pdfDictUnion domain . dictFromList $
            [entry "FunctionType" (PDFInteger 4)])


type ExprFloat = PDFExpression PDFFloat
type ExprRGB = (ExprFloat, ExprFloat, ExprFloat)
type ExprCMYK = (ExprFloat, ExprFloat, ExprFloat, ExprFloat)


data ColorSpace a e where
    GraySpace :: ColorSpace PDFFloat ExprFloat
    RGBSpace :: ColorSpace FloatRGB ExprRGB
    CMYKSpace :: ColorSpace FloatCMYK ExprCMYK

deriving instance Eq (ColorSpace a e)
deriving instance Ord (ColorSpace a e)

colorSpaceName :: ColorSpace a e -> PDFName
colorSpaceName space =
    case space of
        GraySpace -> PDFName "DeviceGray"
        RGBSpace -> PDFName "DeviceRGB"
        CMYKSpace -> PDFName "DeviceCMYK"

colorSpaceEntry :: ColorSpace a e -> (PDFName, AnyPdfObject)
colorSpaceEntry space = entry "ColorSpace" $ colorSpaceName space

rangeEntry :: (ColorTuple a) => f a e -> (PDFName, AnyPdfObject)
rangeEntry func =
    entry "Range" $ concat $ replicate (colorDimensions func) [0,1::Int]


data ColorFunction1 =
    forall a e.
    (ColorTuple a, Expr.Result e) =>
    ColorFunction1 (ColorSpace a e) (Function1 Local a e)

instance Eq ColorFunction1 where
    ColorFunction1 spaceA funcA == ColorFunction1 spaceB funcB  =
        case (spaceA, spaceB) of
            (GraySpace, GraySpace) -> funcA == funcB
            (RGBSpace, RGBSpace) -> funcA == funcB
            (CMYKSpace, CMYKSpace) -> funcA == funcB
            _ -> False

instance Ord ColorFunction1 where
    compare (ColorFunction1 spaceA funcA) (ColorFunction1 spaceB funcB) =
        case (spaceA, spaceB) of
            (GraySpace, GraySpace) -> compare funcA funcB
            (RGBSpace, RGBSpace) -> compare funcA funcB
            (CMYKSpace, CMYKSpace) -> compare funcA funcB
            (GraySpace, _) -> LT; (_, GraySpace) -> GT
            (RGBSpace,  _) -> LT; (_, RGBSpace)  -> GT


data ColorFunction2 =
    forall a e.
    (ColorTuple a, Expr.Result e) =>
    ColorFunction2 (ColorSpace a e) (Function2 Local a e)

instance Eq ColorFunction2 where
    ColorFunction2 spaceA funcA == ColorFunction2 spaceB funcB  =
        case (spaceA, spaceB) of
            (GraySpace, GraySpace) -> funcA == funcB
            (RGBSpace, RGBSpace) -> funcA == funcB
            (CMYKSpace, CMYKSpace) -> funcA == funcB
            _ -> False

instance Ord ColorFunction2 where
    compare (ColorFunction2 spaceA funcA) (ColorFunction2 spaceB funcB) =
        case (spaceA, spaceB) of
            (GraySpace, GraySpace) -> compare funcA funcB
            (RGBSpace, RGBSpace) -> compare funcA funcB
            (CMYKSpace, CMYKSpace) -> compare funcA funcB
            (GraySpace, _) -> LT; (_, GraySpace) -> GT
            (RGBSpace,  _) -> LT; (_, RGBSpace)  -> GT


data Global
data Local

data Function1 scope a e where
    GlobalFunction1 ::
        FunctionObject (PDFFloat -> a) (ExprFloat -> e) ->
        Function1 Local a e
    Sampled1 :: Array Int a -> Function1 Global a e
    Interpolated1 :: PDFFloat -> a -> a -> Function1 scope a e
    Stitched1 ::
        Function1 Local a e -> [(PDFFloat, Function1 Local a e)] ->
        Function1 scope a e
    Calculator1 :: (ExprFloat -> e) -> Function1 Global a e

instance
    (Local ~ scope, ColorTuple a, Eq a, Expr.Result e) =>
        Eq (Function1 scope a e) where
    a==b =
        case (a,b) of
            (GlobalFunction1 fa, GlobalFunction1 fb) -> fa == fb
            (Interpolated1 na xa ya, Interpolated1 nb xb yb) ->
                (na, xa, ya) == (nb, xb, yb)
            (Stitched1 partA partsA, Stitched1 partB partsB) ->
                (partA, partsA) == (partB, partsB)
            _ -> False

instance
    (Local ~ scope, ColorTuple a, Ord a, Expr.Result e) =>
        Ord (Function1 scope a e) where
    compare a b =
        case (a,b) of
            (GlobalFunction1 fa, GlobalFunction1 fb) -> compare fa fb
            (Interpolated1 na xa ya, Interpolated1 nb xb yb) ->
                compare (na, xa, ya) (nb, xb, yb)
            (Stitched1 partA partsA, Stitched1 partB partsB) ->
                compare (partA, partsA) (partB, partsB)
            (GlobalFunction1 _, _) -> LT
            (_, GlobalFunction1 _) -> GT
            (Interpolated1 _ _ _, _) -> LT
            (_, Interpolated1 _ _ _) -> GT


-- ToDo: would be more type-safe with non-empty: NonEmpty (NonEmpty [])
mapAdjacent :: (a -> a -> b) -> [a] -> [b]
mapAdjacent f xs = zipWith f xs (drop 1 xs)

linearStitched ::
    (ColorTuple a) => a -> [(PDFFloat, a)] -> a -> Function1 Local a e
linearStitched firstY nodes lastY =
    case mapAdjacent (Interpolated1 1)
            (firstY : map snd nodes ++ lastY : []) of
        [] -> error "list should be non-empty by construction"
        part:parts -> Stitched1 part (zip (map fst nodes) parts)

calculator1 :: (ExprFloat -> e) -> Function1 Global a e
calculator1 = Calculator1

domain1Dict :: (ColorTuple a) => f a e -> PDFDictionary
domain1Dict func =
    dictFromList [
        entry "Domain" [0,1::Int],
        rangeEntry func
    ]

instance
    (Local ~ scope, ColorTuple a, Expr.Result e) =>
        PdfResourceObject (Function1 scope a e) where
    toRsrc func =
        let domain = domain1Dict func in
        case func of
            GlobalFunction1 (FunctionObject obj) -> AnyPdfObject obj
            GlobalFunction1 (FunctionStream obj) -> AnyPdfObject obj
            Interpolated1 n x y ->
                AnyPdfObject $ rsrcFromInterpolated domain n x y
            Stitched1 part parts ->
                AnyPdfObject $ rsrcFromStitched domain part parts


data Function2 scope a e where
    GlobalFunction2 ::
        FunctionObject
            (PDFFloat -> PDFFloat -> a) (ExprFloat -> ExprFloat -> e) ->
        Function2 Local a e
    Sampled2 :: (Array (Int,Int) a) -> Function2 Global a e
    Calculator2 :: (ExprFloat -> ExprFloat -> e) -> Function2 Global a e

instance
    (Local ~ scope, ColorTuple a, Eq a, Expr.Result e) =>
        Eq (Function2 scope a e) where
    a==b =
        case (a,b) of
            (GlobalFunction2 fa, GlobalFunction2 fb) -> fa == fb

instance
    (Local ~ scope, ColorTuple a, Ord a, Expr.Result e) =>
        Ord (Function2 scope a e) where
    compare a b =
        case (a,b) of
            (GlobalFunction2 fa, GlobalFunction2 fb) -> compare fa fb

calculator2 :: (ExprFloat -> ExprFloat -> e) -> Function2 Global a e
calculator2 = Calculator2

domain2Dict :: (ColorTuple a) => f a e -> PDFDictionary
domain2Dict func =
    dictFromList [
        entry "Domain" [0,1, 0,1::Int],
        rangeEntry func
    ]

instance
    (Local ~ scope, ColorTuple a, Expr.Result e) =>
        PdfResourceObject (Function2 scope a e) where
    toRsrc func =
        case func of
            GlobalFunction2 (FunctionObject obj) -> AnyPdfObject obj
            GlobalFunction2 (FunctionStream obj) -> AnyPdfObject obj


-- | A shading
data PDFShading =
      FunctionalShading Matrix ColorFunction2
    | AxialShading PDFFloat PDFFloat PDFFloat PDFFloat ColorFunction1
    | RadialShading PDFFloat PDFFloat PDFFloat PDFFloat PDFFloat PDFFloat ColorFunction1
                deriving(Eq,Ord)

matrixCoefficients :: Matrix -> [PDFFloat]
matrixCoefficients (Matrix a b c d e f) = [a,b,c,d,e,f]

instance PdfResourceObject PDFShading where
      toRsrc (FunctionalShading mat (ColorFunction2 cs func)) =
          AnyPdfObject . dictFromList $
                                 [ entry "ShadingType" (PDFInteger $ 1)
                                 , entry "Matrix" (matrixCoefficients $ mat)
                                 , colorSpaceEntry cs
                                 , entry "Function" (toRsrc func)
                                 ]
      toRsrc (AxialShading x0 y0 x1 y1 (ColorFunction1 cs func)) =
          AnyPdfObject . dictFromList $
                                 [ entry "ShadingType" (PDFInteger $ 2)
                                 , entry "Coords" [x0,y0,x1,y1]
                                 , entry "Extend" [True, True]
                                 , colorSpaceEntry cs
                                 , entry "Function" (toRsrc func)
                                 ]
      toRsrc (RadialShading x0 y0 r0 x1 y1 r1 (ColorFunction1 cs func)) =
          AnyPdfObject . dictFromList $
                                 [ entry "ShadingType" (PDFInteger $ 3)
                                 , entry "Coords" [x0,y0,r0,x1,y1,r1]
                                 , entry "Extend" [True, True]
                                 , colorSpaceEntry cs
                                 , entry "Function" (toRsrc func)
                                 ]


newtype SoftMask = SoftMask (PDFReference PDFXForm)
    deriving (Eq, Ord)

instance PdfResourceObject SoftMask where
    toRsrc (SoftMask ref) =
        AnyPdfObject $
        dictFromList $
            entry "Type" (PDFName "ExtGState") :
            entry "SMask"
                (dictFromList $
                    entry "Type" (PDFName "Mask") :
                    entry "S" (PDFName "Luminosity") :
                    entry "G" ref :
                    []) :
            []


-- | Apply a transformation matrix to the current coordinate frame
applyMatrix :: Matrix -> Draw ()
applyMatrix m@(Matrix a b c d e f)  = do
    multiplyCurrentMatrixWith m
    tell . mconcat $ [ serialize '\n'
                     , toPDF a
                     , serialize ' '
                     , toPDF b
                     , serialize ' '
                     , toPDF c
                     , serialize ' '
                     , toPDF d
                     , serialize ' '
                     , toPDF e
                     , serialize ' '
                     , toPDF f
                     , serialize " cm"
                     ]
