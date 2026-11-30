---------------------------------------------------------
-- |
-- Copyright   : (c) 2006-2016, alpheccar.org
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- Low level page management
---------------------------------------------------------
-- #hide
module Graphics.PDF.Pages(
 -- * Low level stuff
 -- ** Document management
   standardViewerPrefs
 -- ** Page management
 , findPage
 , recordPage
 , noPages
 , addPages
 , getCurrentPage
 -- ** PDF Object management
 , addObject
 , supply
 , updateObject
 , addOutlines
 , insertDown
 , insertRight
 , up
 , createContent
 , recordBound
 , setPageResource
 , setPageAnnotations
 , addPageEntries
 , readType1Font
 , readType1FontWithEncoding
 , mkType1Font
 ) where

import qualified Data.IntMap as IM
import Graphics.PDF.Fonts.Encoding(Encodings(..))
import Control.Monad.State
import Control.Monad (when)
import Data.Maybe (isJust)
import Graphics.PDF.LowLevel.Types
import Graphics.PDF.Draw
import qualified Graphics.PDF.Data.PDFTree as PT hiding(PDFTree,Key)
import Graphics.PDF.Resources
import Graphics.PDF.Fonts.Type1
import Data.List(zip4)
import Graphics.PDF.Fonts.Font
import Graphics.PDF.Data.PDFTree(PDFTree,Key)
import Control.Monad.Writer 
import Data.Binary.Builder(fromByteString, toLazyByteString)
import Graphics.PDF.Fonts.FontTypes(FontData(..))
import Text.Parsec.Error (ParseError)

-- | Change a page, when the document has it
modify_page :: Monad m => (PDFPage -> PDFPage) -> PDFReference PDFPage -> PDFT m ()
modify_page f page = modifyStrict $ \s -> case findPage page (pages s) of
    Nothing -> s
    Just p -> s {pages = recordPage page (f p) (pages s)}

-- | Set page annotations. In a tagged document, a page with annotations
-- also gets /Tabs /S (see Note [PDF/UA] in
-- Graphics.PDF.LowLevel.StructureTree).
setPageAnnotations :: Monad m => [AnyAnnotation] -> PDFReference PDFPage -> PDFT m ()
setPageAnnotations an page = do
    known <- gets (isJust . findPage page . pages)
    when known $ do
        refs <- mapM (\x -> addAnnotation x >>= return . AnyPdfObject) an
        -- the tab order of the structure (PDF/UA needs it): see Note
        -- [PDF/UA] in Graphics.PDF.LowLevel.StructureTree
        tagged_document <- gets (not . IM.null . stElements . structure)
        let tabs = [ entry "Tabs" (PDFName "S") | tagged_document, not (null refs) ]
        modify_page (\(PDFPage a b c d e f _ x) -> PDFPage a b c d e f refs (x ++ tabs)) page

-- | Set page resource
setPageResource :: Monad m => PDFReference PDFResource -> PDFReference PDFPage -> PDFT m ()
setPageResource newr = modify_page (\(PDFPage a b c _ e f g x) -> PDFPage a b c (Just newr) e f g x)

-- | Add entries to a page dictionary.
addPageEntries :: Monad m => [(PDFName, AnyPdfObject)] -> PDFReference PDFPage -> PDFT m ()
addPageEntries new = modify_page (\(PDFPage a b c d e f g x) -> PDFPage a b c d e f g (x ++ new))

-- | Create a new empty content for a page
createContent :: Monad m => Draw a -- ^ List of drawing commands
              -> Maybe (PDFReference PDFPage)
              -> PDFT m (PDFReference PDFStream) -- ^ Reference to the drawing
createContent d page = do
  -- Create a new stream referenbce
  streamref <- supply
  myBounds <- gets xobjectBound
  -- The drawing is not evaluated here.
  -- See Note [Memory of the drawings] in Graphics.PDF.Document
  let (_,state',w') = runDrawing d (emptyEnvironment {streamId = streamref, xobjectBoundD = myBounds}) (emptyDrawState streamref)
  modifyStrict $ \s -> s {streams = IM.insert streamref (page,(state',[toLazyByteString w'])) (streams s)}
  return (PDFReference streamref)

-- | Returns a new unique identifier
supply :: Monad m => PDFT m Int
supply = do
          r <- gets supplySrc
          modifyStrict $ \s -> s {supplySrc = r+1}
          return r
     
-- | Add an object to the PDF object dictionary and return a PDF reference     
addObject :: (PdfObject a, PdfLengthInfo a, Monad m) => a -> PDFT m (PDFReference a)
addObject a = do
  r <- supply
  modifyStrict $ \s -> s {objects = IM.insert r (AnyPdfObject a) (objects s)}
  return (PDFReference r)
  

-- | Update a referenced object with a new one
updateObject :: (PdfObject a, PdfLengthInfo a, Monad m) => PDFReference a -- ^ Reference to the initial object
             -> a -- ^ New value
             -> PDFT m ()
updateObject (PDFReference i) obj = do
   modifyStrict $ \s -> s {objects = IM.insert i (AnyPdfObject obj) (objects s)}


                          

                  
standardViewerPrefs :: PDFViewerPreferences
standardViewerPrefs = PDFViewerPreferences False False False False False False UseNone


                        




-- | Record the page in the page catalog
recordPage :: PDFReference  PDFPage -- ^ Reference to the page
           -> PDFPage -- ^ Page content
           -> Pages -- ^ Pages n the documents
           -> Pages
recordPage pageref page (Pages lPages) = Pages (PT.insert pageref page lPages)

-- | Find a page in the catalog
findPage :: PDFReference PDFPage -- ^ Reference to the page
         -> Pages -- ^ Pages in the document
         -> Maybe PDFPage -- ^ Page content if found
findPage page (Pages lPages) = PT.lookup page lPages

-- | Add a node PDFTree object
nodePage :: Monad m => Maybe (PDFReference PDFPages) -- ^ Parent node
         -> PDFTree PDFPage -- ^ Left tree
         -> PDFTree PDFPage -- ^ Right tree
         -> PDFT m (Int,PDFReference PDFPages) -- ^ PDF reference to the new node pointing to the left and right ones
nodePage ref l r = do
    n <- supply
    -- Reserve an identifier for the root page object
    let pRef = (PDFReference n) :: PDFReference PDFPages
    (sl,lr) <- PT.fold2 (Just pRef) nodePage leafPage l
    (sr,rr) <- PT.fold2 (Just pRef) nodePage leafPage r
    let len = sl + sr
    case (PT.isLeaf l,PT.isLeaf r) of
        (False,False) -> updateObject pRef $ PDFPages len ref [Left lr,Left rr]
        (True,False) -> updateObject pRef $ PDFPages len ref [Right (PT.keyOf l),Left rr]
        (False,True) -> updateObject pRef $ PDFPages len ref [Left lr,Right (PT.keyOf r)]
        (True,True) -> updateObject pRef $ PDFPages len ref [Right (PT.keyOf l),Right (PT.keyOf r)]
    return (len,pRef)
        
  
-- | Add a page to the PDG object dictionary
leafPage :: Monad m => Maybe (PDFReference PDFPages) -- ^ Page parent if any
         -> Key PDFPage -- ^ Page reference
         -> PDFPage -- ^ Page data
         -> PDFT m (Int,PDFReference PDFPages)  -- ^ Reference to a PDFPages objects
leafPage (Just ref) (PDFReference objectnb) (PDFPage _ a b c d e f g) = do
      modifyStrict $ \s -> s {objects = IM.insert objectnb (AnyPdfObject $ PDFPage (Just ref) a b c d e f g) (objects s) }
      return (1,ref)
      
leafPage Nothing p@(PDFReference objectnb) (PDFPage _ a b c d e f g) = do
     n <- supply
     -- Reserve an identifier for the root page object
     let pRef = (PDFReference n) :: PDFReference PDFPages
     updateObject pRef $ PDFPages 1 Nothing [Right p]
     modifyStrict $ \s -> s {objects = IM.insert objectnb (AnyPdfObject $ PDFPage (Just pRef) a b c d e f g) (objects s) }
     return (1,pRef)   
                  
-- | Add all pages to the PDF object dictionary
addPages :: Monad m => PDFT m (PDFReference PDFPages)
addPages = do
    Pages lPages <- gets pages
    (_,r) <- PT.fold2 Nothing nodePage leafPage lPages
    return r
    
-- | Empty page catalog
noPages :: Pages
noPages = Pages (PT.empty)
      

-- insert a subtree to the right of the current node
insertRight :: a -> OutlineLoc a -> OutlineLoc a
insertRight _ (OutlineLoc _ Top) = error "Cannot insert right of the top node"
insertRight t' (OutlineLoc t c  ) = let c' = Child { value = value c
                                                   , parent = parent c
                                                   , rights = rights c
                                                   , lefts  = lefts c ++ [t] }
                               in OutlineLoc (Node t' []) c'
                              
insertDown :: a -> OutlineLoc a -> OutlineLoc a
insertDown t' (OutlineLoc (Node v cs) c) = let c' = Child { value = v
                                                          , parent = c
                                                          , rights = []
                                                          , lefts  = cs 
                                                          }
                                in  OutlineLoc (Node t' []) c'
                                
-- move up
up :: OutlineLoc a -> OutlineLoc a
up (OutlineLoc _ Top            ) = error "Cannot go up from the top node"
up (OutlineLoc t (Child v c ls rs)) = let t' = Node v  (ls ++ [t] ++ rs)
                                  in OutlineLoc t' c
                              

addOutlines :: Monad m => Maybe Outline -> PDFT m (Maybe (PDFReference PDFOutline))
addOutlines Nothing = return Nothing
addOutlines (Just r) = do
  let (Node _ l) = toTree r
  if null l
    then return Nothing
    else do
      rootRef <- supply
      (first,end) <- createOutline (PDFReference rootRef) l
      let outlineCatalog = PDFOutline first end
      updateObject (PDFReference rootRef) outlineCatalog
      return (Just (PDFReference rootRef))
      
 
createOutline :: Monad m => PDFReference PDFOutlineEntry -> [Tree OutlineData] -> PDFT m (PDFReference PDFOutlineEntry,PDFReference PDFOutlineEntry)
createOutline r children = do
    -- Get references for all these outlines
    refs' <- mapM (const (supply >>= return . PDFReference)) children
    -- (previousRef, currentRef, currentNode, nextRef)
    let justs = map Just refs'
        refs = zip4 (Nothing : justs) refs' children (drop 1 justs ++ [Nothing])
    mapM_ addEntry refs
    case refs' of
      first : _ -> return (first, last refs')
      -- 'addOutlines' and 'addEntry' call this function only with children
      [] -> error "createOutline: an outline level has no entry"
 where
    addEntry (prev,current,Node (title,col,style,dest) c,next) = do
        (f,e) <- if (null c) 
            then 
                return (Nothing,Nothing) 
            else
                createOutline current c >>= \(x,y) -> return (Just x,Just y)
        let o = PDFOutlineEntry title
                                r -- Parent
                                prev -- Prev
                                next
                                f
                                e
                                (-(length c))
                                dest
                                (maybe (Rgb 0 0 0) id col)
                                (maybe NormalOutline id style)
        updateObject current o
    

toTree :: OutlineLoc a -> Tree a
toTree (OutlineLoc a Top) = a
toTree a = toTree (up a)


-- | Reference to the last created page
getCurrentPage :: Monad m => PDFT m (Maybe (PDFReference PDFPage))
getCurrentPage = gets currentPage

-- | Record bound of an xobject
recordBound :: Monad m => Int -- ^ Reference
            -> PDFFloat -- ^ Width
            -> PDFFloat -- ^ Height
            -> PDFT m ()
recordBound ref width height = modifyStrict $ \s -> s {xobjectBound = IM.insert ref (width,height) (xobjectBound s)}


-- | Create an embedded font
createEmbeddedFont :: Monad m => FontData -> PDFT m (PDFReference EmbeddedFont)
createEmbeddedFont (Type1Data d) = do 
    let (d', l1, l2, l3) = type1FontFile d
        lens = dictFromList [ entry "Length1" (PDFInteger l1)
                            , entry "Length2" (PDFInteger l2)
                            , entry "Length3" (PDFInteger l3)
                            ]
    PDFReference s <- createContent (tell $ fromByteString d') Nothing 
    modifyStrict $ \st -> st {streams = IM.adjust (\(p,(state',w')) -> (p,(state' {otherRsrcs = pdfDictUnion lens (otherRsrcs state')},w'))) s (streams st)}
    return (PDFReference s)

-- | Create a type 1 font from pfb and afm files
readType1Font
  :: FilePath -- ^ Path to pfb file
  -> FilePath -- ^ Path to afm file
  -> IO (Either ParseError Type1FontStructure)
readType1Font = readType1FontWithEncoding AdobeStandardEncoding

-- | Create a type 1 font from pfb and afm files, using the specified encoding
--
-- Say you've edited a font in fontforge and put a snowman on the
-- glyph with the name "a" and exported as snowman.pfb, you can
--
-- >> readType1FontWithEncoding (OtherEncoding (M.singleton "a" '☃'))  "./snowman.pfb" "./snowman.afm"
readType1FontWithEncoding
  :: Encodings
  -> FilePath -- ^ Path to pfb file
  -> FilePath -- ^ Path to afm file
  -> IO (Either ParseError Type1FontStructure)
readType1FontWithEncoding encoding pfb afmPath = do
  fd <- readFontData pfb
  result <- readAfmData afmPath
  case result of
    Left pe -> pure $ Left pe
    Right afm -> Right <$> mkType1FontStructure encoding fd afm

-- | Given a correctly parsed output of 'readType1Font' or
-- 'readType1FontWithEncoding', create a font usable inside the PDF
--
-- >>> myFontStructureOrError <- readType1Font "./myfont.pfb" "./myfont.afm"
-- >>> case myFontStructureOrError of
-- >>>   Left msg -> error msg
-- >>>   Right myFontStructure -> run docInfo docRect $ do
-- >>>       myFont <- mkType1Font myFontStructure
-- >>>       …
mkType1Font :: Monad m => Type1FontStructure -> PDFT m AnyFont
mkType1Font (Type1FontStructure fd fs) = do
   ref <- createEmbeddedFont fd
   return (AnyFont $ Type1Font fs ref)
