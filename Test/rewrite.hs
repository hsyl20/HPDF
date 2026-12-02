---------------------------------------------------------
-- |
-- Read a PDF file, and write it again with one cross-reference table.
-- The other commands list or change the layers of the file, or print its
-- structure tree.
--
-- > cabal run HPDF-Rewrite-Demo -- in.pdf out.pdf
-- > cabal run HPDF-Rewrite-Demo -- layers in.pdf
-- > cabal run HPDF-Rewrite-Demo -- hide in.pdf LAYER out.pdf
-- > cabal run HPDF-Rewrite-Demo -- remove in.pdf LAYER out.pdf
-- > cabal run HPDF-Rewrite-Demo -- page in.pdf PAGE NAME out.pdf
-- > cabal run HPDF-Rewrite-Demo -- structure in.pdf
--
-- LAYER is the object number of a layer ("layers" lists them). "page"
-- puts the content of a page (0 is the first one) in a new layer, which
-- is hidden. "structure" prints the structure tree (tagged PDF).
--
-- The names (of the layers, of the structure types and of the roles) and
-- the language of the document are printed with '?' in place of their
-- control characters.
-- The other texts are printed with Haskell escapes ('show'). Thus a file
-- cannot send commands to the terminal.
---------------------------------------------------------
module Main (main) where

import Data.Char (isControl)
import qualified Data.IntMap as IM
import qualified Data.Text as T
import qualified Graphics.PDF.File as F
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["layers", i] -> do
      file <- read_file i
      layers <- either die return (F.readLayers file)
      mapM_ (\(n, name, o) -> putStrLn (show n ++ "\t" ++ printable name ++ "\t" ++ show o)) (F.fileLayers layers)
      putStrLn ("panel: " ++ show (F.filePanel layers))
      putStrLn ("radio groups: " ++ show (F.fileRadioGroups layers))
      mapM_ (\c -> putStrLn ("configuration: " ++ show c)) (F.fileConfigs layers)
    ["hide", i, l, o] -> do
      file <- read_file i
      n <- number l
      layers <- either die return (F.readLayers file)
      let hidden = layers {F.fileLayers = [ if m == n then (m, t, opts {F.layerVisible = False}) else x
                                          | x@(m, t, opts) <- F.fileLayers layers ]}
      either die (write o) (F.writeLayers hidden file)
    ["remove", i, l, o] -> do
      file <- read_file i
      n <- number l
      either die (write o) (F.removeLayer F.defaultLimits n file)
    ["page", i, p, name, o] -> do
      file <- read_file i
      page <- number p
      (n, file') <- either die return (F.addLayer (T.pack name) F.defaultLayerOptions {F.layerVisible = False} file)
      either die (write o) (F.putPageInLayer n page file' >>= F.putAnnotationsInLayer n page)
    ["structure", i] -> do
      file <- read_file i
      s <- either die return (F.readStructure F.defaultLimits file)
      let pages = IM.fromList (zip (map fst (F.pdfPages file)) [0 :: Int ..])
          page p = maybe "" (\n -> " page " ++ maybe ("object " ++ show n) show (IM.lookup n pages)) p
          text name = maybe "" (\t -> " " ++ name ++ "=" ++ show (T.unpack t))
          node depth n = do
            putStrLn $ replicate (2 * depth) ' ' ++ printable (F.nodeType n)
              ++ maybe "" (\t -> if F.structTypeName t == F.nodeType n then "" else " (" ++ printable (F.structTypeName t) ++ ")") (F.nodeStandardType n)
              ++ maybe "" (\o -> " object " ++ show o) (F.nodeObject n)
              ++ text "title" (F.nodeTitle n) ++ text "lang" (F.nodeLanguage n)
              ++ text "alt" (F.nodeAlt n) ++ text "actual" (F.nodeActualText n) ++ text "expansion" (F.nodeExpansion n)
              ++ maybe "" (\x -> " id=" ++ show x) (F.nodeId n)
              ++ (if null (F.nodeAttributes n) then "" else " " ++ show (F.nodeAttributes n))
            mapM_ (kid (depth + 1)) (F.nodeKids n)
          kid depth k = case k of
            F.KidElement n -> node depth n
            F.KidContent p st m -> putStrLn (replicate (2 * depth) ' ' ++ "mcid " ++ show m ++ page p ++ maybe "" (\x -> " stream " ++ show x) st)
            F.KidObject p o -> putStrLn (replicate (2 * depth) ' ' ++ "object " ++ show o ++ page p)
      mapM_ (\l -> putStrLn ("language: " ++ printable l)) (F.structureLanguage s)
      mapM_ (\(a, b) -> putStrLn ("role: " ++ printable a ++ " -> " ++ printable b)) (F.structureRoleMap s)
      mapM_ (node (0 :: Int)) (F.structureRoots s)
    [i, o] -> read_file i >>= write o
    _ -> die "usage: HPDF-Rewrite-Demo IN.pdf OUT.pdf | layers IN.pdf | hide IN.pdf LAYER OUT.pdf | remove IN.pdf LAYER OUT.pdf | page IN.pdf PAGE NAME OUT.pdf | structure IN.pdf"
  where
    read_file i = F.readPdfFile i >>= either die return
    -- a text with '?' in place of its control characters (C0, DEL and C1)
    printable = map (\c -> if isControl c then '?' else c) . T.unpack
    number s = maybe (die ("not a number: " ++ s)) return (readMaybe s)
    write o file = do
      F.writePdfFile o file
      putStrLn (o ++ " written: " ++ show (IM.size (F.pdfObjects file)) ++ " objects")
