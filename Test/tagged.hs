{-# LANGUAGE OverloadedStrings #-}
---------------------------------------------------------
-- |
-- Copyright   : (c) 2026, HPDF contributors
-- License     : BSD-style
--
-- Stability   : experimental
-- Portability : portable
--
-- A tagged document that is PDF/A-3a and PDF/UA-1: headings, paragraphs
-- (one continues on the second page), a list, a table, a figure with an
-- alternative text, a link, and headers and footers that are artifacts.
--
-- > cabal run HPDF-Tagged-Demo -- [font.ttf] [sRGB.icc]
--
-- Writes tagged.pdf. Without arguments, it uses DejaVu Sans or Noto Sans
-- and an sRGB profile from the usual system locations.
---------------------------------------------------------
module Main where

import Graphics.PDF hiding (Note)
import Graphics.PDF.Archive
import Graphics.PDF.Structure
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import Control.Monad (filterM, forM_)
import Data.List (isSuffixOf)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)

systemFonts :: [FilePath]
systemFonts =
  [ "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
  , "/usr/share/fonts/TTF/DejaVuSans.ttf"
  , "/usr/share/fonts/dejavu/DejaVuSans.ttf"
  , "/usr/share/fonts/truetype/noto/NotoSans-Regular.ttf"
  ]

systemProfiles :: [FilePath]
systemProfiles =
  [ "/usr/share/color/icc/colord/sRGB.icc"
  , "/usr/share/color/icc/ghostscript/srgb.icc"
  ]

firstFile :: String -> [FilePath] -> IO FilePath
firstFile what paths = do
  found <- filterM doesFileExist paths
  case found of
    p : _ -> return p
    [] -> do
      putStrLn ("usage: HPDF-Tagged-Demo [FONT.ttf] [sRGB.icc] (no " ++ what ++ " found in the usual places)")
      exitFailure

main :: IO ()
main = do
  args <- getArgs
  fontPath <- firstFile "TrueType font" (filter (".ttf" `isSuffixOf`) args ++ systemFonts)
  iccPath <- firstFile "sRGB ICC profile" (filter (".icc" `isSuffixOf`) args ++ systemProfiles)
  Right fontData <- readTrueTypeFont fontPath
  icc <- BL.readFile iccPath
  let info = standardDocInfo { author = "HPDF", compressed = True
                             , documentTitle = "Tagged PDF in HPDF", documentLanguage = "en-GB" }
  -- renderPdfE gives the problems: for example content that is not tagged
  case renderPdfE info (PDFRect 0 0 420 300) (document fontData icc) of
    Left problems -> mapM_ putStrLn problems >> exitFailure
    Right bytes -> do
      BL.writeFile "tagged.pdf" bytes
      putStrLn ("tagged.pdf written with " ++ fontPath ++ " and " ++ iccPath)

document :: TrueTypeFontData -> BL.ByteString -> PDF ()
document fontData icc = do
  setPDFA (pdfa3b icc) { pdfaConformance = "A" }
  setPDFUA
  font <- mkTrueTypeFont fontData
  let write size x y t = drawText $ text (PDFFont font size) x y t
      pageArtifacts n = do
        artifact ArtifactHeader $ write 8 24 284 "Tagged PDF in HPDF"
        artifact ArtifactFooter $ write 8 390 10 (T.pack (show (n :: Int)))
        artifact ArtifactLayout $ stroke (Line 24 278 396 278)
  doc <- newStructElement Document defaultStructOptions Nothing
  h1 <- newStructElement H1 defaultStructOptions (Just doc)
  intro <- newStructElement P defaultStructOptions (Just doc)
  page1 <- addPage Nothing
  drawWithPage page1 $ do
    pageArtifacts 1
    tagged h1 $ write 16 24 250 "Tagged PDF in HPDF"
    tagged intro $ do
      write 10 24 226 "A screen reader reads this document in the order of its structure tree. "
      write 10 24 212 "This paragraph continues on the next page:"
  -- a list
  h2 <- newStructElement H2 defaultStructOptions (Just doc)
  list <- newStructElement L defaultStructOptions {structAttributes = [Numbering ListDecimal]} (Just doc)
  drawWithPage page1 $ tagged h2 $ write 12 24 186 "A list"
  forM_ (zip [1 :: Int ..] ["Headings and paragraphs", "Lists and tables", "Figures and links"]) $ \(i, t) -> do
    item <- newStructElement LI defaultStructOptions (Just list)
    label <- newStructElement Lbl defaultStructOptions (Just item)
    body <- newStructElement LBody defaultStructOptions (Just item)
    let y = 170 - 14 * fromIntegral i
    drawWithPage page1 $ do
      tagged label $ write 10 32 y (T.pack (show i ++ "."))
      tagged body $ write 10 48 y t
  -- a figure
  figure <- newStructElement Figure defaultStructOptions
    { structAlt = Just "A blue square", structAttributes = [BBox 300 100 380 180] } (Just doc)
  caption <- newStructElement Caption defaultStructOptions (Just doc)
  drawWithPage page1 $ do
    tagged figure $ do
      fillColor (Rgb 0.2 0.4 0.8)
      fill (Rectangle (300 :+ 100) (380 :+ 180))
    tagged caption $ write 9 300 88 "Figure 1: a square"
  -- the second page: the rest of the paragraph, a table, and a remark
  -- with a link
  page2 <- addPage Nothing
  drawWithPage page2 $ do
    pageArtifacts 2
    tagged intro $ write 10 24 250 "the elements of a structure tree can be on several pages."
  table <- newStructElement Table defaultStructOptions (Just doc)
  let rows = [["Type", "Tag"], ["Heading", "H1"], ["Paragraph", "P"]]
  forM_ (zip [0 :: Int ..] rows) $ \(r, cells) -> do
    row <- newStructElement TR defaultStructOptions (Just table)
    forM_ (zip [0 :: Int ..] cells) $ \(c, t) -> do
      cell <- if r == 0
        then newStructElement TH defaultStructOptions {structAttributes = [Scope ScopeColumn]} (Just row)
        else newStructElement TD defaultStructOptions (Just row)
      drawWithPage page2 $ tagged cell $ write 10 (24 + 100 * fromIntegral c) (200 - 16 * fromIntegral r) t
  remark <- newStructElement (Custom "Remark" Note) defaultStructOptions (Just doc)
  drawWithPage page2 $ tagged remark $ write 10 24 120 "A link to the first page: "
  -- after the text of the remark: the link is the next child of the remark
  link <- newStructElement Link defaultStructOptions (Just remark)
  drawWithPage page2 $ do
    tagged link $ write 10 150 120 "page 1"
    taggedAnnotation link (PDFLink "Go to the first page" [148, 116, 186, 132] page1 0 300 False)
