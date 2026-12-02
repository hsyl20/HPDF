{-# LANGUAGE OverloadedStrings #-}
-- | Fixtures and functions that the test modules share
module Tests.Common where

import Test.Tasty (TestName, TestTree)
import Test.Tasty.HUnit (Assertion, testCaseInfo)
import qualified Test.Tasty.HUnit as HUnit
import Control.Exception (Exception, catch, throwIO)
import GHC.Stack (HasCallStack)
import Graphics.PDF
import qualified Graphics.PDF.File as F
import Data.Maybe (fromMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as BL
import qualified Data.IntMap.Strict as IM
import qualified Data.Map as M
import qualified Data.Set as S
import Control.Monad (filterM)
import Data.Char (ord)
import Data.Word (Word8)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)

-- Note [Assertions of the tests]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The tests use tasty and tasty-hunit. The functions below give the
-- assertions the form that the tests had with HTF: 'assertEqual' and
-- 'assertBool' have no message. They have a call stack, so that a failure
-- gives the line of the test.
--
-- A test can be skipped ('skipTest'), for example when the machine has no
-- TrueType font. tasty has no state for this: 'test' runs the test with
-- 'testCaseInfo', and a skipped test succeeds with the reason as its
-- information.

-- | A test case. See Note [Assertions of the tests]
test :: TestName -> Assertion -> TestTree
test name assertion = testCaseInfo name $
  (assertion >> return "") `catch` \(SkippedTest reason) -> return ("skipped: " ++ reason)

newtype SkippedTest = SkippedTest String deriving (Show)

instance Exception SkippedTest

-- | Stop the test, which is then skipped and not failed.
-- See Note [Assertions of the tests]
skipTest :: String -> IO a
skipTest = throwIO . SkippedTest

assertEqual :: (HasCallStack, Eq a, Show a) => a -> a -> Assertion
assertEqual = HUnit.assertEqual ""

assertBool :: HasCallStack => Bool -> Assertion
assertBool = HUnit.assertBool "the condition is false"

assertBoolVerbose :: HasCallStack => String -> Bool -> Assertion
assertBoolVerbose = HUnit.assertBool

assertFailure :: HasCallStack => String -> IO a
assertFailure = HUnit.assertFailure

raw_jpeg :: String
raw_jpeg = "data:image/jpeg;base64,/9j/4AAQSkZJRgABAQEAYABgAAD/4RDcRXhpZgAATU0AKgAAAAgABAE7AAIAAAAGAAAISodpAAQAAAABAAAIUJydAAEAAAAMAAAQyOocAAcAAAgMAAAAPgAAAAAc6gAAAAgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAFNjb3R0AAAFkAMAAgAAABQAABCekAQAAgAAABQAABCykpEAAgAAAAMwNwAAkpIAAgAAAAMwNwAA6hwABwAACAwAAAiSAAAAABzqAAAACAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAMjAxNDoxMjowNiAwOTo0Mzo1MQAyMDE0OjEyOjA2IDA5OjQzOjUxAAAAUwBjAG8AdAB0AAAA/+ELGGh0dHA6Ly9ucy5hZG9iZS5jb20veGFwLzEuMC8APD94cGFja2V0IGJlZ2luPSfvu78nIGlkPSdXNU0wTXBDZWhpSHpyZVN6TlRjemtjOWQnPz4NCjx4OnhtcG1ldGEgeG1sbnM6eD0iYWRvYmU6bnM6bWV0YS8iPjxyZGY6UkRGIHhtbG5zOnJkZj0iaHR0cDovL3d3dy53My5vcmcvMTk5OS8wMi8yMi1yZGYtc3ludGF4LW5zIyI+PHJkZjpEZXNjcmlwdGlvbiByZGY6YWJvdXQ9InV1aWQ6ZmFmNWJkZDUtYmEzZC0xMWRhLWFkMzEtZDMzZDc1MTgyZjFiIiB4bWxuczpkYz0iaHR0cDovL3B1cmwub3JnL2RjL2VsZW1lbnRzLzEuMS8iLz48cmRmOkRlc2NyaXB0aW9uIHJkZjphYm91dD0idXVpZDpmYWY1YmRkNS1iYTNkLTExZGEtYWQzMS1kMzNkNzUxODJmMWIiIHhtbG5zOnhtcD0iaHR0cDovL25zLmFkb2JlLmNvbS94YXAvMS4wLyI+PHhtcDpDcmVhdGVEYXRlPjIwMTQtMTItMDZUMDk6NDM6NTEuMDcyPC94bXA6Q3JlYXRlRGF0ZT48L3JkZjpEZXNjcmlwdGlvbj48cmRmOkRlc2NyaXB0aW9uIHJkZjphYm91dD0idXVpZDpmYWY1YmRkNS1iYTNkLTExZGEtYWQzMS1kMzNkNzUxODJmMWIiIHhtbG5zOmRjPSJodHRwOi8vcHVybC5vcmcvZGMvZWxlbWVudHMvMS4xLyI+PGRjOmNyZWF0b3I+PHJkZjpTZXEgeG1sbnM6cmRmPSJodHRwOi8vd3d3LnczLm9yZy8xOTk5LzAyLzIyLXJkZi1zeW50YXgtbnMjIj48cmRmOmxpPlNjb3R0PC9yZGY6bGk+PC9yZGY6U2VxPg0KCQkJPC9kYzpjcmVhdG9yPjwvcmRmOkRlc2NyaXB0aW9uPjwvcmRmOlJERj48L3g6eG1wbWV0YT4NCiAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAKICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIAogICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgCiAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAKICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIAogICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgCiAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAKICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIAogICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgCiAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAKICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIAogICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgCiAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAKICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIAogICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgCiAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAKICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIAogICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgCiAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAKICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgICAgIAogICAgICAgICAgICAgICAgICAgICAgICAgICAgPD94cGFja2V0IGVuZD0ndyc/Pv/bAEMABwUFBgUEBwYFBggHBwgKEQsKCQkKFQ8QDBEYFRoZGBUYFxseJyEbHSUdFxgiLiIlKCkrLCsaIC8zLyoyJyorKv/bAEMBBwgICgkKFAsLFCocGBwqKioqKioqKioqKioqKioqKioqKioqKioqKioqKioqKioqKioqKioqKioqKioqKioqKv/AABEIABMAEwMBIgACEQEDEQH/xAAfAAABBQEBAQEBAQAAAAAAAAAAAQIDBAUGBwgJCgv/xAC1EAACAQMDAgQDBQUEBAAAAX0BAgMABBEFEiExQQYTUWEHInEUMoGRoQgjQrHBFVLR8CQzYnKCCQoWFxgZGiUmJygpKjQ1Njc4OTpDREVGR0hJSlNUVVZXWFlaY2RlZmdoaWpzdHV2d3h5eoOEhYaHiImKkpOUlZaXmJmaoqOkpaanqKmqsrO0tba3uLm6wsPExcbHyMnK0tPU1dbX2Nna4eLj5OXm5+jp6vHy8/T19vf4+fr/xAAfAQADAQEBAQEBAQEBAAAAAAAAAQIDBAUGBwgJCgv/xAC1EQACAQIEBAMEBwUEBAABAncAAQIDEQQFITEGEkFRB2FxEyIygQgUQpGhscEJIzNS8BVictEKFiQ04SXxFxgZGiYnKCkqNTY3ODk6Q0RFRkdISUpTVFVWV1hZWmNkZWZnaGlqc3R1dnd4eXqCg4SFhoeIiYqSk5SVlpeYmZqio6Slpqeoqaqys7S1tre4ubrCw8TFxsfIycrS09TV1tfY2dri4+Tl5ufo6ery8/T19vf4+fr/2gAMAwEAAhEDEQA/APoH+3tJOvf2INRtjqnlecbMSDzAn97b1xXB/Er4rN4ev4fC3g62Gr+Lb0hIbZBuW2z/ABSe+OcenJwOvi3xBk8W+G/2l9SufCVrO+qaioWzxCX8xXhVSy54O0g89AV56V7d8J/hVD4FspNT1iX+0PE2oAveXrtvKZOSik84z1PVj+ApRXPFSe3X/L/Njk+WTS36f5v9Ed7pS3q6PZrqzRvfiBBctEPlMm0biPbOaKtUVTd3clKysIVBYMQMjocdKWiikMKKKKAP/9k="

raw_jpeg_bounds :: (Int, Int)
raw_jpeg_bounds = (19, 19)

jpg :: JpegFile
jpg = jpegFile
    where Right jpegFile = readJpegDataURL raw_jpeg

-- A Type 1 font that is not in the Adobe standard encoding.
-- The glyphs "alpha" and "beta" have the character codes 33 and 34.
type1_afm :: BS.ByteString
type1_afm = C.pack $ unlines
    [ "StartFontMetrics 2.0"
    , "FontName Test-Icons"
    , "EncodingScheme FontSpecific"
    , "FontBBox 0 -200 1000 800"
    , "CapHeight 700"
    , "Ascender 800"
    , "Descender -200"
    , "StdVW 80"
    , "StartCharMetrics 2"
    , "C 33 ; WX 600 ; N alpha ; B 0 0 600 700 ;"
    , "C 34 ; WX 700 ; N beta ; B 0 0 700 700 ;"
    , "EndCharMetrics"
    , "EndFontMetrics"
    ]

type1_pfb_clear, type1_pfb_binary, type1_pfb_trailer :: BS.ByteString
type1_pfb_clear = C.pack "%!PS-AdobeFont-1.0: Test-Icons\ncurrentfile eexec\n"
type1_pfb_binary = BS.pack [1, 2, 3, 4, 5, 6, 7, 8]
type1_pfb_trailer = C.pack "0000\ncleartomark\n"

-- A PFB file with one segment for each portion of the font program.
type1_pfb :: BS.ByteString
type1_pfb = BS.concat
    [ segment 1 type1_pfb_clear
    , segment 2 type1_pfb_binary
    , segment 1 type1_pfb_trailer
    , BS.pack [0x80, 3]
    ]
  where
    segment t d = BS.concat [BS.pack (0x80 : t : le32 (BS.length d)), d]
    le32 :: Int -> [Word8]
    le32 n = [fromIntegral (n `div` (256 ^ i) `mod` 256) | i <- [0 .. 3 :: Int]]

-- | The Type 1 test font, read from files made of the test data changed by
-- this function.
readType1Fixture :: (BS.ByteString -> BS.ByteString) -> IO Type1FontStructure
readType1Fixture change = do
    let encs = OtherEncoding (M.fromList [("alpha", '\xE000'), ("beta", '\xE001')])
    dir <- getTemporaryDirectory
    let pfb = dir ++ "/hpdf-test-type1.pfb"
        afmPath = dir ++ "/hpdf-test-type1.afm"
    BS.writeFile pfb (change type1_pfb)
    BS.writeFile afmPath (change type1_afm)
    Right fs <- readType1FontWithEncoding encs pfb afmPath
    removeFile pfb
    removeFile afmPath
    return fs

testFontPaths :: [FilePath]
testFontPaths =
  [ "/usr/share/fonts/truetype/noto/NotoSans-Regular.ttf"
  , "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
  , "/usr/share/fonts/TTF/DejaVuSans.ttf"
  , "/usr/share/fonts/dejavu/DejaVuSans.ttf"
  ]

-- | Monospaced fonts: their hmtx table has few entries, and most glyphs
-- share the advance of the last one.
testMonoFontPaths :: [FilePath]
testMonoFontPaths =
  [ "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
  , "/usr/share/fonts/TTF/DejaVuSansMono.ttf"
  , "/usr/share/fonts/dejavu/DejaVuSansMono.ttf"
  ]

withTestFont :: (BS.ByteString -> TrueTypeFontData -> IO ()) -> IO ()
withTestFont = withFontFrom "HPDF_TEST_TTF" testFontPaths

withTestMonoFont :: (BS.ByteString -> TrueTypeFontData -> IO ()) -> IO ()
withTestMonoFont = withFontFrom "HPDF_TEST_TTF_MONO" testMonoFontPaths

withFontFrom :: String -> [FilePath] -> (BS.ByteString -> TrueTypeFontData -> IO ()) -> IO ()
withFontFrom var paths k = do
  env <- lookupEnv var
  found <- filterM doesFileExist (maybe id (:) env paths)
  ci <- lookupEnv "CI"
  case found of
    -- on a CI machine the tests must run: a font that is not there is a failure
    [] | ci /= Nothing -> assertFailure ("no TrueType font found (set " ++ var ++ ")")
       | otherwise -> skipTest ("no TrueType font found (set " ++ var ++ ")")
    path : _ -> do
      bytes <- BS.readFile path
      case parseTrueTypeFont bytes of
        Left e -> assertFailure ("cannot parse " ++ path ++ ": " ++ e)
        Right d -> k bytes d

glyphOf :: TrueTypeFontData -> Char -> Int
glyphOf d c = fromIntegral (charGlyph d c)

sampleText :: String
sampleText = "Привіт, світ! Ça déçoit."

-- A few raw sfnt reads, to look at a subset (which has no cmap, so
-- parseTrueTypeFont does not take it).
u16 :: BS.ByteString -> Int -> Int
u16 b i = fromIntegral (BS.index b i) * 256 + fromIntegral (BS.index b (i + 1))

u32 :: BS.ByteString -> Int -> Int
u32 b i = u16 b i * 65536 + u16 b (i + 2)

sfntTable :: String -> BS.ByteString -> Maybe BS.ByteString
sfntTable tag b =
  case [ (u32 b (o + 8), u32 b (o + 12)) | i <- [0 .. u16 b 4 - 1], let o = 12 + 16 * i, C.unpack (BS.take 4 (BS.drop o b)) == tag ] of
    (off, len) : _ -> Just (BS.take len (BS.drop off b))
    [] -> Nothing

unitsPerEm :: BS.ByteString -> Int
unitsPerEm b = maybe 0 (`u16` 18) (sfntTable "head" b)

advanceOf :: BS.ByteString -> Int -> Maybe Int
advanceOf b g = do
  hh <- sfntTable "hhea" b
  hm <- sfntTable "hmtx" b
  let n = u16 hh 34
  pure (u16 hm (4 * min g (n - 1)))

-- | Some files that are a file with a small change: a byte that is
-- replaced, bytes that are removed, or a number that is inserted. The
-- changes come from a linear congruential generator: they are the same
-- for each run.
mutationsOf :: Int -> BS.ByteString -> [BS.ByteString]
mutationsOf count bytes = take count (map mutate (triples numbers))
  where
    numbers = drop 1 (iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648) (7 :: Int))
    mutate (r1, r2, r3) = case r1 `mod` 3 of
      0 -> let i = r2 `mod` BS.length bytes
           in BS.concat [BS.take i bytes, BS.singleton (fromIntegral r3), BS.drop (i + 1) bytes]
      1 -> let i = r2 `mod` BS.length bytes in BS.take i bytes <> BS.drop (i + 1 + r3 `mod` 20) bytes
      _ -> let i = r2 `mod` BS.length bytes in BS.concat [BS.take i bytes, C.pack (show (r3 `mod` 100000)), BS.drop i bytes]
    triples (a : b : c : rest) = (a, b, c) : triples rest
    triples _ = []

-- | Offsets of every occurrence of a needle.
occurrences :: BS.ByteString -> BS.ByteString -> [Int]
occurrences needle = go 0
  where
    go off hay = case BS.breakSubstring needle hay of
      (before, rest)
        | BS.null rest -> []
        | otherwise -> let i = off + BS.length before
                        in i : go (i + 1) (BS.drop 1 rest)

-- | A stand-in for an ICC profile: the tests read the PDF structure, not
-- the profile.
fakeIcc :: BL.ByteString
fakeIcc = fakeIccOf "RGB "

-- | An ICC header with this colour space signature, and nothing after it.
fakeIccOf :: String -> BL.ByteString
fakeIccOf space = BL.fromStrict (BS.concat [BS.replicate 16 0, C.pack space, BS.replicate 108 0])

-- | The font with other bytes for this table. The new table is put after
-- the font, and the table directory changed to give its place.
withTable :: String -> BS.ByteString -> BS.ByteString -> BS.ByteString
withTable tag table bytes = BS.concat [BS.take 12 bytes, BS.concat (map dirEntry [0 .. u16 bytes 4 - 1]), BS.drop (12 + 16 * u16 bytes 4) bytes, table]
  where
    dirEntry i
      | BS.take 4 e == C.pack tag = BS.concat [BS.take 8 e, be32 (BS.length bytes), be32 (BS.length table)]
      | otherwise = e
      where e = BS.take 16 (BS.drop (12 + 16 * i) bytes)
    be32 x = BS.pack (map (fromIntegral . (x `div`)) [16777216, 65536, 256, 1])

withCmap :: BS.ByteString -> BS.ByteString -> BS.ByteString
withCmap = withTable "cmap"

-- | The font with these characters only, and the glyphs they had.
withOnlyCharacters :: String -> TrueTypeFontData -> BS.ByteString -> BS.ByteString
withOnlyCharacters chars d = withCmap cmap
  where
    be16 x = BS.pack [fromIntegral (x `div` 256), fromIntegral x]
    be32 x = be16 (x `div` 65536) <> be16 (x `mod` 65536)
    cs = map ord (S.toAscList (S.fromList chars))
    segs = [ (c, c, (glyphOf d (toEnum c) - c) `mod` 65536) | c <- cs ] ++ [(0xFFFF, 0xFFFF, 1)]
    count = length segs
    subtable = BS.concat $
      [be16 4, be16 (16 + 8 * count), be16 0, be16 (2 * count), be16 0, be16 0, be16 0]
      ++ [be16 e | (_, e, _) <- segs] ++ [be16 0]
      ++ [be16 s | (s, _, _) <- segs] ++ [be16 delta | (_, _, delta) <- segs]
      ++ replicate count (be16 0)
    cmap = BS.concat [be16 0, be16 1, be16 3, be16 1, be32 12, subtable]

-- | The file of a rendered document, or a failure with its problems
parsed :: Either [String] BL.ByteString -> IO F.PdfFile
parsed = either (assertFailure . ("the document has problems: " ++) . show) (either assertFailure return . F.parsePdfFile . BL.toStrict)

-- | The catalog of a file
catalog :: F.PdfFile -> F.Dict
catalog f = asDict f (fromMaybe F.Null (M.lookup "Root" (F.pdfTrailer f)))

-- | The Info dictionary of a file
infoDict :: F.PdfFile -> F.Dict
infoDict f = asDict f (fromMaybe F.Null (M.lookup "Info" (F.pdfTrailer f)))

-- | A value as a dictionary, after the references: empty for another value
asDict :: F.PdfFile -> F.Value -> F.Dict
asDict f v = case F.resolveValue f v of
  F.Dict d -> d
  _ -> M.empty

-- | A value of a dictionary, after the references: null when it has none
look :: F.PdfFile -> BS.ByteString -> F.Dict -> F.Value
look f k d = maybe F.Null (F.resolveValue f) (F.dictLookup k d)

------------------------------------------------------------------------
-- Values of a file, and tagged documents

ref :: Int -> F.Value
ref n = F.Ref n 0

int :: Int -> F.Value
int = F.Integer . toInteger

dict :: [(BS.ByteString, F.Value)] -> F.Value
dict = F.Dict . M.fromList

-- | An object that is a dictionary
plain :: [(BS.ByteString, F.Value)] -> F.Object
plain = F.Plain . dict

-- | A stream with these entries and this data, with its /Length
stream :: [(BS.ByteString, F.Value)] -> BS.ByteString -> F.Object
stream d s = F.Stream (M.fromList (("Length", F.Integer (fromIntegral (BS.length s))) : d)) s

-- | The object numbers of the pages
pages :: F.PdfFile -> [Int]
pages f = map fst (F.pdfPages f)

-- | The dictionary of an object (a dictionary or a stream), or an empty
-- dictionary
dictOf :: F.PdfFile -> Int -> F.Dict
dictOf f n = case F.getObject f n of
  Just (F.Plain (F.Dict d)) -> d
  Just (F.Stream d _) -> d
  _ -> M.empty

-- | The structure elements of this type
elements :: F.PdfFile -> BS.ByteString -> [Int]
elements f s = [ n | (n, (_, F.Plain (F.Dict d))) <- IM.toList (F.pdfObjects f)
                   , M.lookup "Type" d == Just (F.Name "StructElem"), M.lookup "S" d == Just (F.Name s) ]

-- | The structure element of this type: there must be one
element :: F.PdfFile -> BS.ByteString -> IO Int
element f s = case elements f s of
  [n] -> return n
  ns -> assertFailure ("element " ++ show s ++ ": " ++ show ns)

-- | A document with a title and a language, as PDF/UA needs
taggedInfo :: PDFDocumentInfo
taggedInfo = standardDocInfo {documentTitle = "Tagged", documentLanguage = "en-GB"}

-- | A tagged document of one size, read back. With object streams or
-- without them (the first argument)
renderTagged :: Bool -> PDF a -> IO F.PdfFile
renderTagged os doc = parsed (renderPdfE taggedInfo {objectStreams = os} (PDFRect 0 0 200 200) (doc >> return ()))

line :: Draw ()
line = stroke (Line 0 0 100 100)
