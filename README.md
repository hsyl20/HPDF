[![Hackage](https://img.shields.io/hackage/v/HPDF.svg)](https://hackage.haskell.org/package/HPDF)
[![Master CI badge](https://github.com/hsyl20/HPDF/actions/workflows/ci.yml/badge.svg?branch=master)](https://github.com/hsyl20/HPDF/actions/workflows/ci.yml?query=branch%3Amaster)

# HPDF

A PDF library with support for several pages, page transitions, outlines,
annotations, compression, colors, shapes, patterns, JPEG and PNG images, fonts,
typesetting...

Have a look at the "Graphics.PDF.Documentation" module to see how to use it. 

Or, download the package and look at the test.hs file in the Test folder. That
file is giving an example of each feature.

## Text in more than one rectangle

`displayFormattedTextIn` fills a list of rectangles in order, for example
the columns of a page. It returns the boxes that did not fit, and
`displayBoxes` draws them in another place, for example on the next page.

## Unicode text with embedded TrueType fonts

The standard 14 fonts only cover Latin-1. To write other scripts (Greek,
Cyrillic, Latin Extended...), embed a TrueType font:

```haskell
Right ttf <- readTrueTypeFont "DejaVuSans.ttf"
writePdf "unicode.pdf" standardDocInfo (PDFRect 0 0 300 100) $ do
  font <- mkTrueTypeFont ttf          -- a subset is embedded when the document is saved
  page <- addPage Nothing
  drawWithPage page $
    drawText $ text (PDFFont font 12) 10 50 "Ça déçoit · Καλημέρα · Привіт"
```

The font is a Type0/CIDFontType2 font with a ToUnicode CMap, so text can be
copied out of the PDF. There is no shaping (one glyph per character) and no
kerning, so scripts that need shaping (Arabic, Indic) do not render
correctly. `cabal run HPDF-Unicode-Demo -- font.ttf` writes `unicode.pdf`.

## PDF/A-3b and attached files

`Graphics.PDF.Archive` writes PDF/A-3b documents (XMP metadata, an ICC
output intent) and embeds files associated with the document:

```haskell
import Graphics.PDF.Archive

renderPdfE standardDocInfo rect $ do
  setPDFA (pdfa3b srgbIccBytes) { pdfaTitle = "Report" }
  _ <- embedAssociatedFile (associatedFile "data.csv" "text/csv" csvBytes)
  font <- mkTrueTypeFont ttf          -- PDF/A needs embedded fonts
  ...
```

`renderPdfE` returns `Left` with the reasons a PDF/A document is not
conforming (a standard 14 font, which is not embedded). `writePdf` and
`renderPdf` raise an exception for such a document: they do not write it.
`cabal run HPDF-PDFA-Demo -- font.ttf sRGB.icc` writes `pdfa.pdf`.

## Digital signatures

`Graphics.PDF.Signature` adds a signature field and signs the rendered
document with a key and its certificate (a detached CMS signature with
SHA-256; RSA keys and EC keys on a named curve).

```haskell
import Graphics.PDF.Signature

doc = do
  page <- addPage Nothing
  addSignature page signature { sigName = "A. Signer", sigReason = "Approval" }

main = do
  Right signer <- readSigner "key.pem" "certificates.pem"
  signed <- signPdfWith signer (renderPdf standardDocInfo rect doc)
  either fail (B.writeFile "signed.pdf") signed
```

For a key that the program cannot read (a smart card, an HSM, a signing
service), `signPdf` gives the bytes to sign to your function instead.

The signature field is not visible. A second signature is in an
incremental update of the signed file, so that the first signature stays
valid:

```haskell
import qualified Graphics.PDF.File as F

main = do
  Right signer <- readSigner "key.pem" "certificates.pem"
  Right source <- F.readPdfSource "" "signed.pdf"
  let Right file = addSignatureField signature { sigFieldName = "Signature2" } 1 (F.sourceFile source)
  Right update <- F.updatePdfFile source file
  signed <- signPdfWith signer update
  either fail (B.writeFile "signed-twice.pdf") signed
```

See `HPDF-Sign-Demo` (Test/sign.hs).

## Encryption

`Graphics.PDF.Encryption` encrypts a rendered document with a user
password and an owner password (AES-256, PDF 2.0), with the permissions
of the document:

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF.Encryption

main = do
  -- printing (with all the quality), and nothing else
  let printing = noPermissions { permPrint = True, permPrintHighQuality = True }
      enc = (encryption "user" "owner") { encPermissions = printing }
  encrypted <- encryptPdf enc (renderPdf standardDocInfo rect doc)
  either fail (B.writeFile "encrypted.pdf") encrypted
```

A document with a signature field can be encrypted, then signed with
`signPdfWith`. A PDF/A document cannot be encrypted, and the owner
password must not be the user password.

The permissions are for the readers: the user password decrypts all the
document. `Graphics.PDF.File` gives the permissions of a file that it
opened with the user password (`pdfPermissions`), and does not apply
them; `encryptPdf` does not encrypt again a file with restricted
permissions, unless `encIgnoreSourcePermissions` is True.

## Layers

`Graphics.PDF.OptionalContent` (also exported by `Graphics.PDF`) puts
content in layers that the user can show or hide:

```haskell
{-# LANGUAGE OverloadedStrings #-}
doc = do
  grid <- createLayer "Grid" defaultLayerOptions
  -- not visible on the screen, but printed
  watermark <- createLayer "Watermark" defaultLayerOptions { layerVisible = False, layerPrint = Just True }
  page <- addPage Nothing
  drawWithPage page $ do
    inLayer grid $ stroke (Line 0 0 100 100)
    inLayer watermark $ drawText (text font 20 20 "COPY")
```

`layerXObject` puts an image or a form in a layer everywhere it is drawn.
A layer can also be visible only for some magnifications (`layerZoom`),
for a language (`layerLanguage`), or when the document is exported
(`layerExport`). A condition on layers (`createLayerCondition`), the
layer panel (`setLayerPanel`), radio groups (`addRadioGroup`) and other
configurations (`addLayerConfig`) are also available. Acrobat applies
all the usages; poppler applies none, and Ghostscript applies the
printing.

## Tagged PDF

`Graphics.PDF.Structure` gives a document a structure tree: a screen
reader reads the content in the order of the tree, and a tool can extract
the text with its structure. With it, a document can be PDF/UA-1
(`setPDFUA`) and PDF/A-2a or PDF/A-3a (`pdfaConformance = "A"`):

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF hiding (Note)
import Graphics.PDF.Structure

doc = do
  setPDFUA
  root <- newStructElement Document defaultStructOptions Nothing
  title <- newStructElement H1 defaultStructOptions (Just root)
  figure <- newStructElement Figure defaultStructOptions { structAlt = Just "A line" } (Just root)
  page <- addPage Nothing
  drawWithPage page $ do
    tagged title $ drawText (text font 10 380 "Title")
    tagged figure $ stroke (Line 0 0 100 100)
    artifact ArtifactFooter $ drawText (text font 280 10 "1")
```

The document also needs a title and a language (`documentTitle` and
`documentLanguage` of `PDFDocumentInfo`) and embedded fonts. `renderPdfE`
gives the problems that it finds: for example content that is not tagged
and is not an artifact. `cabal run HPDF-Tagged-Demo` writes a PDF/A-3a
and PDF/UA-1 document that veraPDF validates.

## Reading a PDF file

`Graphics.PDF.File` reads an existing PDF file into values, and writes it
again:

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Graphics.PDF.File as F

main = do
  Right file <- F.readPdfFile "in.pdf"
  print (F.dictLookup "Root" (F.pdfTrailer file))
  F.writePdfFile "out.pdf" file
```

The reader knows the cross-reference tables (with the updates of a file),
the cross-reference streams and the object streams. It decrypts an
encrypted file with its password (`F.readPdfFileWithPassword`): RC4,
AES-128 and AES-256. A file whose cross-reference is not correct is
repaired: the reader finds the objects with a scan of the file.
`HPDF-Rewrite-Demo` (Test/rewrite.hs) reads a file and writes it again.

The writer puts the objects that are not streams in object streams, with
a cross-reference stream (PDF 1.5): the file is smaller. The documents of
the builder have them too. A reader of PDF 1.4 needs a cross-reference
table: `F.renderPdfFileWith F.defaultRenderOptions { F.renderObjectStreams = False }`,
or `standardDocInfo { objectStreams = False }` for the builder.

`F.updatePdfFile` writes an incremental update: the bytes of the file,
then only the objects that changed and a new cross-reference section
(with object streams when the file has a cross-reference stream).
The signatures of the file thus stay valid, and the objects of the update
of an encrypted file are encrypted with the key of the file:

```haskell
Right source <- F.readPdfSource "owner password" "in.pdf"
let file = F.sourceFile source
Right bytes <- F.updatePdfFile source file { F.pdfObjects = ... }
L.writeFile "out.pdf" bytes
```

An update respects the restrictions of the file: the permission to modify
an encrypted file that the user password opened, and a DocMDP signature
that certifies the file with no changes. `F.updatePdfFileWith` can
ignore them.

The layers of a file can be listed and changed, and a layer can be
removed with the content that is visible only with it:

```haskell
Right layers <- return (F.readLayers file)
-- hide all the layers
let hidden = layers { F.fileLayers = [ (n, t, o { F.layerVisible = False }) | (n, t, o) <- F.fileLayers layers ] }
Right file1 <- return (F.writeLayers hidden file)
-- a new layer with the content of the first page
Right (n, file2) <- return (F.addLayer "Page 1" F.defaultLayerOptions file1)
Right file3 <- return (F.putPageInLayer n 0 file2)
-- remove the first layer and its content
Right file4 <- return (F.removeLayer F.defaultLimits (head [ m | (m, _, _) <- F.fileLayers layers ]) file3)
```

`writeLayers` writes only the objects that change, thus an update of a
signed file keeps the signatures. `HPDF-Rewrite-Demo` lists, hides and
removes the layers of a file.

`readStructure` gives the structure tree (tagged PDF) of a file, and
`removeLayer` keeps it correct: the kids that refer to the removed content
leave the tree, and so do the elements that become empty.
`HPDF-Rewrite-Demo structure in.pdf` prints the tree.

## Documentation

The library documentation can be accessed on [Hackage](https://hackage.haskell.org/package/HPDF)


## Testing

```
$ cabal test all
$ cabal run HPDF-demo
$ open demo.pdf
$ cabal run HPDF-Unicode-Demo  # writes unicode.pdf
$ cabal run HPDF-PDFA-Demo     # writes pdfa.pdf
$ cabal run HPDF-Tagged-Demo   # writes tagged.pdf (PDF/A-3a and PDF/UA-1)
$ cabal run HPDF-Sign-Demo -- key.pem certificates.pem  # writes signed.pdf and encrypted-signed.pdf
```

The TrueType tests and the Unicode, PDF/A and tagged demos look for
DejaVu Sans or Noto Sans in the usual system locations (or
`$HPDF_TEST_TTF` for the tests); the tests are reported pending when
there is none. The PDF/A and tagged demos also need an sRGB ICC profile
(e.g. colord's `/usr/share/color/icc/colord/sRGB.icc`).
