# Encrypt a document

This guide shows how to encrypt a document with passwords, and how to
set its permissions.

The functions are in `Graphics.PDF.Encryption`. The encryption is
AES-256, the standard encryption of PDF 2.0.

## Encrypt a document that you build

The encryption is a step after the rendering, because it needs random
bytes.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF
import Graphics.PDF.Encryption
import qualified Data.ByteString.Lazy as BL
import System.Exit (die)

main :: IO ()
main = do
  Right font <- mkStdFont Helvetica
  let doc = do
        page <- addPage Nothing
        drawWithPage page $ drawText $ text (PDFFont font 12) 50 350 "An encrypted document"
      enc = encryption "user" "owner"
  result <- encryptPdf enc (renderPdf standardDocInfo (PDFRect 0 0 600 400) doc)
  either die (BL.writeFile "encrypted.pdf") result
```

`encryption` takes the user password and the owner password.

- The user password opens the document. When it is empty, all can open
  the document.
- The owner password gives all the permissions. It cannot be empty, and
  it cannot be the user password.
- A password must be printable ASCII.

## Set the permissions

The permissions say what a user who opens the document with the user
password can do. Start from `allPermissions` or from `noPermissions`.

```haskell
-- printing (with all the quality), and nothing else
let printing = noPermissions { permPrint = True, permPrintHighQuality = True }
    enc = (encryption "user" "owner") { encPermissions = printing }
```

| Field of `Permissions` | The user can |
|------------------------|--------------|
| `permPrint` | Print the document |
| `permPrintHighQuality` | Print with all the quality, when `permPrint` is True |
| `permModify` | Change the document |
| `permCopy` | Copy or extract the text and the graphics |
| `permAnnotate` | Add or change annotations, and fill the form fields |
| `permFillForms` | Fill the form fields, also when `permAnnotate` is False |
| `permExtractForAccessibility` | Extract the text and the graphics for accessibility |
| `permAssemble` | Insert, rotate or delete pages, and add bookmarks |

The permissions are not a protection of the content. See
[Signatures, updates, encryption and permissions](../explanation/security.md).

## Encrypt a file that exists

`Graphics.PDF.File` encrypts a `PdfFile`.

```haskell
import qualified Graphics.PDF.File as F

file <- F.readPdfFile "in.pdf" >>= either die return
bytes <- F.renderEncryptedPdfFile F.defaultRenderOptions enc file >>= either die return
BL.writeFile "out.pdf" bytes
```

`F.encryptPdfFile` gives the encrypted `PdfFile` in place of its bytes.

## Read an encrypted file

Give a password to the reader. The two passwords open the file.

```haskell
opened <- F.readPdfFileWithPassword "user" "out.pdf" >>= either die return
print (F.pdfPermissions opened)
```

`pdfPermissions` is `Just` the permissions when the user password opened
the file, and `Nothing` when the owner password did. See
[Read and write PDF files](read-and-write-files.md).

## Write a cross-reference table

By default, the encrypted document has object streams (PDF 1.5). For a
cross-reference table:

```haskell
encryptPdfWith defaultRenderOptions { renderObjectStreams = False } enc bytes
```

## What cannot be encrypted

`encryptPdf` gives `Left` for:

- a PDF/A document: PDF/A forbids encryption;
- a PDF/UA document without `permExtractForAccessibility`;
- a signed document: the encryption changes the bytes that are signed.
  Encrypt first, then sign;
- a file whose permissions are restricted (the user password opened
  it), unless `encIgnoreSourcePermissions` is True;
- a password that is not correct: see above.

## Related

- [Sign a document](sign.md): encrypt, then sign.
- [Formats and limits](../reference/limits.md): the algorithms that the
  reader knows.
