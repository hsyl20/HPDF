# Sign a document

This guide shows how to add a digital signature to a document that you
build, and how to add more signatures to a file.

The functions are in `Graphics.PDF.Signature`.

You need a private key and its certificate, in two PEM files. The key
is an RSA key, or an EC key on a named curve, and it is not encrypted.
The certificate file has the certificate of the key, then the other
certificates of its chain. For a test:

```
$ openssl req -x509 -newkey rsa:2048 -nodes -keyout key.pem \
    -out certificates.pem -days 30 -subj "/CN=Test"
```

## Sign a document that you build

1. Add a signature field to a page with `addSignature`.
2. Render the document.
3. Sign the bytes with `signPdfWith`.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Graphics.PDF
import Graphics.PDF.Signature
import qualified Data.ByteString.Lazy as BL
import System.Exit (die)

main :: IO ()
main = do
  Right font <- mkStdFont Helvetica
  signer <- readSigner "key.pem" "certificates.pem" >>= either die return
  let doc = do
        page <- addPage Nothing
        drawWithPage page $ drawText $ text (PDFFont font 12) 50 350 "A signed document"
        addSignature page signature { sigName = "A. Signer", sigReason = "Approval" }
      unsigned = renderPdf standardDocInfo (PDFRect 0 0 600 400) doc
  signPdfWith signer unsigned >>= either die (BL.writeFile "signed.pdf")
```

The signature field is not visible on the page. The viewer shows the
signature in its signature panel.

`signPdfWith` gives `Left` when the document has no signature field,
when it is already signed, or when the signature is longer than
`sigSize`.

## Set the fields of the signature

| Field of `Signature` | Meaning | Default |
|----------------------|---------|---------|
| `sigFieldName` | The name of the field. It cannot be empty | `Signature1` |
| `sigName` | The name of the signer | Not written |
| `sigReason` | The reason for the signature | Not written |
| `sigLocation` | The place of the signature | Not written |
| `sigContactInfo` | How to contact the signer | Not written |
| `sigDate` | The time, as a PDF date: `D:20260131120000Z` | Not written |
| `sigFormat` | `Pkcs7Detached` or `CadesDetached` (PAdES) | `Pkcs7Detached` |
| `sigSize` | The bytes that are reserved for the signature | 8192 |

Increase `sigSize` when the chain of certificates is long.

## Sign with a key that the program cannot read

For a smart card, an HSM or a signing service, use `signPdf`. It gives
the bytes to sign to your function. Your function returns a detached
CMS (PKCS #7) signature of these bytes, in DER.

```haskell
import qualified Data.ByteString as B

external :: BL.ByteString -> IO (Either String BL.ByteString)
external unsigned = signPdf sign_with_hsm unsigned
  where
    sign_with_hsm :: BL.ByteString -> IO B.ByteString
    sign_with_hsm bytes = ...
```

## Add a second signature

A document that you build has one signature. Add the next signatures to
the file, each one in an incremental update: the first signature stays
valid.

```haskell
import qualified Graphics.PDF.File as F

source <- F.readPdfSource "" "signed.pdf" >>= either die return
file <- either die return $
  addSignatureField signature { sigFieldName = "Signature2" } 1 (F.sourceFile source)
update <- F.updatePdfFile source file >>= either die return
signPdfWith signer update >>= either die (BL.writeFile "signed-twice.pdf")
```

The second argument of `addSignatureField` is the number of the page.
The first page is 1.

`addSignatureField` gives `Left` for:

- a name that the file already has, an empty name, or a name with a ".";
- a page that the file does not have;
- a file with a field that is not signed;
- a PDF/UA file.

## Sign an encrypted document

Encrypt the document, then sign the encrypted bytes.

```haskell
encrypted <- encryptPdf enc unsigned >>= either die return
signPdfWith signer encrypted >>= either die (BL.writeFile "encrypted-signed.pdf")
```

To add a second signature to this file, open it with the owner
password: `F.readPdfSource "owner" "encrypted-signed.pdf"`.

## Limits

- The signature field is not visible.
- HPDF does not add a time stamp and does not check a signature.
- A PDF/A document with a signature field conforms after it is signed.
- A PDF/UA document cannot be signed.

## Related

- [Encrypt a document](encrypt.md)
- [Update a PDF file](update-files.md)
- [Signatures, updates, encryption and permissions](../explanation/security.md)
- `cabal run HPDF-Sign-Demo -- key.pem certificates.pem`: see
  [Demo programs](../reference/demos.md).
