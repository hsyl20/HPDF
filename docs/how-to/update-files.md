# Update a PDF file

An incremental update writes the bytes of a file, then only the objects
that changed. The signatures of the file stay valid. This guide shows
how to write an update.

The functions are in `Graphics.PDF.File`.

## Write an update

1. Read the file as a `PdfSource`, with its password. The password is
   empty for a file that is not encrypted.
2. Change the `PdfFile` of the source.
3. Write the update with `updatePdfFile`.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Data.ByteString.Lazy as BL
import qualified Graphics.PDF.File as F
import System.Exit (die)

main :: IO ()
main = do
  source <- F.readPdfSource "" "in.pdf" >>= either die return
  let file = F.sourceFile source
  (_, changed) <- either die return (F.addLayer "Notes" F.defaultLayerOptions file)
  bytes <- F.updatePdfFile source changed >>= either die return
  BL.writeFile "out.pdf" bytes
```

Any change of the `PdfFile` is possible: new objects, changed objects
and deleted objects. A file that is equal to the source gives the bytes
of the source.

`F.parsePdfSource` reads a source from bytes that are in memory.

## Update an encrypted file

Read the source with the owner password. The objects of the update are
encrypted with the key of the file.

```haskell
source <- F.readPdfSource "owner" "encrypted.pdf" >>= either die return
```

## Update a file that has restrictions

`updatePdfFile` gives `Left` for:

- an encrypted file that the user password opened, when its permissions
  do not permit to modify it;
- a file that a DocMDP signature certifies with no changes.

`updatePdfFileWith` can ignore each restriction:

```haskell
let options = F.defaultUpdateOptions { F.updateIgnorePermissions = True }
bytes <- F.updatePdfFileWith options source changed >>= either die return
```

| Field of `UpdateOptions` | Effect when `True` | Default |
|--------------------------|--------------------|---------|
| `updateIgnorePermissions` | Updates a file whose permissions do not permit a change | `False` |
| `updateIgnoreCertification` | Updates a certified file. The certification is then not valid | `False` |
| `updateObjectStreams` | Puts the objects in object streams, when the file has a cross-reference stream | `True` |

## What cannot be updated

`updatePdfFile` also gives `Left` for:

- a file that the reader repaired (`F.sourceRepaired`): write a new file
  with `F.writePdfFile`;
- a new file with no catalog, or with a lower version;
- a new file with an `Encrypt` entry: an update cannot encrypt a file.

## Add a signature

See [Sign a document](sign.md): `addSignatureField` adds a field to the
file, `updatePdfFile` writes the update, and `signPdfWith` signs it.

## Related

- [Change the layers of a file](change-layers-of-a-file.md): the layer
  functions change only the objects that they must change.
- [Signatures, updates, encryption and permissions](../explanation/security.md)
