# Read and write PDF files

This guide shows how to read a PDF file, how to find and change its
objects, and how to write it again.

The functions are in `Graphics.PDF.File`. Import the module qualified:
its constructors have short names (`String`, `Integer`).

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Graphics.PDF.File as F
```

## Read a file

```haskell
file <- F.readPdfFile "in.pdf" >>= either die return
```

`readPdfFile` gives `Left` with the reason when it cannot read the file.
It does not raise an exception for a file that is not correct.

`F.parsePdfFile` reads a file from bytes that are in memory.

## Read an encrypted file

```haskell
file <- F.readPdfFileWithPassword "password" "in.pdf" >>= either die return
```

The password is the user password or the owner password. `readPdfFile`
reads an encrypted file whose user password is empty.

The `PdfFile` is not encrypted. `F.pdfPermissions` gives the permissions
of a file that the user password opened. The reader does not apply
them: your program must.

## Set the limits of the reader

The reader has limits, so that a bad file cannot use all the memory.
Change the fields of `defaultLimits`:

```haskell
let limits = F.defaultLimits { F.limitStream = 16 * 1024 * 1024, F.limitRepair = False }
file <- either die return (F.parsePdfFileWith limits bytes)
```

| Field of `Limits` | Limit | Default |
|-------------------|-------|---------|
| `limitStream` | Bytes of one decoded stream | 256 MiB |
| `limitTotal` | Bytes of all the decoded streams | 512 MiB |
| `limitObjects` | Entries of the cross-reference sections; also the kids of a structure tree, and the values that the pruning of the tree reads in the resources | 2,000,000 |
| `limitDepth` | Depth of the arrays and the dictionaries | 256 |
| `limitRepair` | Repair a file whose cross-reference is not correct | `True` |

## Know if a file was repaired

When the cross-reference of a file is not correct, the reader finds the
objects with a scan of the file. `F.sourceRepaired` tells it:

```haskell
source <- F.readPdfSource "" "in.pdf" >>= either die return
print (F.sourceRepaired source)
```

Set `limitRepair` to `False` to refuse such a file.

## Find the objects

A `PdfFile` has four fields:

| Field | Content |
|-------|---------|
| `pdfVersion` | The version of the header, for example `(1, 7)` |
| `pdfTrailer` | The trailer dictionary: `Root`, `Info`, `ID` |
| `pdfObjects` | A map from the object numbers to the generations and the objects |
| `pdfPermissions` | The permissions of an encrypted file |

An `Object` is `Plain` with a value, or `Stream` with a dictionary and
bytes. A `Value` is `Null`, `Bool`, `Integer`, `Real`, `Name`, `String`,
`Array`, `Dict` or `Ref`.

- `F.dictLookup` gives the value of a key of a dictionary.
- `F.getObject` gives the object that has a number.
- `F.resolveValue` follows a reference to its value.
- `F.pdfPages` gives the pages in their order: the number and the
  generation of each page object.

The catalog of the document:

```haskell
case F.dictLookup "Root" (F.pdfTrailer file) of
  Just root -> print (F.resolveValue file root)
  Nothing -> putStrLn "no catalog"
```

## Decode a stream

The bytes of a `Stream` are encoded as they are in the file.
`F.decodeStream` decodes them with the filters of the dictionary. Its
first argument is a limit of the size of the result.

The content of each page, when it is one stream:

```haskell
forM_ (F.pdfPages file) $ \(n, _generation) ->
  case F.getObject file n of
    Just (F.Plain (F.Dict page))
      | Just (F.Ref c _) <- F.dictLookup "Contents" page
      , Just (F.Stream dict raw) <- F.getObject file c ->
          either putStrLn print (F.decodeStream (16 * 1024 * 1024) dict raw)
    _ -> return ()
```

`decodeStream` knows FlateDecode, ASCIIHexDecode, ASCII85Decode, and
lists of filters with their parameters.

## Change an object

A `PdfFile` is a plain value: change its map of objects. This example
sets the author in the information dictionary.

```haskell
import qualified Data.IntMap as IM
import qualified Data.Map as M

let set_author (g, F.Plain (F.Dict d)) = (g, F.Plain (F.Dict (M.insert "Author" (F.String "A. Writer") d)))
    set_author o = o
    file' = case F.dictLookup "Info" (F.pdfTrailer file) of
      Just (F.Ref n _) -> file { F.pdfObjects = IM.adjust set_author n (F.pdfObjects file) }
      _ -> file
```

`F.parseValue` reads a value from its PDF syntax, and `F.renderValue`
writes a value.

## Write a file

```haskell
F.writePdfFile "out.pdf" file'
```

The writer writes all the objects in a new file, with object streams and
a cross-reference stream (PDF 1.5). The file is not encrypted. For a
reader of PDF 1.4, write a cross-reference table:

```haskell
F.writePdfFileWith F.defaultRenderOptions { F.renderObjectStreams = False } "out.pdf" file'
```

`F.renderPdfFile` and `F.renderPdfFileWith` give the bytes.

A new file does not keep the signatures of the old file valid. To keep
them, write an [incremental update](update-files.md).

## Related

- [Encrypt a document](encrypt.md): encrypt a file.
- [Formats and limits](../reference/limits.md): what the reader knows.
- [The builder and the files](../explanation/builder-and-files.md)
- `cabal run HPDF-Rewrite-Demo -- in.pdf out.pdf` reads a file and
  writes it again: see [Demo programs](../reference/demos.md).
