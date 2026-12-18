# Read the structure tree of a file

This guide shows how to read the structure tree of a tagged PDF file:
its headings, paragraphs, lists, tables and figures.

The functions are in `Graphics.PDF.File`. First read the file: see
[Read and write PDF files](read-and-write-files.md).

## Read the tree

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Graphics.PDF.File as F

structure <- either die return (F.readStructure F.defaultLimits file)
```

A file that is not tagged gives an empty tree. `Left` is for a tree that
is not correct: a loop, or an element with two parents. `Left` is also
for a tree that is larger than the limits.

`FileStructure` has:

| Field | Content |
|-------|---------|
| `structureRoots` | The elements at the top of the tree |
| `structureRoleMap` | The types of the document, and the types that they map to |
| `structureLanguage` | The language of the document |

## Print the tree

A `StructNode` is an element. Its kids are elements, marked content of
a page, or objects (annotations and XObjects).

```haskell
let node depth e = do
      putStrLn (replicate (2 * depth) ' ' ++ T.unpack (F.nodeType e))
      forM_ (F.nodeKids e) $ \k -> case k of
        F.KidElement child -> node (depth + 1) child
        F.KidContent _page _stream mcid -> putStrLn (replicate (2 * depth + 2) ' ' ++ "content " ++ show mcid)
        F.KidObject _page object -> putStrLn (replicate (2 * depth + 2) ' ' ++ "object " ++ show object)
mapM_ (node (0 :: Int)) (F.structureRoots structure)
```

| Field of `StructNode` | Content |
|-----------------------|---------|
| `nodeObject` | The object number of the element |
| `nodeType` | The type, as it is in the file |
| `nodeStandardType` | The standard type, through the role map. `Nothing` when the type is not standard |
| `nodeTitle`, `nodeLanguage` | The title and the language |
| `nodeAlt`, `nodeActualText`, `nodeExpansion` | The alternative text, the actual text, the expansion |
| `nodeId` | The identifier |
| `nodeAttributes` | The table, list and layout attributes that `StructAttribute` has |
| `nodeKids` | The kids, in their order |

A `KidContent` has three fields:

1. the object number of its page, when the file gives it;
2. the object number of its stream, when the content is not in the page;
3. its marked-content identifier (MCID).

The first two fields are `Maybe` values.

## Change the tree

HPDF does not have functions that change the structure tree of a file.
`removeLayer` keeps the tree correct when it removes content: see
[Change the layers of a file](change-layers-of-a-file.md).

## Related

- [Make a tagged PDF document](make-tagged-pdf.md)
- `cabal run HPDF-Rewrite-Demo -- structure in.pdf` prints the tree: see
  [Demo programs](../reference/demos.md).
