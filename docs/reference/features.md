# Features

Each feature of HPDF, with its module and its main functions. The
guides show how to use them: see the [index](../README.md).

## Documents

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| Pure builder monad | `Graphics.PDF` | `PDF`, `writePdf`, `renderPdf`, `renderPdfE` |
| Monad transformer, for other effects | `Graphics.PDF` | `PDFT`, `writePdfT`, `renderPdfT`, `renderPdfTE`, `MonadPDF`, `liftPDF` |
| Step by step construction | `Graphics.PDF` | `PdfBuilder`, `emptyPdfBuilder`, `stepPDF`, `stepPDFT`, `buildPdf`, `buildPdfE` |
| Pages with their own sizes | `Graphics.PDF.Document` | `addPage`, `PDFRect` |
| Page transitions | `Graphics.PDF.Document` | `addPageWithTransition`, `PDFTransition`, `PDFTransStyle` |
| Lazy and strict drawings | `Graphics.PDF.Document` | `drawWithPage`, `drawWithPage'` |
| Document information | `Graphics.PDF.Document` | `PDFDocumentInfo`: `author`, `subject`, `documentTitle`, `documentLanguage` |
| Viewer preferences | `Graphics.PDF.Document` | `pageMode`, `pageLayout`, `PDFViewerPreferences` |
| Compression of the streams | `Graphics.PDF.Document` | `compressed` |
| Object streams and cross-reference streams | `Graphics.PDF.Document` | `objectStreams` |
| Detection of the problems of a document | `Graphics.PDF` | `renderPdfE`, `renderPdfTE`, `buildPdfE` |
| Deprecated names | `Graphics.PDF` | `runPdf` (use `writePdf`), `pdfByteString` (use `renderPdf`) |

## Graphics

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| Shapes | `Graphics.PDF.Shapes` | `Line`, `Rectangle`, `Polygon`, `Arc`, `Ellipse`, `Circle`, `RoundRectangle`; `stroke`, `fill`, `fillAndStroke`, `fillEO` |
| Paths | `Graphics.PDF.Shapes` | `beginPath`, `moveto`, `lineto`, `curveto`, `arcto`, `closePath`, `strokePath`, `fillPath` |
| Clipping | `Graphics.PDF.Shapes` | `setAsClipPath`, `setAsClipPathEO` |
| Line styles | `Graphics.PDF.Shapes` | `setWidth`, `setLineCap`, `setLineJoin`, `setDash`, `setNoDash`, `setMiterLimit` |
| RGB, HSV, gray and CMYK colours | `Graphics.PDF.Colors` | `Color`, `fillColor`, `strokeColor` |
| Constant transparency | `Graphics.PDF.Colors` | `setFillAlpha`, `setStrokeAlpha` |
| Coordinate transformations | `Graphics.PDF`, `Graphics.PDF.Coordinates` | `applyMatrix`; `translate`, `rotate`, `scale`, `Matrix` |
| Graphics state | `Graphics.PDF.Document` | `withNewContext` |
| Tiling patterns, coloured and uncoloured | `Graphics.PDF.Pattern` | `createColoredTiling`, `createUncoloredTiling`, `setColoredFillPattern`, `setUncoloredFillPattern` |
| Axial, radial and functional shadings | `Graphics.PDF.Shading` | `PDFShading`, `paintWithShading`, `applyShading` |
| Colour functions | `Graphics.PDF`, `Graphics.PDF.Expression` | `Interpolated1`, `Stitched1`, `Sampled1`, `Sampled2`, `calculator1`, `calculator2`, `createFunction1Object` |
| Soft masks and transparency groups | `Graphics.PDF.Transparency` | `createSoftMask`, `createTransparencyGroup`, `paintWithTransparency` |
| Drawings that are used again (form XObjects) | `Graphics.PDF.Document` | `createPDFXForm`, `drawXObject` |

## Images

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| JPEG images, not decoded | `Graphics.PDF.Image` | `readJpegFile`, `readJpegDataURL`, `createPDFJpeg`, `jpegBounds` |
| PNG images, with their transparency | `Graphics.PDF.Image` | `readPngFile`, `parsePng`, `createPDFPng`, `pngBounds` |
| Raw RGB images | `Graphics.PDF.Image` | `createPDFRawImageFromARGB`, `createPDFRawImageFromByteString` |

## Text and fonts

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| The 14 standard fonts | `Graphics.PDF.Fonts.StandardFont` | `mkStdFont`, `FontName` |
| Embedded Type 1 fonts | `Graphics.PDF`, `Graphics.PDF.Fonts.Type1` | `readType1Font`, `readType1FontWithEncoding`, `mkType1Font`, `parseAfmData` |
| Encodings of Type 1 fonts | `Graphics.PDF` | `Encodings`, `unionEncodings` |
| Embedded TrueType fonts with Unicode text | `Graphics.PDF.Fonts.TrueType` | `readTrueTypeFont`, `parseTrueTypeFont`, `mkTrueTypeFont` |
| Subsets of TrueType fonts | `Graphics.PDF.Fonts.TrueType` | `mkTrueTypeFontWith`, `TrueTypeEmbedding` |
| Text that can be copied and searched | `Graphics.PDF.Fonts.TrueType` | Automatic (a ToUnicode CMap) |
| Text at a position | `Graphics.PDF.Text` | `drawText`, `text` |
| Text objects | `Graphics.PDF.Text` | `setFont`, `textStart`, `displayText`, `startNewLine`, `leading`, `charSpace`, `wordSpace`, `textScale`, `rise`, `renderMode` |
| Font and text metrics | `Graphics.PDF.Fonts.Font`, `Graphics.PDF.Text` | `getHeight`, `getDescent`, `glyphWidth`, `textWidth` |
| Your own kinds of fonts | `Graphics.PDF.Fonts.Font` | `IsFont`, `AnyFont` |

## Typesetting

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| Paragraphs | `Graphics.PDF.Typesetting` | `TM`, `Para`, `paragraph`, `txt`, `forceNewLine` |
| Line breaking of TeX, with hyphenation | `Graphics.PDF.Typesetting` | `setFirstPassTolerance`, `setHyphenPenaltyValue`, `setWritingSystem` |
| Justification | `Graphics.PDF.Typesetting` | `setJustification`, `Justification` |
| Boxes, glue, kerns and penalties | `Graphics.PDF.Typesetting` | `MonadStyle`: `addBox`, `glue`, `unstyledGlue`; `kern`, `addPenalty`, `mkDrawBox` |
| Standard styles | `Graphics.PDF.Typesetting` | `StandardStyle`, `StandardParagraphStyle` |
| Your own text and paragraph styles | `Graphics.PDF.Typesetting` | `Style`, `ParagraphStyle`, `ComparableStyle`, `TextStyle` |
| Text in one rectangle | `Graphics.PDF.Typesetting` | `displayFormattedText` |
| Text in more than one rectangle | `Graphics.PDF.Typesetting` | `displayFormattedTextIn`, `displayBoxes`, `getBoxes` |
| Containers | `Graphics.PDF.Typesetting` | `mkContainer`, `fillContainer`, `containerContentRectangle` |
| Labels next to a point | `Graphics.PDF.Typesetting` | `drawTextBox`, `Orientation` |

## Navigation and annotations

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| Outlines, with colours and styles | `Graphics.PDF.Navigation` | `newSection`, `newSectionWithPage`, `OutlineStyle` |
| Links to a page | `Graphics.PDF.Annotation` | `PDFLink`, `newAnnotation` |
| Links to a URL | `Graphics.PDF.Annotation` | `URLLink` |
| Text annotations (notes) | `Graphics.PDF.Annotation` | `TextAnnotation`, `TextIcon` |

## Layers

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| Layers | `Graphics.PDF.OptionalContent` | `createLayer`, `inLayer`, `LayerOptions` |
| Hidden and locked layers | `Graphics.PDF.OptionalContent` | `layerVisible`, `layerLocked` |
| Layers for the print, the export, the zoom or a language | `Graphics.PDF.OptionalContent` | `layerPrint`, `layerExport`, `layerZoom`, `layerLanguage` |
| Conditions on layers | `Graphics.PDF.OptionalContent` | `createLayerCondition`, `LayerExpr` |
| Images, forms and annotations in a layer | `Graphics.PDF.OptionalContent` | `layerXObject`, `layerAnnotation` |
| Layer panel, radio groups, configurations | `Graphics.PDF.OptionalContent` | `setLayerPanel`, `addRadioGroup`, `addLayerConfig` |

## Standards for archives and accessibility

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| PDF/A-2b and PDF/A-3b | `Graphics.PDF.Archive` | `setPDFA`, `pdfa3b`, `PDFA` |
| PDF/A-2a and PDF/A-3a | `Graphics.PDF.Archive`, `Graphics.PDF.Structure` | `pdfaConformance` |
| RGB, CMYK and gray output intents | `Graphics.PDF.Archive` | `pdfaOutputProfile`, `pdfaOutputCondition` |
| XMP metadata and extension schemas | `Graphics.PDF.Archive` | `XMPExtension`, `XMPProperty`, `xmpPacket`, `metadataPacket` |
| Attached (associated) files | `Graphics.PDF.Archive` | `embedAssociatedFile`, `associatedFile`, `AFRelationship` |
| Factur-X and ZUGFeRD metadata | `Graphics.PDF.Archive` | `facturXExtension`, `facturXExtensionFor` |
| Structure tree (tagged PDF) | `Graphics.PDF.Structure` | `newStructElement`, `tagged`, `StructType`, `StructOptions` |
| Artifacts | `Graphics.PDF.Structure` | `artifact`, `ArtifactKind` |
| Tagged annotations | `Graphics.PDF.Structure` | `taggedAnnotation` |
| Actual text | `Graphics.PDF.Structure` | `actualText` |
| Types of the document (role map) | `Graphics.PDF.Structure` | `Custom` |
| Table, list and layout attributes | `Graphics.PDF.Structure` | `StructAttribute` |
| PDF/UA-1 | `Graphics.PDF.Structure` | `setPDFUA` |

## Security

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| Signature fields | `Graphics.PDF.Signature` | `addSignature`, `Signature` |
| Signing with a key and its certificates | `Graphics.PDF.Signature` | `readSigner`, `parseSigner`, `signPdfWith` |
| Signing with an external signer | `Graphics.PDF.Signature` | `signPdf` |
| More signatures, in incremental updates | `Graphics.PDF.Signature` | `addSignatureField` |
| Encryption with AES-256 | `Graphics.PDF.Encryption` | `encryptPdf`, `encryptPdfWith`, `encryption` |
| Permissions | `Graphics.PDF.Encryption` | `Permissions`, `allPermissions`, `noPermissions` |
| Encryption of a file that exists | `Graphics.PDF.File` | `encryptPdfFile`, `renderEncryptedPdfFile` |

## PDF files

| Feature | Module | Main functions and types |
|---------|--------|--------------------------|
| Reading a file as values | `Graphics.PDF.File` | `readPdfFile`, `parsePdfFile`, `PdfFile`, `Object`, `Value` |
| Reading encrypted files | `Graphics.PDF.File` | `readPdfFileWithPassword`, `parsePdfFileWithPassword`, `pdfPermissions` |
| Limits of memory | `Graphics.PDF.File` | `Limits`, `defaultLimits`, `parsePdfFileWith` |
| Repair of files that are not correct | `Graphics.PDF.File` | `limitRepair`, `sourceRepaired` |
| Access to the objects | `Graphics.PDF.File` | `dictLookup`, `getObject`, `resolveValue`, `pdfPages`, `isSignatureDict` |
| Decoding of streams | `Graphics.PDF.File` | `decodeStream` |
| Values as bytes | `Graphics.PDF.File` | `parseValue`, `renderValue` |
| Writing a file | `Graphics.PDF.File` | `writePdfFile`, `renderPdfFile`, `RenderOptions` |
| Incremental updates | `Graphics.PDF.File` | `readPdfSource`, `parsePdfSource`, `updatePdfFile`, `updatePdfFileWith`, `UpdateOptions` |
| Listing and changing the layers | `Graphics.PDF.File` | `readLayers`, `writeLayers`, `FileLayers` |
| Adding a layer, putting a page in a layer | `Graphics.PDF.File` | `addLayer`, `putPageInLayer`, `putAnnotationsInLayer` |
| Removing a layer and its content | `Graphics.PDF.File` | `removeLayer` |
| Reading the structure tree | `Graphics.PDF.File` | `readStructure`, `FileStructure`, `StructNode`, `StructKid` |
