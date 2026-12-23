# Changelog for [`HPDF` package](http://hackage.haskell.org/package/HPDF)

## 1.9

   * Add the `PDFT` monad transformer. `PDF` is now `PDFT Identity` and the
     library functions work in `PDFT m` for any monad `m`, so that other
     effects (e.g. IO) can be interleaved with the construction of the
     document (#21)
   * Add `writePdfT`, `renderPdfT` and `liftPDF`
   * `liftPDF` is the method of the new `MonadPDF` class, as `liftIO` is
     the method of `MonadIO`. `PDFT m` is an instance, and so are
     `ReaderT`, `ExceptT`, `MaybeT`, `IdentityT`, `ContT` and the lazy and
     strict `StateT`, `WriterT` and `RWST` on top of an instance. Thus
     `liftPDF` runs a `PDF` action in a stack of these transformers that
     has `PDFT` below, without `lift` (#52)
   * The library exposes all its modules, so that a user can import the
     internal modules (for example `Graphics.PDF.Draw` and
     `Graphics.PDF.LowLevel.Types`). An internal module gives only the
     definitions that are in its export list, and its interface can change
     in a minor version. The cabal file gives the list of the internal
     modules. `Graphics.PDF.Typesetting.StandardStyle` is now a public
     module: `Graphics.PDF.Typesetting` exports all its definitions.
   * Rename `runPdf` to `writePdf` and `pdfByteString` to `renderPdf`. The old
     names are kept as deprecated aliases
   * Add a step by step interface: `emptyPdfBuilder`, `stepPDF`, `stepPDFT`
     and `buildPdf`
   * The font dictionary of a standard or Type 1 font is written one time
     as an indirect object, and no longer in the resources of each page
     (#5). Documents that use these fonts have different bytes (and are
     smaller); they are displayed as before. `pdffonts` no longer reports
     an internal error for them.

   * Export the `PdfBuilder` type (abstractly)
   * `newSection` and `newSectionWithPage` return the result of their
     contents: their type is now `... -> PDFT m a -> PDFT m a` (#12)
   * Fix custom Type 1 fonts that PDF readers embedded but did not use:
     write a valid font descriptor, an encoding with the glyph names, and the
     font file without the PFB segment headers (#24)
   * AFM files (#9): the parser now reads the files that font tools write
     (glyph names with `_`, `.` or `-`, real numbers, CR LF line ends,
     ligature and other fields, missing `EndFontMetrics`). A file that is
     not an AFM file gives `Left`, never an exception. A glyph named
     `uniXXXX` or `uXXXX[XX]` gives its Unicode character when the encoding
     does not name it. A `space` or `hyphen` glyph without a character code
     is not used.
   * Embedded TrueType fonts with Unicode text, `Graphics.PDF.Fonts.TrueType`:
     `readTrueTypeFont` and `mkTrueTypeFont` write a Type0 font over a
     CIDFontType2 with the Identity-H encoding, the font program as
     FontFile2, /W widths and a ToUnicode CMap, so text extracts and copies
     out as Unicode.
   * `GlyphCode` is now 16 bits; `IsFont` gains `glyphCodeBytes` (default 1)
     and `Graphics.PDF.Fonts.Font` exports `encodeGlyphs`/`decodeGlyphs`;
     `fontGlyphs` builds a glyph run for any font. Standard 14 and Type1
     fonts write the same bytes as before.
   * TrueType fonts are subset by default: when the document is saved, the
     font program keeps only the glyphs shown with it (plus glyph 0 and the
     components of composite glyphs; glyph ids are unchanged, so
     CIDToGIDMap stays /Identity), /W and ToUnicode cover those glyphs, and
     the BaseFont gets an `ABCDEF+` subset tag. `mkTrueTypeFontWith
     EmbedWhole` embeds the whole font. Glyphs reach the subset through
     `recordGlyphs`, which `displayGlyphs`, `displayText`, `text` and the
     typesetting code call.
   * The name of an embedded TrueType font in the content streams is its
     PostScript name and an object number (`DejaVuSans_7`), so two fonts
     with the same PostScript name are two fonts. A control character and a
     soft hyphen (U+00AD) show no glyph with a TrueType font. A font whose
     loca table is not in increasing order is embedded whole.
   * Typesetting: a soft hyphen (U+00AD) between two characters is a place
     where the line can break, and it is not shown in other positions.
   * `wordSpace` has no effect with a two-byte (TrueType) font: this is
     how the Tw operator works.
   * `Graphics.PDF.Typesetting` exports `containerParaTolerance`, so that a
     new container can be made from the values of an existing one (#51)
   * PDF/A-3b output, `Graphics.PDF.Archive`: `setPDFA (pdfa3b icc)` writes,
     when the document is saved, an uncompressed XMP metadata stream
     (pdfaid, Dublin Core title/creator/description, pdf:Producer, and any
     `XMPExtension` with its PDF/A extension schema description), an
     OutputIntent with the given ICC profile, an indirect Info dictionary, a
     trailer /ID (a hash of the objects, so output stays deterministic), a
     PDF 1.7 header with a binary comment line, and no image interpolation.
     Documents that do not call `setPDFA` are written exactly as before.
   * A document that has problems is not written. A document without a
     page is a problem. The problems of a PDF/A document are: a part other
     than 2 and 3 or a conformance level other than B, a font that is not
     embedded (a standard 14 font), an output intent that is not an RGB,
     CMYK or gray ICC profile, a device colour that this profile does not
     permit, a text annotation (it has no appearance
     stream), an embedded file without a MIME type or in a PDF/A-2
     document, and an XMP extension prefix or property name that is not an
     XML name. The link annotations of a PDF/A document get the Print flag
     (/F 4). `renderPdfE`, `renderPdfTE` and `buildPdfE` return the
     problems as a `Left`; `renderPdf`, `renderPdfT` and `buildPdf` call
     `error`; `writePdf` and `writePdfT` raise an `IOError` and write no
     file. `IsFont` gains `fontEmbedded` (default `True`).
   * Embedded and associated files (PDF/A-3): `embedAssociatedFile` writes
     an EmbeddedFile stream (MIME /Subtype, /Params with /Size and optional
     /CreationDate and /ModDate) and a Filespec (/F in PDFDocEncoding, /UF,
     /AFRelationship, /Desc), listed in the catalog's /AF array and in the
     /Names /EmbeddedFiles name tree (sorted by the bytes of the keys).
     Two files can have the same name.
     `facturXExtension` is the Factur-X / ZUGFeRD XMP schema.
   * Digital signatures, `Graphics.PDF.Signature` (#8): `addSignature` adds
     a signature field that is not visible and reserves the space of the
     signature. `signPdfWith` signs the rendered document with a key and its
     certificates (`readSigner`, `parseSigner`): a detached CMS signature
     with SHA-256, for RSA keys and EC keys on a named curve. `signPdf`
     gives the bytes to sign to a function of the caller instead, for a key
     that the program cannot read. A document has one signature.
     New dependencies: `crypton` 1.0 or later, `crypton-x509` 1.7 or later
     and `crypton-x509-store` 1.6 or later. Stackage LTS 24 has these
     versions (#56). New example: `HPDF-Sign-Demo` (Test/sign.hs).
   * New examples: `HPDF-Unicode-Demo` (Test/unicode.hs) and
     `HPDF-PDFA-Demo` (Test/pdfa.hs).
   * Text in more than one rectangle (#6): `displayFormattedTextIn` and
     `displayBoxes` fill a list of rectangles in order and return the boxes
     that did not fit.
   * Add `drawWithPage'`, a strict `drawWithPage`: it evaluates the drawing
     to bytes immediately, and the document does not keep the drawing with
     the data that it refers to. Use it for a document with many pages: a
     document of 300 pages of text needs 58 MiB with it, and 320 MiB with
     `drawWithPage`. `drawWithPage` stays lazy, so that a drawing can use
     a value that is known only after it (for example the total number of
     pages).
   * Faster rendering: real numbers and hexadecimal strings are no longer
     written with `printf`, and the text monad is one function of its
     state. A document of text and shapes is rendered in less than half
     the time.
   * Real numbers are written in another form. The values are the same,
     but the bytes of almost all documents change:
       - a number has five decimals at most, and no zeros at the end:
         `12.5` and `3`, where it was `12.50000` and `3.00000`. A document
         is smaller (`demo.pdf`: 5% smaller);
       - the number that is written is the nearest to the exact value,
         with the even last digit on a tie, as the `printf` of C does.
         Before, `printf` of Haskell rounded the shortest decimal digits
         of the number: for example 0.000005 was written `0.00000` and is
         now `0.00001`. This occurs only for a number whose shortest
         digits end with a 5 at the sixth decimal.
   * A number that is not finite (NaN, Infinity) in a drawing is an error:
     the rendering raises an exception, and `writePdf` leaves no file.
     Before, "NaN" or "Infinity" was written in the document, which is
     not a PDF number. The library now depends on `directory`.
   * Gray and CMYK colours: `Color` has two new constructors, `Gray` and
     `Cmyk`. `fillColor` and `strokeColor` write them with the operators of
     DeviceGray and DeviceCMYK. `setUncoloredFillPattern` and
     `setUncoloredStrokePattern` paint a pattern in the device colour
     space of the colour. Code that matches on all the constructors of
     `Color` must add the two cases.
   * PDF/A: the output intent can be a CMYK or a gray ICC profile, and no
     longer only an RGB profile. The profile decides the device colours
     that the document can use: RGB colours and images with an RGB
     profile, CMYK colours and images with a CMYK profile, gray with each
     profile. A colour, an image, a shading or a pattern in another device
     colour space is a problem of the document.
   * PNG images, in `Graphics.PDF.Image`: `readPngFile`, `parsePng`,
     `pngBounds` and `createPDFPng`. All the colour types and numbers of
     bits of PNG are read, with their transparency (an alpha channel, a
     palette with alpha values, or one transparent colour). An interlaced
     image is read if its samples have 8 or 16 bits. The pixels of a file
     without an alpha channel go to the document as they are, with no
     decoding. A file that is not a correct PNG file gives `Left`.
   * Read existing PDF files, `Graphics.PDF.File`: `readPdfFile` and
     `parsePdfFile` give the objects of a file as values (`PdfFile`,
     `Value`, `Object`), and `renderPdfFile` and `writePdfFile` write them
     again with one cross-reference table. The reader knows the
     cross-reference tables with their updates (/Prev), the
     cross-reference streams and object streams of PDF 1.5, and the
     hybrid files. It is total, with limits of memory (`Limits`). A signature field that is
     not signed is written so that `signPdf` can still sign the file. New
     example: `HPDF-Rewrite-Demo` (Test/rewrite.hs).
   * Read encrypted PDF files: `parsePdfFileWithPassword` and
     `readPdfFileWithPassword` decrypt a file with its user password or its
     owner password. The reader knows all the revisions of the standard
     security handler: RC4 40 to 128 bits (/R 2 to 4), AES-128 (/R 4) and
     AES-256 (/R 5 and 6). `parsePdfFile` reads an encrypted file whose
     user password is empty. `pdfPermissions` has the permissions of a file
     that the user password opened (`Permissions`); the reader does not
     apply them, and a file written again is not encrypted.
   * Encryption, `Graphics.PDF.Encryption`: `encryptPdf` encrypts a
     rendered document with a user password and an owner password
     (AES-256, /R 6 of PDF 2.0), and the permissions of the document
     (`Permissions`). `Graphics.PDF.File.encryptPdfFile` encrypts a
     `PdfFile`. A document can be encrypted, then signed. A PDF/A document
     cannot be encrypted. A file whose permissions are restricted
     (`pdfPermissions`) is not encrypted again, unless
     `encIgnoreSourcePermissions` is True. `HPDF-Sign-Demo` also writes an
     encrypted and signed document.
   * Incremental updates: `Graphics.PDF.File.updatePdfFile` writes the
     bytes of a file (`PdfSource`, from `readPdfSource` or
     `parsePdfSource`), then the new, changed and deleted objects of a new
     `PdfFile` and a cross-reference section (a table, or a
     cross-reference stream after a stream). The signatures of the file
     stay valid. The objects of the update of an encrypted file are
     encrypted with the key of the file. An update respects the
     permission to modify the file and a DocMDP certification with no
     changes, unless `updatePdfFileWith` ignores them (`UpdateOptions`).
     `pdfPages` gives the pages of a file, and `isSignatureDict` tells a
     signature dictionary.
   * A second signature: `addSignatureField` adds a signature field to a
     page of a file that was read, then `updatePdfFile` and `signPdfWith` sign the
     update. It also works for an encrypted and signed file.
     `HPDF-Sign-Demo` also writes documents with two signatures.
   * Repair: the reader reads a file whose structure is not correct (a
     wrong `startxref` or offset, no table, no `/Root`) with a scan of the
     file, as poppler and qpdf do: the objects (the last one of each
     number), the objects of the object streams (also encrypted), the
     trailers and the cross-reference streams. An error of a value, of a
     limit or of the password is not repaired. The scan is linear, and
     the limits of the reader apply to it. `limitRepair` (True by
     default) can stop it, and `sourceRepaired` tells it. An incremental
     update of a repaired file is not possible.
   * Object streams and cross-reference streams (PDF 1.5): the objects
     that are not streams are compressed together in object streams, and
     a compressed cross-reference stream gives their places. A document
     is smaller: 43% of the bytes for 2,000 pages of text, 76% for the PDF
     files of a Linux system. The builder writes them by default
     (`objectStreams` of `PDFDocumentInfo`, only with `compressed`): the
     bytes of each document change, and its /Info is an object.
     `Graphics.PDF.File.renderPdfFile` writes them too (`RenderOptions`,
     `renderPdfFileWith`, `writePdfFileWith`). `encryptPdf` and
     `renderEncryptedPdfFile` put the objects in object streams, then
     encrypt the object streams (`encryptPdfWith` for a table). The
     signature dictionaries stay outside of the object streams: a
     document is still signed after its rendering. A PDF/A-1 file keeps a
     cross-reference table. An incremental update of a file with a
     cross-reference stream puts its objects in object streams too
     (`updateObjectStreams` of `UpdateOptions`).
   * Breaking change: `PDFDocumentInfo` has a new field, `objectStreams`.
     Code that makes a `PDFDocumentInfo` with its constructor, and not
     from `standardDocInfo`, must give it (a record with no value for it
     compiles with a warning, and fails when the document is rendered).
   * Optional content (layers), `Graphics.PDF.OptionalContent`:
     `createLayer` makes a layer and `inLayer` draws in it. A layer can
     be hidden or locked when the document opens. A viewer can also
     change it by itself, from the zoom, the printing, the export or the
     language (`layerZoom`, `layerPrint`, `layerExport`,
     `layerLanguage`). `createLayerCondition` makes the visibility depend
     on more than one layer (an /OCMD, with /VE when it is necessary).
     `layerAnnotation` puts an annotation in a layer, and `layerXObject`
     an image or a form everywhere it is drawn. `setLayerPanel`,
     `addRadioGroup` and `addLayerConfig` give the layer panel, the radio
     groups and other configurations. A PDF/A document can have layers,
     but not their usage. `/Locked` and `/VE` add `/Version /1.6` to the
     catalog. A wrong use of the layers is a problem of the document
     (`renderPdfE` gives `Left`): for example a layer that cuts a path, a
     layer of another document, or a panel that viewers do not show as
     it is written.
   * The layers of a file that is read, `Graphics.PDF.File`: `readLayers`
     lists them (names, states, usage, panel, radio groups,
     configurations), and `writeLayers` changes them and writes only the
     objects that change, so that an incremental update keeps the
     signatures. `addLayer` adds a layer, `putPageInLayer` and
     `putAnnotationsInLayer` put a page in a layer, and `removeLayer`
     removes a layer and the content that is visible only with it: the
     marked content of its sequences in the pages, the forms, the
     patterns, the Type 3 glyphs and the appearances, the XObjects and
     the annotations in it. The removal keeps the graphics state that the
     hidden content sets, as a viewer does.
   * `decodeStream` decodes ASCIIHexDecode and ASCII85Decode, and lists of
     filters with their `/DecodeParms`.
   * Tagged PDF, `Graphics.PDF.Structure`: `newStructElement` makes the
     structure tree (the standard types, and types of the document with
     a role map), `tagged` draws the content of an element (marked
     content with an MCID), `artifact` draws content that is not in the
     structure (headers, footers, decorations), `actualText` gives the
     text of a ligature or of a hyphenated word, and `taggedAnnotation`
     puts an annotation in an element. An element can have content on
     several pages. Elements have a title, a language, an alternative
     text, an actual text, an expansion and attributes (table, list,
     layout). `Graphics.PDF` does not export this module, because its
     type names are short (P, H1, L...).
   * PDF/A level A: `pdfaConformance = "A"` for PDF/A-2a and PDF/A-3a.
     `setPDFUA` makes a PDF/UA-1 document. These documents must have all
     their content in the structure or in artifacts: the content of the
     pages is read to check it. Other problems of PDF/UA are found too: no
     title, no language, an annotation that is not tagged or is in an
     element of the wrong type, a figure with no alternative text,
     headings that skip a level, a table, a list or a table of contents
     whose children are not correct, a language that is not a language
     tag, a layer with a usage (PDF/UA forbids /AS, as PDF/A does). A
     PDF/UA document has the header `%PDF-1.7`. HPDF cannot tag a
     signature field yet, so a PDF/UA document cannot be signed, and
     `addSignatureField` refuses a PDF/UA file. `encryptPdf` refuses a
     PDF/UA file without the permission to extract for accessibility.
   * Breaking change: `PDFDocumentInfo` has two new fields,
     `documentTitle` (the Info `/Title`, and `dc:title` in the metadata)
     and `documentLanguage` (the catalog `/Lang`, and `dc:language`). As
     for `objectStreams`, code that makes a `PDFDocumentInfo` with its
     constructor must give them. `metadataPacket` gives the XMP metadata
     of a PDF/A or PDF/UA document, and `xmpPacket` takes
     `documentTitle` when `pdfaTitle` is empty.
   * The structure tree of a file that is read, `Graphics.PDF.File`:
     `readStructure` gives the elements (type, standard type through the
     role map, title, language, alternative and actual text, expansion,
     ID, the attributes of `StructAttribute`) and their kids (elements,
     marked content, objects). A tree with a loop or a shared element
     gives `Left`, and so does a tree with more kids than `limitObjects`
     or more levels than `limitDepth`.
     `removeLayer` also changes the structure tree. The kids that refer
     to the removed content leave the tree, and so do the elements that
     become empty. The removed content is the marked content that leaves
     the pages and the forms, tagged content that no longer paints (such
     as `tagged e (inLayer l ...)`), the removed annotations, the
     XObjects that the layer hides, and the streams that only these
     annotations and XObjects use. /ParentTree and /IDTree lose the
     entries of the removed content and elements. Only the objects that
     change are written. When `removeLayer` cannot walk the tree (a loop,
     for example, or a tree that is too large), the tree stays as it is,
     and the layer is still removed.
     `HPDF-Rewrite-Demo structure` prints the tree.
   * `removeLayer` reads each array object that conditions (/OCGs, /VE)
     share one time. Before, many conditions that share a long /OCGs
     array made the removal slow.
   * The functions that use the catalog of a file that is read
     (`readLayers` and the other layer functions, `readStructure`,
     `updatePdfFile`, `encryptPdfFile`, `addSignatureField`) use the
     /Root of the trailer only when it refers to a dictionary object with
     the generation of that object (PDF 32000-1, 7.3.10). Else the file
     has no catalog: for example, `readLayers` gives `Left`, and
     `readStructure` gives an empty tree. The /Metadata of the catalog
     follows the same rule. `updatePdfFile` refuses a new file with no
     catalog (before, it refused only a /Root that is not a reference,
     and a higher version with no catalog).
   * `addSignatureField` reads the names of the fields of a file as the
     other readers do (PDFDocEncoding when the string has no byte order
     mark). Before, it read them as ISO Latin 1: it did not find an
     existing field whose name has a character such as a bullet, and it
     added a second field with the same name.
   * Documentation: the `docs` directory has tutorials, how-to guides,
     reference pages and explanations for all the features. The README
     is now short, and it links to them.
   * `removeLayer` removes the hidden content of all the pages and forms
     that share one /Resources or /Properties object. Before, it removed
     it only from the first one: the others kept the content, and lost
     the /Properties entry of the layer, thus a viewer always showed it.
   * `readLayers` reads the texts and the numbers that are in separate
     objects: the names of the layers and of the configurations, the
     languages, the zoom limits and the labels of the panel. It also reads
     these names in a separate object: the /Type of a layer, the
     /BaseState of a configuration and the categories (both also in
     `writeLayers`), and the states of the usage (/PrintState,
     /ExportState, /Preferred). `readStructure` reads the /S of an element,
     the types of /RoleMap, the owner (/O) of an attribute, and the /Type of
     an MCR or an OBJR in a separate object. Before, a layer with
     `/Name 12 0 R` had an empty name, a layer with `/Type 12 0 R` was not a
     layer, a configuration with `/BaseState 30 0 R` (object 30 is /OFF)
     showed its layers, and an element with `/S 12 0 R` made
     `readStructure` fail.
   * `putPageInLayer`, `putAnnotationsInLayer` and `writeLayers` read a
     reference to an object of another generation as null (PDF 32000-1,
     7.3.10), as Poppler does. `putPageInLayer` reads so the /Contents and
     the /Parent of the page, and the /Properties entries of its
     resources. `putAnnotationsInLayer` reads so the /Annots of the page
     and its annotations, and `writeLayers` the /Configs array. Before,
     they read the object with this number: `putPageInLayer` could put
     the content in a layer that does not exist, and
     `putAnnotationsInLayer` could change an annotation that a viewer does
     not use. And `writeLayers` did not write the new configurations when
     /Configs referred to an object that is not an array.
   * `removeLayer` refuses a file where a reference has another generation
     than its object. Viewers do not agree on such a reference: some read
     null, some read the object. Thus the removal cannot make sure that no
     viewer shows the hidden content. Before, it read the object with this
     number in most places.
   * `removeLayer` refuses a page whose /Contents array has an element
     that is not a reference to a stream, for example an integer or
     null. Viewers do not agree on such a page: Poppler draws it blank,
     Ghostscript draws the streams before this element. Before, the
     removal deleted such an element when it was not a reference.
   * `removeLayer` keeps a content stream of a page that is also a form or
     an appearance, and puts the new content of the page in a new stream
     when this stream is the first one. Before, it deleted the stream
     (then the form referred to an object that does not exist), or the
     form got the content of the page.
   * When the /Resources of a page refers to null (an object of another
     generation, or an object that does not exist), the functions of the
     layers use the resources of the /Pages node above the page, as
     PDF 32000-1 says (7.3.9: an entry whose value is null is not there),
     and as Poppler does. Ghostscript does not use them. Before,
     `removeLayer` kept the hidden content of such a page, and
     `putPageInLayer` removed the resources that the page gets from the
     /Pages node.
   * The structure tree after `removeLayer` is correct also when /Annots
     has an annotation that is a dictionary, not a reference to an object.
     Before, the removal kept the kids of the appearance of such an
     annotation when it removed the annotation. And it removed them when
     the annotation stayed, but shared its appearance stream with a
     removed annotation.
   * `removeLayer` finds the name of a marked-content sequence or of an
     XObject of a form, a pattern, a glyph of a Type 3 font or an
     appearance of an annotation in all its resources: its own
     /Resources, then those of the font for a glyph, then the resources of
     the place that paints it (the page for an appearance). It also reads
     a /Subtype, a /Type or the /P of a condition in a separate object.
     Before, it kept the hidden content when the name was only in the
     resources of the place, or a glyph had its own /Resources, or a
     /Subtype was in a separate object, and it removed the layer: a
     viewer then always showed this content. And it read a /P in a
     separate object as /AnyOn, thus it could write a wrong condition.
   * `removeLayer` reads the /VE of a condition only when it is an array,
     as Poppler, pdf.js and MuPDF do: else it reads /OCGs. It refuses a
     file with a condition that has the layer (in /VE or in /OCGs) and a
     /VE that it cannot read: an operand that is not an OCG, an array
     that is not an operation, more than 50 nested arrays or more than
     10000 nodes. Poppler reads all the /VE: it reads such an operand or
     array, and a part that is deeper than 50 nested arrays, as true.
     Before, the removal read these conditions with /OCGs, or as visible,
     and the hidden content could show when the layer was gone.
   * `removeLayer` writes again a condition that has the layer when the
     condition is a dictionary in another value, for example in
     /Properties or in the /OC of a form, as it does for a condition
     object, also a condition in another condition. Before, such a
     condition kept the reference to the removed layer, and a viewer could
     then show content that the condition hid.
   * `removeLayer` writes a condition that is always true without the
     layer with no /OCGs, /P and /VE: it then has no effect (PDF 32000-1,
     8.11.2.2). Before, it wrote an empty /OCGs, and Poppler hid the
     content of such a condition.
   * `removeLayer` removes the /Properties entries of the layer from the
     own /Resources of a Type 3 font object. Before, they stayed, and
     referred to the removed layer.
   * `removeLayer` cleans the glyphs of a Type 3 font that a graphics state
     sets (the /Font of an /ExtGState, with the `gs` operator). Before, it
     kept their hidden content, and removed the layer: a viewer then
     always showed this content.

## 1.8

   * Added Github CI
   * Allow specifying encodings and merging them (#17)

## 1.7

   * Add transparency support and more function types (#16)

## 1.6.1

   * Fix for building with mtl-2.3

## 1.6.0

   * Allow parsing afm-data from bytestring

## 1.5.3

   * Fixed distribution issue (font files not correctly embedded in the sdist
     archive)

## 1.5.2

   * Embed fonts and encodings

## 1.5.1

   * Fix JPEG support

## 1.5.0

   * Fix build with recent compilers
   * Use hyphenation package
