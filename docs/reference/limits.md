# Formats and limits

The formats and the algorithms that HPDF writes and reads, the limits of
the reader, and what HPDF does not do.

## Documents that the builder writes

| Document | Header | Notes |
|----------|--------|-------|
| Default | `%PDF-1.5` | Object streams and a cross-reference stream |
| With `objectStreams = False` or `compressed = False` | `%PDF-1.5` | A cross-reference table |
| PDF/A or PDF/UA | `%PDF-1.7` | XMP metadata. A PDF/A document also has a file identifier |
| With a locked layer or a layer condition with an expression | `%PDF-1.5` | The catalog has `/Version /1.6` |

The same document gives the same bytes each time. The encryption, the
signatures and the incremental updates use random bytes.

A real number is written with five decimals at most.

## Standards

| Standard | Support |
|----------|---------|
| PDF/A-2b, PDF/A-3b (ISO 19005) | Written. HPDF checks a part of the rules |
| PDF/A-2a, PDF/A-3a | Written, with a structure tree |
| PDF/A-1 | Not written. A PDF/A-1 file that is written again keeps a cross-reference table |
| PDF/UA-1 (ISO 14289-1) | Written. HPDF checks a part of the rules |
| Factur-X, ZUGFeRD | The XMP metadata and the attached file. The XML is not made and not checked |
| PAdES | The `ETSI.CAdES.detached` format of a signature |

## Fonts

| Font | Embedded | Characters |
|------|----------|------------|
| Standard 14 | No | The characters of the MacRoman encoding; the symbols of Symbol and ZapfDingbats |
| Type 1 (PFB and AFM) | Yes | The characters of its encoding |
| TrueType | Yes, a subset or the whole font | The characters of the font, with a ToUnicode CMap so that the text can be copied |

- An OpenType font with CFF outlines is not accepted.
- There is no shaping and no kerning with a TrueType font.
- A TrueType font whose `loca` table is not in increasing order is
  embedded whole.

## Images

| Format | Support |
|--------|---------|
| JPEG | The bytes of the file are embedded. The image is not decoded |
| PNG | All the colour types and numbers of bits, with their transparency |
| PNG, interlaced | Only with samples of 8 or 16 bits |
| Raw | RGB pixels, 8 bits for each component |

## Signatures

| Item | Support |
|------|---------|
| Format | A detached CMS (PKCS #7) signature, with the certificates of the signer |
| Digest | SHA-256 |
| Keys | RSA, and EC on a named curve; PEM files that are not encrypted |
| External signer | A function that returns the CMS signature in DER |
| Signatures in a document | One from the builder; more in incremental updates |
| Appearance | Not visible |
| Default reserved size | 8192 bytes (`sigSize`) |

## Encryption

| Operation | Algorithms |
|-----------|------------|
| Writing | AES-256 (the standard security handler of PDF 2.0, revision 6) |
| Reading | RC4 with 40 to 128 bits (revisions 2 to 4), AES-128 (revision 4), AES-256 (revisions 5 and 6) |

Only the standard security handler (passwords) is known. A password for
the encryption must be printable ASCII.

## Files that the reader reads

| Item | Support |
|------|---------|
| Cross-reference tables, with the updates of a file | Yes |
| Cross-reference streams and object streams (PDF 1.5) | Yes |
| Hybrid files | Yes |
| Files whose cross-reference is not correct | Repaired with a scan of the file |
| Encrypted files | Yes: see above |
| Stream filters of `decodeStream` | FlateDecode (with PNG predictors), ASCIIHexDecode, ASCII85Decode |
| Other stream filters | The streams are copied as they are, and not decoded |

The reader gives the objects of the document. It does not keep the
structure of the file: the object streams, the cross-reference sections
and the linearization. The writer makes a new structure.

## Default limits of the reader

| Limit | Default |
|-------|---------|
| Bytes of one decoded stream | 256 MiB |
| Bytes of all the decoded streams of a file | 512 MiB |
| Entries of the cross-reference sections; also the kids of a structure tree, and the values that the pruning of the tree reads in the resources | 2,000,000 |
| Depth of arrays and dictionaries | 256 |

The reader is total: a file that is not correct gives `Left`, and not an
exception.

## What HPDF does not do

- Form fields other than signature fields.
- Visible signatures, time stamps, and the check of a signature.
- The check of a document against all the rules of PDF/A or PDF/UA: use
  a validator such as veraPDF.
- Text shaping, kerning with TrueType fonts, and OpenType fonts with CFF
  outlines.
- Tagged content in a form XObject or in a pattern.
- Linearized ("fast web view") files.
- Changes of the structure tree of a file, other than the changes of
  `removeLayer`.
- The copy of pages from one file to another file, and the extraction
  of the text of a file.
