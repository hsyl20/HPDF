# Signatures, updates, encryption and permissions

This page explains how the signatures, the incremental updates and the
encryption of PDF work. It also explains why HPDF does them in a given
order, and what the permissions protect.

## What a signature covers

A digital signature of a PDF file is in the file that it signs. The file
has a signature dictionary with a hole: a reserved space for the
signature. The signature covers all the bytes of the file except the
hole. The dictionary records which bytes these are (the byte range).

This has three consequences in HPDF.

- **Signing is the last step.** The signature covers the final bytes.
  `addSignature` only adds the field and reserves the space.
  `signPdfWith` computes the signature of the rendered bytes and writes
  it in the hole.
- **The space has a fixed size.** You choose the size of the hole before
  the signature exists. `sigSize` must be sufficient for the signature
  and all its certificates. When it is not, `signPdfWith` gives `Left`.
- **The signature dictionary has a known place.** HPDF keeps it outside
  of the object streams, where the bytes would be compressed.

The signature is a detached CMS signature: the same format as a signed
e-mail. For a key that the program cannot read, `signPdf` gives the
bytes to your function, and your function calls the smart card or the
service.

## Why a change breaks a signature

When you read a file and write it again with `writePdfFile`, HPDF writes
all the objects in a new file. The objects have other places, and the
bytes are different. A signature of the old bytes is not valid for the
new file.

## Incremental updates

PDF has a way to change a file and keep its bytes. An incremental update
adds to the end of the file:

1. the objects that are new or changed;
2. a cross-reference section for these objects, which refers to the
   section before it.

A reader starts at the end of the file. It sees the new objects first,
and the old objects where there is no new one.

The first bytes of the file do not change. A signature that covers them
is still valid: a viewer reports that the document was signed, and then
changed. This is how a document gets a second signature.
`addSignatureField` adds the field to the file, `updatePdfFile` writes
the update, and `signPdfWith` signs all the bytes, with the first
signature.

For this reason, the functions that change a file change as few objects
as possible. `writeLayers` writes only the objects that are different.

### What an update cannot do

- A file that the reader repaired has no correct cross-reference to
  refer to. An update of it is not possible.
- An update cannot encrypt a file, because the old bytes stay as they
  are.

### Certified documents

A signature can certify a document and forbid changes (a DocMDP
signature with no changes permitted). A change then makes the
certification not valid. `updatePdfFile` refuses to update such a file,
unless you ask for it with `updateIgnoreCertification`.

## Encryption

The encryption of PDF encrypts the strings and the streams of the
objects. The structure of the file stays readable: the object numbers,
the dictionaries and their keys.

HPDF writes AES-256, the encryption of PDF 2.0. It reads this format and
the older ones (RC4, AES-128), which it does not write.

### Two passwords

The user password opens the document. The owner password opens the
document too, and gives all the permissions.

### Permissions are not a protection

The permissions say what a user can do after the user password opened
the document: print, copy, change. But the user password decrypts all
the content. Nothing in the format stops a program that has the content
from printing or copying it. The permissions are a request to the
viewer, and a correct viewer respects it.

HPDF follows the same model, and makes the decisions explicit:

- The reader does not apply the permissions. It gives them to your
  program (`pdfPermissions`), and your program decides.
- The functions that would remove a restriction refuse by default.
  `updatePdfFile` refuses a file without the permission to modify.
  `encryptPdf` refuses to encrypt again a file with restricted
  permissions, because the new owner password would remove the
  restrictions.
- An option turns each refusal off: `updateIgnorePermissions`,
  `encIgnoreSourcePermissions`. The owner of a document can have a good
  reason, and the bytes are not protected in any case.

To protect the content, use a user password that is not empty, and give
it only to the persons who can read the document.

## The order of the steps

```
render  ->  encrypt  ->  sign  ->  update and sign again
```

- **Encrypt, then sign.** The signature covers the bytes of the file.
  The encryption changes the bytes, thus it comes first. `encryptPdf`
  refuses a signed document.
- **Update an encrypted file with its key.** The objects of the update
  are encrypted with the key of the file. A reader thus decrypts the old
  objects and the new objects in the same way. Open the file with the
  owner password.

## Standards that limit these features

- PDF/A does not permit encryption.
- A PDF/A document with a signature field conforms only after it is
  signed: before that, the signature is empty.
- An encrypted PDF/UA document must permit the extraction for
  accessibility, so that a screen reader can read it.
- HPDF cannot sign a PDF/UA document, because it cannot tag a signature
  field yet.

## Related

- [Sign a document](../how-to/sign.md)
- [Encrypt a document](../how-to/encrypt.md)
- [Update a PDF file](../how-to/update-files.md)
- [Formats and limits](../reference/limits.md)
