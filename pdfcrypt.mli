(** Decrypting PDF files *)

(** Note that encryption depends on fixed object and generation numbers: don't
change these (for example by calling [Pdf.remove_unreferenced] on the PDF)
before writing.

Encryption support is part of the [Pdfwrite] module, since files are encrypted when they're written.

Passwords are given in UTF-8. For 40 bit, 128 bit and AES (128 bit)
encryption, they are converted to PDFDocEncoding, as the standard requires.
When encrypting, a password which cannot be converted is an error. When
decrypting, it is a wrong password.

For AES256 encryption, the standard requires passwords to be processed with
SASLprep (RFC 4013). This is not done here: the caller must do it. Only the
first 127 bytes of such a password are used. *)

(** If this is set, various debug is produced on standard output. On startup, is set to false *)
val crypt_debug : bool ref

(** Encryption methods. The boolean for [AES128bit], [AES256bit] and
[AES256BitISO] indicates encryption of metadata or lack thereof.
[AlreadyEncrypted] is used internally by {!Pdfwrite}. Re-exported as
{!Pdfwrite.encryption_method}. *)
type encryption_method =
  | PDF40bit
  | PDF128bit
  | AES128bit of bool
  | AES256bit of bool
  | AES256bitISO of bool
  | AlreadyEncrypted

(* Permissions. *)
type permission =
  | NoEdit 
  | NoPrint
  | NoCopy 
  | NoAnnot
  | NoForms
  | NoExtract
  | NoAssemble
  | NoHqPrint

(** Decrypt a PDF document, given the user password, returning the permissions
under which the document was encrypted. In a document read lazily, objects not
yet read from the file are decrypted when they are read. *)
val decrypt_pdf : ?keyfromowner:string -> string -> Pdf.t -> Pdf.t option * permission list

(** Decrypt a PDF document, given the owner password. *)
val decrypt_pdf_owner : string -> Pdf.t -> Pdf.t option

(** Is a PDF encrypted? *)
val is_encrypted : Pdf.t -> bool

(** [recrypt_pdf decrypted_and_modified] re-encrypts a PDF document
which was decrypted using the user password and owner password from the
original encrypted file and the same permissions and encryption parameters. *)
val recrypt_pdf : ?renumber:bool -> Pdf.t -> string -> Pdf.t

(** Encrypt a PDF document, using 40 bit encryption, with given user and
owner passwords. With this, and the other [encrypt_pdf] functions below, any
object which cannot be encrypted is replaced by null, with a warning, rather
than left unencrypted. *)
val encrypt_pdf_40bit : string -> string -> permission list -> Pdf.t -> Pdf.t

(** Ditto for 128 bit encryption *)
val encrypt_pdf_128bit : string -> string -> permission list -> Pdf.t -> Pdf.t

(** Encrypt a file using the AESV2 Crypt filter *)
val encrypt_pdf_AES : bool -> string -> string -> permission list -> Pdf.t -> Pdf.t

(** Encrypt a file using the AESV3 Crypt filter *)
val encrypt_pdf_AES256 : bool -> string -> string -> permission list -> Pdf.t -> Pdf.t

(** Encrypt a file using the AESV4 (ISO) Crypt filter *)
val encrypt_pdf_AES256ISO : bool -> string -> string -> permission list -> Pdf.t -> Pdf.t

(** [encrypt_object password pdf objnum obj] encrypts [obj] as object number
[objnum], generation 0, of [pdf], which must already be encrypted: it has an
/Encrypt dictionary and an /ID. The password may be the user or owner password.
This lets a writer add an object, such as a linearization hint stream, to a
document after the rest of it has been encrypted. *)
val encrypt_object : string -> Pdf.t -> int -> Pdf.pdfobject -> Pdf.pdfobject

(**/**)

(** Just decrypt a single stream, given the user password, and pdf. This is used
to decrypt cross-reference streams during the reading of a file -- the PDF is
only partially formed at this stage. For internal use by Pdfread. *)
val decrypt_single_stream :
  string option -> string option -> Pdf.t -> int -> int -> Pdf.pdfobject -> Pdf.pdfobject

(** Read encryption parameters from an encrypted PDF. They are the encryption type,  *)
val get_encryption_values : Pdf.t -> Pdfcryptprimitives.encryption * string * string * int32 * string * string option * string option

(** Parse a /P value, giving the permissions *)
val banlist_of_p : int32 -> permission list
