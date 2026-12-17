(** Writing PDF Files *)

(** When set to [true], various pieces of information are printed to standard
output when a PDF is written. On library startup, is [false]. *)
val write_debug : bool ref

(** {2 Encryption methods} *)

(** Encryption methods. The boolean for [AES128bit], [AES256bit] and
[AES256BitISO] indicates encryption of metadata or lack thereof.
AlreadyEncrypted is used as a flag to prevent garbage collection internally by
[pdf_to_file_recrypting]. *)
type encryption_method =
  | PDF40bit
  | PDF128bit
  | AES128bit of bool
  | AES256bit of bool
  | AES256bitISO of bool
  | AlreadyEncrypted

(** The type of an encryption with certain user permissions. *)
type encryption = 
  {encryption_method : encryption_method;
   owner_password : string;
   user_password : string;
   permissions : Pdfcrypt.permission list}

(** {2 Writing to outputs, channels and files.} *)

(** Write a PDF document to a [Pdfio.output], optionally encrypting. If
[?preserve_objstm] is set (default is false), object streams which were in the
original file will be preserved. If [?create_objstm] is set (default is false),
additional new object streams will be created. To re-encrypt the file using its
existing encryption, provide the user or owner password in the [?recrypt]
argument. *)
val pdf_to_output :
  ?update:bool ->
  ?preserve_objstm:bool ->
  ?generate_objstm:bool ->
  ?compress_objstm:bool ->
  ?recrypt:string option ->
  encryption option -> bool -> Pdf.t -> Pdfio.output -> unit

(** As [pdf_to_output] but to an OCaml channel. If the second boolean is set, build a new
/ID (don't set this for encrypted documents). *)
val pdf_to_channel :
  ?update:bool ->
  ?preserve_objstm:bool ->
  ?generate_objstm:bool ->
  ?compress_objstm:bool ->
  ?recrypt:string option -> 
  encryption option -> bool -> Pdf.t -> out_channel -> unit

(** Used internally: set by [Pdfread]. Given a filename and the byte offset of a
cross-reference section, returns the /Size of its trailer. *)
val trailer_size_at : (string -> int -> int option) ref

(** As [pdf_to_channel] but to a named file. *)
val pdf_to_file_options :
  ?update:bool ->
  ?preserve_objstm:bool ->
  ?generate_objstm:bool ->
  ?compress_objstm:bool ->
  ?recrypt:string option ->
  encryption option -> bool -> Pdf.t -> string -> unit

(** Simple write to given file name. Equivalent to [pdf_to_file_options false None true] *)
val pdf_to_file : Pdf.t -> string -> unit

(** {2 String of a PDF object} *)

(** Calculate a string of a pdf object. *)
val string_of_pdf : Pdf.pdfobject -> string

(** Calculate a string of a pdf object, but include binary data too. *)
val string_of_pdf_including_data : Pdf.pdfobject -> string

(** For debug, print out the PDF's objects to standard output. *)
val debug_whole_pdf : Pdf.t -> unit

(** Convert a PDF string to Hex PDF string representation *)
val make_hex_pdf_string : string -> string

(** PDF requires floats to be converted to strings in a particular way (for example, avoiding scientific notation). *)
val format_real : float -> string

(** The same as [string_of_int], but faster. *)
val format_int : int -> string

(** Convert an internal string to PDF string format. *)
val make_pdf_string : string -> string

(** Convert an internal name (beginning with '/') to PDF name syntax, escaping
characters with #xx where required. *)
val make_pdf_name : string -> string

(** {2 Low-level functions for other writers}

These are used by {!Pdflinearize}, which lays out a file itself. In each,
[changetable] maps old object numbers to new ones; references not in it are
written unchanged. *)

(** The [%PDF-x.y] header and binary comment line. *)
val file_header : Pdf.t -> string

(** [output_object o changetable n obj] writes [obj] as indirect object
number [n], i.e. [n 0 obj ... endobj]. References are renumbered by
[changetable]. If it is empty, they are written unchanged. Otherwise it must
map every object in the file, and a reference to a number it does not contain
is written as [null]. The same applies to [object_length] and
[string_of_trailerdict]. *)
val output_object : Pdfio.output -> (int, int) Hashtbl.t -> int -> Pdf.pdfobject -> unit

(** The exact number of bytes [output_object] would write for the same
arguments. Stream data is not loaded, unless it must be decrypted to find its
length. The stream's /Length is not checked: it must be correct. *)
val object_length : (int, int) Hashtbl.t -> int -> Pdf.pdfobject -> int

(** A trailer dictionary as a string, with the /ID strings in hexadecimal. *)
val string_of_trailerdict : (int, int) Hashtbl.t -> Pdf.pdfobject -> string
