(** Parsing ToUnicode and encoding CMaps *)

(** {2 ToUnicode CMaps} *)

(** Parse a ToUnicode CMap, given as a stream (or, malformed but seen, as the
    name /Identity-H or /Identity-V), giving pairs of character code and the
    UTF-16BE string it maps to, in the order they appear. Raises [Pdf.PDFError]
    or [Failure] on a malformed CMap. *)
val parse_tounicode : Pdf.t -> Pdf.pdfobject -> (int * string) list

(** {2 Encoding CMaps} *)

(** An encoding CMap. [codespace] gives the codespace ranges, as pairs of
    byte strings of equal length, shortest first. [cidmap] gives the
    code-to-CID mapping as a list, in priority order, of arrays of ranges (code
    length in bytes, low code, high code, first CID), each sorted for binary
    search. An empty list means the identity mapping. A notdef range, which maps
    all its codes to the one CID c, is stored with first CID -c - 1. [wmode] is
    the writing mode: 0 for horizontal, 1 for vertical. *)
type encoding =
  {codespace : (string * string) list;
   cidmap : (int * int * int * int) array list;
   wmode : int}

(** Parse an encoding CMap, given as a stream or as the name of a predefined
    CMap. A CMap it uses, by /UseCMap or "usecmap", is included at lower
    priority. Malformed content is ignored rather than raising an exception. *)
val parse_encoding : Pdf.t -> Pdf.pdfobject -> encoding

(** A predefined CMap of ISO 32000, by name without the leading slash. One we
    do not have (e.g Identity-H) is two-byte with the identity mapping. Parsed
    CMaps are memoised. *)
val predefined : string -> encoding

(** [code_length codespace s pos] is the length of the code at position [pos]
    in [s]. A full match against a codespace range is preferred, shortest first.
    Failing that, the length of a range whose first byte matches is used, or of
    the shortest range. *)
val code_length : (string * string) list -> string -> int -> int

(** Split a string into its codes, each with its bytes, given codespace
    ranges. With none, every code is one byte. *)
val codes_of_string : (string * string) list -> string -> (int * string) list

(** [cid_of_code cidmap code nbytes] is the CID of a code of [nbytes] bytes.
    With an empty [cidmap] (identity), the code is the CID. If the code is not
    in the mapping, the CID is 0 (.notdef). *)
val cid_of_code : (int * int * int * int) array list -> int -> int -> int
