(** Parsing PDF Graphics Streams *)

(** {2 Operator arguments} *)
type point = {x : float; y : float}

type curve = {x1 : float; y1 : float; x2 : float; y2 : float; x3 : float; y3 : float}

type rect = {rx : float; ry : float; rw : float; rh : float}

type rgb = {red : float; green : float; blue : float}

type cmyk = {cyan : float; magenta : float; yellow : float; black : float}

(** The elements of a TJ operator: strings and kerns. The representation is
compact and private: use [tj_to_list] and [tj_of_list]. *)
type tj

(** The elements of a TJ operator, in order, as [Pdf.String] and [Pdf.Real]
objects. *)
val tj_to_list : tj -> Pdf.pdfobject list

(** Make the elements of a TJ operator from [Pdf.String], [Pdf.Real] and
[Pdf.Integer] objects. Empty strings, which show nothing, are dropped. Any other
object is dropped with a warning. *)
val tj_of_list : Pdf.pdfobject list -> tj

(** {2 Operators} *)

(** PDF graphics stream operators. *)
type t =
  | Op_w of float
  | Op_J of int
  | Op_j of int
  | Op_M of float 
  | Op_d of float list * float
  | Op_ri of string
  | Op_i of float
  | Op_gs of string
  | Op_q
  | Op_Q
  | Op_cm of Pdftransform.transform_matrix
  | Op_m of point
  | Op_l of point
  | Op_c of curve
  | Op_v of float * float * float * float
  | Op_y of float * float * float * float
  | Op_h
  | Op_re of rect
  | Op_S
  | Op_s
  | Op_f
  | Op_F
  | Op_f'
  | Op_B
  | Op_B'
  | Op_b
  | Op_b'
  | Op_n
  | Op_W
  | Op_W'
  | Op_BT
  | Op_ET
  | Op_Tc of float
  | Op_Tw of float
  | Op_Tz of float
  | Op_TL of float
  | Op_Tf of string * float
  | Op_Tr of int
  | Op_Ts of float
  | Op_Td of point
  | Op_TD of point
  | Op_Tm of Pdftransform.transform_matrix
  | Op_T'
  | Op_Tj of string
  | Op_TJ of tj
  | Op_' of string
  | Op_'' of float * float * string
  | Op_d0 of point
  | Op_d1 of float * float * float * float * float * float
  | Op_CS of string
  | Op_cs of string
  | Op_SC of float list 
  | Op_sc of float list 
  | Op_SCN of float list
  | Op_scn of float list
  | Op_SCNName of string * float list
  | Op_scnName of string * float list
  | Op_G of float
  | Op_g of float
  | Op_RG of rgb
  | Op_rg of rgb
  | Op_K of cmyk
  | Op_k of cmyk
  | Op_sh of string
  | InlineImage of (Pdf.pdfobject * Pdf.pdfobject option * Pdfio.bytes)
  | Op_Do of string
  | Op_MP of string
  | Op_DP of string * Pdf.pdfobject 
  | Op_BMC of string 
  | Op_BDC of string * Pdf.pdfobject 
  | Op_EMC 
  | Op_BX
  | Op_EX
  | Op_Unknown of string
  | Op_Comment of string

(** Parse a single byte stream to an operator list given a document and resource
dictionary. *)
val parse_single_stream :
  Pdf.t -> Pdf.pdfobject -> Pdfio.bytes -> t list

(** Parse a list of byte streams to an operator list given a document and resource
dictionary. *)
val parse_stream :
  Pdf.t -> Pdf.pdfobject -> Pdfio.bytes list -> t list

(** Concatenate a list of bytes, with a newline between each, as the content
streams of a page are joined when parsed. A newline, rather than other
whitespace, ends a comment running to the end of a stream. *)
val concat_bytess : Pdfio.bytes list -> Pdfio.bytes

(** Given a pdf document, resource dictionary and list of streams representing
the graphics content (PDF allows a single page's graphics content to be split
over several streams), return a list of operators. Raises PDFError on bad
content. *)
val parse_operators :
  Pdf.t -> Pdf.pdfobject -> Pdf.pdfobject list -> t list

(** Flatten a list of operators to an uncompressed PDF stream. *)
val stream_of_ops : t list -> Pdf.pdfobject

(** [content_depth pdf resources content] gives the number of [q] operators in
the page content streams [content] left unmatched by a later [Q], as a viewer
would see it: a [Q] with no [q] to match is ignored. This is how many [Q]
operators must follow the content to restore the graphics state. The result is
[None] if the streams contain nothing but whitespace and comments. The streams
are not altered. Raises [Pdf.PDFError] if the content cannot be parsed. *)
val content_depth : Pdf.t -> Pdf.pdfobject -> Pdf.pdfobject list -> int option

(** [remove_comments pdf resources content] removes comments from the content
streams [content] (of a page, or a single form XObject or similar), returning
the new list of streams. Where possible, each comment is cut out and everything
else is left as it was: streams which contain no comments are returned as they
are, and the others are replaced by new, uncompressed, streams with the same
dictionary. Otherwise, the content is parsed and written as a single new stream,
with the dictionary of the first. Raises [Pdf.PDFError] if the content cannot be
parsed. *)
val remove_comments : Pdf.t -> Pdf.pdfobject -> Pdf.pdfobject list -> Pdf.pdfobject list

(** Make a string of a single operator (for debug purposes). *)
val string_of_op : t -> string

(** Same as [string_of_op], but of several operators (for debug purposes). *)
val string_of_ops : t list -> string

(** Given a pdf, a resources dictionary and a colourspace dictionary, give the
number of bytes per pixel in the stored image data. *)
val components : Pdf.t -> Pdf.pdfobject -> Pdf.pdfobject -> int

(** When this reference is set, some debug information is printed to Standard Output. *)
val debug : bool ref

(** Whitespace between operators *)
val whitespace : string ref

(** Add whitespace even where not lexically-required. *)
val always_add_whitespace : bool ref

(** If set, comments will be written. *)
val write_comments : bool ref

(** The operation which begins an artifact in PDF/UA *)
val begin_artifact : t

(** The operation which ends an artifact in PDF/UA *)
val end_artifact : t
