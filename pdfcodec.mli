(** Encoding and Decoding PDF Streams *)

(**
{b Currently supported:}
- Decoders: ASCIIHexDecode, ASCII85Decode, FlateDecode, RunLengthDecode, CCITTFaxDecode, LZWDecode, JBIG2 (via jbig2dec)
- Encoders: ASCIIHexDecode, ASCII85Decode, FlateDecode, RunLengthDecode, CCITTFaxDecode G3, CCITTFaxDecode G4
- Decode predictors: PNG (all), TIFF (1, 2, 4, 8 and 16-bit).
- Encode predictors: PNG (all), TIFF. Through [encode_pdfstream], data is treated as one-byte samples, [predictor_columns] to a row.
*)

(** {2 Types} *)

(** Supported encodings. *)
type encoding =
  | ASCIIHex
  | ASCII85
  | RunLength
  | Flate
  | CCITT of int * int
  | CCITTG4 of int * int

(** Predictors. *)
type predictor =
    TIFF2
  | PNGNone
  | PNGSub
  | PNGUp
  | PNGAverage
  | PNGPaeth
  | PNGOptimum

(** There was bad data. *)
exception Couldn'tDecodeStream of string

(** CamlPDF doesn't support this encoding or its predictor. *)
exception DecodeNotSupported of string

(** {2 Encoding} *)

(** Encode a PDF stream with an encoding. If [only_if_smaller] is true, the
    stream remains uncompressed if compression would make it bigger.
    [predictor] and [predictor_columns] describe any predictor to be used, on
    rows of [predictor_columns] bytes. A PNG predictor pads an unfinished final
    row with zeros. *)
val encode_pdfstream : Pdf.t -> encoding -> ?only_if_smaller:bool -> ?predictor:predictor -> ?predictor_columns:int -> Pdf.pdfobject -> unit

(** Encode many PDF streams, as [encode_pdfstream] does each one. A stream which
appears more than once in the list is encoded only once. Flate encoding with no
predictor is shared among up to [!Pdfutil.max_domains] domains; the results are
the same whatever that number. If an exception is raised, the streams before the
one which raised it have been encoded, and those after it have not. *)
val encode_pdfstreams : Pdf.t -> encoding -> ?only_if_smaller:bool -> ?predictor:predictor -> ?predictor_columns:int -> Pdf.pdfobject list -> unit

(** {2 Decoding} *)

(** Given a document and stream, decode. The pdf document is updated
with the decoded stream. May raise either of the exceptions above. If
[jbig2dec] is given, JBIG2 streams will be decompressed with it. Otherwise,
they are left alone. *)
val decode_pdfstream : ?jbig2dec:string -> Pdf.t -> Pdf.pdfobject -> unit

(** Given a document and stream decode just one stage. May raise either of the
exceptions above. If [jbig2dec] is given, JBIG2 streams will be decompressed
with it. Otherwise, they are left alone. *)
val decode_pdfstream_onestage : ?jbig2dec:string -> Pdf.t -> Pdf.pdfobject -> unit

(** Given a document and stream decode until there's an unknown decoder. May
raise [Couldn'tDecodeStream]. If [jbig2dec] is given, JBIG2 streams will be
decompressed with it. Otherwise, they are left alone. *)
val decode_pdfstream_until_unknown : ?jbig2dec:string -> Pdf.t -> Pdf.pdfobject -> unit

(** For each of the streams whose first filter is FlateDecode, decode that first
stage, as [decode_pdfstream_onestage] would, sharing the work among up to
[!Pdfutil.max_domains] domains. A stream for which [decode_pdfstream_onestage]
would raise an exception is left alone, as are other streams, so this never
raises one itself, except [Out_of_memory], [Stack_overflow] or [Sys.Break]. Use
it before decoding the same streams in sequence, to do the Flate stage of that
work in parallel. The streams decoded end up the same as if it had not been
used. *)
val predecode_flate : Pdf.t -> Pdf.pdfobject list -> unit

(** Given a [Pdfio.input] with pointer at the first byte and an inline image
stream dictionary, decode the first decoder and its predictor. Return the data,
or [None] if this decoder isn't supported but the data pointer has been left in
the right place. The exceptions above can both be raised, in the case of bad
data or a completely unknown encoding. *)
val decode_from_input : Pdfio.input -> Pdf.pdfobject -> Pdfio.bytes option

(** {2 Low level functionality} *)

(** Setting this changes globally the FlateDecode compression level. Default 6. *)
val flate_level : int ref

(** Encode data in FlateDecode. *)
val encode_flate : Pdfio.bytes -> Pdfio.bytes

(** Decode data in FlateDecode. *)
val decode_flate : Pdfio.bytes -> Pdfio.bytes

(** Encode data in CCITTDecode Group 3. *)
val encode_ccitt : int -> int -> Pdfio.bytes -> Pdfio.bytes

(** Encode data in CCITTDecode Group 4, given columns, rows, and 1bpp data
    (1 = white) with each row padded to a whole byte. The result is suitable for
    [/CCITTFaxDecode] with [/K -1] and [/Columns] set, all other parameters
    default. *)
val encode_ccittg4 : int -> int -> Pdfio.bytes -> Pdfio.bytes

(** Setting this boolean prints some debug information. *)
val debug : bool ref

(**/**)

val encode_predictor : int -> int -> int -> int -> Pdfio.bytes -> Pdfio.bytes

val decode_predictor : int -> int -> int -> int -> Pdfio.bytes -> Pdfio.bytes
