(** Standard PDF Fonts *)

(** Calculate the width, in millipoints, of a string in the given font, taking
into account kerning if the first argument is true. *)
val textwidth : bool -> Pdftext.encoding -> Pdftext.standard_font -> string -> int

(** Calculate the width, in millipoints, of a character in the given font,
    provided with the encoding and an encoding table built with
    [Pdftext.table_of_encoding]. *)
val charwidth : Pdftext.encoding -> (int, string) Hashtbl.t -> Pdftext.standard_font -> int -> int

(** [kern encoding font c c'] is the kern, in millipoints, between character
    codes [c] and [c'] in the given font and encoding, or zero if there is none.
    It is usually negative, moving the characters together. When kerning more
    than one pair, partially apply to the encoding and font just once. *)
val kern : Pdftext.encoding -> Pdftext.standard_font -> int -> int -> int

(** [glyph_kern font n n'] is the same, but given glyph names such as ["/A"]. *)
val glyph_kern : Pdftext.standard_font -> string -> string -> int

(** The appropriate amount to subtract from the y-coordinate of a 1pt text line
to place it vertically centered around the y coordinate, rather than with the
baseline at that y coordinate. *)
val baseline_adjustment : Pdftext.standard_font -> int

(** The data extracted from the font AFM. This is a 4-tuple, consisting of a
table of header pairs, a table of (character number, width) pairs, a table
of (first, second, kern) triples representing the kerning table and a table
of (character name, width) pairs.  The last table is useful for characters which
are identified with a custom encoding and which might not be assigned a number
in the standard encoding. *)
val afm_data :
  Pdftext.standard_font ->
    (string, string) Hashtbl.t * (int, int) Hashtbl.t * (int * int, int) Hashtbl.t * (string, int) Hashtbl.t

(** Return a suitable StemV value for a standard font. *)
val stemv_of_standard_font : Pdftext.standard_font -> int

(** Return a suitable flags value for a standard font. *)
val flags_of_standard_font : Pdftext.standard_font -> int
