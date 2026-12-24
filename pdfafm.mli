(** Parse Adobe Font Metrics files *)

(** Return the header lines (header item, contents), character metrics
(character, width) and kerning pairs (char1, char2, kern), and (charname,
width) pairs from an AFM file. May raise [Failure]. *)
val read :
  Pdfio.input ->
  (string * string) list * (int * int) list * (int * int * int) list * (string * int) list

(** Return all the kerning pairs (charname1, charname2, kern) from an AFM file,
including those for characters which have no number in the standard encoding,
and so are not returned by [read]. May raise [Failure]. *)
val read_kerns : Pdfio.input -> (string * string * int) list
