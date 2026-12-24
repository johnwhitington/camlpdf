(* The 14 Standard PDF Fonts (Widths and Kerns). *)
open Pdfutil

let input_of_afm afm =
  Pdfio.input_of_string (Pdfio.string_of_bytes (Pdfcodec.decode_flate (Pdfio.bytes_of_string afm)))

let read_afm afm =
  let headers, ws, ks, ws' = Pdfafm.read (input_of_afm afm) in
    hashtable_of_dictionary headers,
    hashtable_of_dictionary ws,
    hashtable_of_dictionary (map (fun (c, c', k) -> (c, c'), k) ks),
    hashtable_of_dictionary ws'

(* Kerns by glyph name, written as in our encoding tables, with a slash. *)
let read_kerns afm =
  hashtable_of_dictionary
    (map (fun (n, n', k) -> ("/" ^ n, "/" ^ n'), k) (Pdfafm.read_kerns (input_of_afm afm)))

let afms =
  [Pdftext.TimesRoman, Pdfafmdata.times_roman_afm;
   Pdftext.TimesBold, Pdfafmdata.times_bold_afm;
   Pdftext.TimesItalic, Pdfafmdata.times_italic_afm;
   Pdftext.TimesBoldItalic, Pdfafmdata.times_bold_italic_afm;
   Pdftext.Helvetica, Pdfafmdata.helvetica_afm;
   Pdftext.HelveticaBold, Pdfafmdata.helvetica_bold_afm;
   Pdftext.HelveticaOblique, Pdfafmdata.helvetica_oblique_afm;
   Pdftext.HelveticaBoldOblique, Pdfafmdata.helvetica_bold_oblique_afm;
   Pdftext.Courier, Pdfafmdata.courier_afm;
   Pdftext.CourierBold, Pdfafmdata.courier_bold_afm;
   Pdftext.CourierOblique, Pdfafmdata.courier_oblique_afm;
   Pdftext.CourierBoldOblique, Pdfafmdata.courier_bold_oblique_afm;
   Pdftext.Symbol, Pdfafmdata.symbol_afm;
   Pdftext.ZapfDingbats, Pdfafmdata.zapf_dingbats_afm]

(* Main functions *)
let tables =
  map (fun (f, afm) -> (f, memoize (fun () -> read_afm (afm ())))) afms

let kern_tables =
  map (fun (f, afm) -> (f, memoize (fun () -> read_kerns (afm ())))) afms

(* The height of a capital H divided by 2. Allows the text to be placed
vertically aligned with its middle rather than baseline *)
let baseline_adjustment = function
  | Pdftext.TimesRoman -> 662 / 2
  | Pdftext.TimesBold -> 676 / 2
  | Pdftext.TimesItalic -> 653 / 2
  | Pdftext.TimesBoldItalic -> 669 / 2
  | Pdftext.Helvetica -> 718 / 2
  | Pdftext.HelveticaBold -> 718 / 2
  | Pdftext.HelveticaOblique -> 718 / 2
  | Pdftext.HelveticaBoldOblique -> 718 / 2
  | Pdftext.Courier -> 562 / 2
  | Pdftext.CourierBold -> 562 / 2
  | Pdftext.CourierOblique -> 562 / 2
  | Pdftext.CourierBoldOblique -> 562 / 2
  | Pdftext.Symbol -> 673 / 2 (* Based on left paren, not H, since no CapHeight in afm file. *)
  | Pdftext.ZapfDingbats -> 705 / 2 (* Based on majority of characters, not H, since no CapHeight in afm file, *)

(* The kern between two glyphs, given their names. *)
let glyph_kern f n n' =
  match tryfind (lookup_failnull f kern_tables ()) (n, n') with Some k -> k | None -> 0

(* The kern between two character codes in the given encoding. We go via glyph
names, since the character codes in the AFM file are for the standard encoding,
and many glyphs have none. Partially apply to the font and encoding when kerning
more than one pair. *)
let kern encoding f =
  let kerns = lookup_failnull f kern_tables () in
    if Hashtbl.length kerns = 0 then (fun _ _ -> 0) else
      let encoding =
        match encoding with Pdftext.ImplicitInFontFile -> Pdftext.StandardEncoding | e -> e
      in
      let names = Pdftext.table_of_encoding encoding in
        fun c c' ->
          match tryfind names c, tryfind names c' with
          | Some n, Some n' -> begin match tryfind kerns (n, n') with Some k -> k | None -> 0 end
          | _ -> 0

(* Take character code --> character name --> width *)
let find_width widths charname_to_width encoding encoding_table h =
  match encoding with
  | Pdftext.ImplicitInFontFile ->
      begin match tryfind widths h with Some x -> x | None -> 0 end
  | _ ->
      let charname =
        match tryfind encoding_table h with
          Some x -> x
        | None -> "/space" (* Really, a failure *)
      in
      match tryfind charname_to_width (implode (List.tl (explode charname))) with
        Some x -> x
      | None -> 0 (* Really, a failure *)

let rec width widths charname_to_width encoding encoding_table kern = function
  | [] -> 0
  | [h] -> find_width widths charname_to_width encoding encoding_table h
  | h::h'::t ->
      find_width widths charname_to_width encoding encoding_table h +
      kern h h' +
      width widths charname_to_width encoding encoding_table kern (h'::t)

(* The main function. Give a font and the text string. *)
let textwidth dokern encoding f s =
  let _, widths, _, charname_to_width = lookup_failnull f tables () in
  let encoding_table = Pdftext.table_of_encoding encoding in
  let kern = if dokern then kern encoding f else (fun _ _ -> 0) in
    width widths charname_to_width encoding encoding_table kern (map int_of_char (explode s))

(* Fast text width calculation for single codepoint. *)
let charwidth encoding encoding_table f c =
  let _, widths, _, charname_to_width = lookup_failnull f tables () in
    find_width widths charname_to_width encoding encoding_table c

(* Return the AFM table data itself *)
let afm_data f =
  lookup_failnull f tables ()

(* StemV *)
let stemv_of_standard_font = function
    Pdftext.TimesRoman -> 116
  | Pdftext.TimesBold -> 122
  | Pdftext.TimesItalic -> 105
  | Pdftext.TimesBoldItalic -> 108
  | Pdftext.Helvetica -> 114
  | Pdftext.HelveticaBold -> 123
  | Pdftext.HelveticaOblique -> 127
  | Pdftext.HelveticaBoldOblique -> 136
  | Pdftext.Courier -> 88
  | Pdftext.CourierBold -> 93
  | Pdftext.CourierOblique -> 100
  | Pdftext.CourierBoldOblique -> 104
  | Pdftext.Symbol -> 0
  | Pdftext.ZapfDingbats -> 125

(* Flags *)
let flags_of_standard_font = function
    Pdftext.Symbol -> 65541
  | Pdftext.ZapfDingbats -> 4
  | Pdftext.Courier
  | Pdftext.CourierBold
  | Pdftext.CourierOblique
  | Pdftext.CourierBoldOblique -> 33
  | _ -> 32
