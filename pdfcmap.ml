open Pdfutil
open Pdfio

(* This module reads two kinds of CMap: ToUnicode CMaps, which map character
codes to unicode, and encoding CMaps, which map character codes to CIDs. *)

(* ToUnicode CMaps.

The CMap is first copied with all whitespace removed, and then read by
position in that string. The sections are the parts between "beginbfchar" and
"endbfchar", and between "beginbfrange" and "endbfrange". In each, there are
character codes, as hex strings of one to four bytes, and the values they map
to, as hex strings too. *)
let strip_whitespace data =
  let b = Buffer.create (bytes_size data) in
    for i = 0 to bytes_size data - 1 do
      let c = Char.unsafe_chr (bget_unsafe data i) in
        if not (Pdf.is_whitespace c) then Buffer.add_char b c
    done;
    Buffer.contents b

(* These are top-level functions rather than local closures, so that they
allocate nothing: they are used at every position of the CMap. *)

(* Whether [word] is at position [i] of [s], comparing from its [k]th
character. *)
let rec is_at_from s i word k =
  k = String.length word ||
  (String.unsafe_get s (i + k) = String.unsafe_get word k && is_at_from s i word (k + 1))

(* Whether [word] is at position [i] of [s]. *)
let is_at s i word =
  i + String.length word <= String.length s && is_at_from s i word 0

(* The position of the first [word] at or after [i] in [s], or the length of
[s] if there is none. *)
let rec find s i word =
  if i >= String.length s then String.length s
  else if is_at s i word then i
  else find s (i + 1) word

(* The position of the first character [c] at or after [i] and before [e] in
[s], or [e] if there is none. *)
let rec find_char s i e c =
  if i >= e || String.unsafe_get s i = c then i else find_char s (i + 1) e c

type kind = BfChar | BfRange

(* The sections, in order, as their kinds and the positions of their first
character and of the character after their last. A section which is not ended
runs to the end of the string. *)
let get_sections s =
  let n = String.length s in
  let sections = ref [] in
  let i = ref 0 in
    while !i < n do
      let section kind start finish =
        let e = find s start finish in
          sections := (kind, start, e)::!sections;
          i := if e = n then n else e + String.length finish
      in
        if is_at s !i "beginbfchar" then section BfChar (!i + 11) "endbfchar"
        else if is_at s !i "beginbfrange" then section BfRange (!i + 12) "endbfrange"
        else incr i
    done;
    rev !sections

let hexval c =
  match c with
  | '0'..'9' -> Char.code c - 48
  | 'a'..'f' -> Char.code c - 87
  | 'A'..'F' -> Char.code c - 55
  | _ -> -1

(* Read a character code at position [p], before [e], giving it and the
position after it. A code is from one to four bytes long, so from one to eight
hex digits. Raises [Not_found] at the end of the section. *)
let read_number s p e =
  if p >= e then raise Not_found else
    if String.unsafe_get s p <> '<' then raise (Pdf.PDFError "Unknown number in /ToUnicode") else
      let q = find_char s (p + 1) e '>' in
      let len = q - p - 1 in
        if q = e || len < 1 || len > 8 then raise (Pdf.PDFError "Unknown number in /ToUnicode") else
          int_of_string ("0x" ^ String.sub s (p + 1) len), q + 1

(* Read the bytes of the UTF-16BE unicode sequence at position [p], before [e],
as a string, giving it and the position after it. A sequence not ended runs to
the end of the section. *)
let fail () =
  raise (Pdf.PDFError "Bad unicode value")

let read_unicode s p e =
  if p >= e || String.unsafe_get s p <> '<' then fail () else
    let q = find_char s (p + 1) e '>' in
    let len = q - p - 1 in
      for k = p + 1 to q - 1 do
        if hexval (String.unsafe_get s k) < 0 then fail ()
      done;
      if len = 0 || len mod 2 <> 0 then fail () else
        let b = Bytes.create (len / 2) in
          for k = 0 to len / 2 - 1 do
            Bytes.unsafe_set b k
              (Char.unsafe_chr
                 (hexval (String.unsafe_get s (p + 1 + 2 * k)) * 16 +
                  hexval (String.unsafe_get s (p + 2 + 2 * k))))
          done;
          Bytes.unsafe_to_string b, if q = e then e else q + 1

(* Codes are at most four bytes long, so a range may be very large. Larger
ranges than this are ignored, so that a malformed CMap cannot make a huge
table. Codes of up to two bytes cannot make a larger one. *)
let max_range = 65536

(* The value for the code [d] places after the start of a range whose first
value is [code]. *)
let increment_final code =
    (* Some malformed but common PDFs (e.g Tesseract glyph-less OCR fonts) use a
    ToUnicode CMap like this:

      1 beginbfrange
      <0000> <FFFF> <0000>
      endbfrange

    In this event, the ISO 32000-1 9.10.3 stricture on not incrementing the last
    byte past 255 causes conformant but "Wrong" results to be returned. So we in
    fact add 'd' to the whole destination with carry. *)
    (fun d ->
       let b = Bytes.of_string code in
       let carry = ref d in
       let i = ref (Bytes.length b - 1) in
         while !carry > 0 && !i >= 0 do
           let v = Char.code (Bytes.get b !i) + !carry in
             Bytes.set b !i (Char.chr (v land 0xFF));
             carry := v lsr 8;
             decr i
         done;
         Bytes.to_string b)

(* Add the pairs of a section to [results], which is in reverse order. The end
of the section, found when a code is to be read, ends it. *)
let pairs_of_section s results (kind, start, e) =
  let p = ref start in
    try
      match kind with
      | BfChar ->
          while true do
            let number, p' = read_number s !p e in
            let str, p' = read_unicode s p' e in
              p := p';
              results =| (number, str)
          done
      | BfRange ->
          while true do
            let src1, p' = read_number s !p e in
            let src2, p' = read_number s p' e in
              if src1 > src2 then raise (Pdf.PDFError "Bad CMap src1 > src2") else
              let next = if p' < e then Some (String.unsafe_get s p') else None in
              if src2 - src1 >= max_range then
                begin
                  Pdfe.log "CMap range too large: ignoring\n";
                  match next with
                  | Some '<' -> p := snd (read_unicode s p' e)
                  | Some '[' ->
                      let q = find_char s (p' + 1) e ']' in
                        p := if q = e then e else q + 1
                  | _ -> raise (Pdf.PDFError "Bad BfRange")
                end
              else
                match next with
                | Some '<' ->
                    let code, p' = read_unicode s p' e in
                    let value = increment_final code in
                      for d = 0 to src2 - src1 do results =| (src1 + d, value d) done;
                      p := p'
                | Some '[' ->
                    (* It's several. They are given in descending order of code,
                    as they always have been, which matters if a code is given
                    more than once. *)
                    let p' = ref (p' + 1) in
                    let values =
                      Array.init (src2 - src1 + 1)
                        (fun _ -> let v, p'' = read_unicode s !p' e in p' := p''; v)
                    in
                      for d = src2 - src1 downto 0 do results =| (src1 + d, values.(d)) done;
                      (* Skip the closing bracket *)
                      p := if !p' < e then !p' + 1 else e
                | _ -> raise (Pdf.PDFError "Bad BfRange")
          done
    with
      Not_found -> ()

(* An identity CMap maps each two-byte code to itself. As a ToUnicode CMap,
which is malformed but seen, the value is the code as UTF-16BE, as from a CMap
stream. The list does not change, so is made only once. *)
let identity_map_tounicode =
  lazy
    (map
       (fun charcode ->
          let b = Bytes.create 2 in
            Bytes.set_uint16_be b 0 charcode;
            (charcode, Bytes.to_string b))
       (ilist 0 65535))

let rec parse_tounicode pdf cmap =
  let cmap = Pdf.direct pdf cmap in
  match cmap with
  | Pdf.Stream {contents = (_, Pdf.Got _)} ->
      Pdfcodec.decode_pdfstream pdf cmap;
      begin match cmap with
      | Pdf.Stream {contents = (_, Pdf.Got data)} ->
          begin try
            let s = strip_whitespace data in
            let results = ref [] in
              iter (pairs_of_section s results) (get_sections s);
              rev !results
          with
            e ->
              Pdfe.log (Printf.sprintf "CMap Parse Error : %s\n" (Printexc.to_string e));
              raise e
          end
      | _ -> assert false
      end
  | Pdf.Stream {contents = (_, Pdf.ToGet _)} ->
      Pdf.getstream cmap;
      parse_tounicode pdf cmap
  | Pdf.Name ("/Identity-H" | "/Identity-V") -> Lazy.force identity_map_tounicode
  | e -> raise (Pdf.PDFError (Printf.sprintf "Unknown CMap %s" (Pdfwrite.string_of_pdf e)))

(* Encoding CMaps.

These give the codespace ranges, which say how long each code is, and the
mapping from codes to CIDs. A CMap may use another, by "usecmap" or /UseCMap,
whose ranges and mappings are then included, at lower priority. That other
CMap may be one of the predefined CMaps of ISO 32000, in Pdfpredefinedcmaps.

Codespace ranges are pairs of byte strings of equal length. Code-to-CID
mappings are a list, in priority order, of arrays of ranges (code length in
bytes, low code, high code, first CID), sorted for binary search. An empty list
means the identity mapping. A notdef range, which maps all its codes to the one
CID c, is stored with first CID -c - 1, in tables of lower priority than all
ordinary ones. *)
type encoding =
  {codespace : (string * string) list;
   cidmap : (int * int * int * int) array list;
   wmode : int}

(* The tokens of a CMap: hex strings, integers and names or keywords. Anything
else is skipped. *)
type token = Hex of string | Int of int | Word of string

(* The bytes of the hex string from [i] to before [j], ignoring anything not a
hex digit. An odd final digit is followed by an implicit 0. *)
let hex_bytes s i j =
  let count = ref 0 in
    for k = i to j - 1 do if hexval (String.unsafe_get s k) >= 0 then incr count done;
    let b = Bytes.make ((!count + 1) / 2) '\000' in
    let n = ref 0 in
      for k = i to j - 1 do
        let v = hexval (String.unsafe_get s k) in
          if v >= 0 then
            begin
              let p = !n / 2 in
                if !n mod 2 = 0
                  then Bytes.unsafe_set b p (Char.unsafe_chr (v * 16))
                  else Bytes.unsafe_set b p (Char.unsafe_chr (Char.code (Bytes.unsafe_get b p) + v));
                incr n
            end
      done;
      Bytes.unsafe_to_string b

let is_whitespace_or_delimiter c = Pdf.is_whitespace c || Pdf.is_delimiter c

(* The position of the first whitespace or delimiter at or after [i], or the
end. *)
let rec end_of_word s n i =
  if i >= n || is_whitespace_or_delimiter (String.unsafe_get s i) then i else end_of_word s n (i + 1)

let lex_encoding_cmap s =
  let n = String.length s in
  let toks = ref [] in
  let i = ref 0 in
    while !i < n do
      match String.unsafe_get s !i with
      | '<' when !i + 1 < n && String.unsafe_get s (!i + 1) = '<' -> i := !i + 2
      | '<' ->
          let j = match String.index_from_opt s !i '>' with Some j -> j | None -> n in
            toks := Hex (hex_bytes s (!i + 1) j)::!toks;
            i := j + 1
      | '%' ->
          while !i < n && String.unsafe_get s !i <> '\n' && String.unsafe_get s !i <> '\r' do incr i done
      | '/' ->
          (* A name: keep the slash, so we can find "/Name usecmap". *)
          let j = end_of_word s n (!i + 1) in
            toks := Word (String.sub s !i (j - !i))::!toks;
            i := j
      | c when is_whitespace_or_delimiter c -> incr i
      | _ ->
          let j = end_of_word s n !i in
          let w = String.sub s !i (j - !i) in
            toks := (match int_of_string_opt w with Some x -> Int x | None -> Word w)::!toks;
            i := j
    done;
    Array.of_list (rev !toks)

(* A code, as a number, from its bytes. *)
let int_of_code s =
  let r = ref 0 in
    for k = 0 to String.length s - 1 do r := !r * 256 + Char.code (String.unsafe_get s k) done;
    !r

(* Ranges are ordered by code length, then low code. The comparison is on
integers, rather than pairs, so it allocates nothing. *)
let compare_ranges (n, lo, _, _) (n', lo', _, _) =
  if (n : int) < n' then -1 else if n > n' then 1 else compare (lo : int) lo'

let sorted_cidmap l =
  let a = Array.of_list l in
    Array.sort compare_ranges a;
    a

(* Parse the text of an encoding CMap, giving its own codespace ranges,
code-to-CID ranges and notdef ranges, and the name of any CMap it uses, from
"/Name usecmap". Within a section, entries are read while they have the right
form; anything else is read as if outside a section. *)
let parse_encoding_text data =
  let t = lex_encoding_cmap data in
  let n = Array.length t in
  let codespace = ref [] and cidmap = ref [] and notdefmap = ref [] and usecmap = ref None in
  let rec scan i =
    if i < n then
      match t.(i) with
      | Word "begincodespacerange" -> codespace_entries (i + 1)
      | Word "begincidrange" -> cidrange_entries (i + 1)
      | Word "begincidchar" -> cidchar_entries (i + 1)
      | Word "beginnotdefrange" -> notdefrange_entries (i + 1)
      | Word "beginnotdefchar" -> notdefchar_entries (i + 1)
      | Word name when i + 1 < n && (match t.(i + 1) with Word "usecmap" -> true | _ -> false) && String.length name > 1 && name.[0] = '/' ->
          usecmap := Some (String.sub name 1 (String.length name - 1));
          scan (i + 2)
      | _ -> scan (i + 1)
  and codespace_entries i =
    match (if i + 1 < n then (t.(i), t.(i + 1)) else (Int 0, Int 0)) with
    | Hex lo, Hex hi when String.length lo = String.length hi && lo <> "" ->
        codespace := (lo, hi)::!codespace; codespace_entries (i + 2)
    | _ -> scan i
  and cidrange_entries i =
    match (if i + 2 < n then (t.(i), t.(i + 1), t.(i + 2)) else (Int 0, Int 0, Int 0)) with
    | Hex lo, Hex hi, Int cid ->
        cidmap := (String.length lo, int_of_code lo, int_of_code hi, cid)::!cidmap; cidrange_entries (i + 3)
    | _ -> scan i
  and cidchar_entries i =
    match (if i + 1 < n then (t.(i), t.(i + 1)) else (Int 0, Int 0)) with
    | Hex c, Int cid ->
        let code = int_of_code c in
          cidmap := (String.length c, code, code, cid)::!cidmap; cidchar_entries (i + 2)
    | _ -> scan i
  and notdefrange_entries i =
    match (if i + 2 < n then (t.(i), t.(i + 1), t.(i + 2)) else (Int 0, Int 0, Int 0)) with
    | Hex lo, Hex hi, Int cid ->
        notdefmap := (String.length lo, int_of_code lo, int_of_code hi, ~-cid - 1)::!notdefmap; notdefrange_entries (i + 3)
    | _ -> scan i
  and notdefchar_entries i =
    match (if i + 1 < n then (t.(i), t.(i + 1)) else (Int 0, Int 0)) with
    | Hex c, Int cid ->
        let code = int_of_code c in
          notdefmap := (String.length c, code, code, ~-cid - 1)::!notdefmap; notdefchar_entries (i + 2)
    | _ -> scan i
  in
    scan 0;
    (rev !codespace, rev !cidmap, rev !notdefmap, !usecmap)

(* With no codespace ranges, codes are two bytes. *)
let two_byte = [("\000\000", "\255\255")]

(* Combine a CMap's own data with that of the CMap it uses, giving codespace
ranges, and the code-to-CID tables in priority order: ordinary mappings before
notdef mappings, the CMap's own before the used CMap's. *)
let table l = if l = [] then [] else [sorted_cidmap l]

let combine (codespace, cidmap, notdefmap) (used_codespace, used_cidmap, used_notdefmap) =
  let codespace = codespace @ used_codespace in
    ((if codespace = [] then two_byte else codespace), table cidmap @ used_cidmap, table notdefmap @ used_notdefmap)

(* A predefined CMap, by name without the leading slash. Parsed once. If there
is no such CMap (e.g Identity-H), it is two-byte with the identity mapping. *)
let predefined_cmaps = Hashtbl.create 16

let rec predefined_parts seen name =
  match Hashtbl.find_opt predefined_cmaps name with
  | Some x -> x
  | None ->
      let r =
        match Pdfpredefinedcmaps.find name with
        | Some data when not (List.mem name seen) ->
            let codespace, cidmap, notdefmap, usecmap = parse_encoding_text data in
            let used =
              match usecmap with
              | Some n -> predefined_parts (name::seen) n
              | None -> ([], [], [])
            in
              combine (codespace, cidmap, notdefmap) used
        | _ -> (two_byte, [], [])
      in
        Hashtbl.replace predefined_cmaps name r;
        r

(* The decoded data of a CMap stream, or the empty string if it cannot be
read. *)
let stream_data pdf cmap =
  try
    Pdf.getstream cmap;
    Pdfcodec.decode_pdfstream pdf cmap;
    match cmap with Pdf.Stream {contents = (_, Pdf.Got b)} -> string_of_bytes b | _ -> ""
  with
    _ -> ""

(* An embedded CMap, with its decoded data. Streams already seen, in a chain of
/UseCMap, are not used again. *)
let rec embedded_parts pdf seen cmap data =
  let codespace, cidmap, notdefmap, usecmap = parse_encoding_text data in
  let used =
    match Pdf.lookup_direct pdf "/UseCMap" cmap, usecmap with
    | Some (Pdf.Name n), _ when String.length n > 1 -> predefined_parts [] (String.sub n 1 (String.length n - 1))
    | Some (Pdf.Stream _ as s), _ when not (List.memq s seen) -> embedded_parts pdf (s::seen) s (stream_data pdf s)
    | _, Some n -> predefined_parts [] n
    | _ -> ([], [], [])
  in
    combine (codespace, cidmap, notdefmap) used

(* /WMode 0 or /WMode 1 in the data, whichever is first, or 0 if neither. *)
let wmode_word = "/WMode "

let rec extract_wmode_from s i =
  let l = String.length wmode_word in
    if i + l >= String.length s then 0 else
      if is_at s i wmode_word then
        match String.unsafe_get s (i + l) with
        | '0' -> 0
        | '1' -> 1
        | _ -> extract_wmode_from s (i + 1)
      else
        extract_wmode_from s (i + 1)

let extract_wmode s = extract_wmode_from s 0

(* The final form: codespace ranges sorted shortest first, for [code_length],
and the notdef tables after the ordinary ones. *)
let finish (codespace, cidmap, notdefmap) wmode =
  {codespace = List.stable_sort (fun (a, _) (b, _) -> compare (String.length a) (String.length b)) codespace;
   cidmap = cidmap @ notdefmap;
   wmode}

let predefined name =
  finish
    (predefined_parts [] name)
    (match Pdfpredefinedcmaps.find name with
     | Some data -> extract_wmode data
     | None -> if name = "Identity-V" then 1 else 0)

let parse_encoding pdf cmap =
  match Pdf.direct pdf cmap with
  | Pdf.Stream {contents = (dict, _)} as cmap ->
      let data = stream_data pdf cmap in
      let wmode =
        match Pdf.lookup_direct pdf "/WMode" dict with
        | Some (Pdf.Integer w) -> w
        | _ -> extract_wmode data
      in
        finish (embedded_parts pdf [] cmap data) wmode
  | Pdf.Name n when String.length n > 1 -> predefined (String.sub n 1 (String.length n - 1))
  | e -> raise (Pdf.PDFError (Printf.sprintf "Unknown CMap %s" (Pdfwrite.string_of_pdf e)))

(* Whether the code at [pos] in [s] is in the codespace range (lo, hi). *)
let rec in_range s pos lo hi i =
  i >= String.length lo ||
  (String.unsafe_get s (pos + i) >= String.unsafe_get lo i &&
   String.unsafe_get s (pos + i) <= String.unsafe_get hi i &&
   in_range s pos lo hi (i + 1))

let rec full_match s pos remaining = function
  | [] -> None
  | (lo, hi)::t ->
      if String.length lo <= remaining && in_range s pos lo hi 0 then Some (String.length lo)
      else full_match s pos remaining t

let rec first_byte_match s pos = function
  | [] -> None
  | (lo, hi)::t ->
      if s.[pos] >= lo.[0] && s.[pos] <= hi.[0] then Some (String.length lo) else first_byte_match s pos t

(* The length of the code at position [pos] in [s]. A full match against a
codespace range is preferred, shortest first. Failing that, we use the length of
a range whose first byte matches, or the shortest range. *)
let code_length codespace s pos =
  let remaining = String.length s - pos in
    match full_match s pos remaining codespace with
    | Some n -> n
    | None ->
        match first_byte_match s pos codespace with
        | Some n -> min remaining n
        | None -> min remaining (match codespace with (lo, _)::_ -> String.length lo | [] -> 1)

(* Split a string into its codes, each with its bytes. With no codespace
ranges, every code is one byte. *)
let codes_of_string codespace s =
  if codespace = [] then
    List.init (String.length s) (fun k -> (Char.code s.[k], String.make 1 s.[k]))
  else
    let rec split pos =
      if pos >= String.length s then [] else
        let n = code_length codespace s pos in
        let b = String.sub s pos n in
          (int_of_code b, b)::split (pos + n)
    in
      split 0

(* Find the range containing a code of the given length, by binary search. *)
let find_cid_range (a : (int * int * int * int) array) nbytes code =
  let rec search lo hi =
    (* Invariant: the answer, if any, is in a.(lo .. hi - 1). *)
    if lo >= hi then None else
      let mid = (lo + hi) / 2 in
      let (n, l, h, cid) = a.(mid) in
        if nbytes < n || (nbytes = n && code < l) then search lo mid
        else if n = nbytes && code <= h then Some (if cid < 0 then ~-cid - 1 else cid + code - l)
        else search (mid + 1) hi
  in
    search 0 (Array.length a)

(* The CID of a code. With no mapping (identity), the code is the CID. If there
is a mapping, but the code is not in it, the CID is 0 (.notdef). *)
let cid_of_code cidmap code nbytes =
  match cidmap with
  | [] -> code
  | tables ->
      let rec find = function
        | [] -> 0
        | t::ts -> match find_cid_range t nbytes code with Some cid -> cid | None -> find ts
      in
        find tables
