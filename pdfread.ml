(* This module can read PDF files into the format given by the [Pdf] module *)
open Pdfutil
open Pdfio
open Pdfgenlex

let read_debug = ref false
let error_on_malformed = ref false
let debug_always_treat_malformed = ref false

(* Predicate on newline characters (carriage return and linefeed). *)
let is_newline = function
  | '\010' | '\013' -> true
  | _ -> false

let b = Buffer.create 30

let input_line i =
  Buffer.clear b;
  let goteol = ref false
  and finished = ref false in
    while not !finished do
      match i.input_byte () with
      | x when x = Pdfio.no_more -> set finished
      | x ->
         let c = Char.unsafe_chr x in
           if is_newline c then set goteol
           else if !goteol then (rewind i; set finished)
           else Buffer.add_char b c
    done;
    Buffer.contents b

(* Read back until a predicate is fulfilled. *)
let rec read_back_until p i =
  if
    (notpred p)
    (match read_char_back i with Some x -> x | None -> raise End_of_file)
  then read_back_until p i

(* Go back one line. In other words, find the second EOL character group
seeking back in the file, and seek to the character after it. A blank line
after a line with a single EOL character will be treated as being part of that
EOL. *)
let backline i =
  read_back_until is_newline i;
  read_back_until (notpred is_newline) i;
  read_back_until is_newline i;
  nudge i

(* Read the major and minor version numbers *)
let get8chars i =
  let c1 = i.input_char () in
  let c2 = i.input_char () in
  let c3 = i.input_char () in
  let c4 = i.input_char () in
  let c5 = i.input_char () in
  let c6 = i.input_char () in
  let c7 = i.input_char () in
  let c8 = i.input_char () in
    try map unopt [c1; c2; c3; c4; c5; c6; c7; c8] with _ -> []

let rec read_header_inner pos i =
  try
    if pos > 1024 then raise End_of_file else
      i.Pdfio.seek_in pos;
      match get8chars i with
      | '%'::'P'::'D'::'F'::'-'::major::'.'::minor ->
          let minorchars = takewhile isdigit minor in
            if minorchars = []
              then
                raise
                  (Pdf.PDFError (Pdf.input_pdferror i "Malformed PDF header"))
              else
                begin
                  if !read_debug then Pdfe.log (Printf.sprintf "setting offset to %i\n" pos);
                  i.set_offset pos;
                  int_of_string (string_of_char major), int_of_string (implode minorchars)
                end
      | _ ->
          read_header_inner (pos + 1) i
  with
    End_of_file | Failure _ (*"int_of_string"*) -> (2, 0)

let read_header =
  read_header_inner 0

(* Find the EOF marker, and move position to its first character. We allow 1024
bytes from end-of-file for compatibility with Acrobat. *)
let find_eof i =
  let fail () =
    raise (Pdf.PDFError (Pdf.input_pdferror i "Could not find EOF marker"))
  in
    let pos = ref (i.in_channel_length - 4) in
      try
        let notfound = ref true
        in let tries = ref !pos in (* unlike Acrobat, we check whole file *)
          while !notfound do
            pos := !pos - 1;
            i.seek_in !pos;
            if !tries < 0 then fail () else decr tries;
            let a = i.input_byte () in
            let b = i.input_byte () in
            let c = i.input_byte () in
            let d = i.input_byte () in
            let e = i.input_byte () in
              if a = int_of_char '%' && b = int_of_char '%'
              && c = int_of_char 'E' && d = int_of_char 'O'
              && e = int_of_char 'F'
                then clear notfound
          done;
          i.seek_in !pos;
      with
      _ -> fail ()

(* String of lexeme. *)
let string_of_lexeme = function
  | LexNull -> "null"
  | LexBool b -> string_of_bool b
  | LexInt i -> Pdf.format_int i
  | LexReal f -> Pdf.format_real f
  | LexString s -> Pdf.make_pdf_string s
  | LexName s -> s
  | LexLeftSquare -> "["
  | LexRightSquare -> "]"
  | LexLeftDict -> "<<"
  | LexRightDict -> ">>"
  | LexStream _ -> "LexStream"
  | LexEndStream -> "EndStream"
  | LexObj -> "obj"
  | LexEndObj -> "endobj"
  | LexR -> "R"
  | LexComment s -> "\n%" ^ s ^ "\n"
  | StopLexing -> "StopLexing"
  | LexNone -> "LexNone"

let print_lexeme l =
  Printf.printf "%s " (string_of_lexeme l)

(* Predicate on whitespace and delimiters. *)
let is_whitespace_or_delimiter c =
  Pdf.is_whitespace c || Pdf.is_delimiter c

(* Return the list of characters between and including the current position and
before the next character satisfying a given predicate, leaving the position at
the character following the last one returned. Can raise [EndOfInput]. If [eoi]
is true, end of input is considered a delimiter, and the characters up to it are
returned if it is reached. *)
let getuntil eoi f i =
  let rec getuntil_inner r eoi f i =
    match i.input_byte () with
    | x when x = Pdfio.no_more ->
        if eoi then rev r else raise End_of_file
    | x ->
        let chr = char_of_int x in
          if f chr
            then (rewind i; rev r)
            else getuntil_inner (chr::r) eoi f i
  in
    getuntil_inner [] eoi f i

let b = Buffer.create 30

let getuntil_string eoi f i =
  let rec getuntil_inner_string b eoi f i =
    match i.input_byte () with
    | x when x = Pdfio.no_more ->
        if eoi then Buffer.contents b else raise End_of_file
    | x ->
       let chr = char_of_int x in
         if f chr
           then (rewind i; Buffer.contents b)
           else getuntil_inner_string (Buffer.add_char b chr; b) eoi f i
  in
    Buffer.clear b;
    getuntil_inner_string b eoi f i

(* The same, but don't return anything. *)
let rec ignoreuntil eoi f i =
  match i.input_byte () with
  | x when x = Pdfio.no_more -> if eoi then () else raise End_of_file
  | x -> if f (Char.unsafe_chr x) then rewind i else ignoreuntil eoi f i

(* Ignore until the next whitespace *)
let ignoreuntilwhite =
  ignoreuntil true Pdf.is_whitespace

(* Position on the next non-whitespace character. *)
let dropwhite i =
  ignoreuntil true Pdf.is_not_whitespace i

(* The same, but stop at array, dictionary endings etc. *)
let getuntil_white_or_delimiter =
  getuntil true is_whitespace_or_delimiter

let getuntil_white_or_delimiter_string =
  getuntil_string true is_whitespace_or_delimiter

(* Lexing *)

(* Each of the following functions lexes a particular object, leaving the
channel position at the character after the end of the lexeme. Upon entry, the
file position is on the first character of the potential lexeme. *)

(* Lex a bool. *)
let lex_bool i =
  match getuntil_white_or_delimiter_string i with
  | "true" -> LexBool true
  | "false" -> LexBool false
  | _ -> LexNone

(* Lex an int or float, in general. See PDF manual for details of policy. This
handles all the odd forms numbers take in malformed files, deferring to
int_of_string and float_of_string. *)
let lex_number_general i =
  let pos = i.pos_in () in
    try
      match Pdfgenlex.lex_single i with
      | Pdfgenlex.LexInt i -> LexInt i
      | Pdfgenlex.LexReal f -> LexReal f
      | _ -> LexNone
    with
    | Failure x when x = "hd" -> LexNone
    | Pdf.PDFError _ (* can't cope with floats with leading point. *)
    | Failure _ (*"int_of_string"*) ->
        LexReal
          (float_of_string
             (i.seek_in pos; (getuntil_white_or_delimiter_string i)))
          (* [float_of_string] never fails. *)

(* Lex a number quickly, giving exactly what [lex_number_general] would. Only the
common forms are handled here: an optional '-', then digits, then optionally a
'.' and more digits, with at least one digit, followed by whitespace, a
delimiter or the end of input. Anything else (a '+', an exponent, '_', '--',
too many digits and so on) goes to [lex_number_general].

Without a '.', the number is an int. At most [max_int_digits] digits are taken,
so it cannot overflow on any platform. With a '.', the digits make an integer m,
and with k digits after the point the number is m / 10^k. At most
[max_real_digits] digits are taken, so m < 2^53 and k <= 15: m and 10^k are then
exactly representable, and since division is correctly rounded, m /. 10^k is
the double nearest to the decimal, which is what float_of_string gives. *)
let max_int_digits = String.length (string_of_int max_int) - 1

let max_real_digits = min 15 max_int_digits

let pow10 = Array.init 16 (fun k -> float_of_string ("1e" ^ string_of_int k))

let ends_number c =
  c = Pdfio.no_more || is_whitespace_or_delimiter (Char.unsafe_chr c)

let lex_number i =
  let p = i.pos_in () in
  let c = ref (i.input_byte ()) in
  let neg = !c = 45 (* '-' *) in
    if neg then c := i.input_byte ();
    let acc = ref 0 and n = ref 0 in
      while !c >= 48 && !c <= 57 && !n < max_int_digits do
        acc := !acc * 10 + !c - 48; incr n; c := i.input_byte ()
      done;
      if !c <> 46 (* '.' *) then
        if !n > 0 && ends_number !c then
          begin
            i.seek_in (p + (if neg then 1 else 0) + !n);
            LexInt (if neg then ~- !acc else !acc)
          end
        else
          (i.seek_in p; lex_number_general i)
      else
        let intdigits = !n in
          c := i.input_byte ();
          while !c >= 48 && !c <= 57 && !n < max_real_digits do
            acc := !acc * 10 + !c - 48; incr n; c := i.input_byte ()
          done;
          if !n > 0 && intdigits <= max_real_digits && ends_number !c then
            begin
              i.seek_in (p + (if neg then 1 else 0) + !n + 1);
              let f = float_of_int !acc /. Array.unsafe_get pow10 (!n - intdigits) in
                LexReal (if neg then -. f else f)
            end
          else
            (i.seek_in p; lex_number_general i)

(* Names repeat a great deal, so we keep one [Pdf.Name] object for each, whose
   string serves for dictionary keys too, saving memory when many objects are
   held. The lexer reads a name into [namebuf], hashes it with a simple loop,
   and looks it up without making a string unless the name is new. The table is
   open addressing, with the hash of each entry kept beside it. It starts small,
   grows as needed, and is emptied when it holds [intern_max_entries] names. Long
   names are not kept. *)

let intern_max_entries = 2048
let intern_max_length = 128

let namebuf = ref (Bytes.create 64)
let namelen = ref 0

let name_add c =
  if !namelen = Bytes.length !namebuf then
    begin
      let b' = Bytes.create (Bytes.length !namebuf * 2) in
        Bytes.blit !namebuf 0 b' 0 !namelen;
        namebuf := b'
    end;
  Bytes.set !namebuf !namelen c;
  incr namelen

(* FNV-1a with its 32-bit constants, which suit js_of_ocaml too. Only equality
of hashes within one run matters, so overflow is harmless. *)
let hash_bytes b len =
  let h = ref 0x811c9dc5 in
    for k = 0 to len - 1 do
      h := (!h lxor Char.code (Bytes.get b k)) * 0x01000193
    done;
    !h land max_int

let hash_string s =
  let h = ref 0x811c9dc5 in
    for k = 0 to String.length s - 1 do
      h := (!h lxor Char.code (String.get s k)) * 0x01000193
    done;
    !h land max_int

(* Slots hold [Pdf.Null] when empty, otherwise a [Pdf.Name]. *)
let intern_slots = ref (Array.make 256 Pdf.Null)
let intern_hashes = ref (Array.make 256 0)
let intern_count = ref 0

let intern_clear () =
  Array.fill !intern_slots 0 (Array.length !intern_slots) Pdf.Null;
  intern_count := 0

(* The first empty slot from [k] on. *)
let rec free_slot slots k =
  match slots.(k) with
  | Pdf.Null -> k
  | _ -> free_slot slots ((k + 1) land (Array.length slots - 1))

let intern_grow () =
  let slots = !intern_slots and hashes = !intern_hashes in
  let size = Array.length slots * 2 in
  let slots' = Array.make size Pdf.Null and hashes' = Array.make size 0 in
    Array.iteri
      (fun k o ->
         match o with
         | Pdf.Null -> ()
         | _ ->
             let k' = free_slot slots' (hashes.(k) land (size - 1)) in
               slots'.(k') <- o;
               hashes'.(k') <- hashes.(k))
      slots;
    intern_slots := slots';
    intern_hashes := hashes'

(* Add a new name, keeping the table at most half full. *)
let intern_add h o =
  if !intern_count >= intern_max_entries then intern_clear ()
  else if 2 * (!intern_count + 1) > Array.length !intern_slots then intern_grow ();
  let slots = !intern_slots in
  let k = free_slot slots (h land (Array.length slots - 1)) in
    slots.(k) <- o;
    (!intern_hashes).(k) <- h;
    incr intern_count

(* These lookups are top-level functions rather than local closures, so that
they allocate nothing. *)
let rec bytes_equal_string_from b len s k =
  k = len || (Bytes.get b k = String.get s k && bytes_equal_string_from b len s (k + 1))

let bytes_equal_string b len s =
  String.length s = len && bytes_equal_string_from b len s 0

let rec find_namebuf slots hashes b len h k =
  match slots.(k) with
  | Pdf.Name s as o when hashes.(k) = h && bytes_equal_string b len s -> o
  | Pdf.Null ->
      let o = Pdf.Name (Bytes.sub_string b 0 len) in
        intern_add h o;
        o
  | _ -> find_namebuf slots hashes b len h ((k + 1) land (Array.length slots - 1))

(* The name object for the name in [namebuf]. *)
let intern_namebuf () =
  let b = !namebuf and len = !namelen in
    if len > intern_max_length then Pdf.Name (Bytes.sub_string b 0 len) else
      let h = hash_bytes b len in
      let slots = !intern_slots in
        find_namebuf slots !intern_hashes b len h (h land (Array.length slots - 1))

let rec find_name slots hashes n h k =
  match slots.(k) with
  | Pdf.Name s as o when s == n || (hashes.(k) = h && String.equal s n) -> o
  | Pdf.Null ->
      let o = Pdf.Name n in
        intern_add h o;
        o
  | _ -> find_name slots hashes n h ((k + 1) land (Array.length slots - 1))

(* The name object for a name string. When the string came from the table, as
names from [lex_name] do, it is found by physical equality. *)
let intern_name_object n =
  if String.length n > intern_max_length then Pdf.Name n else
    let h = hash_string n in
    let slots = !intern_slots in
      find_name slots !intern_hashes n h (h land (Array.length slots - 1))

(* Lex a name. *)
let lex_name i =
  namelen := 0;
  nudge i;
  name_add '/';
  let fini = ref false in
    while not !fini do
      match i.input_byte () with
      | x when x = Pdfio.no_more -> set fini
      | x ->
          let c = Char.unsafe_chr x in
            if is_whitespace_or_delimiter c then
              begin rewind i; set fini end
            else if c = '#' then
              begin
                (* Decode #xx. If not followed by two hex digits, the file is
                   malformed: keep the '#' literally and carry on. *)
                let hexval x =
                  if x >= 48 && x <= 57 then x - 48 else
                  if x >= 65 && x <= 70 then x - 55 else
                  if x >= 97 && x <= 102 then x - 87 else -1
                in
                let pos = i.pos_in () in
                let a = i.input_byte () in
                let a2 = if a = Pdfio.no_more then Pdfio.no_more else i.input_byte () in
                let h = if a = Pdfio.no_more then -1 else hexval a in
                let l = if a2 = Pdfio.no_more then -1 else hexval a2 in
                  if h >= 0 && l >= 0 then
                    name_add (Char.unsafe_chr (h * 16 + l))
                  else
                    begin
                      i.seek_in pos;
                      name_add '#'
                    end
              end
            else name_add c
    done;
    match intern_namebuf () with
    | Pdf.Name s -> LexName s
    | _ -> assert false

(* Lex a comment. We throw away everything from here until a new line. In the
case of a CRLF, only the CR is consumed, but the LF will be consumed before the
next token is read anyway, so this is fine. *)
let lex_comment i =
  ignoreuntil false is_newline i;
  LexComment ""

(* Lex a string. A string is between parenthesis. Unbalanced parenthesis in the
string must be escaped, but balanced ones need not be. We convert escaped
characters to the characters themselves. A newline sequence following a
backslash represents a newline. The string is returned without its enclosing
parameters. *)

(* PDF strings can contain characters as a backslash followed by up to three
octal characters. If there are fewer than three, the next character in the file
cannot be a digit (The format is ambiguous as to whether this means an octal
digit --- we play safe and allow non-octal digits). This replaces these
sequences of characters by a single character as used by OCaml in its native
strings.

Beware malformed strings. For instance, Reader accepts ((\\(ISA)) *)

(* Build a character from a list of octal digits. *)
let mkchar l =
  try
    char_of_int (int_of_string ("0o" ^ implode l))
  with
    _ -> raise (Pdf.PDFError ("mkchar"))

let str = Buffer.create 16

(* Main function. *)
let lex_string i =
  try
    Buffer.clear str;
    let paren = ref 1
    in let c = char_of_int (i.input_byte ()) in
    assert (c = '(');
    while !paren > 0 do
      let c = char_of_int (i.input_byte ()) in
      match c with
        | '(' ->
            incr paren; Buffer.add_char str c;
        | ')' ->
            decr paren; if !paren > 0 then Buffer.add_char str c;
        | '\\' ->
            let c' = char_of_int (i.input_byte ()) in
            (match c' with
              | 'n' -> Buffer.add_char str '\n'
              | 'r' -> Buffer.add_char str '\r'
              | 't' -> Buffer.add_char str '\t'
              | 'b' -> Buffer.add_char str '\b'
              | 'f' -> Buffer.add_char str '\012'
              | '\r' ->
                  if char_of_int (i.input_byte ()) <> '\n' then
                    rewind i
              | '\n' -> ()
              | x when x >= '0' && x <= '7' ->
                (* Replace octal character sequences with the real character. *)
                  let o2 = char_of_int (i.input_byte ()) in
                  (match o2 with
                    | y when y >= '0' && y <= '7' ->
                        let o3 = char_of_int (i.input_byte ()) in
                        (match o3 with
                          | z when z >= '0' && z <= '7' ->
                              Buffer.add_char str (mkchar [c'; o2; o3])
                          | _ ->
                              rewind i;
                              Buffer.add_char str (mkchar [c'; o2]))
                    | _ ->
                        rewind i;
                        Buffer.add_char str (mkchar [c']))
              | _ -> (* including ['('], [')'], ['\\'], and all the others *)
                  Buffer.add_char str c' )
        | _ ->
            Buffer.add_char str c
    done;
    LexString (Buffer.contents str)
  with
    | Failure _ (*"unopt"*) ->
        raise (Pdf.PDFError (Pdf.input_pdferror i "lex_string failure"))

(* Lex a hexadecimal string. *)
let hexval = function
  | '0'..'9' as c -> Char.code c - 48
  | 'A'..'F' as c -> Char.code c - 55
  | 'a'..'f' as c -> Char.code c - 87
  | _ -> -1

let lex_hexstring i =
  let mkchar a b =
    let h = hexval a and l = hexval b in
      if h >= 0 && l >= 0 then Char.unsafe_chr (h * 16 + l) else
        (* Malformed: keep the original, permissive, behaviour. *)
        try
          char_of_int (int_of_string ("0x" ^ implode [a; b]))
        with
          _ -> raise (Pdf.PDFError (Pdf.input_pdferror i "Lexing Hexstring"))
  in
    let str = Buffer.create 16 in
      try
        let _ = i.input_byte () (*r skip start marker *)
        in let finished = ref false in
          let addchar = Buffer.add_char str in
            let rec input_next_char () =
              let x = i.input_byte () in
                if x = -1 then raise End_of_file else
                  let c = char_of_int x in
                    if Pdf.is_whitespace c then input_next_char () else c
            in
              while not !finished do
                let c = input_next_char () in
                let c' = input_next_char () in
                  match c, c' with
                  | '>', _ -> rewind i; set finished
                  | a, '>' -> addchar (mkchar a '0'); set finished
                  | a, b -> addchar (mkchar a b)
              done;
              LexString (Buffer.contents str)
       with
         | End_of_file -> LexString (Buffer.contents str)
         | Failure _ (*"unopt"*) ->
             raise (Pdf.PDFError (Pdf.input_pdferror i "lex_hexstring"))

(* Lex a keyword. *)
let lex_keyword i =
  match Pdfgenlex.lex_single i with
  | Pdfgenlex.LexName "obj" -> LexObj
  | Pdfgenlex.LexName "endobj" -> LexEndObj
  | Pdfgenlex.LexName "R" -> LexR
  | Pdfgenlex.LexName "null" -> LexNull
  | Pdfgenlex.LexName "endstream" -> LexEndStream
  | Pdfgenlex.LexName x ->
      (* Some malformed files have endobj run together with the next object number *)
      let len = String.length x in
        if len >= 6 && String.sub x 0 6 = "endobj" then
          begin
            for _ = 1 to len - 6 do rewind i done;
            LexEndObj
          end
        else
          LexNone
  | l ->
      Pdfe.log (Printf.sprintf "failed to lex keyword: %s\n" (Pdfgenlex.string_of_token l));
      LexNone

(* Read some chars from a file. Leaves position as-is, except in the case of
reaching past the end of a file, in which case an exception is raised. *)
let read_chunk n i =
  try
    let orig_pos = i.pos_in () in
      let s = String.init n (fun _ -> unopt (i.input_char ())) in
        i.seek_in orig_pos;
        s
  with
    _ -> raise (Failure "read_chunk")

(* Lex a stream, given its length (previously extracted by parsing the stream
dictionary). If [opt] is [true] the stream is actually read, if [false] a
[ToGet] tuple is created. The channel is positioned on the first character of
the stream keyword. *)
let is_malformed i =
  try
    match read_chunk 9 i with
    | "endstream" -> false
    | _ ->
      match read_chunk 10 i with
      | "\nendstream" | "\rendstream" -> false
      | _ ->
         match read_chunk 11 i with
         | "\r\nendstream" -> false
         | x -> true
  with
    _ -> true (* Beyond end of file - so, read_chunk would have failed... *)

let skip_stream_beginning i =
  ignoreuntilwhite i; (* consume the 'stream' keyword *)
  (* Ignore any white other than CR or LF. For malformed files which don't have
   * CR or LF immediately following stream keyword. *)
  ignoreuntil
    true (function ' ' | '\000' | '\012' | '\009' -> false | _ -> true) i;
  (* Skip either CRLF or LF. (See PDF specification for why). *)
  match char_of_int (i.input_byte ()) with
  | '\013' ->
      begin match char_of_int (i.input_byte ()) with
      | '\010' -> () (* It was CRLF *)
      | _ -> rewind i (* No padding, happens to be CR *)
      end
  | '\010' -> () (* Just LF *)
  | _ -> rewind i (* No padding. *)

(* Return position of first character for endstream sequence, or end of file if
none exists, and move to that position. The sequence is "endstream" preceded by
CRLF, LF, CR or nothing. Each form ends with "endstream", so we look for that,
testing the rest of the word only at an 'e', and then take in any line ending
just before it (but not before the starting position). The end of file is
detected by a failed read rather than by comparing the position with
[in_channel_length], since positions are shifted when the PDF header is preceded
by other bytes (see [set_offset]). *)
let find_endstream i =
  let rec matches_rest n =
    n = 9 || (i.input_byte () = int_of_char "endstream".[n] && matches_rest (n + 1))
  in
  (* prev2 and prev1 are the two bytes before position p, or no_more if
  before the start. *)
  let rec search prev2 prev1 =
    let p = i.pos_in () in
      match i.input_byte () with
      | b when b = Pdfio.no_more -> i.seek_in p; p
      | 101 (* 'e' *) when matches_rest 1 ->
          let r =
            if prev2 = 13 && prev1 = 10 then p - 2
            else if prev1 = 10 || prev1 = 13 then p - 1
            else p
          in
            i.seek_in r;
            r
      | 101 -> i.seek_in (p + 1); search prev1 101
      | b -> search prev1 b
  in
    search Pdfio.no_more Pdfio.no_more

let lex_malformed_stream_data i =
  try
    skip_stream_beginning i;
    let curr = i.pos_in () in
      let pos = find_endstream i in (* returns first char of endstream *)
        i.seek_in curr;
        let arr = mkbytes (pos - curr) in
          setinit i arr 0 (bytes_size arr);
          LexStream (Pdf.Got arr)
  with
    e ->
      raise
        (Pdf.PDFError ("Bad read malformed stream  - " ^ Printexc.to_string e))

let lex_stream_data i l opt =
  let original_pos = i.pos_in () in
    try
      skip_stream_beginning i;
      let pos = i.pos_in () in
      if opt then
        let arr = mkbytes l in
          if l > 0 then
            setinit i arr 0 l;
          i.seek_in (pos + l);
          if is_malformed i
            then (i.seek_in original_pos; lex_malformed_stream_data i)
            else (i.seek_in (pos + l); LexStream (Pdf.Got arr))
      else
        begin
          i.seek_in (pos + l);
          if is_malformed i
            then (i.seek_in original_pos; lex_malformed_stream_data i)
            else (i.seek_in (pos + l); LexStream (Pdf.ToGet (Pdf.toget i pos l)))
        end
    with
      _ -> raise (Pdf.PDFError (Pdf.input_pdferror i "lex_stream_data"))

(* Lex a stream. This involves parsing the stream dictionary to get the
length. [i] is at the start of the stream data, suitable for input to
[lex_stream_data]. We extract the dictionary by going through
[previous_lexemes], the reverse-order list of the lexemes already read. *)
let lex_stream i p previous_lexemes lexobj opt =
  let fail () =
    raise (Pdf.PDFError (Pdf.input_pdferror i "Failure lexing stream dict"))
  in
    let dictlexemes =
      takewhile_reverse (function LexObj -> false | _ -> true) previous_lexemes
    in
      match p dictlexemes with
      | _, Pdf.Dictionary a ->
        let pos = i.pos_in () in
        let rec findlength = function
          | Pdf.Integer l -> Some l
          | Pdf.Indirect k -> findlength (snd (p (lexobj k)))
          | _ -> None
        in
          begin match lookup "/Length" a with
            | None -> lex_malformed_stream_data i
            | Some v ->
               try
                 match findlength v with
                 | None -> lex_malformed_stream_data i
                 | Some l -> lex_stream_data i l opt
               with
                 _ ->
                   (* When reading malformed files, /Length could be indirect,
                   and therefore not available. Treat as if it were available,
                   but incorrect. *)
                   i.seek_in pos;
                   lex_malformed_stream_data i
          end
      | _ -> fail ()

(* Lex [word] exactly, followed by whitespace, a delimiter or end of input,
giving [lexeme] and leaving the position just after it. Anything else seeks
back to where it started and goes to [fallback], so the result is always what
[fallback] would have given. A fast path for common keywords, which avoids the
allocation and double scan of the general lexer. *)
let lex_fixed i word lexeme fallback =
  let p = i.pos_in () in
  let l = String.length word in
  let k = ref 0 in
    while !k < l && i.input_byte () = Char.code word.[!k] do incr k done;
    if !k = l &&
       (let c = i.input_byte () in
          c = Pdfio.no_more || is_whitespace_or_delimiter (Char.chr c))
    then (i.seek_in (p + l); lexeme)
    else (i.seek_in p; fallback i)

(* Find the next lexeme in the channel and return it. The latest-first lexeme
list [previous_lexemes] contains all things thus-far lexed. [dictlevel] is a
number representing the dictionary and/or array nesting level. If [endonstream]
is true, lexing ends upon encountering a [LexStream] lexeme. *)
let lex_next dictlevel arraylevel endonstream i previous_lexemes p opt lexobj =
  try
    dropwhite i;
    let raw = i.input_byte () in
      if raw = Pdfio.no_more then StopLexing else
    let chr1 = Char.unsafe_chr raw in
      rewind i;
      match chr1 with
      | '%' -> lex_comment i
      | 't' -> lex_fixed i "true" (LexBool true) lex_bool
      | 'f' -> lex_fixed i "false" (LexBool false) lex_bool
      | '/' -> lex_name i
      | '0'..'9' | '-' | '+' | '.' -> lex_number i
      | '[' -> nudge i; incr arraylevel; LexLeftSquare
      | ']' -> nudge i; decr arraylevel; LexRightSquare
      | '(' -> lex_string i
      | '<' ->
        let _ = char_of_int (i.input_byte ()) in
          let chr2 = char_of_int (i.input_byte ()) in
            rewind i; rewind i;
            begin match chr2 with
            | '<' -> nudge i; nudge i; incr dictlevel; LexLeftDict
            | _ -> lex_hexstring i
            end 
      | '>' ->
        let _ = i.input_byte () in
          let chr2 = char_of_int (i.input_byte ()) in
            rewind i; rewind i;
            begin match chr2 with
            | '>' -> nudge i; nudge i; decr dictlevel; LexRightDict
            | c -> LexNone
            end
      | 'R' -> nudge i; LexR
      | 's' ->
          (* Disambiguate "startxref" and "stream" on the third character. *)
          let _ = i.input_byte () in
            let _ = i.input_byte () in
              let chr3 = char_of_int (i.input_byte ()) in
                rewind i; rewind i; rewind i;
                begin match chr3 with
                | 'a' -> StopLexing (* startxref *)
                | _ -> (* stream *)
                   if endonstream
                     then StopLexing
                     else lex_stream i p previous_lexemes lexobj opt
                end
      | 'n' -> lex_fixed i "null" LexNull lex_keyword
      | 'o' -> lex_fixed i "obj" LexObj lex_keyword
      | 'e' ->
          lex_fixed i "endobj" LexEndObj
            (fun i -> lex_fixed i "endstream" LexEndStream lex_keyword)
      | x when x >= 'a' && x <= 'z' -> lex_keyword i
      | 'I' -> StopLexing (* We've hit an ID marker in an inline image *)
      | c -> (*Pdfe.log (Printf.sprintf "lexnone with character %C\n" c);*) LexNone
  with
    e ->
      Pdfe.log (Printf.sprintf "Recovering from Lex error: %s\n" (Printexc.to_string e));
      StopLexing

(* Lex just a dictionary, consuming only the tokens to the end of it. This is
used in the [PDFPages] module to read dictionaries in graphics streams. *)
let lex_dictionary minus_one i =
  let rec lex_dictionary_getlexemes i lexemes dictlevel arraylevel =
    let lex_dictionary_next i dictlevel arraylevel =
      let dummyparse = fun _ -> 0, Pdf.Null
      in let dummylexobj = fun _ -> [] in
        (*Printf.eprintf "lex_dictionary_next: dictlevel = %i\n" !dictlevel;*)
        let r =
        lex_next dictlevel arraylevel false i [] dummyparse false dummylexobj
        in
          (*Printf.eprintf "Read lexeme %S\n" (string_of_lexeme r);
          Printf.eprintf "after lex_dictionary_next: dictlevel = %i\n" !dictlevel;*)
          r
    in
      match lex_dictionary_next i dictlevel arraylevel with
      | LexRightDict when !dictlevel = (if minus_one then -1 else 0) && !arraylevel = 0 ->
          rev (LexRightDict::lexemes)
      | StopLexing ->
          rev lexemes
      | LexNone ->
          raise
            (Pdf.PDFError (Pdf.input_pdferror i "Could not read dictionary"))
      | a ->
          lex_dictionary_getlexemes i (a::lexemes) dictlevel arraylevel
  in
    lex_dictionary_getlexemes i [] (ref 0) (ref 0)
 
(* Calculate a list of lexemes from input [i], using parser [p] to lex
streams. Can raise [PDFError]. *)
let lex_object_at oneonly i opt p lexobj =
  let dictlevel = ref 0
  in let arraylevel = ref 0 in
  let rec lex_object_at i lexemes =
    let lexeme = lex_next dictlevel arraylevel false i lexemes p opt lexobj in
      match lexeme with
      | LexEndObj -> rev (lexeme::lexemes) 
      | StopLexing -> rev lexemes
      | LexComment _ -> lex_object_at i (lexeme::lexemes)
      | LexRightSquare | LexRightDict ->
          if oneonly && !dictlevel = 0 && !arraylevel = 0
            then
              begin
              let pos = i.pos_in () in
                match
                  lex_next
                    dictlevel arraylevel false i (lexeme::lexemes) p opt lexobj
                with
                | LexStream s ->
                  begin match
                    lex_next
                      dictlevel arraylevel false i
                      (LexStream s::lexeme::lexemes) p opt lexobj
                  with
                  | LexEndStream ->
                    begin match
                      lex_next dictlevel arraylevel false i
                      (LexEndStream::LexStream s::lexeme::lexemes)
                      p opt lexobj
                    with
                    | LexEndObj ->
                      rev
                        (LexEndObj::LexEndStream::LexStream s::lexeme::lexemes)
                    | _ ->
                      rev
                        (LexEndObj::LexEndStream::LexStream s::lexeme::lexemes)
                    end
                  | _ -> 
                     rev (LexEndObj::LexEndStream::LexStream s::lexeme::lexemes)
                  end
                | _ -> i.seek_in pos; rev (lexeme::lexemes)
              end
            else lex_object_at i (lexeme::lexemes)
      | LexNone ->
          raise (Pdf.PDFError (Pdf.input_pdferror i "Could not read object"))
      | LexInt i1 ->
          (* Check for the case of "x y obj", which in the case of oneonly
          should be returned as the one object. If i is followed by something
          other than an integer and 'obj', we must rewind and just return the
          integer *)
          if oneonly && !dictlevel = 0 && !arraylevel = 0 then
            let pos = i.pos_in () in
              begin match
                lex_next dictlevel arraylevel false i lexemes p opt lexobj
              with
              | LexInt i2 ->
                 begin match
                   lex_next dictlevel arraylevel false i lexemes p opt lexobj
                 with
                 | LexObj ->
                     lex_object_at i (LexObj::LexInt i2::LexInt i1::lexemes)
                 | _ ->
                   i.seek_in pos;
                   rev (LexInt i1::lexemes)
                 end
              | _ ->
                 i.seek_in pos;
                 rev (LexInt i1::lexemes)
              end
          else
            lex_object_at i (LexInt i1::lexemes)
      | a ->
         (* If oneonly, then can return if not in an array or dictionary and if
         this lexeme was an atom. *)
         let isatom = function
           | LexBool _ | LexReal _ | LexString _ | LexName _ | LexNull -> true
           | _ -> false
         in
           if oneonly && isatom a && !dictlevel = 0 && !arraylevel = 0
             then rev (a::lexemes)
             else lex_object_at i (a::lexemes)
    in
      lex_object_at i []

(* Type of sanitized cross-reference entries. They are either plain offsets, or
an object stream an index into it. *)
type xref =
  | XRefPlain of int * int (* offset, generation. *)
  | XRefStream of int * int (* object number of stream, index. *)

(*let string_of_xref = function
  | XRefPlain (p, i) -> Printf.sprintf "XRefPlain (%i, %i)" p i
  | XRefStream (o, i) -> Printf.sprintf "XrefStream %i, index %i" o i*)

(* The cross-reference table, from object number to entry. Object numbers are
nearly always dense, from 1 to about the number of objects, so entries live in
byte buffers indexed by object number: [kinds] holds 0 (no entry), 1
([XRefPlain]) or 2 ([XRefStream]), and [fields] the entry's two numbers, eight
bytes each. So nothing is allocated for an entry, and there is nothing for the
garbage collector to scan, which matters for files with hundreds of thousands
of objects. As for the object map in [Pdf], a number too large for the buffers,
given how many entries there are, goes in [far] instead, so that a malformed or
hostile file with a huge object number cannot make huge buffers. Every key in
[far] is beyond the end of the buffers. *)
type xrefs_table =
  {mutable kinds : Bytes.t;
   mutable fields : Bytes.t;
   far : (int, xref) Hashtbl.t;
   mutable count : int}

let xrefs_table_create () =
  {kinds = Bytes.empty; fields = Bytes.empty; far = Hashtbl.create 16; count = 0}

let xrefs_in_dense t k = k >= 0 && k < Bytes.length t.kinds

let xrefs_set_dense t k = function
  | XRefPlain (a, b) ->
      Bytes.set t.kinds k '\001';
      Bytes.set_int64_ne t.fields (k * 16) (Int64.of_int a);
      Bytes.set_int64_ne t.fields (k * 16 + 8) (Int64.of_int b)
  | XRefStream (a, b) ->
      Bytes.set t.kinds k '\002';
      Bytes.set_int64_ne t.fields (k * 16) (Int64.of_int a);
      Bytes.set_int64_ne t.fields (k * 16 + 8) (Int64.of_int b)

(* Grow the buffers to hold [k], moving into them any entries from [far] which
now fit. *)
let xrefs_grow t k =
  let len = Bytes.length t.kinds in
  let len' = max (k + 1) (min (max 1024 (2 * len)) (65536 + 8 * t.count)) in
  let kinds' = Bytes.make len' '\000' and fields' = Bytes.create (len' * 16) in
    Bytes.blit t.kinds 0 kinds' 0 len;
    Bytes.blit t.fields 0 fields' 0 (len * 16);
    t.kinds <- kinds';
    t.fields <- fields';
    if Hashtbl.length t.far > 0 then
      let moving = Hashtbl.fold (fun k v a -> if k < len' then (k, v)::a else a) t.far [] in
        iter (fun (k, v) -> Hashtbl.remove t.far k; xrefs_set_dense t k v) moving

let xrefs_table_add_if_not_present t k v =
  if k >= 0 && not (xrefs_in_dense t k) && k < 65536 + 8 * t.count then xrefs_grow t k;
  if xrefs_in_dense t k then
    begin
      if Bytes.get t.kinds k = '\000' then
        begin
          xrefs_set_dense t k v;
          t.count <- t.count + 1
        end
    end
  else if not (Hashtbl.mem t.far k) then
    begin
      Hashtbl.add t.far k v;
      t.count <- t.count + 1
    end

let xrefs_table_find t k =
  if xrefs_in_dense t k then
    match Bytes.get t.kinds k with
    | '\001' ->
        Some (XRefPlain (Int64.to_int (Bytes.get_int64_ne t.fields (k * 16)),
                         Int64.to_int (Bytes.get_int64_ne t.fields (k * 16 + 8))))
    | '\002' ->
        Some (XRefStream (Int64.to_int (Bytes.get_int64_ne t.fields (k * 16)),
                          Int64.to_int (Bytes.get_int64_ne t.fields (k * 16 + 8))))
    | _ -> None
  else
    Hashtbl.find_opt t.far k

(* In order of object number, then the entries in [far], in no order. *)
let xrefs_table_iter f t =
  for k = 0 to Bytes.length t.kinds - 1 do
    match Bytes.get t.kinds k with
    | '\001' ->
        f k (XRefPlain (Int64.to_int (Bytes.get_int64_ne t.fields (k * 16)),
                        Int64.to_int (Bytes.get_int64_ne t.fields (k * 16 + 8))))
    | '\002' ->
        f k (XRefStream (Int64.to_int (Bytes.get_int64_ne t.fields (k * 16)),
                         Int64.to_int (Bytes.get_int64_ne t.fields (k * 16 + 8))))
    | _ -> ()
  done;
  Hashtbl.iter f t.far

(* [p] is the parser. Since this will be called from within functions it also
calls, we must store and retrieve the current file position on entry and exit.
*)
let rec lex_object i xrefs p opt n =
  let current_pos = i.pos_in () in
     let xref =
       match xrefs_table_find xrefs n with
       | Some x -> x
       | None ->
           raise
             (Pdf.PDFError (Pdf.input_pdferror i "Object not in xref table"))
     in
       match xref with
       | XRefStream (objstm, index) ->
           assert false (*r lex object only used on XRefPlain entries *)
       | XRefPlain (o, _) ->
           i.seek_in o;
           let result =
             lex_object_at false i opt p (lex_object i xrefs p opt)
           in
             i.seek_in current_pos;
             result

(* Parsing proceeds as a series of operations over lists of lexemes or parsed
objects. Parsing ends when the list is a singleton and its element is an
well-formed object. *)
type partial_parse_element =
  | Lexeme of Pdfgenlex.t
  | Parsed of Pdf.pdfobject

(* Parsing. This is a single pass over the lexemes, building objects as it
goes. *)

(* The object for an atomic lexeme, if it is one. *)
let is_atom = function
  | LexNull | LexBool _ | LexInt _ | LexReal _ | LexString _ | LexName _ -> true
  | _ -> false

(* Small integers are very common (zeros, glyph widths, flags), so we share one
object for each of -1 to 1023, which covers more than nine in ten integers in
typical files. *)
let small_integer_min = -1
let small_integer_max = 1023

(* [Pdf.Null] where not made yet. *)
let small_integers =
  Array.make (small_integer_max - small_integer_min + 1) Pdf.Null

let mk_integer i =
  if i >= small_integer_min && i <= small_integer_max then
    let k = i - small_integer_min in
      match small_integers.(k) with
      | Pdf.Null -> let o = Pdf.Integer i in small_integers.(k) <- o; o
      | o -> o
  else
    Pdf.Integer i

let atom = function
  | LexNull -> Pdf.Null
  | LexBool b -> Pdf.Boolean b
  | LexInt i -> mk_integer i
  | LexReal f -> Pdf.Real f
  | LexString s -> Pdf.String s
  | LexName n -> intern_name_object n
  | _ -> raise (Pdf.PDFError "atom")

(* Parse the contents of a dictionary, its "<<" already read. [objs] is the
reversed list of objects so far, paired into keys and values at the end. *)
let rec parse_dictionary objs bad = function
  | LexInt o::LexInt _::LexR::t -> parse_dictionary (Pdf.Indirect o::objs) bad t
  | LexComment _::t -> parse_dictionary objs bad t
  | LexLeftDict::t -> let d, t = parse_dictionary [] false t in parse_dictionary (d::objs) bad t
  | LexLeftSquare::t -> let a, t = parse_array [] false t in parse_dictionary (a::objs) bad t
  | LexRightDict::t -> finish_dictionary objs bad, t
  | [] -> finish_dictionary objs bad, []
  | h::t when is_atom h -> parse_dictionary (atom h::objs) bad t
  | _::t -> parse_dictionary objs true t

and finish_dictionary objs bad =
  let rec mkpairs pairs = function
    | [] -> Some pairs
    | v::Pdf.Name k::t -> mkpairs ((k, v)::pairs) t
    | _ -> None
  in
    match if bad then None else mkpairs [] objs with
    | Some pairs -> Pdf.Dictionary pairs
    | None ->
        Pdfe.log "Malformed file: odd length dictionary. Carrying on...\n";
        Pdf.Dictionary []

(* Parse the contents of an array, its "[" already read. [objs] is the reversed
list of objects so far. *)
and parse_array objs bad = function
  | LexInt o::LexInt _::LexR::t -> parse_array (Pdf.Indirect o::objs) bad t
  | LexComment _::t -> parse_array objs bad t
  | LexLeftDict::t -> let d, t = parse_dictionary [] false t in parse_array (d::objs) bad t
  | LexLeftSquare::t -> let a, t = parse_array [] false t in parse_array (a::objs) bad t
  | LexRightSquare::t -> finish_array objs bad, t
  | [] -> finish_array objs bad, []
  | h::t when is_atom h -> parse_array (atom h::objs) bad t
  | _::t -> parse_array objs true t

and finish_array objs bad =
  if bad then raise (Pdf.PDFError "parse_array") else Pdf.Array (rev objs)

(* Parse the top level, giving objects and stray lexemes in order, for
parse_finish to recognise. *)
let rec parse_to_tree sofar = function
  | LexInt o::LexInt _::LexR::t -> parse_to_tree (Parsed (Pdf.Indirect o)::sofar) t
  | LexComment _::t -> parse_to_tree sofar t
  | LexLeftDict::t -> let d, t = parse_dictionary [] false t in parse_to_tree (Parsed d::sofar) t
  | LexLeftSquare::t -> let a, t = parse_array [] false t in parse_to_tree (Parsed a::sofar) t
  | h::t when is_atom h -> parse_to_tree (Parsed (atom h)::sofar) t
  | h::t -> parse_to_tree (Lexeme h::sofar) t
  | [] -> rev sofar

let parse_finish_read_stream o d obj s =
  (* Fix up length, if necessary *)
  let l =
    match s with Pdf.Got b -> bytes_size b | Pdf.ToGet t -> Pdf.length_of_toget t
  and lold =
    try
      begin match
        lookup_failnull "/Length" d with Pdf.Integer l -> l | _ -> -1
      end
    with
      Not_found -> -1 
  in
    if lold <> l
      then
        (o,
         Pdf.Stream
           {contents = Pdf.add_dict_entry obj "/Length" (Pdf.Integer l), s})
      else
        (o, Pdf.Stream {contents = obj, s})

let parse_finish ?(failure_is_ok = false) q =
  match q with
  | [Parsed (Pdf.Integer o); Parsed (Pdf.Integer _);
    Lexeme LexObj; Parsed obj; Lexeme LexEndObj] ->
      o, obj
  | Parsed (Pdf.Integer o)::
    Parsed (Pdf.Integer _)::
    Lexeme LexObj::
    Parsed (Pdf.Dictionary d as obj)::
    Lexeme (LexStream s)::
    Lexeme LexEndStream::_ ->
      parse_finish_read_stream o d obj s
  | Parsed (Pdf.Dictionary d as obj)::
    Lexeme (LexStream s)::
    Lexeme LexEndStream::_ ->
      (* Malformed file: stream object in object stream! *)
      parse_finish_read_stream 0 d obj s
  | Parsed (Pdf.Integer o)::Parsed (Pdf.Integer _)::
    Lexeme LexObj::Parsed obj::_ ->
      o, obj
  | [Parsed d] ->
      0, d
  | [Parsed (Pdf.Integer o); Parsed (Pdf.Integer _);
     Lexeme LexObj; Lexeme LexEndObj] ->
      o, Pdf.Null
  | l ->
      Pdfe.log "Unable to parse object:\n";
        iter
          (function
              Parsed p -> Pdfe.log (Printf.sprintf "%S\n" (Pdf.string_of_pdf p))
            | Lexeme l -> Pdfe.log (Printf.sprintf "%S\n" (string_of_lexeme l)))
          l;
      raise (Pdf.PDFError "Could not extract object")

(* Parse some lexemes *)
let parse ?(failure_is_ok = false) lexemes =
  try
    parse_finish
      ~failure_is_ok:failure_is_ok (parse_to_tree [] lexemes)
  with
    Pdf.PDFError _ as e ->
      if failure_is_ok then (max_int, Pdf.Null) else raise e

let parse_single_object s =
  snd (parse (lex_object_at true (Pdfio.input_of_string s) true (fun _ -> (0, Pdf.Null)) (fun _ -> [])))

(* Run [f] with a larger minor heap if [size], the decoded length of an object
stream, is large. Such a stream may hold very large objects, such as arrays of
hundreds of thousands of elements. Lexing and parsing one makes lists which
die young but are too long for the default minor heap, so they are promoted and
the major collector must deal with them: on one such file this more than
doubled the time to read it. Smaller streams, which ordinary files have, are
left alone, so they pay nothing. The previous size is restored afterwards. *)
let large_objstm_size = 4 * 1024 * 1024
let large_objstm_minor_heap_words = 8 * 1024 * 1024

let with_large_minor_heap size f =
  let minor = (Gc.get ()).Gc.minor_heap_size in
    if size < large_objstm_size || minor >= large_objstm_minor_heap_words then f () else
      begin
        Gc.set {(Gc.get ()) with Gc.minor_heap_size = large_objstm_minor_heap_words};
        Fun.protect
          ~finally:(fun () -> Gc.set {(Gc.get ()) with Gc.minor_heap_size = minor})
          f
      end

(* Given an object stream pdfobject and a list of object indexes to extract,
 return an [(int * Pdf.objectdata) list] representing those object number,
 lexeme pairs - assuming they exist! *)
let lex_stream_object
  i xrefs parse opt obj indexes user_pw owner_pw partial_pdf gen
=
  if !read_debug then
    begin
      Pdfe.log (Printf.sprintf "lexing object stream at %i\n" (i.Pdfio.pos_in ()));
      Pdfe.log (Printf.sprintf "lexing object stream %i\nTo find the indexes:\n" obj);
      iter (fun i -> Pdfe.log (Printf.sprintf "%i " i)) indexes; Pdfe.log "\n"
    end;
  let _, stmobj = parse (lex_object i xrefs parse opt obj) in
    match stmobj with
    | Pdf.Stream {contents = d, stream} ->
        let n =
          match Pdf.lookup_direct partial_pdf "/N" d with
          | Some (Pdf.Integer n) -> n
          | _ ->
              raise (Pdf.PDFError (Pdf.input_pdferror i "malformed /N"))
        in let first =
          match Pdf.lookup_direct partial_pdf "/First" d with
          | Some (Pdf.Integer n) -> n
          | _ ->
              raise (Pdf.PDFError (Pdf.input_pdferror i "malformed /First"))
        in
          (* Decrypt if necessary *)
          let stmobj =
            Pdfcrypt.decrypt_single_stream
              user_pw owner_pw partial_pdf obj gen stmobj
          in
            Pdfcodec.decode_pdfstream partial_pdf stmobj;
            begin match stmobj with
            | Pdf.Stream {contents = _, Pdf.Got raw} ->
              let i = input_of_bytes raw in
                with_large_minor_heap (bytes_size raw) (fun () ->
                begin try
                  (* Read index. *)
                  let rawnums = ref [] in
                    for x = 1 to n * 2 do
                      dropwhite i;
                      rawnums =|
                        match lex_number i with
                        | LexInt i -> i
                        | k ->
                            raise
                              (Pdf.PDFError
                                (Pdf.input_pdferror i "objstm offset problem"))
                    done;
                    rawnums := rev !rawnums;
                    (* Read each object *)
                    let pairs = pairs_of_list !rawnums
                    and objects = ref []
                    and index = ref 0
                    and indexes = ref (sort compare_i indexes) in
                      iter
                        (fun (objnum, offset) ->
                           begin match !indexes with
                           | [] -> ()
                           | x::xs when x <> !index -> ()
                           | _::xs ->
                               indexes := xs;
                               i.seek_in (offset + first);
                               let lexemes =
                                 lex_object_at
                                   true i opt parse
                                   (lex_object i xrefs parse opt)
                               in
                                 let obj =
                                   Pdf.ParsedAlreadyDecrypted (snd (parse lexemes))
                                 in
                                   objects =| (objnum, obj)
                           end;
                           incr index)
                        pairs;
                      Pdf.addobj_given_num partial_pdf (obj, Pdf.Null);
                      !objects
                with
                  End_of_file ->
                    raise
                      (Pdf.PDFError
                        (Pdf.input_pdferror i "unexpected objstream end"))
                end)
          | _ ->
              raise
                (Pdf.PDFError
                  (Pdf.input_pdferror i "couldn't decode objstream"))
          end
    | stmobj ->
        raise
          (Pdf.PDFError
            (Pdf.input_pdferror i (Printf.sprintf "lex_stream_object: not a stream, but %s\n"
                                   (Pdf.string_of_pdf stmobj))));

(* Cross-reference tables *)

(* Read the cross-reference table. Supports the multiple sections created when
a PDF file is incrementally modified. *)
type xref_line =
  | Invalid
  | Section of int * int (* Start, length. *)
  | Valid of int * int (* byte offset, gen. *)
  | Free of int * int (* free entry. *)
  | InObjectStream of int * int (* Stream number, index. *)
  | StreamFree of int * int (* free entry in an object stream. *)
  | XRefNull (* is the null object. *)
  | Finished (* end of a table. *)

(* Read and parse a single line of a cross-reference table. We use a
long-winded match pattern on the characters of cross-reference lines because a
byte offset can exceed the range for [Genlex.Int]. *)
(* The usual line: ten digits, any character, five digits, any character, then
'n' or 'f', then two characters which are usually the end of line. Read in one
go, without making strings, since there may be hundreds of thousands. The rest
of the line is consumed as [input_line] would. Gives [None], at the original
position, for any other line, which [read_xref_line] then reads as it otherwise
would. Parsing is single-domain, so one buffer serves. *)
let xref_line_buf = Bytes.create 20

let read_xref_line_fast i =
  let pos = i.pos_in () in
  let byte k = Char.code (Bytes.get xref_line_buf k) in
  let digits o n =
    let r = ref 0 in
      for k = o to o + n - 1 do
        match byte k with
        | x when x >= 48 && x <= 57 -> r := !r * 10 + x - 48
        | _ -> raise Exit
      done;
      !r
  in
  let not_newline k = if is_newline (Bytes.get xref_line_buf k) then raise Exit in
    try
      setinit_string i xref_line_buf 0 20;
      let p = digits 0 10 in
        not_newline 10;
        let g = digits 11 5 in
          not_newline 16;
          let r =
            match byte 17 with
            | 110 (* n *) -> Valid (p, g)
            | 102 (* f *) -> Free (p, g)
            | _ -> raise Exit
          in
            (* As [input_line]: the rest of the line, then any end of line
            characters, stopping before the first character after them. *)
            let goteol = ref false and finished = ref false in
              for k = 18 to 19 do
                if not !finished then
                  if is_newline (Bytes.get xref_line_buf k) then set goteol
                  else if !goteol then (i.seek_in (pos + k); set finished)
              done;
              while not !finished do
                match i.input_byte () with
                | x when x = Pdfio.no_more -> set finished
                | x ->
                    if is_newline (Char.unsafe_chr x) then set goteol
                    else if !goteol then (rewind i; set finished)
              done;
              Some r
    with
      Exit | End_of_file | Failure _ | Invalid_argument _ | Sys_error _ ->
        i.seek_in pos; None

let rec read_xref_line i =
  let pos = i.pos_in () in
    dropwhite i; 
    match read_xref_line_fast i with Some r -> r | None ->
    let line = input_line i in
      if line = "xref" || line = "xref " then read_xref_line i else
        let is09 x = x >= '0' && x <= '9' in
          (* Consider the usual case - no need to pull apart *)
          if String.length line >= 18 &&
            is09 line.[0] && is09 line.[1] && is09 line.[2] &&
            is09 line.[3] && is09 line.[4] && is09 line.[5] &&
            is09 line.[6] && is09 line.[7] && is09 line.[8] &&
            is09 line.[9] && is09 line.[11] && is09 line.[12] &&
            is09 line.[13] && is09 line.[14] && is09 line.[15]
          then
             let p, i =
               int_of_string (String.sub line 0 10),
               int_of_string (String.sub line 11 5)
             in
               match line.[17] with
               | 'n' -> Valid (p, i)
               | 'f' -> Free (p, i)
               | _ -> Invalid
          else
            match explode line with
            | 't'::'r'::'a'::'i'::'l'::'e'::'r'::more ->
                (* Bad files may not put newlines after the trailer, so
                [input_line] may have taken too much, preventing us from reading
                the trailer dictionary, so we rewind. *)
                let leading_spaces =
                  length (takewhile (eq ' ') (explode line))
                in
                  i.seek_in (pos + 7 + leading_spaces);
                  Finished
            | '0'::'0'::'0'::'0'::'0'::'0'::'0'::'0'::'0'::'0'::
              ' '::_::_::_::_::_::' '::'n'::_ ->
                 (* Consider 0000000000 _____ n as a free entry
                 (malformed file workaround) *)
                 Free (0, 0)
            | r ->
              (* Artworks produces bad PDF with lines like xref 1 5 *)
              match Pdfgenlex.lex (input_of_string line) with
              | [Pdfgenlex.LexName "xref";
                 Pdfgenlex.LexInt s; Pdfgenlex.LexInt l]
              | [Pdfgenlex.LexInt s; Pdfgenlex.LexInt l] -> Section (s, l)
              | _ -> Invalid 

(* When reading xref tables, going back through /Prevs we need to keep track of
   objects deleted. If we find an object in an earlier revision which has been
   deleted by a later one, we don't read it. If we are reading an earlier
   revision we go straight through the /Prevs without reading xrefs, so we
   don't note deleted entries here, so that's ok.

   The readers below return the free entries of a section rather than noting
   them here, and they are noted only once the whole section has been read.
   This matters for hybrid files: the table of a hybrid section lists objects
   in object streams as free, while its /XRefStm lists them as in use, and the
   one must not hide the other. *)
(* A set of object numbers, held as [xrefs_table] holds entries: a byte for
each number, and [sfar] for numbers too large. Every key in [sfar] is beyond
the end of [present]. *)
type objset =
  {mutable present : Bytes.t;
   sfar : (int, unit) Hashtbl.t;
   mutable scount : int}

let objset_create () = {present = Bytes.empty; sfar = Hashtbl.create 16; scount = 0}

let objset_clear s =
  s.present <- Bytes.empty;
  Hashtbl.reset s.sfar;
  s.scount <- 0

let objset_is_empty s = s.scount = 0

let objset_mem s k =
  if k >= 0 && k < Bytes.length s.present
    then Bytes.get s.present k <> '\000'
    else Hashtbl.mem s.sfar k

let objset_add s k =
  if not (objset_mem s k) then
    begin
      let len = Bytes.length s.present in
        if k >= len && k < 65536 + 8 * s.scount then
          begin
            let len' = max (k + 1) (min (max 1024 (2 * len)) (65536 + 8 * s.scount)) in
            let present' = Bytes.make len' '\000' in
              Bytes.blit s.present 0 present' 0 len;
              s.present <- present';
              let moving = Hashtbl.fold (fun k () a -> if k < len' then k::a else a) s.sfar [] in
                iter (fun k -> Hashtbl.remove s.sfar k; Bytes.set present' k '\001') moving
          end;
        if k >= 0 && k < Bytes.length s.present
          then Bytes.set s.present k '\001'
          else Hashtbl.replace s.sfar k ();
        s.scount <- s.scount + 1
    end

let deleted_objects = objset_create ()

(* Read the cross-reference table in [i] at the current position. Leaves [i] at
the first character of the trailer dictionary. Returns the entries in use, and
the object numbers of the free entries. *)
let read_xref i =
  let fail () =
    raise (Pdf.PDFError (Pdf.input_pdferror i "Could not read x-ref table"))
  in
    let xrefs = ref [] in
    let frees = ref [] in
    let entries = ref 0 in
    (* Usually there are no deleted objects, so no need to look. *)
    let check_deleted = not (objset_is_empty deleted_objects) in
      begin try
        let finished = ref false in
        let objnumber = ref 0 in
          while not !finished do
            match read_xref_line i with
            | Invalid -> fail ()
            | Valid (offset, gen) ->
                entries += 1;
                  if not (check_deleted && objset_mem deleted_objects !objnumber) then
                    xrefs =| (!objnumber, XRefPlain (offset, gen));
                incr objnumber
            | Finished -> set finished
            | Section (s, _) -> objnumber := s
            | Free _ ->
                frees =| !objnumber;
                entries += 1;
                incr objnumber
            | _ -> () (* Xref stream types won't have been generated. *)
          done
        with
          End_of_file | Sys_error _
          | Failure _ (*"int_of_string"*) -> fail ()
      end;
      !xrefs, !frees

(* Read a whole cross-reference stream (PDF 1.5). Each entry in use is given to
[add], in order, unless its object was deleted by a later section. Returns the
object number of the stream, and the object numbers of the free entries. Leaves
[i] at the first character of the stream dictionary, which contains the trailer
dictionary entries. The entries are read straight from the decoded data, rather
than made into a list first, since there may be hundreds of thousands. *)
let read_xref_stream i add =
  let original_pos = i.pos_in ()
  in let err = Pdf.PDFError (Pdf.input_pdferror i "Bad xref stream") in
    (* Read the next token, which is the object number *)
    let xrefstream_objectnumber =
      match
        lex_next (ref 0) (ref 0) false i [] (fun _ -> 0, Pdf.Null)
        false (fun _ -> [])
      with
      | LexInt i -> i
      | _ -> Pdfe.log "couldn't lex object number\n"; raise err
    in
    if !read_debug then
      Pdfe.log (Printf.sprintf
        "Object number of this xref stream is %i\n" xrefstream_objectnumber);
    (* Go back to the beginning *)
    i.seek_in original_pos;
    (* And proceed as before *)
    let rec lex_untilstream i ls =
      let lexobj = lex_object i (xrefs_table_create ()) parse false in
        match lex_next (ref 0) (ref 0) true i [] parse false lexobj with
        | StopLexing | LexNone -> rev ls (* LexNone stops loop on malformed *)
        | l -> lex_untilstream i (l::ls)
    in
      let stream, obj, gen =
        match
          try
          let lexobj = lex_object i (xrefs_table_create ()) parse true in
            let dictlex = lex_untilstream i [] in
              let obj =
                match hd dictlex with
                | LexInt i -> i
                | _ -> raise Not_found
              in let gen =
                match (hd (tl dictlex)) with
                | LexInt i -> i
                | _ -> raise Not_found
              in
                begin match lex_stream i parse (rev dictlex) lexobj true with
                | LexNone -> raise err
                | stream ->
                    snd
                      (parse (dictlex @ [stream] @ [LexEndStream; LexEndObj])),
                    obj,
                    gen
                end
          with _ ->
            raise
              (Pdf.PDFError
                (Pdf.input_pdferror
                  i "Failure reading xref stream - malformed"))
        with
        | Pdf.Stream _ as stream, obj, gen -> stream, obj, gen
        | _ -> raise err
      in
        if !read_debug then
          (Pdfe.log "HAVE READ XREF STREAM DICT, NOW ACTUAL XREF STREAM DATA\n");
        Pdfcodec.decode_pdfstream (Pdf.empty ()) stream;
        let w1, w2, w3 =
          match Pdf.lookup_direct (Pdf.empty ()) "/W" stream with
          | Some (Pdf.Array [Pdf.Integer w1; Pdf.Integer w2; Pdf.Integer w3])
              when w1 >= 0 && w2 >= 0 && w3 >= 0 && w1 + w2 + w3 > 0 -> w1, w2, w3
          | _ -> raise err
        in let data =
          match stream with
          | Pdf.Stream {contents = _, Pdf.Got s} -> s
          | _ -> raise err
        in
          let w = w1 + w2 + w3 in
          (* Entries are whole: any part entry at the end is ignored. *)
          let entries = bytes_size data / w in
          if !read_debug then
            (Pdfe.log (Printf.sprintf
              "****** read %i raw Xref stream entries\n" entries));
          (* A field is big-endian. One of width zero is zero. *)
          let field pos width =
            let r = ref 0 in
              for j = pos to pos + width - 1 do r := !r * 256 + bget data j done;
              !r
          in
          let starts_and_lens =
            match Pdf.lookup_direct (Pdf.empty ()) "/Index" stream with
            | Some (Pdf.Array elts) ->
                if odd (length elts) then
                  raise (Pdf.PDFError (Pdf.input_pdferror i "Bad /Index"));
                map
                  (function
                    | (Pdf.Integer s, Pdf.Integer l) -> s, l
                    | _ ->
                        raise
                          (Pdf.PDFError
                            (Pdf.input_pdferror i "Bad /Index entry")))
                  (pairs_of_list elts)
            | Some _ ->
                raise (Pdf.PDFError (Pdf.input_pdferror i "Unknown /Index"))
            | None ->
                let size =
                  match Pdf.lookup_direct (Pdf.empty ()) "/Size" stream with
                  | Some (Pdf.Integer s) -> s
                  | _ ->
                      raise
                        (Pdf.PDFError
                          (Pdf.input_pdferror i "Missing /Size in xref dict"))
                in
                  [0, size]
          in
            let frees = ref [] in
            let added = ref 0 in
            (* The next entry to be used. *)
            let entry = ref 0 in
            (* Usually there are no deleted objects, so no need to look. *)
            let check_deleted = not (objset_is_empty deleted_objects) in
          if !read_debug then
            Pdfe.log (Printf.sprintf
              "****** Begin iteration: %i\n" (length starts_and_lens));
            iter
              (fun (start, len) ->
                if len < 0 || len > entries - !entry then
                  raise (Pdf.PDFError (Pdf.input_pdferror i "Bad xref stream\n"));
                for k = 0 to len - 1 do
                  let objnumber = start + k in
                  let pos = (!entry + k) * w in
                  let live = not (check_deleted && objset_mem deleted_objects objnumber) in
                  let f2 = field (pos + w1) w2 and f3 = field (pos + w1 + w2) w3 in
                    (* If the type field is absent, the type is 1. *)
                    match if w1 = 0 then 1 else field pos w1 with
                    (* Offset 0 is the header, so no object can be there.
                       Consider such an entry free, as for an xref table
                       (malformed file workaround). *)
                    | 1 when f2 = 0 -> frees =| objnumber
                    | 1 -> if live then (add objnumber (XRefPlain (f2, f3)); incr added)
                    | 2 -> if live then (add objnumber (XRefStream (f2, f3)); incr added)
                    | 0 -> frees =| objnumber
                    | _ -> ()
                done;
                entry += len)
                starts_and_lens;
              i.seek_in original_pos;
              if !read_debug then
                (Pdfe.log (Printf.sprintf "***READ_XREF_STREAM final result was %i xrefs\n"
                !added));
              xrefstream_objectnumber, !frees

(* A suitable function for the Pdf module to use to lex and parse an object.
Assumes [i] has been set to the correct position. [n] is the object number. *)
let get_object i xrefs n =
  let lexemes = lex_object i xrefs parse false n in
    snd (parse lexemes)

let is_linearized i =
  try
    ignore (read_header i);
    let lexemes = lex_dictionary false i in
      let _, parsed = parse ~failure_is_ok:true lexemes in
        match Pdf.lookup_direct (Pdf.empty ()) "/Linearized" parsed with
        | Some (Pdf.Integer _ | Pdf.Real _) -> true
        | _ -> false
  with
    _ -> false

exception Revisions of int

exception BadRevision

(* Is there a %%EOF in the input from position [a] up to (not including)
position [b]? The search goes forward from [a], so it is quick when there is
one soon after, as there is at the end of an incremental update. The position
of the input is preserved. *)
let eof_between i a b =
  let pos = i.pos_in () in
  i.seek_in a;
  let pattern = "%%EOF" in
  (* [matched] characters of the pattern have just been read. *)
  let rec scan matched =
    if matched = String.length pattern then true else
    if i.pos_in () >= b then false else
      match i.input_char () with
      | None -> false
      | Some c when c = pattern.[matched] -> scan (matched + 1)
      | Some '%' -> scan (if matched = 2 then 2 else 1) (* e.g %%%EOF *)
      | Some _ -> scan 0
  in
    let r = scan 0 in
      i.seek_in pos;
      r

let sanitize_trailerdict l trailerdict =
  add "/Size" (Pdf.Integer l)
    (* /Length comes from a cross-reference stream dictionary. Filtered rather
    than removed with [remove], which would change the order of the keys. *)
    (List.filter (fun (k, _) -> k <> "/Length")
    (remove "/W"
      (remove "/Type"
        (remove "/Index"
          (remove "/Prev"
            (remove "/XRefStm"
              (remove "/Filter"
                (remove "/DecodeParms" trailerdict))))))))

(* FIXME: Further ideas for monster_squeezed.pdf - too many intermediate data
   structures here - should we split the xref table into two instead of
   splitting it into plain / stream ones on-the-fly all the time? Also,
   generally too many lists. *)

(* Read a PDF from a channel. If [opt], streams are read immediately into
memory. Revisions are counted back from the end of the file: 1 = the latest
revision (the default), 2 = the one before it, and so on, up to the number of
revisions, which is the original document. Cross-reference sections are found
in that order, by following /Prev from the end of the file. The two sections
of an originally linearized file count as one revision, as do two sections
written in one incremental update (with no %%EOF between). If revision = -1, the
file is not read, but instead the exception Revisions x is raised, giving the
number of revisions. *)
let read_pdf ?revision user_pw owner_pw opt i =
  objset_clear deleted_objects;
  if !read_debug then
    (Pdfe.log (Printf.sprintf "read_pdf, revision is %s\n"
      (match revision with None -> "None" | Some x -> string_of_int x)));
  let first_xref = ref 0 in
  begin match revision with
     Some x when x < 1 && x <> (-1) -> raise BadRevision
   | _ -> ()
  end;
  let revisions = ref 1 in
  let current_revision = ref 0 in
  let was_linearized = is_linearized i in
  i.seek_in 0;
  if !read_debug then
    begin
      Pdfe.log (Printf.sprintf "Start of read_pdf\n");
      Pdfe.log (Printf.sprintf "%s\n" i.Pdfio.source);
      Pdfe.log (Printf.sprintf "opt is ");
      Pdfe.log (Printf.sprintf "%b" opt);
      Pdfe.log (Printf.sprintf "\n")
    end;
  let postdeletes = ref [] in
  let object_stream_ids = ref (null_hash ()) in
  let xrefs = xrefs_table_create () in
  let major, minor = read_header i 
  in let objects_stream, objects_nonstream, root, trailerdict =
    let addref n x = xrefs_table_add_if_not_present xrefs n x
    in let got_all_xref_sections = ref false
    in let trailerdict, trailerdict_read = ref [], ref false
    in let xref = ref 0
    in let first = ref true in
      (* This function builds a partial pdf of the plain objects whose
      references have currently been seen. *)
      let mkpartial nonstream_objects trailerdict =
        let objpairs = ref [] in
          (* 1. Build object number, offset pairs *)
          xrefs_table_iter
            (fun n x ->
               match x with
               | XRefPlain (offset, gen) ->
                   objpairs =| (n, (Pdf.ToParse, gen))
               | _ -> ())
            xrefs;
            (* 2. Build the object map *) 
            let objects =
              Pdf.objects_of_list
                (Some (get_object i xrefs)) (!objpairs @ nonstream_objects)
            in
              (* 3. Build the Pdf putting the trailerdict in *)
              {(Pdf.empty ()) with
                 Pdf.objects = objects;
                 Pdf.trailerdict = trailerdict}
      in
      (* Move to the first xref section. *)
      find_eof i;
      backline i;
      (* Drop any initial contents which is not a digit - may occur if there is
      legitimate whitespace of if the PDF is malformed such that it has the
      startxref keyword and the byte offset on the same line. *)
      ignoreuntil false isdigit i;
      begin match takewhile isdigit (getuntil_white_or_delimiter i) with
      | [] ->
          raise
            (Pdf.PDFError (Pdf.input_pdferror i "Could not find xref pointer"))
      | xrefchars ->
          xref := int_of_string (implode xrefchars);
          if !first then (first_xref := !xref; clear first)
      end;
      if !read_debug then (Pdfe.log (Printf.sprintf "Reading Cross-reference table\n"));
      (* The positions of the sections read so far, so that a /Prev chain which
      loops back on itself is detected rather than followed forever. *)
      let visited = null_hash () in
      (* Whether the section about to be read is part of the same incremental
      update as the one before, and so of the same revision. *)
      let same_update = ref false in
      while not !got_all_xref_sections do
        if !read_debug then Pdfe.log (Printf.sprintf "Reading xref section at %i\n" !xref);
        if Hashtbl.mem visited !xref then
          raise (Pdf.PDFError (Pdf.input_pdferror i "Cyclic /Prev in cross-reference sections"));
        Hashtbl.add visited !xref ();
        i.seek_in !xref;
        if not !same_update then incr current_revision;
        (* Free entries in this section, to be noted as deleted once the whole
        section, including any /XRefStm, has been read. *)
        let section_frees = ref [] in
        (* Distinguish between xref table and xref stream. *)
        dropwhite i;
        (* Read cross-reference table *)
        let read_table skip =
          if !read_debug then
            Pdfe.log (Printf.sprintf "Reading table for revision %i, skip = %b\n"
            !current_revision skip);
          if peek_char i = Some 'x'
            then
              begin
                let refs, frees = read_xref i in
                  if not skip then (iter (fun (n, x) -> addref n x) refs; section_frees := frees)
              end
            else
              if not skip then
                let objnumbertodelete, frees = read_xref_stream i addref in
                  (postdeletes := objnumbertodelete::!postdeletes;
                   section_frees := frees)
        in
        let skipped =
          begin match revision with
            None -> read_table false; false
          | Some r when r <= !current_revision -> read_table false; false
          | _ ->
              if !read_debug then Pdfe.log (Printf.sprintf "Skipping revision %i\n" !current_revision);
              read_table true; true
          end
        in
        (* It is now assumed that [i] is at the start of the trailer dictionary.  *)
        let trailerdict_current =
          let lexemes =
            lex_object_at true i opt parse (lex_object i xrefs parse opt)
          in
            match parse lexemes with
            | (_, Pdf.Dictionary d)
            | (_, Pdf.Stream {contents = Pdf.Dictionary d, _}) -> d
            | _ ->
                raise (Pdf.PDFError (Pdf.input_pdferror i "Malformed trailer"))
        in
          (* If we skipped, and there is no /Prev, this is an error which should not trigger malformed file reading. *)
          (*Pdfe.log
            (Printf.sprintf "skipped %b, prev %b, trailerdict_current = %s (= %s)\n"
              skipped
              (not (None = Pdf.lookup_immediate "/Prev" (Pdf.Dictionary trailerdict_current)))
              (Pdf.string_of_pdf (Pdf.Dictionary trailerdict_current))
              (Pdf.string_of_pdf (Pdf.Dictionary (sanitize_trailerdict 0 trailerdict_current)))
             );*)
          begin match skipped, Pdf.lookup_immediate "/Prev" (Pdf.Dictionary trailerdict_current) with
            true, None -> raise (Pdf.PDFError "Requested revision does not exist.") (* Do not alter this string. *)
          | _, _ -> ()
          end;
          begin
            (*Pdfe.log (Printf.sprintf "Revision %s, Root presence %b, current trailerdict %s\n"
              (match revision with None -> "None" | Some n -> string_of_int n)
              (match lookup "/Root" trailerdict_current with None -> false | _ -> true)
              (Pdf.string_of_pdf (Pdf.Dictionary trailerdict_current)));*)
            begin match revision, lookup "/Root" trailerdict_current with
            | Some r, Some _ when r = !current_revision ->
                (* The first, if a revision has more than one section: the
                latest trailer of the update. *)
                if not !trailerdict_read then trailerdict := trailerdict_current;
                set trailerdict_read
            | None, Some _ ->
                if not !trailerdict_read then trailerdict := trailerdict_current;
                set trailerdict_read
            | _ -> ()
            end;
            (* Do we have a /XRefStm to follow? *)
            begin match lookup "/XRefStm" trailerdict_current with
            | Some (Pdf.Integer n) ->
                i.seek_in n;
                let read_table () =
                  if !read_debug then
                    Pdfe.log (Printf.sprintf "Reading table for revision stm %i\n" !current_revision);
                  let objnumbertodelete, frees = read_xref_stream i addref in
                    postdeletes := objnumbertodelete::!postdeletes;
                    section_frees := frees @ !section_frees
                in
                  begin match revision with
                    None -> read_table ()
                  | Some r when r <= !current_revision -> read_table ()
                  | _ ->
                      if !read_debug then
                        Pdfe.log (Printf.sprintf "Skipping /XRefStm in revision %i\n" !current_revision)
                  end;
            | _ -> ()
            end;
            (* Hide these objects in older sections. *)
            iter (objset_add deleted_objects) !section_frees;
            (* Is there another to do? *)
            match lookup "/Prev" trailerdict_current with
            | None -> set got_all_xref_sections
            | Some (Pdf.Integer n) ->
                (* An incremental update ends with %%EOF. A section earlier in
                the file, with no %%EOF between it and this one, was written in
                the same update. (Some writers add two sections in an update
                of a hybrid file: the second empty but for an /XRefStm.) The
                sections of a linearized file, whose /Prev points forward, are
                dealt with below. *)
                same_update := n < !xref && not (eof_between i n !xref);
                if not !same_update then revisions := !revisions + 1;
                xref := n
            | _ ->
                raise (Pdf.PDFError (Pdf.input_pdferror i "Malformed trailer"))
          end;
      done;
      (* The two sections of an originally linearized file are the oldest two,
      and count as one revision, the original. So the oldest section alone is
      not a revision. It has only some of the objects: usually not the
      catalog, for instance. A file with a /Linearized dictionary but only one
      section is counted as unlinearized. *)
      let linearized_pair = was_linearized && !revisions >= 2 in
      (* If no trailerdict was read at all, this is a bad revision on a linearized file. *)
      begin match revision with
      | Some n when n > 1 ->
          if not !trailerdict_read || (linearized_pair && n >= !revisions) then
            raise (Pdf.PDFError "Requested revision does not exist."); (* Do not alter this string. *)
      | _ -> ()
      end;
      if revision = Some (-1) then
        (* If there are exactly two "revisions", and the file is linearized,
        then we return 1, since there is only one real revision. If there are
        more than 2, we assume it has been incrementally updated, is not really
        "linearized" at all, and so we return !revisions - 1, (the original
        linearized part counting for two). Thus, one can never accidently read
        half the original linearized file. *)
        let real_revisions =
          if linearized_pair then !revisions - 1 else !revisions
        in
          raise (Revisions real_revisions)
      else
      if !read_debug then
        (Pdfe.log (Printf.sprintf "*** READ %i XREF entries\n" xrefs.count));
      (*Pdfe.log (Printf.sprintf "final trailerdict: %s\n" (Pdf.string_of_pdf (Pdf.Dictionary !trailerdict)));*)
      let root =
        match lookup "/Root" !trailerdict with
        | Some (Pdf.Indirect i) ->
            i
        | None ->
            raise (Pdf.PDFError (Pdf.input_pdferror i "No /Root entry"))
        | _ ->
            raise (Pdf.PDFError (Pdf.input_pdferror i "Malformed /Root entry"))
      in
        let getgen n =
          match xrefs_table_find xrefs n with
          | Some (XRefPlain (_, g)) -> g
          | Some (XRefStream _) -> 0
          | None -> raise Not_found
        in
        if !read_debug then (Pdfe.log (Printf.sprintf "Reading non-stream objects\n"));
        let objects_nonstream =
          let objnumbers = ref [] in
            xrefs_table_iter
              (fun n x ->
                 match x with
                 | XRefPlain (offset, gen) -> objnumbers =| n
                 | _ -> ())
              xrefs;
              if opt then
                (* Read the objects in the order they appear in the file, so
                   that reads are close together, but give the results in the
                   original order. *)
                let offset o =
                  match xrefs_table_find xrefs o with
                  | Some (XRefPlain (off, _)) -> off
                  | _ -> 0
                in
                let read = Hashtbl.create (length !objnumbers) in
                  iter
                    (fun o ->
                       Hashtbl.replace read o (parse (lex_object i xrefs parse opt o)))
                    (sort (fun a b -> compare (offset a) (offset b)) !objnumbers);
                  map
                    (fun o ->
                       let num, parsed = Hashtbl.find read o in
                         num, (Pdf.Parsed parsed, getgen o))
                    !objnumbers
              else
                map (fun o -> o, (Pdf.ToParse, getgen o)) !objnumbers
          in
          if !read_debug then (Pdfe.log (Printf.sprintf "Reading stream objects\n"));
          (* The objects from object streams are given as a function which adds
          them to the object map with the function it is given, and returns how
          many there were. When reading lazily, they are not made into a list
          first, since there may be hundreds of thousands. *)
          let objects_stream =
           let nstream = ref 0 in
             xrefs_table_iter (fun _ v -> match v with XRefStream _ -> incr nstream | _ -> ()) xrefs;
             object_stream_ids := Hashtbl.create (max 16 !nstream);
           (* An object in an object stream which is not itself in the xref
              table can never be read, so it is left out, and references to
              it are null (malformed file workaround). *)
           let stream_present s =
             match xrefs_table_find xrefs s with Some (XRefPlain _) -> true | _ -> false
           in
           let streamones () =
             let l = ref [] in
               xrefs_table_iter
                 (fun k v -> match v with XRefStream (s, i) when stream_present s -> l =| (k, s, i) | _ -> ())
                 xrefs;
               !l
           in
             (*Printf.printf
                "*** %i objects are in streams\n" (length streamones);
               iter
                 (function (n, s, i) ->
                    Printf.printf "STREAMONES: Obj %i, Stream %i, Index %i\n"
                    n s i)
                 streamones;*)
             if opt then
               begin
                 let streamones = streamones () in
                 iter
                   (function (n, s, _) -> Hashtbl.add !object_stream_ids n s)
                   streamones;
                 let collated =
                   let gt = Hashtbl.create 200 in
                   let sst = Hashtbl.create 200 in
                   List.iter (function (_, s, _) as x -> Hashtbl.add gt s x; Hashtbl.replace sst s 0) streamones;
                   List.map (Hashtbl.find_all gt) (map fst (list_of_hashtbl sst))
                 in
                   let inputs_to_lex_stream_object =
                     map
                       (fun l ->
                         match hd l with (_, s, _) ->
                           s, map (fun (_, _, i) -> i) l)
                       collated
                   in
                     (* Read objects from object streams now *)
                     let outputs_from_lex_stream_object =
                       let partial =
                         mkpartial
                           objects_nonstream (Pdf.Dictionary !trailerdict)
                       in
                         (* Read the object streams in file order, as above. *)
                         let offset s =
                           match xrefs_table_find xrefs s with
                           | Some (XRefPlain (off, _)) -> off
                           | _ -> 0
                         in
                         let read = Hashtbl.create (length inputs_to_lex_stream_object) in
                           iter
                             (fun (s, is) ->
                                Hashtbl.replace read s
                                  (lex_stream_object
                                     i xrefs parse opt s is user_pw owner_pw
                                     partial (getgen s)))
                             (sort
                                (fun (a, _) (b, _) -> compare (offset a) (offset b))
                                inputs_to_lex_stream_object);
                           map
                             (function (s, _) ->
                                postdeletes := s::!postdeletes;
                                Hashtbl.find read s)
                             inputs_to_lex_stream_object
                     in
                       let objects = flatten outputs_from_lex_stream_object in
                         (fun add -> iter (fun (n, d) -> add n d) objects; length objects)
               end
             else
               (* Not made until an object stream is first read. *)
               let partial =
                 lazy (mkpartial objects_nonstream (Pdf.Dictionary !trailerdict))
               in
                 let readstream streamobjnumber indexes =
                   lex_stream_object
                    i xrefs parse opt streamobjnumber indexes user_pw owner_pw
                    (Lazy.force partial) (getgen streamobjnumber)
                 in
                   (* From object stream number to the indexes of its objects. *)
                   let themap = Hashtbl.create 200 in
                     (fun add ->
                        let count = ref 0 in
                          xrefs_table_iter
                            (fun n x ->
                               match x with
                               | XRefStream (s, i) when stream_present s ->
                                   Hashtbl.add !object_stream_ids n s;
                                   Hashtbl.replace themap s
                                     (i :: (match Hashtbl.find_opt themap s with Some l -> l | None -> []));
                                   add n (Pdf.ToParseFromObjectStream (themap, s, i, readstream));
                                   incr count
                               | _ -> ())
                            xrefs;
                          !count)
         in
          if !read_debug then
            begin
              Pdfe.log (Printf.sprintf
                "There were %i nonstream objects\n" (length objects_nonstream));
              Pdfe.log (Printf.sprintf "\n")
            end;
          objects_stream, objects_nonstream, root, trailerdict
    in
      if !read_debug then (Pdfe.log (Printf.sprintf "Finishing up...\n"));
      (* The object map is made directly, there being perhaps hundreds of
      thousands of objects. Objects from object streams go first, so that a
      plain object of the same number, in a malformed file, replaces one. Objects
      in object streams have generation number zero. *)
      let objects = Pdf.objects_of_list (Some (get_object i xrefs)) [] in
      let add n d gen =
        Pdf.pdfobjmap_add n d gen objects.Pdf.pdfobjects;
        objects.Pdf.maxobjnum <- max objects.Pdf.maxobjnum n
      in
        let nstream = objects_stream (fun n d -> add n d 0) in
        iter (fun (n, (d, gen)) -> add n d gen) objects_nonstream;
        (* Fix Size entry and remove Prev, XRefStm, Filter, Index, W, Type,
        and DecodeParms *)
        let trailerdict' =
          sanitize_trailerdict (nstream + length objects_nonstream) !trailerdict
        in
          let pdf = 
            {Pdf.major = major;
             Pdf.minor = minor;
             Pdf.objects = objects;
             Pdf.root = root;
             Pdf.trailerdict = Pdf.Dictionary trailerdict';
             Pdf.was_linearized = was_linearized;
             Pdf.saved_encryption = None;
             Pdf.first_xref = !first_xref;
             Pdf.revision_read = match revision with Some x -> x | _ -> 1}
          in
          if !read_debug then (Pdfe.log (Printf.sprintf "made final objects...\n"));
          (* Check for a /Version in the document catalog *)
          begin match Pdf.lookup_direct pdf "/Version" (Pdf.lookup_obj pdf root) with
            Some (Pdf.Name s) ->
              let major, minor =
                try
                  read_header
                    (Pdfio.input_of_string
                       ("%PDF-" ^ String.sub s 1 (String.length s - 1)))
                with
                  e ->
                    Pdfe.log (Printf.sprintf "%s\n" (Printexc.to_string e));
                    (pdf.Pdf.major, pdf.Pdf.minor)
              in
                pdf.Pdf.major <- major;
                pdf.Pdf.minor <- minor
          | _ -> ()
          end;
            (* Delete items in !postdeletes - these are any xref streams, and
            object streams (if finished with).  This allows decryption to be
            performed without accidently trying to decrypt these streams -
            which would fail due to them not being of set lengths. *)
            iter
              (fun i ->
                 (* Oct 2023 - check it's not been overwritten by a later revision of the file *)
                 match Pdf.lookup_obj pdf i with
                 | Pdf.Stream {contents = (Pdf.Dictionary d, _)}  ->
                    begin match lookup "/Type" d with
                    | Some (Pdf.Name ("/XRef" | "/ObjStm")) -> Pdf.removeobj pdf i
                    | _ -> ()
                    end
                 | exception Not_found -> ()
                 | _ -> ())
              !postdeletes;
            (* Add stream_object_ids *)
            pdf.Pdf.objects.Pdf.object_stream_ids <- !object_stream_ids;
            (* The removals above are housekeeping, not changes to the document,
            so must not appear in the log used for incremental updates: an
            update which freed an object stream's number would lose any
            unchanged objects still in it. *)
            pdf.Pdf.objects.Pdf.log <- [];
            (*if !read_debug then
              begin
                Pdfe.log (Printf.sprintf "Object stream IDs:\n");
                Hashtbl.iter
                  (fun o s ->
                     Pdfe.log (Printf.sprintf "Object %i was in stream %i\n" o s))
                  object_stream_ids
              end;*)
            if !read_debug then
              begin
                Pdfe.log "Done reading PDF file.\n";
                (*Pdf.debug_whole_pdf pdf;*)
                match Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict with
                | Some _ -> Pdfe.log "***File is encrypted\n" | _ -> ()
              end;
            pdf

(* Read the number of revisions of the document, by performing a dummy read. For
example, if this function returns 3, then appropriate values to pass to
?revision in a subsequent call to read_pdf are 1, 2, and 3. The position of
input after this runs is unspecified. On a malformed PDF, will raise whatever
error [read_pdf] does. *)
let revisions i =
  try
    ignore (read_pdf ~revision:(-1) None None false i);
    assert false
  with
    Revisions n -> n

(* Malformed file reading. *)

(* We read all trailerdicts in the file, preferring entries in later
 * dictionaries. *)
let read_malformed_trailerdict i =
  try
    (* Move to just after the keyword trailer, if one still exists. Otherwise,
    file position ends up at the end of the file. *)
    while
      let currpos = i.pos_in () in
        try
          let l = input_line i in
            let r = 
              not (l.[0] = 't' && l.[1] = 'r' && l.[2] = 'a' && l.[3] = 'i' && l.[4] = 'l' && l.[5] = 'e' && l.[6] = 'r')
            in
              (* In case of "trailer_<<..." i.e a missing newline, we backtrack until
               * just after the trailer keyword itself *)
              if String.length l > 7 && (l.[7] = '<' || l.[7] = ' ') then i.seek_in (currpos + 7);
              r
        with
          _ -> (* out of bounds from l.[n], End_of_file *) 
            not (i.pos_in () = currpos || i.pos_in () >= i.in_channel_length)
    do () done;
    let lexemes =
      lex_object_at true i true parse (lex_object i (xrefs_table_create ()) parse true)
    in
      match parse lexemes with
      | (_, Pdf.Dictionary d)
      | (_, Pdf.Stream {contents = Pdf.Dictionary d, _}) -> remove "/Prev" d
      | _ ->
          raise
            (Pdf.PDFError (Pdf.input_pdferror i "Malformed or missing trailer"))
  with
    e ->
      raise
        (Pdf.PDFError
           (Printf.sprintf
              "File reconstructor: could not read trailer dictionary - %s"
              (Printexc.to_string e)))

let read_malformed_trailerdicts i =
  i.seek_in 0;
  let trailerdicts = ref [] in
    while
      try
        let currpos = i.pos_in () in
          trailerdicts := read_malformed_trailerdict i::!trailerdicts;
          i.pos_in () > currpos
      with
        _ -> false
    do () done;
    !trailerdicts

(* This function is used to skip non-whitespace junk between objects when
reading malformed files. It looks for the first integer, not actually for the x
y obj pattern itself. *)
let rec advance_to_integer i =
  dropwhite i;
  let p = i.pos_in () in
    match lex_next (ref 0) (ref 0) false i [] parse true (fun _ -> []) with
    | StopLexing -> ()
    | LexInt x -> i.seek_in p
    | l ->
       (* If no progress at all, bail out. *)
       if i.pos_in () > p then advance_to_integer i

(* Read the actual objects, in order. The result is a table from object number
to object. Where a number appears more than once, the last one in the file
wins. *)
let read_malformed_pdf_objects i =
  if !read_debug then flprint "read_debug is true\n";
  let objs = Hashtbl.create 1024 in
    (* Can't just test i.pos_in () < i.in_channel_length because of set_offset! *)
    while let x = i.input_char () in rewind i; x <> None do
      let c = i.pos_in () in
        try
          if !read_debug then Pdfe.log (Printf.sprintf
             "read_malformed_pdf_object is reading an object at %i\n" c);
          let objnum, obj =
            parse
              ~failure_is_ok:true
              (lex_object_at
                true i true parse (lex_object i (xrefs_table_create ()) parse true))
          in
            if !read_debug then Pdfe.log (Printf.sprintf "Got object %i ok\n" objnum);
            (*if !read_debug then Printf.printf "Got object %i, which is %s ok\n"
                objnum (Pdf.string_of_pdf obj);*)
            if objnum > 0 && objnum < max_int then Hashtbl.replace objs objnum obj;
            advance_to_integer i; (* find next possible object *)
            if i.pos_in () = c then ignore (input_line i) (* no progress. *)
        with
          e ->
            if !read_debug then Pdfe.log "Couldn't get object, moving on\n";
            (* 26/02/2024 advance only to any line beginning or ending with
               'endobj'. Before, a runaway string read, for example, could
               advance too far, perhaps into the middle of a stream, then no
               more objects could be read. *)
            i.seek_in c;
            let fin = ref false in
              while not !fin && i.pos_in () < i.in_channel_length do
                let l = String.trim (input_line i) in
                  fin := starts_with "endobj" l || starts_with "jbodne" (implode (rev (explode l)))
              done
    done;
    objs

let read_malformed_pdf upw opw i =
  Pdfe.log (Printf.sprintf
    "Attempting to reconstruct the malformed pdf %s...\n" i.Pdfio.source);
  if !read_debug then flprint "Beginning of malformed PDF reconstruction\n";
  let trailerdicts = read_malformed_trailerdicts i in
    if !read_debug then flprint "Finished reading malformed trailer dictionaries\n";
  let major, minor = read_header i in
    if !read_debug then flprint "Finished reading malformed header\n";
    i.Pdfio.seek_in 0;
    let table = read_malformed_pdf_objects i in
    let objects =
      sort
        (fun (a, _) (b, _) -> compare (a : int) b)
        (Hashtbl.fold (fun objnum obj l -> (objnum, (Pdf.Parsed obj, 0))::l) table [])
    in
      Pdfe.log (Printf.sprintf "Read %i objects\n" (length objects));
      let trailerdict, root =
        if !read_debug then
          iter (fun td -> Pdfe.log (Printf.sprintf "trailerdict is %s\n" (Pdf.string_of_pdf (Pdf.Dictionary td)))) trailerdicts;
        (* Select best trailerdict. Most recent one which has a dictionary as a root. *)
        let trailerdict = ref [] in
        let root = ref ~-1 in
          iter
            (fun td ->
              match lookup "/Root" td with
              | Some (Pdf.Indirect i) ->
                  begin match Hashtbl.find_opt table i with
                  | Some (Pdf.Dictionary _) ->
                      trailerdict := td;
                      root := i
                  | _ -> () 
                  end
              | _ -> ())
            (rev trailerdicts);
          if !root = ~-1 then raise (Pdf.PDFError (Pdf.input_pdferror i "Malformed /Root entry"));
          (!trailerdict, !root)
      in
        i.Pdfio.seek_in 0;
        (* Fix Size entry and remove Prev, XRefStm, Filter, Index, W, Type,
        and DecodeParms *)
        let trailerdict' = sanitize_trailerdict (length objects) trailerdict in
        let was_linearized = is_linearized i in
          Pdfe.log "Malformed PDF reconstruction succeeded!\n";
          let pdf =
           {Pdf.major = major;
            Pdf.minor = minor;
            Pdf.root = root;
            Pdf.objects = Pdf.objects_of_list None objects;
            Pdf.trailerdict = Pdf.Dictionary trailerdict';
            Pdf.was_linearized = was_linearized;
            Pdf.saved_encryption = None;
            Pdf.first_xref = 0;
            Pdf.revision_read = 1}
         in
           if !read_debug then Pdf.debug_whole_pdf pdf;
           pdf

let report_read_error i e e' =
  match e' with
  | Revisions 1 -> raise (Revisions 1)
  | _ ->
    raise
      (Pdf.PDFError
         (Pdf.input_pdferror
            i
            (Printf.sprintf
               "Failed to read PDF - initial error was\n%s\n\n\
               final error was \n%s\n\n"
               (Printexc.to_string e)
               (Printexc.to_string e'))))

(* The /Size of the trailer dictionary, or cross-reference stream dictionary, of
the cross-reference section at byte offset [pos] in file [filename]. Used when
writing an incremental update. *)
let trailer_size_at filename pos =
  let ch = open_in_bin filename in
    Fun.protect ~finally:(fun () -> close_in_noerr ch)
      (fun () ->
         try
           let i = input_of_channel ch in
             i.seek_in pos;
             dropwhite i;
             (* Leaves [i] at the trailer dictionary *)
             if peek_char i = Some 'x' then ignore (read_xref i);
             let xrefs = xrefs_table_create () in
             let lexemes =
               lex_object_at true i false parse (lex_object i xrefs parse false)
             in
               match parse lexemes with
               | (_, Pdf.Dictionary d)
               | (_, Pdf.Stream {contents = Pdf.Dictionary d, _}) ->
                   begin match lookup "/Size" d with
                   | Some (Pdf.Integer n) -> Some n
                   | _ -> None
                   end
               | _ -> None
         with
           _ -> None)

(* The malformed file reader reconstructs the latest revision only, so it must
not be used when an earlier one was asked for: we would silently return the
wrong revision. *)
let refuse_malformed_revision revision e =
  match revision with
  | Some n when n > 1 ->
      raise
        (Pdf.PDFError
          (Printf.sprintf
             "Cannot read revision %i: it is malformed, and only the latest revision of a malformed file can be reconstructed. Error was %s"
             n (Printexc.to_string e)))
  | _ -> ()

let read_pdf revision upw opw opt i =
  let r =
    if !debug_always_treat_malformed then
      begin
        refuse_malformed_revision revision (Pdf.PDFError "debug_always_treat_malformed");
        try read_malformed_pdf upw opw i with
          e -> report_read_error i e e
      end
    else
      try
        let r = read_pdf ?revision upw opw opt i in
          (* Experiment: Try to read pagetree. Triggers malformed file read if can't.
             Helps with reading lots of files with malformed xref tables.
             Improvement: detect the malformed tables properly. *)
          (* Update: only do this when no object streams. The malformed file
             reader can't cope with objstms (none can) and it messes up the
             retrieval of inencryption information in cpdf -info for files
             which require a password even to read an object stream. *)
          if Hashtbl.length r.Pdf.objects.Pdf.object_stream_ids = 0 then ignore (Pdf.page_count r);
          r
      with
      | Pdf.PDFError s as e
          when String.length s >= 10 && String.sub s 0 10 = "Encryption" ->
          (* If it failed due to encryption not supported or user password not
          right, the error should be passed up - it's not a malformed file. *)
          raise e
      | Pdf.PDFError "Requested revision does not exist." as e ->
          raise e
      | BadRevision ->
          raise (Pdf.PDFError "Revision number too low when reading PDF")
      | Revisions n ->
          raise (Revisions n)
      | e ->
          if !error_on_malformed then raise e else
            begin
              refuse_malformed_revision revision e;
              Pdfe.log (Printf.sprintf "Because of error %s, will read as malformed.\n" (Printexc.to_string e));
              try
                let r = read_malformed_pdf upw opw i in
                (* As above, but this time it triggers checks for cyclic page trees etc. *)
                ignore (Pdf.page_count r);
                (* If the operation is Revisions, return 1. *)
                if revision = Some ~-1 then raise (Revisions 1);
                r
              with e' ->
                report_read_error i e e'
             end
  in
    if !read_debug then Pdf.debug_whole_pdf r;
    r

(* Read a PDF into memory, including its streams. *)
let pdf_of_channel ?revision ?(source = "channel") upw opw ch =
  read_pdf revision upw opw true (input_of_channel ~source ch) 

(* Same, but delay reading of streams. *)
let pdf_of_channel_lazy ?revision ?(source = "channel") upw opw ch =
  read_pdf revision upw opw false (input_of_channel ~source ch)

(* Similarly for inputs. *)
let pdf_of_input ?revision upw opw i =
  read_pdf revision upw opw true i

(* And lazy on inputs. *)
let pdf_of_input_lazy ?revision upw opw i =
  read_pdf revision upw opw false i

(* Read a whole PDF file into memory. Closes file. *)
let pdf_of_file ?revision upw opw f =
  try 
    let fh = open_in_bin f in
      let pdf = pdf_of_channel ?revision ~source:f upw opw fh in
        close_in fh;
        pdf
  with
    | (Pdf.PDFError _) as e -> raise e
    | Sys_error str -> raise (Pdf.PDFError str)



let what_encryption pdf =
  if Pdfcrypt.is_encrypted pdf then
    let crypt, _, _, _, _, _, _ = Pdfcrypt.get_encryption_values pdf in
      match crypt with
      | Pdfcryptprimitives.ARC4 (40, _) -> Some (Pdfcrypt.PDF40bit)
      | Pdfcryptprimitives.ARC4 (128, _) -> Some (Pdfcrypt.PDF128bit)
      | Pdfcryptprimitives.AESV2 | Pdfcryptprimitives.AESV3 _ ->
          let metadata =
            match Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict with
            | Some encrypt_dict ->
                begin match
                  Pdf.lookup_direct pdf "/EncryptMetadata" encrypt_dict
                with
                | Some (Pdf.Boolean false) -> false
                | _ -> true
                end
            | _ -> assert false
          in
            begin match crypt with
            | Pdfcryptprimitives.AESV2 -> Some (Pdfcrypt.AES128bit metadata)
            | Pdfcryptprimitives.AESV3 false -> Some (Pdfcrypt.AES256bit metadata)
            | Pdfcryptprimitives.AESV3 true -> Some (Pdfcrypt.AES256bitISO metadata)
            | _ -> assert false
            end
      | _ -> None
  else
    None

let permissions pdf =
  if Pdfcrypt.is_encrypted pdf then
    let _, _, _, p, _, _, _ = Pdfcrypt.get_encryption_values pdf in
      Pdfcrypt.banlist_of_p p
  else
    []
