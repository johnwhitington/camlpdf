open Pdfutil
open Pdfio

(* If set, extra debug information will be printed to screen *)
let write_debug = ref false

(* The file header. *)
let header pdf =
  Printf.sprintf "%%PDF-%i.%i\n%%\128\129\130\131\n" pdf.Pdf.major pdf.Pdf.minor

(* Write the cross-reference table to a channel. *)
let output_string_of_xref i n =
  let s = string_of_int n in
    let l = String.length s in
      for x = 0 to 10 - l - 1 do i.output_char '0' done;
      i.output_string s;
      i.output_string " 00000 n \n" 

let write_xrefs xrefs i =
  i.output_string "xref\n";
  i.output_string "0 ";
  i.output_string (string_of_int (length xrefs + 1));
  i.output_string " \n";
  i.output_string "0000000000 65535 f \n";
  iter (output_string_of_xref i) xrefs

(* Convert a string to one suitable for output. *)
let b = Buffer.create 30

let make_pdf_string s =
  Buffer.clear b;
  Buffer.add_char b '(';
  String.iter
    (function
       | ('(' | ')' | '\\') as c -> Buffer.add_char b '\\'; Buffer.add_char b c
       | '\n' -> Buffer.add_char b '\\'; Buffer.add_char b 'n'
       | '\r' -> Buffer.add_char b '\\'; Buffer.add_char b 'r'
       | '\t' -> Buffer.add_char b '\\'; Buffer.add_char b 't'
       | '\b' -> Buffer.add_char b '\\'; Buffer.add_char b 'b'
       | '\012' -> Buffer.add_char b '\\'; Buffer.add_char b 'f'
       | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b ')';
  Buffer.contents b

let make_hex_pdf_string s =
  Buffer.clear b;
  Buffer.add_char b '<';
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (int_of_char c))) s;
  Buffer.add_char b '>';
  Buffer.contents b

(* We have two kinds of flat data to write: Strings and streams (we cannot
represent streams as strings, since there is a langauge limit on the length of
strings. *)
type writeout =
  | WString of string
  | WStream of Pdf.stream

(* Format a real number.

We want real numbers with no exponents (format compliance), and no trailing
zeroes (compactness). Whole numbers are written as integers. Those outside the
range of an OCaml int (on any platform: numbers beyond it are read as floats so
that they are preserved) cannot go through int_of_float, which would overflow,
so are written out in full with "%.0f", which is exact. The same is done for
any other number which "%.12g" would give an exponent. PDF has no syntax for
NaN or infinity, so NaN is written as 0, and an infinity as the largest real
allowed by the implementation limits of the PDF standard. *)

let max_int_float = float_of_int max_int (* 2^62 or 2^30: exactly representable *)
let min_int_float = float_of_int min_int

let pdf_max_real = 3.403e38

external format_float: string -> float -> string
  = "caml_format_float"

(* The same as string_of_int, but faster, since string_of_int goes through C's
sprintf. min_int, which has no positive counterpart, is left to string_of_int. *)
let format_int n =
  if n = min_int then string_of_int n else
    let a = if n < 0 then ~-n else n in
    let rec digits a k = if a < 10 then k else digits (a / 10) (k + 1) in
    let sign = if n < 0 then 1 else 0 in
    let len = sign + digits a 1 in
    let b = Bytes.create len in
    let a = ref a in
      for j = len - 1 downto sign do
        Bytes.set b j (Char.unsafe_chr (48 + !a mod 10));
        a := !a / 10
      done;
      if sign = 1 then Bytes.set b 0 '-';
      Bytes.unsafe_to_string b

(* A fast path for "%.12g", which is slow, giving exactly the same result. For
a non-integer x with |x| >= 0.0001, find the least k >= 1 such that m / 10^k = x,
where m is the integer nearest to |x| * 10^k, and m has at most twelve digits.
Since m and 10^k are exactly representable and division is correctly rounded, x
is then the double nearest to m * 10^-k, so within a relative 2^-53 of it. That
is far closer than the spacing of twelve-digit decimals, so "%.12g", which rounds
x to twelve significant digits, gives exactly m * 10^-k: the digits of m with a
point inserted k places from the right. Since k is the least, the last digit is
not zero, and since x is not an integer, m * 10^-k is not either. No exponent
appears, since 0.0001 <= m * 10^-k < 10^11. On a platform with a smaller int,
m is limited to below max_int. If there is no such k, the caller uses "%.12g". *)

let fast_format_limit = Float.min 1e12 max_int_float

let fast_format_pow10 = Array.init 12 (fun k -> float_of_string ("1e" ^ string_of_int k))

(* Find k, or return 0 if there is none. ax is |x|. *)
let rec fast_format_places ax k =
  if k > 11 then 0 else
    let p = fast_format_pow10.(k) in
    let m = Float.round (ax *. p) in
      if m >= fast_format_limit then 0
      else if m /. p = ax then k
      else fast_format_places ax (k + 1)

let fast_format x k =
  let ax = Float.abs x in
  let m = int_of_float (Float.round (ax *. fast_format_pow10.(k))) in
  let intpart = ref m in
    for _ = 1 to k do intpart := !intpart / 10 done;
    let istr = format_int !intpart in
    let sign = if x < 0. then 1 else 0 in
    let li = String.length istr in
    let b = Bytes.create (sign + li + 1 + k) in
      if sign = 1 then Bytes.set b 0 '-';
      Bytes.blit_string istr 0 b sign li;
      Bytes.set b (sign + li) '.';
      let f = ref m in
        for j = k - 1 downto 0 do
          Bytes.set b (sign + li + 1 + j) (Char.unsafe_chr (48 + !f mod 10));
          f := !f / 10
        done;
        Bytes.unsafe_to_string b

let format_finite_real x =
  if Float.is_integer x then
    if x >= min_int_float && x < max_int_float
      then format_int (int_of_float x)
      else format_float "%.0f" x
  else
    if x < 0.0001 && x > -. 0.0001 then format_float "%f" x else
      match fast_format_places (Float.abs x) 1 with
      | 0 ->
          let s = format_float "%.12g" x in
            if String.contains s 'e' then format_float "%.0f" x else s
      | k -> fast_format x k

let format_real x =
  match classify_float x with
  | FP_nan -> "0"
  | FP_infinite -> format_finite_real (if x > 0. then pdf_max_real else -. pdf_max_real)
  | FP_normal | FP_subnormal | FP_zero -> format_finite_real x

(* Character codes in a name < 33 or > 126 are replaced with hashed combinations
(e.g #20 for space). If the name contains the null character, a warning is printed. *)
let hexchar = function
  | 0 -> '0' | 1 -> '1' | 2 -> '2' | 3 -> '3' | 4 -> '4' | 5 -> '5' | 6 -> '6'
  | 7 -> '7' | 8 -> '8' | 9 -> '9' | 10 -> 'A' | 11 -> 'B' | 12 -> 'C'
  | 13 -> 'D' | 14 -> 'E' | 15 -> 'F'
  | _ -> raise (Failure "hexchar")

let make_pdf_name_inner b s =
  for x = 1 to String.length s - 1 do (* skip / *)
    match String.get s x with
    | '\000' ->
      Pdfe.log (Printf.sprintf "Warning: name %S contains the null character\n" s);
      Buffer.add_string b "#00"
    | h when h < '\033' || h > '\126' || Pdf.is_delimiter h || h = '#' ->
      Buffer.add_char b '#';
      Buffer.add_char b (hexchar ((int_of_char h) / 16));
      Buffer.add_char b (hexchar ((int_of_char h) mod 16));
    | h ->
      Buffer.add_char b h
  done

(* See if a name needs altering by [make_pdf_name_inner]. We ignore the first
character, since a '/' is a delimter, and this is fine... *)
let rec needs_processing_inner s p l =
  (p <= l - 1) &&
    (match String.unsafe_get s p with
    | x when x < '\033' || x > '\126' || Pdf.is_delimiter x || x = '#' -> true
    | _ -> needs_processing_inner s (p + 1) l)

let needs_processing s =
  let l = String.length s in
    if l < 2 then false else
      needs_processing_inner s 1 l

let b = Buffer.create 30

let make_pdf_name n =
  if String.length n = 0 || String.unsafe_get n 0 <> '/' then
    begin
      Pdfe.log (Printf.sprintf "warning: bad name |%s|\n" n);
      "/"
    end
  else
    if needs_processing n then
      begin
        Buffer.clear b;
        Buffer.add_char b '/';
        make_pdf_name_inner b n;
        Buffer.contents b
      end
    else
      n

(* Calculate a strings and streams representing the given pdf datatype instance,
assuming it has no unresolved indirect references. If [renumber] is given, each
reference [n] is written as [renumber n] (see [Pdf.renumber_in_place]). *)
let rec strings_of_array ?(hex=false) ?renumber f changetable = function
  | [] -> ()
  | [x] -> strings_of_pdf ~hex ?renumber f changetable x
  | h::(h'::_ as tail) ->
      strings_of_pdf ~hex ?renumber f changetable h;
      begin match h' with
        Pdf.Name _ | Pdf.String _ | Pdf.Array _ | Pdf.Dictionary _ -> ()
      | _ ->
          match h with
            Pdf.String _ | Pdf.Array _ | Pdf.Dictionary _ -> ()
          | _ -> f (WString " ")
      end;
      strings_of_array ~hex ?renumber f changetable tail

and strings_of_dictionary ?(hex=false) ?renumber f changetable = function
  | [] -> ()
  | [(k, v)] ->
      f (WString (make_pdf_name k));
      begin match v with
        Pdf.Name _ | Pdf.String _ | Pdf.Array _ | Pdf.Dictionary _ -> ()
      | _ -> f (WString " ")
      end;
      strings_of_pdf ~hex:(hex && k = "/ID") ?renumber f changetable v
  | (k, v)::t ->
      f (WString (make_pdf_name k));
      begin match v with
        Pdf.Name _ | Pdf.String _ | Pdf.Array _ | Pdf.Dictionary _ -> ()
      | _ -> f (WString " ")
      end;
      strings_of_pdf ~hex:(hex && k = "/ID") ?renumber f changetable v;
      strings_of_dictionary ~hex ?renumber f changetable t

and strings_of_pdf ?(hex=false) ?renumber f changetable = function
  | Pdf.Null ->  f (WString "null")
  | Pdf.Boolean b -> f (WString (string_of_bool b))
  | Pdf.Integer n ->  f (WString (format_int n))
  | Pdf.Real r -> f (WString (format_real r))
  | Pdf.String s ->
      if hex
        then f (WString (make_hex_pdf_string s))
        else f (WString (make_pdf_string s))
  | Pdf.Name n -> f (WString (make_pdf_name n))
  | Pdf.Array elts ->
      f (WString "[");
      strings_of_array ~hex ?renumber f changetable elts;
      f (WString "]");
  | Pdf.Dictionary entries ->
      f (WString "<<");
      strings_of_dictionary ~hex ?renumber f changetable entries;
      f (WString ">>");
  | Pdf.Stream {contents = (dict, Pdf.ToGet t)}
    when (match Pdf.crypt_of_toget t with Pdf.ToDecrypt _ -> true | _ -> false) ->
      (* A stream still to be decrypted. Decryption can change its length (AES
      removes an initialisation vector and padding), so the /Length in the
      dictionary would be wrong. Decrypt a copy, which corrects the /Length,
      so that the document doesn't keep the decrypted data. *)
      let copy = Pdf.Stream (ref (dict, Pdf.ToGet t)) in
        Pdf.getstream copy;
        strings_of_pdf ~hex ?renumber f changetable copy
  | Pdf.Stream {contents = (dict, data)} ->
      strings_of_pdf ~hex ?renumber f changetable dict;
      f (WString "\010stream\010");
      f (WStream data);
      f (WString "\010endstream");
  | Pdf.Indirect n ->
      match renumber with
      | Some r ->
          begin match r n with
          | Pdf.Indirect n' -> f (WString (format_int n')); f (WString " 0 R")
          | o -> strings_of_pdf ~hex f changetable o
          end
      | None ->
      begin match Hashtbl.find changetable n with
      | n' ->
          f (WString (format_int n'));
          f (WString " 0 R")
      | exception Not_found ->
          (* An empty change table means no renumbering. Otherwise it maps
          every object in the file, so [n] does not exist: the reference is
          null. Keeping [n] might make it point to whichever object has been
          renumbered to [n]. *)
          if Hashtbl.length changetable = 0
            then (f (WString (format_int n)); f (WString " 0 R"))
            else f (WString "null")
      end

(* Produce a single string from a PDF object. *)
let b = Buffer.create 100

let string_of_pdf s =
  Buffer.clear b;
  strings_of_pdf
    (function (WString x) -> Buffer.add_string b x |  _ -> ())
    (Hashtbl.create 0)
    s;
  Buffer.contents b

let string_of_pdf_including_data s =
  begin match s with Pdf.Stream _ -> Pdf.getstream s | _ -> () end;
  Buffer.clear b;
  strings_of_pdf
    (function
     | WString x -> Buffer.add_string b x
     | WStream stream ->
         match stream with
         | Got data -> Buffer.add_string b (string_of_bytes data)
         | ToGet _ -> Printf.printf "WARNING: toget in string_of_pdf_including_data\n")
    (Hashtbl.create 0)
    s;
  Buffer.contents b

(* Inter-module recursion, for debug *)
let _ = Pdfcrypt.string_of_pdf := string_of_pdf
let _ = Pdfcodec.string_of_pdf := string_of_pdf
let _ = Pdf.string_of_pdf := string_of_pdf

let debug_whole_pdf pdf =
  Pdfe.log (Printf.sprintf "trailerdict = %s\n" (string_of_pdf pdf.Pdf.trailerdict));
  Pdf.objiter (fun i o -> Pdfe.log (Printf.sprintf "%i = %s\n" i (string_of_pdf o))) pdf

let strings_of_pdf_object f (_, pdfobject) n' changetable =
  f (WString (format_int n'));
  f (WString " 0 obj\n");
  strings_of_pdf f changetable pdfobject;
  f (WString "\nendobj\n")

(* Output a stream. *)
let output_stream o s =
  Pdf.getstream s;
  match s with
  | Pdf.Stream {contents = _, Pdf.Got arr} ->
      if bytes_size arr > 0 then
        getinit o arr 0 (bytes_size arr)
  | _ -> raise (Pdf.PDFError "output_stream")

(* Encrypting a PDF while writing *)
type encryption_method =
  | PDF40bit
  | PDF128bit
  | AES128bit of bool (* true = encrypt metadata, false = don't. *)
  | AES256bit of bool (* as above *)
  | AES256bitISO of bool (* as above *)
  | AlreadyEncrypted (* Used as a flag to prevent garbage collection *)

type encryption = 
  {encryption_method : encryption_method;
   owner_password : string;
   user_password : string;
   permissions : Pdfcrypt.permission list}

let crypt_if_necessary pdf = function
  | None -> pdf
  | Some enc ->
      let f =
        match enc.encryption_method with
        | PDF40bit -> Pdfcrypt.encrypt_pdf_40bit
        | PDF128bit -> Pdfcrypt.encrypt_pdf_128bit
        | AES128bit em -> Pdfcrypt.encrypt_pdf_AES em
        | AES256bit em -> Pdfcrypt.encrypt_pdf_AES256 em
        | AES256bitISO em -> Pdfcrypt.encrypt_pdf_AES256ISO em
        | AlreadyEncrypted -> fun _ _ _ pdf -> pdf
      in
        f enc.user_password enc.owner_password enc.permissions pdf

let flatten_W o = function
 | WString s -> o.output_string s
 | WStream data -> output_stream o (Pdf.Stream {contents = Pdf.Null, data})

(* Low-level functions used by Pdflinearize, which lays out a file itself and
so must know exactly how many bytes each object will occupy. *)
let file_header = header

let output_object o changetable n obj =
  strings_of_pdf_object (flatten_W o) (n, obj) n changetable

let object_length changetable n obj =
  let l = ref 0 in
    strings_of_pdf_object
      (function
       | WString s -> l += String.length s
       | WStream (Pdf.Got data) -> l += bytes_size data
       | WStream (Pdf.ToGet t) ->
           (* Streams still to be decrypted were decrypted (as a copy) by
           strings_of_pdf, so this is the length to be copied. *)
           l += Pdf.length_of_toget t)
      (n, obj) n changetable;
    !l

let string_of_trailerdict changetable d =
  let b = Buffer.create 256 in
    strings_of_pdf
      ~hex:true
      (function WString s -> Buffer.add_string b s | WStream _ -> ())
      changetable d;
    Buffer.contents b

(* Functions for object streams. NB no attempt is made to catch objects which
shouldn't be in a stream - this is the responsibility of the caller. *)
let bake_object_streams ?deferred compress pdf numbers =
  let objstms =
  map
    (fun (tostream, objects) ->
       let data, first =
         (* The objects, each followed by a space, are written straight into
         one buffer, noting where each begins. The header of object numbers
         and offsets goes before them. *)
         let body = Buffer.create 32000 in
         let write_string = function WString x -> Buffer.add_string body x | _ -> () in
         let no_changes = Hashtbl.create 0 in
         let byte_offsets =
           map
             (fun x ->
                let offset = Buffer.length body in
                  strings_of_pdf
                    ?renumber:deferred write_string no_changes (Pdf.lookup_obj pdf x);
                  Buffer.add_char body ' ';
                  offset)
             objects
         in
           iter (Pdf.removeobj pdf) objects;
           let header = Buffer.create (16 * length objects) in
             iter2
               (fun o boff ->
                  Buffer.add_string header (format_int o);
                  Buffer.add_char header ' ';
                  Buffer.add_string header (format_int boff);
                  Buffer.add_char header ' ')
               objects
               byte_offsets;
             let first = Buffer.length header in
             let data = mkbytes (first + Buffer.length body) in
               begin match Pdfio.caml_bytes_view data with
               | Some b ->
                   Buffer.blit header 0 b 0 first;
                   Buffer.blit body 0 b first (Buffer.length body)
               | None ->
                   let put buf off =
                     for k = 0 to Buffer.length buf - 1 do
                       bset_unsafe data (off + k) (int_of_char (Buffer.nth buf k))
                     done
                   in
                     put header 0;
                     put body first
               end;
               (data, first)
       in
         let dict =
           Pdf.Dictionary
             [("/Type", Pdf.Name "/ObjStm");
              ("/Length", Pdf.Integer (bytes_size data));
              ("/N", Pdf.Integer (length objects));
              ("/First", Pdf.Integer first)]
         in
           let obj = Pdf.Stream {contents = (dict, Pdf.Got data)} in
             Pdf.addobj_given_num pdf (tostream, obj);
             obj)
    numbers
  in
    (* The streams are compressed in place, after all have been added. *)
    if compress then Pdfcodec.encode_pdfstreams ~only_if_smaller:true pdf Pdfcodec.Flate objstms

(* Modify PDF to reinstate object streams from the saved hints. Then returns
the xref stream. Hints are now invalid, of course. Numbering scheme:
1...n   object streams
n+1...m objects in object streams
m+1...p objects not in object streams
p+1 xref stream *)
let reinstate_object_streams compress we_will_be_encrypting pdf =
  (* Adobe Reader can't cope with the document catalog being in a stream in an
  encrypted file, despite the ISO standard clearly allowing it. Make sure that,
  if we're encrypting, we remove any existing hint *)
  if we_will_be_encrypting then
    Hashtbl.remove pdf.Pdf.objects.Pdf.object_stream_ids pdf.Pdf.root;
  (* Build stream_objnum (streamnum, objects_for_this_stream) pairs. Take
  account of missing objects! *)
  let objects_for_streams =
    let table = null_hash ()
    and keys = null_hash () in
      Hashtbl.iter
        (fun objnum instream ->
           if not (Hashtbl.mem keys instream) then
             Hashtbl.add keys instream ();
           Hashtbl.add table instream objnum)
        pdf.Pdf.objects.Pdf.object_stream_ids;
      let lists = ref [] in
        Hashtbl.iter
          (fun instream _ ->
            lists =| (instream, Hashtbl.find_all table instream))
          keys;
      !lists
  in
  (* The nonstream objects are any not included in the objects_for_streams *)
  let nonstream_objects =
    let all_in_stream = null_hash () in
      iter
        (fun x -> Hashtbl.add all_in_stream x ())
        (flatten (map snd objects_for_streams));
      option_map
        (fun x -> if not (Hashtbl.mem all_in_stream x) then Some x else None)
        (Pdf.objnumbers pdf)
  in
  (* Now renumber the PDF such that we have (1...n, [n + 1....m]) used for the
  and renumber the nonstream objects to (m + 1).... Also renumber
  objects_for_streams and nonstream_objects *)
  let n = length objects_for_streams in
  let m = n + sum (map length (map snd objects_for_streams)) in
  let changetable = null_hash () in
  (* Add all the objects_for_streams *)
  iter2
    (Hashtbl.add changetable)
    (map fst objects_for_streams)
    (indx objects_for_streams);
  (* Add all the changes for the objects within streams *)
  let x = flatten (map snd objects_for_streams) in
    iter2 (Hashtbl.add changetable) x (indxn (n + 1) x);
  (* Add all the changes for the nonstream objects *)
  iter2
    (Hashtbl.add changetable)
    nonstream_objects
    (indxn (m + 1) nonstream_objects);
  (* The objects going into streams are renumbered as they are written, by
  [bake_object_streams], rather than copied by renumbering first. Nothing else
  sees them in between, and they are removed once written. *)
  let deferred =
    let instream = null_hash () in
      iter (fun (_, objs) -> iter (fun o -> Hashtbl.replace instream o ()) objs) objects_for_streams;
      Pdf.renumber_in_place ~defer:(Hashtbl.mem instream) changetable pdf
  in
  (* Apply the changes to objects_for_streams *)
  let renumbered_objects_for_streams =
    combine
      (indx (map (Hashtbl.find changetable) (map fst objects_for_streams)))
      (map_lol (Hashtbl.find changetable) (map snd objects_for_streams))
  in
  (* Now build the object streams and bake them into the PDF *)
  bake_object_streams ~deferred compress pdf renumbered_objects_for_streams;
  renumbered_objects_for_streams

(* Build the xref stream from collected data. The input xref positions 1..n and
m+1...p. We build xreferences to

a) The 1...n ones from xrefs
b) The n+1...m ones from renumbered_objects_for_streams
c) The m+1...p ones from xrefs

This stream is then returned - it will be written as object p + 1.  *)

(* Maximum bytes required to represent the numbers in a list *)
let max_bytes_required l =
  if l = [] then raise (Failure "max_bytes_required") else
    let r = ref (fold_left max min_int l)
    and b = ref 0 in
      while let v = !r > 0 in r := !r lsr 8; v do b += 1 done;
      max 1 !b

(* Output nbytes bytes from x, highest byte first to the list reference given *)
let output_bytes nbytes x o =
  for pos = nbytes - 1 downto 0 do
    o.output_byte ((x land (255 lsl (pos * 8))) lsr (pos * 8))
  done

let make_xref_stream pdf xrefs renumbered_objects_for_streams xrefstart =
  let entries = ref [(0, 0, 65535)] in
    (* 1...n ones from xrefs *)
    let type1s, type1s_tranche2 =
      cleave xrefs (length renumbered_objects_for_streams)
    in
      entries =@ rev (map (fun x -> (1, x, 0)) type1s);
      (* n+1...m ones from renumbered_objects_for_streams *)
      iter
        (fun (snum, objnums) ->
           entries =@ rev (map (fun i -> (2, snum, i)) (indx0 objnums)))
        renumbered_objects_for_streams;
      (* m+1...p ones from xrefs *)
      entries =@ rev (map (fun x -> (1, x, 0)) type1s_tranche2);
      (* The xref stream itself, written at [xrefstart] as the next object. *)
      entries =| (1, xrefstart, 0);
      let w1 = max_bytes_required (map (fun (x, _, _) -> x) !entries)
      and w2 = max_bytes_required (map (fun (_, x, _) -> x) !entries)
      and w3 = max_bytes_required (map (fun (_, _, x) -> x) !entries) in
        let data =
          let o, bytes = Pdfio.input_output_of_bytes 4096 in
            iter
              (function (typ, a, b) ->
                 output_bytes w1 typ o;
                 output_bytes w2 a o;
                 output_bytes w3 b o)
              (rev !entries);
            Pdfio.extract_bytes_from_input_output o bytes
        in
          let dict =
            Pdf.Dictionary
              (fold_right
                 (fun (k, v) d -> add k v d)
                 [("/Type", Pdf.Name "/XRef");
                  ("/Root", Pdf.Indirect pdf.Pdf.root);
                  ("/Size", Pdf.Integer (length !entries));
                  ("/W",
                    Pdf.Array [Pdf.Integer w1; Pdf.Integer w2; Pdf.Integer w3]);
                  ("/Length", Pdf.Integer (bytes_size data))]
                 (match pdf.Pdf.trailerdict with
                    Pdf.Dictionary d -> d
                  | _ -> []))
          in
            let xrefstream = Pdf.Stream {contents = (dict, Pdf.Got data)} in
              Pdfcodec.encode_pdfstream
                ~only_if_smaller:true
                pdf
                Pdfcodec.Flate
                ~predictor:Pdfcodec.PNGUp
                ~predictor_columns:(w1 + w2 + w3)
                xrefstream;
              xrefstream

(* Build hints for object streams from nothing, optionally preserving existing
streams. *)
let generate_object_stream_hints we_will_be_encrypting pdf preserve_existing =
  if not preserve_existing then
    Hashtbl.clear pdf.Pdf.objects.Pdf.object_stream_ids;
  (* Adobe Reader can't cope with the document catalog being in a stream in an
  encrypted file, despite the ISO standard clearly allowing it. Make sure that,
  if we're encrypting, we remove any existing hint *)
  if we_will_be_encrypting then
    Hashtbl.remove pdf.Pdf.objects.Pdf.object_stream_ids pdf.Pdf.root;
  let biggest_hint =
    max
      (fold_left
         max
         min_int
         (map snd (list_of_hashtbl pdf.Pdf.objects.Pdf.object_stream_ids)))
      0
  in
    let possibles =
      option_map
        (fun x ->
           if not (Hashtbl.mem pdf.Pdf.objects.Pdf.object_stream_ids x)
             then Some x
             else None)
        (Pdf.objnumbers pdf)
    in
      let for_streams, indirect_lengths =
        let indirect_lengths = null_hash () in
          (option_map
            (fun x ->
               match Pdf.lookup_obj pdf x with
               | Pdf.Stream {contents = (Pdf.Dictionary d, _)} ->
                   begin
                     begin match lookup "/Length" d with
                     | Some (Pdf.Indirect i) ->
                         Hashtbl.add indirect_lengths i ()
                     | _ -> ()
                     end;
                     None
                   end
               | _ -> Some x)
            possibles,
            indirect_lengths)
      in
        (* Remove indirect lengths and catalog. *)
        let final =
          option_map
            (fun x ->
              if
                Hashtbl.mem indirect_lengths x ||
                (x = pdf.Pdf.root && we_will_be_encrypting)
              then
                None
              else
                Some x)
            for_streams
        in
          let groups = splitinto 250 (sort compare final) in
            iter2
              (fun items groupnum ->
                 iter
                   (fun i ->
                      Hashtbl.add
                        pdf.Pdf.objects.Pdf.object_stream_ids i groupnum)
                   items)
              groups
              (indxn (biggest_hint + 1) groups)

(* Used when recrypting *)
let dummy_encryption =
  {encryption_method = AlreadyEncrypted;
   owner_password = "";
   user_password = "";
   permissions = []}

(* Updating a PDF by appending. *)
(* NB. Acrobat, contra the PDF spec, doesn't seem to care about generation numbers.
   It outputs a 0000000000 65535 f line, then lines for the updated/added
   objects. So we follow this model for now, since it's simpler.

   (Actually, the spec says the 0000000000 65535 f line shouldn't exist
   either, but there we are.)

   Edit: we noted this for updated object. Perhaps generation numbers do
   matter for deleted and then re-created objects, but we can't quite see
   why.

   (Suggestion: generation numbers have no use in modern PDF)

   See also https://github.com/pdf-association/pdf-issues/issues/465 *)

(* maxobjnum not robust to deletions, so we calculate our own. *)

let find_maxobjnum pdf =
  let m = ref min_int in
    Pdf.objiter (fun n _ -> if n > !m then m :=n) pdf;
    !m

let pdf_to_output_updating ?(recrypt = None) encrypt mk_id pdf o =
  if pdf.Pdf.revision_read <> 1 then raise (Pdf.PDFError "cannot update a file read with revision > 1") else
  (* The update's /Prev must point to the file's last cross-reference section.
  A document not read from a file's cross-reference sections (one which was
  created, merged, or reconstructed from a malformed file) has none, and an
  update to it would be corrupt. *)
  if pdf.Pdf.first_xref = 0 then raise (Pdf.PDFError "cannot update a document which was not read from a well-formed file") else
  let encrypt =
    match recrypt with None -> encrypt | Some _ -> Some dummy_encryption
  in
  let pdf =
    match recrypt with None -> pdf | Some pw -> Pdfcrypt.recrypt_pdf ~renumber:false pdf pw
  in
  let pdf = crypt_if_necessary pdf encrypt in
  let xrefs = ref [] in
  let original_length = o.out_channel_length () in
  let newobjs = null_hash () in
  let deletedobjs = null_hash () in
  (* The log is kept newest first, so replay it oldest first, so that the
  latest event for each object number wins. *)
  iter
    (function
     | (n, Pdf.Altered) ->
         Hashtbl.replace newobjs n ();
         Hashtbl.remove deletedobjs n;
     | (n, Pdf.Deleted) ->
         Hashtbl.replace deletedobjs n ();
         Hashtbl.remove newobjs n)
    (rev pdf.Pdf.objects.log);
  let reconciled_events =
    sort compare
      (map (fun (x, ()) -> (x, false)) (list_of_hashtbl newobjs) @
       map (fun (x, ()) -> (x, true)) (list_of_hashtbl deletedobjs))
  in
  (* An object left unchanged is found through the earlier cross-reference
  sections. If it is in an object stream, that stream is found by its number
  through the latest section, so the update must not write or free that number
  while such an object remains. *)
  Hashtbl.iter
    (fun objnum streamnum ->
       if
         (Hashtbl.mem newobjs streamnum || Hashtbl.mem deletedobjs streamnum)
         && not (Hashtbl.mem newobjs objnum || Hashtbl.mem deletedobjs objnum)
         && Pdf.lookup_obj pdf objnum <> Pdf.Null
       then
         raise
           (Pdf.PDFError
             (Printf.sprintf
                "cannot update: object %i is unchanged, but the update would replace or delete object stream %i which holds it"
                objnum streamnum)))
    pdf.Pdf.objects.Pdf.object_stream_ids;
  (* /Size must cover every object number in the file, in this section and in
  earlier ones. Pdf.objects.maxobjnum is never lowered by deletions, so covers
  the objects read from the file. *)
  let size =
    1 + fold_left max (max (find_maxobjnum pdf) pdf.Pdf.objects.Pdf.maxobjnum)
          (map fst reconciled_events)
  in
  let final_newobjs = map fst (keep (function (_, false) -> true | _ -> false) reconciled_events) in
  (*Printf.printf "reconciled event log:\n"; iter (fun (n, d) -> Printf.printf "%i %b\n" n d) reconciled_events;*)
  iter
    (fun (ob, p) ->
       (*Printf.printf "Adding %i %i to xrefs\n" ob (o.pos_out ());*)
       xrefs =| (ob, o.pos_out ());
       strings_of_pdf_object (flatten_W o) (ob, p) ob (null_hash ()))
    (combine final_newobjs (map (Pdf.lookup_obj pdf) final_newobjs));
  let xrefstart = o.pos_out () in
  o.output_string "xref\n";
  o.output_string "0 1 \n";
  o.output_string "0000000000 65535 f \n";
  (* Pairs of (objnum, bool) --> list of (objnum, bool list) pairs. *)
  let rec make_sections a dn = function
    | [] -> rev (map (fun (b, l) -> (b, rev l)) a)
    | (n, b)::r ->
        match a with
        | [] ->
            make_sections [(n, [b])] 1 r
        | (n', bl)::ar ->
            if n = n' + dn
              then make_sections ((n', b::bl)::ar) (dn + 1) r
              else make_sections ((n, [b])::(n', bl)::ar) 1 r
  in
  (*Printf.printf "Sections: \n";
  iter
    (fun (n, l) ->
       Printf.printf "%i: " n;
       iter (Printf.printf "%b ") l;
       Printf.printf "\n")
    (make_sections [] 1 reconciled_events);*)
  iter
    (fun (n, l) ->
      o.output_string (Printf.sprintf "%i %i \n" n (length l));
      let n = ref n in
      iter
        (function
         | true ->
             o.output_string "0000000000 65535 f \n";
             n += 1
         | false ->
             (*Printf.printf "lookup %i\n%!" !n;*)
             output_string_of_xref o (unopt (lookup !n !xrefs) + original_length);
             n += 1)
        l)
    (make_sections [] 1 reconciled_events);
  o.output_string "trailer\n";
  let trailerdict' =
    match pdf.Pdf.trailerdict with
    | Pdf.Dictionary trailerdict ->
        Pdf.Dictionary
          (add "/Prev" (Pdf.Integer pdf.Pdf.first_xref)
            ((add "/Size" (Pdf.Integer size)
              (add "/Root" (Pdf.Indirect pdf.Pdf.root) trailerdict))))
    | _ ->
        raise
          (Pdf.PDFError
             "Pdf.pdf_to_output: Bad trailer dictionary")
  in
    strings_of_pdf ~hex:true (flatten_W o) (null_hash ()) trailerdict';
    o.output_string "\nstartxref\n";
    o.output_string (string_of_int (xrefstart + original_length));
    o.output_string "\n%%EOF\n"

(* Call [f] on each (object number, object) pair in order. Streams still to be
decrypted are decrypted a batch at a time, sharing the work among domains, and
[f] is given the decrypted copy, which is what writing would make of the stream
anyway (see strings_of_pdf). Copies are not kept, so at most a batch is held at
once. *)
let iter_decrypting_in_parallel f objects =
  let batch_bytes = 64 * 1024 * 1024 in
  let to_decrypt = function
    | Pdf.Stream {contents = (_, Pdf.ToGet t)} ->
        begin match Pdf.crypt_of_toget t with
        | Pdf.ToDecrypt _ -> Pdf.length_of_toget t
        | Pdf.NoChange -> 0
        end
    | _ -> 0
  in
  let rec take acc size = function
    | [] -> (rev acc, [])
    | l when size >= batch_bytes -> (rev acc, l)
    | ((_, p) as x)::more -> take (x::acc) (size + to_decrypt p) more
  in
  let rec loop = function
    | [] -> ()
    | objects ->
        let batch, more = take [] 0 objects in
        let batch = Array.of_list batch in
        let copies = Pdf.getstream_copies (Array.map snd batch) in
          Array.iteri (fun k (ob, _) -> f ob copies.(k)) batch;
          loop more
  in
    loop objects

(* Flatten a PDF document to an Pdfio.output. *)
let pdf_to_output
  ?(update = false)
  ?(preserve_objstm = false) ?(generate_objstm = false)
  ?(compress_objstm = true) ?(recrypt = None) encrypt mk_id pdf o
=
  if update then pdf_to_output_updating ~recrypt encrypt mk_id pdf o else
    begin
      if mk_id then Pdf.change_id pdf (string_of_float (Random.float 1.));
      let renumbered_objects_for_streams, preserve_objstm =
        if generate_objstm then
          generate_object_stream_hints
          (match encrypt with Some _ -> true | _ -> false) pdf preserve_objstm;
        if
          (preserve_objstm || generate_objstm) &&
          Hashtbl.length pdf.Pdf.objects.Pdf.object_stream_ids > 0
        then
          (reinstate_object_streams
            compress_objstm
            (match encrypt with Some _ -> true | _ ->
              match recrypt with Some _ -> true | _ -> false)
            pdf,
            true)
        else
          ([], false) (* Weren't asked to preserve, or nothing to put in streams *)
      in
        let encrypt =
          match recrypt with
            None -> encrypt
          | Some _ -> Some dummy_encryption
        in
        let pdf =
          if preserve_objstm || generate_objstm then pdf else
            begin match encrypt with
            | Some e when e.encryption_method = AlreadyEncrypted ->
                pdf (* Already been renumbered *)
            | Some _  ->
                (* Need to renumber before encrypting.
                Will remove once encryption-on-demand-on-writing is done...*)
                Pdf.renumber (Pdf.changes pdf) pdf
            | _ -> pdf
            end
        in
          let pdf =
            match recrypt with
              None -> pdf
            | Some pw ->
                Pdfcrypt.recrypt_pdf
                  ~renumber:(not (preserve_objstm || generate_objstm)) pdf pw
          in
          let pdf = crypt_if_necessary pdf encrypt in
            o.output_string (header pdf);
            let xrefs = ref []
            and objiter =
              if Pdfcrypt.is_encrypted pdf || preserve_objstm || generate_objstm
                then Pdf.objiter_inorder
                else Pdf.objiter
            and changetable =
              if Pdfcrypt.is_encrypted pdf || preserve_objstm || generate_objstm
                then Hashtbl.create 0
                else Pdf.changes pdf
            and currobjnum = ref 1
            in
              iter_decrypting_in_parallel
                (fun ob p ->
                   xrefs =| o.pos_out ();
                   strings_of_pdf_object
                     (flatten_W o) (ob, p)
                     (if preserve_objstm then ob else !currobjnum) changetable;
                   incr currobjnum)
                (let objs = ref [] in
                   objiter (fun ob p -> objs := (ob, p) :: !objs) pdf;
                   rev !objs);
              let xrefstart = o.pos_out () in
              if preserve_objstm || generate_objstm then
                begin
                  let xrefstream =
                    make_xref_stream pdf (rev !xrefs) renumbered_objects_for_streams xrefstart
                  in
                    let thisnum =
                      match Pdf.lookup_direct pdf "/Size" xrefstream with
                      | Some (Pdf.Integer i) -> i - 1
                      | _ -> failwith "bad xref stream generated\n"
                    in
                      o.output_string (string_of_int thisnum);
                      o.output_string " 0 obj\n";
                      strings_of_pdf ~hex:true (flatten_W o) changetable xrefstream;
                      o.output_string "\nendobj\n";
                      o.output_string "startxref\n";
                      o.output_string (string_of_int xrefstart);
                      o.output_string "\n%%EOF\n"
                end
              else
                begin
                  write_xrefs (rev !xrefs) o;
                  o.output_string "trailer\n";
                  let trailerdict' =
                    match pdf.Pdf.trailerdict with
                    | Pdf.Dictionary trailerdict ->
                        Pdf.Dictionary
                          (add "/Size" (Pdf.Integer (length !xrefs + 1))
                            (add "/Root" (Pdf.Indirect pdf.Pdf.root) trailerdict))
                    | _ ->
                        raise
                          (Pdf.PDFError
                             "Pdf.pdf_to_output: Bad trailer dictionary")
                  in
                    strings_of_pdf ~hex:true (flatten_W o) changetable trailerdict';
                    o.output_string "\nstartxref\n";
                    o.output_string (string_of_int xrefstart);
                    o.output_string "\n%%EOF\n"
                end
     end

(* Write a PDF to a channel. Don't use mk_id when the file is encrypted.*)
let pdf_to_channel
  ?(update = false)
  ?(preserve_objstm = false) ?(generate_objstm = false)
  ?(compress_objstm = true) ?(recrypt = None)
  encrypt mk_id pdf ch
=
  pdf_to_output
    ~update ~preserve_objstm ~generate_objstm ~compress_objstm ~recrypt
    encrypt mk_id pdf (output_of_channel ch)

(* Similarly to a named file. If mk_id is set, the /ID entry in the document's
trailer dictionary is updated using the current date and time and the filename.
Don't use mk_id when the file is encrypted. If [preserve_objstm] is set,
existing object streams will be preserved. If [generate_objstm] is set, new
ones will be generated in addition. To get totally fresh object streams, set
[preserve_objstm=false, generate_objstm=true]. *)
(* The byte offset given by the last startxref in file [f], if it can be found
near the end of the file. *)
let last_startxref f =
  let ch = open_in_bin f in
    try
      let len = in_channel_length ch in
      let n = min len 65536 in
        seek_in ch (len - n);
        let s = really_input_string ch n in
          close_in ch;
          let find_last sub stop =
            (* The last occurrence of [sub] starting before [stop] *)
            let rec loop p =
              if p < 0 then None
              else if p + String.length sub <= String.length s && String.sub s p (String.length sub) = sub then Some p
              else loop (p - 1)
            in
              loop (stop - 1)
          in
            match find_last "%%EOF" (String.length s) with
            | None -> None
            | Some eof ->
                match find_last "startxref" eof with
                | None -> None
                | Some p ->
                    let p = ref (p + 9) in
                      while !p < eof && Pdf.is_whitespace s.[!p] do incr p done;
                      let start = !p in
                        while !p < eof && s.[!p] >= '0' && s.[!p] <= '9' do incr p done;
                        if !p = start then None else
                          int_of_string_opt (String.sub s start (!p - start))
    with
      e -> close_in_noerr ch; raise e

(* Given a filename and the byte offset of a cross-reference section, return the
/Size of its trailer dictionary (or cross-reference stream dictionary). Set by
Pdfread, which has the parser for this. *)
let trailer_size_at : (string -> int -> int option) ref = ref (fun _ _ -> None)

let pdf_to_file_options
  ?(update = false)
  ?(preserve_objstm = false) ?(generate_objstm = false)
  ?(compress_objstm = true) ?(recrypt = None)
  encrypt mk_id pdf f
=
  (* An update is appended to [f], so [f] must be the file the document was
  read from, unchanged since: its last cross-reference section must be the one
  the update's /Prev will point to. *)
  if update && pdf.Pdf.first_xref <> 0 && last_startxref f <> Some pdf.Pdf.first_xref then
    raise (Pdf.PDFError ("cannot update " ^ f ^ ": it is not the file the document was read from, or has changed since"));
  (* The update's /Size must be no less than that of the section it follows,
  which may count free entries above any object now in memory. The updating
  writer takes maxobjnum as a lower bound. *)
  if update && pdf.Pdf.first_xref <> 0 then
    begin match !trailer_size_at f pdf.Pdf.first_xref with
    | Some s ->
        pdf.Pdf.objects.Pdf.maxobjnum <- max pdf.Pdf.objects.Pdf.maxobjnum (s - 1)
    | None -> ()
    end;
  if mk_id then Pdf.change_id pdf f;
  let ch =
    if update then open_out_gen [Open_binary; Open_append] 0 f else open_out_bin f
  in
    try
      pdf_to_channel
        ~update ~preserve_objstm ~generate_objstm ~compress_objstm ~recrypt
        encrypt false pdf ch;
      close_out ch
    with
      e -> close_out ch; raise e

let pdf_to_file pdf f =
  pdf_to_file_options
    ~preserve_objstm:true ~generate_objstm:false ~compress_objstm:true
    None true pdf f
