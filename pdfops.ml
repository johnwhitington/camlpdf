open Pdfutil
open Pdfio

let debug = ref false
let write_comments = ref false

(* The arguments of some graphics operators. *)
type point = {x : float; y : float}
type curve = {x1 : float; y1 : float; x2 : float; y2 : float; x3 : float; y3 : float}
type rect = {rx : float; ry : float; rw : float; rh : float}
type rgb = {red : float; green : float; blue : float}
type cmyk = {cyan : float; magenta : float; yellow : float; black : float}

(* The elements of a TJ operator, held as pairs in two arrays of the same
   length, which take much less memory than a list of objects. A pair's string
   is "" if it has none, and its kern is [no_kern] if it has none. Each string
   begins a new pair. Each kern completes the current pair, or begins a new one
   if the current pair already has a kern. Empty strings show nothing, so they
   are dropped. *)
type tj = {strings : string array; kerns : float array}

(* A PDF cannot contain an infinite number, so infinity is free to mean "no
   kern". Unlike nan, it is equal to itself, so operators can be compared with
   (=). *)
let no_kern = Float.infinity

(* Pdfwrite writes an infinite real as this, its largest real, so storing an
   infinite kern from a file as this does not change what is written. *)
let max_kern = 3.403e38

let tj_to_list {strings; kerns} =
  let r = ref [] in
    for i = Array.length strings - 1 downto 0 do
      let k = kerns.(i) in
        if k <> no_kern then r := Pdf.Real k :: !r;
        let s = strings.(i) in
          if s <> "" then r := Pdf.String s :: !r
    done;
    !r

let tj_kern = function
  | Pdf.Real r -> if r = no_kern then max_kern else r
  | Pdf.Integer i -> float_of_int i
  | _ -> assert false

let tj_of_list l =
  let rec count n kern_free = function
    | [] -> n
    | Pdf.String "" :: t -> count n kern_free t
    | Pdf.String _ :: t -> count (n + 1) true t
    | (Pdf.Real _ | Pdf.Integer _) :: t -> count (if kern_free then n else n + 1) false t
    | _ :: t -> Pdfe.log "Warning: malformed TJ element; skipping\n"; count n kern_free t
  in
  let n = count 0 false l in
  let strings = Array.make n "" and kerns = Array.make n no_kern in
  (* i is the index of the current pair: -1 before the first. *)
  let rec fill i kern_free = function
    | [] -> ()
    | Pdf.String "" :: t -> fill i kern_free t
    | Pdf.String s :: t -> strings.(i + 1) <- s; fill (i + 1) true t
    | (Pdf.Real _ | Pdf.Integer _ as k) :: t ->
        let i = if kern_free then i else i + 1 in
          kerns.(i) <- tj_kern k; fill i false t
    | _ :: t -> fill i kern_free t
  in
    fill (-1) false l;
    {strings; kerns}

(* Graphics operators. *)
type t =
  | Op_w of float (* Set line width *)
  | Op_J of int (* Set line cap *)
  | Op_j of int (* Set line join *)
  | Op_M of float (* Set mitre limit *)
  | Op_d of float list * float (* Set dash pattern (dash, phase) *)
  | Op_ri of string (* Set rendering intent. *)
  | Op_i of float (* Set flatness. *)
  | Op_gs of string (* Set graphics state from dictionary *)
  | Op_q (* Save graphics state to stack *)
  | Op_Q (* Restore graphics state from stack *)
  | Op_cm of Pdftransform.transform_matrix (*r Modify CTM by concatenation *)
  | Op_m of point (* Begin a new subpath *)
  | Op_l of point (* Append a straight segment *)
  | Op_c of curve (* Cubic bezier *)
  | Op_v of float * float * float * float (* Similar. *)
  | Op_y of float * float * float * float (* Similar. *)
  | Op_h (* Close subpath *)
  | Op_re of rect (* Append rectangle *)
  | Op_S (* Stroke a path *)
  | Op_s (* Close and stroke path *) 
  | Op_f (* Fill path, non-zero *)
  | Op_F (* Same. *)
  | Op_f' (* f* operator. Fill path, even-odd. *)
  | Op_B (* Fill and stroke path, non-zero *)
  | Op_B' (* B* operator. Fill and stroke path, even-odd *)
  | Op_b (* Close fill and stroke, non-zero *)
  | Op_b' (* b* operator. Close fill and stroke, even-odd *)
  | Op_n (* Path no-op *)
  | Op_W (* Clipping path, even-odd *)
  | Op_W' (* Clipping path, non-zero *)
  | Op_BT (* Begin a text object *)
  | Op_ET (* End a text object *)
  | Op_Tc of float (* Set character spacing *)
  | Op_Tw of float (* Set word spacing *)
  | Op_Tz of float (* Set horizontal scaling *)
  | Op_TL of float (* Set leading *)
  | Op_Tf of string * float (* Set font size *)
  | Op_Tr of int (* Set text rendering mode *)
  | Op_Ts of float (* Set text rise *)
  | Op_Td of point (* Move to next line *)
  | Op_TD of point (* Ditto, but set leading *)
  | Op_Tm of Pdftransform.transform_matrix (* Set text and line matrices *)
  | Op_T' (* T* operator. Move text to the next line *)
  | Op_Tj of string (* Show text string *)
  | Op_TJ of tj (* Show many text strings *)
  | Op_' of string (* Move to next line and show text *)
  | Op_'' of float * float * string (* Ditto, extra parameters *)
  | Op_d0 of point (* Set glyph width info *)
  | Op_d1 of float * float * float * float * float * float (* Similar *)
  | Op_CS of string (* Set colour space. *)
  | Op_cs of string (* Same for nonstroking operations *)
  | Op_SC of float list (* Set colour in current colour space. *)
  | Op_sc of float list (* Same for nonstroking operations *)
  | Op_SCN of float list (* Set colour in current colour space. *)
  | Op_scn of float list (* Same for nonstroking operations *)
  | Op_SCNName of string * float list (* A named Op_SCN *)
  | Op_scnName of string * float list (* Same for Op_scn *)
  | Op_G of float (* set gray *)
  | Op_g of float (* set gray nonstroking *)
  | Op_RG of rgb (* Set stroking colour *)
  | Op_rg of rgb (* Set painting colour *)
  | Op_K of cmyk (* Set CMYK stroking *)
  | Op_k of cmyk (* Set CMYK nonstroking *)
  | Op_sh of string (* Shading pattern *)
  | InlineImage of (Pdf.pdfobject * Pdf.pdfobject option * bytes) (* Inline image dictionary, previous decodeparams if any, data *)
  | Op_Do of string (* Introduce an XObject *)
  | Op_MP of string (* Marked content point *)
  | Op_DP of string * Pdf.pdfobject (* same with property list *)
  | Op_BMC of string (* begin marked content sequence *)
  | Op_BDC of string * Pdf.pdfobject (* same with property list *)
  | Op_EMC (* end of marked content sequence *)
  | Op_BX (* Start compatibility mode *)
  | Op_EX (* End compatibility mode *)
  | Op_Unknown of string (* Unknown operand / operator sequence *)
  | Op_Comment of string (* Comments are silently ignored when reading, but can be written for debug. *)

type lexeme =
  | Op of string
  | Obj of Pdfgenlex.t
  | PdfObj of Pdf.pdfobject
  | LexInlineImage of (Pdf.pdfobject * Pdf.pdfobject option * bytes)
  | LexComment of string
  
(* Lexing *)
let lexemes_of_op f = function
  | Op_w w -> f (Obj (Pdfgenlex.LexReal w)); f (Op "w")
  | Op_J j -> f (Obj (Pdfgenlex.LexInt j)); f (Op "J")
  | Op_j j -> f (Obj (Pdfgenlex.LexInt j)); f (Op "j")
  | Op_M m -> f (Obj (Pdfgenlex.LexReal m)); f (Op "M")
  | Op_d (fl, y) ->
      f (Obj Pdfgenlex.LexLeftSquare);
      iter (fun x -> f (Obj (Pdfgenlex.LexReal x))) fl;
      f (Obj Pdfgenlex.LexRightSquare);
      f (Obj (Pdfgenlex.LexReal y)); f (Op "d")
  | Op_ri s -> f (Obj (Pdfgenlex.LexName s)); f (Op "ri")
  | Op_i i -> f (Obj (Pdfgenlex.LexReal i)); f (Op "i")
  | Op_gs s -> f (Obj (Pdfgenlex.LexName s)); f (Op "gs")
  | Op_q -> f (Op "q")
  | Op_Q -> f (Op "Q")
  | Op_cm t ->
      f (Obj (Pdfgenlex.LexReal t.Pdftransform.a));
      f (Obj (Pdfgenlex.LexReal t.Pdftransform.b));
      f (Obj (Pdfgenlex.LexReal t.Pdftransform.c));
      f (Obj (Pdfgenlex.LexReal t.Pdftransform.d));
      f (Obj (Pdfgenlex.LexReal t.Pdftransform.e));
      f (Obj (Pdfgenlex.LexReal t.Pdftransform.f));
      f (Op "cm")
  | Op_m {x = a; y = b} ->
      f (Obj (Pdfgenlex.LexReal a)); f (Obj (Pdfgenlex.LexReal b)); f (Op "m")
  | Op_l {x = a; y = b} ->
      f (Obj (Pdfgenlex.LexReal a)); f (Obj (Pdfgenlex.LexReal b)); f (Op "l")
  | Op_c {x1 = a; y1 = b; x2 = c; y2 = d; x3 = e; y3 = k} ->
      f (Obj (Pdfgenlex.LexReal a)); f (Obj (Pdfgenlex.LexReal b));
      f (Obj (Pdfgenlex.LexReal c)); f (Obj (Pdfgenlex.LexReal d));
      f (Obj (Pdfgenlex.LexReal e)); f (Obj (Pdfgenlex.LexReal k)); f (Op "c");
  | Op_v (a, b, c, d) ->
      f (Obj (Pdfgenlex.LexReal a)); f (Obj (Pdfgenlex.LexReal b));
      f (Obj (Pdfgenlex.LexReal c)); f (Obj (Pdfgenlex.LexReal d)); f (Op "v")
  | Op_y (a, b, c, d) -> 
      f (Obj (Pdfgenlex.LexReal a)); f (Obj (Pdfgenlex.LexReal b));
      f (Obj (Pdfgenlex.LexReal c)); f (Obj (Pdfgenlex.LexReal d)); f (Op "y")
  | Op_h -> f (Op "h")
  | Op_re {rx = a; ry = b; rw = c; rh = d} ->
      f (Obj (Pdfgenlex.LexReal a)); f (Obj (Pdfgenlex.LexReal b));
      f (Obj (Pdfgenlex.LexReal c)); f (Obj (Pdfgenlex.LexReal d)); f (Op "re")
  | Op_S -> f (Op "S")
  | Op_s -> f (Op "s")
  | Op_f -> f (Op "f")
  | Op_F -> f (Op "F")
  | Op_f' -> f (Op "f*")
  | Op_B -> f (Op "B")
  | Op_B' -> f (Op "B*")
  | Op_b -> f (Op "b")
  | Op_b' -> f (Op "b*")
  | Op_n -> f (Op "n")
  | Op_W -> f (Op "W")
  | Op_W' -> f (Op "W*")
  | Op_BT -> f (Op "BT")
  | Op_ET -> f (Op "ET")
  | Op_Tc c -> f (Obj (Pdfgenlex.LexReal c)); f (Op "Tc")
  | Op_Tw w -> f (Obj (Pdfgenlex.LexReal w)); f (Op "Tw")
  | Op_Tz z -> f (Obj (Pdfgenlex.LexReal z)); f (Op "Tz")
  | Op_TL l -> f (Obj (Pdfgenlex.LexReal l)); f (Op "TL") 
  | Op_Tf (k, s) ->
      f (Obj (Pdfgenlex.LexName k)); f (Obj (Pdfgenlex.LexReal s)); f (Op "Tf")
  | Op_Tr i -> f (Obj (Pdfgenlex.LexInt i)); f (Op "Tr")
  | Op_Ts k -> f (Obj (Pdfgenlex.LexReal k)); f (Op "Ts")
  | Op_Td {x = k; y = k'} ->
      f (Obj (Pdfgenlex.LexReal k)); f (Obj (Pdfgenlex.LexReal k')); f (Op "Td")
  | Op_TD {x = k; y = k'} ->
      f (Obj (Pdfgenlex.LexReal k)); f (Obj (Pdfgenlex.LexReal k')); f (Op "TD")
  | Op_Tm t ->
       f (Obj (Pdfgenlex.LexReal t.Pdftransform.a));
       f (Obj (Pdfgenlex.LexReal t.Pdftransform.b));
       f (Obj (Pdfgenlex.LexReal t.Pdftransform.c));
       f (Obj (Pdfgenlex.LexReal t.Pdftransform.d));
       f (Obj (Pdfgenlex.LexReal t.Pdftransform.e));
       f (Obj (Pdfgenlex.LexReal t.Pdftransform.f));
       f (Op "Tm")
  | Op_T' -> f (Op "T*")
  | Op_Tj s -> f (Obj (Pdfgenlex.LexString s)); f (Op "Tj")
  | Op_TJ t -> f (PdfObj (Pdf.Array (tj_to_list t))); f (Op "TJ")
  | Op_' s -> f (Obj (Pdfgenlex.LexString s)); f (Op "'")
  | Op_'' (k, k', s) -> 
      f (Obj (Pdfgenlex.LexReal k));
      f (Obj (Pdfgenlex.LexReal k'));
      f (Obj (Pdfgenlex.LexString s));
      f (Op "\"")
  | Op_d0 {x = k; y = k'} ->
      f (Obj (Pdfgenlex.LexReal k)); f (Obj (Pdfgenlex.LexReal k')); f (Op "d0")
  | Op_d1 (a, b, c, d, e, k) ->
      f (Obj (Pdfgenlex.LexReal a)); f (Obj (Pdfgenlex.LexReal b));
      f (Obj (Pdfgenlex.LexReal c)); f (Obj (Pdfgenlex.LexReal d));
      f (Obj (Pdfgenlex.LexReal e)); f (Obj (Pdfgenlex.LexReal k)); f (Op "d1")
  | Op_CS s -> f (Obj (Pdfgenlex.LexName s)); f (Op "CS")
  | Op_cs s -> f (Obj (Pdfgenlex.LexName s)); f (Op "cs")
  | Op_SC fs -> iter (fun x -> f (Obj (Pdfgenlex.LexReal x))) fs; f (Op "SC")
  | Op_sc fs -> iter (fun x -> f (Obj (Pdfgenlex.LexReal x))) fs; f (Op "sc")
  | Op_SCN fs -> iter (fun x -> f (Obj (Pdfgenlex.LexReal x))) fs; f (Op "SCN")
  | Op_scn fs -> iter (fun x -> f (Obj (Pdfgenlex.LexReal x))) fs; f (Op "scn")
  | Op_SCNName (s, fs) ->
      iter (fun x -> f (Obj (Pdfgenlex.LexReal x))) fs;
      f (Obj (Pdfgenlex.LexName s)); f (Op "SCN")
  | Op_scnName (s, fs) ->
      iter (fun x -> f (Obj (Pdfgenlex.LexReal x))) fs;
      f (Obj (Pdfgenlex.LexName s)); f (Op "scn")
  | Op_G k -> f (Obj (Pdfgenlex.LexReal k)); f (Op "G")
  | Op_g k -> f (Obj (Pdfgenlex.LexReal k)); f (Op "g") 
  | Op_RG {red = r; green = g; blue = b} ->
      f (Obj (Pdfgenlex.LexReal r)); f (Obj (Pdfgenlex.LexReal g));
      f (Obj (Pdfgenlex.LexReal b)); f (Op "RG")
  | Op_rg {red = r; green = g; blue = b} ->
      f (Obj (Pdfgenlex.LexReal r)); f (Obj (Pdfgenlex.LexReal g));
      f (Obj (Pdfgenlex.LexReal b)); f (Op "rg")
  | Op_K {cyan = c; magenta = m; yellow = y; black = k} ->
      f (Obj (Pdfgenlex.LexReal c)); f (Obj (Pdfgenlex.LexReal m));
      f (Obj (Pdfgenlex.LexReal y)); f (Obj (Pdfgenlex.LexReal k)); f (Op "K")
  | Op_k {cyan = c; magenta = m; yellow = y; black = k} ->
      f (Obj (Pdfgenlex.LexReal c)); f (Obj (Pdfgenlex.LexReal m));
      f (Obj (Pdfgenlex.LexReal y)); f (Obj (Pdfgenlex.LexReal k)); f (Op "k")
  | Op_sh s -> f (Obj (Pdfgenlex.LexName s)); f (Op "sh")
  | InlineImage (dict, dp, data) -> f (LexInlineImage (dict, dp, data))
  | Op_Do s -> f (Obj (Pdfgenlex.LexName s)); f (Op "Do")
  | Op_MP s -> f (Obj (Pdfgenlex.LexName s)); f (Op "MP")
  | Op_DP (s, obj) ->
      f (Obj (Pdfgenlex.LexName s)); f (PdfObj obj); f (Op "DP")
  | Op_BMC s -> f (Obj (Pdfgenlex.LexName s)); f (Op "BMC")
  | Op_BDC (s, obj) ->
      f (Obj (Pdfgenlex.LexName s)); f (PdfObj obj); f (Op "BDC")
  | Op_EMC -> f (Op "EMC")
  | Op_BX -> f (Op "BX")
  | Op_EX -> f (Op "EX")
  | Op_Unknown _ -> ()
  | Op_Comment s -> f (Obj (Pdfgenlex.LexComment s)) 

let lexemes_of_ops ops =
  let ls = ref [] in
    iter (lexemes_of_op (fun x -> ls := x::!ls)) ops;
    rev !ls

(* Find a string representing some lexemes *)
let rec filterspecial = function
  | [] -> false
  | Pdf.Name ("/ASCIIHexDecode" | "/ASCII85Decode" | "/AHx" | "/A85")::_ -> true
  | _::t -> filterspecial t

(* If an inline image originally used a PNG predictor (which was removed when
   it was decoded), re-instate one when recompressing it. Only done when the
   decode parameters are consistent with the image dictionary and data, so a
   mismatch can never corrupt the image. Returns the new dictionary and data. *)
let reinstate_predictor dict dp data =
  let e = Pdf.empty () in
  let int_of ?default d k k' =
    match Pdf.lookup_direct_orelse e k k' d with
    | Some (Pdf.Integer x) -> Some x
    | _ -> default
  in
  let dp =
    match dp with
    | Some (Pdf.Dictionary _ as d) -> Some d
    | Some (Pdf.Array a) ->
        (* One DecodeParms per filter: pick the one with a predictor. *)
        begin match
          List.filter (fun d -> Pdf.lookup_direct e "/Predictor" d <> None) a
        with
        | [d] -> Some d
        | _ -> None
        end
    | _ -> None
  in
    match dp with
    | None -> None
    | Some d ->
        match
          int_of d "/Predictor" "/Predictor",
          int_of ~default:1 d "/Colors" "/Colors",
          int_of ~default:8 d "/BitsPerComponent" "/BPC",
          int_of ~default:1 d "/Columns" "/Columns",
          int_of dict "/W" "/Width",
          int_of dict "/BPC" "/BitsPerComponent"
        with
        | Some pred, Some colours, Some bpc, Some columns, Some w, Some ibpc
          when pred >= 10 && pred <= 15
            && colours >= 1 && colours <= 32
            && List.mem bpc [1; 2; 4; 8; 16]
            && columns = w && bpc = ibpc && columns > 0 ->
            let rowbytes = (colours * bpc * columns + 7) / 8 in
              if bytes_size data = 0 || bytes_size data mod rowbytes <> 0 then None else
                let data = Pdfcodec.encode_predictor 11 colours bpc columns data in
                let dp =
                  Pdf.Dictionary
                    ([("/Predictor", Pdf.Integer 11);
                      ("/Colors", Pdf.Integer colours);
                      ("/Columns", Pdf.Integer columns)] @
                     (if bpc = 8 then [] else [("/BitsPerComponent", Pdf.Integer bpc)]))
                in
                  Some (Pdf.add_dict_entry dict "/DP" dp, data)
        | _ -> None

let b = Buffer.create 256

let string_of_lexeme = function
  | LexComment s -> ""
  | Obj (Pdfgenlex.LexName n) when String.length n > 0 && n.[0] = '/' ->
      Pdfwrite.make_pdf_name n
  | Obj o -> Pdfread.string_of_lexeme o
  | Op op -> op
  | PdfObj obj -> Pdfwrite.string_of_pdf obj
  | LexInlineImage (dict, dp, data) ->
      (* Compress if no compression *)
      let dict, data =
        match Pdf.lookup_direct_orelse (Pdf.empty ()) "/F" "/Filter" dict with
        | None | Some (Pdf.Array []) ->
            (* Was there previously a predictor? *)
            let dict, data =
              match reinstate_predictor dict dp data with
              | Some x -> x
              | None -> dict, data
            in
              Pdf.add_dict_entry dict "/F" (Pdf.Name "/Fl"),
              Pdfcodec.encode_flate data
        | _ -> dict, data
      in
      let dict = Pdf.add_dict_entry dict "/L" (Pdf.Integer (bytes_size data)) in
      let dict_string = Pdfwrite.string_of_pdf dict in
        let dict_string' =
          (* Remove the dictionary markers. *)
          implode (rev (drop' 2 (rev (drop' 2 (explode dict_string)))))
        in
        let space =
          let filters =
            match
              Pdf.lookup_direct_orelse (Pdf.empty ()) "/F" "/Filter" dict
            with
            | Some (Pdf.Array filters) -> filters
            | Some (Pdf.Name f) -> [Pdf.Name f]
            | _ -> []
          in
            if filterspecial filters then "" else " "
        in
          Buffer.clear b;
          iter (Buffer.add_string b) ["BI\n"; dict_string'; " ID"; space; string_of_bytes data; "\nEI\n"];
          Buffer.contents b

let b = Buffer.create 30

let string_of_lexemes lexemes =
  Buffer.clear b;
  iter
    (fun l ->
       let str = string_of_lexeme l in
         (* Add a space character if neither the current last character in the
          * buffer nor the first character of the new string is a delimiter *)
         if
           Buffer.length b > 0 &&
           not (Pdf.is_delimiter (Buffer.nth b (Buffer.length b - 1))) &&
           String.length str > 0 &&
           not (Pdf.is_delimiter str.[0])
         then
           Buffer.add_char b ' ';
         Buffer.add_string b str)
    lexemes;
  Buffer.contents b

(* Make a string of an operation, for debug purposes only. *)
let string_of_ops ops =
  string_of_lexemes (lexemes_of_ops ops)

let string_of_op op = string_of_ops [op]

exception LexingEnd

(* Lex a name. *)
let lex_name i =
  match Pdfread.lex_name i with
  | Pdfgenlex.LexName _ as n -> Obj n
  | _ -> raise (Pdf.PDFError "Pdfops.lex_name")

(* This is raised when we can't deal with some content. This should only happen
in the case of a malformed operator stream, not on any legitimate content. *)
exception Couldn'tHandleContent

let nocontent i =
  Pdfe.log "Failed to understand content on page\n";
  if !Pdfread.read_debug then
    begin
      Pdfio.debug_next_n_chars 20 i;
      flprint "\n"
    end;
  raise Couldn'tHandleContent

(* Lex a number *)
let lex_number i =
  match Pdfread.lex_number i with
  | Pdfgenlex.LexReal r -> Obj (Pdfgenlex.LexReal r)
  | Pdfgenlex.LexInt i -> Obj (Pdfgenlex.LexReal (float_of_int i))
  | _ -> nocontent i

(* Lex and parse a dictionary to a Pdf.pdfobject. This constitutes a single
lexeme in terms of this module. *)
let get_dictionary i =
  PdfObj (snd (Pdfread.parse (Pdfread.lex_dictionary false i)))

(* Given a colourspace and the number of bits per component, give the number of
bytes per pixel in the stored image data. *)
let rec components pdf resources t =
  match t with
  | Pdf.Name ("/CalGray" | "/DeviceGray" | "/G") -> 1
  | Pdf.Name ("/CalRGB" | "/DeviceRGB" | "/RGB") -> 3
  | Pdf.Name ("/CalCMYK" | "/DeviceCMYK" | "/CMYK") -> 4
  | Pdf.Name "/Pattern" ->
      raise (Pdf.PDFError "Can't use /Pattern here")
  | Pdf.Name space ->
      begin match Pdf.lookup_direct pdf "/ColorSpace" resources with
      | Some csdict ->
          begin match Pdf.lookup_direct pdf space csdict with
          | Some space' -> components pdf resources space'
          | None -> raise (Pdf.PDFError "ColorSpace not found")
          end
      | None -> raise (Pdf.PDFError "ColorSpace dict not found")
      end
  | Pdf.Array [Pdf.Name "/Lab"; _] -> 3
  | Pdf.Array [Pdf.Name "/ICCBased"; iccstream] ->
      begin match Pdf.lookup_direct pdf "/N" iccstream with
      | Some (Pdf.Integer n) -> n
      | _ -> raise (Pdf.PDFError "Bad iccstream")
      end
  | Pdf.Array (Pdf.Name "/DeviceN"::Pdf.Array items::_) ->
      (* 4th July 2017. Changed from looking at alternate to counting items. *)
      length items
  | Pdf.Array [Pdf.Name "/Separation"; _; _; _]
  | Pdf.Array (Pdf.Name ("/Indexed" | "/I")::_::_) -> 1
  | Pdf.Array [Pdf.Name "/CalRGB"; _] -> 3
  | Pdf.Array [Pdf.Name "/CalCMYK"; _] -> 4
  | Pdf.Array [Pdf.Name "/CalGray"; _] -> 1
  | Pdf.Array [Pdf.Name "/Pattern"; alternate] ->
      components pdf resources (Pdf.direct pdf alternate)
  | cs ->
     Pdfe.log (Printf.sprintf "%s\n" (Pdfwrite.string_of_pdf cs));
     raise (Pdf.PDFError "Unknown colourspace")

(* Lex an inline image. We read the dictionary, and then the stream. *)
let lex_inline_image pdf resources i =
  if !debug then Pdfe.log (Printf.sprintf "lex_inline_image at %i\n" (i.pos_in ()));
  try
  let dict =
    let lexemes = Pdfread.lex_dictionary true i in
      snd
        (Pdfread.parse
          ([Pdfgenlex.LexLeftDict] @ lexemes @ [Pdfgenlex.LexRightDict]))
  in
    if !debug then Pdfe.log (Printf.sprintf "dict was %s\n" (Pdfwrite.string_of_pdf dict));
    (* Read ID token *)
    Pdfread.dropwhite i;
    let c = char_of_int (i.input_byte ()) in
    let c' = char_of_int (i.input_byte ()) in
    match c, c' with
    | 'I', 'D' ->
      (* Skip a byte if not ASCII85 / ASCIIHex as one of the filters. *)
      let toskip =
        let filters =
          match Pdf.lookup_direct_orelse pdf "/F" "/Filter" dict with
          | Some (Pdf.Array filters) -> filters
          | Some (Pdf.Name f) -> [Pdf.Name f]
          | _ -> []
        in
          not (filterspecial filters)
      in
        if toskip then ignore (i.input_byte ());
        if !debug then Pdfe.log "**got ID header, skipped possble byte";
        let bytes =
          let bpc =
            match
              Pdf.lookup_direct_orelse pdf "/BPC" "/BitsPerComponent" dict
            with
            | Some (Pdf.Integer bpc) -> bpc
            | _ ->
                Pdfe.log "no BPC\n";
                nocontent i
          in
          let cspace =
            match Pdf.lookup_direct_orelse pdf "/CS" "/ColorSpace" dict with
            | Some
                (Pdf.Name
                   ("/DeviceGray" | "/DeviceRGB" | "/DeviceCMYK") as n) -> n
            | Some (Pdf.Name ("/G" | "/RGB" | "/CMYK") as n) -> n
            | Some ((Pdf.Array _) as n) -> n
            | Some (Pdf.Name cspace) ->
                if !debug then Pdfe.log (Printf.sprintf "resources is %s\n" (Pdfwrite.string_of_pdf resources));
                begin match Pdf.lookup_direct pdf "/ColorSpace" resources with
                | Some (Pdf.Dictionary _ as d) ->
                    begin match Pdf.lookup_direct pdf cspace d with
                    | Some c -> c
                    | _ ->
                        Pdfe.log "no colourspace A\n";
                        nocontent i
                    end
                | _ ->
                    Pdfe.log "no colourspace B\n";
                    nocontent i
                end
            | None ->
                (* Could it be an image mask? *)
                begin match
                  Pdf.lookup_direct_orelse pdf "/IM" "/ImageMask" dict
                with
                | Some (Pdf.Boolean true) -> Pdf.Name "/DeviceGray"
                | _ ->
                    Pdfe.log "no colourspace C\n";
                    nocontent i
                end
            | _ ->
                Pdfe.log "no colourspace D\n";
                nocontent i
          in let width =
            match Pdf.lookup_direct_orelse pdf "/W" "/Width" dict with
            | Some (Pdf.Integer w) -> w
            | _ ->
                Pdfe.log "no or malformed /W";
                nocontent i 
          in let height =
            match Pdf.lookup_direct_orelse pdf "/H" "/Height" dict with
            | Some (Pdf.Integer h) -> h
            | _ ->
                Pdfe.log "no or malformed /H";
                nocontent i
          in
            let bitwidth =
              components pdf resources cspace * bpc * width
            in
              let bytewidth =
                if bitwidth mod 8 = 0 then bitwidth / 8 else bitwidth / 8 + 1
              in
                bytewidth * height
        in
          let data =
            match
              Pdf.lookup_direct_orelse (Pdf.empty ()) "/F" "/Filter" dict
            with
            | None | Some (Pdf.Array []) ->
                begin try let data = mkbytes bytes in
                  if bytes > 0 then setinit i data 0 bytes;
                  data
                with
                | e -> Pdfe.log (Printexc.to_string e); raise e
                end
            | Some (Pdf.Name ("/DCT" | "/DCTDecode") | Pdf.Array [Pdf.Name ("/DCT" | "/DCTDecode")]) ->
                (* FIXME. The case of DCT combined with another one is possible e.g ["/DCT"; "/A85"]. Need to re-work. But have not seen an example yet. *)
                begin try Pdfjpeg.get_jpeg_data i with
                  e ->
                    Pdfe.log (Printf.sprintf "Couldn't read inline image JPEG data %s\n" (Printexc.to_string e));
                    raise e
                end
            | Some _ ->
                try
                  match Pdfcodec.decode_from_input i dict with
                  | None ->
                      Pdfe.log "decode_from_input failed\n";
                      nocontent i
                  | Some data -> data 
                with
                  | Pdfcodec.DecodeNotSupported d ->
                      Pdfe.log (Printf.sprintf "Content DecodeNotSupported: %s\n" d);
                      nocontent i
                  | Pdfcodec.Couldn'tDecodeStream r ->
                      raise (Pdf.PDFError ("Inline image, bad data: " ^ r))
                  | e -> raise e
          in
            (* Read EI token *)
            Pdfread.dropwhite i;
            let c = char_of_int (i.input_byte ()) in
              let c' = char_of_int (i.input_byte ()) in
                if c <> 'E' || c' <> 'I' then
                  begin
                    Pdfe.log (Printf.sprintf "warning: bad end to inline image %C, %C\n" c c');
                    (* We try to find "EI" anyway, in case there is just some junk. This is
                    basic - if the junk contains E....I somewhere in it, the procedure will fail. *)
                    Pdfread.ignoreuntil true (( = ) 'E') i;
                    Pdfread.ignoreuntil true (( = ) 'I') i;
                    Pdfio.nudge i;
                    Pdfread.dropwhite i;
                    (* 29/03/2023: Previous, worse implementation here: *)
                    (*Pdfread.ignoreuntil true (fun x -> Pdf.is_not_whitespace x && x <> 'E' && x <> 'I') i;*)
                  end;
                (* Remove filter, predictor, if it wasn't JPEG. *)
                let dict' =
                  match
                    Pdf.lookup_direct_orelse
                    (Pdf.empty ()) "/F" "/Filter" dict
                  with
                  (* FIXME as above *)
                  | Some (Pdf.Name ("/DCT" | "/DCTDecode") | Pdf.Array [Pdf.Name ("/DCT" | "/DCTDecode")]) -> dict
                  | _ -> 
                      fold_left
                        Pdf.remove_dict_entry
                        dict
                        ["/Filter"; "/F"; "/DecodeParms"; "/DP"] 
                in
                let dp = Pdf.lookup_direct_orelse (Pdf.empty ()) "/DP" "/DecodeParms" dict in
                  dict', dp, data
    | _ ->
        Pdfe.log "Did not recognise beginning of inline image ID\n";
        nocontent i
  with
    e ->
      Pdfe.log (Printf.sprintf "inline image reading failed: %s\n" (Printexc.to_string e));
      nocontent i

(* Lex a keyword. *)
let lex_keyword pdf resources i =
  match Pdfread.getuntil_white_or_delimiter_string i with
  | "true" -> Obj (Pdfgenlex.LexBool true)
  | "false" -> Obj (Pdfgenlex.LexBool false)
  | "BI" -> LexInlineImage (lex_inline_image pdf resources i)
  | "ID" | "EI" -> nocontent i (* lex_inline_image should consume these *)
  | "" -> nocontent i
  | opstring -> Op opstring

(* Lex a string. *)
let lex_string i =
  match Pdfread.lex_string i with
  | Pdfgenlex.LexString str -> Obj (Pdfgenlex.LexString str)
  | _ -> nocontent i

(* Lex a hexadecimal string. *)
let lex_hexstring i =
  match Pdfread.lex_hexstring i with
  | Pdfgenlex.LexString str -> Obj (Pdfgenlex.LexString str)
  | _ -> nocontent i

(* Lex one token *)
let lex_next pdf resources i =
  try
    Pdfread.dropwhite i;
    match peek_byte i with
    | x when x = Pdfio.no_more ->
        raise LexingEnd
    | chr ->
        match char_of_int chr with
        | '/' -> lex_name i
        | '+' | '-' | '.' | '0'..'9' -> lex_number i
        | 'A'..'Z' | 'a'..'z' | '\'' | '\"' -> lex_keyword pdf resources i
        | '(' -> lex_string i
        | '[' -> nudge i; Obj (Pdfgenlex.LexLeftSquare)
        | ']' -> nudge i; Obj (Pdfgenlex.LexRightSquare)
        | '<' -> 
            begin match nudge i; let c = unopt (peek_char i) in rewind i; c with
            | '<' -> get_dictionary i
            | _ -> lex_hexstring i
            end
        | '%' -> ignore (Pdfread.lex_comment i); LexComment ""
        | _ -> raise (Pdf.PDFError "Lexing failure in content stream")
  with
    | Pdf.PDFError r -> 
        raise (Pdf.PDFError ("Pdfpages.lex_next => " ^ r))
    | Failure _ (*"unopt"*) | End_of_file ->
        raise LexingEnd 
    | Couldn'tHandleContent ->
        raise (Pdf.PDFError "Malformed page content")

(*let print_lexeme = function
  | Obj p -> Pdfread.print_lexeme p
  | Op s -> print_string s; print_newline ()
  | PdfObj p -> print_string "PDF OBJECT\n"
  | LexInlineImage _ -> print_string "INLINE IMAGE\n"
  | LexComment -> print_string "COMMENT\n"*)

(* Split the lexemes into sections (zero or more operands followed by an
operator) and parse each. Section is reversed. *)
let split s =
  let rec split_inner prev = function
  | (Op _ | LexInlineImage _) as f::r -> f::prev, r
  | [] -> prev, []
  | x::r -> split_inner (x::prev) r
  in
    split_inner [] s

(* Parse a single operator and its operands, provided as a lexeme list. The
string from which these lexemes were extracted is provided so that Op_Unknown
instances can be generated. The compatibility level is also provided, and may be
updated. *)
let parse_operator compatibility = function
  | Op "W"::r -> Op_W, r
  | Op "W*"::r -> Op_W', r
  | Op "q"::r -> Op_q, r
  | Op "Q"::r -> Op_Q, r
  | Op "h"::r -> Op_h, r
  | Op "n"::r -> Op_n, r
  | Op "f*"::r -> Op_f', r
  | Op "f"::r -> Op_f, r
  | Op "F"::r -> Op_F, r
  | Op "BT"::r -> Op_BT, r
  | Op "ET"::r -> Op_ET, r
  | Op "B"::r -> Op_B, r
  | Op "B*"::r -> Op_B', r
  | Op "b"::r -> Op_b, r
  | Op "b*"::r -> Op_b', r
  | Op "S"::r -> Op_S, r
  | Op "s"::r -> Op_s, r
  | Op "T*"::r -> Op_T', r
  | Op "BX"::r -> incr compatibility; Op_BX, r
  | Op "EX"::r -> decr compatibility; Op_EX, r
  | Obj (Pdfgenlex.LexReal tx)::Obj (Pdfgenlex.LexReal ty)::Op "Td"::r ->
      Op_Td {x = tx; y = ty}, r
  | Obj (Pdfgenlex.LexReal tx)::Obj (Pdfgenlex.LexReal ty)::Op "TD"::r ->
      Op_TD {x = tx; y = ty}, r
  | Obj (Pdfgenlex.LexReal width)::Op "w"::r -> Op_w width, r
  | Obj (Pdfgenlex.LexReal cap)::Op "J"::r -> Op_J (int_of_float cap), r
  | Obj (Pdfgenlex.LexReal join)::Op "j"::r -> Op_j (int_of_float join), r
  | Obj (Pdfgenlex.LexReal x)::Obj (Pdfgenlex.LexReal y)::Op "m"::r ->
      Op_m {x; y}, r
  | Obj (Pdfgenlex.LexReal x)::Obj (Pdfgenlex.LexReal y)::Op "l"::r ->
      Op_l {x; y}, r
  | Obj (Pdfgenlex.LexReal leading)::Op "TL"::r -> Op_TL leading, r
  | Obj (Pdfgenlex.LexName n)::Obj (Pdfgenlex.LexReal s)::Op "Tf"::r ->
      Op_Tf (n, s), r
  | Obj (Pdfgenlex.LexString s)::Op "Tj"::r -> Op_Tj s, r
  | Obj (Pdfgenlex.LexReal r)::
    Obj (Pdfgenlex.LexReal g)::
    Obj (Pdfgenlex.LexReal b)::Op "RG"::rest ->
      Op_RG {red = r; green = g; blue = b}, rest
  | Obj (Pdfgenlex.LexReal r)::
    Obj (Pdfgenlex.LexReal g)::
      Obj (Pdfgenlex.LexReal b)::Op "rg"::rest ->
      Op_rg {red = r; green = g; blue = b}, rest
  | Obj (Pdfgenlex.LexReal g)::Op "G"::r -> Op_G g, r
  | Obj (Pdfgenlex.LexReal g)::Op "g"::r -> Op_g g, r
  | Obj (Pdfgenlex.LexReal c)::Obj (Pdfgenlex.LexReal m)::
    Obj (Pdfgenlex.LexReal y)::Obj (Pdfgenlex.LexReal k)::
    Op "k"::r -> Op_k {cyan = c; magenta = m; yellow = y; black = k}, r
  | Obj (Pdfgenlex.LexReal c)::Obj (Pdfgenlex.LexReal m)::
    Obj (Pdfgenlex.LexReal y)::Obj (Pdfgenlex.LexReal k)::
    Op "K"::r -> Op_K {cyan = c; magenta = m; yellow = y; black = k}, r
  | Obj (Pdfgenlex.LexReal a)::Obj (Pdfgenlex.LexReal b)::
    Obj (Pdfgenlex.LexReal c)::Obj (Pdfgenlex.LexReal d)::
    Obj (Pdfgenlex.LexReal e)::Obj (Pdfgenlex.LexReal f):: Op "cm"::r ->
       Op_cm
         {Pdftransform.a = a; Pdftransform.b = b; Pdftransform.c = c;
          Pdftransform.d = d; Pdftransform.e = e; Pdftransform.f = f}, r
  | Obj (Pdfgenlex.LexReal a)::Obj (Pdfgenlex.LexReal b)::
    Obj (Pdfgenlex.LexReal c)::Obj (Pdfgenlex.LexReal d)::
    Obj (Pdfgenlex.LexReal e)::Obj (Pdfgenlex.LexReal f)::Op "Tm"::r ->
       Op_Tm
         {Pdftransform.a = a; Pdftransform.b = b; Pdftransform.c = c;
          Pdftransform.d = d; Pdftransform.e = e; Pdftransform.f = f}, r
  | Obj (Pdfgenlex.LexName n)::Op "MP"::r -> Op_MP n, r
  | Obj (Pdfgenlex.LexName n)::PdfObj p::Op "DP"::r -> Op_DP (n, p), r
  | Obj (Pdfgenlex.LexName n)::Obj o::Op "DP"::r ->
      let p = snd (Pdfread.parse [o]) in Op_DP (n, p), r
  | Obj (Pdfgenlex.LexName n)::Op "BMC"::r -> Op_BMC n, r
  | Obj (Pdfgenlex.LexName n)::PdfObj p::Op "BDC"::r -> Op_BDC (n, p), r
  | Obj (Pdfgenlex.LexName n)::Obj o::Op "BDC"::r ->
      let p = snd (Pdfread.parse [o]) in Op_BDC (n, p), r
  | Op "EMC"::r -> Op_EMC, r
  | Obj (Pdfgenlex.LexName n)::Op "gs"::r -> Op_gs n, r
  | Obj (Pdfgenlex.LexName n)::Op "Do"::r -> Op_Do n, r
  | Obj (Pdfgenlex.LexName n)::Op "CS"::r -> Op_CS n, r
  | Obj (Pdfgenlex.LexName n)::Op "cs"::r -> Op_cs n, r
  | Obj (Pdfgenlex.LexReal x1)::Obj (Pdfgenlex.LexReal y1)::
    Obj (Pdfgenlex.LexReal x2)::Obj (Pdfgenlex.LexReal y2)::
    Obj (Pdfgenlex.LexReal x3)::Obj (Pdfgenlex.LexReal y3)::
     Op "c"::r -> Op_c {x1; y1; x2; y2; x3; y3}, r
  | Obj (Pdfgenlex.LexReal x2)::Obj (Pdfgenlex.LexReal y2)::
    Obj (Pdfgenlex.LexReal x3)::Obj (Pdfgenlex.LexReal y3)::
     Op "v"::r -> Op_v (x2, y2, x3, y3), r
  | Obj (Pdfgenlex.LexReal x1)::Obj (Pdfgenlex.LexReal y1)::
    Obj (Pdfgenlex.LexReal x3)::Obj (Pdfgenlex.LexReal y3)::
     Op "y"::r -> Op_y (x1, y1, x3, y3), r
  | Obj (Pdfgenlex.LexReal x)::Obj (Pdfgenlex.LexReal y)::
    Obj (Pdfgenlex.LexReal w)::Obj (Pdfgenlex.LexReal h)::
     Op "re"::r -> Op_re {rx = x; ry = y; rw = w; rh = h}, r
  | Obj (Pdfgenlex.LexName n)::Op "ri"::r -> Op_ri n, r
  | Obj (Pdfgenlex.LexReal i)::Op "i"::r -> Op_i i, r
  | Obj (Pdfgenlex.LexReal m)::Op "M"::r -> Op_M m, r
  | Obj (Pdfgenlex.LexString s)::Op "\'"::r -> Op_' s, r
  | Obj (Pdfgenlex.LexReal aw)::
    Obj (Pdfgenlex.LexReal ac)::
    Obj (Pdfgenlex.LexString s)::Op "\""::r ->
      Op_'' (aw, ac, s), r
  | Obj (Pdfgenlex.LexReal wx)::Obj (Pdfgenlex.LexReal wy)::Op "d0"::r ->
      Op_d0 {x = wx; y = wy}, r
  | Obj (Pdfgenlex.LexReal wx)::Obj (Pdfgenlex.LexReal wy)::
    Obj (Pdfgenlex.LexReal llx)::Obj (Pdfgenlex.LexReal lly)::
    Obj (Pdfgenlex.LexReal urx)::Obj (Pdfgenlex.LexReal ury)::Op "d1"::r ->
      Op_d1 (wx, wy, llx, lly, urx, ury), r
  | Obj (Pdfgenlex.LexName n)::Op "sh"::r -> Op_sh n, r
  | Obj (Pdfgenlex.LexReal tc)::Op "Tc"::r -> Op_Tc tc, r
  | Obj (Pdfgenlex.LexReal tw)::Op "Tw"::r -> Op_Tw tw, r
  | Obj (Pdfgenlex.LexReal tz)::Op "Tz"::r -> Op_Tz tz, r
  | Obj (Pdfgenlex.LexReal tr)::Op "Tr"::r -> Op_Tr (toint tr), r
  | Obj (Pdfgenlex.LexReal ts)::Op "Ts"::r -> Op_Ts ts, r
  | LexInlineImage d::r -> InlineImage d, r
  | ls ->
      let ls, more = split ls in
      (* More complicated things are parsed by reversing the lexemes so we may
      inspect the operator. *)
      let r =
        let reals_of_real_lexemes errtext lexemes =
          let real_of_real_lexeme errtext = function
            | Obj (Pdfgenlex.LexReal n) -> n
            | _ -> raise (Pdf.PDFError errtext)
          in
            (* Adobe Distiller 5.0.5 produces bad Op_scn *)
            try rev_map (real_of_real_lexeme errtext) lexemes with
              _ -> [0.;0.;0.;]
        in
          match ls with
          | Op "sc"::nums ->
              Op_sc (reals_of_real_lexemes "Malformed 'sc'" nums)
          | Op "SC"::nums ->
              Op_SC (reals_of_real_lexemes "Malformed 'SC'" nums)
          | Op "scn"::Obj (Pdfgenlex.LexName n)::rest ->
              Op_scnName (n, reals_of_real_lexemes "scn" rest)
          | Op "SCN"::Obj (Pdfgenlex.LexName n)::rest ->
              Op_SCNName (n, reals_of_real_lexemes "SCN" rest)
          | Op "scn"::nums ->
              Op_scn (reals_of_real_lexemes "Malformed 'scn'" nums)
          | Op "SCN"::nums ->
              Op_SCN (reals_of_real_lexemes "Malformed 'SCN'" nums)
          | Op "d"::
            Obj (Pdfgenlex.LexReal phase)::
            Obj Pdfgenlex.LexRightSquare::r ->
              begin match rev r with
              | Obj Pdfgenlex.LexLeftSquare::t ->
                  let reals =
                    map
                      (function
                       | (Obj (Pdfgenlex.LexReal i)) -> i
                       | _ ->
                         raise (Pdf.PDFError "malformed 'd' op"))
                      t
                  in
                    Op_d (reals, phase) 
              | _ -> raise (Pdf.PDFError "malformed 'd' op")
              end
          | Op "TJ"::Obj Pdfgenlex.LexRightSquare::r ->
              begin match rev r with
              | Obj Pdfgenlex.LexLeftSquare::t ->
                  let elements =
                    option_map
                      (function
                       | (Obj (Pdfgenlex.LexReal i)) -> Some (Pdf.Real i)
                       | (Obj (Pdfgenlex.LexString s)) -> Some (Pdf.String s)
                       | e ->
                           Pdfe.log "Warning: malformed TJ element; skipping\n";
                           None)
                      t
                  in
                    Op_TJ (tj_of_list elements)
              | _ -> raise (Pdf.PDFError "malformed TJ op")
              end
          | Op _::_ as l ->
             Pdfe.log (Printf.sprintf "Empty or malformed graphics operation %s.\n" (string_of_lexemes (rev l)));
             Op_Unknown (string_of_lexemes (rev l))
          | l ->
             Pdfe.log (Printf.sprintf "Empty or malformed graphics operation %s.\n" (string_of_lexemes (rev l)));
             Op_Unknown (string_of_lexemes (rev l))
      in
        r, more

let rec parse_lexemes compatibility ls ops =
  match ls with
  | [] -> rev ops
  | _ ->
      let op, remaining = parse_operator compatibility ls in
        parse_lexemes compatibility remaining (op::ops)

(* Parse, given a list of streams. The contents of a single PDF page can be
split over several streams, which must be concatenated at the lexeme level. *)

(* Concatenate bytess, with a newline between. A stream border is whitespace,
since no token may span it. A newline, rather than a space, also ends a comment
which runs to the end of a stream, as Ghostscript, Apple's renderer and others
do. (MuPDF, Poppler and pdf.js carry it on into the next stream.) *)
let concat_bytess ss =
  Pdfio.concat_bytes ~sep:(int_of_char '\n') ss

(* Lex and parse a graphics stream. Each operator is parsed as soon as it and
its operands have been lexed, so the lexemes of the whole stream, which take
several times the memory of the operators, are never held at once.

The result, and any exception, is as if the whole stream had been lexed before
any of it was parsed: if parsing fails, the rest of the stream is still lexed,
so that a lexing error later in the stream is the one raised. *)
let parse_single_stream pdf resources stream =
  let i = input_of_bytes stream in
  let compatibility = ref 0 in
  let ops = ref [] and section = ref [] in
  let parse_section () =
    match !section with
    | [] -> ()
    | l ->
        section := [];
        ops := List.rev_append (parse_lexemes compatibility (rev l) []) !ops
  in
  let rec lex_rest () =
    match lex_next pdf resources i with
    | _ -> lex_rest ()
    | exception LexingEnd -> ()
  in
  let parse_section_or_lex_rest () =
    try parse_section () with e -> lex_rest (); raise e
  in
    try
      while true do
        match lex_next pdf resources i with
        | LexComment _ -> ()
        | (Op _ | LexInlineImage _) as lexeme ->
            section := lexeme :: !section;
            parse_section_or_lex_rest ()
        | lexeme -> section := lexeme :: !section
      done;
      []
    with
      LexingEnd -> parse_section_or_lex_rest (); rev !ops

let parse_stream pdf resources streams =
  let stream = match streams with [s] -> s | _ -> concat_bytess streams in
    parse_single_stream pdf resources stream

(* Parse the operators in a list of streams. *)
let parse_operators pdf resources streams =
  let rawstreams =
    map
      (fun c ->
        let c = Pdf.direct pdf c in
          Pdfcodec.decode_pdfstream pdf c;
          Pdf.bigarray_of_stream c)
      streams
  in
    parse_stream pdf resources rawstreams

(* Finding how deeply a page's content leaves the graphics state stack nested.

To add operators to the end of a page, we wrap the existing content in q...Q.
If the content leaves some q unmatched, we need more Qs to close them, else our
operators would run in whatever state it left. Parsing the whole content to
count them is slow, and the page must then be rewritten. Instead we scan the
decoded bytes for q and Q tokens, building nothing.

The scan must find exactly the q and Q operators the parser would. It mirrors
the lexer for the common forms: comments, names, numbers in the forms
Pdfread.lex_number reads directly, literal and hexadecimal strings,
dictionaries, arrays and keywords, with inline images read by the parser's own
lex_inline_image. Anything else (an unusual number, an octal escape which
might be out of range, a keyword inside a dictionary, a stray character, a
string or inline image running off the end of a stream and so on) raises
[Unsure], and we parse the content after all. So the answer is always the
parser's, except that operands are not checked: content which the parser
rejects for a malformed operator still gets an answer. *)
exception Unsure

(* 0 for regular characters, 1 for whitespace, 2 for delimiters *)
let char_class =
  Array.init 256
    (fun c ->
       let c = Char.chr c in
         if Pdf.is_whitespace c then 1 else if Pdf.is_delimiter c then 2 else 0)

let max_int_digits = String.length (string_of_int max_int) - 1

let max_real_digits = min 15 max_int_digits

(* The position of the first whitespace or delimiter at or after i. *)
let rec skip_regular b n i =
  if i < n && char_class.(Char.code (Bytes.get b i)) = 0
    then skip_regular b n (i + 1)
    else i

(* Skip digits from i, counting them on from d, up to lim in total. Returns the
position and count. *)
let rec skip_digits b n i d lim =
  if i < n && d < lim && (match Bytes.get b i with '0'..'9' -> true | _ -> false)
    then skip_digits b n (i + 1) (d + 1) lim
    else (i, d)

let ends_token b n i =
  i >= n || char_class.(Char.code (Bytes.get b i)) > 0

let is_hex = function '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false

let is_octal = function '0'..'7' -> true | _ -> false

(* Scan one decoded stream, updating the depth, whether any token has been seen,
the dictionary nesting, and whether operands have been read since the last
operator. The parser reads q or Q as an operator only with no operands before
it: otherwise the whole is an unknown operator. [comment] is called with the
start and end of each comment. A comment ends at the end of its stream, since
the parser joins streams with a newline. *)
let scan_stream_depth pdf resources data b depth seen dictdepth operands comment =
  let n = Bytes.length b in
  let i = ref 0 in
    while !i < n do
      let c = Bytes.get b !i in
        if char_class.(Char.code c) = 1 then incr i
        else if c = '%' then
          begin
            let start = !i in
              while !i < n && Bytes.get b !i <> '\n' && Bytes.get b !i <> '\r' do incr i done;
              comment start !i
          end
        else
          begin
            seen := true;
            match c with
            | 'q' when !dictdepth = 0 && ends_token b n (!i + 1) ->
                if not !operands then incr depth;
                operands := false;
                incr i
            | 'Q' when !dictdepth = 0 && ends_token b n (!i + 1) ->
                if not !operands && !depth > 0 then decr depth;
                operands := false;
                incr i
            | '/' ->
                operands := true;
                i := skip_regular b n (!i + 1)
            | '-' | '.' | '0'..'9' ->
                (* As Pdfread.lex_number, without making the number. *)
                operands := true;
                let p = if c = '-' then !i + 1 else !i in
                let p, d = skip_digits b n p 0 max_int_digits in
                  if p < n && Bytes.get b p = '.' then
                    let p, d' = skip_digits b n (p + 1) d max_real_digits in
                      if d' > 0 && d <= max_real_digits && ends_token b n p
                        then i := p
                        else raise Unsure
                  else if d > 0 && ends_token b n p then i := p
                  else raise Unsure
            | 'A'..'Z' | 'a'..'z' | '\'' | '"' ->
                let start = !i in
                  i := skip_regular b n start;
                  begin match Bytes.sub_string b start (!i - start) with
                  | "BI" ->
                      if !dictdepth > 0 then raise Unsure;
                      operands := false;
                      let input = Pdfio.input_of_bytes data in
                        input.Pdfio.seek_in !i;
                        begin match lex_inline_image pdf resources input with
                        | _ -> i := input.Pdfio.pos_in ()
                        | exception _ -> raise Unsure
                        end
                  | "ID" | "EI" -> raise Unsure
                  | "true" | "false" -> operands := true
                  | "null" when !dictdepth > 0 -> ()
                  (* Any other keyword, "null" included, is read as an
                  operator, which ends its section. *)
                  | _ -> if !dictdepth > 0 then raise Unsure else operands := false
                  end
            | '(' ->
                (* As Pdfread.lex_string, without making the string. *)
                operands := true;
                incr i;
                let parens = ref 1 in
                  while !parens > 0 do
                    if !i >= n then raise Unsure;
                    begin match Bytes.get b !i with
                    | '(' -> incr parens
                    | ')' -> decr parens
                    | '\\' ->
                        incr i;
                        if !i >= n then raise Unsure;
                        (* Three octal digits from \400 make a character over
                        255, which the parser rejects. *)
                        if (match Bytes.get b !i with '4'..'7' -> true | _ -> false)
                           && !i + 2 < n
                           && is_octal (Bytes.get b (!i + 1))
                           && is_octal (Bytes.get b (!i + 2))
                        then raise Unsure
                    | _ -> ()
                    end;
                    incr i
                  done
            | '<' ->
                operands := true;
                if !i + 1 < n && Bytes.get b (!i + 1) = '<' then
                  begin incr dictdepth; i := !i + 2 end
                else
                  begin
                    (* As Pdfread.lex_hexstring: hex digits and whitespace up to
                    '>' or the end of the stream. *)
                    incr i;
                    let fini = ref false in
                      while not !fini do
                        if !i >= n then fini := true else
                          let c = Bytes.get b !i in
                            if c = '>' then begin incr i; fini := true end
                            else if is_hex c || Pdf.is_whitespace c then incr i
                            else raise Unsure
                      done
                  end
            | '>' ->
                if !dictdepth > 0 && !i + 1 < n && Bytes.get b (!i + 1) = '>'
                  then begin decr dictdepth; i := !i + 2 end
                  else raise Unsure
            | '[' | ']' -> operands := true; incr i
            | _ -> raise Unsure
          end
    done

(* Decode copies of the streams, so the originals are left as they are. *)
let decoded_copies pdf streams =
  map
    (fun c ->
       let c =
         match Pdf.direct pdf c with
         | Pdf.Stream r -> Pdf.Stream (ref !r)
         | x -> x
       in
         Pdfcodec.decode_pdfstream pdf c;
         Pdf.bigarray_of_stream c)
    streams

(* The depth of a list of operators. A Q with nothing to close is ignored, as
viewers ignore it. *)
let depth_of_ops ops =
  fold_left
    (fun d op ->
       match op with
       | Op_q -> d + 1
       | Op_Q -> if d > 0 then d - 1 else d
       | _ -> d)
    0 ops

(* Scan the decoded streams of some content as one, as the parser would see
them, calling [comment] with the stream number, start and end of each
comment. Returns whether any token was seen, the depth, and the contents of
the streams as OCaml bytes. *)
let scan_content pdf resources data comment =
  let views =
    map (fun d -> match Pdfio.caml_bytes_view d with Some b -> b | None -> raise Unsure) data
  in
  let depth = ref 0 and seen = ref false and dictdepth = ref 0
  and operands = ref false in
    List.iteri
      (fun k (d, b) ->
         scan_stream_depth pdf resources d b depth seen dictdepth operands (comment k))
      (combine data views);
    if !dictdepth <> 0 then raise Unsure;
    (!seen, !depth, views)

let content_depth pdf resources streams =
  let data = decoded_copies pdf streams in
    match scan_content pdf resources data (fun _ _ _ -> ()) with
    | (seen, depth, _) -> if seen then Some depth else None
    | exception Unsure ->
        match parse_stream pdf resources data with
        | [] -> None
        | ops -> Some (depth_of_ops ops)

    
(* Flattening *)
let whitespace = ref " "
let always_add_whitespace = ref false

(*let print_stream s =
  if bytes_size s > 0 then 
    for x = 0 to bytes_size s - 1 do
      Printf.printf "%c" (char_of_int (bget s x))
    done;
  print_newline ()*)
    
(* Make a stream from a list of operators. *)
(* Each operator's text is built in [opbuf], with a space between two lexemes
unless either side is a delimiter, and then appended to [out]. Between two
operators [!whitespace] is written, unless the first ends or the second begins
with a delimiter and [!always_add_whitespace] is false. An operator with no text
(Op_Unknown) still counts, so whitespace may be written either side of it. The
lexemes are made and written one at a time, so only the output is held. *)
let delimiter = Array.init 256 (fun c -> Pdf.is_delimiter (Char.chr c))

let stream_of_ops ops =
  let out = Buffer.create 4096 and opbuf = Buffer.create 256 in
  (* The first and last bytes of the operator in [opbuf], or -1 if it is empty. *)
  let first_byte = ref (-1) and last_byte = ref (-1) in
  let add_lexeme l =
    let str = string_of_lexeme l in
    let n = String.length str in
      if n > 0 then
        begin
          let c = Char.code str.[0] in
            if !last_byte = -1 then first_byte := c
            else if not delimiter.(!last_byte) && not delimiter.(c) then Buffer.add_char opbuf ' ';
            Buffer.add_string opbuf str;
            last_byte := Char.code str.[n - 1]
        end
  in
  let first = ref true and prev_ends_delimiter = ref false in
    iter
      (fun op ->
         Buffer.clear opbuf;
         first_byte := -1;
         last_byte := -1;
         lexemes_of_op add_lexeme op;
         if not !first &&
            (!always_add_whitespace ||
             not (!prev_ends_delimiter || !first_byte >= 0 && delimiter.(!first_byte)))
         then
           Buffer.add_string out !whitespace;
         first := false;
         prev_ends_delimiter := !last_byte >= 0 && delimiter.(!last_byte);
         Buffer.add_buffer out opbuf)
      ops;
    (* Copy to the output in chunks, rather than via one whole-stream string. *)
    let len = Buffer.length out in
    let data = mkbytes len in
    let chunk = Bytes.create (min len 65536) in
    let rec copy pos =
      if pos < len then
        let n = min (Bytes.length chunk) (len - pos) in
          Buffer.blit out pos chunk 0 n;
          blit_string_to_bytes (Bytes.unsafe_to_string chunk) 0 data pos n;
          copy (pos + n)
    in
      copy 0;
    Pdf.Stream
      (ref
        (Pdf.Dictionary
          [("/Length", Pdf.Integer (bytes_size data))], Pdf.Got data))

(* A new, uncompressed, stream with the dictionary of [orig] (less its filters)
and the given data. *)
let stream_with_data pdf orig data =
  let d =
    match Pdf.direct pdf orig with
    | Pdf.Stream {contents = (Pdf.Dictionary d, _)} ->
        fold_left (fun d k -> List.remove_assoc k d) d ["/Filter"; "/F"; "/DecodeParms"; "/DP"; "/Length"]
    | _ -> []
  in
    Pdf.Stream
      (ref (Pdf.Dictionary (("/Length", Pdf.Integer (bytes_size data))::d), Pdf.Got data))

(* Remove comments from content. Where the scanner can find them, they are cut
out and everything else is left as it was: a stream with no comments is
returned as it is. Otherwise, the content is parsed (which drops comments) and
written as one stream. *)
let remove_comments pdf resources streams =
  if streams = [] then [] else
  let data = decoded_copies pdf streams in
  let spans = Array.make (length data) [] in
    match
      scan_content pdf resources data (fun k s e -> spans.(k) <- (s, e) :: spans.(k))
    with
    | (_, _, views) ->
        map2
          (fun (orig, b) spans ->
             if spans = [] then orig else
               let out = Buffer.create (Bytes.length b) in
               let pos =
                 fold_left
                   (fun pos (s, e) -> Buffer.add_subbytes out b pos (s - pos); e)
                   0 (rev spans)
               in
                 Buffer.add_subbytes out b pos (Bytes.length b - pos);
                 stream_with_data pdf orig (Pdfio.bytes_of_string (Buffer.contents out)))
          (combine streams views)
          (Array.to_list spans)
    | exception Unsure ->
        match stream_of_ops (parse_stream pdf resources data) with
        | Pdf.Stream {contents = (_, Pdf.Got b)} -> [stream_with_data pdf (hd streams) b]
        | _ -> assert false

let begin_artifact = Op_BMC "/Artifact"

let end_artifact = Op_EMC
