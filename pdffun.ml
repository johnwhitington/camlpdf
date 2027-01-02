open Pdfutil
open Pdfio

(* Types *)

(* Postscript calculator functions. *)
type calculator =
  | If of calculator list
  | IfElse of calculator list * calculator list
  | Bool of bool
  | Float of float
  | Int of int32
  | Abs | Add | Atan | Ceiling | Cos | Cvi | Cvr
  | Div | Exp | Floor | Idiv | Ln | Log | Mod
  | Mul | Neg | Round | Sin | Sqrt | Sub | Truncate
  | And | Bitshift | Eq | Ge | Gt | Le | Lt | Ne | Not
  | Or | Xor | Copy | Exch | Pop | Dup | Index | Roll

(* Sampled functions. *)
type sampled =
  {size : int list; 
   order : int;
   encode : float list;
   decode : float list;
   bps : int;
   samples : int32 array}

(* Interpolation functions. *)
and interpolation =
  {c0 : float list;
   c1 : float list;
   n : float}

(* Stitching functions. *)
and stitching =
  {functions : t list;
   bounds : float list;
   stitch_encode : float list}

(* Collect the above types into a single type. *)
and pdf_fun_kind =
  | Interpolation of interpolation
  | Stitching of stitching
  | Sampled of sampled
  | Calculator of calculator list

(* Main type. *)
and t =
  {func : pdf_fun_kind;
   domain : float list;
   range : float list option}

(* Printing functions *)

(* Build a string of a calculator function. This is a valid program, so reals are
written without exponents, which PDF does not allow. *)
let rec string_of_calculator_inner = function
  | If l ->
      string_of_calculator l ^ " if"
  | IfElse (l, l') ->
      string_of_calculator l ^ " " ^ string_of_calculator l' ^ " ifelse"
  | Bool true -> "true"
  | Bool false -> "false"
  | Float f -> Printf.sprintf "%.15f" f
  | Int i -> Int32.to_string i
  | Abs -> "abs" | Add -> "add" | Atan -> "atan" | Ceiling -> "ceiling"
  | Cos -> "cos" | Cvi -> "cvi" | Cvr -> "cvr" | Div -> "div"
  | Exp -> "exp" | Floor -> "floor" | Idiv -> "idiv" | Ln -> "ln"
  | Log -> "log" | Mod -> "mod" | Mul -> "mul" | Neg -> "neg"
  | Round -> "round" | Sin -> "sin" | Sqrt -> "sqrt" | Sub -> "sub"
  | Truncate -> "truncate" | And -> "and" | Bitshift -> "bitshift"
  | Eq -> "eq" | Ge -> "ge" | Gt -> "gt" | Le -> "le" | Lt -> "lt"
  | Ne -> "ne" | Not -> "not" | Or -> "or" | Xor -> "xor"
  | Copy -> "copy" | Exch -> "exch" | Pop -> "pop" | Dup -> "dup"
  | Index -> "index" | Roll -> "roll"

and string_of_calculator cs =
  let ops =
    fold_right ( ^ ) (interleave " " (map string_of_calculator_inner cs)) ""
  in
    "{" ^ ops ^ "}"

(* Print a function out for debug. *)
let rec print_function f =
  print_string "Domain...\n";
  print_floats f.domain;
  begin match f.range with
  | None -> print_string "null range\n"
  | Some values -> print_floats values
  end;
  match f.func with
  | Sampled s ->
      print_string "Sampled\n";
      print_string "size: ";
      print_ints s.size;
      print_string "order: ";
      print_int s.order;
      print_string "\nencode:\n";
      print_floats s.encode;
      print_string "decode:\n";
      print_floats s.decode;
      print_string "original bits per sample..\n";
      print_int s.bps;
      print_string "\ndata:\n";
      print_int32s (Array.to_list s.samples)
  | Interpolation i ->
      print_string "Interpolation\n";
      print_string "C0:\n";
      print_floats i.c0;
      print_string "C1:\n";
      print_floats i.c1;
      Printf.printf "n = %f\n" i.n;
  | Stitching s ->
      print_string "Stitching\n";
      iter print_function s.functions;
      print_string "Bounds:\n";
      print_floats s.bounds;
      print_string "Encode:\n";
      print_floats s.stitch_encode;
  | Calculator c ->
      print_string "Calculator:\n";
      print_string (string_of_calculator c)

(* Integers in calculator functions are 32 bit. A result or literal which is out
of range becomes a real, as in PostScript. *)
let int_or_float i =
  if i >= Int64.of_int32 Int32.min_int && i <= Int64.of_int32 Int32.max_int
    then Int (Int64.to_int32 i)
    else Float (Int64.to_float i)

let int_arithmetic op a b =
  int_or_float (op (Int64.of_int32 a) (Int64.of_int32 b))

(* Parsing Calculator Functions *)
let keyword_of_string = function
  | "abs" -> Abs | "add" -> Add | "atan" -> Atan | "ceiling" -> Ceiling
  | "cos" -> Cos | "cvi" -> Cvi | "cvr" -> Cvr | "div" -> Div | "exp" -> Exp
  | "floor" -> Floor | "idiv" -> Idiv | "ln" -> Ln | "log" -> Log
  | "mod" -> Mod | "mul" -> Mul | "neg" -> Neg | "round" -> Round
  | "sin" -> Sin | "sqrt" -> Sqrt | "sub" -> Sub
  | "truncate" -> Truncate | "and" -> And | "bitshift" -> Bitshift
  | "eq" -> Eq | "ge" -> Ge | "gt" -> Gt | "le" -> Le | "lt" -> Lt
  | "ne" -> Ne | "not" -> Not | "or" -> Or | "xor" -> Xor
  | "copy" -> Copy | "exch" -> Exch | "pop" -> Pop
  | "dup" -> Dup | "index" -> Index | "roll" -> Roll
  | s -> raise (Pdf.PDFError ("Type 4 function: unknown operator " ^ s))

(* Blank out comments, which extend to the end of the line. *)
let remove_comments s =
  let in_comment = ref false in
    String.map
      (fun c ->
         if c = '%' then set in_comment
         else if c = '\n' || c = '\r' then clear in_comment;
         if !in_comment then ' ' else c)
      s

let parse_calculator s =
  let error s = raise (Pdf.PDFError ("Type 4 function: " ^ s)) in
  (* Read up to and including the closing brace, returning what follows it. *)
  let rec block ops = function
    | Pdfgenlex.LexName "}"::t -> rev ops, t
    | Pdfgenlex.LexName "{"::t ->
        begin match block [] t with
        | l, Pdfgenlex.LexName "if"::t -> block (If l::ops) t
        | l, Pdfgenlex.LexName "{"::t ->
            begin match block [] t with
            | l', Pdfgenlex.LexName "ifelse"::t -> block (IfElse (l, l')::ops) t
            | _ -> error "expected ifelse"
            end
        | _ -> error "expected if or ifelse"
        end
    | Pdfgenlex.LexName "true"::t -> block (Bool true::ops) t
    | Pdfgenlex.LexName "false"::t -> block (Bool false::ops) t
    | Pdfgenlex.LexReal f::t -> block (Float f::ops) t
    | Pdfgenlex.LexInt i::t -> block (int_or_float (Int64.of_int i)::ops) t
    | Pdfgenlex.LexName x::t -> block (keyword_of_string x::ops) t
    | [] -> error "missing }"
    | _ -> error "bad lexeme"
  in
    match Pdfgenlex.lex_string (remove_comments s) with
    | Pdfgenlex.LexName "{"::t -> fst (block [] t)
    | _ -> error "missing {"

(* Parsing functions *)
let rec parse_function pdf f =
  let f = Pdf.direct pdf f in
    let getnum_direct o = Pdf.getnum pdf o in
      let domain =
        match Pdf.lookup_fail "No /Domain" pdf "/Domain" f with
        | Pdf.Array ns -> map getnum_direct ns
        | _ -> raise (Pdf.PDFError "Bad /Domain")
      in let range =
        match Pdf.lookup_direct pdf "/Range" f with
        | Some (Pdf.Array ns) -> Some (map getnum_direct ns)
        | _ -> None
      in
      let func =
        match Pdf.lookup_fail "no /FunctionType" pdf "/FunctionType" f with
        | Pdf.Integer 0 ->
            let size =
              match Pdf.lookup_fail "no /Size (sampled fun)" pdf "/Size" f with
              | Pdf.Array ns ->
                  map
                    (fun n ->
                     match Pdf.direct pdf n with
                     | Pdf.Integer n when n > 0 -> n
                     | _ -> raise (Pdf.PDFError "bad /Size (sampled fun)"))
                    ns
              | _ -> raise (Pdf.PDFError "Bad /Size (sampled fun)")
            in
              let order =
                match Pdf.lookup_direct pdf "/Order" f with
                | Some (Pdf.Integer n) -> n
                | _ -> 1
              in let encode =
                match Pdf.lookup_direct pdf "/Encode" f with
                | Some (Pdf.Array ns) when length ns = 2 * length size ->
                    map getnum_direct ns
                | _ ->
                    interleave_lists
                      (many 0. (length size))
                      (map (fun x -> float (x - 1)) size)
              in let decode =
                match Pdf.lookup_direct pdf "/Decode" f with
                | Some (Pdf.Array ns) -> map getnum_direct ns
                | _ ->
                    match range with
                    | Some r -> r
                    | None -> raise (Pdf.PDFError "No /Range")
              in
                let bitspersample =
                  match
                    Pdf.lookup_fail "no /BitsPerSample" pdf "/BitsPerSample" f
                  with
                  | Pdf.Integer (1 | 2 | 4 | 8 | 12 | 16 | 24 | 32 as i) -> i
                  | _ -> raise (Pdf.PDFError "Bad /BitsPerSample")
                in
                  let data =
                    Pdfcodec.decode_pdfstream pdf f; 
                    let samples =
                      fold_left ( * ) 1 size * (length decode / 2)
                    in let bitstream =
                      match f with
                      | Pdf.Stream {contents = _, Pdf.Got data} ->
                          (* Calculate as floats, since this might overflow. *)
                          let bits =
                            fold_left ( *. ) (float bitspersample) (map float size)
                            *. float (length decode / 2)
                          in
                            if bits > float (bytes_size data) *. 8. then
                              raise (Pdf.PDFError "Not enough data (sampled fun)");
                          Pdfio.bitbytes_of_input (Pdfio.input_of_bytes data)
                      | _ -> raise (Pdf.PDFError "Bad data (sampled fun)")

                    in
                      let data = Array.make samples 1l in
                        for i = 0 to Array.length data - 1 do
                          data.(i) <- Pdfio.getval_32 bitstream bitspersample
                        done;
                        data
                  in
                    Sampled
                     {size = size;
                      order = order;
                      encode = encode;
                      decode = decode;
                      bps = bitspersample;
                      samples = data}
        | Pdf.Integer 2 ->
            let c0 =
              match Pdf.lookup_direct pdf "/C0" f with
              | Some (Pdf.Array ns) -> map getnum_direct ns
              | _ -> [0.]
            in let c1 =
              match Pdf.lookup_direct pdf "/C1" f with
              | Some (Pdf.Array ns) -> map getnum_direct ns
              | _ -> [1.]
            in let n =
              getnum_direct (Pdf.lookup_fail "No /N in Type 2 fun" pdf "/N" f)
            in
              Interpolation {c0 = c0; c1 = c1; n = n}
        | Pdf.Integer 3 ->
            let functions =
              match Pdf.lookup_fail "no /Functions" pdf "/Functions" f with
              | Pdf.Array fs -> fs
              | _ -> raise (Pdf.PDFError "Bad /Functions")
            in let bounds =
              match Pdf.lookup_fail "no /Bounds" pdf "/Bounds" f with
              | Pdf.Array fs -> fs
              | _ -> raise (Pdf.PDFError "Bad /Bounds")
            in let encode =
              match Pdf.lookup_fail "no /Encode" pdf "/Encode" f with
              | Pdf.Array fs -> fs
              | _ -> raise (Pdf.PDFError "Bad /Bounds")
            in
              Stitching
                {functions = map (parse_function pdf) functions;
                 bounds = map getnum_direct bounds;
                 stitch_encode = map getnum_direct encode}
        | Pdf.Integer 4 ->
            (* Read contents of stream, build string, parse. *)
            Pdfcodec.decode_pdfstream pdf f;
            begin match f with
            | Pdf.Stream {contents = _, Pdf.Got data} ->
                Calculator (parse_calculator (string_of_bytes data))
            | _ -> raise (Pdf.PDFError "This is not a function")
            end
        | _ -> raise (Pdf.PDFError "Unknown function type")
      in
        {domain = domain; range = range; func = func}

(* Evaluating Sampled Functions *)

(* Inappropriate inputs have been given to a function. *)
exception BadFunctionEvaluation of string

(* If the interval is empty, the result is [ymin]. *)
let interpolate x xmin xmax ymin ymax =
  if xmin = xmax then ymin else
    ymin +. ((x -. xmin) *. ((ymax -. ymin) /. (xmax -. xmin)))

(* Samples are unsigned, but those of 32 bits are held in an int32. *)
let float_of_sample x =
  if x < 0l then i32tof x +. 4294967296. else i32tof x

(* Evaluate a sampled function, by linear interpolation in each dimension. We do
not support cubic spline interpolation (/Order 3), but use linear instead. *)
let eval_function_sampled f s clamped_inputs =
  let range =
    match f.range with
    | None -> raise (BadFunctionEvaluation "No Range")
    | Some r -> r
  in
    if
      length s.size <> length clamped_inputs
      || length s.encode <> 2 * length s.size
      || length s.decode <> length range
    then
      raise (BadFunctionEvaluation "Sampled function: bad arity");
    let d, d' = split (pairs_of_list f.domain)
    in let e, e' = split (pairs_of_list s.encode)
    in let dec, dec' = split (pairs_of_list s.decode) in
      (* 1. Encode the input values, and clip to the size of the table *)
      let encoded_inputs =
        map2
          (fun i s -> fmin (fmax i 0.) (float s -. 1.))
          (map5 interpolate clamped_inputs d d' e e')
          s.size
      in
        (* 2. Sum the samples at the corners of the cell containing the input,
        weighted by nearness. The first dimension varies fastest. *)
        let n = length range / 2 in
        let outputs = Array.make n 0. in
        let rec add_corners pos stride weight = function
          | [], _ | _, [] ->
              for x = 0 to n - 1 do
                outputs.(x) <-
                  outputs.(x) +. weight *. float_of_sample s.samples.(pos + x)
              done
          | i::is, size::sizes ->
              let low = floor i in
              let frac = i -. low in
              let pos = pos + toint low * stride in
              let rest = (is, sizes) in
                add_corners pos (stride * size) (weight *. (1. -. frac)) rest;
                if frac > 0. then
                  add_corners (pos + stride) (stride * size) (weight *. frac) rest
        in
          add_corners 0 n 1. (encoded_inputs, s.size);
          (* 3. Decode output values. They are clipped to the range later. *)
          let top = 2. ** float s.bps -. 1. in
            map3
              (fun x dmin dmax -> interpolate x 0. top dmin dmax)
              (Array.to_list outputs) dec dec'

(* Evaluating Calculator Functions *)

let calculator_error s =
  raise (BadFunctionEvaluation ("Type 4 function: " ^ s))

(* The result of a real operation. Division by zero, the square root of a
negative number and so on are errors. *)
let real f =
  match classify_float f with
  | FP_nan | FP_infinite -> calculator_error "undefined result"
  | _ -> Float f

(* Conversion by truncation. We must check the range explicitly, since the result
of Int32.of_float is otherwise unspecified, and differs in JavaScript. *)
let int32_of_real f =
  if f > -2147483649. && f < 2147483648.
    then Int32.of_float f
    else calculator_error "integer out of range"

let number = function
  | Int i -> i32tof i
  | Float f -> f
  | _ -> calculator_error "type error"

(* Some malformed functions have 1.0 where 1 is required, so we allow that. *)
let integer = function
  | Int i -> i
  | Float f when f = floor f -> int32_of_real f
  | _ -> calculator_error "type error"

(* A count of items, which must be present on the stack. *)
let count n stack =
  let n = integer n in
    if n < 0l then calculator_error "negative count";
    if n > i32ofi (length stack) then calculator_error "stack underflow";
    i32toi n

(* Positive shifts are to the left. Int32 shifts of 32 or more are unspecified. *)
let bitshift i shift =
  if shift <= -32l || shift >= 32l then 0l
  else if shift >= 0l then Int32.shift_left i (i32toi shift)
  else Int32.shift_right_logical i (-(i32toi shift))

(* Sine of an angle in degrees, exact at multiples of 90. *)
let sin_degrees a =
  match mod_float a 360. with
  | 0. | 180. | -180. -> 0.
  | 90. | -270. -> 1.
  | 270. | -90. -> -1.
  | a -> sin (rad_of_deg a)

let cos_degrees a =
  match mod_float a 360. with
  | 0. -> 1.
  | 180. | -180. -> -1.
  | 90. | -90. | 270. | -270. -> 0.
  | a -> cos (rad_of_deg a)

(* Halves round up, even when negative. *)
let round_half_up f =
  let low = floor f in
    if f -. low >= 0.5 then low +. 1. else low

(* Integers and reals may be compared. An int32 is exact as a float. *)
let equal a b =
  match a, b with
  | Bool a, Bool b -> a = b
  | Bool _, _ | _, Bool _ -> false
  | _ -> number a = number b

(* Prevents a malicious function from using 'copy' to exhaust memory. The standard
requires only 100. *)
let max_stack = 1000

(* Apply an operator to the stack, whose top is the head of the list. So, in the
patterns below, the second operand comes first. *)
let rec eval_operator stack op =
  match op, stack with
  | (Bool _ | Float _ | Int _), _ -> op::stack
  | If l, Bool b::r -> if b then fold_left eval_operator r l else r
  | IfElse (l, l'), Bool b::r -> fold_left eval_operator r (if b then l else l')
  (* Arithmetic *)
  | Add, Int b::Int a::r -> int_arithmetic Int64.add a b::r
  | Add, b::a::r -> real (number a +. number b)::r
  | Sub, Int b::Int a::r -> int_arithmetic Int64.sub a b::r
  | Sub, b::a::r -> real (number a -. number b)::r
  | Mul, Int b::Int a::r -> int_arithmetic Int64.mul a b::r
  | Mul, b::a::r -> real (number a *. number b)::r
  | Div, b::a::r -> real (number a /. number b)::r
  | (Idiv | Mod), b::a::r ->
      let a = integer a and b = integer b in
        if b = 0l then calculator_error "division by zero";
        int_arithmetic (if op = Idiv then Int64.div else Int64.rem) a b::r
  | Abs, Int a::r -> int_or_float (Int64.abs (Int64.of_int32 a))::r
  | Abs, a::r -> Float (fabs (number a))::r
  | Neg, Int a::r -> int_or_float (Int64.neg (Int64.of_int32 a))::r
  | Neg, a::r -> Float (-.(number a))::r
  | (Ceiling | Floor | Round | Truncate | Cvi), Int _::_ -> stack
  | Ceiling, a::r -> Float (ceil (number a))::r
  | Floor, a::r -> Float (floor (number a))::r
  | Round, a::r -> Float (round_half_up (number a))::r
  | Truncate, a::r -> Float (Float.trunc (number a))::r
  | Cvi, a::r -> Int (int32_of_real (number a))::r
  | Cvr, a::r -> Float (number a)::r
  | Sqrt, a::r -> real (sqrt (number a))::r
  | Sin, a::r -> Float (sin_degrees (number a))::r
  | Cos, a::r -> Float (cos_degrees (number a))::r
  | Atan, den::num::r ->
      let num = number num and den = number den in
        if num = 0. && den = 0. then calculator_error "undefined result";
        let angle = deg_of_rad (atan2 num den) in
          Float (if angle < 0. then angle +. 360. else angle)::r
  | Exp, exponent::base::r -> real (number base ** number exponent)::r
  | Ln, a::r -> real (log (number a))::r
  | Log, a::r -> real (log10 (number a))::r
  (* Comparison *)
  | Eq, b::a::r -> Bool (equal a b)::r
  | Ne, b::a::r -> Bool (not (equal a b))::r
  | Gt, b::a::r -> Bool (number a > number b)::r
  | Ge, b::a::r -> Bool (number a >= number b)::r
  | Lt, b::a::r -> Bool (number a < number b)::r
  | Le, b::a::r -> Bool (number a <= number b)::r
  (* Boolean and bitwise *)
  | And, Bool b::Bool a::r -> Bool (a && b)::r
  | And, b::a::r -> Int (Int32.logand (integer a) (integer b))::r
  | Or, Bool b::Bool a::r -> Bool (a || b)::r
  | Or, b::a::r -> Int (Int32.logor (integer a) (integer b))::r
  | Xor, Bool b::Bool a::r -> Bool (a <> b)::r
  | Xor, b::a::r -> Int (Int32.logxor (integer a) (integer b))::r
  | Not, Bool a::r -> Bool (not a)::r
  | Not, a::r -> Int (Int32.lognot (integer a))::r
  | Bitshift, shift::a::r -> Int (bitshift (integer a) (integer shift))::r
  (* Stack *)
  | Pop, _::r -> r
  | Exch, b::a::r -> a::b::r
  | Dup, a::_ -> a::stack
  | Copy, n::r ->
      let n = count n r in
        if n + length r > max_stack then calculator_error "stack overflow";
        take r n @ r
  | Index, n::r ->
      begin match drop r (count n r) with
      | a::_ -> a::r
      | [] -> calculator_error "stack underflow"
      end
  | Roll, j::n::r ->
      let n = count n r in
      let j = integer j in
        if n = 0 then r else
          (* Reduce first, so that j fits in an int, whatever its size. *)
          let j = (i32toi (Int32.rem j (i32ofi n)) + n) mod n in
          let items, rest = cleave r n in
          let top, others = cleave items j in
            others @ top @ rest
  | (If _ | IfElse _), _::_ -> calculator_error "type error"
  | _ -> calculator_error "stack underflow"

let eval_function_calculator clamped_inputs ops =
  let stack = rev_map (fun i -> Float i) clamped_inputs in
    rev_map number (fold_left eval_operator stack ops)

(* Evaluating functions *)

(* Evaluate a function on some inputs. *)
let rec eval_function f inputs =
  let rec clampvals vals domain =
    let clampval v d d' =
      if v < d then d else if v > d' then d' else v
    in
      match vals, domain with
      | [], [] -> []
      | v::vs, d::d'::ds ->
          clampval v d d'::clampvals vs ds
      | _ -> raise (BadFunctionEvaluation "Domain wrong")
  in
    let clamped_inputs = clampvals inputs f.domain in
      let outputs =
        match f.func with
        | Calculator ops ->
            eval_function_calculator clamped_inputs ops
        | Sampled s ->
            eval_function_sampled f s clamped_inputs 
        | Interpolation f ->
            begin match clamped_inputs with
            | [i] when length f.c0 = length f.c1 ->
                map2 (fun c0 c1 -> c0 +. i ** f.n *. (c1 -. c0)) f.c0 f.c1
            | _ -> raise (BadFunctionEvaluation "Interpolation")
            end
        | Stitching s ->
            match clamped_inputs, f.domain with
            | [i], [d0; d1] ->
                (* Each interval includes its lower bound but not its upper, save
                for the last, which includes both. *)
                let rec find low functions bounds encode =
                  match functions, bounds, encode with
                  | [f], _, e0::e1::_ -> f, low, d1, e0, e1
                  | f::_, b::_, e0::e1::_ when i < b -> f, low, b, e0, e1
                  | _::fs, b::bs, _::_::es -> find b fs bs es
                  | _ -> raise (BadFunctionEvaluation "stitching: functions")
                in
                  let f, low, high, e0, e1 =
                    find d0 s.functions s.bounds s.stitch_encode
                  in
                    eval_function f [interpolate i low high e0 e1]
            | _ -> raise (BadFunctionEvaluation "stitching: Bad arity")
      in
        let outputs = 
        match f.range with
        | None -> outputs
        | Some range -> clampvals outputs range
        in
          (* iter (Printf.printf "%f ") outputs;
          flprint "\n"; *)
          outputs

let funtype_of_function f =
  match f.func with
  | Interpolation _ -> 2
  | Stitching _ -> 3
  | Sampled _ -> 0
  | Calculator _ -> 4

let mkreal x = Pdf.Real x

let entries_of_interpolation i =
  ["/C0", Pdf.Array (map mkreal i.c0);
   "/C1", Pdf.Array (map mkreal i.c1);
   "/N", Pdf.Real i.n]

let rec entries_of_stitching pdf i =
  (* Add the functions as objects. *)
  let numbers =
    map (fun f -> Pdf.Indirect (Pdf.addobj pdf (pdfobject_of_function pdf f))) i.functions
  in
    ["/Functions", Pdf.Array numbers;
     "/Bounds", Pdf.Array (map mkreal i.bounds);
     "/Encode", Pdf.Array (map mkreal i.stitch_encode)]

and extra_entries_of_function pdf f =
  match f.func with
  | Interpolation i -> entries_of_interpolation i
  | Stitching s -> entries_of_stitching pdf s
  | Sampled s ->
      ["/Size", Pdf.Array (map (fun x -> Pdf.Integer x) s.size);
       "/BitsPerSample", Pdf.Integer s.bps;
       "/Order", Pdf.Integer s.order;
       "/Encode", Pdf.Array (map mkreal s.encode);
       "/Decode", Pdf.Array (map mkreal s.decode)]
  | Calculator _ -> []

(* Sampled and calculator functions are streams. *)
and data_of_function f =
  match f.func with
  | Interpolation _ | Stitching _ -> None
  | Calculator c -> Some (bytes_of_string (string_of_calculator c))
  | Sampled s ->
      let b = Pdfio.make_write_bitstream () in
        Array.iter
          (fun sample ->
             for bit = s.bps - 1 downto 0 do
               Pdfio.putbit b
                 (i32toi (Int32.logand (Int32.shift_right_logical sample bit) 1l))
             done)
          s.samples;
        Some (Pdfio.bytes_of_write_bitstream b)

and pdfobject_of_function pdf f =
  let domain =
    Pdf.Array (map (function x -> Pdf.Real x) f.domain)
  in let range =
    match f.range with
    | None -> []
    | Some fs -> ["/Range", Pdf.Array (map (function x -> Pdf.Real x) fs)]
  in
    let entries =
      ["/FunctionType", Pdf.Integer (funtype_of_function f); "/Domain", domain]
      @ range @ extra_entries_of_function pdf f
    in
      match data_of_function f with
      | None -> Pdf.Dictionary entries
      | Some data ->
          let length = ("/Length", Pdf.Integer (bytes_size data)) in
            Pdf.Stream {contents = (Pdf.Dictionary (length::entries), Pdf.Got data)}
