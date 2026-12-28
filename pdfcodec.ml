open Pdfutil
open Pdfio

let debug = ref false

(* Zlib inflate level *)
let flate_level = ref 6

(* Get the next non-whitespace character in a stream. *)
let rec get_streamchar s =
  match s.input_byte () with
  | x when x = no_more ->
      raise End_of_file
  | x ->
      let chr = Char.unsafe_chr x in
        if Pdf.is_whitespace chr then get_streamchar s else chr

(* Raised if there was bad data. *)
exception Couldn'tDecodeStream of string

(* Raised if the codec was not supported. *)
exception DecodeNotSupported of string

(* ASCIIHex *)

(* We build a list of decoded characters from the input stream, and then
convert this to the output stream. *)
let encode_ASCIIHex stream =
  let size = bytes_size stream in
    let stream' = mkbytes (size * 2 + 1) in
      bset stream' (size * 2) (int_of_char '>'); (* ['>'] is end-of-data *)
      for p = 0 to size - 1 do
        let chars = explode (Printf.sprintf "%02X" (bget stream p)) in
          bset stream' (p * 2) (int_of_char (hd chars));
          bset stream' (p * 2 + 1) (int_of_char (hd (tl chars)))
      done;
      stream'

(* Decode ASCIIHex *)

(* Value of a hex digit, or -1 if not one. *)
let hexval = function
  | '0'..'9' as c -> Char.code c - 48
  | 'a'..'f' as c -> Char.code c - 87
  | 'A'..'F' as c -> Char.code c - 55
  | _ -> -1

let decode_ASCIIHex i =
  let output = Buffer.create 4096 in
  let enddata = ref false in
    try
      while not !enddata do
        let b = get_streamchar i in
          let b' = get_streamchar i in
            if b = '>' then
              (* Rewind for inline images *)
              begin set enddata; rewind i end
            else
              let h = hexval b in
                if h < 0 then raise Not_found (*r Bad data. *) else
                  if b' = '>' then
                    begin Buffer.add_char output (Char.unsafe_chr (h lsl 4)); set enddata end
                  else
                    let l = hexval b' in
                      if l < 0 then raise Not_found else
                        Buffer.add_char output (Char.unsafe_chr ((h lsl 4) lor l))
      done;
      bytes_of_caml_bytes (Buffer.to_bytes output)
    with
      | End_of_file ->
          (* We ran out of data. This is a normal exit. *)
          bytes_of_caml_bytes (Buffer.to_bytes output)
      | Not_found ->
          raise (Couldn'tDecodeStream "ASCIIHex")

(* ASCII85. A group of n < 5 characters at the end is padded with 'u' and gives
   n - 1 bytes. A 'z' or '~' ends any partial group first. *)
let decode_ASCII85 i =
  let output = Buffer.create 4096 in
  let acc = ref 0 in
  let n = ref 0 in
  let flush () =
    if !n > 1 then
      begin
        let v = ref !acc in
          for _ = !n to 4 do v := !v * 85 + 84 done;
          let v = !v land 0xFFFFFFFF in
            for k = 0 to !n - 2 do
              Buffer.add_char output (Char.unsafe_chr ((v lsr (24 - 8 * k)) land 0xFF))
            done
      end;
    acc := 0;
    n := 0
  in
    try
      let fin = ref false in
        while not !fin do
          match get_streamchar i with
          | 'z' -> flush (); Buffer.add_string output "\000\000\000\000"
          | '~' -> flush (); fin := true
          | c when c >= '!' && c <= 'u' ->
              acc := !acc * 85 + (Char.code c - 33);
              incr n;
              if !n = 5 then
                begin
                  let v = !acc land 0xFFFFFFFF in
                    Buffer.add_char output (Char.unsafe_chr (v lsr 24));
                    Buffer.add_char output (Char.unsafe_chr ((v lsr 16) land 0xFF));
                    Buffer.add_char output (Char.unsafe_chr ((v lsr 8) land 0xFF));
                    Buffer.add_char output (Char.unsafe_chr (v land 0xFF));
                    acc := 0;
                    n := 0
                end
          | _ -> raise Exit
        done;
        bytes_of_caml_bytes (Buffer.to_bytes output)
    with
      _ -> raise (Pdf.PDFError "Error decoding ASCII85 stream")

(* Encode a single symbol set. *)
let encode_4bytes = function
  | [b1; b2; b3; b4] ->
      let ( * ), ( - ), ( / ), rem = Int64.mul, Int64.sub, Int64.div, Int64.rem in
        let numbers =
          [i64ofi (int_of_char b1) * i64ofi (pow 3 256);
           i64ofi (int_of_char b2) * i64ofi (pow 2 256);
           i64ofi (int_of_char b3) * i64ofi (pow 1 256);
           i64ofi (int_of_char b4) * i64ofi (pow 0 256)]
        in
          let t = fold_left Int64.add Int64.zero numbers in
          let one85 = i64ofi (pow 1 85) in
          let two85 = i64ofi (pow 2 85) in
          let three85 = i64ofi (pow 3 85) in
          let zero85 = i64ofi (pow 0 85) in
          let four85 = i64ofi (pow 4 85) in
          let t, c5 = t - rem t one85, rem t one85 / zero85 in
          let t, c4 = t - rem t two85, rem t two85 / one85 in
          let t, c3 = t - rem t three85, rem t three85 / two85 in
          let t, c2 = t - rem t four85, rem t four85 / three85 in
            i64toi (t / four85), i64toi c2, i64toi c3, i64toi c4, i64toi c5
  | _ -> assert false

(* Encode a stream. *)
let encode_ASCII85 stream =
  let output = ref []
  in let enddata = ref false
  in let istream = input_of_bytes stream in
    while not !enddata do
      let b1 = istream.input_char () in
      let b2 = istream.input_char () in
      let b3 = istream.input_char () in
      let b4 = istream.input_char () in
        match b1, b2, b3, b4 with
        | Some b1, Some b2, Some b3, Some b4 ->
            output := [b1; b2; b3; b4]::!output
        | Some b1, Some b2, Some b3, None ->
            set enddata; output := [b1; b2; b3]::!output
        | Some b1, Some b2, None, None ->
            set enddata; output := [b1; b2]::!output
        | Some b1, None, None, None ->
            set enddata; output := [b1]::!output
        | None, _, _, _ -> set enddata
        | _ -> assert false
    done;
    let fix k = char_of_int (k + 33) in
      let charlists' =
        rev_map
          (fun l ->
             let len = length l in
               if len < 4
               then
                 let l' = l @ (many '\000' (4 - len)) in
                   let c1, c2, c3, c4, c5 = encode_4bytes l' in
                     take [fix c1; fix c2; fix c3; fix c4; fix c5] (len + 1)
               else
                   let c1, c2, c3, c4, c5 = encode_4bytes l in
                     if c1 + c2 + c3 + c4 + c5 = 0
                       then ['z']
                       else [fix c1; fix c2; fix c3; fix c4; fix c5])
          !output
        in
          bytes_of_charlist (flatten charlists' @ ['~'; '>'])

(* Flate *)

(* Make a bytes from a list of strings by taking the contents, in order
from the items, in order. *)
let rec total_length n = function
 | [] -> n
 | h::t -> total_length (n + String.length h) t

let bytes_of_strings_rev strings =
  let len = total_length 0 strings in
    let s = mkbytes len
    and pos = ref len in
      iter
        (fun str ->
           let l = String.length str in
             pos := !pos - l;
             blit_string_to_bytes str 0 s !pos l)
        strings;
      s

let flate_process f data =
  let strings = ref []
  and pos = ref 0
  and inlength = bytes_size data in
    let input =
      (fun buf ->
         let s = Bytes.length buf in
           let towrite = min (inlength - !pos) s in
             blit_bytes_to_caml_bytes data !pos buf 0 towrite;
             pos := !pos + towrite;
             towrite)
    and output =
      (fun buf length ->
         if length > 0 then strings =| Bytes.sub_string buf 0 length)
    in
      f input output;
      bytes_of_strings_rev !strings

(* This is for reading zlib compressed things in streams where we need to
commence lexing straightaway afterwards. And so, we can only supply one byte at
a time, continuing until zlib has finished uncompressing. *)
let decode_flate_input i =
  let strings = ref [] in
    let input =
      (fun buf ->
         let s = Bytes.length buf in
           if s > 0 then
             begin
               match i.input_byte () with
               | x when x = no_more -> raise End_of_file
               | x -> Bytes.unsafe_set buf 0 (char_of_int x); 1
             end
           else 0)
    and output =
      (fun buf length ->
         if length > 0 then strings =| Bytes.sub_string buf 0 length)
    in
      Pdfflate.uncompress input output;
      bytes_of_strings_rev !strings

(* js_of_ocaml only *)
external camlpdf_caml_zlib_compress : string -> string = "camlpdf_caml_zlib_compress"
external camlpdf_caml_zlib_decompress : string -> string = "camlpdf_caml_zlib_decompress"

let is_js =
  match Sys.backend_type with Sys.Other "js_of_ocaml" -> true | _ -> false

(* Each domain has its own zlib streams, made on first use and freed when the
domain finishes. A stream is reset after each use, including a failed one, so
that one stream's result never depends on what the stream was used for before.
*)
let domain_local_zstream make finish =
  Domain.DLS.new_key
    (fun () ->
       let s = make () in
         Domain.at_exit (fun () -> finish s);
         s)

(* A deflate stream's compression level is fixed when it is made, and resetting
it keeps that level. So we remember the level, and make a new stream if
flate_level has changed since. *)
type deflate_stream =
  {mutable level : int;
   mutable zs : Pdfflate.stream}

let encode_flate_shared_stream =
  domain_local_zstream
    (fun () -> let level = !flate_level in {level; zs = Pdfflate.deflate_stream ~level ()})
    (fun d -> Pdfflate.deflate_end d.zs)

let encode_flate stream =
  if is_js then
    bytes_of_string (camlpdf_caml_zlib_compress (string_of_bytes stream))
  else
    let d = Domain.DLS.get encode_flate_shared_stream in
    let level = !flate_level in
      if d.level <> level then
        begin
          (* Make the new stream first, so that if this fails, d is unchanged. *)
          let zs = Pdfflate.deflate_stream ~level () in
            Pdfflate.deflate_end d.zs;
            d.zs <- zs;
            d.level <- level
        end;
      match flate_process (Pdfflate.compress ~stream:d.zs) stream with
      | r -> Pdfflate.deflate_reset d.zs; r
      | exception e -> Pdfflate.deflate_reset d.zs; raise e

(*let debug_stream_serial = ref 0*)

let debug_stream s =
  Pdfe.log "First 50 bytes\n";
  for x = 0 to 50 do
    Pdfe.log (Printf.sprintf "%C = %i\n" (char_of_int (bget s x)) (bget s x))
  done
  (*(* Write stream to current directory as <length>_<serial>.zlib *)
  let name = string_of_int (bytes_size s) ^ "_" ^ string_of_int !debug_stream_serial ^ ".zlib" in
    Pdfe.log (Printf.sprintf "Writing %s\n" name);
    debug_stream_serial += 1;
    let fh = open_out_bin name in
      for x = 0 to bytes_size s - 1 do
        output_byte fh (bget s x)
      done;
      close_out fh*)

let decode_flate_shared_stream =
  domain_local_zstream (fun () -> Pdfflate.inflate_stream ()) Pdfflate.inflate_end

(* Decode, raising Pdfflate.Error on failure. Logs nothing, so may be run on any
domain. *)
let decode_flate_nolog stream =
  if bytes_size stream = 0 then mkbytes 0 else (* Accept the empty stream. *)
    if is_js then
      bytes_of_string (camlpdf_caml_zlib_decompress (string_of_bytes stream))
    else
      let zs = Domain.DLS.get decode_flate_shared_stream in
        match flate_process (Pdfflate.uncompress ~stream:zs) stream with
        | r -> Pdfflate.inflate_reset zs; r
        | exception e -> Pdfflate.inflate_reset zs; raise e

let decode_flate stream =
    try decode_flate_nolog stream with
      Pdfflate.Error (a, b) ->
        if !debug then debug_stream stream;
        raise (Couldn'tDecodeStream ("Flate" ^ " " ^ a ^ " " ^ b ^ " length " ^ string_of_int (bytes_size stream)))

(* LZW *)

(* Decode LZW. *)
let decode_lzw early i =
  let prefix_code = Array.make 8192 0
  and append_character = Array.make 8192 0
  and bit_count = ref 0
  and bit_buffer = ref 0l
  and endflush = ref 4
  and code_length = ref 9
  and next_code = ref 258
  and new_code = ref 0
  and old_code = ref 256
  and character = ref 0 in
    let rec decode_string code str =
      if code > 255 then
        decode_string prefix_code.(code) (append_character.(code)::str)
      else
        code::str
    and input_code stream =
      while !bit_count <= 24 do
        let streambyte =
          match stream.input_byte () with
          | b when b = no_more ->
              if !endflush = 0 then raise End_of_file else (decr endflush; 0)
          | b -> b
        in
          bit_buffer :=
            lor32 !bit_buffer (lsl32 (i32ofi streambyte) (24 - !bit_count));
          bit_count += 8
      done;
      let result = Int32.to_int (lsr32 !bit_buffer (32 - !code_length)) in
        bit_buffer := lsl32 !bit_buffer !code_length;
        bit_count -= !code_length;
        result
    and strip_cleartable_codes stream =
      while !old_code = 256 do
        old_code := input_code stream
      done
    and reset_table () =
      next_code := 258;
      code_length := 9;
      old_code := 256
    in
      bit_count := 0; bit_buffer := 0l;
      endflush := 4; reset_table ();
        let outstream, data = input_output_of_bytes 16034
        and finished = ref false in
          strip_cleartable_codes i;
          match !old_code with
          | 257 -> mkbytes 0
          | _ ->
              character := !old_code;
              outstream.output_byte !old_code;
              while not !finished do
                new_code := input_code i;
                match !new_code with
                | 257 -> set finished
                | 256 ->
                   reset_table ();
                   set_array prefix_code 0;
                   set_array append_character 0;
                   strip_cleartable_codes i;
                   character := !old_code;
                   outstream.output_byte !old_code
                | _ ->
                  let chars =
                    if !new_code >= !next_code
                      then (decode_string !old_code []) @ [!character]
                      else decode_string !new_code []
                  in
                    character := hd chars;
                    iter outstream.output_byte chars;
                    prefix_code.(!next_code) <- !old_code;
                    append_character.(!next_code) <- !character;
                    incr next_code;
                    old_code := !new_code;
                    match !next_code + early with
                    | 512 | 1024 | 2048 -> incr code_length
                    | _ -> ()
              done;
              extract_bytes_from_input_output outstream data 

(* CCITT *)

(* Code tables, as (code, length in bits), MSB first. The terminating codes are
   for run lengths 0..63, the make-up codes for 64, 128, ... 2560. The make-up
   codes from 1792 upwards are shared by white and black. *)

let ccitt_white_term =
  [|0x035,  8; 0x007,  6; 0x007,  4; 0x008,  4; 0x00b,  4; 0x00c,  4;
    0x00e,  4; 0x00f,  4; 0x013,  5; 0x014,  5; 0x007,  5; 0x008,  5;
    0x008,  6; 0x003,  6; 0x034,  6; 0x035,  6; 0x02a,  6; 0x02b,  6;
    0x027,  7; 0x00c,  7; 0x008,  7; 0x017,  7; 0x003,  7; 0x004,  7;
    0x028,  7; 0x02b,  7; 0x013,  7; 0x024,  7; 0x018,  7; 0x002,  8;
    0x003,  8; 0x01a,  8; 0x01b,  8; 0x012,  8; 0x013,  8; 0x014,  8;
    0x015,  8; 0x016,  8; 0x017,  8; 0x028,  8; 0x029,  8; 0x02a,  8;
    0x02b,  8; 0x02c,  8; 0x02d,  8; 0x004,  8; 0x005,  8; 0x00a,  8;
    0x00b,  8; 0x052,  8; 0x053,  8; 0x054,  8; 0x055,  8; 0x024,  8;
    0x025,  8; 0x058,  8; 0x059,  8; 0x05a,  8; 0x05b,  8; 0x04a,  8;
    0x04b,  8; 0x032,  8; 0x033,  8; 0x034,  8|]

let ccitt_black_term =
  [|0x037, 10; 0x002,  3; 0x003,  2; 0x002,  2; 0x003,  3; 0x003,  4;
    0x002,  4; 0x003,  5; 0x005,  6; 0x004,  6; 0x004,  7; 0x005,  7;
    0x007,  7; 0x004,  8; 0x007,  8; 0x018,  9; 0x017, 10; 0x018, 10;
    0x008, 10; 0x067, 11; 0x068, 11; 0x06c, 11; 0x037, 11; 0x028, 11;
    0x017, 11; 0x018, 11; 0x0ca, 12; 0x0cb, 12; 0x0cc, 12; 0x0cd, 12;
    0x068, 12; 0x069, 12; 0x06a, 12; 0x06b, 12; 0x0d2, 12; 0x0d3, 12;
    0x0d4, 12; 0x0d5, 12; 0x0d6, 12; 0x0d7, 12; 0x06c, 12; 0x06d, 12;
    0x0da, 12; 0x0db, 12; 0x054, 12; 0x055, 12; 0x056, 12; 0x057, 12;
    0x064, 12; 0x065, 12; 0x052, 12; 0x053, 12; 0x024, 12; 0x037, 12;
    0x038, 12; 0x027, 12; 0x028, 12; 0x058, 12; 0x059, 12; 0x02b, 12;
    0x02c, 12; 0x05a, 12; 0x066, 12; 0x067, 12|]

let ccitt_white_makeup =
  [|0x01b,  5; 0x012,  5; 0x017,  6; 0x037,  7; 0x036,  8; 0x037,  8;
    0x064,  8; 0x065,  8; 0x068,  8; 0x067,  8; 0x0cc,  9; 0x0cd,  9;
    0x0d2,  9; 0x0d3,  9; 0x0d4,  9; 0x0d5,  9; 0x0d6,  9; 0x0d7,  9;
    0x0d8,  9; 0x0d9,  9; 0x0da,  9; 0x0db,  9; 0x098,  9; 0x099,  9;
    0x09a,  9; 0x018,  6; 0x09b,  9; 0x008, 11; 0x00c, 11; 0x00d, 11;
    0x012, 12; 0x013, 12; 0x014, 12; 0x015, 12; 0x016, 12; 0x017, 12;
    0x01c, 12; 0x01d, 12; 0x01e, 12; 0x01f, 12|]

let ccitt_black_makeup =
  [|0x00f, 10; 0x0c8, 12; 0x0c9, 12; 0x05b, 12; 0x033, 12; 0x034, 12;
    0x035, 12; 0x06c, 13; 0x06d, 13; 0x04a, 13; 0x04b, 13; 0x04c, 13;
    0x04d, 13; 0x072, 13; 0x073, 13; 0x074, 13; 0x075, 13; 0x076, 13;
    0x077, 13; 0x052, 13; 0x053, 13; 0x054, 13; 0x055, 13; 0x05a, 13;
    0x05b, 13; 0x064, 13; 0x065, 13; 0x008, 11; 0x00c, 11; 0x00d, 11;
    0x012, 12; 0x013, 12; 0x014, 12; 0x015, 12; 0x016, 12; 0x017, 12;
    0x01c, 12; 0x01d, 12; 0x01e, 12; 0x01f, 12|]

(* The end-of-line code, shared by white and black. *)
let ccitt_eol = (0x001, 12)

(* Fast MSB-first bit reader. It takes exactly one byte at a time from the
   input, as needed, so the input is left just after the last byte used. This
   matters for inline images. *)
type ccitt_reader =
  {rinput : input;
   mutable racc : int;
   mutable rbits : int}

let ccitt_getbit r =
  if r.rbits = 0 then
    begin
      let b = r.rinput.input_byte () in
        if b = no_more then raise End_of_file;
        r.racc <- b;
        r.rbits <- 7;
        b lsr 7
    end
  else
    begin
      r.rbits <- r.rbits - 1;
      (r.racc lsr r.rbits) land 1
    end

(* Binary tries for decoding. Entry [2n + b] of the array is the result of
   following bit [b] from node [n]: 0 means no such code, a positive number is
   the next node, and a negative number [e] is a leaf for value [-e - 2]. The
   root is node 0. *)
let ccitt_make_trie codes =
  let t = Array.make 4096 0 in
  let next = ref 1 in
    List.iter
      (fun ((code, len), v) ->
         let node = ref 0 in
           for i = len - 1 downto 1 do
             let slot = 2 * !node + (code lsr i) land 1 in
               if t.(slot) > 0 then node := t.(slot) else
               if t.(slot) < 0 then failwith "ccitt_make_trie" else
                 begin t.(slot) <- !next; node := !next; incr next end
           done;
           let slot = 2 * !node + code land 1 in
             if t.(slot) <> 0 then failwith "ccitt_make_trie";
             t.(slot) <- -v - 2)
      codes;
    t

(* Read a code with a trie. On an invalid code, we consume bits up to [maxlen]
   before failing, so that running out of data is reported as End_of_file just
   as it would be for a valid code. *)
let ccitt_read_code t maxlen r =
  let rec walk node consumed =
    let e = Array.get t (2 * node + ccitt_getbit r) in
      if e > 0 then walk e (consumed + 1)
      else if e < 0 then -e - 2
      else
        begin
          for _ = consumed + 2 to maxlen do ignore (ccitt_getbit r) done;
          raise (Failure "bad CCITT code")
        end
  in
    walk 0 0

let ccitt_run_trie term makeup =
  ccitt_make_trie
    ((ccitt_eol, -1)
     :: Array.to_list (Array.mapi (fun i c -> (c, i)) term)
      @ Array.to_list (Array.mapi (fun i c -> (c, (i + 1) * 64)) makeup))

let ccitt_white_trie = ccitt_run_trie ccitt_white_term ccitt_white_makeup

let ccitt_black_trie = ccitt_run_trie ccitt_black_term ccitt_black_makeup

(* Read a run length. A make-up code is followed by more codes. -1 means EOL. *)
let rec ccitt_read_white r =
  let v = ccitt_read_code ccitt_white_trie 12 r in
    if v >= 64 then v + ccitt_read_white r else v

let rec ccitt_read_black r =
  let v = ccitt_read_code ccitt_black_trie 13 r in
    if v >= 64 then v + ccitt_read_black r else v

(* Group 4 modes. Vertical n is represented by 3 + n, so that 0..6 are the
   vertical modes, with n = -3..3. *)
let ccitt_horizontal = 7
let ccitt_pass = 8
let ccitt_uncompressed = 9
let ccitt_eofb = 10

let ccitt_mode_trie =
  ccitt_make_trie
    [(0x1, 1), 3; (0x3, 3), 2; (0x2, 3), 4; (0x1, 3), ccitt_horizontal;
     (0x1, 4), ccitt_pass; (0x3, 6), 1; (0x2, 6), 5; (0x3, 7), 0; (0x2, 7), 6;
     (0xf, 12), ccitt_uncompressed; (0x1, 12), ccitt_eofb]

let ccitt_read_mode r =
  match ccitt_read_code ccitt_mode_trie 12 r with
  | m when m = ccitt_eofb ->
      (* The second EOL of the EOFB *)
      let v = ref 0 in
        for _ = 1 to 12 do v := (!v lsl 1) lor ccitt_getbit r done;
        if !v <> 1 then raise (Failure "Not a valid code on EOFB");
        m
  | m -> m

(* A line, represented by its changing elements: the strictly increasing
   positions at which the colour changes, the line starting white. Pixel p is
   white if and only if an even number of changing elements are <= p. The
   cursor speeds up lookups, which mostly move forward a little at a time. *)
type ccitt_line =
  {mutable trans : int array;
   mutable ntrans : int;
   mutable cursor : int}

let ccitt_make_line c =
  {trans = Array.make (c + 1) 0; ntrans = 0; cursor = 0}

(* Move the cursor so that it is the number of changing elements <= p. *)
let ccitt_seek l p =
  let t = l.trans in
    while l.cursor > 0 && Array.get t (l.cursor - 1) > p do l.cursor <- l.cursor - 1 done;
    while l.cursor < l.ntrans && Array.get t l.cursor <= p do l.cursor <- l.cursor + 1 done

(* First position >= p in a line of c pixels which is white (if [white]) or
   black (if not), or c if there is none. *)
let ccitt_firstcol l c p white =
  if p >= c then p else
    begin
      ccitt_seek l p;
      if (l.cursor land 1 = 0) = white then p
      else if l.cursor < l.ntrans then Array.get l.trans l.cursor
      else c
    end

(* First position > p in a line of c pixels at which the colour changes, or c. *)
let ccitt_nextchange l c p =
  if p >= c then c else
    begin
      ccitt_seek l p;
      if l.cursor < l.ntrans then Array.get l.trans l.cursor else c
    end

(* Set bits [a, b) of buf, MSB first, to 1 (if [one]) or 0. *)
let ccitt_setbits buf a b one =
  if a < b then
    let apply i m =
      let x = Char.code (Bytes.get buf i) in
        Bytes.set buf i (Char.chr (if one then x lor m else x land (lnot m) land 0xff))
    in
    let fa = a lsr 3 and fb = (b - 1) lsr 3 in
    let headmask = 0xff lsr (a land 7) in
    let tailmask = (0xff lsl (7 - (b - 1) land 7)) land 0xff in
      if fa = fb then apply fa (headmask land tailmask) else
        begin
          apply fa headmask;
          if fb - fa > 1 then Bytes.fill buf (fa + 1) (fb - fa - 1) (if one then '\255' else '\000');
          apply fb tailmask
        end

(* Decode a CCITT-encoded stream. Parameter names:
 eol -- /EndOfLine
 eba -- /EncodedByteAlign
 eob -- /EndOfBlock
 bone -- /BlackIs1
 dra -- /DamagedRowsBeforeError
 c -- /Columns
 r -- /Rows
*)
let decode_CCITTFax k eol eba c r eob bone dra input =
  if k > 0 then raise (DecodeNotSupported "CCITTFax k > 0") else
  if c < 0 then raise (Failure "Bad CCITT stream") else
  if c = 0 then mkbytes 0 else
    let b = {rinput = input; racc = 0; rbits = 0} in
    let stride = (c + 7) / 8 in
    let output = Buffer.create (if r > 0 then min (stride * r) 0x1000000 else 65536) in
    let linebuf = Bytes.create stride in
    (* The reference line, initially all white, and the line being decoded. *)
    let refl = ref (ccitt_make_line c) in
    let curl = ref (ccitt_make_line c) in
    (* Colour of the last pixel decoded in this line, white at the start. *)
    let lastwhite = ref true in
    let column = ref 0 in
    let row = ref 0 in
    let white = ref true in
    let output_line () =
      let l = !curl in
        Bytes.fill linebuf 0 stride (if bone then '\000' else '\255');
        let i = ref 0 in
          while !i < l.ntrans do
            let e = if !i + 1 < l.ntrans then l.trans.(!i + 1) else c in
              ccitt_setbits linebuf l.trans.(!i) e bone;
              i := !i + 2
          done;
          (* Padding bits are zero *)
          if c land 7 <> 0 then ccitt_setbits linebuf c (stride * 8) false;
          Buffer.add_bytes output linebuf
    in
    let output_span l w =
      if l < 0 || !column + l > c then raise (Failure "Bad CCITT stream");
      if l > 0 then
        begin
          if w <> !lastwhite then
            begin
              let cl = !curl in
                cl.trans.(cl.ntrans) <- !column;
                cl.ntrans <- cl.ntrans + 1;
                lastwhite := w
            end;
          column := !column + l
        end
    in
    let firstcol p w = ccitt_firstcol !refl c p w in
    (* Careful to skip imaginary white at beginning *)
    let start () = if !column = 0 && !white then 0 else firstcol !column !white in
    let find_b1 () = firstcol (start ()) (not !white) in
    let find_b2 () = firstcol (find_b1 ()) !white in
      try
        while true do
          if !column >= c then
            begin
              output_line ();
              let l = !refl in
                refl := !curl;
                curl := l;
                l.ntrans <- 0;
                l.cursor <- 0;
                !refl.cursor <- 0;
                lastwhite := true;
                column := 0;
                white := true;
                if eba then b.rbits <- 0;
                incr row;
                if !row >= r && r > 0 then raise End_of_file
            end
          else if k < 0 then
            (* Group 4 *)
            begin match ccitt_read_mode b with
            | m when m <= 6 ->
                (* Vertical *)
                output_span (find_b1 () - !column - (m - 3)) !white;
                white := not !white
            | m when m = ccitt_horizontal ->
                if !white then
                  begin
                    output_span (ccitt_read_white b) true;
                    output_span (ccitt_read_black b) false
                  end
                else
                  begin
                    output_span (ccitt_read_black b) false;
                    output_span (ccitt_read_white b) true
                  end
            | m when m = ccitt_pass ->
                output_span (find_b2 () - !column) !white
            | m when m = ccitt_eofb -> raise End_of_file
            | _ -> raise (DecodeNotSupported "CCITT Uncompressed")
            end
          else
            (* Group 3 *)
            begin match (if !white then ccitt_read_white else ccitt_read_black) b with
            | -1 ->
                (* Pad it out *)
                if !column > 0 then output_span (c - !column) true
            | l ->
                output_span l !white;
                white := not !white
            end
        done;
        mkbytes 0
      with
      | End_of_file -> bytes_of_caml_bytes (Buffer.to_bytes output)
      | _ -> raise (Failure "Bad CCITT Stream")

(* Fast MSB-first bit writer. *)
type ccitt_writer =
  {wbuf : Buffer.t;
   mutable wacc : int;
   mutable wn : int}

let ccitt_make_writer () =
  {wbuf = Buffer.create 65536; wacc = 0; wn = 0}

let ccitt_put w (code, len) =
  w.wacc <- (w.wacc lsl len) lor code;
  w.wn <- w.wn + len;
  while w.wn >= 8 do
    w.wn <- w.wn - 8;
    Buffer.add_char w.wbuf (Char.chr ((w.wacc lsr w.wn) land 0xff))
  done;
  w.wacc <- w.wacc land ((1 lsl w.wn) - 1)

(* Pad to a byte boundary with zeroes, and return the output *)
let ccitt_writer_contents w =
  if w.wn > 0 then ccitt_put w (0, 8 - w.wn);
  bytes_of_caml_bytes (Buffer.to_bytes w.wbuf)

(* Write a run length. *)
let rec ccitt_put_run w white n =
  let term, makeup =
    if white then ccitt_white_term, ccitt_white_makeup else ccitt_black_term, ccitt_black_makeup
  in
    if n >= 2560 then
      begin
        ccitt_put w makeup.(39);
        ccitt_put_run w white (n - 2560)
      end
    else if n >= 64 then
      begin
        ccitt_put w makeup.(n / 64 - 1);
        ccitt_put w term.(n mod 64)
      end
    else if n >= 0 then
      ccitt_put w term.(n)
    else
      raise (Pdf.PDFError "ccitt_put_run: negative run")

(* Find the changing elements of row y of 1bpp data (1 = white) with the given
   stride, filling in line. *)
let ccitt_row_transitions stream stride columns y l =
  let base = y * stride in
  let n = ref 0 in
  let white = ref true in
    for i = 0 to stride - 1 do
      let byte = bget stream (base + i) in
      let x0 = i * 8 in
        if not (x0 + 8 <= columns && byte = (if !white then 0xff else 0)) then
          for bit = 0 to min 7 (columns - x0 - 1) do
            if (byte land (0x80 lsr bit) <> 0) <> !white then
              begin
                l.trans.(!n) <- x0 + bit;
                incr n;
                white := not !white
              end
          done
    done;
    l.ntrans <- !n;
    l.cursor <- 0

(* CCITT Group 3 encoder *)

(* Data comes in as bytes, 1 bit per pixel, 1 = white, 0 = black, with each
   scanline padded to a whole byte.

Output is suitable for /CCITTFaxDecode /Columns <columns> /K 0 with all other
dictionary entries as default. *)
let encode_ccitt columns rows stream =
  let stride = (columns + 7) / 8 in
  if rows < 0 || rows > 0 && (columns <= 0 || bytes_size stream < stride * rows) then
    raise (Failure "encode_ccitt: not enough data");
  let o = ccitt_make_writer () in
  let l = ccitt_make_line (max 0 columns) in
    for y = 0 to rows - 1 do
      ccitt_row_transitions stream stride columns y l;
      (* Runs alternate, starting white. A line starting black begins with a
         white run of length zero. *)
      let prev = ref 0 in
        for i = 0 to l.ntrans do
          let e = if i < l.ntrans then l.trans.(i) else columns in
            if e > !prev || i = 0 then ccitt_put_run o (i land 1 = 0) (e - !prev);
            prev := e
        done
    done;
    ccitt_put o ccitt_eol;
    ccitt_put o ccitt_eol;
    ccitt_writer_contents o

(* CCITT Group 4 encoder (ITU-T T.6) *)

(* Data comes in as bytes, 1 bit per pixel, 1 = white, 0 = black, with each
   scanline padded to a whole byte.

Output is suitable for /CCITTFaxDecode /Columns <columns> /K -1 with all other
dictionary entries as default. *)
let encode_ccittg4 columns rows stream =
  if columns <= 0 || rows < 0 then raise (Failure "encode_ccittg4: bad dimensions") else
  let stride = (columns + 7) / 8 in
  if bytes_size stream < stride * rows then raise (Failure "encode_ccittg4: not enough data") else
  let o = ccitt_make_writer () in
  (* Initial reference line is all white. *)
  let rl = ref (ccitt_make_line columns) in
  let cl = ref (ccitt_make_line columns) in
    for y = 0 to rows - 1 do
      let c = !cl in
        ccitt_row_transitions stream stride columns y c;
        let r = !rl in
        r.cursor <- 0;
        let firstcol l p w = ccitt_firstcol l columns p w in
        (* a0 starts on an imaginary white pixel before the line. *)
        let a0 = ref 0 in
        let colour = ref true in
        let a1 = ref (firstcol c 0 false) in
        let b1 = ref (firstcol r 0 false) in
          while !a0 < columns do
            let b2 = ccitt_nextchange r columns !b1 in
              if b2 < !a1 then
                begin
                  (* Pass mode *)
                  ccitt_put o (0x1, 4);
                  a0 := b2
                end
              else
                begin match !b1 - !a1 with
                | d when d >= -3 && d <= 3 ->
                    (* Vertical mode *)
                    ccitt_put o
                      (match d with
                       | 0 -> (0x1, 1)
                       | -1 -> (0x3, 3)
                       | -2 -> (0x3, 6)
                       | -3 -> (0x3, 7)
                       | 1 -> (0x2, 3)
                       | 2 -> (0x2, 6)
                       | _ -> (0x2, 7));
                    a0 := !a1;
                    colour := not !colour
                | _ ->
                    (* Horizontal mode *)
                    let a2 = if !a1 >= columns then columns else firstcol c !a1 !colour in
                      ccitt_put o (0x1, 3);
                      ccitt_put_run o !colour (!a1 - !a0);
                      ccitt_put_run o (not !colour) (a2 - !a1);
                      a0 := a2
                end;
              if !a0 < columns then
                begin
                  (* First element at or after a0 of the opposite colour in
                     the coding line, and first changing element after a0 of
                     the opposite colour in the reference line. *)
                  a1 := firstcol c !a0 (not !colour);
                  b1 := firstcol r (firstcol r !a0 !colour) (not !colour)
                end
          done;
          rl := c;
          cl := r
    done;
    (* EOFB *)
    ccitt_put o ccitt_eol;
    ccitt_put o ccitt_eol;
    ccitt_writer_contents o

(* PNG and TIFF Predictors *)

(* TIFF Predictor 2 (horizontal differencing). Each sample but those of the
first pixel of a row is stored as its difference, modulo 2^bpc, from the same
component of the pixel to its left. Rows are padded to a whole byte, and
16-bit samples are big-endian. We allow an unfinished final row, decoding as
many whole samples as it has. Decodes in place. *)
let decode_tiff_predictor colors bpc columns stream =
  if colors < 1 || columns < 1 then
    raise (DecodeNotSupported "TIFF Predictor: bad /Colors or /Columns");
  let sw = (colors * bpc * columns + 7) / 8 in
  let len = bytes_size stream in
  let nrows = (len + sw - 1) / sw in
  match bpc with
  | 8 ->
      for row = 0 to nrows - 1 do
        let s = row * sw in
          for p = s + colors to min (s + sw) len - 1 do
            bset stream p ((bget stream (p - colors) + bget stream p) land 255)
          done
      done;
      stream
  | 16 ->
      let get16 p = (bget stream p lsl 8) lor bget stream (p + 1) in
      for row = 0 to nrows - 1 do
        let s = row * sw in
          for i = colors to min (colors * columns) ((len - s) / 2) - 1 do
            let p = s + i * 2 in
            let v = (get16 p + get16 (p - colors * 2)) land 0xFFFF in
              bset stream p (v lsr 8);
              bset stream (p + 1) (v land 255)
          done;
          (* A final row ending in half a sample: decode its high byte alone,
             without the carry from the missing low byte. *)
          let i = (len - s) / 2 in
            if (len - s) land 1 = 1 && i >= colors && i < colors * columns then
              let p = s + i * 2 in
                bset stream p ((bget stream p + bget stream (p - colors * 2)) land 255)
      done;
      stream
  | 1 | 2 | 4 ->
      let mask = (1 lsl bpc) - 1 in
      let shift i = 8 - bpc - (i * bpc) land 7 in
      for row = 0 to nrows - 1 do
        let s = row * sw in
        let get i = (bget stream (s + i * bpc / 8) lsr shift i) land mask in
          for i = colors to min (colors * columns) ((len - s) * 8 / bpc) - 1 do
            let v = (get (i - colors) + get i) land mask in
            let p = s + i * bpc / 8 in
              bset stream p
                (bget stream p land lnot (mask lsl shift i) lor (v lsl shift i))
          done
      done;
      stream
  | _ -> raise (DecodeNotSupported "TIFF Predictor: bad /BitsPerComponent")

(* PNG predictors.

Rows are filtered and unfiltered between OCaml bytes buffers, so that the inner
loops can use unsafe access. Each function which does so first checks that its
buffers are all of the same length, sw, and that bpp >= 0. Every index then used
is x, with 0 <= x < sw, or x - bpp, with bpp <= x < sw, so all are in bounds.
Data moves between the streams and the buffers only by bounds-checked blits.

sw is the number of bytes to a row, and bpp the number of bytes to a whole
pixel, at least 1: the distance back to the byte to the left. *)

let[@inline] pget b i = Char.code (Bytes.unsafe_get b i)

let[@inline] pset b i v = Bytes.unsafe_set b i (Char.unsafe_chr (v land 255))

(* For a, left, b, up, and c, up-left, all bytes, the one of them nearest to
a + b - c, preferring a, then b, on ties. Written without branches, which on
noisy data are mispredicted. Every quantity is within +/-1020, so asr 30 gives
-1 for a negative one and 0 otherwise, whatever the size of an int. *)
let[@inline] paeth a b c =
  let pa = b - c and pb = a - c in
  let pc = pa + pb in
  let ma = pa asr 30 and mb = pb asr 30 and mc = pc asr 30 in
  let pa = (pa lxor ma) - ma and pb = (pb lxor mb) - mb and pc = (pc lxor mc) - mc in
  let not_a = ((pb - pa) lor (pc - pa)) asr 30 in
  let not_b = (pc - pb) asr 30 in
  let bc = (b land lnot not_b) lor (c land not_b) in
    (a land lnot not_a) lor (bc land not_a)

let png_row_params colors bpc columns =
  if colors < 1 || bpc < 1 || columns < 1 then
    raise (Pdf.PDFError "PNG predictor: bad /Colors, /BitsPerComponent or /Columns");
  let sw = (colors * bpc * columns + 7) / 8 in
  let bpp = (colors * bpc + 7) / 8 in
    if sw < 1 || bpp < 1 then
      raise (Pdf.PDFError "PNG predictor: bad /Colors, /BitsPerComponent or /Columns");
    (sw, bpp)

let check_png_buffers name bpp a b c =
  let sw = Bytes.length a in
    if bpp < 0 || Bytes.length b <> sw || Bytes.length c <> sw then
      raise (Invalid_argument name);
    sw

(* Unfilter one row. enc is the encoded row, up the previous decoded row (zeros
for the first), and the result goes in cur. *)
let png_unfilter tag bpp enc up cur =
  let sw = check_png_buffers "png_unfilter" bpp enc up cur in
  let left = min bpp sw in
    match tag with
    | 0 -> (* None *)
        Bytes.blit enc 0 cur 0 sw
    | 1 -> (* Sub *)
        Bytes.blit enc 0 cur 0 left;
        if bpp = 1 then
          (* Keep the byte to the left in a register, not reloading it. *)
          let a = ref (pget cur 0) in
            for x = 1 to sw - 1 do
              a := (pget enc x + !a) land 255;
              pset cur x !a
            done
        else
          for x = left to sw - 1 do
            pset cur x (pget enc x + pget cur (x - bpp))
          done
    | 2 -> (* Up *)
        for x = 0 to sw - 1 do
          pset cur x (pget enc x + pget up x)
        done
    | 3 -> (* Average *)
        for x = 0 to left - 1 do
          pset cur x (pget enc x + pget up x / 2)
        done;
        if bpp = 1 then
          let a = ref (pget cur 0) in
            for x = 1 to sw - 1 do
              a := (pget enc x + (!a + pget up x) / 2) land 255;
              pset cur x !a
            done
        else
          for x = left to sw - 1 do
            pset cur x (pget enc x + (pget cur (x - bpp) + pget up x) / 2)
          done
    | 4 -> (* Paeth. With nothing to the left, it predicts up. *)
        for x = 0 to left - 1 do
          pset cur x (pget enc x + pget up x)
        done;
        if bpp = 1 then
          let a = ref (pget cur 0) in
            for x = 1 to sw - 1 do
              a := (pget enc x + paeth !a (pget up x) (pget up (x - 1))) land 255;
              pset cur x !a
            done
        else
          for x = left to sw - 1 do
            pset cur x
              (pget enc x + paeth (pget cur (x - bpp)) (pget up x) (pget up (x - bpp)))
          done
    | _ -> raise (DecodeNotSupported "unknown PNG predictor")

(* Filter one row with method m (0 to 4). raw is the row, up the previous row
(zeros for the first), and the result goes in out. *)
let png_filter m bpp raw up out =
  let sw = check_png_buffers "png_filter" bpp raw up out in
  let left = min bpp sw in
    match m with
    | 0 -> (* None *)
        Bytes.blit raw 0 out 0 sw
    | 1 -> (* Sub *)
        Bytes.blit raw 0 out 0 left;
        for x = left to sw - 1 do
          pset out x (pget raw x - pget raw (x - bpp))
        done
    | 2 -> (* Up *)
        for x = 0 to sw - 1 do
          pset out x (pget raw x - pget up x)
        done
    | 3 -> (* Average *)
        for x = 0 to left - 1 do
          pset out x (pget raw x - pget up x / 2)
        done;
        for x = left to sw - 1 do
          pset out x (pget raw x - (pget raw (x - bpp) + pget up x) / 2)
        done
    | 4 -> (* Paeth *)
        for x = 0 to left - 1 do
          pset out x (pget raw x - pget up x)
        done;
        for x = left to sw - 1 do
          pset out x
            (pget raw x - paeth (pget raw (x - bpp)) (pget up x) (pget up (x - bpp)))
        done
    | _ -> raise (Invalid_argument "png_filter")

(* The usual heuristic for choosing a method row by row: the sum of the
filtered bytes, each taken as signed, ignoring the sign. Smaller is better. *)
let png_cost out =
  let c = ref 0 in
    for x = 0 to Bytes.length out - 1 do
      let v = pget out x in
        c := !c + (if v < 128 then v else 256 - v)
    done;
    !c

(* Each encoded line is a predictor byte followed by a scanline. We allow an
unfinished final line, so long as it has its predictor byte. Its missing bytes
are taken from the previous encoded line (or are zero, if there is none). *)
let decode_png_predictor colors bpc columns stream =
  let sw, bpp = png_row_params colors bpc columns in
  let len = bytes_size stream in
  let nlines = if len = 0 then 0 else (len + sw) / (sw + 1) in
  let output = mkbytes (nlines * sw) in
  let enc = Bytes.make sw '\000' in
  let up = ref (Bytes.make sw '\000') in
  let cur = ref (Bytes.make sw '\000') in
    for line = 0 to nlines - 1 do
      let p = line * (sw + 1) in
      let c = !cur in
        blit_bytes_to_caml_bytes stream (p + 1) enc 0 (min sw (len - p - 1));
        png_unfilter (bget stream p) bpp enc !up c;
        blit_caml_bytes_to_bytes c 0 output (line * sw) sw;
        cur := !up;
        up := c
    done;
    output

(* Encode with PNG predictor 10 to 14 (one method for every row) or 15 (each
row's method chosen by png_cost). An unfinished final row is padded with zeros,
since a decoder would make a whole row of it anyway. *)
let encode_png_predictor pred colors bpc columns stream =
  let sw, bpp = png_row_params colors bpc columns in
  let len = bytes_size stream in
  let rows = (len + sw - 1) / sw in
  let output = mkbytes (rows * (sw + 1)) in
  let raw = ref (Bytes.make sw '\000') in
  let up = ref (Bytes.make sw '\000') in
  let best = ref (Bytes.make sw '\000') in
  let trial = ref (Bytes.make sw '\000') in
    for row = 0 to rows - 1 do
      let s = row * sw in
      let n = min sw (len - s) in
      let r = !raw in
        if n < sw then Bytes.fill r n (sw - n) '\000';
        blit_bytes_to_caml_bytes stream s r 0 n;
        let m =
          if pred = 15 then
            begin
              let bestcost = ref max_int in
              let bestm = ref 0 in
                for m = 0 to 4 do
                  png_filter m bpp r !up !trial;
                  let c = png_cost !trial in
                    if c < !bestcost then
                      begin
                        bestcost := c;
                        bestm := m;
                        let t = !best in best := !trial; trial := t
                      end
                done;
                !bestm
            end
          else
            begin
              png_filter (pred - 10) bpp r !up !best;
              pred - 10
            end
        in
          bset output (row * (sw + 1)) m;
          blit_caml_bytes_to_bytes !best 0 output (row * (sw + 1) + 1) sw;
          raw := !up;
          up := r
    done;
    output

(* Main function. Given predictor, number of channels, bits-per-channel,
columns and the stream data, perform the decoding. *)
let decode_predictor pred colors bpc columns stream =
  if pred = 2
    then decode_tiff_predictor colors bpc columns stream
    else decode_png_predictor colors bpc columns stream

(* TIFF Predictor 2, any colors / bpc: the inverse of decode_tiff_predictor,
including for an unfinished final row. *)
let encode_tiff_predictor colors bpc columns stream =
  if colors < 1 || columns < 1 then
    raise (Pdf.PDFError "encode_predictor: bad parameters");
  let sw = (colors * bpc * columns + 7) / 8 in
  let len = bytes_size stream in
  let nrows = (len + sw - 1) / sw in
  let out = copybytes stream in
    begin match bpc with
    | 8 ->
        for row = 0 to nrows - 1 do
          let s = row * sw in
            for p = s + colors to min (s + sw) len - 1 do
              bset out p ((bget stream p - bget stream (p - colors)) land 255)
            done
        done
    | 16 ->
        let get16 p = (bget stream p lsl 8) lor bget stream (p + 1) in
        for row = 0 to nrows - 1 do
          let s = row * sw in
            for i = colors to min (colors * columns) ((len - s) / 2) - 1 do
              let p = s + i * 2 in
              let v = (get16 p - get16 (p - colors * 2)) land 0xFFFF in
                bset out p (v lsr 8);
                bset out (p + 1) (v land 255)
            done;
            let i = (len - s) / 2 in
              if (len - s) land 1 = 1 && i >= colors && i < colors * columns then
                let p = s + i * 2 in
                  bset out p ((bget stream p - bget stream (p - colors * 2)) land 255)
        done
    | 1 | 2 | 4 ->
        let mask = (1 lsl bpc) - 1 in
        let shift i = 8 - bpc - (i * bpc) land 7 in
        for row = 0 to nrows - 1 do
          let s = row * sw in
          let get i = (bget stream (s + i * bpc / 8) lsr shift i) land mask in
            for i = colors to min (colors * columns) ((len - s) * 8 / bpc) - 1 do
              let v = (get i - get (i - colors)) land mask in
              let p = s + i * bpc / 8 in
                bset out p
                  (bget out p land lnot (mask lsl shift i) lor (v lsl shift i))
            done
        done
    | _ -> raise (Pdf.PDFError "encode_predictor: bad bits per component")
    end;
    out

(* Encode with TIFF predictor 2 or PNG predictor 10 to 15. *)
let encode_predictor pred colors bpc columns stream =
  match pred with
  | 2 -> encode_tiff_predictor colors bpc columns stream
  | 10 | 11 | 12 | 13 | 14 | 15 -> encode_png_predictor pred colors bpc columns stream
  | n -> raise (Pdf.PDFError ("encode_predictor: not supported - " ^ string_of_int n))

(* Run Length Encoding *)
let encode_runlength stream =
  let i = input_of_bytes stream in
    let data_in = ref [] in
      begin try
        while true do
          data_in =|
            begin match i.input_byte () with
            | x when x = no_more -> raise End_of_file
            | x -> x
            end
        done
      with
        End_of_file -> data_in := rev !data_in
      end;
      let rec runs_of_data prev = function
        | [] -> rev prev
        | h::t ->
            let same, rest = cleavewhile (eq h) (h::t) in
              runs_of_data ((length same, hd same)::prev) rest
      in
        let runs = ref (runs_of_data [] !data_in)
        in let outbytes = ref []
        in let chunksize = ref 0
        in let chunkdata = ref [] in
          let writechunk () =
            if !chunksize > 0 then
              begin
                outbytes =| !chunksize - 1; 
                iter (( =| ) outbytes) (rev !chunkdata);
                chunkdata := [];
                chunksize := 0;
              end
          in
              while !runs <> [] do
                begin match hd !runs with
                | (l, _) when l < 1 ->
                    assert false
                | (l, x) when l < 3 ->
                    if l + !chunksize > 128 then writechunk ();
                    chunkdata =@ many x l;
                    chunksize += l 
                | (l, x) ->
                    writechunk ();
                    let l = ref l in
                      while !l > 0 do
                        outbytes =| 257 - min !l 128;
                        outbytes =| x;
                        l -= 128
                      done
                end;
                runs := tl !runs
              done;
              writechunk ();
              outbytes =| 128; (*r End-of-data *)
              bytes_of_list (rev !outbytes)

let decode_runlength i =
  let o, data = input_output_of_bytes 4096 in
    let eod = ref false in
      begin try
        while not !eod do
          let l =
            match i.input_byte () with
            | x when x = no_more -> raise End_of_file
            | x -> x
          in
            if l < 128 then
              for x = 1 to l + 1 do
                o.output_byte
                  begin match i.input_byte () with
                    | x when x = no_more -> raise End_of_file
                    | x -> x
                  end
              done
            else if l > 128 then
              let towrite =
                begin match i.input_byte () with
                | x when x = no_more -> raise End_of_file
                | x -> x
                end;
              in
                for x = 1 to 257 - l do o.output_byte towrite done
            else
              set eod
        done
      with
        End_of_file ->
          Pdfe.log "Warning: Missing EOD marker in runlength decode...\n"
      end;
      extract_bytes_from_input_output o data

(* JBIG2Decode with the help of jbig2dec. *)
let decode_jbig2dec_pbm s =
  let pos, num = ref 0, ref 3 in
    while !num > 0 do
      if Pdf.is_whitespace s.[!pos] then num -= 1;
      pos += 1
    done;
    let s = String.sub s !pos (String.length s - !pos) in
      bytes_of_string (String.map (fun c -> char_of_int (int_of_char c lxor 0xFF)) s)

let decode_jbig2 jbig2globals jbig2dec i =
  let f_i, f_globals, f_out =
    Filename.temp_file "cpdf" "jb2input",
    (match jbig2globals with Some _ -> Filename.temp_file "cpdf" "jb2globals" | _ -> ""),
    Filename.temp_file "cpdf" "jb2out"
  in
  let remove f = if f <> "" then try Sys.remove f with Sys_error _ -> () in
  let run () =
    contents_to_file ~filename:f_i (Pdfio.string_of_input i);
    begin match jbig2globals with
    | Some b -> contents_to_file ~filename:f_globals (Pdfio.string_of_bytes b)
    | None -> ()
    end;
    let command = (Filename.quote_command jbig2dec (["-e"] @ (if f_globals = "" then [] else [f_globals]) @ [f_i] @ ["-o"; f_out])) in
      begin match Sys.getenv_opt "CAMLPDF_SHOW_EXT" with
      | Some "true" -> flprint (command ^ "\n")
      | _ -> ()
      end;
      if Sys.command command = 0
        then contents_of_file f_out
        else raise (DecodeNotSupported "jbig2dec return code non-zero")
  in
  let data =
    Fun.protect ~finally:(fun () -> iter remove [f_i; f_globals; f_out]) run
  in
  try decode_jbig2dec_pbm data with _ -> raise (DecodeNotSupported "jbig2dec produced output which could not be read")

(* Decoding PDF streams *)
type source =
  | StreamSource of bytes
  | InputSource of input

let decode_identity i =
  bytes_of_input i 0 i.in_channel_length

let decoder ?jbig2dec pdf dict source name =
  let input_of_source = function
    | InputSource i -> i
    | StreamSource s -> input_of_bytes s
  in
    let i = input_of_source source in
      match name with
      | "/Crypt" -> decode_identity i
      | "/ASCIIHexDecode" | "/AHx" -> decode_ASCIIHex i
      | "/ASCII85Decode" | "/A85" -> decode_ASCII85 i
      | "/FlateDecode" | "/Fl" ->
          begin match source with
          | StreamSource s -> decode_flate s
          | InputSource i -> decode_flate_input i
          end
      | "/RunLengthDecode" | "/RL" -> decode_runlength i
      | "/LZWDecode" | "/LZW" ->
          let early =
            match Pdf.lookup_direct_orelse pdf "/DecodeParms" "/DP" dict with
            | Some (Pdf.Array (Pdf.Null::_)) -> 1
            | Some (Pdf.Dictionary _ as d)
            | Some (Pdf.Array (Pdf.Dictionary _ as d::_)) ->
                begin match Pdf.lookup_direct pdf "/EarlyChange" d with
                | Some (Pdf.Integer n) -> n
                | None -> 1
                | _ -> raise (Pdf.PDFError "malformed /EarlyChange")
                end
            | _ -> 1
          in
            decode_lzw early i
      | "/CCITTFaxDecode" | "/CCF" ->
          begin match
            Pdf.lookup_direct_orelse pdf "/DecodeParms" "/DP" dict
          with
          | None -> decode_CCITTFax 0 false false 1728 0 true false 0 i
          | Some (Pdf.Dictionary _ as dparms)
          | Some (Pdf.Array (dparms::_)) ->
              (* Copes with null ok, because lookup_direct used below *)
              let dparms = Pdf.direct pdf dparms in
              let k =
                match Pdf.lookup_direct pdf "/K" dparms with
                | Some (Pdf.Integer i) -> i
                | _ -> 0
              in let eol =
                match Pdf.lookup_direct pdf "/EndOfLine" dparms with
                | Some (Pdf.Boolean b) -> b
                | _ -> false
              in let eba =
                match Pdf.lookup_direct pdf "/EncodedByteAlign" dparms with
                | Some (Pdf.Boolean b) -> b
                | _ -> false
              in let c =
                match Pdf.lookup_direct pdf "/Columns" dparms with
                | Some (Pdf.Integer i) -> i
                | _ -> 1728
              in let r =
                match Pdf.lookup_direct pdf "/Rows" dparms with
                | Some (Pdf.Integer i) -> i
                | _ -> 0
              in let eob =
                match Pdf.lookup_direct pdf "/EndOfBlock" dparms with
                | Some (Pdf.Boolean b) -> b
                | _ -> true
              in let bone =
                match Pdf.lookup_direct pdf "/BlackIs1" dparms with
                | Some (Pdf.Boolean b) -> b
                | _ -> false
              in let dra =
                match
                  Pdf.lookup_direct pdf "/DamagedRowsBeforeError" dparms
                with
                | Some (Pdf.Integer i) -> i
                | _ -> 0
              in
                decode_CCITTFax k eol eba c r eob bone dra i
            | _ -> raise (Pdf.PDFError "bad Decodeparms")
            end
      | "/JBIG2Decode" ->
           begin match jbig2dec with
           | None ->
               raise (DecodeNotSupported (Printf.sprintf "JBIG2Decode requires jbig2dec"))
           | Some jbig2dec ->
               match Pdf.lookup_direct_orelse pdf "/DecodeParms" "/DP" dict with
               | Some (Pdf.Dictionary _ as dparms)
               | Some (Pdf.Array (dparms::_)) ->
                   let jbig2globals =
                     match Pdf.lookup_direct pdf "/JBIG2Globals" dparms with
                     | Some s ->
                         Pdf.getstream s;
                         begin match s with
                         | Pdf.Stream {contents = _, Pdf.Got b} -> Some b
                         | _ -> None
                         end
                     | _ -> None
                   in
                     decode_jbig2 jbig2globals jbig2dec i
               | _ -> decode_jbig2 None jbig2dec i
           end
      | name ->
          raise (DecodeNotSupported (Printf.sprintf "Unknown: %s" name))

(* The predictor, if any, for the first decoding stage of a stream dictionary,
as (predictor, colors, bits per component, columns). *)
let predictor_params pdf dict =
  let decodeparms =
    match Pdf.lookup_direct_orelse pdf "/DecodeParms" "/DP" dict with
    | Some (Pdf.Dictionary d)
    | Some (Pdf.Array (Pdf.Dictionary d::_)) -> Pdf.Dictionary d
    | _ -> Pdf.Dictionary []
  in
    match Pdf.lookup_direct pdf "/Predictor" decodeparms with
    | None | Some (Pdf.Integer 1) -> None
    | Some (Pdf.Integer pred) ->
        let colors =
          match Pdf.lookup_direct pdf "/Colors" decodeparms with
          | Some (Pdf.Integer n) -> n
          | None -> 1
          | _ -> raise (Pdf.PDFError "malformed /Colors")
        in let bits_per_component =
          match Pdf.lookup_direct pdf "/BitsPerComponent" decodeparms with
          | Some (Pdf.Integer n) -> n
          | None -> 8
          | _ -> raise (Pdf.PDFError "malformed /BitsPerComponent")
        in let columns =
          match Pdf.lookup_direct pdf "/Columns" decodeparms with
          | Some (Pdf.Integer n) -> n
          | None -> 1
          | _ -> raise (Pdf.PDFError "malformed /Columns")
        in
          Some (pred, colors, bits_per_component, columns)
    | _ -> raise (Pdf.PDFError "Malformed /Predictor")

(* Undo a predictor, given the result of predictor_params. Uses no PDF, so
may be run on any domain. *)
let apply_predictor params decoded =
  match params with
  | None -> decoded
  | Some (pred, colors, bits_per_component, columns) ->
      try
        decode_predictor pred colors bits_per_component columns decoded
      with
        _ -> raise (Couldn'tDecodeStream "Predictor")

(* Make /Filter, /F, /DecodeParms and /DP direct, and the elements too if they
are arrays. A null entry is the same as an absent one, so is removed. d is a
name -> pdfobject map. *)
let prepare_decoder pdf d =
  option_map
    (function
     | (("/Filter" | "/F" | "/DecodeParms" | "/DP") as k, v) ->
         begin match Pdf.direct pdf v with
         | Pdf.Null -> None
         | Pdf.Array a -> Some (k, Pdf.Array (map (Pdf.direct pdf) a))
         | v -> Some (k, v)
         end
     | x -> Some x)
    d

(* Decode at most one stage. *)
let decode_one ?jbig2dec pdf dict source =
  let dict =
    match dict with Pdf.Dictionary d -> Pdf.Dictionary (prepare_decoder pdf d) | d -> d
  in
  match Pdf.lookup_direct_orelse pdf "/Filter" "/F" dict with
  | None | Some (Pdf.Array []) ->
      begin match source with
      | StreamSource s -> s
      | InputSource _ -> raise (DecodeNotSupported "decode_one")
      end
  | Some (Pdf.Name n) | Some (Pdf.Array (Pdf.Name n::_)) ->
      let decoded = decoder ?jbig2dec pdf dict source n in
        apply_predictor (predictor_params pdf dict) decoded
  | _ ->
    raise (Pdf.PDFError "PDF.decode: Bad filter specification")

(* Remove a single decoder from a filter list. Also remove the first entry of a
 DecodeParms array *)
let remove_decoder d =
  let d' =
    match lookup "/Filter" d, lookup "/F" d with
    | None, None -> d
    | Some (Pdf.Name _ | Pdf.Array ([] | [_])), None ->
        lose (fun (n, _) -> n = "/Filter") d
    | None, Some (Pdf.Name _ | Pdf.Array ([] | [_])) ->
        lose (fun (n, _) -> n = "/F") d
    | Some (Pdf.Array (_::t)), _ -> replace "/Filter" (Pdf.Array t) d
    | _, Some (Pdf.Array (_::t)) -> replace "/F" (Pdf.Array t) d
    | _ -> raise (Pdf.PDFError "PDF.remove_decoder: malformed /Filter")
  in
    match lookup "/DecodeParms" d', lookup "/DP" d' with
    | None, None -> d'
    | Some (Pdf.Dictionary _ | Pdf.Array []), _ -> remove "/DecodeParms" d'
    | _, Some (Pdf.Dictionary _ | Pdf.Array []) -> remove "/DP" d'
    | Some (Pdf.Array (_::t)), _ -> replace "/DecodeParms" (Pdf.Array t) d'
    | _, Some (Pdf.Array (_::t)) -> replace "/DP" (Pdf.Array t) d'
    | _ -> raise (Pdf.PDFError "PDF.remove_decoder: malformed /DecodeParms")

(* Decode at most one stage. *)
let decode_pdfstream_onestage ?jbig2dec pdf stream =
  Pdf.getstream stream;
  match stream with
  | Pdf.Stream
      ({contents = (Pdf.Dictionary d as dict, Pdf.Got s)} as stream_contents) ->
      begin match
        Pdf.direct pdf (Pdf.lookup_fail "no /Length" pdf "/Length" dict)
      with
      | Pdf.Integer _ -> () (*i if l <> bytes_size s then raise (PDFError "Wrong /Length") i*)
      | _ -> raise (Pdf.PDFError "No /Length")
      end;
      let stream' = decode_one ?jbig2dec pdf dict (StreamSource s) in
        let d' =
          replace
            "/Length"
            (Pdf.Integer (bytes_size stream'))
            (remove_decoder (prepare_decoder pdf d))
        in
          stream_contents := (Pdf.Dictionary d', Pdf.Got stream')
  | _ -> raise (Pdf.PDFError "Pdf.decode_pdfstream: not a valid Stream")

(* Decode until there's nothing left to do. *)
let rec decode_pdfstream ?jbig2dec pdf = function
  | Pdf.Stream {contents = d, _} as stream ->
      Pdf.getstream stream;
      begin match Pdf.lookup_direct_orelse pdf "/Filter" "/F" d with
      | None -> ()
      | Some (Pdf.Name _ | Pdf.Array _) ->
            begin
              decode_pdfstream_onestage ?jbig2dec pdf stream;
              match stream with
              | Pdf.Stream {contents = d', _} ->
                  if Pdf.string_of_pdf d = Pdf.string_of_pdf d' then () else
                  decode_pdfstream ?jbig2dec pdf stream
              | _ -> assert false
            end
      | _ -> raise (Pdf.PDFError "Pdf.remove_decoder: malformed /Filter")
      end
  | Pdf.Indirect i ->
      decode_pdfstream ?jbig2dec pdf (Pdf.direct pdf (Pdf.Indirect i))
  | _ -> raise (Pdf.PDFError "Pdf.decode_pdfstream: malformed Stream")

(* Decode a stream until a decoding isn't supported. *)
let decode_pdfstream_until_unknown ?jbig2dec pdf s =
  try decode_pdfstream ?jbig2dec pdf s with
    DecodeNotSupported _ -> ()

(* Decode from an input. *)
let decode_from_input i dict =
  match Pdf.lookup_direct_orelse (Pdf.empty ()) "/F" "/Filter" dict with
  | Some (Pdf.Name _) ->
      Some (decode_one (Pdf.empty ()) dict (InputSource i))
  | Some (Pdf.Array (_::t)) ->
      let stream = decode_one (Pdf.empty ()) dict (InputSource i) in
        let rec decode_rest stream = function
          | [] -> stream
          | Pdf.Name _::more ->
              let filters =
                Pdf.lookup_direct_orelse (Pdf.empty ()) "/F" "/Filter" dict
              in let decodeparms =
                Pdf.lookup_direct_orelse
                  (Pdf.empty ()) "/DP" "/DecodeParms" dict
              in
                let dict = Pdf.remove_dict_entry dict "/Filter" in
                let dict = Pdf.remove_dict_entry dict "/F" in
                let dict = Pdf.remove_dict_entry dict "/DP" in
                let dict = Pdf.remove_dict_entry dict "/DecodeParms" in
                  let strip = function
                  | Some (Pdf.Array (_::t)) -> Pdf.Array t
                  | _ -> Pdf.Array []
                  in
                    let decodeparms = strip decodeparms
                    and filters = strip filters in
                      let dict = Pdf.add_dict_entry dict "/DP" decodeparms in
                      let dict = Pdf.add_dict_entry dict "/F" filters in 
                        let stream =
                          decode_one (Pdf.empty ()) dict (StreamSource stream)
                        in
                          decode_rest stream more
          | _ -> raise (Pdf.PDFError "Malformed filter array")
        in
          Some (decode_rest stream t)
  | _ -> raise (Couldn'tDecodeStream "No or bad filter")

(* Encoding streams *)

(* Supported encodings. *)
type encoding =
  | ASCIIHex
  | ASCII85
  | RunLength
  | Flate
  | CCITT of int * int
  | CCITTG4 of int * int

type predictor =
    TIFF2
  | PNGNone
  | PNGSub
  | PNGUp
  | PNGAverage
  | PNGPaeth
  | PNGOptimum

(* The name of an encoding. *)
let name_of_encoding = function
  | ASCIIHex -> "/ASCIIHexDecode"
  | ASCII85 -> "/ASCII85Decode"
  | RunLength -> "/RunLengthDecode"
  | Flate -> "/FlateDecode"
  | CCITT _ | CCITTG4 _ -> "/CCITTFaxDecode"

(* Add an encoding to the dictionary d, with decode parameters [parms] for it,
if any. The new filter goes first in /Filter, so its parameters must go first in
/DecodeParms, and any existing parameters must stay with their own filters: a
single dictionary becomes an array, with null for filters which have none. *)
let add_encoding ?parms len pdf encoding d =
  let name = Pdf.Name (name_of_encoding encoding) in
  let existing_filters =
    match Pdf.lookup_direct pdf "/Filter" d with
    | None -> []
    | Some (Pdf.Name _ as n) -> [n]
    | Some (Pdf.Array a) -> a
    | _ -> raise (Pdf.PDFError "Malformed /Filter")
  in
  let filter' =
    match existing_filters with [] -> name | a -> Pdf.Array (name::a)
  in
  (* The existing parameters, one per filter, or None if malformed. As when
  decoding, the abbreviation /DP is accepted. *)
  let existing_parms =
    match Pdf.lookup_direct_orelse pdf "/DecodeParms" "/DP" d with
    | None | Some Pdf.Null -> Some []
    | Some (Pdf.Dictionary _ as p) -> Some [p]
    | Some (Pdf.Array a) -> Some (map (Pdf.direct pdf) a)
    | Some _ -> None
  in
  let set_parms p =
    Pdf.add_dict_entry (Pdf.remove_dict_entry d "/DP") "/DecodeParms" p
  in
  let d =
    match existing_filters, existing_parms, parms with
    | [], _, None -> d (* Leave any stray /DecodeParms alone, as before. *)
    | [], _, Some p -> set_parms p
    | _, Some [], None -> d (* No filter has parameters. *)
    | _, None, None -> d (* Malformed, and nothing to add. Leave alone. *)
    | fs, existing, _ ->
        let existing = match existing with Some l -> l | None -> [] in
        let padding = many Pdf.Null (max 0 (length fs - length existing)) in
        let p = match parms with Some p -> p | None -> Pdf.Null in
          set_parms (Pdf.Array (p :: existing @ padding))
  in
    Pdf.replace_dict_entry
      (Pdf.add_dict_entry d "/Filter" filter') "/Length" (Pdf.Integer len)

(* Find the encoding function. *)
let encoder_of_encoding = function
  | ASCIIHex -> encode_ASCIIHex
  | ASCII85 -> encode_ASCII85
  | RunLength -> encode_runlength
  | Flate -> encode_flate
  | CCITT (cols, rows) -> encode_ccitt cols rows
  | CCITTG4 (cols, rows) -> encode_ccittg4 cols rows

(* Apply a predictor to stream data, treating it as rows of predictor_columns
one-byte samples. Returns the decode parameters for the filter which will be
added on top of it, and the new data. *)
let process_prediction predictor predictor_columns s =
  let pred =
    match predictor with
    | TIFF2 -> 2
    | PNGNone -> 10
    | PNGSub -> 11
    | PNGUp -> 12
    | PNGAverage -> 13
    | PNGPaeth -> 14
    | PNGOptimum -> 15
  in
    let data = encode_predictor pred 1 8 predictor_columns s
    and decodeparms =
      Pdf.Dictionary
        [("/Columns", Pdf.Integer predictor_columns);
         ("/Predictor", Pdf.Integer pred)]
    in
      (decodeparms, data)

(* Encode a PDF stream with an encoding. *)
let encode_pdfstream pdf encoding ?(only_if_smaller=false) ?predictor ?(predictor_columns = 1) stream =
  Pdf.getstream stream;
  match stream with
  | Pdf.Stream ({contents = d, Pdf.Got s} as stream) ->
      let parms, predicted =
        match predictor with
        | Some p ->
            let parms, data = process_prediction p predictor_columns s in
              Some parms, data
        | None -> None, s
      in
        let data = encoder_of_encoding encoding predicted in
          let d'' = add_encoding ?parms (bytes_size data) pdf encoding d in
            if not only_if_smaller || bytes_size data + 20 < bytes_size s then stream := d'', Pdf.Got data
  | _ -> raise (Pdf.PDFError "Pdf.encode_pdfstream: malformed Stream")

(* Working on many streams in parallel.

Work is done in batches. For each batch, in list order on the calling domain,
[prepare] loads a stream and reads whatever it needs from the PDF, returning a
job or [None] to leave the stream alone. Then [work] runs on the jobs' data,
shared among domains: it must touch nothing but its arguments. Then, in list
order on the calling domain, [finish] puts each result into its stream.

If [prepare] raises an exception, the streams before it are finished and then it
is raised. If [finish] raises an exception, it is raised at once. These are the
points at which a sequential loop would raise them.

A stream which appears more than once in the list is processed only once. Within
a batch, a later appearance is noticed because the stream's contents are no
longer those [prepare] saw. Across batches, streams already finished are kept in
a table compared by physical equality. Its keys are not altered once added, so
their hashes do not change. *)
module PhysRefTbl =
  Hashtbl.Make
    (struct
       type t = (Pdf.pdfobject * Pdf.stream) ref
       let equal = ( == )
       let hash = Hashtbl.hash
     end)

(* Most stream data to load at once, and least worth sharing among domains. *)
let parallel_batch_bytes = 64 * 1024 * 1024
let parallel_min_bytes = 256 * 1024

(* Run [work] on each job, largest first, so a large stream late in the batch
does not run alone at the end. Results are returned in the original order. *)
let run_jobs ~parallel work jobs =
  let size (_, _, data, _) = bytes_size data in
  let total = Array.fold_left (fun t j -> t + size j) 0 jobs in
  let domains = if not parallel || total < parallel_min_bytes then 1 else !max_domains in
  let order = Array.init (Array.length jobs) (fun i -> i) in
    Array.stable_sort (fun a b -> compare (size jobs.(b)) (size jobs.(a))) order;
    let results_in_order =
      parallel_map ~domains (fun i -> let (_, _, data, p) = jobs.(i) in work p data) order
    in
      let results = Array.make (Array.length jobs) (Error Not_found) in
        Array.iteri (fun k i -> results.(i) <- results_in_order.(k)) order;
        results

let process_streams_in_parallel ?(parallel = true) ~prepare ~work ~finish streams =
  let finished = PhysRefTbl.create 256 in
  let rec collect acc size = function
    | [] -> (rev acc, [], None)
    | l when size >= parallel_batch_bytes -> (rev acc, l, None)
    | stream::more ->
        match
          match stream with
          | Pdf.Stream r when PhysRefTbl.mem finished r -> None
          | _ -> prepare stream
        with
        | exception e -> (rev acc, [], Some e)
        | None -> collect acc size more
        | Some ((_, _, data, _) as job) -> collect (job::acc) (size + bytes_size data) more
  in
  (* Streams still to be decrypted are decrypted in parallel first, about a
  batch's worth at a time. [prepare] then finds them already got. *)
  let rec to_decrypt acc size = function
    | [] -> rev acc
    | _ when size >= parallel_batch_bytes -> rev acc
    | (Pdf.Stream {contents = (_, Pdf.ToGet t)} as s)::more
      when (match Pdf.crypt_of_toget t with Pdf.ToDecrypt _ -> true | Pdf.NoChange -> false) ->
        to_decrypt (s::acc) (size + Pdf.length_of_toget t) more
    | _::more -> to_decrypt acc size more
  in
  let rec loop streams =
    if parallel then Pdf.getstreams (to_decrypt [] 0 streams);
    let batch, more, failure = collect [] 0 streams in
    let jobs = Array.of_list batch in
    let results = run_jobs ~parallel work jobs in
      Array.iteri
        (fun i (r, contents, data, p) ->
           if !r == contents then
             begin
               finish r contents data p results.(i);
               PhysRefTbl.replace finished r ()
             end)
        jobs;
      match failure, more with
      | Some e, _ -> raise e
      | None, [] -> ()
      | None, _ -> loop more
  in
    loop streams

let encode_pdfstreams pdf encoding ?(only_if_smaller = false) ?predictor ?(predictor_columns = 1) streams =
  match encoding, predictor with
  | Flate, None ->
      let prepare stream =
        Pdf.getstream stream;
        match stream with
        | Pdf.Stream ({contents = (_, Pdf.Got data) as contents} as r) -> Some (r, contents, data, ())
        | _ -> raise (Pdf.PDFError "Pdf.encode_pdfstream: malformed Stream")
      and work () data =
        encode_flate data
      and finish r (d, _) data () = function
        | Error e -> raise e
        | Ok encoded ->
            let d'' = add_encoding (bytes_size encoded) pdf Flate d in
              if not only_if_smaller || bytes_size encoded + 20 < bytes_size data then
                r := d'', Pdf.Got encoded
      in
        process_streams_in_parallel ~prepare ~work ~finish streams
  | _ ->
      (* Encode in sequence, at finishing time, still processing each distinct
      stream only once. *)
      process_streams_in_parallel
        ~parallel:false
        ~prepare:
          (fun stream ->
             Pdf.getstream stream;
             match stream with
             | Pdf.Stream ({contents = (_, Pdf.Got data) as contents} as r) -> Some (r, contents, data, stream)
             | _ -> raise (Pdf.PDFError "Pdf.encode_pdfstream: malformed Stream"))
        ~work:(fun _ _ -> ())
        ~finish:(fun _ _ _ stream _ -> encode_pdfstream pdf encoding ~only_if_smaller ?predictor ~predictor_columns stream)
        streams

let is_fatal = function Out_of_memory | Stack_overflow | Sys.Break -> true | _ -> false

let predecode_flate pdf streams =
  let prepare stream =
    try
      Pdf.getstream stream;
      match stream with
      | Pdf.Stream ({contents = (Pdf.Dictionary d as dict, Pdf.Got data) as contents} as r) ->
          (* The checks made by decode_pdfstream and decode_pdfstream_onestage. *)
          begin match Pdf.direct pdf (Pdf.lookup_fail "no /Length" pdf "/Length" dict) with
          | Pdf.Integer _ ->
              let d = prepare_decoder pdf d in
              let dict = Pdf.Dictionary d in
              begin match Pdf.lookup_direct_orelse pdf "/Filter" "/F" dict with
              | Some (Pdf.Name ("/FlateDecode" | "/Fl"))
              | Some (Pdf.Array (Pdf.Name ("/FlateDecode" | "/Fl")::_)) ->
                  let params = predictor_params pdf dict in
                  let d' = remove_decoder d in
                    Some (r, contents, data, (params, d'))
              | _ -> None
              end
          | _ -> None
          end
      | _ -> None
    with
      e when not (is_fatal e) -> None
  and work (params, _) data =
    apply_predictor params (decode_flate_nolog data)
  and finish r _ _ (_, d') = function
    | Ok decoded ->
        r := (Pdf.Dictionary (replace "/Length" (Pdf.Integer (bytes_size decoded)) d'), Pdf.Got decoded)
    | Error _ -> ()
  in
    if !max_domains > 1 then process_streams_in_parallel ~prepare ~work ~finish streams
