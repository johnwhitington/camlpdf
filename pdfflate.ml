(* From CamlZip. See README.md *)
exception Error of string * string

let _ =
  Callback.register_exception "Pdfflate.Error" (Error("",""))

type stream

type flush_command = Z_NO_FLUSH | Z_SYNC_FLUSH | Z_FULL_FLUSH | Z_FINISH

external deflate_init: int -> bool -> stream = "camlpdf_camlzip_deflateInit"

external deflate:
  stream -> bytes -> int -> int -> bytes -> int -> int -> flush_command
         -> bool * int * int
  = "camlpdf_camlzip_deflate_bytecode" "camlpdf_camlzip_deflate"

external deflate_end: stream -> unit = "camlpdf_camlzip_deflateEnd"

external deflate_reset: stream -> unit = "camlpdf_camlzip_deflateReset"

external inflate_init: bool -> stream = "camlpdf_camlzip_inflateInit"

external inflate:
  stream -> bytes -> int -> int -> bytes -> int -> int -> flush_command
         -> bool * int * int
  = "camlpdf_camlzip_inflate_bytecode" "camlpdf_camlzip_inflate"

external inflate_reset: stream -> unit = "camlpdf_camlzip_inflateReset"

external inflate_end: stream -> unit = "camlpdf_camlzip_inflateEnd"

let inflate_stream ?(header = true) () =
  inflate_init header

let deflate_stream ?(level = 6) ?(header = true) () =
  deflate_init level header

let buffer_size = 1024

let compress ?(level = 6) ?(header = true) ?stream refill flush =
  let inbuf = Bytes.create buffer_size
  and outbuf = Bytes.create buffer_size in
  let zs = match stream with Some s -> s | None -> deflate_init level header in
  let rec compr inpos inavail =
    if inavail = 0 then begin
      let incount = refill inbuf in
      if incount = 0 then compr_finish() else compr 0 incount
    end else begin
      let (_, used_in, used_out) =
        deflate zs inbuf inpos inavail outbuf 0 buffer_size Z_NO_FLUSH in
      flush outbuf used_out;
      compr (inpos + used_in) (inavail - used_in)
    end
  and compr_finish () =
    let (finished, _, used_out) =
       deflate zs inbuf 0 0 outbuf 0 buffer_size Z_FINISH in
    flush outbuf used_out;
    if not finished then compr_finish()
  in
    (* A stream we made ourselves is freed even if refill, flush or deflate
       raises, since its C state lies outside the OCaml heap. *)
    match stream with
    | Some _ -> compr 0 0
    | None ->
        match compr 0 0 with
        | () -> deflate_end zs
        | exception e -> deflate_end zs; raise e

let uncompress ?(header = true) ?stream refill flush =
  let inbuf = Bytes.create buffer_size
  and outbuf = Bytes.create buffer_size in
  let zs = match stream with Some s -> s | None -> inflate_init header in
  let rec uncompr inpos inavail =
    if inavail = 0 then begin
      let incount = refill inbuf in
      if incount = 0 then uncompr_finish true else uncompr 0 incount
    end else begin
      let (finished, used_in, used_out) =
        inflate zs inbuf inpos inavail outbuf 0 buffer_size Z_SYNC_FLUSH in
      flush outbuf used_out;
      if not finished then uncompr (inpos + used_in) (inavail - used_in)
    end
  and uncompr_finish first_finish =
    (* Gotcha: if there is no header, inflate requires an extra "dummy" byte
       after the compressed stream in order to complete decompression
       and return finished = true. *)
    let dummy_byte = if first_finish && not header then 1 else 0 in
    let (finished, _, used_out) =
       inflate zs inbuf 0 dummy_byte outbuf 0 buffer_size Z_SYNC_FLUSH in
    flush outbuf used_out;
    if not finished then uncompr_finish false
  in
    match stream with
    | Some _ -> uncompr 0 0
    | None ->
        match uncompr 0 0 with
        | () -> inflate_end zs
        | exception e -> inflate_end zs; raise e
