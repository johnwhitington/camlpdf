(* Pdfcrypt primitives, split out *)
open Pdfutil
open Pdfio

type encryption = 
  | ARC4 of int * int
  | AESV2
  | AESV3 of bool (* true = iso, false = old algorithm *)

external aes_cook_encrypt_key : string -> string = "camlpdf_caml_aes_cook_encrypt_key"

external aes_cook_decrypt_key : string -> string = "camlpdf_caml_aes_cook_decrypt_key"

external aes_encrypt : string -> caml_bytes -> int -> caml_bytes -> int -> unit =
  "camlpdf_caml_aes_encrypt"

external aes_decrypt : string -> caml_bytes -> int -> caml_bytes -> int -> unit =
  "camlpdf_caml_aes_decrypt"

external sha_256 : string -> string = "camlpdf_caml_sha256"

external sha_384 : string -> string = "camlpdf_caml_sha384"

external sha_512 : string -> string = "camlpdf_caml_sha512"

(* The C key setup only supports 128, 192 and 256 bit keys. For any other
length it silently yields zero rounds, and encryption / decryption then reads
far beyond the end of the expanded key. So we must reject such keys here. *)
let check_aes_key_length key =
  match Array.length key with
  | 16 | 24 | 32 -> ()
  | l -> raise (Invalid_argument (Printf.sprintf "AES key of bad length %i" l))

let key_expansion nk key =
  check_aes_key_length key;
  aes_cook_encrypt_key (string_of_int_array key)

let key_expansion_decrypt nk key =
  check_aes_key_length key;
  aes_cook_decrypt_key (string_of_int_array key)

(* 40bit / 128bit Encryption/Decryption Primitives *)

(* Encryption / Decryption given a key. *)
let ksa s key =
  let keylength = Array.length key in
    for i = 0 to 255 do s.(i) <- i done;
    let j = ref 0 in
      for i = 0 to 255 do
        j := (!j + s.(i) + key.(i mod keylength)) mod 256;
        swap s i !j
      done

let prga s pi pj =
  pi := (!pi + 1) mod 256;
  pj := (!pj + s.(!pi)) mod 256;
  swap s !pi !pj;
  s.((s.(!pi) + s.(!pj)) mod 256)

let crypt key data =
  let s, pi, pj, out =
    Array.make 256 0, ref 0, ref 0, mkbytes (bytes_size data)
  in
    ksa s key;
    for x = 0 to bytes_size data - 1 do
      bset out x (bget data x lxor prga s pi pj)
    done;
    out

(* Seeds the Random module, which other modules use for things which need not be
unpredictable, such as document IDs. *)
let _ = Random.self_init ()

external random_bytes_c : int -> string = "camlpdf_caml_random_bytes"

(* Cryptographically secure random bytes, from the operating system, for keys,
salts and initialisation vectors. Raises [Failure] if there is no secure source.
OCaml's Random module must not be used for these: it is not cryptographically
secure, and the IVs it would produce are stored unencrypted in the file. *)
let random_bytes n =
  let s = random_bytes_c n in
    if String.length s <> n then failwith "Pdfcryptprimitives.random_bytes" else s

(* Random initialisation vector *)
let mkiv () =
  int_array_of_string (random_bytes 16)

(* These two functions strip the padding from a stream once it's been decoded.*)
let get_padding s =
  let l = bytes_size s in
    assert (l >= 16);
    let potential = bget s (l - 1) in
      if potential > 0x10 || potential < 0x01 then ((*Pdfe.log "potential out of range\n";*) None) else
        let rec elts_equal p f t =
          if f = t then p = bget s t else
            p = bget s f && elts_equal p (f + 1) t
        in
          if elts_equal potential (l - potential) (l - 1)
            then Some potential
            else ((*Pdfe.log "Padding bytes not equal\n";*) None)

let cutshort s =
  if bytes_size s = 0 then mkbytes 0 else
    if bytes_size s < 16 then s else
      match get_padding s with
      | None -> s
      | Some padding ->
          let s' = mkbytes (bytes_size s - padding) in
            blit_bytes s 0 s' 0 (bytes_size s');
            s'

(* The input to block decryption must be a whole number of blocks. *)
let check_blocks n =
  if n mod 16 <> 0 then raise (Invalid_argument "index out of bounds")

(* Decrypt data *)
let aes_decrypt_data ?(remove_padding = true) nk key data =
  let key = key_expansion_decrypt nk key in
  let len = bytes_size data in
    if len <= 16 then mkbytes 0 else
      begin
        check_blocks len;
        let src = Bytes.create len in
          blit_bytes_to_caml_bytes data 0 src 0 len;
          let o = Bytes.create (len - 16) in
            (* Block n of the output is the decryption of block n + 1 of the
               input, xored with block n of the input (the previous
               ciphertext, or the IV). *)
            let pos = ref 0 in
              while !pos < len - 16 do
                aes_decrypt key src (!pos + 16) o !pos;
                pos += 16
              done;
              for x = 0 to len - 17 do
                Bytes.unsafe_set o x
                  (Char.unsafe_chr
                    (int_of_char (Bytes.unsafe_get o x) lxor int_of_char (Bytes.unsafe_get src x)))
              done;
              let output = bytes_of_caml_bytes o in
                if remove_padding then cutshort output else output
      end

(* With ECB instead. Data on input must be a multiple of 16. *)
let aes_decrypt_data_ecb ?(remove_padding = true) nk key data =
  let key = key_expansion_decrypt nk key in
    let size = bytes_size data in
      if size = 0 then mkbytes 0 else
        begin
          check_blocks size;
          let src = Bytes.create size in
            blit_bytes_to_caml_bytes data 0 src 0 size;
            let o = Bytes.create size in
              let pos = ref 0 in
                while !pos < size do
                  aes_decrypt key src !pos o !pos;
                  pos += 16
                done;
                (if remove_padding then cutshort else ident) (bytes_of_caml_bytes o)
        end

(* Pad the input data (RFC2898, PKCS #5), then encrypt using a 16 byte AES
cipher in cipher block chaining mode. The initialisation vector [firstblock] is
stored as the first 16 bytes of the result. *)
let aes_encrypt_data ?(firstblock = mkiv ()) nk key data =
  if Array.length firstblock <> 16 then raise (Invalid_argument "aes_encrypt_data: bad IV length");
  let key = key_expansion nk key in
  let l = bytes_size data in
  let nblocks = l / 16 + 1 in
  let plain = Bytes.make (nblocks * 16) (Char.unsafe_chr (16 - l mod 16)) in
    blit_bytes_to_caml_bytes data 0 plain 0 l;
    let out = Bytes.create ((nblocks + 1) * 16) in
      Array.iteri (fun x v -> Bytes.set out x (Char.unsafe_chr v)) firstblock;
      (* Block n of the plaintext is xored with block n of the output (the IV or
         the previous ciphertext) and encrypted into block n + 1 of the output. *)
      for b = 0 to nblocks - 1 do
        let p = b * 16 in
          for x = p to p + 15 do
            Bytes.unsafe_set plain x
              (Char.unsafe_chr
                (int_of_char (Bytes.unsafe_get plain x) lxor int_of_char (Bytes.unsafe_get out x)))
          done;
          aes_encrypt key plain p out (p + 16)
      done;
      bytes_of_caml_bytes out

(* With ECB instead. Input length is multiple of 16. *)
let aes_encrypt_data_ecb nk key data =
  let key = key_expansion nk key in
    let size = bytes_size data in
      if size = 0 then mkbytes 0 else
        begin
          check_blocks size;
          let src = Bytes.create size in
            blit_bytes_to_caml_bytes data 0 src 0 size;
            let o = Bytes.create size in
              let pos = ref 0 in
                while !pos < size do
                  aes_encrypt key src !pos o !pos;
                  pos += 16
                done;
                bytes_of_caml_bytes o
        end

let string_of_input i =
  let b = Buffer.create 100 in
    try
      while true do
        match i.input_char () with
          Some c -> Buffer.add_char b c
        | None -> raise End_of_file
      done;
      assert false
    with
      End_of_file -> Buffer.contents b

let sha256 i =
  sha_256 (string_of_input i)

let sha384 i =
  sha_384 (string_of_input i)

let sha512 i =
  sha_512 (string_of_input i)

let sha256_string = sha_256

let sha384_string = sha_384

let sha512_string = sha_512

(* Given an object number, generation number, input key and key length in bits,
apply Algorithm 3.1 from the PDF Reference manual to obtain the hash to be used
by the encryption function. *)
let find_hash crypt_type obj gen key keylength =
  let from_obj =
    [| i32toi (land32 obj 0x000000ffl);
       i32toi (lsr32 (land32 obj 0x0000ff00l) 8);
       i32toi (lsr32 (land32 obj 0x00ff0000l) 16) |]
  in let from_gen =
    [| i32toi (land32 gen 0x000000ffl);
       i32toi (lsr32 (land32 gen 0x0000ff00l) 8) |]
  in let extra =
    if crypt_type = AESV2 then [| 0x73; 0x41; 0x6C; 0x54 |] else [| |]
  in
    let digest_input = string_of_int_arrays [key; from_obj; from_gen; extra] in
      int_array_of_string
        (String.sub (Digest.string digest_input) 0 (min 16 (keylength / 8 + 5)))

let decrypt_stream_data crypt_type encrypt file_encryption_key obj gen key keylength r data =
  let f =
    (if crypt_type = AESV2 then
       (if encrypt
          then aes_encrypt_data 4
          else aes_decrypt_data 4)
     else if
       (match crypt_type with AESV3 _ -> true | _ -> false)
     then
       (if encrypt
          then aes_encrypt_data 8
          else aes_decrypt_data 8)
     else
       crypt)
  in
    if r = 5 || r = 6 then
      let key =
        match file_encryption_key with
          Some k -> k
        | None -> failwith "decrypt: no key C"
      in
        f (int_array_of_string key) data
    else
      let hash =
        find_hash crypt_type (i32ofi obj) (i32ofi gen) key keylength
      in
        f hash data
