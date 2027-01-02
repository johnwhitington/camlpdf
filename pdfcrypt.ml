(* Encryption and Decryption *)
open Pdfutil
open Pdfio

let crypt_debug = ref false

(* Passwords are given to us in UTF-8. For revisions 2, 3 and 4 the standard
requires them to be in PDFDocEncoding (ISO 32000-2, 7.6.4.3.2, Algorithm 2), so
we convert them. None is returned for a password which is not UTF-8 or has a
character PDFDocEncoding cannot represent. Only passwords given by the caller
are converted: a user password recovered from /O with the owner password is
already in the right form. *)
let pdfdoc_of_password pw =
  let b = Buffer.create (String.length pw) in
  let rec go i =
    if i >= String.length pw then Some (Buffer.contents b) else
      let d = String.get_utf_8_uchar pw i in
        if not (Uchar.utf_decode_is_valid d) then None else
          match Pdfglyphlist.pdfdocencoding_of_codepoint (Uchar.to_int (Uchar.utf_decode_uchar d)) with
          | None -> None
          | Some byte -> Buffer.add_char b (Char.chr byte); go (i + Uchar.utf_decode_length d)
  in
    go 0

(* For encryption, where a password which cannot be converted is an error. *)
let pdfdoc_of_password_exn pw =
  match pdfdoc_of_password pw with
  | Some pw -> pw
  | None ->
      raise
        (Pdf.PDFError
          "Password is not UTF-8, or has characters which cannot be used with \
           this encryption method. Use AES256 encryption instead.")

(* Find a key, given a password, O entry, P entry, id entry, and key length in
bits. *)
let paddings =
  [| 0x28; 0xbf; 0x4e; 0x5e; 0x4e; 0x75; 0x8a; 0x41;
     0x64; 0x00; 0x4e; 0x56; 0xff; 0xfa; 0x01; 0x08;
     0x2e; 0x2e; 0x00; 0xb6; 0xd0; 0x68; 0x3e; 0x80;
     0x2f; 0x0c; 0xa9; 0xfe; 0x64; 0x53; 0x69; 0x7a |]

let pad_password password =
  let pw = Array.make 32 0 in
    Array.iteri (fun i v -> if i < 32 then pw.(i) <- v) password;
    let n = Array.length password in
      if n < 32 then
        for x = n to 31 do
          pw.(x) <- paddings.(x - n)
        done;
  pw

let find_key no_encrypt_metadata password r o p id keylength =
  let password = int_array_of_string password
  in let o = int_array_of_string o
  in let id = int_array_of_string id in
    let pw = pad_password password in
      let from_p =
        [| i32toi (land32 p 0x000000ffl);
           i32toi (lsr32 (land32 p 0x0000ff00l) 8);
           i32toi (lsr32 (land32 p 0x00ff0000l) 16);
           i32toi (lsr32 (land32 p 0xff000000l) 24) |]
      in let rev4_no_metadata =
        if r >= 4 && no_encrypt_metadata then [|255; 255; 255; 255|] else [||]
      in
        let todigest = [pw; o; from_p; id; rev4_no_metadata] in
          let hash_input = string_of_int_arrays todigest in
            let hashed = Digest.string hash_input in
              let n = keylength / 8 in
              let hashed' =
                (* Algorithm 2, step (h): fifty more times, take the first n
                bytes of the previous hash and hash them. The first time,
                that is the first n bytes of [hashed], not all of it. This
                only matters for keys shorter than 128 bits. *)
                if r >= 3 then
                  let h = ref (String.sub hashed 0 n) in
                    for x = 1 to 50 do
                      h := String.sub (Digest.string !h) 0 n
                    done;
                    !h
                else
                  hashed
              in
                Array.sub (int_array_of_string hashed') 0 n

(* Authenticate the user password, given the password string and U, O, P, id
and key length entry. *)
let authenticate_user no_encrypt_metadata password r u o p id keylength =
(*flprint "AUTHENTICATE_USER\n";
  Printf.printf "no_encrypt_metadata: %b\n" no_encrypt_metadata;
  Printf.printf "user_pw = %S\n" password;
  Printf.printf "r = %i\n" r;
  Printf.printf "u = %S\n" u;
  Printf.printf "o = %S\n" o;
  Printf.printf "p = %li\n" p;
  Printf.printf "id = %S\n" id;
  Printf.printf "keylength = %i\n" keylength;
flprint "END_AUTHENTICATE_USER\n";*)
  let u = int_array_of_string u in
    let key = find_key no_encrypt_metadata password r o p id keylength in
      if r >= 3 then
        let id = int_array_of_string id in
          let todigest = [paddings; id] in
            let hash_input = string_of_int_arrays todigest in
              let hashed = Digest.string hash_input in
                let encrypted_hashed =
                  int_array_of_bytes
                    (Pdfcryptprimitives.crypt key (bytes_of_string hashed))
                in
                  let u' = ref [||] in
                    u' := encrypted_hashed;
                    for x = 1 to 19 do
                      let key' = Array.make (keylength / 8) 0 in
                        for k = 0 to (keylength / 8) - 1 do
                          key'.(k) <- key.(k) lxor x 
                        done;
                        u' :=
                          int_array_of_bytes
                            (Pdfcryptprimitives.crypt
                               key' (bytes_of_int_array !u'))
                    done;
                    Array.sub u 0 16 = !u'
      else
          u
        =
          int_array_of_bytes
            (Pdfcryptprimitives.crypt key (bytes_of_int_array paddings))

(* Decrypt a PDF file, given the user password. *)



(* Objects which came from an object stream have been decrypted with it, and
must not be decrypted again. An object which is not in the document (for
example, one being encrypted by [encrypt_object]) is not one of those. When
encrypting, this does not apply: every object is to be encrypted, wherever it
came from. Decryption is lazy (see [process_cryption]), so objects from object
streams may still be marked so when the document is encrypted again. *)
let already_decrypted encrypt pdf obj =
  not encrypt &&
  match Pdf.pdfobjmap_find obj pdf.Pdf.objects.Pdf.pdfobjects with
  | Pdf.ParsedAlreadyDecrypted _ -> true
  | _ -> false
  | exception Not_found -> false

(* /EncryptMetadata false exempts only the document-level metadata stream: the
one the catalog's /Metadata entry refers to. *)
let root_metadata_objnum pdf =
  try
    match Pdf.lookup_obj pdf pdf.Pdf.root with
    | Pdf.Dictionary d ->
        begin match lookup "/Metadata" d with
        | Some (Pdf.Indirect i) -> Some i
        | _ -> None
        end
    | _ -> None
  with
    _ -> None

(* Encrypting a stream's data may be deferred, so that it can be done in parallel
with others: see process_cryption. [work] does the encryption, touching nothing
but what it holds, so may run on any domain. [finish] puts its result in the
stream, and must be called on the calling domain. [size] is the amount of data
to be read or encrypted. Until [finish] is called, the stream's data is empty. *)
type deferred_job =
  {size : int;
   work : unit -> Pdfio.bytes;
   finish : Pdfio.bytes -> unit}

let rec decrypt
  ?defer ?metadata crypt_type pdf no_encrypt_metadata encrypt obj gen key keylength r
  file_encryption_key l
=
  match l with
  | Pdf.String s ->
      (* Avoid decrypting an object which came from an object stream, since the
      object stream has been decrypted en-masse already. *)
      if already_decrypted encrypt pdf obj then Pdf.String s else
      begin
        let f =
          (if crypt_type = Pdfcryptprimitives.AESV2 then
            (if encrypt
               then Pdfcryptprimitives.aes_encrypt_data 4
               else Pdfcryptprimitives.aes_decrypt_data 4)
           else if (match crypt_type with Pdfcryptprimitives.AESV3 _ -> true | _ -> false) then
            (if encrypt
               then Pdfcryptprimitives.aes_encrypt_data 8
               else Pdfcryptprimitives.aes_decrypt_data 8)
           else
            Pdfcryptprimitives.crypt)
        in
          let s_ints = bytes_of_string s in
            if r = 5 || r = 6 then
              let key =
                match file_encryption_key with
                  Some k -> k
                | None -> raise (Pdf.PDFError "decrypt: no key B")
              in
                Pdf.String
                  (string_of_bytes (f (int_array_of_string key) s_ints))
            else
              let hash =
                Pdfcryptprimitives.find_hash crypt_type (i32ofi obj) (i32ofi gen) key keylength
              in
                Pdf.String (string_of_bytes (f hash s_ints))
      end
  | (Pdf.Stream _) as stream ->
      decrypt_stream
         ?defer ?metadata crypt_type pdf no_encrypt_metadata encrypt obj gen key keylength r
         file_encryption_key stream
  | Pdf.Array a ->
      if already_decrypted encrypt pdf obj then Pdf.Array a else
      begin
          Pdf.recurse_array
            (decrypt ?defer ?metadata crypt_type pdf no_encrypt_metadata encrypt obj
             gen key keylength r file_encryption_key)
            a
      end
  | Pdf.Dictionary d ->
      if already_decrypted encrypt pdf obj then Pdf.Dictionary d else
      begin
          Pdf.recurse_dict
            (decrypt ?defer ?metadata crypt_type pdf no_encrypt_metadata encrypt obj
             gen key keylength r file_encryption_key)
            d
      end
  | x -> x

(* A stream which is not to be encrypted or decrypted: the document-level
metadata stream when /EncryptMetadata is false, or a stream with an identity
crypt filter. Crypt filters exist only from security handler revision 4
onwards. Before that, every stream is encrypted, and a /Crypt filter (for
example, one left over in a file which was decrypted by some other program)
must not exempt it, or other readers would decrypt data which was never
encrypted. If [metadata] is given, it is the number of the document-level
metadata stream (or None if there is none), found beforehand. *)
and is_identity ?metadata no_encrypt_metadata pdf obj r d =
  let identity_crypt_filter_present =
    r >= 4 &&
    match Pdf.lookup_direct pdf "/Filter" d with
    | Some (Pdf.Name "/Crypt")
    | Some (Pdf.Array (Pdf.Name "/Crypt"::_)) ->
        begin match Pdf.lookup_direct pdf "/DecodeParms" d with
        | Some (Pdf.Dictionary decodeparmsdict)
        | Some (Pdf.Array (Pdf.Dictionary decodeparmsdict::_)) ->
            begin match
              Pdf.lookup_direct
                pdf "/Name" (Pdf.Dictionary decodeparmsdict)
            with
            | Some (Pdf.Name "/Identity") | None -> true
            | _ -> false
            end
        | _ -> true
        end
    | _ -> false
  in
    (no_encrypt_metadata
     && Some obj =
          (match metadata with Some m -> m | None -> root_metadata_objnum pdf)
     && (match
          Pdf.lookup_direct pdf "/Type" d with
            Some (Pdf.Name "/Metadata") -> true
          | _ -> false))
    || identity_crypt_filter_present

and decrypt_stream
  ?defer ?metadata crypt_type pdf no_encrypt_metadata encrypt obj gen key keylength r
  file_encryption_key stream
=
  begin match stream with
  | Pdf.Stream {contents = (Pdf.Dictionary dict as d, data)} ->
      if is_identity ?metadata no_encrypt_metadata pdf obj r d then stream else
        (* Deferred encryption. The data is read here, on the calling domain,
        and so is the initialisation vector made. The work decrypts it if it was
        still to be decrypted, as getstream would, then encrypts it. *)
        let defer_encryption key data =
          let firstblock =
            match crypt_type with
            | Pdfcryptprimitives.AESV2 | Pdfcryptprimitives.AESV3 _ ->
                Some (int_array_of_string (Pdfcryptprimitives.random_bytes 16))
            | _ -> None
          in
          let encrypt_data plain =
            match crypt_type with
            | Pdfcryptprimitives.AESV2 -> Pdfcryptprimitives.aes_encrypt_data ?firstblock 4 key plain
            | Pdfcryptprimitives.AESV3 _ -> Pdfcryptprimitives.aes_encrypt_data ?firstblock 8 key plain
            | _ -> Pdfcryptprimitives.crypt key plain
          in
            match data with
            | Pdf.Got plain ->
                (bytes_size plain, fun () -> encrypt_data plain)
            | Pdf.ToGet toget ->
                let l = Pdf.length_of_toget toget in
                  if l = 0 then (0, fun () -> encrypt_data (mkbytes 0)) else
                    let raw =
                      Pdfio.bytes_of_input
                        (Pdf.input_of_toget toget) (Pdf.position_of_toget toget) l
                    and crypt = Pdf.crypt_of_toget toget in
                      (l, fun () -> encrypt_data (Pdf.process_deferred_cryption crypt raw))
        in
        let deferred =
          match defer with
          | Some _ when encrypt ->
              if r = 5 || r = 6 then
                begin match file_encryption_key with
                | Some k -> Some (defer_encryption (int_array_of_string k) data)
                | None -> raise (Pdf.PDFError "decrypt: no key C")
                end
              else
                Some
                  (defer_encryption
                    (Pdfcryptprimitives.find_hash crypt_type (i32ofi obj) (i32ofi gen) key keylength)
                    data)
          | _ -> None
        in
        let data' =
          match deferred with Some _ -> Pdf.Got (mkbytes 0) | None ->
          let rec f unhashed_key key data =
            let crypt =
              Pdf.ToDecrypt
                {Pdf.crypt_type = crypt_type;
                 Pdf.file_encryption_key = file_encryption_key;
                 Pdf.obj = obj;
                 Pdf.gen = gen;
                 Pdf.key = unhashed_key;
                 Pdf.keylength = keylength;
                 Pdf.r = r}
            in
            match data with
              Pdf.Got data ->
                (*Printf.printf "decrypt_stream: Got, encrypt = %b\n" encrypt;*)
                (if crypt_type = Pdfcryptprimitives.AESV2 then
                   (if encrypt
                      then
                        Pdf.Got (Pdfcryptprimitives.aes_encrypt_data 4 key data)
                      else
                        Pdf.ToGet
                          (Pdf.toget ~crypt (Pdfio.input_of_bytes data) 0 (bytes_size data)))
                 else if
                   (match crypt_type with Pdfcryptprimitives.AESV3 _ -> true | _ -> false)
                 then
                   (if encrypt
                      then
                        Pdf.Got (Pdfcryptprimitives.aes_encrypt_data 8 key data)
                      else
                        Pdf.ToGet
                          (Pdf.toget ~crypt (Pdfio.input_of_bytes data) 0 (bytes_size data)))
                 else
                   if encrypt then
                     Pdf.Got (Pdfcryptprimitives.crypt key data)
                   else
                     Pdf.ToGet
                       (Pdf.toget ~crypt (Pdfio.input_of_bytes data) 0 (bytes_size data)))
            | Pdf.ToGet toget ->
                (*Printf.printf "decrypt_stream: ToGet, encrypt = %b\n" encrypt;*)
                if encrypt then 
                  (* If encrypting, call getstream, then go again *)
                  begin
                    Pdf.getstream stream;
                    match stream with
                      Pdf.Stream {contents = (_, data)} -> f unhashed_key key data
                    | _ -> assert false
                  end
                else
                  (* Otherwise, do the deferred decryption magic *)
                  let crypt =
                    Pdf.ToDecrypt
                      {Pdf.crypt_type = crypt_type;
                       Pdf.file_encryption_key = file_encryption_key;
                       Pdf.obj = obj;
                       Pdf.gen = gen;
                       Pdf.key = unhashed_key;
                       Pdf.keylength = keylength;
                       Pdf.r = r}
                  in
                    Pdf.ToGet
                      (Pdf.toget ~crypt
                        (Pdf.input_of_toget toget) (Pdf.position_of_toget toget) (Pdf.length_of_toget toget))
          in
            if r = 5 || r = 6 then
              let key =
                match file_encryption_key with
                  Some k -> k
                | None -> raise (Pdf.PDFError "decrypt: no key C")
              in
                f (int_array_of_string key) (int_array_of_string key) data
            else
              let hash =
                Pdfcryptprimitives.find_hash crypt_type (i32ofi obj) (i32ofi gen) key keylength
              in
                f key hash data
        in let dict' =
          Pdf.recurse_dict
            (decrypt ?defer ?metadata crypt_type pdf no_encrypt_metadata encrypt
             obj gen key keylength r file_encryption_key)
            dict
        in
          begin match deferred, defer with
          | Some (size, work), Some defer ->
              let contents = ref (dict', Pdf.Got (mkbytes 0)) in
                defer
                  {size; work;
                   finish =
                     (fun encrypted ->
                        contents :=
                          (Pdf.replace_dict_entry dict' "/Length" (Pdf.Integer (bytes_size encrypted)),
                           Pdf.Got encrypted))};
                Pdf.Stream contents
          | _ ->
          let dict'' =
            match data' with Pdf.Got data' ->
              Pdf.replace_dict_entry
                dict' "/Length" (Pdf.Integer (bytes_size data'))
            | _ -> dict'
          in
            Pdf.Stream {contents = (dict'', data')}
          end
  | _ -> assert false
  end

let process_cryption
  no_encrypt_metadata encrypt pdf crypt_type user_pw r u o p id keylength
  file_encryption_key
=
  let encryption_object_number =
    match pdf.Pdf.trailerdict with
    | Pdf.Dictionary d ->
        begin match lookup "/Encrypt" d with
        | Some (Pdf.Indirect i) -> i
        | _ -> -1
        end
    | _ -> -1
  in
  let warn objnum =
    Pdfe.log (Printf.sprintf "Warning: unable to decrypt object %i\n" objnum)
  in
  (* Decryption is lazy, so that a large file need not be parsed in full just to
  be decrypted. Objects already parsed are decrypted now. Those not yet parsed
  are decrypted when they are, by wrapping the document's parser. Objects from
  object streams need nothing: they are decrypted with their object stream when
  it is read. Otherwise, the outcome is as if every object had been decrypted
  now: each is logged as altered, every generation number becomes zero (those
  needed for decryption are kept here), and the document-level metadata stream
  is the one at the time of decryption.

  While an object is being decrypted, it may be looked up (for example, a stream
  whose /DecodeParms refers to itself). It is then the object as parsed, still
  encrypted, as it would be if it had been parsed before decryption. *)
  let do_decryption key =
    if pdf.Pdf.objects.Pdf.read_through <> None then
      raise (Pdf.PDFError "decryption: not possible on a read-through copy (detach it first)");
    let map = pdf.Pdf.objects.Pdf.pdfobjects in
    let metadata = if no_encrypt_metadata then root_metadata_objnum pdf else None in
    let gens = Hashtbl.create 16 in
    let parsed = ref [] in
    let all = ref [] in
    let object_streams = Hashtbl.create 16 in
      Pdf.pdfobjmap_iter
        (fun objnum data ->
           if objnum <> encryption_object_number then
             begin
               all := objnum :: !all;
               let gen = Pdf.pdfobjmap_gen objnum map in
                 if gen <> 0 then Hashtbl.replace gens objnum gen;
                 match data with
                 | Pdf.Parsed _ | Pdf.ParsedAlreadyDecrypted _ -> parsed := objnum :: !parsed
                 | Pdf.ToParseFromObjectStream (_, s, _, _) -> Hashtbl.replace object_streams s ()
                 | Pdf.ToParse -> ()
             end)
        map;
      let decrypt_object objnum obj =
        let gen = match Hashtbl.find_opt gens objnum with Some g -> g | None -> 0 in
          try
            decrypt ~metadata crypt_type pdf no_encrypt_metadata encrypt objnum
            gen key keylength r file_encryption_key obj
          with
            _ -> warn objnum; obj
      in
        Hashtbl.iter
          (fun objnum _ -> Pdf.pdfobjmap_add objnum (Pdf.pdfobjmap_find objnum map) 0 map)
          gens;
        (* Object streams are not logged: reading any object from one removes it
        from the document. *)
        iter
          (fun objnum ->
             if not (Hashtbl.mem object_streams objnum) then
               pdf.Pdf.objects.Pdf.log <- (objnum, Pdf.Altered) :: pdf.Pdf.objects.Pdf.log)
          (rev !all);
        begin match pdf.Pdf.objects.Pdf.parse with
        | None -> ()
        | Some parse ->
            let in_progress = Hashtbl.create 16 in
              pdf.Pdf.objects.Pdf.parse <-
                Some
                  (fun objnum ->
                     match Hashtbl.find_opt in_progress objnum with
                     | Some obj -> obj
                     | None ->
                         let obj = parse objnum in
                           if objnum = encryption_object_number then obj else
                             begin
                               Hashtbl.replace in_progress objnum obj;
                               Fun.protect
                                 ~finally:(fun () -> Hashtbl.remove in_progress objnum)
                                 (fun () -> decrypt_object objnum obj)
                             end)
        end;
        iter
          (fun objnum ->
             match Pdf.pdfobjmap_find_opt objnum map with
             | Some (Pdf.Parsed obj | Pdf.ParsedAlreadyDecrypted obj) ->
                 Pdf.pdfobjmap_add objnum (Pdf.Parsed (decrypt_object objnum obj)) 0 map
             | _ -> ())
          (rev !parsed)
  in
  (* When encrypting, stream data is encrypted in batches, the work shared among
  domains. Objects are processed in the same order as when decrypting, and put
  into the document as they are, with their streams' data empty until their
  batch is done. Then each object's outcome is dealt with, in order. An object
  which could not be encrypted is replaced by null, with a warning: it must not
  be written unencrypted into an encrypted file. This is so rare that we prefer
  it to holding the whole document's data until all is known to be encrypted. *)
  let do_encryption_in_parallel key =
    let pending = ref [] and pending_bytes = ref 0 in
    let null_out objnum =
      Pdfe.log (Printf.sprintf "Warning: unable to encrypt object %i. Replacing it with null.\n" objnum);
      ignore (Pdf.addobj_given_num pdf (objnum, Pdf.Null))
    in
    let flush () =
      let objects = rev !pending in
        pending := [];
        pending_bytes := 0;
        let jobs =
          Array.of_list (flatten (map (function (_, Some js) -> js | (_, None) -> []) objects))
        in
        let total = Array.fold_left (fun t j -> t + j.size) 0 jobs in
        let order = Array.init (Array.length jobs) (fun i -> i) in
          (* Largest first, so a large stream late in the batch does not run
          alone at the end. *)
          Array.stable_sort (fun a b -> compare jobs.(b).size jobs.(a).size) order;
          let results_in_order =
            parallel_map
              ~domains:(if total < 256 * 1024 then 1 else !max_domains)
              (fun i -> jobs.(i).work ())
              order
          in
          let results = Array.make (Array.length jobs) (Error Not_found) in
            Array.iteri (fun k i -> results.(i) <- results_in_order.(k)) order;
            let next = ref 0 in
              iter
                (fun (objnum, jobs) ->
                   match jobs with
                   | None -> null_out objnum
                   | Some js ->
                       let rs = map (fun _ -> let r = results.(!next) in incr next; r) js in
                         if List.for_all (function Ok _ -> true | Error _ -> false) rs
                           then iter2 (fun j -> function Ok b -> j.finish b | Error _ -> ()) js rs
                           else null_out objnum)
                objects
    in
      Pdf.objiter_gen
        (fun objnum gennum obj ->
           if objnum <> encryption_object_number then
             begin
               let jobs = ref [] in
                 begin match
                   decrypt
                     ~defer:(fun j -> jobs := j :: !jobs)
                     crypt_type pdf no_encrypt_metadata encrypt objnum
                     gennum key keylength r file_encryption_key obj
                 with
                 | obj' ->
                     ignore (Pdf.addobj_given_num pdf (objnum, obj'));
                     pending := (objnum, Some (rev !jobs)) :: !pending;
                     iter (fun j -> pending_bytes += j.size) !jobs
                 | exception _ ->
                     (* Not put in the document unencrypted, even for now. *)
                     ignore (Pdf.addobj_given_num pdf (objnum, Pdf.Null));
                     pending := (objnum, None) :: !pending
                 end;
                 if !pending_bytes >= 64 * 1024 * 1024 then flush ()
             end)
        pdf;
      flush ()
  in
  let do_encryption key =
    if encrypt then do_encryption_in_parallel key else do_decryption key;
    let trailerdict' = Pdf.remove_dict_entry pdf.Pdf.trailerdict "/Encrypt" in
      pdf.Pdf.trailerdict <- trailerdict';
      Some pdf
  in
    if r = 5 || r = 6 then (* AESV3 *)
      begin match file_encryption_key with
      | Some k -> do_encryption (int_array_of_string k)
      | None -> None
      end
    else if
      authenticate_user no_encrypt_metadata user_pw r u o p id keylength
    then
      do_encryption (find_key no_encrypt_metadata user_pw r o p id keylength)
    else None

(*let printable_of_string s =
  String.concat
    "" (map (fun c -> Printf.sprintf "%02x" (int_of_char c)) (explode s))*)

let get_encryption_values pdf =
  match Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict with
  | None -> raise (Pdf.PDFError "get_encryption_values: unencrypted pdf")
  | Some encryptdict ->
      let crypt_type =
        match
          Pdf.lookup_direct pdf "/Filter" encryptdict,
          Pdf.lookup_direct pdf "/V" encryptdict,
          Pdf.lookup_direct pdf "/Length" encryptdict,
          Pdf.lookup_direct pdf "/R" encryptdict
        with
        | Some (Pdf.Name "/Standard"), Some (Pdf.Integer 1), _, Some (Pdf.Integer r)
        | Some (Pdf.Name "/Standard"), Some (Pdf.Integer 2), None, Some (Pdf.Integer r) ->
            Some (Pdfcryptprimitives.ARC4 (40, r))
        | Some (Pdf.Name "/Standard"), Some (Pdf.Integer 2), Some (Pdf.Integer n), _
            when n mod 8 = 0 && n >= 40 && n <= 128 ->
              Some (Pdfcryptprimitives.ARC4 (n, 3))
        | Some (Pdf.Name "/Standard"), Some (Pdf.Integer (4 | 5)), length, Some (Pdf.Integer r) ->
            begin match Pdf.lookup_direct pdf "/CF" encryptdict with
            | Some cfdict ->
                begin match Pdf.lookup_direct pdf "/StdCF" cfdict with
                | Some stdcfdict ->
                    begin match Pdf.lookup_direct pdf "/CFM" stdcfdict with
                    | Some (Pdf.Name "/V2") ->
                        begin match length with
                        | Some (Pdf.Integer i) -> Some (Pdfcryptprimitives.ARC4 (i, 4))
                        | _ ->
                            begin match Pdf.lookup_direct pdf "/Length" cfdict with
                            | Some (Pdf.Integer i) -> Some (Pdfcryptprimitives.ARC4 (i, 4))
                            | _ -> None
                            end
                        end
                    | Some (Pdf.Name "/AESV2") -> Some Pdfcryptprimitives.AESV2
                    | Some (Pdf.Name "/AESV3") -> Some (Pdfcryptprimitives.AESV3 (r = 6))
                    | _ -> None
                    end
                | _ -> None
                end
            | _ -> None
            end
        | _ -> None
      in
        let chop_string3248 n s =
          let need = match crypt_type with Some (Pdfcryptprimitives.AESV3 _) -> 48 | _ -> 32 in
            if String.length s < need then
              raise (Pdf.PDFError (n ^ ": too small in get_encryption_values"))
            else
              String.sub s 0 need
        in
          match crypt_type with
          | None -> raise (Pdf.PDFError "No encryption method")
          | Some crypt_type ->
              let o =
                match Pdf.lookup_direct pdf "/O" encryptdict with
                | Some (Pdf.String o) -> chop_string3248 "/O" o
                | _ -> raise (Pdf.PDFError "Bad or missing /O entry")
              and u =
                match Pdf.lookup_direct pdf "/U" encryptdict with
                | Some (Pdf.String u) -> chop_string3248 "/U" u
                | _ -> raise (Pdf.PDFError "Bad or missing /U entry")
              and p =
                match Pdf.lookup_direct pdf "/P" encryptdict with
                | Some (Pdf.Integer flags) -> i32ofi flags
                | _ -> raise (Pdf.PDFError "Bad or missing /P entry")
              and id =
                match Pdf.lookup_direct pdf "/ID" pdf.Pdf.trailerdict with
                | Some (Pdf.Array [Pdf.String s; _]) -> s
                | _ -> raise (Pdf.PDFError "Bad or missing /ID element")
              and oe =
                match Pdf.lookup_direct pdf "/OE" encryptdict with
                | Some (Pdf.String s) -> Some s
                | _ -> None
              and ue =
                match Pdf.lookup_direct pdf "/UE" encryptdict with
                | Some (Pdf.String s) -> Some s
                | _ -> None
              in
                (*Printf.printf "Encryption Values...\n";
                Printf.printf "crypt_type = %s\n" (string_of_encryption crypt_type);
                Printf.printf "p = %li\n" p;
                Printf.printf "u = %s\n" (printable_of_string u);
                Printf.printf "o = %s\n" (printable_of_string o);
                if ue <> None then Printf.printf "ue = %s\n" (printable_of_string (unopt ue));
                if oe <> None then Printf.printf "oe = %s\n" (printable_of_string (unopt oe));*)
                crypt_type, u, o, p, id, ue, oe

(* Encryption methods, for writing. Re-exported by Pdfwrite. *)
type encryption_method =
  | PDF40bit
  | PDF128bit
  | AES128bit of bool (* true = encrypt metadata, false = don't. *)
  | AES256bit of bool (* as above *)
  | AES256bitISO of bool (* as above *)
  | AlreadyEncrypted (* Used as a flag to prevent garbage collection *)

(* Permissions *)
type permission =
  | NoEdit (* R2, Bit 4 *)
  | NoPrint (* R2, Bit 3 *)
  | NoCopy (* R2, Bit 5 *)
  | NoAnnot (* R2, Bit 6 *)
  | NoForms (* R3 only, Bit 9 *)
  | NoExtract (* R3 only, Bit 10 *)
  | NoAssemble (* R3 only, Bit 11 *)
  | NoHqPrint (* R3 only, Bit 12 *)

(*let string_of_permission = function
  | NoEdit -> "NoEdit"
  | NoPrint -> "NoPrint"
  | NoCopy -> "NoCopy"
  | NoAnnot -> "NoAnnot"
  | NoForms -> "NoForms"
  | NoExtract -> "NoExtract"
  | NoAssemble -> "NoAssemble"
  | NoHqPrint -> "NoHqPrint"*)

(*let string_of_bans bans =
  fold_left ( ^ ) "" (interleave " " (map string_of_permission bans))*)
  
let p_of_banlist toban =
  let p = ref 0l in
    let setbit n b =
      if b then p := Int32.logor !p (Int32.shift_left 1l (n - 1))
    in let notin =
      notpred (mem' toban)
    in
      setbit 3 (notin NoPrint);
      setbit 4 (notin NoEdit);
      setbit 5 (notin NoCopy);
      setbit 6 (notin NoAnnot);
      setbit 7 true;
      setbit 8 true;
      setbit 9 (notin NoForms);
      setbit 10 (notin NoExtract);
      setbit 11 (notin NoAssemble);
      setbit 12 (notin NoHqPrint);
      iter (fun x -> setbit x true) (ilist 13 32);
      !p

let banlist_of_p p =
  let l = ref []
  in let bitset n =
    Int32.logand (Int32.shift_right p (n - 1)) 1l = 0l
  in
    if bitset 3 then l =| NoPrint;
    if bitset 4 then l =| NoEdit;
    if bitset 5 then l =| NoCopy;
    if bitset 6 then l =| NoAnnot;
    if bitset 9 then l =| NoForms;
    if bitset 10 then l =| NoExtract;
    if bitset 11 then l =| NoAssemble;
    if bitset 12 then l =| NoHqPrint;
    !l

(*let print_string name s =
  flprint name;
  iter (Printf.printf "%i ") (map int_of_char (explode s));
  flprint "\n"*)

(* New r = 6 algorithm (2.B in the standard) *)

(* modulus 3 of the first 16 bytes of a string taken as a 128 bit big-endian
number. Since (xy mod n) is equal to (x mod n + y mod n) and 256 mod 3 is 1, we
can just sum the bytes and take the modulus afterward. Logic due to Jay
Birkenbilt. *)
let mod3 b =
  let x = ref 0 in
    for i = 0 to 15 do x += int_of_char b.[i] done;
    !x mod 3

let prs s =
  String.iter
    (fun x -> Printf.printf "%02x" (int_of_char x))
    (if String.length s > 16 then String.sub s 0 16 else s);
  flprint "\n"

let shamix_cache = Hashtbl.create 16

let shamix password udata s =
  try Hashtbl.find shamix_cache (password, udata, s) with
    Not_found ->
      if !crypt_debug then
        begin
          flprint "Beginning of shamix\n Password is\n"; prs password; flprint "udata is\n";
          prs (match udata with None -> "" | Some x -> x);
        end;
      let k = ref (Pdfcryptprimitives.sha256_string s)
      and fin = ref false
      and round = ref 0
      and last_e = ref 0 in
        while not !fin do
          round += 1;
          let k1 = password ^ !k ^ match udata with None -> "" | Some x -> x in
            let k1_64 = String.concat "" (many k1 64) in
              let e =
                let key = int_array_of_string (String.sub !k 0 16) 
                and firstblock = int_array_of_string (String.sub !k 16 16) in
                  let raw =
                    string_of_bytes
                      (Pdfcryptprimitives.aes_encrypt_data
                         ~firstblock:firstblock 4 key (Pdfio.bytes_of_string k1_64))
                  in
                    String.sub raw 16 (String.length raw - 32)
              in
                last_e := int_of_char e.[String.length e - 1];
                k := (match mod3 e with
                          0 -> Pdfcryptprimitives.sha256_string
                        | 1 -> Pdfcryptprimitives.sha384_string
                        | _ -> Pdfcryptprimitives.sha512_string) e;
          fin := !round >= 64 && !last_e <= !round - 32
        done;
        let result = String.sub !k 0 32 in
          if !crypt_debug then
            begin flprint "RESULT:\n"; prs result end;
          Hashtbl.add shamix_cache (password, udata, s) result;
          result

(* Passwords for revisions 5 and 6 (AES-256) come to us already processed with
SASLprep, which the caller must do. Only the first 127 bytes are used. *)
let make_utf8 pw =
  if String.length pw > 127 then String.sub pw 0 127 else pw

let zero_iv = String.make 16 '\000'

(* Part of Algorithm 3.2a - making the intermediate key using owner password. *)
let file_encryption_key_aesv3 ?digest iso utf8pw o oe u =
  if String.length o < 48 || String.length u < 48 then raise (Pdf.PDFError "/O too short in make_intermediate_owner_key_aesv3") else
    let d =
      match digest with
      | Some d -> 
         if Array.length d <> 32 then Pdfe.log (Printf.sprintf "file_encryption_key_aesv3 pre-made length %i\n" (Array.length d));
         d
      | None ->
          let i =
            int_array_of_string
            ((if iso then shamix utf8pw (Some u) else Pdfcryptprimitives.sha256_string)
                (String.concat "" [utf8pw; String.sub o 40 8; String.sub u 0 48]))
          in
            if Array.length i <> 32 then Pdfe.log (Printf.sprintf "file_encryption_key_aesv3 made length %i\n" (Array.length i));
            i
    in
      Pdfcryptprimitives.aes_decrypt_data ~remove_padding:false 8 d (bytes_of_string (zero_iv ^ oe))

let file_encryption_key_aesv3_user iso utf8pw u ue =
  if String.length u < 48 then raise (Pdf.PDFError "/U too short in file_encryption_key_aesv3_user") else
    Pdfcryptprimitives.aes_decrypt_data ~remove_padding:false
      8
      (int_array_of_string
        ((if iso then shamix utf8pw None else Pdfcryptprimitives.sha256_string)
         (String.concat "" [utf8pw; String.sub u 40 8])))
      (bytes_of_string (zero_iv ^ ue))

(* Algorithm 3.12 - Authenticating the owner password. *)
let authenticate_owner_password_aesv3 iso utf8pw u o =
  if String.length o < 48 || String.length u < 48 then
    raise (Pdf.PDFError "/O too short in authenticate_owner_password")
  else
      (if iso then shamix utf8pw (Some u) else Pdfcryptprimitives.sha256_string)
      (String.concat "" [utf8pw; String.sub o 32 8; String.sub u 0 48])
    =
      String.sub o 0 32

(* Algorithm 3.11 - Authenticating the user password. *)
let authenticate_user_password_aesv3 iso utf8pw u =
  if String.length u < 48 then raise (Pdf.PDFError "/U too short in authenticate_owner_password") else
    (if iso then shamix utf8pw None else Pdfcryptprimitives.sha256_string)
    (String.concat "" [utf8pw; String.sub u 32 8])
  = String.sub u 0 32

(* Part of algorithm 3.2a - return p from perms so we can check they match *)
let p_of_perms key perms =
  if String.length perms < 16 then raise (Pdf.PDFError "Wrong length in /Perms") else
  let ps = Pdfcryptprimitives.aes_decrypt_data_ecb ~remove_padding:false 8 (int_array_of_bytes key) (bytes_of_string perms) in
    let ints = int_array_of_bytes ps in
      if ints.(9) <> int_of_char 'a' || ints.(10) <> int_of_char 'd' || ints.(11) <> int_of_char 'b'
        then None
        else
          Some
            (lor32
              (lor32 (lsl32 (i32ofi ints.(0)) 0) (lsl32 (i32ofi ints.(1)) 8))
              (lor32 (lsl32 (i32ofi ints.(2)) 16) (lsl32 (i32ofi ints.(3)) 24)))

(* Main function for decryption. With [encode], the user password is the
caller's, and is converted to PDFDocEncoding for revisions 2 to 4. *)
let decrypt_pdf_inner ?keyfromowner ~encode user_pw pdf =
  match Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict with
  | None -> Some pdf, []
  | Some encrypt_dict ->
     let crypt_type, u, o, p, id, ue, oe = get_encryption_values pdf in
       let r, keylength, file_encryption_key =
         match crypt_type with
         | Pdfcryptprimitives.AESV2 -> 4, 128, None
         | Pdfcryptprimitives.AESV3 iso ->
             begin match oe, ue with
             | Some _, Some ue ->
                 begin match keyfromowner with
                 | Some k -> 5, 256, Some k
                 | None ->
                     let perms =
                       match Pdf.lookup_direct pdf "/Perms" encrypt_dict with
                       | Some (Pdf.String s) -> s
                       | _ -> raise (Pdf.PDFError "Missing /Perms in encryption dictionary")
                     in
                       let auth = authenticate_user_password_aesv3 iso (make_utf8 user_pw) u in
                         if not auth then 5, 256, None else
                           let key = file_encryption_key_aesv3_user iso (make_utf8 user_pw) u ue in
                             match p_of_perms key perms with
                             | None -> raise (Failure "/Perms file permissions corrupted")
                             | Some x when x = p -> 5, 256, Some (string_of_bytes key)
                             | Some _ -> raise (Failure "Mismatched /Perms and /P permissions")
                 end
             | _ -> raise (Failure "decrypt_pdf: no oe")
             end
         | Pdfcryptprimitives.ARC4 (k, r) -> r, k, None
       in let encrypt_metadata =
         match Pdf.lookup_direct pdf "/EncryptMetadata" encrypt_dict with
         | Some (Pdf.Boolean false) -> false
         | _ -> true
       in
         let perms =
           match Pdf.lookup_direct pdf "/Perms" encrypt_dict with
           | Some (Pdf.String s) -> s
           | _ -> ""
         in
           pdf.Pdf.saved_encryption <-
             Some
               {Pdf.from_get_encryption_values = (crypt_type, u, o, p, id, ue, oe);
                Pdf.encrypt_metadata = encrypt_metadata;
                Pdf.perms = perms};
           if !crypt_debug then Pdfe.log "decrypt_pdf: ready to call process_cryption\n";
           let user_pw =
             if r = 5 || r = 6 || not encode then Some user_pw else pdfdoc_of_password user_pw
           in
             (begin match user_pw with
              | None -> None
              | Some user_pw ->
                  process_cryption
                    (not encrypt_metadata) false pdf crypt_type user_pw r u o p id
                    keylength file_encryption_key
              end,
              banlist_of_p p)

let decrypt_pdf ?keyfromowner user_pw pdf =
  decrypt_pdf_inner ?keyfromowner ~encode:true user_pw pdf

(* Calculate the owner keys from the padded owner password (as calculated by
pad_password), to be tried in order. For revision 3 or later, Algorithm 3
hashes fifty more times. The standard says to hash all of each previous hash,
but some writers (for example, qpdf) hash only its first n bytes, as in
Algorithm 2. The two agree for 128 bit keys, so only for shorter keys are both
returned. The first is the one we use when writing. *)
let owner_keys padded_owner keylength r =
  let n = keylength / 8 in
  let digest1 = Digest.string (string_of_int_array padded_owner) in
  let iterate truncate =
    let d = ref digest1 in
      for _ = 1 to 50 do
        d := Digest.string (if truncate then String.sub !d 0 n else !d)
      done;
      int_array_of_string (String.sub !d 0 n)
  in
    if r < 3 then [int_array_of_string (String.sub digest1 0 n)]
    else if n >= 16 then [iterate false]
    else [iterate false; iterate true]

let owner_key padded_owner keylength r =
  hd (owner_keys padded_owner keylength r)

(* Calculate XOR keys *)
let mkkey key x =
  let key' = Array.copy key in
    for k = 0 to Array.length key - 1 do
      key'.(k) <- key.(k) lxor x
    done;
    key'

(* Algorithm 7: recover the padded user password from /O and the owner key. *)
let user_password_of_owner_key key r o =
  if r = 2 then
    string_of_bytes (Pdfcryptprimitives.crypt key (bytes_of_string o))
  else (* r >= 3 *)
    begin
      let acc = ref (bytes_of_string o) in
        for x = 19 downto 0 do
          acc := Pdfcryptprimitives.crypt (mkkey key x) !acc
        done;
        string_of_bytes !acc
    end

(* The user password, from the owner password. Where there is more than one
possible owner key (see [owner_keys]), the one giving a user password which
authenticates is chosen, or None if neither does. Otherwise the single
candidate is returned, unauthenticated, for the caller to check. *)
let user_password_from_owner owner_pw r u o p id keylength =
  let padded_owner = pad_password (int_array_of_string owner_pw) in
    match
      map (fun k -> user_password_of_owner_key k r o) (owner_keys padded_owner keylength r)
    with
    | [user_pw] -> Some user_pw
    | candidates ->
        (* Only for revision 3 with a short key, where /EncryptMetadata (a
        revision 4 feature) plays no part. *)
        List.find_opt
          (fun user_pw -> authenticate_user false user_pw r u o p id keylength)
          candidates

(* Just decrypt a single stream, given the user password, and pdf. This is used
to decrypt cross-reference streams during the reading of a file -- the PDF is
only partially formed at this stage. *)
let decrypt_single_stream user_pw owner_pw pdf obj gen stream =
  (*i Printf.printf "decrypt_single_stream\n";
  begin match user_pw with None -> flprint "no user password\n" | Some x -> Printf.printf "user password |%s|\n" x end;
  begin match owner_pw with None -> flprint "no owner password\n" | Some x -> Printf.printf "owner password |%s|\n" x end; i*)
  match Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict with
  | None -> stream 
  | Some encrypt_dict ->
     let crypt_type, u, o, p, id, ue, oe = get_encryption_values pdf in
       let r, keylength =
         match crypt_type with
         | Pdfcryptprimitives.AESV2 -> 4, 128
         | Pdfcryptprimitives.AESV3 b -> (if b then 6 else 5), 256
         | Pdfcryptprimitives.ARC4 (k, r) -> r, k
       in let no_encrypt_metadata =
         match Pdf.lookup_direct pdf "/EncryptMetadata" encrypt_dict with
         | Some (Pdf.Boolean false) -> true
         | _ -> false
       in
           match r, keylength, ue, oe with
           | (5 | 6), 256, Some ue, Some oe ->
               let owner_pw = match owner_pw with Some x -> x | None -> ""
               and user_pw = match user_pw with Some x -> x | None -> "" in
                 (* Generate a file encryption key from either the owner or user password *)
                 let file_encryption_key =
                   if authenticate_user_password_aesv3 (r = 6) (make_utf8 user_pw) u
                     then file_encryption_key_aesv3_user (r = 6) (make_utf8 user_pw) u ue
                     else if authenticate_owner_password_aesv3 (r = 6) (make_utf8 owner_pw) u o
                       then file_encryption_key_aesv3 (r = 6) (make_utf8 owner_pw) o oe u
                       else raise (Pdf.PDFError "Encryption: Could not decrypt single stream: Bad or not supplied AESV3 user or owner password")
                 in
                   decrypt_stream
                     crypt_type pdf no_encrypt_metadata false obj gen (int_array_of_bytes file_encryption_key)
                     keylength r (Some (string_of_bytes file_encryption_key)) stream
           | _ ->
         if owner_pw <> None then
           (* Decode with owner password *)
           (* Authenticate the owner password and calculate the key *)
           match
             match pdfdoc_of_password (unopt owner_pw) with
             | None -> None
             | Some owner_pw_string -> user_password_from_owner owner_pw_string r u o p id keylength
           with
             | Some user_pw when authenticate_user no_encrypt_metadata user_pw r u o p id keylength ->
                 let key = find_key no_encrypt_metadata user_pw r o p id keylength in
                   decrypt_stream crypt_type pdf no_encrypt_metadata false obj gen key keylength r None stream
             | _ ->
                 raise (Pdf.PDFError "Encryption: Bad or not supplied owner password when decrypting single stream")
         else
           (* We're using user password. If none, assume it's blank *)
           match pdfdoc_of_password (match user_pw with None -> "" | Some x -> x) with
           | Some user_pw_string when authenticate_user no_encrypt_metadata user_pw_string r u o p id keylength ->
               let key = find_key no_encrypt_metadata user_pw_string r o p id keylength in
                 decrypt_stream crypt_type pdf no_encrypt_metadata false obj gen key keylength r None stream
           | _ ->
               raise (Pdf.PDFError "Encryption: Bad or not supplied password when decrypting single stream")

let key_or_user_password_from_owner ?encryption_values owner_pw pdf =
    let crypt_type, u, o, p, id, oe =
      match encryption_values with
        Some e -> e
      | None ->
          let crypt_type, u, o, p, id, _, oe = get_encryption_values pdf in
            crypt_type, u, o, p, id, oe
    in
      let r, keylength =
        match crypt_type with
        | Pdfcryptprimitives.AESV2 -> 4, 128
        | Pdfcryptprimitives.AESV3 x -> (if x then 6 else 5), 256
        | Pdfcryptprimitives.ARC4 (k, r) -> r, k
      in
        if r = 5 || r = 6 then
          if authenticate_owner_password_aesv3 (r = 6) (make_utf8 owner_pw) u o then
          begin
            match oe with
            | None -> raise (Pdf.PDFError "decrypt_pdf_owner: No /OE entry found")
            | Some oe ->
                let key = string_of_bytes (file_encryption_key_aesv3 (r = 6) (make_utf8 owner_pw) o oe u) in
                  Some (key, "")
          end
          else
             None
        else
          match pdfdoc_of_password owner_pw with
          | None -> None
          | Some owner_pw ->
              match user_password_from_owner owner_pw r u o p id keylength with
              | Some user_pw -> Some ("", user_pw)
              | None -> None

(* Decrypt with the owner password. *)
let decrypt_pdf_owner owner_pw pdf =
  (*Printf.printf "decrypt_pdf_owner with owner pw A%sA\n" owner_pw; flprint "\n";*)
  match Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict with
    None -> Some pdf
  | _ ->
    match key_or_user_password_from_owner owner_pw pdf with
      None -> None
    | Some (key, user_pw) -> fst (decrypt_pdf_inner ~encode:false user_pw ~keyfromowner:key pdf)

(* Make an owner password *)
let mk_owner r owner_pw user_pw keylength =
  let padded_owner =
    let source =
      if owner_pw = "" then user_pw else owner_pw
    in
     pad_password (int_array_of_string source)
  in
    let key = owner_key padded_owner keylength r in
      let padded_user = pad_password (int_array_of_string user_pw) in
        if r = 2 then
          string_of_bytes (Pdfcryptprimitives.crypt key (bytes_of_int_array padded_user))
        else (* r >= 3 *)
          let acc = ref (Pdfcryptprimitives.crypt key (bytes_of_int_array padded_user)) in
            for x = 1 to 19 do
              acc := Pdfcryptprimitives.crypt (mkkey key x) !acc
            done;
            string_of_bytes !acc
            
(* Make a user password *)
let mk_user no_encrypt_metadata user_pw o p id r keylength =
  let key = find_key no_encrypt_metadata user_pw r o p id keylength in
    if r = 2 then
      string_of_bytes (Pdfcryptprimitives.crypt key (bytes_of_int_array paddings))
    else (* r >= 3 *)
      let digest_input = [paddings; int_array_of_string id] in
        let d = Digest.string (string_of_int_arrays digest_input) in
          let acc = ref (Pdfcryptprimitives.crypt key (bytes_of_string d)) in
            for x = 1 to 19 do
              acc := Pdfcryptprimitives.crypt (mkkey key x) !acc
            done;
            string_of_bytes !acc ^ (implode (many '\000' 16))

(* Get the ID, or add one if there's not one there. Return the updated pdf and
the ID *)
let get_or_add_id pdf =    
  match Pdf.lookup_direct pdf "/ID" pdf.Pdf.trailerdict with
  | Some (Pdf.Array [Pdf.String s; _]) ->
      s, pdf
  | _ ->
      let idobj = Pdf.generate_id pdf "" (fun () -> Random.float 1.) in
        let pdf' =
          {pdf with
            Pdf.trailerdict =
              Pdf.add_dict_entry pdf.Pdf.trailerdict "/ID" idobj}
        in
          match idobj with
          | Pdf.Array [Pdf.String s; _] -> s, pdf'
          | _ -> assert false

(* 40bit encryption *)
let encrypt_pdf_40bit_inner owner user p user_pw id pdf =
  let crypt_dict =
    Pdf.Dictionary
      ["/Filter", Pdf.Name "/Standard";
       "/V", Pdf.Integer 1;
       "/R", Pdf.Integer 2;
       "/O", Pdf.String owner;
       "/U", Pdf.String user;
       "/P", Pdf.Integer (i32toi p)]
  in
    match process_cryption false true pdf (Pdfcryptprimitives.ARC4 (40, 2)) user_pw 2 user owner p id 40 None with
    | Some pdf ->
        let crypt_dict_num = Pdf.addobj pdf crypt_dict in
          {pdf with
            Pdf.trailerdict =
              Pdf.add_dict_entry
                pdf.Pdf.trailerdict "/Encrypt" (Pdf.Indirect crypt_dict_num)}
    | None -> raise (Pdf.PDFError "Encryption 40 failed")

let encrypt_pdf_40bit user_pw owner_pw banlist pdf =
  let user_pw = pdfdoc_of_password_exn user_pw
  and owner_pw = pdfdoc_of_password_exn owner_pw in
  let p = p_of_banlist banlist
  in let owner = mk_owner 2 owner_pw user_pw 40
  in let id, pdf = get_or_add_id pdf in
    let user = mk_user false user_pw owner p id 2 40 in
      encrypt_pdf_40bit_inner owner user p user_pw id pdf

(* 128bit encryption *)
(* RC4 encryption, revision 3, with a key of [keylength] bits (40 to 128, a
multiple of 8). We write only 128 bit keys, but must be able to re-encrypt a
document which had a shorter one. *)
let encrypt_pdf_rc4_r3_inner keylength owner user p user_pw id pdf =
  let crypt_dict =
    Pdf.Dictionary
      ["/Filter", Pdf.Name "/Standard";
       "/V", Pdf.Integer 2;
       "/R", Pdf.Integer 3;
       "/O", Pdf.String owner;
       "/U", Pdf.String user;
       "/Length", Pdf.Integer keylength;
       "/P", Pdf.Integer (i32toi p)]
  in
    match process_cryption false true pdf (Pdfcryptprimitives.ARC4 (keylength, 3)) user_pw 3 user owner p id keylength None with
    | Some pdf ->
        let crypt_dict_num = Pdf.addobj pdf crypt_dict in
          {pdf with
            Pdf.trailerdict =
              Pdf.add_dict_entry pdf.Pdf.trailerdict "/Encrypt" (Pdf.Indirect crypt_dict_num)}
    | None -> raise (Pdf.PDFError (Printf.sprintf "Encryption %i failed" keylength))

let encrypt_pdf_128bit_inner owner user p user_pw id pdf =
  encrypt_pdf_rc4_r3_inner 128 owner user p user_pw id pdf

let encrypt_pdf_128bit_inner_r4 owner user p user_pw id pdf encrypt_metadata =
  let crypt_dict =
    Pdf.Dictionary
      ["/Filter", Pdf.Name "/Standard";
       "/V", Pdf.Integer 4;
       "/CF",
          Pdf.Dictionary
            ["/StdCF",
              Pdf.Dictionary
                ["/Length", Pdf.Integer 16;
                 "/AuthEvent", Pdf.Name "/DocOpen";
                 "/CFM", Pdf.Name "/V2"]];
       "/EncryptMetadata", Pdf.Boolean encrypt_metadata;
       "/Length", Pdf.Integer 128;
       "/R", Pdf.Integer 4;
       "/O", Pdf.String owner;
       "/U", Pdf.String user;
       "/P", Pdf.Integer (i32toi p);
       "/StrF", Pdf.Name "/StdCF";
       "/StmF", Pdf.Name "/StdCF"]
  in
    match process_cryption (not encrypt_metadata) true pdf (Pdfcryptprimitives.ARC4 (128, 4)) user_pw 4 user owner p id 128 None with
    | Some pdf ->
        let crypt_dict_num = Pdf.addobj pdf crypt_dict in
          {pdf with
            Pdf.trailerdict =
              Pdf.add_dict_entry pdf.Pdf.trailerdict "/Encrypt" (Pdf.Indirect crypt_dict_num)}
    | None -> raise (Pdf.PDFError "Encryption 128 r4 failed")

let encrypt_pdf_128bit user_pw owner_pw banlist pdf =
  let user_pw = pdfdoc_of_password_exn user_pw
  and owner_pw = pdfdoc_of_password_exn owner_pw in
  let p = p_of_banlist banlist
  in let owner = mk_owner 3 owner_pw user_pw 128
  in let id, pdf = get_or_add_id pdf in
    let user = mk_user false user_pw owner p id 3 128 in
      encrypt_pdf_128bit_inner owner user p user_pw id pdf

(* AES Encryption. *)
let encrypt_pdf_AES_inner owner user p user_pw id encrypt_metadata pdf =
  let crypt_dict =
    Pdf.Dictionary
      ["/Filter", Pdf.Name "/Standard";
       "/V", Pdf.Integer 4;
       "/CF",
          Pdf.Dictionary
            ["/StdCF",
              Pdf.Dictionary
                ["/Length", Pdf.Integer 16;
                 "/AuthEvent", Pdf.Name "/DocOpen";
                 "/CFM", Pdf.Name "/AESV2"]];
       "/EncryptMetadata", Pdf.Boolean encrypt_metadata;
       "/Length", Pdf.Integer 128;
       "/R", Pdf.Integer 4;
       "/O", Pdf.String owner;
       "/U", Pdf.String user;
       "/P", Pdf.Integer (i32toi p);
       "/StrF", Pdf.Name "/StdCF";
       "/StmF", Pdf.Name "/StdCF"]
  in
    match 
      process_cryption
        (not encrypt_metadata) true pdf Pdfcryptprimitives.AESV2 user_pw 4 user owner p id 128 None
    with
    | Some pdf ->
        let crypt_dict_num = Pdf.addobj pdf crypt_dict in
          {pdf with
            Pdf.trailerdict =
              Pdf.add_dict_entry pdf.Pdf.trailerdict "/Encrypt" (Pdf.Indirect crypt_dict_num)}
    | None -> raise (Pdf.PDFError "Encryption AES failed")

let encrypt_pdf_AES encrypt_metadata user_pw owner_pw banlist pdf =
  let user_pw = pdfdoc_of_password_exn user_pw
  and owner_pw = pdfdoc_of_password_exn owner_pw in
  let p = p_of_banlist banlist
  in let owner = mk_owner 4 owner_pw user_pw 128
  in let id, pdf = get_or_add_id pdf in
    let user = mk_user (not encrypt_metadata) user_pw owner p id 4 128 in
      encrypt_pdf_AES_inner owner user p user_pw id encrypt_metadata pdf

let encrypt_pdf_AES256_inner iso encrypt_metadata owner user p perms oe ue id key pdf =
  if !crypt_debug then Pdfe.log (Printf.sprintf "encrypt_pdf_AES256_inner, ISO = %b\n" iso);
  let crypt_dict =
    Pdf.Dictionary
      ["/Filter", Pdf.Name "/Standard";
       "/V", Pdf.Integer 5;
       "/CF",
          Pdf.Dictionary
            ["/StdCF",
              Pdf.Dictionary
                ["/Length", Pdf.Integer 32;
                 "/AuthEvent", Pdf.Name "/DocOpen";
                 "/CFM", Pdf.Name "/AESV3"]];
       "/EncryptMetadata", Pdf.Boolean encrypt_metadata;
       "/Length", Pdf.Integer 256;
       "/R", Pdf.Integer (if iso then 6 else 5);
       "/O", Pdf.String owner;
       "/U", Pdf.String user;
       "/P", Pdf.Integer (i32toi p);
       "/StrF", Pdf.Name "/StdCF";
       "/StmF", Pdf.Name "/StdCF";
       "/Perms", Pdf.String perms;
       "/OE", Pdf.String oe;
       "/UE", Pdf.String ue]
  in
    match
      process_cryption
        (not encrypt_metadata) true pdf (Pdfcryptprimitives.AESV3 iso) "" (if iso then 6 else 5) user owner p id 256 (Some key)
    with
    | Some pdf ->
        let crypt_dict_num = Pdf.addobj pdf crypt_dict in
          {pdf with
            Pdf.trailerdict =
              Pdf.add_dict_entry pdf.Pdf.trailerdict "/Encrypt" (Pdf.Indirect crypt_dict_num)}
    | None -> raise (Pdf.PDFError "256 bit Encryption AES failed")

(* Algorithm 3.10 *)
let perms_of_p ?digest iso encrypt_metadata p utf8pw o oe u =
  let extendedp = lor64 0xFFFFFFFF00000000L (i64ofi32 p) in
    let b = Array.make 16 0 in
      for n = 0 to 7 do
        b.(n) <- i64toi (land64 0x00000000000000FFL (lsr64 (land64 (lsl64 0xFFL (n * 8)) extendedp) (n * 8)))
      done;
      b.(8) <- int_of_char (if encrypt_metadata then 'T' else 'F');
      b.(9) <- int_of_char 'a';
      b.(10) <- int_of_char 'd';
      b.(11) <- int_of_char 'b';
      for n = 12 to 15 do b.(n) <- 0 done;
      let key =
        (int_array_of_string (string_of_bytes (file_encryption_key_aesv3 ?digest iso utf8pw o oe u)))
      in
        Pdfcryptprimitives.aes_encrypt_data_ecb 8 key (bytes_of_string (string_of_int_array b))

(* Algorithm 3.8. Returns u, ue. *)
let make_ue iso file_encryption_key user_pw user_validation_salt user_key_salt =
  let hash =
    if iso then shamix user_pw None else Pdfcryptprimitives.sha256_string
  in
  let u =
    String.concat
      ""
      [(hash (String.concat "" [user_pw; user_validation_salt])); user_validation_salt; user_key_salt]
  in
    let ue = 
      Pdfcryptprimitives.aes_encrypt_data ~firstblock:(int_array_of_string zero_iv) 8
        (int_array_of_string (hash (String.concat "" [user_pw; user_key_salt])))
        file_encryption_key
    in
      u, String.sub (string_of_bytes ue) 16 32

(* Algorithm 3.9 *)
let make_oe iso file_encryption_key owner_pw owner_validation_salt owner_key_salt u =
  let hash =
    if iso then shamix owner_pw (Some u) else Pdfcryptprimitives.sha256_string
  in
    let o =
      String.concat
       ""
       [(hash (String.concat "" [owner_pw; owner_validation_salt; u])); owner_validation_salt; owner_key_salt]
    in
      let digest =
        int_array_of_string (hash (String.concat "" [owner_pw; owner_key_salt; u]))
      in
        let oe = Pdfcryptprimitives.aes_encrypt_data ~firstblock:(int_array_of_string zero_iv) 8 digest file_encryption_key in
          o, String.sub (string_of_bytes oe) 16 32, digest

let mksalt () =
  Pdfcryptprimitives.random_bytes 8

let mkfilekey () =
  Pdfcryptprimitives.random_bytes 32

let encrypt_pdf_AES256_call iso encrypt_metadata user_pw owner_pw banlist pdf =
  let user_pw = make_utf8 user_pw
  and owner_pw = make_utf8 owner_pw
  and user_validation_salt = mksalt ()
  and user_key_salt = mksalt ()
  and owner_validation_salt = mksalt ()
  and owner_key_salt = mksalt ()
  and file_encryption_key = bytes_of_string (mkfilekey ())
  and p = p_of_banlist banlist in
  let u, ue =
    make_ue
      iso file_encryption_key user_pw user_validation_salt user_key_salt
  in
    let o, oe, digest =
      make_oe
        iso file_encryption_key owner_pw
        owner_validation_salt owner_key_salt u
    in
      let id, pdf = get_or_add_id pdf in
        let perms =
          perms_of_p ~digest:digest iso encrypt_metadata p owner_pw o oe u
        in
          encrypt_pdf_AES256_inner
            iso encrypt_metadata o u p (string_of_bytes perms) oe ue id
            (string_of_bytes file_encryption_key) pdf

let encrypt_pdf_AES256 =
  encrypt_pdf_AES256_call false

let encrypt_pdf_AES256ISO =
  encrypt_pdf_AES256_call true

(* Is a file encrypted? *)
let is_encrypted pdf =
  some (Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict)

(* recrypt_pdf pdf password re-encrypts a PDF document which was decrypted with
the user or owner password given using that same user password *)
let recrypt_pdf_user pdf pw =
  let (crypt_type, u, o, p, id, ue, oe), encrypt_metadata, perms =
    match pdf.Pdf.saved_encryption with
      None -> raise (Pdf.PDFError "recrypt_pdf: no saved encryption")
    | Some x -> (x.Pdf.from_get_encryption_values, x.Pdf.encrypt_metadata, x.Pdf.perms)
  in
    match crypt_type with
    | Pdfcryptprimitives.AESV3 iso ->
        let oe =
          match oe with
            Some oe -> oe
          | None -> raise (Pdf.PDFError "recrypt_pdf: bad /oe")
        and ue =
          match ue with
            Some ue -> ue
          | None -> raise (Pdf.PDFError "recrypt_pdf: bad /ue")
        in
          let key =
            if authenticate_user_password_aesv3 iso (make_utf8 pw) u
              then file_encryption_key_aesv3_user iso (make_utf8 pw) u ue
              else raise (Pdf.PDFError "recrypt_pdf: failed AESV3 fek.")
          in
            encrypt_pdf_AES256_inner
              iso encrypt_metadata o u p perms oe ue id
              (string_of_bytes key) pdf
    | _ ->
      let pw = pdfdoc_of_password_exn pw in
      match crypt_type with
      | Pdfcryptprimitives.AESV2 ->
          encrypt_pdf_AES_inner o u p pw id encrypt_metadata pdf
      | Pdfcryptprimitives.ARC4 (k, 3) when k >= 40 && k < 128 && k mod 8 = 0 ->
          encrypt_pdf_rc4_r3_inner k o u p pw id pdf
      | Pdfcryptprimitives.ARC4 (40, _) ->
          encrypt_pdf_40bit_inner o u p pw id pdf
      | Pdfcryptprimitives.ARC4 (128, 4) ->
          encrypt_pdf_128bit_inner_r4 o u p pw id pdf encrypt_metadata
      | Pdfcryptprimitives.ARC4 (128, _) ->
          encrypt_pdf_128bit_inner o u p pw id pdf
      | _ -> raise (Pdf.PDFError "recrypt_pdf: bad encryption")

(* recrypt_pdf_owner  password re-encrypts a PDF document which was decrypted with
the user or owner password given using that same owner password *)
let recrypt_pdf_owner pdf owner_pw =
  let (crypt_type, u, o, p, id, ue, oe), encrypt_metadata, perms =
    match pdf.Pdf.saved_encryption with
      None ->
        raise (Pdf.PDFError "recrypt_pdf: no saved encryption")
    | Some x ->
        (x.Pdf.from_get_encryption_values, x.Pdf.encrypt_metadata, x.Pdf.perms)
  in
    let key, pw =
      match
        key_or_user_password_from_owner
          ~encryption_values:(crypt_type, u, o, p, id, oe) owner_pw pdf
      with
        None -> raise (Pdf.PDFError "Recrypt with owner password failed.")
      | Some (key, pw) -> (key, pw) 
    in
      match crypt_type with
      | Pdfcryptprimitives.AESV3 iso ->
          let oe =
            match oe with
              Some oe -> oe
            | None -> raise (Pdf.PDFError "recrypt_pdf: bad /oe")
          and ue =
            match ue with
              Some ue -> ue
            | None -> raise (Pdf.PDFError "recrypt_pdf: bad /ue")
          in
            encrypt_pdf_AES256_inner
              iso encrypt_metadata o u p perms oe ue id key pdf
      | Pdfcryptprimitives.AESV2 ->
          encrypt_pdf_AES_inner o u p pw id encrypt_metadata pdf
      | Pdfcryptprimitives.ARC4 (k, 3) when k >= 40 && k < 128 && k mod 8 = 0 ->
          encrypt_pdf_rc4_r3_inner k o u p pw id pdf
      | Pdfcryptprimitives.ARC4 (40, _) ->
          encrypt_pdf_40bit_inner o u p pw id pdf
      | Pdfcryptprimitives.ARC4 (128, 4) ->
          encrypt_pdf_128bit_inner_r4 o u p pw id pdf encrypt_metadata
      | Pdfcryptprimitives.ARC4 (128, _) ->
          encrypt_pdf_128bit_inner o u p pw id pdf
      | _ -> raise (Pdf.PDFError "recrypt_pdf_owner: bad encryption")

let recrypt_pdf ?(renumber=true) pdf pw =
  (* Report this here, since the handler below would misreport it as a bad
  password. *)
  if pdf.Pdf.saved_encryption = None then
    raise (Pdf.PDFError "recrypt_pdf: no saved encryption");
  let pdf =
    if renumber then Pdf.renumber (Pdf.changes pdf) pdf else pdf
  in
    try
      try recrypt_pdf_user pdf pw with _ -> recrypt_pdf_owner pdf pw
    with
      _ -> raise (Pdf.PDFError "recrypt_pdf failed. Wrong password?")

(* Encrypt a single object, as object [objnum], generation 0, of a document
which is already encrypted. The key is found from the document's /Encrypt
dictionary and /ID, and the user or owner password. *)
let encrypt_object pw pdf objnum obj =
  let encrypt_dict =
    match Pdf.lookup_direct pdf "/Encrypt" pdf.Pdf.trailerdict with
    | Some d -> d
    | None -> raise (Pdf.PDFError "encrypt_object: document not encrypted")
  in
  let crypt_type, u, o, p, id, ue, oe = get_encryption_values pdf in
  let r, keylength =
    match crypt_type with
    | Pdfcryptprimitives.AESV2 -> 4, 128
    | Pdfcryptprimitives.AESV3 iso -> (if iso then 6 else 5), 256
    | Pdfcryptprimitives.ARC4 (k, r) -> r, k
  in
  let no_encrypt_metadata =
    match Pdf.lookup_direct pdf "/EncryptMetadata" encrypt_dict with
    | Some (Pdf.Boolean false) -> true
    | _ -> false
  in
  let bad () = raise (Pdf.PDFError "encrypt_object: bad password") in
  let key, file_encryption_key =
    if r = 5 || r = 6 then
      let iso = r = 6 in
      let fek =
        if authenticate_user_password_aesv3 iso (make_utf8 pw) u then
          match ue with
          | Some ue -> string_of_bytes (file_encryption_key_aesv3_user iso (make_utf8 pw) u ue)
          | None -> raise (Pdf.PDFError "encrypt_object: no /UE")
        else
          match key_or_user_password_from_owner pw pdf with
          | Some (k, _) -> k
          | None -> bad ()
      in
        int_array_of_string fek, Some fek
    else
      let user_pw =
        match pdfdoc_of_password pw with
        | Some pw' when authenticate_user no_encrypt_metadata pw' r u o p id keylength -> pw'
        | _ ->
          match key_or_user_password_from_owner pw pdf with
          | Some (_, upw) when authenticate_user no_encrypt_metadata upw r u o p id keylength -> upw
          | _ -> bad ()
      in
        find_key no_encrypt_metadata user_pw r o p id keylength, None
  in
    decrypt
      crypt_type pdf no_encrypt_metadata true objnum 0 key keylength r
      file_encryption_key obj
