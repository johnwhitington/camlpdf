(* This module declares a data type which represents an Adobe PDF document,
and defines various simple operations on it. *)
open Pdfutil
open Pdfio

(* Predicate on characters delimiting entities. *)
let is_delimiter = function
  | '(' | ')' | '<' | '>' | '[' | ']' | '{' | '}' | '%' | '/' -> true
  | _ -> false

(* Streams of binary data, byte-addressable, can either be in memory (Got) or
still in an input channel (ToGet). It may have been decrypted or encrypted, but
the actual calculations deferred: this is indicated by the crypt record
element. *)

type saved_encryption =
  {from_get_encryption_values :
     Pdfcryptprimitives.encryption * string * string * int32 * string *
     string option * string option;
   encrypt_metadata : bool;
   perms : string}

type deferred_encryption =
  {crypt_type : Pdfcryptprimitives.encryption;
   file_encryption_key : string option;
   obj : int;
   gen : int;
   key : int array;
   keylength : int;
   r : int}

(*let print_deferred_encryption e =
  begin match e.crypt_type with
  | Pdfcryptprimitives.ARC4 (a, b) -> Printf.printf "crypt_type = ARC4 (%i, %i)\n" a b
  | Pdfcryptprimitives.AESV2 -> Printf.printf "crypt_type = AESV2\n"
  | Pdfcryptprimitives.AESV3 x -> Printf.printf "crypt_type = AESV3 %b\n" x
  end;
  begin match e.file_encryption_key with
  | None -> Printf.printf "file_encryption_key: None\n"
  | Some _ -> Printf.printf "file_encryption_key: Some\n"
  end;
  Printf.printf "key = ";
  Array.iter (fun x -> Printf.printf "%C" (char_of_int x)) e.key;
  Printf.printf "\n";
  Printf.printf "obj = %i, gen = %i\n" e.obj e.gen;
  Printf.printf "keylength = %i\n" e.keylength;
  Printf.printf "r = %i\n" e.r*)

type toget_crypt =
  | NoChange
  | ToDecrypt of deferred_encryption

type toget =
  {input : input;
   position : int;
   length : int;
   crypt : toget_crypt}

let toget ?(crypt = NoChange) input position length =
  {input = input; position = position; length = length; crypt = crypt}

let length_of_toget t = t.length
let crypt_of_toget t = t.crypt
let position_of_toget t = t.position
let input_of_toget t = t.input

type stream =
  | Got of bytes
  | ToGet of toget

(* Type for individual PDF objects. A Name includes the initial `/'. A
Stream consists of a reference to a pair of the stream dictionary (another
pdfobject) and a stream. Thus a pdfobject is technically mutable.  However,
at the user level, it is intended to be immutable: changes should be limited to
encoding and decoding of the stream.

Note that pdfobjects are not always amenable to polymorphic equality testing,
since the Pdio.input in the ToGet part of a stream contains functional
values. *)
type pdfobject =
  | Null
  | Boolean of bool
  | Integer of int
  | Real of float
  | String of string
  | Name of string 
  | Array of pdfobject list
  | Dictionary of (string * pdfobject) list
  | Stream of (pdfobject * stream) ref
  | Indirect of int

(* An object is either lexed, or needs to be lexed from a position in the
input.
  Parsed -
    Not from an object stream, fully parsed, not necessarily decrypted yet
  ParsedAlreadyDecrypted -
    Was from an object stream, decrypted already when object stream read
  ToParse -
    Not parsed yet. Needs to be read from an object, which may still be
    encrypted
  ToParseFromObjectStream -
    (the indexes of the objects to read from each object stream, by stream
    object number; stream object number; index in stream; reader) Not parsed
    yet. Will come from an object stream.
*)

type objectdata =
  | Parsed of pdfobject
  | ParsedAlreadyDecrypted of pdfobject
  | ToParse
  | ToParseFromObjectStream of
      (int, int list) Hashtbl.t * int * int *
      (int -> int list -> (int * objectdata) list)

type pdfobjmap_key = int

(* The object map. Object numbers are nearly always dense, from 1 to about the
number of objects, so objects live in an array indexed by object number, which
takes a word per object rather than a hash table entry, and is iterated in
order of object number. A number too large for the array, given how many
objects there are, goes in [far] instead, so that a malformed or hostile file
with a huge object number cannot make a huge array: every key in [far] is
beyond the end of [dense]. Generation numbers are nearly always zero, so only
the others are kept, in [gens]. [size] is the number of objects. *)
type pdfobjmap =
  {mutable dense : objectdata array;
   far : (int, objectdata) Hashtbl.t;
   gens : (int, int) Hashtbl.t;
   mutable size : int}

(* Marks an empty slot in [dense]. Compared physically, and never returned. *)
let absent = ToParseFromObjectStream (Hashtbl.create 1, -1, -1, fun _ _ -> [])

let pdfobjmap_empty () =
  {dense = [||]; far = Hashtbl.create 16; gens = Hashtbl.create 16; size = 0}

let pdfobjmap_length map = map.size

(* How far [dense] may grow: well beyond the number of objects, but not without
limit. The limit follows the number of objects, so that a small document with
high object numbers (such as one page split from a large file, whose new
objects are numbered above all of the original's) keeps them in [far] rather
than in a mostly empty array. *)
let dense_limit map = 1024 + 8 * map.size

let in_dense map n = n >= 0 && n < Array.length map.dense

let pdfobjmap_find_opt key map =
  if in_dense map key then
    let d = map.dense.(key) in if d == absent then None else Some d
  else
    Hashtbl.find_opt map.far key

let pdfobjmap_find key map =
  match pdfobjmap_find_opt key map with Some d -> d | None -> raise Not_found

let pdfobjmap_mem key map =
  match pdfobjmap_find_opt key map with Some _ -> true | None -> false

(* The generation number of an object in the map. *)
let pdfobjmap_gen key map =
  match Hashtbl.find_opt map.gens key with Some g -> g | None -> 0

(* Grow [dense] to hold [key], moving into it any entries from [far] which now
fit. *)
let grow_dense map key =
  let len = Array.length map.dense in
  let len' = max (key + 1) (min (2 * len) (dense_limit map)) in
  let dense' = Array.make len' absent in
    Array.blit map.dense 0 dense' 0 len;
    map.dense <- dense';
    if Hashtbl.length map.far > 0 then
      let moving = Hashtbl.fold (fun k v a -> if k < len' then (k, v)::a else a) map.far [] in
        iter (fun (k, v) -> Hashtbl.remove map.far k; dense'.(k) <- v) moving

(* Add an object, or replace one with the same number. *)
let pdfobjmap_add key data gen map =
  if not (pdfobjmap_mem key map) then map.size <- map.size + 1;
  if key >= 0 && not (in_dense map key) && key < dense_limit map then
    grow_dense map key;
  if in_dense map key then map.dense.(key) <- data else Hashtbl.replace map.far key data;
  if gen <> 0 then Hashtbl.replace map.gens key gen
  else if Hashtbl.length map.gens > 0 then Hashtbl.remove map.gens key

(* Replace the data of an object, keeping its generation number. Raises
[Not_found] if there is no such object. *)
let pdfobjmap_set key data map =
  if in_dense map key && map.dense.(key) != absent then map.dense.(key) <- data
  else if Hashtbl.mem map.far key then Hashtbl.replace map.far key data
  else raise Not_found

let pdfobjmap_remove key map =
  if pdfobjmap_mem key map then
    begin
      map.size <- map.size - 1;
      if in_dense map key then map.dense.(key) <- absent else Hashtbl.remove map.far key;
      Hashtbl.remove map.gens key
    end

(* Iterate in order of object number. Objects added during the iteration may or
may not be visited. Those already there are, unless removed: adding or replacing
an object may move others from [far] to [dense] while we are iterating over
[far], so we must look in both. *)
let pdfobjmap_iter f map =
  let k = ref 0 in
    while !k < Array.length map.dense do
      let d = map.dense.(!k) in
        if d != absent then f !k d;
        incr k
    done;
    if Hashtbl.length map.far > 0 then
      iter
        (fun k -> match pdfobjmap_find_opt k map with Some d -> f k d | None -> ())
        (sort compare (Hashtbl.fold (fun k _ a -> k::a) map.far []))

let pdfobjmap_copy map =
  {dense = Array.copy map.dense;
   far = Hashtbl.copy map.far;
   gens = Hashtbl.copy map.gens;
   size = map.size}

type event = Altered | Deleted

(* We hold the maximum object number in use, maxobjnum to allow easy
production of new keys for the map. *)
type pdfobjects =
  {mutable maxobjnum : int;
   mutable parse : (pdfobjmap_key -> pdfobject) option;
   mutable pdfobjects : pdfobjmap;
   mutable object_stream_ids : (int, int) Hashtbl.t;
   mutable log : (int * event) list;
   mutable read_through : read_through option}

(* A read-through copy holds only the objects it has added or changed. Looking
up any other object finds it in [from], unless the copy has deleted it
([deleted]) or it is hidden ([hidden]), in which case it is null, just as if it
had been deleted from a full copy. See [read_through_copy] and [detach]. *)
and read_through =
  {from : t;
   deleted : (int, unit) Hashtbl.t;
   mutable hidden : int -> bool}

(* PDF Document. The major and minor version numbers, the root object number,
the list of objects and the trailer dictionary.

This represents the contents of a PDF file's user objects (object streams and
other mechanisms involved only in reading and writing are abstracted away). *)
and t =
  {mutable major : int; 
   mutable minor : int;
   mutable root : int;
   mutable objects : pdfobjects; 
   mutable trailerdict : pdfobject;
   mutable was_linearized : bool;
   mutable saved_encryption : saved_encryption option;
   mutable first_xref : int;
   mutable revision_read : int}

(* The null PDF document. *)
let empty () =
  {major = 2;
   minor = 0;
   root = 0;
   objects =
     {maxobjnum = 0;
      parse = None;
      pdfobjects = pdfobjmap_empty ();
      object_stream_ids = null_hash ();
      log = [];
      read_through = None};
   trailerdict = Dictionary [];
   was_linearized = false;
   saved_encryption = None;
   first_xref = 0;
   revision_read = 1}

(* General exception for low-level errors. *)
exception PDFError of string

(* Functions which work on every object in a document can see only the objects
a read-through copy holds itself, so are refused until it is detached. *)
let no_read_through name doc =
  match doc.objects.read_through with
  | Some _ -> raise (PDFError (name ^ ": not possible on a read-through copy (detach it first)"))
  | None -> ()

let input_pdferror i s =
  Printf.sprintf
    "%s whilst reading file %s at position %i\n"
    s i.Pdfio.source (i.Pdfio.pos_in ())

(* Predicate on those characters considered whitespace in PDF files. *)
let is_whitespace = function
  | '\000' | '\009' | '\010' | '\012' | ' ' | '\013' -> true
  | _ -> false

let is_not_whitespace = function
  | '\000' | '\009' | '\010' | '\012' | ' ' | '\013' -> false
  | _ -> true

let process_deferred_cryption toget_crypt data =
  match toget_crypt with
    NoChange -> data
  | ToDecrypt saved ->
      (*Printf.printf "Forcing...\n";
      print_deferred_encryption saved;*)
      Pdfcryptprimitives.decrypt_stream_data
        saved.crypt_type
        false
        saved.file_encryption_key
        saved.obj
        saved.gen
        saved.key
        saved.keylength
        saved.r
        data

let remove_string_compare (k' : string) l =
  let rec remove_inner r (k' : string) = function
    | [] -> r
    | (k, _)::t when k = k' -> List.rev_append r t
    | h::t -> remove_inner (h::r) k' t
  in
    remove_inner [] k' l

(* Remove a dictionary entry. Also works for streams. *)
let rec remove_dict_entry dict key =
  match dict with
  | Dictionary d -> Dictionary (remove_string_compare key d)
  | Stream ({contents = (dict', stream)} as s) ->
      s := (remove_dict_entry dict' key, stream);
      Stream s
  | _ -> raise (PDFError "remove_dict_entry: not a dictionary")

(* Replace dict entry, raising Not_found if it's not there. Also works
for streams. *)
let rec replace_dict_entry dict key value =
  match dict with
  | Null -> Dictionary (replace key value [])
  | Dictionary d -> Dictionary (replace key value d)
  | Stream ({contents = (dict', stream)} as s) ->
      s := (replace_dict_entry dict' key value, stream);
      Stream s
  | _ -> raise (PDFError "replace_dict_entry: not a dictionary.")

(* Add a dict entry, replacing if there. Also works for streams. *)
let rec add_dict_entry dict key value =
  match dict with
  | Null -> Dictionary (add key value [])
  | Dictionary d -> Dictionary (add key value d)
  | Stream ({contents = (dict', stream)} as s) ->
      s := (add_dict_entry dict' key value, stream);
      Stream s
  | _ -> raise (PDFError "add_dict_entry: not a dictionary.")

(* Get a stream from disk if it hasn't already been got. *)
let getstream = function
  | Stream ({contents = (d, ToGet {input = i; position = o; length = l; crypt = crypt})} as stream) ->
      if l = 0 then stream := (d, Got (mkbytes 0)) else
        begin try
          let data =
            process_deferred_cryption crypt (Pdfio.bytes_of_input i o l)
          in
            (* Correct the length *)
            let d' =
              match d with
                Dictionary _ -> replace_dict_entry d "/Length" (Integer (bytes_size data))
              | _ -> d (* May be null in Pdfwrite.WStream *)
            in
              stream := (d', Got data)
        with
          e ->
            raise
              (PDFError
                ("Pdf.getstream: can't read stream" ^ Printexc.to_string e))
        end
  | Stream {contents = (_, Got _)} -> ()
  | _ -> raise (PDFError "Pdf.getstream: not a stream")

(* Decrypting many streams in parallel. Reading from the input must be done on
the calling domain, but decryption touches nothing but its arguments, so may be
shared among domains. *)
let is_fatal = function Out_of_memory | Stack_overflow | Sys.Break -> true | _ -> false

let getstream_copies streams =
  let raw =
    Array.map
      (function
       | Stream {contents = (d, ToGet {input = i; position = o; length = l; crypt = ToDecrypt _ as crypt})}
         when l > 0 ->
           begin match Pdfio.bytes_of_input i o l with
           | data -> Some (d, crypt, data)
           | exception e when not (is_fatal e) -> None
           end
       | _ -> None)
      streams
  in
  let decrypted =
    let total = Array.fold_left (fun t -> function Some (_, _, data) -> t + bytes_size data | None -> t) 0 raw in
      parallel_map
        ~domains:(if total < 256 * 1024 then 1 else !max_domains)
        (function Some (_, crypt, data) -> Some (process_deferred_cryption crypt data) | None -> None)
        raw
  in
    Array.mapi
      (fun k original ->
         match raw.(k), decrypted.(k) with
         | Some (d, _, _), Ok (Some data) ->
             (* As getstream: correct the length *)
             let d' =
               match d with
                 Dictionary _ -> replace_dict_entry d "/Length" (Integer (bytes_size data))
               | _ -> d
             in
               Stream (ref (d', Got data))
         | _, Error e when is_fatal e -> raise e
         | _ -> original)
      streams

let getstreams streams =
  let streams = Array.of_list streams in
  let copies = getstream_copies streams in
    Array.iteri
      (fun k copy ->
         match streams.(k), copy with
         | Stream r, Stream {contents = c} when copy != streams.(k) -> r := c
         | _ -> ())
      copies


let recurse_array (f : pdfobject -> pdfobject) elts =
  Array (map f elts)

(* Similarly for dictionaries. *)
let rec recurse_dict_inner preserve_order f prev = function
  | [] -> if preserve_order then rev prev else prev
  | (n, o)::t -> recurse_dict_inner preserve_order f ((n, f o)::prev) t

let recurse_dict ?(preserve_order=false) f elts =
  Dictionary (recurse_dict_inner preserve_order f [] elts)

let change_obj doc i obj =
  pdfobjmap_set i (Parsed obj) doc.objects.pdfobjects

(* Parse an object [n] in document [pdf], updating the object in the document so
it is ready-parsed should it be required again. *)
let parse_lazy pdf n =
  match pdf.objects.parse with
  | None -> assert false
  | Some f ->
      let obj = f n in
        change_obj pdf n obj;
        obj

(* Remove an object. *)
let removeobj doc o =
  pdfobjmap_remove o doc.objects.pdfobjects;
  doc.objects.log <- (o, Deleted)::doc.objects.log;
  (* In a read-through copy, the object must not then be found in the original. *)
  match doc.objects.read_through with
  | Some rt -> Hashtbl.replace rt.deleted o ()
  | None -> ()

(* Look up an object. On an error return Null *)
let rec lookup_obj doc i =
  try
    match pdfobjmap_find i doc.objects.pdfobjects with
    | Parsed obj | ParsedAlreadyDecrypted obj -> obj
    | ToParse -> parse_lazy doc i
    | ToParseFromObjectStream (themap, streamobjnum, _, objstreamparser) ->
         parse_delayed_object_stream themap i streamobjnum doc objstreamparser
  with
    Not_found ->
      match doc.objects.read_through with
      | Some rt when not (Hashtbl.mem rt.deleted i || rt.hidden i) -> lookup_obj rt.from i
      | _ -> Null

(* When we encounter a ToParseFromObjectStream, we:
a) Find all the ToParseFromObjectStream objects in the PDF with the same stream
object number
b) Read the object stream in the usual way
c) Replace each object in the PDF with the parsed one, marked as already
decrypted.
d) Delete the object stream, since it is no longer required.
e) Return the new object. *)
and parse_delayed_object_stream themap objnum streamobjnum pdf objstreamparser =
  (* [themap] gives the indexes of the objects in each object stream, by the
  stream's object number. Once, it was by the number of each object, and is
  looked up so if needed. *)
  let indexes =
    match Hashtbl.find_opt themap streamobjnum with
    | Some indexes -> indexes
    | None -> Hashtbl.find themap objnum
  in
    let objectsfromstream = objstreamparser streamobjnum indexes in
      iter
        (function (objnum, newobject) ->
           (* Only an object not yet read is filled in: one replaced or removed
           since the document was read must stay so. Objects in object streams
           have generation number zero. *)
           match pdfobjmap_find_opt objnum pdf.objects.pdfobjects with
           | Some (ToParseFromObjectStream _) ->
               pdfobjmap_add objnum newobject 0 pdf.objects.pdfobjects
           | _ -> ())
        objectsfromstream;
      (* Not removeobj: this is housekeeping, not a change to the document, so
      it must not be logged. An incremental update which freed the object
      stream's number would lose any unchanged objects still in it. *)
      pdfobjmap_remove streamobjnum pdf.objects.pdfobjects;
      (* In the event that the object number we're looking for wasn't actually
      in the object stream due to a malformed file, we would enter an infinite
      loop parse_delayed_object_stream -> lookup_obj ->
      parse_delayed_object_stream etc. Check object was actually returned to
      avoid that. *)
      if mem objnum (map fst objectsfromstream)
        then lookup_obj pdf objnum
        else Null

(* Parse all object streams in a document *)
(* Only the unresolved objects are collected: lookup_obj on a parsed object is a
no-op. Keys are gathered first, because resolution alters the table. They are
resolved in order of object number. *)
let resolve_all_delayed_object_streams pdf =
  no_read_through "resolve_all_delayed_object_streams" pdf;
  let r = ref [] in
    pdfobjmap_iter
      (fun k v ->
         match v with
         | Parsed _ | ParsedAlreadyDecrypted _ -> ()
         | _ -> r := k::!r)
      pdf.objects.pdfobjects;
    iter (fun n -> ignore (lookup_obj pdf n)) (rev !r)

(* Return a float from a PDF number. *)
let rec getnum pdf = function
  | Real a -> a
  | Integer a -> float a
  | Indirect i -> getnum pdf (lookup_obj pdf i)
  | _ -> raise (PDFError "Pdf.getnum: not a number")

let getnum_opt pdf x =
  try Some (getnum pdf x) with PDFError _ -> None

(* Parse a PDF rectangle data structure. Returns min x, min y, max x, max y. *)
let parse_rectangle pdf = function
  | Array [a; b; c; d] ->
      begin try
        let x, y, x', y' =
          getnum pdf a, getnum pdf b, getnum pdf c, getnum pdf d
        in
          fmin x x', fmin y y', fmax x x', fmax y y'
      with
        PDFError _ -> raise (PDFError "Pdf.parse_rectangle: bad rectangle")
      end
  | _ -> raise (PDFError "Pdf.parse_rectangle: not a rectangle")

let catalog_of_pdf pdf =
  try lookup_obj pdf pdf.root with
    Not_found -> raise (PDFError "No catalog")

(* Given any pdf document and object, follow indirections to yield a
direct object. A hanging indirect is defined as Null. *)
let rec direct pdf = function
  | Indirect i ->
      begin try
        match pdfobjmap_find i pdf.objects.pdfobjects with
        | Parsed pdfobject | ParsedAlreadyDecrypted pdfobject ->
            direct pdf pdfobject
        | ToParse -> parse_lazy pdf i
        | ToParseFromObjectStream (themap, streamobjnum, _, objstreamparser) ->
             parse_delayed_object_stream
               themap i streamobjnum pdf objstreamparser
      with
        Not_found ->
          (* As lookup_obj, for a read-through copy. *)
          match pdf.objects.read_through with
          | Some rt when not (Hashtbl.mem rt.deleted i || rt.hidden i) -> direct rt.from (Indirect i)
          | _ -> Null
      end
  | obj -> obj

(* Iterate over a stream. *)
let iter_stream f pdf =
  no_read_through "iter_stream" pdf;
  let iter_stream_inner f i = function
    | ParsedAlreadyDecrypted (Stream _ as stream)
    | Parsed (Stream _ as stream) -> f stream
    | ToParse ->
        (* parse_lazy stores the parsed object in the map. *)
        begin match parse_lazy pdf i with Stream _ as stream -> f stream | _ -> () end
    | ToParseFromObjectStream _ ->
        (* Can't be any streams in here.. *)
        ()
    | _ -> ()
  in
    pdfobjmap_iter (iter_stream_inner f) pdf.objects.pdfobjects

(* Lookup a key in a dictionary, following indirect references,  returning
None on any failure. This works on both plain dictionaries and streams. *)
let rec lookup_string_compare (k' : string) = function
  | [] -> None
  | (k, v)::t -> if k = k' then Some v else lookup_string_compare k' t

let lookup_direct pdf key dict =
  match direct pdf dict with
  | Dictionary d | Stream {contents = (Dictionary d, _)} ->
      begin match lookup_string_compare key d with
      | None | Some Null -> None
      | Some o ->
          (* An entry whose value is null, including by an indirect reference
             to a null or nonexistent object, is as if absent. *)
          match direct pdf o with Null -> None | o' -> Some o'
      end
  | _ -> None

let lookup_immediate key dict =
  match dict with
  | Dictionary d | Stream {contents = (Dictionary d, _)} -> lookup_string_compare key d
  | _ -> None

let lookup_direct_or_array pdf name obj =
  match explode name with
  | '/'::'['::num ->
      let digits, _ = cleavewhile isdigit num in
        begin match obj with
        | Array a -> Some (direct pdf (List.nth a (int_of_string (implode digits))))
        | _ -> None
        end
  | _ -> lookup_direct pdf name obj

(* Follow a nested chain of dictionary entries. *)
let rec lookup_chain pdf obj = function
  | [] -> Some obj
  | [n] -> lookup_direct_or_array pdf n obj
  | n::ns ->
      match lookup_direct_or_array pdf n obj with
      | Some obj' -> lookup_chain pdf obj' ns
      | None -> None

let indirect_number pdf key dict =
  match direct pdf dict with
  | Dictionary d | Stream {contents = (Dictionary d, _)} ->
      begin match lookup_string_compare key d with
      | Some (Indirect i) ->
          (* If the indirect points to an indirect, this will still be unique,
          but isn't the "actual" object number *)
          Some i
      | _ -> None
      end
  | _ -> None

(* Add an object, given an object number. *)
let addobj_given_num doc (num, obj) =
  (*Pdfe.log (Printf.sprintf "addobj_given_num, num = %i\n" num);*)
  doc.objects.maxobjnum <-
    max doc.objects.maxobjnum num;
  pdfobjmap_add num (Parsed obj) 0 doc.objects.pdfobjects;
  doc.objects.log <- (num, Altered)::doc.objects.log

(* Follow a chain from the root, finding a dictionary entry to replace (or add).
   Keep the same direct / indirect structure as is already present - any
   terminal chain of previously-absent dictionaries will be created in direct
   form. *)

(* Find the final indirect object in the chain, returning its number and the
   remaining (fully-direct) chain *)
let rec find_final_indirect remaining_chain pdf obj objnum = function
  | [] -> (objnum, rev remaining_chain)
  | k::ks ->
      match explode k with
      | '/'::'['::num ->
          let digits, _ = cleavewhile isdigit num in
            begin match obj with
            | Array a ->
                begin match List.nth a (int_of_string (implode digits)) with
                | Indirect i -> find_final_indirect [] pdf (lookup_obj pdf i) i ks
                | newobj -> find_final_indirect (k::remaining_chain) pdf newobj objnum ks
                end
            | _ -> assert false (* chain pre-checked by lookup_chain *)
            end
      | _ ->
         match indirect_number pdf k obj with
         | Some i -> find_final_indirect [] pdf (lookup_obj pdf i) i ks
         | None ->
             match lookup_immediate k obj with
             | Some obj -> find_final_indirect (k::remaining_chain) pdf obj objnum ks
             | None -> assert false (* chain pre-checked by lookup_chain *)

(* The object number is now chosen. We follow what remains of the chain and insert
the new key-value pair. *)
let rec replace_chain_all_direct finalobj chain (k, v) =
  match finalobj with
  | Dictionary dd as d | Stream ({contents = (Dictionary dd as d, _)}) ->
      begin match chain with
      | [] -> add_dict_entry d k v
      | c::cs -> add_dict_entry d c (replace_chain_all_direct (unopt (lookup c dd)) cs (k, v))
      end
  | Array a ->
      begin match chain with
      | [] ->
          (* Put the value in the array at the position indictated by the 'key' *)
          begin match explode k with
          | '/'::'['::num ->
              let digits, _ = cleavewhile isdigit num in
              let n = int_of_string (implode digits) in
                Array (List.mapi (fun n' e -> if n' = n then v else e) a)
          | _ -> 
          raise (PDFError "replace_chain_all_direct: nothing to put in array")
          end
      | c::cs ->
          match explode c with
          | '/'::'['::num ->
              let digits, _ = cleavewhile isdigit num in
              let n = int_of_string (implode digits) in
                Array (List.mapi (fun n' e -> if n' = n then (replace_chain_all_direct e cs (k, v)) else e) a)
          | _ -> raise (PDFError "replace_chain_all_direct: bad array chain")
      end
  | _ -> raise (PDFError "replace_chain_all_direct: bad chain")

let replace_chain_exists pdf chain (k, v) =
  match lookup_chain pdf pdf.trailerdict chain with
  | None -> raise (PDFError "chain must already exist")
  | Some _ ->
      match chain with
      | [] -> raise (PDFError "no chain")
      | chain ->
          let finalobjnum, remaining_chain = find_final_indirect [] pdf pdf.trailerdict 0 chain in
            let newobj =
              replace_chain_all_direct (if finalobjnum = 0 then pdf.trailerdict else lookup_obj pdf finalobjnum) remaining_chain (k, v)
            in
              if finalobjnum = 0 then pdf.trailerdict <- newobj else addobj_given_num pdf (finalobjnum, newobj)

let replace_chain pdf chain obj =
  let rec find_max_existing to_fake chain =
    if chain = [] then (chain, to_fake) else
      match lookup_chain pdf pdf.trailerdict chain with
      | None -> find_max_existing (hd (rev chain)::to_fake) (rev (tl (rev chain)))
      | _ -> (chain, to_fake)
  in
  let rec wrap_obj obj = function
  | [] -> obj
  | h::t -> Dictionary [(h, wrap_obj obj t)]
  in
    let chain, to_fake = find_max_existing [] chain in
      let chain, key, obj =
        match to_fake with
        | [] -> (rev (tl (rev chain)), hd (rev chain), obj)
        | h::t -> (chain, h, wrap_obj obj t)
      in
        if chain = [] then
          pdf.trailerdict <- add_dict_entry pdf.trailerdict key obj
        else
          replace_chain_exists pdf chain (key, obj)

(* FIXME When the final item in the chain is indirect, shouldn't it be kept indirect and the object just replaced? In case there are other references to it? Check. *)
(* FIXME Expose a local version of this which can start at any object not just the trailer dictionary. *)

(* Remove a dictionary entry given its chain. Returns true if removed.
   Our example for now /Root/Names/JavaScript. Aim is to remove the dict entry with key "/JavaScript" from /Names.
   In the future, extend to deleting things other than dictionary entries. *)
let rec remove_chain_all_direct chain obj =
  match chain with
  | [] -> obj
  | [k] ->
      begin match obj with
      | Dictionary _ as d ->
          remove_dict_entry d k
      | Stream ({contents = (Dictionary _ as d, s)} as r) ->
          r := (remove_dict_entry d k, s); obj
      | _ -> assert false
      end
  | k::ks ->
      begin match obj with
      | Dictionary dd as d ->
          add_dict_entry d k (remove_chain_all_direct ks (unopt (lookup k dd)))
      | Stream ({contents = (Dictionary dd as d, s)} as r) ->
          r := (add_dict_entry d k (remove_chain_all_direct ks (unopt (lookup k dd))), s);
          obj
      | _ -> assert false
      end

let remove_chain pdf chain =
  (*flprint  "remove_chain\n";*)
  match lookup_chain pdf pdf.trailerdict chain with
  | None -> false
  | Some _ ->
      match chain with
      | [] | [_] -> raise (PDFError "no chain or chain too short")
      | chain ->
          let finalobjnum, remaining_chain = find_final_indirect [] pdf pdf.trailerdict 0 (all_but_last chain) in
          let remaining_chain = remaining_chain @ [last chain] in
          let newobj =
            if finalobjnum = 0 then
              remove_chain_all_direct remaining_chain pdf.trailerdict
            else
              remove_chain_all_direct remaining_chain (lookup_obj pdf finalobjnum)
          in
            (if finalobjnum = 0 then pdf.trailerdict <- newobj else addobj_given_num pdf (finalobjnum, newobj));
            true

(* Look up under a key and its alternate. Return the value associated
with the key that worked, or [None] if neither did. *)
let lookup_direct_orelse pdf k k' d =
  match lookup_direct pdf k d with
  | None -> lookup_direct pdf k' d
  | result -> result

(* Look something up in a dictionary, failing with given exception if not
found. We make direct both the dictionary and the result of the lookup. This
also allows us to look things up in a stream dictionary transparently. *)
let lookup_exception (exp : exn) pdf key dict =
  let dict' =
    match direct pdf dict with
    | Dictionary d | Stream {contents = Dictionary d, _} -> d
    | _ -> raise exp
  in
    match lookup key dict' with
    | None | Some Null -> raise exp
    | Some v -> direct pdf v

(* A specialised one raising PDFError. *)
let lookup_fail text =
  lookup_exception (PDFError text)

(* The number of pages in a document, found by walking the page tree. *)
let rec find_pages_quick count pages pdf =
  match count with 10000 -> raise (PDFError "cycle in page tree") | _ -> 
  match pages with Null -> 0 | _ ->
  match lookup_direct pdf "/Type" pages with
  | Some (Name "/Pages") | None ->
      begin match
        lookup_fail "No /Kids in page tree" pdf "/Kids" pages
      with
      | Array kids ->
          let kids =
            map
              (function
               | Indirect k ->
                   (try lookup_obj pdf k with
                     Not_found -> raise (PDFError "missing kid\n"))
               | Dictionary d -> Dictionary d (* malformed, but we allow *)
               | x -> raise (PDFError "malformed kid\n"))
              kids
          in
            sum (map (fun k -> find_pages_quick (count + 1) k pdf) kids)
      | _ -> raise (PDFError "Malformed /Kids in page tree node")
      end
  | Some _ -> 1

let page_count pdf =
  let document_catalog =
    try lookup_obj pdf pdf.root with
      Not_found -> raise (PDFError "/Root entry is incorrect")
  in 
    let pages =
      lookup_fail "No or malformed /Pages" pdf "/Pages" document_catalog
    in
      find_pages_quick 0 pages pdf

(* Parse a matrix. *)
let parse_matrix pdf name dict =
  match lookup_direct pdf name dict with
  | None -> Pdftransform.i_matrix
  | Some (Array [a; b; c; d; e; f]) ->
      let a = getnum pdf a in let b = getnum pdf b in let c = getnum pdf c
      in let d = getnum pdf d in let e = getnum pdf e in let f = getnum pdf f in
        {Pdftransform.a = a; Pdftransform.b = b; Pdftransform.c = c;
         Pdftransform.d = d; Pdftransform.e = e; Pdftransform.f = f}
  | _ -> raise (PDFError "Malformed matrix")

(* Make a matrix *)
let make_matrix tr =
  Array
    [Real tr.Pdftransform.a; Real tr.Pdftransform.b; Real tr.Pdftransform.c;
     Real tr.Pdftransform.d; Real tr.Pdftransform.e; Real tr.Pdftransform.f]

(* Iterate over the objects in a document, in order of increasing
object number. *)
let objiter f doc =
  resolve_all_delayed_object_streams doc;
  let f' k v =
    match v with
    | Parsed obj -> f k obj
    | ParsedAlreadyDecrypted obj -> f k obj
    | ToParse -> f k (parse_lazy doc k)
    | ToParseFromObjectStream (themap, s, _, func) ->
         f k (parse_delayed_object_stream themap k s doc func)
  in
    pdfobjmap_iter f' doc.objects.pdfobjects

let objselect p doc =
  let ns = ref [] in
    objiter (fun n obj -> if p obj then ns =| n) doc;
    !ns

(* Whether two objects are the same, for the purposes of the change log. Stream
data is compared by physical equality only: it may hold closures, which may not
be compared structurally, and data which has not been replaced has not changed. *)
let rec same_for_log a b =
  a == b ||
  match a, b with
  | Array l1, Array l2 ->
      List.length l1 = List.length l2 && List.for_all2 same_for_log l1 l2
  | Dictionary d1, Dictionary d2 ->
      List.length d1 = List.length d2 &&
      List.for_all2 (fun (k1, v1) (k2, v2) -> k1 = k2 && same_for_log v1 v2) d1 d2
  | Stream r1, Stream r2 ->
      r1 == r2 ||
        let (d1, s1), (d2, s2) = !r1, !r2 in
          same_for_log d1 d2 &&
          begin match s1, s2 with
          | Got b1, Got b2 -> b1 == b2
          | ToGet t1, ToGet t2 -> t1 == t2
          | _ -> false
          end
  | Null, Null -> true
  | Boolean x, Boolean y -> x = y
  | Integer x, Integer y -> x = y
  | Real x, Real y -> x = y
  | String x, String y -> x = y
  | Name x, Name y -> x = y
  | Indirect x, Indirect y -> x = y
  | _ -> false

(* Map [f] over every object in place. An object which [f] changes is logged as
altered, so that an incremental update includes it. *)
let objselfmap f doc =
  resolve_all_delayed_object_streams doc;
  let changed k obj obj' =
    if not (same_for_log obj obj') then
      doc.objects.log <- (k, Altered)::doc.objects.log
  in
  let map = doc.objects.pdfobjects in
  let rec f' k v =
    match v with
    | Parsed obj ->
        let obj' = f obj in
          changed k obj obj';
          pdfobjmap_set k (Parsed obj') map
    | ParsedAlreadyDecrypted obj ->
        let obj' = f obj in
          changed k obj obj';
          pdfobjmap_set k (ParsedAlreadyDecrypted obj') map
    | ToParse ->
        ignore (parse_lazy doc k); f' k (pdfobjmap_find k map)
    | ToParseFromObjectStream (themap, s, _, func) ->
        ignore (parse_delayed_object_stream themap k s doc func);
        f' k (pdfobjmap_find k map)
  in
    pdfobjmap_iter f' doc.objects.pdfobjects

(* Now the same as [objiter], since that too goes in order of object number. *)
let objiter_inorder = objiter

(* Same, but also pass generation number. *)
let objiter_gen f doc =
  let map = doc.objects.pdfobjects in
    objiter (fun k obj -> f k (pdfobjmap_gen k map) obj) doc

(* Return a list of object numbers. *)
let objnumbers pdf =
  let keys = ref [] in
    objiter (fun k _ -> keys =| k) pdf;
    rev !keys

(* Cardinality of object set. O(n). *)
let objcard pdf =
  let card = ref 0 in
    objiter (fun _ _ -> incr card) pdf;
    !card

(* Return a list of (k, v) pairs. *)
let list_of_objs doc =
  let objs = ref [] in
    objiter (fun k v -> objs =| (k, Parsed v)) doc;
    !objs


(* Add an object. We use the first number larger than the maxobjnum,
and update that. *)
let addobj doc obj =
  let num = doc.objects.maxobjnum + 1 in
    addobj_given_num doc (num, obj);
    num

(* Make a objects entry from a list of (number, (object data, generation))
pairs. Where a number appears more than once, the last one wins. *)
let objects_of_list parse l =
  let maxobj = ref 0
  in let map = pdfobjmap_empty () in
    iter
      (fun (k, (v, gen)) ->
         maxobj := max !maxobj k;
         pdfobjmap_add k v gen map)
      l;
    {parse = parse;
     pdfobjects = map;
     maxobjnum = !maxobj;
     object_stream_ids = null_hash ();
     log = [];
     read_through = None}

(* Find the page reference numbers, given the top level node of the page tree *)
let rec page_reference_numbers_inner pdf pages_node node_number =
  match lookup_direct pdf "/Type" pages_node with
    Some (Name "/Page") -> [node_number]
  | _ ->
      match lookup_direct pdf "/Kids" pages_node with
        Some (Array elts) ->
          flatten
            (option_map
              (function
               | Indirect i ->
                   Some
                     (page_reference_numbers_inner
                        pdf (direct pdf (Indirect i)) i)
               | _ -> None)
              elts)
      | _ ->
          (* Missing /Type /Page in a malformed file would end up here *)
          [node_number]

let page_reference_numbers pdf =
  let root = lookup_obj pdf pdf.root in
    let pages_node =
      match lookup_direct pdf "/Pages" root with
      | Some p -> p
      | None -> raise (PDFError "No /Pages found in /Root")
    in
      page_reference_numbers_inner pdf pages_node (-1)

(* Renumber an object given a change table (A hash table mapping old to new
numbers). *)
(* [nullify i] is true for a reference which is not in the change table but
must be replaced by [Null] because it is dangling and its number is about to be
given to another object. *)
let rec renumber_object_parsed_inner ~preserve_order ~nullify pdf changes = function
  | Indirect i ->
      begin match tryfind changes i with
      | Some x -> Indirect x
      | None ->
          (*r A dangling indirect is valid, unless renumbering would make it
              point to some other object. *)
          if nullify i then Null else Indirect i
      end
  | Array a ->
      recurse_array (renumber_object_parsed_inner ~preserve_order ~nullify pdf changes) a
  | Dictionary d ->
      recurse_dict ~preserve_order (renumber_object_parsed_inner ~preserve_order ~nullify pdf changes) d
  | Stream {contents = (p, s)} ->
      Stream {contents = renumber_object_parsed_inner ~preserve_order ~nullify pdf changes p, s}
  | pdfobject -> pdfobject

let renumber_object_parsed ~preserve_order pdf changes =
  renumber_object_parsed_inner ~preserve_order ~nullify:(fun _ -> false) pdf changes

let rec check_object_contains_renumbering ~nullify changes = function
  | Indirect i ->
      begin match tryfind changes i with | Some x -> true | None -> nullify i end
  | Array a ->
      List.exists (check_object_contains_renumbering ~nullify changes) a
  | Dictionary d ->
      List.exists (fun (_, x) -> check_object_contains_renumbering ~nullify changes x) d
  | Stream {contents = (Dictionary p, _)} ->
      List.exists (fun (_, x) -> check_object_contains_renumbering ~nullify changes x) p
  | pdfobject -> false

let renumber_object ?(preserve_order=false) ~nullify pdf changes objnum o =
  let f o =
    if check_object_contains_renumbering ~nullify changes o
      then renumber_object_parsed_inner ~preserve_order ~nullify pdf changes o
      else o
  in
    match o with
    | ToParse -> f (parse_lazy pdf objnum)
    | ToParseFromObjectStream (themap, s, _, func) ->
        f (parse_delayed_object_stream themap objnum s pdf func)
    | Parsed obj | ParsedAlreadyDecrypted obj -> f obj

(* Renumber a PDF's objects to 1...n. *)

(* Calculate the substitutions required to renumber the document. *)
let changes pdf =
  let card = objcard pdf in
    let order = ilist_fail_null 1 card
    and change_table = Hashtbl.create card in
      List.iter2 (Hashtbl.add change_table) (objnumbers pdf) order;
      change_table
      
(* Perform all renumberings given by a change table. *)
let renumber ?(preserve_order=false) change_table pdf =
  (* A reference to an object which does not exist is null. If we leave it
  alone, but renumber some other object to its number, it would point to that
  object instead. So such references become null. *)
  let targets = Hashtbl.create (Hashtbl.length change_table) in
    Hashtbl.iter (fun _ v -> Hashtbl.replace targets v ()) change_table;
  let nullify i =
    Hashtbl.mem targets i && not (pdfobjmap_mem i pdf.objects.pdfobjects)
  in
  let root' =
    match tryfind change_table pdf.root with Some x -> x | None -> pdf.root
  and trailerdict' =
    renumber_object ~preserve_order ~nullify pdf change_table 0 (Parsed pdf.trailerdict)
  and objects' =
    let nums, objs = split (list_of_objs pdf) in
      let objs' =
        map2 (renumber_object ~preserve_order ~nullify pdf change_table) nums objs
      in let nums' =
        map
          (function k ->
            match tryfind change_table k with Some x -> x | None -> k)
          nums
      in
        objects_of_list
          pdf.objects.parse
          (combine nums' (map (fun x -> Parsed x, 0) objs'))
  in
    (* Update the object_stream_ids so object streams will be
    conserved over PDF merges *)
    let newids = null_hash () in
      Hashtbl.iter
        (fun o s ->
           match tryfind change_table o with
             Some o' -> Hashtbl.add newids o' s
           | _ -> ())
        pdf.objects.object_stream_ids;
      objects'.object_stream_ids <- newids;
      {pdf with
       root = root';
       objects = objects';
       trailerdict = trailerdict'}

(* As [renumber], but changing [pdf] itself, and dropping each old object as
soon as its renumbered version is made, so that the document is not held twice
over. The result is the same as assigning the root, objects and trailer
dictionary of [renumber change_table pdf] to [pdf], except that objects for
which [defer] is true of their old number are moved to their new numbers
unchanged, for the caller to renumber as it writes them out. The result gives
what each reference in them becomes. *)
let renumber_in_place ?(preserve_order=false) ?(defer = fun _ -> false) change_table pdf =
  let targets = Hashtbl.create (Hashtbl.length change_table) in
    Hashtbl.iter (fun _ v -> Hashtbl.replace targets v ()) change_table;
  (* Parses every object, as [list_of_objs] does in [renumber]. *)
  let nums = objnumbers pdf in
  let exists = Hashtbl.create (List.length nums) in
    List.iter (fun n -> Hashtbl.replace exists n ()) nums;
  let nullify i = Hashtbl.mem targets i && not (Hashtbl.mem exists i) in
  let root' =
    match tryfind change_table pdf.root with Some x -> x | None -> pdf.root
  and trailerdict' =
    renumber_object ~preserve_order ~nullify pdf change_table 0 (Parsed pdf.trailerdict)
  in
  let old = pdf.objects.pdfobjects in
  (* Highest number first, the order of [list_of_objs], so that where two
  objects get the same number, the same one wins. *)
  let pairs =
    map
      (fun n ->
         let o' =
           match pdfobjmap_find n old with
           | (Parsed o | ParsedAlreadyDecrypted o) when defer n -> o
           | od -> renumber_object ~preserve_order ~nullify pdf change_table n od
         in
           pdfobjmap_remove n old;
           ((match tryfind change_table n with Some x -> x | None -> n), (Parsed o', 0)))
      (List.rev nums)
  in
  let objects' = objects_of_list pdf.objects.parse pairs in
  let newids = null_hash () in
    Hashtbl.iter
      (fun o s ->
         match tryfind change_table o with
           Some o' -> Hashtbl.add newids o' s
         | _ -> ())
      pdf.objects.object_stream_ids;
    objects'.object_stream_ids <- newids;
    pdf.root <- root';
    pdf.objects <- objects';
    pdf.trailerdict <- trailerdict';
    (fun i ->
       match tryfind change_table i with
       | Some x -> Indirect x
       | None -> if nullify i then Null else Indirect i)

(* Renumber the objects (including root and trailer dictionary) in a list of
pdfs so they are mutually exclusive. We iterate over the key lists to build
a list of change tables which are applied to the input PDFs. NOTE: This can't
be used on PDFs where the generation numbers still matter (i.e before
decryption). *)
let renumber_pdfs pdfs =
  let keylists = map objnumbers pdfs
  and bse = ref 1
  and tables = ref [] in
    iter
      (fun k ->
         let length = length k in
           let table = Hashtbl.create length in
             List.iter2 (Hashtbl.add table) k (ilist !bse (!bse + length - 1));
             tables =| table;
             bse += length)
      keylists;
    map2 renumber (rev !tables) pdfs

(* Give a list of object numbers referenced in a given [pdfobject] *)
let rec allfalse = function
  | [] -> true
  | h::t -> not h && allfalse t 

let rec containing l a =
  match a, l with
  | _, [] -> false
  | (name, Name n), ((h, Name hh)::_) when name = h && n = hh -> true
  | _, (_::t) -> containing t a

let tocontinue no_follow_entries no_follow_contains d =
  (isnull no_follow_entries && isnull no_follow_contains) ||
  allfalse (map (containing d) no_follow_contains)

(* Sets of references *)
let refset_empty () = Hashtbl.create 500

let refset_add n rs = Hashtbl.replace rs n (); rs

let refset_mem n rs = Hashtbl.mem rs n

let refset_elts rs =
  let r = ref [] in Hashtbl.iter (fun k _ -> r := k::!r) rs; !r

let rec
  referenced_pdfobj no_follow_entries no_follow_contains pdf found i
= function
  | Indirect j ->
      if not (refset_mem j !found) then
        begin
          let obj = 
            try lookup_obj pdf j with
              Not_found -> Null
          in
            match obj with
            | Dictionary d ->
                if tocontinue no_follow_entries no_follow_contains d then
                  begin
                  found := refset_add j !found;
                  referenced_pdfobj
                    no_follow_entries no_follow_contains pdf found j obj
                  end
            | _ ->
              found := refset_add j !found;
              referenced_pdfobj
                no_follow_entries no_follow_contains pdf found j obj
        end
  | Dictionary d ->
      iter
        (function (_, v) ->
          referenced_pdfobj no_follow_entries no_follow_contains pdf found i v)
        (if no_follow_entries <> []
           then (lose (fun (k, _) -> mem k no_follow_entries) d)
           else d)
  | Array a -> 
      iter
        (referenced_pdfobj no_follow_entries no_follow_contains pdf found i)
        a
  | Stream {contents = (s, _)} ->
      referenced_pdfobj no_follow_entries no_follow_contains pdf found i s
  | _ -> ()

and referenced no_follow_entries no_follow_contains pdf found i = function
  | Parsed ((Indirect _ | Array _ | Dictionary _ | Stream _) as o)  ->
      referenced_pdfobj no_follow_entries no_follow_contains pdf found i o
  | ParsedAlreadyDecrypted x ->
      referenced no_follow_entries no_follow_contains pdf found i (Parsed x)
  | ToParse ->
      referenced
        no_follow_entries no_follow_contains pdf found i
        (Parsed (parse_lazy pdf i))
  | ToParseFromObjectStream (themap, s, _, func) ->
      let result = parse_delayed_object_stream themap i s pdf func in
        referenced
          no_follow_entries no_follow_contains pdf found i
          (ParsedAlreadyDecrypted result)
  | _ -> ()

(* Nullify all references to page objects which are no longer in the page tree.
This prevents (for instance) annotations on a page referencing a deleted page,
thus preventing the deleted page's objects from being retained during garbage
collection. *)
let nullify_deleted_page_references pdf =
  let rec nullify numbers = function
    | Indirect i when tryfind numbers i <> None -> Null
    | Array elts -> recurse_array (nullify numbers) elts
    | Dictionary elts -> recurse_dict (let p2 = nullify numbers in p2) elts
    | Stream {contents = (p, s)} -> Stream {contents = nullify numbers p, s}
    | x -> x
  and page_object_numbers =
    let nums = ref [] in
      objiter
        (let f2 = function objnum ->
           (let f1 = function
             | Dictionary d when
                   (match lookup "/Type" d with
                      Some (Name "/Page") -> true | _ -> false) ->
                 nums := objnum :: !nums
             | _ -> () in f1) in f2)
        pdf;
      !nums
  in
    let refnums = page_reference_numbers pdf in
      if length refnums <> length page_object_numbers then
        begin
          let table = Hashtbl.create 50 in
            iter (function x -> Hashtbl.add table x ()) page_object_numbers;
            iter (Hashtbl.remove table) refnums;
            objselfmap (nullify table) pdf
        end

(* Remove any unreferenced objects. *)
let remove_unreferenced ?(nullify_deleted_pages = true) pdf =
  if nullify_deleted_pages then nullify_deleted_page_references pdf;
  let found = ref (refset_empty ()) in
    referenced [] [] pdf found pdf.root (Parsed (lookup_obj pdf pdf.root));
    referenced [] [] pdf found 0 (Parsed pdf.trailerdict);
    found := refset_add pdf.root !found;
    let toremove = null_hash () in
      objiter (fun n _ -> if not (refset_mem n !found) then Hashtbl.add toremove n ()) pdf;
      Hashtbl.iter (fun k _ -> removeobj pdf k) toremove

(* Make a read-through copy of [from]: an empty document whose lookups find the
objects of [from], until the copy deletes, hides or replaces them. New objects
are numbered above all of those in [from]. [from] must not be altered while
the copy is in use. The copy must be detached before anything which works on
every object (objiter etc.) is used on it. *)
let read_through_copy from =
  let pdf = empty () in
    pdf.objects.maxobjnum <- from.objects.maxobjnum;
    pdf.objects.read_through <-
      Some {from; deleted = Hashtbl.create 1024; hidden = (fun _ -> false)};
    pdf

(* Hide objects of the original from a read-through copy: lookups of any
number for which [p] is true, and which the copy does not itself hold, are
null. *)
let hide pdf p =
  match pdf.objects.read_through with
  | Some rt -> rt.hidden <- (let h = rt.hidden in fun i -> h i || p i)
  | None -> raise (PDFError "hide: not a read-through copy")

(* Make a read-through copy an ordinary document holding exactly the objects
reachable from its root and trailer dictionary: its own, and copies of those
of the original. The result is that of [remove_unreferenced
~nullify_deleted_pages:false] on a full copy. maxobjnum is not lowered, so that
a reference to an object which was deleted or hidden stays null. *)
let detach pdf =
  match pdf.objects.read_through with
  | None -> ()
  | Some rt ->
      let found = ref (refset_empty ()) in
        referenced [] [] pdf found pdf.root (Parsed (lookup_obj pdf pdf.root));
        referenced [] [] pdf found 0 (Parsed pdf.trailerdict);
        found := refset_add pdf.root !found;
        let own = pdf.objects.pdfobjects in
        let table = pdfobjmap_empty () in
          Hashtbl.iter
            (fun n () ->
               match pdfobjmap_find_opt n own with
               | Some v -> pdfobjmap_add n v (pdfobjmap_gen n own) table
               | None ->
                   if not (Hashtbl.mem rt.deleted n || rt.hidden n) then
                     let obj = lookup_obj rt.from n in
                       (* lookup_obj gives null for a missing object, too. *)
                       if pdfobjmap_mem n rt.from.objects.pdfobjects then
                         pdfobjmap_add n (Parsed obj) (pdfobjmap_gen n rt.from.objects.pdfobjects) table)
            !found;
          pdf.objects.pdfobjects <- table;
          pdf.objects.read_through <- None

(* Objects referenced from a given one. *)
let objects_referenced no_follow_entries no_follow_contains pdf pdfobject =
  let set = ref (refset_empty ()) in
    referenced
      no_follow_entries no_follow_contains pdf set 0 (Parsed pdfobject);
    refset_elts !set


(* Find the contents of a stream as a bytes. *)
let bigarray_of_stream s =
  getstream s;
  match s with
  | Stream {contents = _, Got bytes} -> bytes
  | _ -> raise (PDFError "couldn't extract raw stream")

(* Given a dictionary and a prefix (e.g gs), return a name, starting with the
prefix, which is not already in the dictionary (e.g /gs0). *)
let unique_key prefix obj =
  let elts = match obj with
    | Dictionary es
    | Stream {contents = Dictionary es, _} -> es
    | _ -> raise (PDFError "unique_key: Not a dictionary or stream")
  in
    let names = fst (split elts) in
    let name_of_num n = Printf.sprintf "/%s%i" prefix n in
    let num = ref 0 in
      while mem (name_of_num !num) names do incr num done;
      name_of_num !num

(* Given a PDF and potential filename, calculate an MD5 string and build a
suitable /ID entry from it. *)
let generate_id _ path gettime =
  let d =
    match Sys.getenv_opt "CAMLPDF_REPRODUCIBLE_IDS" with
    | Some "true" -> Digest.string "camlpdf"
    | _ -> Digest.string (path ^ string_of_float (gettime ()))
  in
    Array [String d; String d]

(* Find the indirect reference given by the value associated with a key in a
dictionary. *)
let find_indirect key dict =
  match dict with
  | Dictionary d ->
      begin match lookup key d with
      | Some (Indirect i) -> Some i
      | _ -> None
      end
  | _ -> raise (PDFError "find_indirect: not a dictionary")

(* Look something up in a name tree. *)
let rec nametree_lookup_kids pdf k = function
  | Array (h::t) ->
      begin match nametree_lookup pdf k h with
      | None ->
          nametree_lookup_kids pdf k (Array t)
      | Some result -> Some result
      end
  | Array [] -> None
  | _ -> raise (PDFError "nametree_lookup_kids: malformed name tree")

and array_lookup k = function
  | Array elts ->
      lookup k (pairs_of_list elts)
  | _ -> raise (PDFError "Bad lookup array")

and nametree_lookup pdf k dict =
  match lookup_direct pdf "/Limits" dict with
  | Some (Array [l;r]) ->
      (* Check we're not searching in a malformed tree *)
      if k < l || k > r then None else
      begin match lookup_direct pdf "/Kids" dict with
      | Some kids ->
          (* Intermediate node *)
          nametree_lookup_kids pdf k kids
      | None ->
          match lookup_direct_orelse pdf "/Names" "/Nums" dict with
          | Some names ->
              (* leaf node *)
              array_lookup k names
          | None ->
              raise (PDFError "Malformed name tree entry")
      end
  | None ->
      begin match lookup_direct pdf "/Kids" dict with
      | Some kids ->
          (* Root node with kids *)
          nametree_lookup_kids pdf k kids
      | None ->
          match lookup_direct_orelse pdf "/Names" "/Nums" dict with
          | Some names ->
              (* Root node with names *)
              array_lookup k names
          | None ->
              raise (PDFError "Missing name tree entry")
      end
  | _ -> raise (PDFError "Malformed name tree")

(* Return an ordered list of all the (k, v) pairs in a tree *)
let rec contents_of_nametree pdf tree =
  match lookup_direct_orelse pdf "/Names" "/Nums" tree with
  | Some (Array names) ->
      let rec pairs_of_list prev = function
      | [] -> rev prev
      | [_] ->
          Pdfe.log "warning: contents_of_nametree: odd number of /Names\n";
          rev prev
      | k::v::r -> pairs_of_list ((k, v)::prev) r
      in
        pairs_of_list [] names
  | _ ->
      match lookup_direct pdf "/Kids" tree with
      | Some (Array kids) ->
          flatten (map (contents_of_nametree pdf) kids)
      | _ -> raise (PDFError "contents_of_nametree: neither names nor kids")

let deep_copy_pdfobjects frompdf from =
  resolve_all_delayed_object_streams frompdf;
  let deep_copy_objdata objdata =
    let deep_copy_pdfobject = function
      | Stream _ as s ->
          begin
            getstream s;
            match s with
            | Stream {contents = (dict, Got stream)} ->
                Stream (ref (dict, Got (copybytes stream)))
            | _ ->
                (* getstream only returns things of above form *)
                assert false
          end
      | x -> x
    in
      match objdata with
      | Parsed obj -> Parsed (deep_copy_pdfobject obj)
      | ParsedAlreadyDecrypted obj ->
          ParsedAlreadyDecrypted (deep_copy_pdfobject obj)
      | ToParse -> ToParse
      | ToParseFromObjectStream (themap, x, y, z) ->
          ToParseFromObjectStream (themap, x, y, z)
  in
    (* shouldn't occur due to resolve_all_delayed_object_streams above -
    do we really need that? *)
    let pdfobjmap = pdfobjmap_empty () in
      pdfobjmap_iter
        (fun objnum objdata ->
           pdfobjmap_add objnum (deep_copy_objdata objdata) (pdfobjmap_gen objnum from) pdfobjmap)
        from;
      pdfobjmap

let deep_copy from =
  {major = from.major;
   minor = from.minor;
   root = from.root;
   objects =
     {maxobjnum = from.objects.maxobjnum;
      parse = from.objects.parse;
      pdfobjects = deep_copy_pdfobjects from from.objects.pdfobjects;
      object_stream_ids = Hashtbl.copy from.objects.object_stream_ids;
      log = from.objects.log;
      read_through = None};
   trailerdict = from.trailerdict;
   was_linearized = from.was_linearized;
   saved_encryption = from.saved_encryption;
   first_xref = from.first_xref;
   revision_read = from.revision_read}

let change_id pdf f =
  match pdf.trailerdict with
  | Dictionary d ->
      pdf.trailerdict <-
        Dictionary (add "/ID" (generate_id pdf f (fun () -> Random.float 1.)) d)
  | _ -> raise (PDFError "Bad trailer dictionary")

(* Converting PDF objects to strings, as used by Pdfwrite. *)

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
  | WStream of stream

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
    | h when h < '\033' || h > '\126' || is_delimiter h || h = '#' ->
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
    | x when x < '\033' || x > '\126' || is_delimiter x || x = '#' -> true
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
reference [n] is written as [renumber n] (see [renumber_in_place]). *)
let rec strings_of_array ?(hex=false) ?renumber f changetable = function
  | [] -> ()
  | [x] -> strings_of_pdf ~hex ?renumber f changetable x
  | h::(h'::_ as tail) ->
      strings_of_pdf ~hex ?renumber f changetable h;
      begin match h' with
        Name _ | String _ | Array _ | Dictionary _ -> ()
      | _ ->
          match h with
            String _ | Array _ | Dictionary _ -> ()
          | _ -> f (WString " ")
      end;
      strings_of_array ~hex ?renumber f changetable tail

and strings_of_dictionary ?(hex=false) ?renumber f changetable = function
  | [] -> ()
  | [(k, v)] ->
      f (WString (make_pdf_name k));
      begin match v with
        Name _ | String _ | Array _ | Dictionary _ -> ()
      | _ -> f (WString " ")
      end;
      strings_of_pdf ~hex:(hex && k = "/ID") ?renumber f changetable v
  | (k, v)::t ->
      f (WString (make_pdf_name k));
      begin match v with
        Name _ | String _ | Array _ | Dictionary _ -> ()
      | _ -> f (WString " ")
      end;
      strings_of_pdf ~hex:(hex && k = "/ID") ?renumber f changetable v;
      strings_of_dictionary ~hex ?renumber f changetable t

and strings_of_pdf ?(hex=false) ?renumber f changetable = function
  | Null ->  f (WString "null")
  | Boolean b -> f (WString (string_of_bool b))
  | Integer n ->  f (WString (format_int n))
  | Real r -> f (WString (format_real r))
  | String s ->
      if hex
        then f (WString (make_hex_pdf_string s))
        else f (WString (make_pdf_string s))
  | Name n -> f (WString (make_pdf_name n))
  | Array elts ->
      f (WString "[");
      strings_of_array ~hex ?renumber f changetable elts;
      f (WString "]");
  | Dictionary entries ->
      f (WString "<<");
      strings_of_dictionary ~hex ?renumber f changetable entries;
      f (WString ">>");
  | Stream {contents = (dict, ToGet t)}
    when (match crypt_of_toget t with ToDecrypt _ -> true | _ -> false) ->
      (* A stream still to be decrypted. Decryption can change its length (AES
      removes an initialisation vector and padding), so the /Length in the
      dictionary would be wrong. Decrypt a copy, which corrects the /Length,
      so that the document doesn't keep the decrypted data. *)
      let copy = Stream (ref (dict, ToGet t)) in
        getstream copy;
        strings_of_pdf ~hex ?renumber f changetable copy
  | Stream {contents = (dict, data)} ->
      strings_of_pdf ~hex ?renumber f changetable dict;
      f (WString "\010stream\010");
      f (WStream data);
      f (WString "\010endstream");
  | Indirect n ->
      match renumber with
      | Some r ->
          begin match r n with
          | Indirect n' -> f (WString (format_int n')); f (WString " 0 R")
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
  begin match s with Stream _ -> getstream s | _ -> () end;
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

let debug_whole_pdf pdf =
  Pdfe.log (Printf.sprintf "trailerdict = %s\n" (string_of_pdf pdf.trailerdict));
  objiter (fun i o -> Pdfe.log (Printf.sprintf "%i = %s\n" i (string_of_pdf o))) pdf

let transform_rect pdf transform rect =
  let minx, miny, maxx, maxy = parse_rectangle pdf rect in
    let (x0, y0) = Pdftransform.transform_matrix transform (minx, miny) in
    let (x1, y1) = Pdftransform.transform_matrix transform (maxx, maxy) in
    let (x2, y2) = Pdftransform.transform_matrix transform (minx, maxy) in
    let (x3, y3) = Pdftransform.transform_matrix transform (maxx, miny) in
      let minx = fmin (fmin x0 x1) (fmin x2 x3) in
      let miny = fmin (fmin y0 y1) (fmin y2 y3) in
      let maxx = fmax (fmax x0 x1) (fmax x2 x3) in
      let maxy = fmax (fmax y0 y1) (fmax y2 y3) in
        Array [Real minx; Real miny; Real maxx; Real maxy]

let transform_quadpoint_single pdf transform = function
  | [x1; y1; x2; y2; x3; y3; x4; y4] ->
      let x1, y1, x2, y2, x3, y3, x4, y4 =
        getnum pdf x1, getnum pdf y1,
        getnum pdf x2, getnum pdf y2,
        getnum pdf x3, getnum pdf y3,
        getnum pdf x4, getnum pdf y4
      in
        let (x1, y1) = Pdftransform.transform_matrix transform (x1, y1) in
        let (x2, y2) = Pdftransform.transform_matrix transform (x2, y2) in
        let (x3, y3) = Pdftransform.transform_matrix transform (x3, y3) in
        let (x4, y4) = Pdftransform.transform_matrix transform (x4, y4) in
          map (fun x -> Real x) [x1; y1; x2; y2; x3; y3; x4; y4]
  | qp ->
     Pdfe.log "Malformed /QuadPoints format: must be a multiple of 8 entries\n";
     qp

let transform_quadpoints pdf transform = function
| Array qps ->
    Array (flatten (map (transform_quadpoint_single pdf transform) (splitinto 8 qps)))
| qp ->
    Pdfe.log (Printf.sprintf "Unknown or malformed /QuadPoints format %s\n" (string_of_pdf qp));
    qp
