(* Writing linearized PDF files (ISO 32000-1:2008, Annex F).

Optionally, objects other than pages and streams are gathered into object
streams, with cross-reference streams instead of tables. Each object stream
holds objects from one part only (for part 7, one page), so that a page's
objects can be fetched without fetching other pages'. Within each
cross-reference section, objects in object streams are numbered after the
others. The first-page cross-reference stream is uncompressed, with fixed-width fields, so
that its length is known before the offsets in it.

Encryption must happen after objects have their final numbers, since the key
for each object depends on its number, and before objects are measured, since
encryption changes their lengths. So when encrypting we renumber a copy of the
document, encrypt that with Pdfcrypt, and measure and write the encrypted
objects. The hint stream, which can only be made once everything else has been
measured, is then encrypted by itself with [Pdfcrypt.encrypt_object]. The
encryption dictionary is written, unencrypted, at the end of part 4, and
referenced only from the first-page trailer.

The division of objects into the parts of Annex F follows Acrobat's practice
in the places where it departs from the text of the standard.

The file is laid out as follows:

  Part 1   Header
  Part 2   Linearization parameter dictionary
  Part 3   First-page cross-reference table and trailer
  Part 4   Catalog and document-level objects needed at open
  Part 5   Primary hint stream
  Part 6   First page, its objects, and (if /PageMode /UseOutlines) outlines
  Part 7   Remaining pages, each followed by its private objects
  Part 8   Objects shared by more than one of the remaining pages
  Part 9   Everything else: page tree nodes, thumbnails, outlines, /Info...
  Part 11  Main cross-reference table and trailer

Objects in parts 7, 8 and 9 are numbered 1..m in file order. The
linearization dictionary is m + 1, followed by part 4, the hint stream and part
6, again in file order. So the first-page cross-reference table covers m + 1
upwards and the main one 0..m.

Every object is measured before anything is written, so all offsets are exact.
Offsets in the hint tables are, as the standard requires, computed as if the
primary hint stream were not present, which breaks the circularity between the
hint stream's length and its contents. The few numbers which depend on the
hint stream's length (in part 2 and the part 3 trailer) are written in
fixed-width space-padded fields. *)
open Pdfutil

(* Hash tables keyed by object number. *)
module IntH =
  Hashtbl.Make
    (struct
       type t = int
       let equal (a : int) b = a = b
       let hash (x : int) = Hashtbl.hash x
     end)

(* Who uses an object. *)
type user =
  | Root
  | RootKey of string
  | TrailerKey of string
  | Page of int (* page index, 0-based *)
  | Thumb of int

(* Linearization categories, highest priority first. The order of the
constructors matters: categories are compared with [min] and [max]. An
object's category is found by folding together the categories implied by each
of its users, so that, for example, an object used by a page and by the
structure tree goes with the page. *)
type category =
  | CRoot
  | COpenDocument
  | CFirstPageShared
  | CFirstPagePrivate
  | COtherPageShared
  | COtherPagePrivate
  | CThumbnailShared
  | CThumbnailPrivate
  | CPagesObj
  | COutlinesObj
  | COutlines
  | COther

(* Catalog entries whose objects are needed to open the document. *)
let open_document_keys =
  ["/ViewerPreferences"; "/PageMode"; "/Threads"; "/OpenAction"; "/AcroForm"]

let inheritable = ["/Resources"; "/MediaBox"; "/CropBox"; "/Rotate"]

(* The category implied by a single use. [top] is true if the object is the
direct value of the user's key (or is the page itself). *)
let category_of_user top = function
  | Root -> (CRoot, -1)
  | Page 0 -> (CFirstPagePrivate, 0)
  | Page p -> (COtherPagePrivate, p)
  | Thumb p -> (CThumbnailPrivate, p)
  | RootKey k ->
      if mem k open_document_keys then (COpenDocument, -1)
      else if k = "/Outlines" then ((if top then COutlinesObj else COutlines), -1)
      else if k = "/Pages" then (CPagesObj, -1)
      else (COther, -1)
  | TrailerKey k ->
      if k = "/Encrypt" then (COpenDocument, -1) else (COther, -1)

(* Combine an object's current category and page number with those implied by
another use. Page numbers are kept so that a use from a second page can make an object shared, and so that a
private object can be put with its page. *)
let combine_category (cat, pageno) (cat', pageno') =
  let mn = Stdlib.min cat cat' and mx = Stdlib.max cat cat' in
  let pageno'' =
    if pageno <= 0 || pageno' <= 0 then max pageno pageno' else min pageno pageno'
  in
  let cat'' =
    if mn <= CFirstPageShared then mn
    else if mn = CFirstPagePrivate then
      if mx = COtherPagePrivate || mx = COtherPageShared
        then CFirstPageShared
        else CFirstPagePrivate
    else if mn = COtherPageShared then COtherPageShared
    else if mn = COtherPagePrivate then
      if mx = COtherPagePrivate && pageno <> pageno'
        then COtherPageShared
        else COtherPagePrivate
    else if mn = CThumbnailShared then CThumbnailShared
    else if mn = CThumbnailPrivate then
      if mx = CThumbnailPrivate && pageno <> pageno'
        then CThumbnailShared
        else CThumbnailPrivate
    else mn
  in
    (cat'', pageno'')

let fail s = raise (Pdf.PDFError ("Pdflinearize: " ^ s))

(* Walk the page tree, in the same way as [Pdf.page_reference_numbers], pushing
inherited attributes down to the pages. Returns the page object numbers in
order, a table of replacement dictionaries for pages and page tree nodes
(nodes have their inheritable attributes removed, since every page now has its
own), and the set of page tree nodes which are not pages.

A page object which appears more than once in the page tree is replaced at
its second and later appearances by a copy, with a new object
number, so that each page in the linearized file is a distinct object. A page
tree node which appears more than once (a cycle, or a shared subtree) is an
error. *)
let walk_page_tree pdf exists =
  let pages = ref []
  and seen = IntH.create 256
  and overrides = IntH.create 256
  and nodes = IntH.create 64
  and fresh = ref (IntH.fold (fun k () m -> max k m) exists 0) in
  let new_object v =
    incr fresh;
    IntH.replace exists !fresh ();
    IntH.replace overrides !fresh v;
    !fresh
  in
  (* Walk from [objnum], whose parent is [parent]. Return the number by which
  the parent's /Kids should refer to it. *)
  let rec walk env parent objnum =
    if not (IntH.mem exists objnum) then fail "missing page tree node";
    let repeated = IntH.mem seen objnum in
    if repeated && IntH.mem nodes objnum then
      fail "page tree has a cycle or repeated node";
    IntH.add seen objnum ();
    match Pdf.lookup_obj pdf objnum with
    | Pdf.Dictionary d as node ->
        let is_page =
          repeated ||
          match Pdf.lookup_direct pdf "/Type" node with
          | Some (Pdf.Name "/Page") -> true
          | _ ->
              match Pdf.lookup_direct pdf "/Kids" node with
              | Some (Pdf.Array _) -> false
              | _ -> true (* As Pdf.page_reference_numbers *)
        in
          if is_page then
            begin
              let d' =
                fold_left
                  (fun d (k, v) -> if List.mem_assoc k d then d else d @ [(k, v)])
                  d
                  (rev env)
              in
              let num =
                if repeated then
                  new_object
                    (Pdf.Dictionary
                       (add "/Parent" (Pdf.Indirect parent) d'))
                else
                  begin
                    IntH.replace overrides objnum (Pdf.Dictionary d');
                    objnum
                  end
              in
                IntH.replace seen num ();
                pages := num :: !pages;
                num
            end
          else
            begin
              (* A direct inherited value becomes a new indirect object, shared by
              the pages which inherit it, rather than being copied to each. *)
              let env' =
                fold_left
                  (fun env k ->
                     match lookup k d with
                     | Some (Pdf.Indirect _ as v) -> (k, v) :: List.remove_assoc k env
                     | Some v -> (k, Pdf.Indirect (new_object v)) :: List.remove_assoc k env
                     | None -> env)
                  env
                  inheritable
              in
                IntH.replace nodes objnum ();
                let kids, kids' =
                  match Pdf.lookup_direct pdf "/Kids" node with
                  | Some (Pdf.Array kids) ->
                      (kids,
                       map
                         (function
                          | Pdf.Indirect i -> Pdf.Indirect (walk env' objnum i)
                          | x -> x)
                         kids)
                  | _ -> ([], [])
                in
                let d' = List.filter (fun (k, _) -> not (mem k inheritable)) d in
                  (* /Kids changes only if a repeated page was copied. *)
                  IntH.replace overrides objnum
                    (Pdf.Dictionary
                       (if kids' <> kids
                          then replace "/Kids" (Pdf.Array kids') d'
                          else d'));
                  objnum
            end
    | _ -> fail "malformed page tree"
  in
    match Pdf.lookup_obj pdf pdf.Pdf.root with
    | Pdf.Dictionary _ as catalog ->
        begin match Pdf.lookup_immediate "/Pages" catalog with
        | Some (Pdf.Indirect i) -> ignore (walk [] 0 i)
        | _ -> fail "no indirect /Pages in catalog"
        end;
        (rev !pages, overrides, nodes)
    | _ -> fail "bad catalog"

(* Call [f] on each indirect reference in an object. *)
let rec iter_refs f = function
  | Pdf.Indirect i -> f i
  | Pdf.Array a -> iter (iter_refs f) a
  | Pdf.Dictionary d -> iter (fun (_, v) -> iter_refs f v) d
  | Pdf.Stream {contents = (d, _)} -> iter_refs f d
  | _ -> ()

(* As [iter_refs], but for a page object we don't follow /Parent (back up the
page tree) or /Thumb (thumbnails are not needed to display the page). *)
let iter_refs_page f = function
  | Pdf.Dictionary d ->
      iter (fun (k, v) -> if k <> "/Parent" && k <> "/Thumb" then iter_refs f v) d
  | obj -> iter_refs f obj

(* A most-significant-bit-first bit writer for the hint tables. *)
type bitwriter =
  {buf : Buffer.t;
   mutable curr : int;
   mutable nbits : int}

let make_bitwriter () = {buf = Buffer.create 1024; curr = 0; nbits = 0}

let putbit w b =
  w.curr <- (w.curr lsl 1) lor b;
  w.nbits <- w.nbits + 1;
  if w.nbits = 8 then
    begin
      Buffer.add_char w.buf (Char.chr w.curr);
      w.curr <- 0;
      w.nbits <- 0
    end

(* Write the [n]-bit value [v]. It is a bug in this module if it does not fit. *)
let putval w n v =
  if v < 0 || n < 0 || n > 32 || (n < 32 && v lsr n <> 0) || v > 0xFFFFFFFF then
    fail (Printf.sprintf "hint table value %i does not fit in %i bits" v n);
  (* Fill the current byte with as many bits as fit, repeatedly. *)
  let n = ref n in
    while !n > 0 do
      let take = min (8 - w.nbits) !n in
        w.curr <- (w.curr lsl take) lor ((v lsr (!n - take)) land ((1 lsl take) - 1));
        w.nbits <- w.nbits + take;
        n := !n - take;
        if w.nbits = 8 then
          begin
            Buffer.add_char w.buf (Char.chr w.curr);
            w.curr <- 0;
            w.nbits <- 0
          end
    done

let align w = while w.nbits <> 0 do putbit w 0 done

let bytelength w = align w; Buffer.length w.buf

(* Number of bits needed to represent [n] >= 0. *)
let rec nbits n = if n <= 0 then 0 else 1 + nbits (n lsr 1)

(* Inclusive; empty if a > b. *)
let range a b = if a > b then [] else ilist a b

let minimum l = fold_left min max_int l
let maximum l = fold_left max min_int l
let sum = fold_left ( + ) 0

(* Fixed-width field for numbers we don't know until the end. Hint table
offsets are 32 bits, so no file we can write needs more than ten digits. *)
let pad10 n =
  if n < 0 || n > 0xFFFFFFFF then fail "file too large to linearize";
  let s = string_of_int n in s ^ String.make (10 - String.length s) ' '

let xref_entry offset = Printf.sprintf "%010i 00000 n \n" offset

(* What is written in the file: an object, or an object stream holding
objects. *)
type item =
  | Direct of int (* original object number *)
  | ObjStm of int (* index of object stream *)

(* A cross-reference entry. *)
type xentry =
  | Free
  | InUse of int (* offset *)
  | InStream of int * int (* object stream number, index within it *)

let classic_entry = function
  | InUse offset -> xref_entry offset
  | _ -> fail "classic_entry"

(* A cross-reference stream entry, with field widths 1, 4 and 2. *)
let xref_stream_entry e =
  let t, f2, f3 =
    match e with
    | Free -> (0, 0, 65535)
    | InUse offset -> (1, offset, 0)
    | InStream (s, i) -> (2, s, i)
  in
    if f2 < 0 || f2 > 0xFFFFFFFF || f3 < 0 || f3 > 0xFFFF then
      fail "cross-reference stream entry out of range";
    let b = Bytes.create 7 in
      Bytes.set b 0 (Char.chr t);
      for i = 0 to 3 do
        Bytes.set b (1 + i) (Char.chr ((f2 lsr (8 * (3 - i))) land 255))
      done;
      Bytes.set b 5 (Char.chr (f3 lsr 8));
      Bytes.set b 6 (Char.chr (f3 land 255));
      Bytes.to_string b

(* Remove duplicates, keeping the first of each, in linear time. *)
let dedupe l =
  let seen = Hashtbl.create (List.length l) in
    List.filter
      (fun x -> if Hashtbl.mem seen x then false else (Hashtbl.add seen x (); true))
      l

(* Split a list into pieces of at most [n] elements. *)
let rec chunks n l =
  let rec take k acc = function
    | x::xs when k > 0 -> take (k - 1) (x :: acc) xs
    | rest -> (rev acc, rest)
  in
    match l with
    | [] -> []
    | _ -> let h, t = take n [] l in h :: chunks n t

(* Encrypt a renumbered document, returning it and a password which will
encrypt further objects for it with [Pdfcrypt.encrypt_object]. *)
let encrypt_document ?encrypt ?recrypt epdf =
  match encrypt, recrypt with
  | Some _, Some _ -> fail "cannot both encrypt and recrypt"
  | None, None -> fail "encrypt_document"
  | Some e, None ->
      let f =
        match e.Pdfwrite.encryption_method with
        | Pdfwrite.PDF40bit -> Pdfcrypt.encrypt_pdf_40bit
        | Pdfwrite.PDF128bit -> Pdfcrypt.encrypt_pdf_128bit
        | Pdfwrite.AES128bit em -> Pdfcrypt.encrypt_pdf_AES em
        | Pdfwrite.AES256bit em -> Pdfcrypt.encrypt_pdf_AES256 em
        | Pdfwrite.AES256bitISO em -> Pdfcrypt.encrypt_pdf_AES256ISO em
        | Pdfwrite.AlreadyEncrypted -> fail "cannot linearize an already-encrypted document"
      in
        (f e.Pdfwrite.user_password e.Pdfwrite.owner_password e.Pdfwrite.permissions epdf,
         e.Pdfwrite.user_password)
  | None, Some pw ->
      (Pdfcrypt.recrypt_pdf ~renumber:false epdf pw, pw)

let pdf_to_output
  ?(object_streams = false) ?(compress_objstm = true) ?encrypt ?recrypt pdf o
=
  if Pdfcrypt.is_encrypted pdf then fail "document must be decrypted first";
  if o.Pdfio.pos_out () <> 0 then fail "output must start at position zero";
  let encrypting = encrypt <> None || recrypt <> None in
  begin match encrypt with
  | Some {Pdfwrite.encryption_method = Pdfwrite.AlreadyEncrypted} ->
      fail "cannot linearize an already-encrypted document"
  | _ -> ()
  end;
  if encrypt <> None && recrypt <> None then fail "cannot both encrypt and recrypt";
  (* 1. Prepare. Find the objects which exist, walk the page tree, and build
  the objects as they will be written. *)
  let exists = IntH.create 4096 in
    iter (fun n -> IntH.replace exists n ()) (Pdf.objnumbers pdf);
  let pagenums, overrides, nodes = walk_page_tree pdf exists in
  if pagenums = [] then fail "no pages";
  let npages = length pagenums in
  let pages = Array.of_list pagenums in
  let page_index = IntH.create npages in
    Array.iteri (fun i n -> IntH.replace page_index n i) pages;
  let prepared = IntH.create 4096 in
  let prep n =
    match IntH.find_opt prepared n with
    | Some obj -> obj
    | None ->
        let obj =
          match IntH.find_opt overrides n with
          | Some obj -> obj
          | None -> Pdf.lookup_obj pdf n
        in
        let obj =
          match obj with
          | Pdf.Stream {contents = (dict, Pdf.ToGet t)}
            when Pdf.crypt_of_toget t = Pdf.NoChange ->
              (* Not loaded: its length is known, and its data is copied from
              the input when written, so that we never hold all the stream
              data at once. Make /Length direct and correct. An indirect
              /Length object is then no longer referenced, and is not
              written. *)
              Pdf.Stream
                (ref (Pdf.add_dict_entry
                        dict "/Length" (Pdf.Integer (Pdf.length_of_toget t)),
                      Pdf.ToGet t))
          | Pdf.Stream s ->
              (* Loaded, since decryption may change its length. *)
              Pdf.getstream obj;
              begin match !s with
              | (dict, Pdf.Got data) ->
                  Pdf.Stream
                    (ref (Pdf.add_dict_entry
                            dict "/Length" (Pdf.Integer (Pdfio.bytes_size data)),
                          Pdf.Got data))
              | _ -> fail "stream not loaded"
              end
          | obj -> obj
        in
          IntH.add prepared n obj;
          obj
  in
  let catalog = prep pdf.Pdf.root in
  let catalog_entries =
    match catalog with Pdf.Dictionary d -> d | _ -> fail "bad catalog"
  in
  let trailer_entries =
    match pdf.Pdf.trailerdict with
    | Pdf.Dictionary d ->
        List.filter
          (fun (k, _) ->
             not (mem k ["/Size"; "/Prev"; "/Root"; "/XRefStm"; "/Encrypt";
                         "/Type"; "/W"; "/Index"; "/Filter"; "/DecodeParms";
                         "/Length"; "/DL"]))
          d
    | _ -> fail "bad trailer dictionary"
  in
  (* 2. Find every object to be written: everything reachable from the trailer.
  References to objects which don't exist, or which are null, are pointed at a
  single null object instead. *)
  let all = IntH.create 4096
  and dangling = Hashtbl.create 16 in
  let stack = Stack.create () in
  let visit i =
    if not (IntH.mem exists i) || (match prep i with Pdf.Null -> true | _ -> false) then
      Hashtbl.replace dangling i ()
    else if not (IntH.mem all i) then
      begin IntH.add all i (); Stack.push i stack end
  in
    visit pdf.Pdf.root;
    iter (fun (_, v) -> iter_refs visit v) trailer_entries;
    while not (Stack.is_empty stack) do iter_refs visit (prep (Stack.pop stack)) done;
  (* 3. Categorise each object by traversing from each of its users: pages
  first, then trailer entries, then catalog entries. A traversal
  doesn't enter page objects other than its own page, and a page's traversal
  doesn't enter page tree nodes or follow /Parent. A page's /Thumb is traversed
  as a separate user, sharing the page's visited set. *)
  let categories = IntH.create 4096 in
  (* The objects each page uses, as a sorted array. While a page is being
  traversed, they are collected in [current]. Arrays, rather than lists, since
  with many pages sharing many resources there may be millions. *)
  let page_objects = Array.make npages [||] in
  let current = ref [] in
  let record user top i =
    let c = category_of_user top user in
    let old = IntH.find_opt categories i in
    let c' =
      match old with
      | Some old -> combine_category old c
      | None -> combine_category (COther, -1) c
    in
      (* Only update if changed: most uses of a shared object don't change its
      category, and an update makes garbage. *)
      let changed =
        match old with
        | Some ((oc : category), (op : int)) ->
            let (nc, np) = c' in oc <> nc || op <> np
        | None -> true
      in
        if changed then IntH.replace categories i c';
      match user with
      | Page _ -> current := i :: !current
      | _ -> ()
  in
  (* One table of visited objects, cleared for each traversal: making a new one
  each time creates a lot of garbage when there are many pages. *)
  let visited = IntH.create 1024 in
  let traverse first_user start =
    IntH.clear visited;
    let stack = Stack.create () in
    let push user top i = Stack.push (user, top, i) stack in
    let is_page_user = match first_user with Page _ -> true | _ -> false in
      start (push first_user);
      while not (Stack.is_empty stack) do
        let (user, top, i) = Stack.pop stack in
          if IntH.mem all i && not (IntH.mem visited i) then
            begin
              IntH.add visited i ();
              let is_page = IntH.mem page_index i in
                if not (is_page && not top || is_page_user && IntH.mem nodes i) then
                  begin
                    record user top i;
                    match prep i with
                    | Pdf.Dictionary d when is_page ->
                        iter
                          (fun (k, v) ->
                             if k = "/Thumb" then
                               begin match user with
                               | Page p -> iter_refs (push (Thumb p) false) v
                               | _ -> ()
                               end
                             else if k <> "/Parent" then
                               iter_refs (push user false) v)
                          d
                    | obj -> iter_refs (push user false) obj
                  end
            end
      done
  in
  (* The start of a traversal from a dictionary entry: the value itself is
  'top' if it is an indirect reference. *)
  let from_value v push =
    match v with
    | Pdf.Indirect i -> push true i
    | _ -> iter_refs (push false) v
  in
    Array.iteri
      (fun p n ->
         current := [];
         traverse (Page p) (fun push -> push true n);
         let a = Array.of_list !current in
           current := [];
           Array.sort (fun (x : int) y -> compare x y) a;
           page_objects.(p) <- a)
      pages;
    iter (fun (k, v) -> traverse (TrailerKey k) (from_value v)) trailer_entries;
    iter (fun (k, v) -> traverse (RootKey k) (from_value v)) catalog_entries;
    record Root true pdf.Pdf.root;
  (* Anything reachable only by a route we deliberately don't follow (e.g. a
  /Parent which isn't in the page tree) is 'other'. *)
  IntH.iter
    (fun i () ->
       if not (IntH.mem categories i) then IntH.add categories i (COther, -1))
    all;
  let category i = fst (IntH.find categories i) in
  let pageno i = snd (IntH.find categories i) in
  let sorted_all = sort compare (IntH.fold (fun k () acc -> k :: acc) all []) in
  let in_category c = List.filter (fun i -> category i = c) sorted_all in
  let without x = List.filter (fun i -> i <> x) in
  let by_page c =
    let a = Array.make npages [] in
      iter
        (fun i -> if category i = c then a.(pageno i) <- i :: a.(pageno i))
        (rev sorted_all);
      a
  in
  (* 4. Lay out the parts. *)
  let part4 = pdf.Pdf.root :: in_category COpenDocument in
  let outlines_in_first_page =
    (match Pdf.lookup_direct pdf "/PageMode" catalog with
     | Some (Pdf.Name "/UseOutlines") -> true
     | _ -> false)
    && lookup "/Outlines" catalog_entries <> None
  in
  let outlines_obj = in_category COutlinesObj in
  let outlines = in_category COutlines in
  let outline_part = outlines_obj @ outlines in
  let first_page = pages.(0) in
  if category first_page <> CFirstPagePrivate then fail "first page is not private";
  (* Parts 6 and 9 are made of segments. Object streams never span segments,
  so that, for example, the outlines remain together for the outline hint
  table. *)
  let part6_segments =
    [[first_page]
     @ without first_page (in_category CFirstPagePrivate)
     @ in_category CFirstPageShared;
     (if outlines_in_first_page then outline_part else [])]
  in
  let part6 = flatten part6_segments in
  let other_private = by_page COtherPagePrivate in
  let page_groups =
    map
      (fun p ->
         let n = pages.(p) in
           if category n <> COtherPagePrivate || pageno n <> p then
             fail "page is not private";
           n :: without n other_private.(p))
      (range 1 (npages - 1))
  in
  let part7 = flatten page_groups in
  let part8 = in_category COtherPageShared in
  let thumbnail_private = by_page CThumbnailPrivate in
  let thumbnail_groups =
    map
      (fun p ->
         let group = thumbnail_private.(p) in
           match prep pages.(p) with
           | Pdf.Dictionary d ->
               begin match lookup "/Thumb" d with
               | Some (Pdf.Indirect t) when mem t group -> t :: without t group
               | _ -> group
               end
           | _ -> group)
      (range 0 (npages - 1))
  in
  let part9_segments =
    [in_category CPagesObj;
     flatten thumbnail_groups @ in_category CThumbnailShared;
     (if outlines_in_first_page then [] else outline_part);
     in_category COther]
  in
  let part9 = flatten part9_segments in
  if
    length part4 + length part6 + length part7 + length part8 + length part9
    <> IntH.length all
  then
    fail "objects lost or duplicated in layout";
  (* 5. Divide each part into items: objects written directly and, when
  writing object streams, object streams holding the rest. Page objects,
  streams and, when encrypting, the catalog (Acrobat requires it) may not go in
  an object stream. An object stream holds up to 100 objects from one segment
  of one part, so that each page's objects are in its own object streams. *)
  let compressible i =
    object_streams
    && not (IntH.mem page_index i)
    && not (encrypting && i = pdf.Pdf.root)
    && (match prep i with Pdf.Stream _ -> false | _ -> true)
  in
  let streams_rev = ref [] and nstreams = ref 0 in
  let item_of_object = Hashtbl.create 4096 in
  let items_of segment =
    let direct = List.filter (fun i -> not (compressible i)) segment in
      iter (fun i -> Hashtbl.replace item_of_object i (Direct i)) direct;
      map (fun i -> Direct i) direct
      @ map
          (fun members ->
             let k = !nstreams in
               incr nstreams;
               streams_rev := members :: !streams_rev;
               iter (fun i -> Hashtbl.replace item_of_object i (ObjStm k)) members;
               ObjStm k)
          (chunks 100 (List.filter compressible segment))
  in
  let part4i = items_of part4 in
  let part6i = flatten (map items_of part6_segments) in
  let page_groups_i = map items_of page_groups in
  let part7i = flatten page_groups_i in
  let part8i = items_of part8 in
  let part9i = flatten (map items_of part9_segments) in
  let members = Array.of_list (rev !streams_rev) in
  let xref_streams = Array.length members > 0 in
  let item_of i = Hashtbl.find item_of_object i in
  (* 6. Number the objects. Within each cross-reference section, objects in
  object streams are numbered after all the others. *)
  let changetable = Hashtbl.create 4096 in
  let osnum = Array.make (Array.length members) 0 in
  let next = ref 1 in
  let fresh () = let n = !next in incr next; n in
  let number_item = function
    | Direct i -> Hashtbl.add changetable i (fresh ())
    | ObjStm k -> osnum.(k) <- fresh ()
  in
  let number_members items =
    iter
      (function
       | ObjStm k -> iter (fun i -> Hashtbl.add changetable i (fresh ())) members.(k)
       | Direct _ -> ())
      items
  in
  let main = part7i @ part8i @ part9i in
    iter number_item main;
  let nullnum = if Hashtbl.length dangling = 0 then None else Some (fresh ()) in
  let main_xref_num = if xref_streams then Some (fresh ()) else None in
    number_members main;
  let m = !next - 1 in
    begin match nullnum with
    | Some nn -> Hashtbl.iter (fun i () -> Hashtbl.add changetable i nn) dangling
    | None -> ()
    end;
  let linnum = fresh () in
  let first_xref_num = if xref_streams then Some (fresh ()) else None in
    iter number_item part4i;
  let encnum = if encrypting then Some (fresh ()) else None in
  let hintnum = fresh () in
    iter number_item part6i;
    number_members (part4i @ part6i);
  let total = !next - 1 in
  let newnum i = Hashtbl.find changetable i in
  let itemnum = function Direct i -> newnum i | ObjStm k -> osnum.(k) in
  let renumber obj =
    Pdf.renumber_object_parsed ~preserve_order:true pdf changetable obj
  in
  (* The trailer entries, renumbered. *)
  let renumbered_trailer_entries =
    match renumber (Pdf.Dictionary trailer_entries) with
    | Pdf.Dictionary d -> d
    | _ -> assert false
  in
  (* 7. Build the object streams, from renumbered objects. *)
  let objstm k =
    let ms = members.(k) in
    let strings = map (fun i -> Pdfwrite.string_of_pdf (renumber (prep i))) ms in
    let offsets =
      rev
        (snd
           (fold_left
              (fun (o, acc) s -> (o + String.length s + 1, o :: acc))
              (0, [])
              strings))
    in
    let index =
      String.concat " "
        (map2 (fun i o -> Printf.sprintf "%i %i" (newnum i) o) ms offsets)
      ^ "\n"
    in
    let data =
      Pdfio.bytes_of_string
        (index ^ String.concat "" (map (fun s -> s ^ "\n") strings))
    in
    let s =
      Pdf.Stream
        (ref
          (Pdf.Dictionary
             [("/Type", Pdf.Name "/ObjStm");
              ("/N", Pdf.Integer (length ms));
              ("/First", Pdf.Integer (String.length index));
              ("/Length", Pdf.Integer (Pdfio.bytes_size data))],
           Pdf.Got data))
    in
      if compress_objstm then
        Pdfcodec.encode_pdfstream pdf Pdfcodec.Flate ~only_if_smaller:true s;
      s
  in
  let objstms = Array.init (Array.length members) objstm in
  let unencrypted_item = function Direct i -> prep i | ObjStm k -> objstms.(k) in
  let all_items = part4i @ part6i @ main in
  (* 8. Encrypt, if required. Afterwards, [obj_of it] is the object to write
  for item [it], with references to be renumbered by [wtable]. *)
  let obj_of, null_obj, wtable, encryption =
    if not encrypting then
      (unencrypted_item, Pdf.Null, changetable, None)
    else
      begin
        let epdf = Pdf.empty () in
          iter
            (fun it ->
               Pdf.addobj_given_num epdf
                 (itemnum it,
                  match it with
                  | Direct i -> renumber (prep i)
                  | ObjStm k -> objstms.(k)))
            all_items;
          begin match nullnum with
          | Some nn -> Pdf.addobj_given_num epdf (nn, Pdf.Null)
          | None -> ()
          end;
          epdf.Pdf.root <- newnum pdf.Pdf.root;
          epdf.Pdf.saved_encryption <- pdf.Pdf.saved_encryption;
          (* The key depends on the first element of the /ID. When re-encrypting,
          that must be the one the original encryption used. *)
          let id =
            match lookup "/ID" trailer_entries, recrypt, pdf.Pdf.saved_encryption with
            | Some (Pdf.Array [_; id2]), Some _, Some s ->
                let (_, _, _, _, id1, _, _) = s.Pdf.from_get_encryption_values in
                  Some (Pdf.Array [Pdf.String id1; id2])
            | None, Some _, Some s ->
                let (_, _, _, _, id1, _, _) = s.Pdf.from_get_encryption_values in
                  Some (Pdf.Array [Pdf.String id1; Pdf.String id1])
            | Some id, _, _ -> Some id
            | None, _, _ -> None
          in
            epdf.Pdf.trailerdict <-
              Pdf.Dictionary (match id with Some id -> [("/ID", id)] | None -> []);
          let epdf, pw = encrypt_document ?encrypt ?recrypt epdf in
          let encdict =
            match Pdf.lookup_immediate "/Encrypt" epdf.Pdf.trailerdict with
            | Some (Pdf.Indirect x) -> Pdf.lookup_obj epdf x
            | _ -> fail "no encryption dictionary"
          in
          let id =
            match Pdf.lookup_immediate "/ID" epdf.Pdf.trailerdict with
            | Some id -> id
            | None -> fail "no /ID after encryption"
          in
            ((fun it -> Pdf.lookup_obj epdf (itemnum it)),
             (match nullnum with Some nn -> Pdf.lookup_obj epdf nn | None -> Pdf.Null),
             Hashtbl.create 0,
             Some (epdf, pw, encdict, id))
      end
  in
  (* 9. Measure every item. *)
  let lengths = Hashtbl.create 4096 in
    iter
      (fun it -> Hashtbl.add lengths it (Pdfwrite.object_length wtable (itemnum it) (obj_of it)))
      all_items;
  let null_length =
    match nullnum with
    | Some nn -> Pdfwrite.object_length wtable nn null_obj
    | None -> 0
  in
  let enc_length =
    match encnum, encryption with
    | Some en, Some (_, _, encdict, _) -> Pdfwrite.object_length wtable en encdict
    | _ -> 0
  in
  let len it = Hashtbl.find lengths it in
  (* 10. Compute offsets. Those after the hint stream are 'virtual': as if the
  hint stream were not there. That is what the hint tables need. *)
  let header =
    if xref_streams && (pdf.Pdf.major, pdf.Pdf.minor) < (1, 5)
      then Pdfwrite.file_header {pdf with Pdf.major = 1; Pdf.minor = 5}
      else Pdfwrite.file_header pdf
  in
  let id_entry =
    match encryption with
    | Some (_, _, _, id) -> [("/ID", id)]
    | None ->
        match lookup "/ID" trailer_entries with Some id -> [("/ID", id)] | None -> []
  in
  let encrypt_entry =
    match encnum with Some en -> [("/Encrypt", Pdf.Indirect en)] | None -> []
  in
  let lindict ~l ~hoffset ~hlength ~e ~t =
    Printf.sprintf
      "%i 0 obj\n<< /Linearized 1 /L %s /H [ %s %s ] /O %i /E %s /N %i /T %s >>\nendobj\n"
      linnum (pad10 l) (pad10 hoffset) (pad10 hlength) (newnum first_page)
      (pad10 e) npages (pad10 t)
  in
  (* Cross-reference entries for the objects in the given object streams. *)
  let member_entries items =
    flatten
      (map
         (function
          | ObjStm k -> List.mapi (fun idx _ -> InStream (osnum.(k), idx)) members.(k)
          | Direct _ -> [])
         items)
  in
  (* The first-page cross-reference section and trailer. With cross-reference
  streams, the stream is uncompressed, with fixed-width fields, so its length
  does not depend on the offsets in it. *)
  let first_xref ~entries ~prev =
    let count = total - linnum + 1 in
    if length entries <> count then fail "first-page xref entry count";
    let trailer_entries =
      [("/Size", Pdf.Integer (total + 1));
       ("/Root", Pdf.Indirect (newnum pdf.Pdf.root))]
      @ List.remove_assoc "/ID" renumbered_trailer_entries @ id_entry
      @ encrypt_entry
    in
    let without_close s = String.sub s 0 (String.length s - 2) in
      match first_xref_num with
      | None ->
          let trailer =
            Pdfwrite.string_of_trailerdict (Hashtbl.create 0) (Pdf.Dictionary trailer_entries)
          in
            Printf.sprintf "xref\n%i %i\n" linnum count
            ^ String.concat "" (map classic_entry entries)
            ^ "trailer\n" ^ without_close trailer
            ^ " /Prev " ^ pad10 prev ^ " >>\nstartxref\n0\n%%EOF\n"
      | Some fxn ->
          let data = String.concat "" (map xref_stream_entry entries) in
          let dict =
            Pdfwrite.string_of_trailerdict (Hashtbl.create 0)
              (Pdf.Dictionary
                 ([("/Type", Pdf.Name "/XRef");
                   ("/Index", Pdf.Array [Pdf.Integer linnum; Pdf.Integer count]);
                   ("/W", Pdf.Array [Pdf.Integer 1; Pdf.Integer 4; Pdf.Integer 2])]
                  @ trailer_entries
                  @ [("/Length", Pdf.Integer (String.length data))]))
          in
            Printf.sprintf "%i 0 obj\n" fxn
            ^ without_close dict ^ " /Prev " ^ pad10 prev ^ " >>\nstream\n"
            ^ data ^ "\nendstream\nendobj\n"
  in
  let main_xref_head = Printf.sprintf "xref\n0 %i" (m + 1) in
  (* The main cross-reference section and trailer. A cross-reference stream
  here is compressed: nothing depends on its length but the file length. *)
  let main_xref ~entries ~first_xref_offset =
    let tail = "startxref\n" ^ string_of_int first_xref_offset ^ "\n%%EOF\n" in
      match main_xref_num with
      | None ->
          main_xref_head ^ "\n"
          ^ "0000000000 65535 f \n"
          ^ String.concat "" (map classic_entry entries)
          ^ "trailer\n"
          ^ Pdfwrite.string_of_trailerdict (Hashtbl.create 0)
              (Pdf.Dictionary ([("/Size", Pdf.Integer (m + 1))] @ id_entry))
          ^ "\n" ^ tail
      | Some mxn ->
          let data =
            Pdfio.bytes_of_string
              (String.concat "" (map xref_stream_entry (Free :: entries)))
          in
          let s =
            Pdf.Stream
              (ref
                (Pdf.Dictionary
                   ([("/Type", Pdf.Name "/XRef");
                     ("/Size", Pdf.Integer (m + 1));
                     ("/W", Pdf.Array [Pdf.Integer 1; Pdf.Integer 4; Pdf.Integer 2])]
                    @ id_entry
                    @ [("/Length", Pdf.Integer (Pdfio.bytes_size data))]),
                 Pdf.Got data))
          in
            (* Compressed as Pdfwrite does, with the PNG Up predictor. *)
            Pdfcodec.encode_pdfstream
              pdf Pdfcodec.Flate ~only_if_smaller:true
              ~predictor:Pdfcodec.PNGUp ~predictor_columns:7 s;
            match s with
            | Pdf.Stream {contents = (dict, Pdf.Got data)} ->
                Printf.sprintf "%i 0 obj\n" mxn
                ^ Pdfwrite.string_of_trailerdict (Hashtbl.create 0) dict
                ^ "\nstream\n" ^ Pdfio.string_of_bytes data ^ "\nendstream\nendobj\n"
                ^ tail
            | _ -> fail "main xref stream"
  in
  let lindict_length = String.length (lindict ~l:0 ~hoffset:0 ~hlength:0 ~e:0 ~t:0) in
  let first_xref_offset = String.length header + lindict_length in
  let first_xref_length =
    String.length
      (first_xref ~entries:(many (InUse 0) (total - linnum + 1)) ~prev:0)
  in
  let offsets = Hashtbl.create 4096 in (* real for part 4, virtual after *)
  let pos = ref (first_xref_offset + first_xref_length) in
  let place it = Hashtbl.add offsets it !pos; pos += len it in
    iter place part4i;
  let enc_offset = !pos in
    pos += enc_length;
  let hint_offset = !pos in
    iter place part6i;
  let end_of_first_page_virtual = !pos in
    iter place main;
  let null_offset_virtual = !pos in
    pos += null_length;
  let main_xref_offset_virtual = !pos in
  let voffset it = Hashtbl.find offsets it in
  (* 11. Build the hint tables. An object in an object stream is represented
  by its object stream. *)
  let w = make_bitwriter () in
  (* Page offset hint table *)
  let page_nobjects = length part6i :: map length page_groups_i in
  let page_lengths = sum (map len part6i) :: map (fun g -> sum (map len g)) page_groups_i in
  let shared_index = Hashtbl.create 256 in
    iter2 (Hashtbl.add shared_index) (part6i @ part8i) (indx0 (part6i @ part8i));
  let nshared_total = length part6i + length part8i in
  (* The shared object identifiers for a page, in order of object number,
  without duplicates. Computed when needed, since in total there may be
  millions. The first page has none. *)
  (* The shared object identifier of each object which has one. *)
  let shared_id = IntH.create 4096 in
    IntH.iter
      (fun i ((c : category), _) ->
         if c = CFirstPageShared || c = COtherPageShared then
           IntH.add shared_id i (Hashtbl.find shared_index (item_of i)))
      categories;
  let seen = IntH.create 1024 in
  let page_shared p =
    if p = 0 then [] else
      begin
        IntH.clear seen;
        rev
          (Array.fold_left
             (fun acc i ->
                match IntH.find_opt shared_id i with
                | Some id ->
                    if IntH.mem seen id then acc else
                      (IntH.add seen id (); id :: acc)
                | None -> acc)
             []
             page_objects.(p))
      end
  in
  let page_nshared = Array.init npages (fun p -> length (page_shared p)) in
  let min_nobjects = minimum page_nobjects in
  let min_length = minimum page_lengths in
  let bits_nobjects = nbits (maximum page_nobjects - min_nobjects) in
  let bits_length = nbits (maximum page_lengths - min_length) in
  let bits_nshared = nbits (Array.fold_left max 0 page_nshared) in
  let bits_identifier = nbits nshared_total in
    putval w 32 min_nobjects;
    putval w 32 (voffset (Direct first_page));
    putval w 16 bits_nobjects;
    putval w 32 min_length;
    putval w 16 bits_length;
    putval w 32 0; (* Least content stream offset: Acrobat uses 0 *)
    putval w 16 0;
    putval w 32 min_length; (* Content stream lengths: Acrobat uses page lengths *)
    putval w 16 bits_length;
    putval w 16 bits_nshared;
    putval w 16 bits_identifier;
    putval w 16 0; (* Bits for numerators: we give none *)
    putval w 16 4; (* Denominator: irrelevant, since numerators are 0 *)
    iter (fun n -> putval w bits_nobjects (n - min_nobjects)) page_nobjects;
    align w;
    iter (fun l -> putval w bits_length (l - min_length)) page_lengths;
    align w;
    Array.iter (putval w bits_nshared) page_nshared;
    align w;
    for p = 0 to npages - 1 do iter (putval w bits_identifier) (page_shared p) done;
    align w;
    (* Numerators: zero bits each. Content stream offsets: zero bits each. *)
    iter (fun l -> putval w bits_length (l - min_length)) page_lengths;
    align w;
  (* Shared object hint table *)
  let shared_table_offset = bytelength w in
  let shared_lengths = map len (part6i @ part8i) in
  let min_group = minimum shared_lengths in
  let bits_group = nbits (maximum shared_lengths - min_group) in
    begin match part8i with
    | [] -> putval w 32 0; putval w 32 0
    | h::_ -> putval w 32 (itemnum h); putval w 32 (voffset h)
    end;
    putval w 32 (length part6i);
    putval w 32 nshared_total;
    putval w 16 0; (* Every group is one object *)
    putval w 32 min_group;
    putval w 16 bits_group;
    iter (fun l -> putval w bits_group (l - min_group)) shared_lengths;
    align w;
    iter (fun _ -> putval w 1 0) shared_lengths; (* No signatures *)
    align w;
  (* Outline hint table *)
  let outline_items = dedupe (map item_of outline_part) in
  let outline_table_offset =
    match outline_items with
    | first::_ ->
        let offset = bytelength w in
          putval w 32 (itemnum first);
          putval w 32 (voffset first);
          putval w 32 (length outline_items);
          putval w 32 (sum (map len outline_items));
          Some offset
    | [] -> None
  in
  let hintdata = Pdfio.bytes_of_string (Buffer.contents w.buf) in
  let hintstream =
    Pdf.Stream
      (ref
        (Pdf.Dictionary
           ([("/S", Pdf.Integer shared_table_offset)]
            @ (match outline_table_offset with
               | Some o -> [("/O", Pdf.Integer o)]
               | None -> [])
            @ [("/Length", Pdf.Integer (Pdfio.bytes_size hintdata))]),
         Pdf.Got hintdata))
  in
    Pdfcodec.encode_pdfstream pdf Pdfcodec.Flate hintstream;
  let hintstream =
    match encryption with
    | Some (epdf, pw, _, _) -> Pdfcrypt.encrypt_object pw epdf hintnum hintstream
    | None -> hintstream
  in
  let hint_length = Pdfwrite.object_length wtable hintnum hintstream in
  (* 12. Real offsets. *)
  let real it =
    let v = voffset it in if v >= hint_offset then v + hint_length else v
  in
  let end_of_first_page = end_of_first_page_virtual + hint_length in
  let main_xref_offset = main_xref_offset_virtual + hint_length in
  let null_offset = null_offset_virtual + hint_length in
  let main_entries =
    map (fun it -> InUse (real it)) main
    @ (match nullnum with Some _ -> [InUse null_offset] | None -> [])
    @ (match main_xref_num with Some _ -> [InUse main_xref_offset] | None -> [])
    @ member_entries main
  in
  if length main_entries <> m then fail "main xref entry count";
  let main_xref_string = main_xref ~entries:main_entries ~first_xref_offset in
  let file_length = main_xref_offset + String.length main_xref_string in
  let first_xref_string =
    first_xref
      ~entries:
        ([InUse (String.length header)]
         @ (match first_xref_num with Some _ -> [InUse first_xref_offset] | None -> [])
         @ map (fun it -> InUse (real it)) part4i
         @ (if encnum = None then [] else [InUse enc_offset])
         @ [InUse hint_offset]
         @ map (fun it -> InUse (real it)) part6i
         @ member_entries (part4i @ part6i))
      ~prev:main_xref_offset
  in
  (* /T: for a table, the white-space before the first entry; for a stream,
  the white-space before the stream object. *)
  let t =
    match main_xref_num with
    | None -> main_xref_offset + String.length main_xref_head
    | Some _ -> main_xref_offset - 1
  in
  let lindict_string =
    lindict
      ~l:file_length ~hoffset:hint_offset ~hlength:hint_length
      ~e:end_of_first_page ~t
  in
  if String.length lindict_string <> lindict_length
  || String.length first_xref_string <> first_xref_length
  then
    fail "fixed-width section changed length";
  (* 13. Write. Check every position as we go. *)
  let check expected what =
    if o.Pdfio.pos_out () <> expected then
      fail (Printf.sprintf "%s at %i, expected %i" what (o.Pdfio.pos_out ()) expected)
  in
  let write it =
    check (real it) "object";
    Pdfwrite.output_object o wtable (itemnum it) (obj_of it)
  in
    o.Pdfio.output_string header;
    o.Pdfio.output_string lindict_string;
    check first_xref_offset "first-page xref";
    o.Pdfio.output_string first_xref_string;
    iter write part4i;
    begin match encnum, encryption with
    | Some en, Some (_, _, encdict, _) ->
        check enc_offset "encryption dictionary";
        Pdfwrite.output_object o wtable en encdict
    | _ -> ()
    end;
    check hint_offset "hint stream";
    Pdfwrite.output_object o wtable hintnum hintstream;
    iter write part6i;
    check end_of_first_page "end of first page";
    iter write main;
    begin match nullnum with
    | Some nn ->
        check null_offset "null object";
        Pdfwrite.output_object o wtable nn null_obj
    | None -> ()
    end;
    check main_xref_offset "main xref";
    o.Pdfio.output_string main_xref_string;
    check file_length "end of file"

let pdf_to_channel ?object_streams ?compress_objstm ?encrypt ?recrypt pdf ch =
  pdf_to_output
    ?object_streams ?compress_objstm ?encrypt ?recrypt pdf
    (Pdfio.output_of_channel ch)

let pdf_to_file
  ?(mk_id = true) ?object_streams ?compress_objstm ?encrypt ?recrypt pdf filename
=
  if mk_id then Pdf.change_id pdf filename;
  (* We write to a temporary file in the same directory and rename it, so that
     a failure never leaves a truncated output. We don't use
     Filename.temp_file, because it creates the file with mode 0o600: we want
     the same permissions (0o666 less umask) as Pdfwrite.pdf_to_file. *)
  let rec open_temp tries =
    let temp =
      Filename.concat
        (Filename.dirname filename)
        (Printf.sprintf ".pdflin%06x.tmp" (Random.State.bits (Random.State.make_self_init ()) land 0xFFFFFF))
    in
      try
        temp,
        open_out_gen
          [Open_wronly; Open_creat; Open_excl; Open_binary] 0o666 temp
      with Sys_error _ as e -> if tries > 0 then open_temp (tries - 1) else raise e
  in
  let temp, ch = open_temp 100 in
    begin try pdf_to_channel ?object_streams ?compress_objstm ?encrypt ?recrypt pdf ch; close_out ch with
      e -> close_out_noerr ch; (try Sys.remove temp with _ -> ()); raise e
    end;
    (* On Windows, renaming over a file which is open (for example, the input
       file, if read lazily, or a file open in a viewer) fails. In that case, we
       copy the temporary file over the target instead, as Pdfwrite does. *)
    try Sys.rename temp filename with
      Sys_error _ ->
        let copy () =
          let ic = open_in_bin temp in
            try
              let oc = open_out_bin filename in
                try
                  let buf = Bytes.create 65536 in
                  let rec loop () =
                    let n = input ic buf 0 65536 in
                      if n > 0 then (output oc buf 0 n; loop ())
                  in
                    loop ();
                    close_out oc;
                    close_in ic
                with e -> close_out_noerr oc; raise e
            with e -> close_in_noerr ic; raise e
        in
          Fun.protect ~finally:(fun () -> try Sys.remove temp with _ -> ()) copy
