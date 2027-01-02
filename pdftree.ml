open Pdfutil

(* Name trees and number trees have the same structure. They differ only in the
   dictionary entry holding the (key, value) pairs (/Names or /Nums), and in
   the type of the keys (strings or integers). *)

(* Read the (key, value) pairs in a tree, in the order they are found. *)
let rec read_pairs pdf entry tree =
  let pairs =
    match Pdf.lookup_direct pdf entry tree with
    | Some (Pdf.Array elts) when odd (length elts) ->
        Pdfe.log (Printf.sprintf "Bad %s array. Will be read as empty\n" entry);
        []
    | Some (Pdf.Array elts) -> pairs_of_list elts
    | _ -> []
  in
    match Pdf.lookup_direct pdf "/Kids" tree with
    | Some (Pdf.Array kids) -> pairs @ flatten (map (read_pairs pdf entry) kids)
    | _ -> pairs

(* A malformed PDF with duplicate keys will cause problems e.g in merging. We
   remove them. The input must be sorted, so that a malformed un-ordered tree
   has all its duplicates removed. *)
let rec remove_duplicates = function
  | (k, _)::((k', _)::_ as t) when k = k' -> remove_duplicates t
  | h::t -> h::remove_duplicates t
  | [] -> []

(* [read_key] raises Exit if the key is of the wrong type. *)
let read_tree pdf entry read_key tree =
  match map (fun (k, v) -> (read_key k, v)) (read_pairs pdf entry tree) with
  | pairs -> remove_duplicates (sort compare pairs)
  | exception Exit ->
      Pdfe.log (Printf.sprintf "Pdftree: skipping malformed %s tree\n" entry);
      []

let read_name_tree pdf tree =
  read_tree pdf "/Names" (function Pdf.String s -> s | _ -> raise Exit) tree

let read_number_tree pdf tree =
  read_tree pdf "/Nums" (function Pdf.Integer i -> i | _ -> raise Exit) tree

(* The maximum number of (key, value) pairs in a node. *)
let maxsize = 10

(* If there are few enough pairs, the root holds them. Otherwise, the root has
   as many leaves as are needed. All nodes but the root require /Limits. *)
let build_tree pdf entry write_key pairs =
  let node pairs =
    (entry, Pdf.Array (flatten (map (fun (k, v) -> [write_key k; v]) pairs)))
  in
  let leaf pairs =
    let limits = [write_key (fst (hd pairs)); write_key (fst (last pairs))] in
      Pdf.Indirect (Pdf.addobj pdf (Pdf.Dictionary [node pairs; ("/Limits", Pdf.Array limits)]))
  in
  let pairs = sort compare pairs in
    if length pairs <= maxsize
      then Pdf.Dictionary [node pairs]
      else Pdf.Dictionary [("/Kids", Pdf.Array (map leaf (splitinto maxsize pairs)))]

let build_name_tree pdf pairs =
  build_tree pdf "/Names" (fun s -> Pdf.String s) pairs

let build_number_tree pdf pairs =
  build_tree pdf "/Nums" (fun i -> Pdf.Integer i) pairs

let merge_name_trees_no_clash pdf trees =
  build_name_tree pdf (flatten (map (read_name_tree pdf) trees))

let merge_number_trees_no_clash pdf trees =
  build_number_tree pdf (flatten (map (read_number_tree pdf) trees))
