(** Structure trees *)

(** What [trim_structure_tree] needs to know about a PDF, independent of the
    page range. *)
type trim_info

(** Calculate the [trim_info] for a PDF, for use when trimming copies of it many
    times, for example when splitting. *)
val trim_structure_tree_prepare : Pdf.t -> trim_info

(** Trim structure tree to remove parts marked as not in the page range given.
    If [info] is given, it must have been calculated from this PDF, or from one
    of which this is an unaltered copy. *)
val trim_structure_tree : ?info:trim_info -> Pdf.t -> int list -> unit

(** Renumber parent trees in a list of PDFs so as not to clash when
    subsequently merged. *)
val renumber_parent_trees : Pdf.t list -> unit

(** Merge the structure tree given the part-merged PDF and list of original
    PDFs. Returns the object number of the new structure tree, if any. If
    ?add_toplevel_document is true (default false) a PDF/UA-2-style top-level
    /Document will be added to the structure tree. *)
val merge_structure_trees : ?add_toplevel_document:bool -> Pdf.t -> Pdf.t list -> int option

(**/**)
val endpage : (Pdf.t -> int) ref
