(** Name and Number Trees *)
 
(** {2 Name trees} *)

(** Read a name tree as a flat (key, value) list, sorted by key. *)
val read_name_tree : Pdf.t -> Pdf.pdfobject -> (string * Pdf.pdfobject) list

(** Build a name tree from a flat (key, value) list, in any order. *)
val build_name_tree : Pdf.t -> (string * Pdf.pdfobject) list -> Pdf.pdfobject

(** Merge name trees, assuming no duplicate keys. *) 
val merge_name_trees_no_clash : Pdf.t -> Pdf.pdfobject list -> Pdf.pdfobject

(** {2 Number trees} *)

(** Read a number tree as a flat (key, value) list, sorted by key. *)
val read_number_tree : Pdf.t -> Pdf.pdfobject -> (int * Pdf.pdfobject) list

(** Build a number tree from a flat (key, value) list, in any order. *)
val build_number_tree : Pdf.t -> (int * Pdf.pdfobject) list -> Pdf.pdfobject

(** Merge number trees, assuming no duplicate keys. *) 
val merge_number_trees_no_clash : Pdf.t -> Pdf.pdfobject list -> Pdf.pdfobject
