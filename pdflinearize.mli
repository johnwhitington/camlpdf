(** Writing linearized PDF files (ISO 32000-1:2008, Annex F)

A linearized ("Fast Web View") file can be displayed a page at a time as it
arrives over a network, given a viewer which uses HTTP range requests.

By default, objects are written individually, with classic cross-reference
tables. With [~object_streams:true], objects other than pages and streams are
gathered into object streams (new ones: those in the input are not kept), each
holding objects from a single part of the linearized file, and
cross-reference streams are used. The PDF version is then raised to 1.5 if
necessary. As for {!Pdfwrite.pdf_to_file_options}, [~compress_objstm:false]
leaves the object streams uncompressed. Only objects reachable from the trailer are written.

The output may be encrypted, either with new encryption ([?encrypt], as for
{!Pdfwrite.pdf_to_file_options}) or by re-encrypting a document which was
decrypted on reading, with the same password and parameters ([?recrypt], the
user or owner password). The document given must not itself be encrypted.

All functions raise [Pdf.PDFError] if the document cannot be linearized, for
example because it is encrypted, has no pages, or has a malformed page tree.
In that case, nothing has been written if the output was a file name; for
outputs and channels, partial output may have been written. *)

(** Write a linearized PDF to an output, which must be at position zero. Stream
data is loaded into memory. The document is otherwise unaltered. *)
val pdf_to_output :
  ?object_streams:bool -> ?compress_objstm:bool ->
  ?encrypt:Pdfwrite.encryption -> ?recrypt:string ->
  Pdf.t -> Pdfio.output -> unit

(** Write a linearized PDF to a channel, which must be at position zero. *)
val pdf_to_channel :
  ?object_streams:bool -> ?compress_objstm:bool ->
  ?encrypt:Pdfwrite.encryption -> ?recrypt:string ->
  Pdf.t -> out_channel -> unit

(** Write a linearized PDF to a named file. If [mk_id] is true (the default), a
new /ID is generated, as for {!Pdfwrite.pdf_to_file_options}. When
re-encrypting, the first element of the /ID is kept, since the encryption key
depends on it. *)
val pdf_to_file :
  ?mk_id:bool -> ?object_streams:bool -> ?compress_objstm:bool ->
  ?encrypt:Pdfwrite.encryption -> ?recrypt:string -> Pdf.t -> string -> unit
