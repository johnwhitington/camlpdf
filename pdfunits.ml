type t = PdfPoint | Inch | Centimetre | Millimetre

(* One inch is exactly 72 points and exactly 2.54 centimetres. All conversions
   are derived from these two definitions. *)
let points x = function
  | PdfPoint -> x
  | Inch -> x *. 72.
  | Centimetre -> x *. 72. /. 2.54
  | Millimetre -> x *. 72. /. 25.4

let inches x = function
  | Inch -> x
  | PdfPoint -> x /. 72.
  | Centimetre -> x /. 2.54
  | Millimetre -> x /. 25.4

let centimetres x = function
  | Centimetre -> x
  | Inch -> x *. 2.54
  | Millimetre -> x /. 10.
  | PdfPoint -> x *. 2.54 /. 72.

let millimetres x = function
  | Millimetre -> x
  | Inch -> x *. 25.4
  | Centimetre -> x *. 10.
  | PdfPoint -> x *. 25.4 /. 72.
