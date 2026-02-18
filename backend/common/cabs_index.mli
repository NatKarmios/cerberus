open Cerb_frontend.Cabs

type t
type origin = private
  | OExpr of cabs_expression
  | OStmt of cabs_statement

val index_translation_unit : translation_unit -> translation_unit * t

val find : t -> int64 -> origin
val find_opt : t -> int64 -> origin option
