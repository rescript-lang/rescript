type t

val create : Location.t -> t option
(** Capture the warning scope at the decorator. *)

val warn : t option -> unit
(** Report once per source annotation, shared by all inlined copies. *)
