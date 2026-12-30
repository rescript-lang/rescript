type expectation

val collect : (unit -> 'a) -> 'a * expectation list

val record : call_loc:Location.t -> attribute_loc:Location.t -> unit

type t

val create : expectation list -> t

val lowered : t -> Location.t -> loop:bool -> unit

val report : t -> unit
