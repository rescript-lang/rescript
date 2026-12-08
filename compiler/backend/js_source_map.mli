type t

val make :
  generated_file:string -> source_root:string -> sources_content:bool -> t

val with_builder : t -> (unit -> 'a) -> 'a

val enabled : unit -> bool

val is_active : unit -> bool

val source_loc_of_loc : Location.t -> Location.t option

val mark_source_loc : Ext_pp.t -> Location.t option -> unit

val mark_source_loc_end : Ext_pp.t -> Location.t option -> unit

val json : t -> string

val linked_comment : map_file:string -> string

val inline_comment : json:string -> string
