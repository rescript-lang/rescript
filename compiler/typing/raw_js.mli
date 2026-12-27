(** The JavaScript of [%raw], [%ffi], [%%raw] and regular expression literals.
    It is parsed once, both to warn about its syntax errors and to classify
    it. *)

type source
(** JavaScript code and where it is written *)

val of_raw_source : Parsetree.raw_source -> source

val of_payload : Parsetree.payload -> source option
(** The payload of a [raw] or [ffi] extension that the parser did not turn into
    a node, or [None] if it is not a string *)

val expression : source -> Js_raw_info.t * int option
(** With the number of parameters if the code is a function, also when it has
    syntax errors *)

val regexp : loc:Location.t -> pattern:string -> flags:string -> Js_raw_info.t

val statements : source -> Js_raw_info.t
