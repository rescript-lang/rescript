(** The compilation units whose [@inline] constants the translated code uses.

    A use is replaced by the literal, so the Lambda no longer names the unit,
    but the backend still imports it when it has side effects. A use in code
    that translation drops must not count, as the Lambda of any other value
    dropped there would not name its unit either. Code that is dropped is
    therefore translated under {!collect} and the result discarded. A match
    case, which the match compiler may drop later, is collected too, and its
    units are {!add}ed where the case is kept. *)

val add : Ident.t list -> unit
(** Records units as used by the code being translated: for the innermost
    {!collect} that is running. *)

val collect : (unit -> 'a) -> 'a * Ident.t list
(** Runs the function and returns the units it added, without repetitions,
    instead of adding them. *)

val same : Ident.t list -> Ident.t list -> bool
(** Whether two results of {!collect} hold the same units. *)
