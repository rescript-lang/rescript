(***********************************************************************)
(*                                                                     *)
(*                                OCaml                                *)
(*                                                                     *)
(*            Xavier Leroy, projet Cristal, INRIA Rocquencourt         *)
(*                                                                     *)
(*  Copyright 1996 Institut National de Recherche en Informatique et   *)
(*  en Automatique.  All rights reserved.  This file is distributed    *)
(*  under the terms of the Q Public License version 1.0.               *)
(*                                                                     *)
(***********************************************************************)
(* Adapted for Javascript backend: Hongbo Zhang                        *)

val simplify_lets : Lambda.t -> Lambda.t
(** Reduce immediately applied functions, remove dead bindings and inline
    aliases. [Lam_pass_count] counts uses after the same reductions and dead
    code removal. Only a single, uncaptured use can take over a read of the
    store, and only when it precedes any intervening effects. *)
