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
(* Adapted for Javascript backend : Hongbo Zhang,  *)

type read = Pending | Before_effects | After_effects

type used_info = {
  mutable times: int;
  mutable captured: bool;
  mutable read: read;
}

type occ_tbl = used_info Hash_ident.t

val dummy_info : unit -> used_info

val collect_occurs : Lambda.t -> occ_tbl
