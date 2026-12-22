(* Copyright (C) 2018 Hongbo Zhang, Authors of ReScript
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * In addition to the permissions granted to you by the LGPL, you may combine
 * or link a "work that uses the Library" with a publicly distributed version
 * of this file to produce a combined library or application, then distribute
 * that combined work under the terms of your choosing, with no requirement
 * to comply with the obligations normally placed on you by section 4 of the
 * LGPL version 3 (or the corresponding section of a later version of the LGPL
 * should you choose to use a later version).
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA. *)

(**
   checks
   1. variables are not bound twice
   2. all variables are of right scope
   3. no variable is assigned or bound by a [Variable] let before
      [Lam_pass_sroa], unless [after_sroa]
*)
let check ~file ~pass ~after_sroa lam =
  let defined_variables = Hash_ident.create 1000 in
  let success = ref true in
  let use (id : Ident.t) =
    if not @@ Hash_ident.mem defined_variables id then (
      Format.fprintf
        (Compiler_request_output.stderr_formatter ())
        "\n[SANITY after %s]:%s/%d used before defined in %s@." pass id.name
        id.stamp file;
      success := false)
  in
  let def (id : Ident.t) =
    if Hash_ident.mem defined_variables id then (
      Format.fprintf
        (Compiler_request_output.stderr_formatter ())
        "\n[SANITY after %s]:%s/%d bound twice in %s@." pass id.name id.stamp
        file;
      success := false)
    else Hash_ident.add defined_variables id ()
  in
  let rec check_list xs (cxt : Set_int.t) =
    List.iter (fun x -> check_staticfails x cxt) xs
  and check_list_snd : 'a. ('a * Lambda.t) list -> _ -> unit =
   fun xs cxt -> Ext_list.iter_snd xs (fun x -> check_staticfails x cxt)
  and check_cases : 'a. ('a * Lambda.t * Lambda.branch_loc) list -> _ -> unit =
   fun xs cxt ->
    match xs with
    | [] -> ()
    | (_, x, _) :: tl ->
      check_staticfails x cxt;
      check_cases tl cxt
  and check_staticfails (l : Lambda.t) (cxt : Set_int.t) =
    match l with
    | Lvar _ | Lconst _ | Lglobal_module _ -> ()
    | Lprim {args; _} -> check_list args cxt
    | Lapply {ap_func; ap_args; _} -> check_list (ap_func :: ap_args) cxt
    (* check invariant that staticfaill does not cross function/while/for loop*)
    | Lfunction {body; params = _} -> check_staticfails body Set_int.empty
    | Lwhile (e1, e2) ->
      check_staticfails e1 cxt;
      check_staticfails e2 Set_int.empty
    | Lfor (_v, e1, e2, _dir, e3) ->
      check_staticfails e1 cxt;
      check_staticfails e2 cxt;
      check_staticfails e3 Set_int.empty
    | Lfor_of (_v, e1, e2) ->
      check_staticfails e1 cxt;
      check_staticfails e2 Set_int.empty
    | Lfor_await_of (_v, e1, e2) ->
      check_staticfails e1 cxt;
      check_staticfails e2 Set_int.empty
    | Lbreak | Lcontinue -> ()
    | Llet (_str, _id, arg, body) -> check_list [arg; body] cxt
    | Lletrec (decl, body) ->
      check_list_snd decl cxt;
      check_staticfails body cxt
    | Lswitch (arg, sw) -> (
      check_staticfails arg cxt;
      check_cases sw.sw_consts cxt;
      check_cases sw.sw_blocks cxt;
      match sw.sw_failaction with
      | None -> ()
      | Some (x, _) -> check_staticfails x cxt)
    | Lstringswitch (arg, cases, default, _) -> (
      check_staticfails arg cxt;
      check_cases cases cxt;
      match default with
      | None -> ()
      | Some (x, _) -> check_staticfails x cxt)
    | Lstaticraise (i, args) ->
      if Set_int.mem i cxt then check_list args cxt
      else
        failwith (Printf.sprintf "exit %d unbound after %s in %s" i pass file)
    | Lstaticcatch (e1, (j, _vars), e2, _) ->
      check_staticfails e1 (Set_int.add j cxt);
      check_staticfails e2 cxt
    | Ltrywith (e1, _, e2) | Ltryfinally (e1, e2) ->
      check_staticfails e1 cxt;
      check_staticfails e2 cxt
    | Lifthenelse (e1, e2, e3, _) -> check_list [e1; e2; e3] cxt
    | Lsequence (e1, e2) -> check_list [e1; e2] cxt
    | Lassign (_id, e) -> check_staticfails e cxt
  in
  let rec iter_list xs = List.iter iter xs
  and iter_list_snd : 'a. ('a * Lambda.t) list -> unit =
   fun xs -> Ext_list.iter_snd xs iter
  and iter_cases : 'a. ('a * Lambda.t * Lambda.branch_loc) list -> unit =
    function
    | [] -> ()
    | (_, x, _) :: tl ->
      iter x;
      iter_cases tl
  and iter (l : Lambda.t) =
    match l with
    | Lvar id -> use id
    | Lglobal_module _ -> ()
    | Lprim {args; _} -> iter_list args
    | Lconst _ -> ()
    | Lapply {ap_func; ap_args; _} ->
      iter ap_func;
      iter_list ap_args
    | Lfunction {body; params} ->
      List.iter def params;
      iter body
    | Llet (kind, id, arg, body) ->
      (* Only [Lam_pass_sroa] makes [Variable] lets, for the variables it
         assigns. *)
      if kind = Variable && not after_sroa then (
        Format.fprintf
          (Compiler_request_output.stderr_formatter ())
          "\n[SANITY after %s]:%s/%d bound as a variable before sroa in %s@."
          pass id.name id.stamp file;
        success := false);
      iter arg;
      def id;
      iter body
    | Lletrec (decl, body) ->
      Ext_list.iter_fst decl def;
      iter_list_snd decl;
      iter body
    | Lswitch (arg, sw) ->
      iter arg;
      iter_cases sw.sw_consts;
      iter_cases sw.sw_blocks;
      (match sw.sw_failaction with
      | None -> ()
      | Some (x, _) -> iter x);
      assert (
        not (sw.sw_failaction <> None && sw.sw_consts_full && sw.sw_blocks_full))
    | Lstringswitch (arg, cases, default, _) -> (
      iter arg;
      iter_cases cases;
      match default with
      | None -> ()
      | Some (x, _) -> iter x)
    | Lstaticraise (_i, args) -> iter_list args
    | Lstaticcatch (e1, (_, vars), e2, _) ->
      iter e1;
      List.iter def vars;
      iter e2
    | Ltrywith (e1, exn, e2) ->
      iter e1;
      def exn;
      iter e2
    | Ltryfinally (e1, e2) ->
      iter e1;
      iter e2
    | Lifthenelse (e1, e2, e3, _) ->
      iter e1;
      iter e2;
      iter e3
    | Lsequence (e1, e2) ->
      iter e1;
      iter e2
    | Lbreak | Lcontinue -> ()
    | Lwhile (e1, e2) ->
      iter e1;
      iter e2
    | Lfor (v, e1, e2, _dir, e3) ->
      iter e1;
      iter e2;
      def v;
      iter e3
    | Lfor_of (v, e1, e2) ->
      iter e1;
      def v;
      iter e2
    | Lfor_await_of (v, e1, e2) ->
      iter e1;
      def v;
      iter e2
    | Lassign (id, e) ->
      (* Only [Lam_pass_sroa] makes assignments. The passes before it rely
         on there being none, so a variable keeps the value it is bound to. *)
      if not after_sroa then (
        Format.fprintf
          (Compiler_request_output.stderr_formatter ())
          "\n[SANITY after %s]:%s/%d assigned before sroa in %s@." pass id.name
          id.stamp file;
        success := false);
      use id;
      iter e
  in
  check_staticfails lam Set_int.empty;
  iter lam;
  assert !success;
  lam
