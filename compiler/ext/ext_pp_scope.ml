(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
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

(* Stamps seen for one mangled name, each mapped to its printed name.
   [next] is the first suffix to try; every suffix below it is assigned or
   was already taken when skipped. *)
type stamps = {next: int; stamps: string Map_int.t}

(* [used] holds every printed name in scope. Identifiers may contain [$], so
   a suffixed name like [x$1] can equal another identifier's mangled name;
   new names are checked against [used] instead of being assumed fresh.
   [reserved] holds the raw JS names the program refers to (see {!reserve}),
   which a suffixed name must not capture. *)
type t = {
  names: stamps Map_string.t;
  used: Set_string.t;
  reserved: Set_string.t;
}

let empty : t =
  {
    names = Map_string.empty;
    used = Set_string.empty;
    reserved = Set_string.empty;
  }

let reserve (cxt : t) (reserved : Set_string.t) : t = {cxt with reserved}

let rec print fmt (v : t) =
  Format.fprintf fmt "@[<v>{";
  Map_string.iter v.names (fun k m ->
      Format.fprintf fmt "%s: @[%a@],@ " k print_stamps m);
  Format.fprintf fmt "}@]"

and print_stamps fmt {stamps} =
  Map_int.iter stamps (fun k v -> Format.fprintf fmt "%d - %s" k v)

(* [shadow_checked] says whether [Js_pass_external_shadow] saw the binding.
   If it did, any reference to a raw name in its scope was already rewritten
   to [globalThis.x], so it may take a reserved name unsuffixed. A binding the
   printer introduces itself was not seen, so it must avoid every reserved
   name. *)
let add_ident ~shadow_checked ~mangled:name (stamp : int) (cxt : t) : string * t
    =
  let {next; stamps} =
    match Map_string.find_opt cxt.names name with
    | None -> {next = 0; stamps = Map_int.empty}
    | Some s -> s
  in
  match Map_int.find_opt stamps stamp with
  | Some str -> (str, cxt)
  | None ->
    let rec pick i =
      let str = if i = 0 then name else Printf.sprintf "%s$%d" name i in
      if
        Set_string.mem cxt.used str
        || ((i > 0 || not shadow_checked) && Set_string.mem cxt.reserved str)
      then pick (i + 1)
      else (i, str)
    in
    let i, str = pick next in
    ( str,
      {
        names =
          Map_string.add cxt.names name
            {next = i + 1; stamps = Map_int.add stamps stamp str};
        used = Set_string.add cxt.used str;
        reserved = cxt.reserved;
      } )

(**
   same as {!Js_dump.ident} except it generates a string instead of doing the printing
   For fast/debug mode, we can generate the name as 
       [Printf.sprintf "%s$%d" name id.stamp] which is 
       not relevant to the context       

   Attention: 
   - $$Array.length, due to the fact that global module is 
       always printed in the begining(via imports), so you get a gurantee, 
       (global modules will not be printed as [List$1]) 

       However, this means we loose the ability of dynamic loading, is it a big 
       deal? we can fix this by a scanning first, since we already know which 
       modules are global

       check [test/test_global_print.ml] for regression
   - collision
      It is obvious that for the same identifier that they 
      print the same name.

      It also needs to be hold that for two different identifiers,  
      they print different names:
   - This happens when they escape to the same name and 
        share the  same stamp
      So the key has to be mangled name  + stamp
      otherwise, if two identifier happens to have same mangled name,
      if we use the original name as key, they can have same id (like 0).
      then it caused a collision

      Here we can guarantee that if mangled name and stamp are not all the same
      they can not have a collision

*)
let str_of_ident_checked ~shadow_checked (cxt : t) (id : Ident.t) : string * t =
  if Ext_ident.is_js id then (* reserved by compiler *)
    (id.name, cxt)
  else
    let id_name = id.name in
    let name = Ext_ident.convert id_name in
    add_ident ~shadow_checked ~mangled:name id.stamp cxt

let str_of_ident cxt id = str_of_ident_checked ~shadow_checked:true cxt id

let ident (cxt : t) f (id : Ident.t) : t =
  let str, cxt = str_of_ident cxt id in
  Ext_pp.string f str;
  cxt

let printer_ident (cxt : t) f (id : Ident.t) : t =
  let str, cxt = str_of_ident_checked ~shadow_checked:false cxt id in
  Ext_pp.string f str;
  cxt

let merge (cxt : t) (set : Set_ident.t) =
  Set_ident.fold set cxt (fun ident acc ->
      snd
        (add_ident ~shadow_checked:true
           ~mangled:(Ext_ident.convert ident.name)
           ident.stamp acc))

(* Assume that all idents are already in [scope]
   so both [param/0] and [param/1] are in idents, we don't need
   update twice,  once is enough
*)
let sub_scope (scope : t) (idents : Set_ident.t) : t =
  Set_ident.fold idents {empty with reserved = scope.reserved}
    (fun {name} acc ->
      let mangled = Ext_ident.convert name in
      match Map_string.find_exn scope.names mangled with
      | exception Not_found -> assert false
      | stamps ->
        if Map_string.mem acc.names mangled then acc
        else
          {
            acc with
            names = Map_string.add acc.names mangled stamps;
            used =
              Map_int.fold stamps.stamps acc.used (fun _ str used ->
                  Set_string.add used str);
          })
