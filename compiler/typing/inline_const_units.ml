(* Without repetitions, so that the lists stay as short as the number of
   units a file uses such constants of. [same] relies on it. *)
let key = Request_local.new_key (fun () -> ref [])

let mem units unit = List.exists (Ident.same unit) units

let add units =
  let recorded = Request_local.get key in
  List.iter
    (fun unit -> if not (mem !recorded unit) then recorded := unit :: !recorded)
    units

let collect f =
  let recorded = Request_local.get key in
  let outer = !recorded in
  recorded := [];
  (* Not [Fun.protect]: its closure keeps [f] alive until [f] returns, and with
     it the typed tree [f] captured. A minor collection in between then copies
     the tree. *)
  match f () with
  | result ->
    let units = !recorded in
    recorded := outer;
    (result, units)
  | exception e ->
    recorded := outer;
    raise e

let same units1 units2 =
  List.compare_lengths units1 units2 = 0 && List.for_all (mem units2) units1
