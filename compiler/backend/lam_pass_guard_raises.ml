let rec guard_raises (lam : Lambda.t) : Lambda.t =
  match lam with
  | Lifthenelse (a, (Lprim {primitive = Praise} as b), c, {if_loc; then_loc})
    -> (
    match c with
    (* A constant alternative is already as flat as it gets. *)
    | Lconst _ -> Lambda_traverse.shallow_map_sharing guard_raises lam
    | _ ->
      Lambda.seq
        (Lambda.if_ ~loc:if_loc ~then_loc (guard_raises a) b Lambda.lambda_unit)
        (guard_raises c))
  | _ -> Lambda_traverse.shallow_map_sharing guard_raises lam
