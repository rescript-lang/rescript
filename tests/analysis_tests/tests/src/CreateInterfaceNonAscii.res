// ^int

type t = {@as("héllo wörld") a: int, b: string}

type u =
  | A
  | @as("äöü") Q

/* é */ @tag("kïnd") type v = V({@as("ü") x: int})

type w = {@as("🎉") party: int}
