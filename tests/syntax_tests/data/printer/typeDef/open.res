type t = ..
type t =  private ..
type t<'a, 'b> = ..
type t<'a, 'b> = private ..

type t = ..
  constraint 't = ('s, 'a) => 'sub

// re-exported types keep the type they re-export
type e = exn = ..
type t<'a> = M.t<'a> = ..
type t = M.t = private ..
type t = /* before */ exn /* after */ = ..
type rec t = exn = ..
type r = M.r = {}
