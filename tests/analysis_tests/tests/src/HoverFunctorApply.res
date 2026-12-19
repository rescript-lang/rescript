// Applications of another file's functors, included by HoverFunctorInclude.
module Both = HoverFunctor.MakePair(HoverFunctor.IntOrd, HoverFunctor.StrOrd)
module BothAlias = Both
