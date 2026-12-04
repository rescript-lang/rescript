// The implementation declares its own x for both included signatures.
include module type of PathRefsInclIntfLib
module M: {
  include module type of PathRefsInclIntfLib
}
