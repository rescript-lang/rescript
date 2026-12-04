// A has the members of PathRefsTypeOfLib, but the implementation declares its
// own x, so renaming either x renames both.
module A: module type of PathRefsTypeOfLib
