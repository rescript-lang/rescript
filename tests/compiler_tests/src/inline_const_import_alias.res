// Uses the library only through a module alias, so the import in the output
// shows that the alias is resolved.
module Alias = Inline_const_import_lib

let value = Alias.float
