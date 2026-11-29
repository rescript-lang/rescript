// A path relative to this file: the call must stay in this module, which
// warning 113 reports (checked by input.js).
@module("./helper.js") external raw: int => int = "raw"
@inline let wrapped = x => raw(x) + 1

// A package path: still inlined into other modules.
@module("node:path") external basename: string => string = "basename"
@inline let base = p => basename(p)
