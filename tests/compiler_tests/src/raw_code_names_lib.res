// Inlined by raw_code_names_test.res: the raw code, and so the word
// `n_finish`, ends up in that module's output.
@inline
let optionalFinish = (): int => %raw(`typeof n_finish === "function" ? n_finish() : 0`)
