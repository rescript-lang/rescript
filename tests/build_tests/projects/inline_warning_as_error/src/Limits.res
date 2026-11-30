let limit = "abc"

// Other modules can't inline this: it uses `limit`.
@inline let withLimit = x => x ++ limit
