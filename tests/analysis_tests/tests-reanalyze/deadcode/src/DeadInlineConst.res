// @inline constants are values of their module, like a `let`
@inline let usedConst = 1

@inline let unusedConst = 2

@live let useConst = usedConst + 1
