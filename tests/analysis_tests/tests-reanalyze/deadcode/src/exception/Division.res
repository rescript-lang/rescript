let divByLiteral = (x: int) => x / 10

let modByLiteral = (x: int) => mod(x, 10)

let divByNegativeLiteral = (x: int) => x / -1

let divBigIntByLiteral = (x: bigint) => x / 2n

let divFloatByLiteral = (x: float) => x / 2.

let divByVariable = (x: int, y: int) => x / y

let modByVariable = (x: int, y: int) => mod(x, y)

let divByZero = (x: int) => x / 0

let modByZero = (x: int) => mod(x, 0)

let divBigIntByZero = (x: bigint) => x / 0n

let remByVariable = (x: int, y: int) => x % y

let remByLiteral = (x: int) => x % 10

let intModByVariable = (x, y) => Int.mod(x, y)

let intModByLiteral = x => Int.mod(x, 10)

let bigIntDivByVariable = (x, y) => BigInt.div(x, y)

let bigIntModByVariable = (x, y) => BigInt.mod(x, y)

let bigIntModByLiteral = x => BigInt.mod(x, 10n)

let divFloatByVariable = (x: float, y) => x / y

let modFloatByVariable = (x: float, y) => mod(x, y)

let floatModByVariable = (x, y) => Float.mod(x, y)
