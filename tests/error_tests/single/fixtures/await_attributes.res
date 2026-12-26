// The attribute turns the warning off for the first `await` only
let f = async (p: promise<int>) =>
  @warning("-26")
  await {
    let unused = 1
    p
  }

let g = async (p: promise<int>) =>
  await {
    let unused = 1
    p
  }
