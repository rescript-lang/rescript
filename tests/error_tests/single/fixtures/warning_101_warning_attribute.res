// [@warning] applies to the item it is on.
@warning("-101") let onLet = @as("y") 2
let onExpression = @as("y") @warning("-101") 2
@warning("-101") type onType = {field: @as("y") int}
let reportedAfterItem = @as("y") 2

module OnModule = {
  // [@@warning] applies to the rest of its module.
  let reportedBefore = @as("y") 2
  @@warning("-101")
  let after = @as("y") 2
}

let reportedAfterModule = @as("y") 2

@warning("-101")
module OnBinding = {
  let inside = @as("y") 2
}

module type S = {
  @@warning("-101")
  type t = @as("y") int
}

type onConstructor = | @warning("-101") A(@as("y") int) | B
type onRecordField = {@warning("-101") x: @as("y") int}
type onObjectField = {@warning("-101") "x": @as("y") int}
type onVariantTag = [@warning("-101") #A(@as("y") int) | #B]
type onParameter = (@warning("-101") ~x: @as("y") int) => int
type reportedOnParameter = (@warning("-101") ~x: int, ~y: @as("y") int) => int
type reportedOnTag = [#A(@as("y") int) | @warning("-101") #B(@as("y") int)]
type reportedOnField = {"x": @as("y") int}

@@warning("-101")
let last = @as("y") 2
