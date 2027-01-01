let card = (~size=1, ()) => size

let f = async (size: promise<option<int>>) => card(~size=await /* loading */ size, ())
