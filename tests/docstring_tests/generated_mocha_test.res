open Mocha
@@warning("-32-34-60-37-109-3-44")

describe("Belt_Array", () => {
  test("blit", () => {
    module Test = {
      let v1 = [10, 11, 12, 13, 14, 15, 16, 17]
      let v2 = [20, 21, 22, 23, 24, 25, 26, 27]

      Belt.Array.blit(~src=v1, ~srcOffset=4, ~dst=v2, ~dstOffset=2, ~len=3)
      assertEqual(v2, [20, 21, 14, 15, 16, 25, 26, 27])

      Belt.Array.blit(~src=v1, ~srcOffset=4, ~dst=v1, ~dstOffset=2, ~len=3)
      assertEqual(v1, [10, 11, 14, 15, 16, 15, 16, 17])
    }
    ()
  })
  test("cmp", () => {
    module Test = {
      assertEqual(Belt.Array.cmp([1, 3, 5], [1, 4, 2], (a, b) => compare(a, b)), -1)

      assertEqual(Belt.Array.cmp([1, 3, 5], [1, 2, 3], (a, b) => compare(a, b)), 1)

      assertEqual(Belt.Array.cmp([1, 3, 5], [1, 3, 5], (a, b) => compare(a, b)), 0)
    }
    ()
  })
  test("concat", () => {
    module Test = {
      assertEqual(Belt.Array.concat([1, 2, 3], [4, 5]), [1, 2, 3, 4, 5])

      assertEqual(Belt.Array.concat([], ["a", "b", "c"]), ["a", "b", "c"])
    }
    ()
  })
  test("concatMany", () => {
    module Test = {
      assertEqual(Belt.Array.concatMany([[1, 2, 3], [4, 5, 6], [7, 8]]), [1, 2, 3, 4, 5, 6, 7, 8])
    }
    ()
  })
  test("eq", () => {
    module Test = {
      assertEqual(
        Belt.Array.eq([1, 2, 3], [-1, -2, -3], (a, b) => Math.Int.abs(a) == Math.Int.abs(b)),
        true,
      )
    }
    ()
  })
  test("every", () => {
    module Test = {
      assertEqual(Belt.Array.every([1, 3, 5], x => mod(x, 2) == 1), true)

      assertEqual(Belt.Array.every([1, -3, 5], x => x > 0), false)
    }
    ()
  })
  test("every2", () => {
    module Test = {
      assertEqual(Belt.Array.every2([1, 2, 3], [0, 1], (a, b) => a > b), true)

      assertEqual(Belt.Array.every2([], [1], (x, y) => x > y), true)

      assertEqual(Belt.Array.every2([2, 3], [1], (x, y) => x > y), true)

      assertEqual(Belt.Array.every2([0, 1], [5, 0], (x, y) => x > y), false)
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let arr = Belt.Array.makeBy(5, i => i)

      Belt.Array.fill(arr, ~offset=2, ~len=2, 9)

      assertEqual(arr, [0, 1, 9, 9, 4])

      Belt.Array.fill(arr, ~offset=7, ~len=2, 8)

      assertEqual(arr, [0, 1, 9, 9, 4])
    }
    ()
  })
  test("flatMap", () => {
    module Test = {
      assertEqual(Belt.Array.flatMap([1, 2], x => [x + 10, x + 20]), [11, 21, 12, 22])
    }
    ()
  })
  test("forEach", () => {
    module Test = {
      Belt.Array.forEach(["a", "b", "c"], x => Console.log("Item: " ++ x))

      /*
  prints:
  Item: a
  Item: b
  Item: c
*/
      let total = ref(0)

      Belt.Array.forEach([1, 2, 3, 4], x => total := total.contents + x)

      assertEqual(total.contents, 1 + 2 + 3 + 4)
    }
    ()
  })
  test("forEachWithIndex", () => {
    module Test = {
      Belt.Array.forEachWithIndex(
        ["a", "b", "c"],
        (i, x) => Console.log("Item " ++ Belt.Int.toString(i) ++ " is " ++ x),
      )

      /*
  prints:
  Item 0 is a
  Item 1 is b
  Item 2 is cc
*/
      let total = ref(0)

      Belt.Array.forEachWithIndex([10, 11, 12, 13], (i, x) => total := total.contents + x + i)

      assertEqual(total.contents, 0 + 10 + 1 + 11 + 2 + 12 + 3 + 13)
    }
    ()
  })
  test("get", () => {
    module Test = {
      assertEqual(Belt.Array.get(["a", "b", "c"], 0), Some("a"))
      assertEqual(Belt.Array.get(["a", "b", "c"], 3), None)
      assertEqual(Belt.Array.get(["a", "b", "c"], -1), None)
    }
    ()
  })
  test("getBy", () => {
    module Test = {
      assertEqual(Belt.Array.getBy([1, 4, 3, 2], x => mod(x, 2) == 0), Some(4))
      assertEqual(Belt.Array.getBy([15, 13, 11], x => mod(x, 2) == 0), None)
    }
    ()
  })
  test("getIndexBy", () => {
    module Test = {
      assertEqual(Belt.Array.getIndexBy([1, 4, 3, 2], x => mod(x, 2) == 0), Some(1))
      assertEqual(Belt.Array.getIndexBy([15, 13, 11], x => mod(x, 2) == 0), None)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      assertEqual(Belt.Array.joinWith([0, 1], ", ", x => Int.toString(x)), "0, 1")
      assertEqual(Belt.Array.joinWith([], " ", x => Int.toString(x)), "")
      assertEqual(Belt.Array.joinWith([1], " ", x => Int.toString(x)), "1")
    }
    ()
  })
  test("keepMap", () => {
    module Test = {
      assertEqual(
        Belt.Array.keepMap(
          [1, 2, 3],
          x =>
            if mod(x, 2) == 0 {
              Some(x)
            } else {
              None
            },
        ),
        [2],
      )
    }
    ()
  })
  test("keepWithIndex", () => {
    module Test = {
      assertEqual(Belt.Array.keepWithIndex([1, 2, 3], (_x, i) => i == 1), [2])
    }
    ()
  })
  test("length", () => {
    module Test = {
      assertEqual(Belt.Array.length(["test"]), 1)
    }
    ()
  })
  test("makeBy", () => {
    module Test = {
      assertEqual(Belt.Array.makeBy(5, i => i), [0, 1, 2, 3, 4])

      assertEqual(Belt.Array.makeBy(5, i => i * i), [0, 1, 4, 9, 16])
    }
    ()
  })
  test("makeUninitialized", () => {
    module Test = {
      let arr: array<undefined<string>> = Belt.Array.makeUninitialized(5)

      assertEqual(Type.typeof(Belt.Array.getExn(arr, 0)), #undefined)
    }
    ()
  })
  test("makeUninitializedUnsafe", () => {
    module Test = {
      let arr = Belt.Array.makeUninitializedUnsafe(5)

      Console.log(Belt.Array.getExn(arr, 0)) // undefined

      Belt.Array.setExn(arr, 0, "example")

      assertEqual(Belt.Array.getExn(arr, 0), "example")
    }
    ()
  })
  test("map", () => {
    module Test = {
      assertEqual(Belt.Array.map([1, 2], x => x + 1), [2, 3])
    }
    ()
  })
  test("mapWithIndex", () => {
    module Test = {
      assertEqual(Belt.Array.mapWithIndex([1, 2, 3], (i, x) => i + x), [0 + 1, 1 + 2, 2 + 3])
    }
    ()
  })
  test("partition", () => {
    module Test = {
      assertEqual(Belt.Array.partition([1, 2, 3, 4, 5], x => mod(x, 2) == 0), ([2, 4], [1, 3, 5]))

      assertEqual(Belt.Array.partition([1, 2, 3, 4, 5], x => mod(x, 2) != 0), ([1, 3, 5], [2, 4]))
    }
    ()
  })
  test("range", () => {
    module Test = {
      assertEqual(Belt.Array.range(0, 3), [0, 1, 2, 3])

      assertEqual(Belt.Array.range(3, 0), [])

      assertEqual(Belt.Array.range(3, 3), [3])
    }
    ()
  })
  test("rangeBy", () => {
    module Test = {
      assertEqual(Belt.Array.rangeBy(0, 10, ~step=3), [0, 3, 6, 9])

      assertEqual(Belt.Array.rangeBy(0, 12, ~step=3), [0, 3, 6, 9, 12])

      assertEqual(Belt.Array.rangeBy(33, 0, ~step=1), [])

      assertEqual(Belt.Array.rangeBy(33, 0, ~step=-1), [])

      assertEqual(Belt.Array.rangeBy(3, 12, ~step=-1), [])

      assertEqual(Belt.Array.rangeBy(3, 3, ~step=0), [])

      assertEqual(Belt.Array.rangeBy(3, 3, ~step=1), [3])
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      assertEqual(Belt.Array.reduce([2, 3, 4], 1, (a, b) => a + b), 10)

      assertEqual(Belt.Array.reduce(["a", "b", "c", "d"], "", (a, b) => a ++ b), "abcd")
    }
    ()
  })
  test("reduceReverse", () => {
    module Test = {
      assertEqual(Belt.Array.reduceReverse(["a", "b", "c", "d"], "", (a, b) => a ++ b), "dcba")
    }
    ()
  })
  test("reduceReverse2", () => {
    module Test = {
      assertEqual(Belt.Array.reduceReverse2([1, 2, 3], [1, 2], 0, (acc, x, y) => acc + x + y), 6)
    }
    ()
  })
  test("reduceWithIndex", () => {
    module Test = {
      assertEqual(Belt.Array.reduceWithIndex([1, 2, 3, 4], 0, (acc, x, i) => acc + x + i), 16)
    }
    ()
  })
  test("reverse", () => {
    module Test = {
      assertEqual(Belt.Array.reverse([10, 11, 12, 13, 14]), [14, 13, 12, 11, 10])
    }
    ()
  })
  test("reverseInPlace", () => {
    module Test = {
      let arr = [10, 11, 12, 13, 14]

      let () = Belt.Array.reverseInPlace(arr)

      assertEqual(arr, [14, 13, 12, 11, 10])
    }
    ()
  })
  test("slice", () => {
    module Test = {
      assertEqual(Belt.Array.slice([10, 11, 12, 13, 14, 15, 16], ~offset=2, ~len=3), [12, 13, 14])

      assertEqual(Belt.Array.slice([10, 11, 12, 13, 14, 15, 16], ~offset=-4, ~len=3), [13, 14, 15])

      assertEqual(Belt.Array.slice([10, 11, 12, 13, 14, 15, 16], ~offset=4, ~len=9), [14, 15, 16])
    }
    ()
  })
  test("sliceToEnd", () => {
    module Test = {
      assertEqual(Belt.Array.sliceToEnd([10, 11, 12, 13, 14, 15, 16], 2), [12, 13, 14, 15, 16])

      assertEqual(Belt.Array.sliceToEnd([10, 11, 12, 13, 14, 15, 16], -4), [13, 14, 15, 16])
    }
    ()
  })
  test("some", () => {
    module Test = {
      assertEqual(Belt.Array.some([2, 3, 4], x => mod(x, 2) == 1), true)

      assertEqual(Belt.Array.some([-1, -3, -5], x => x > 0), false)
    }
    ()
  })
  test("some2", () => {
    module Test = {
      assertEqual(Belt.Array.some2([0, 2], [1, 0, 3], (a, b) => a > b), true)

      assertEqual(Belt.Array.some2([], [1], (x, y) => x > y), false)

      assertEqual(Belt.Array.some2([2, 3], [1, 4], (x, y) => x > y), true)
    }
    ()
  })
  test("truncateToLengthUnsafe", () => {
    module Test = {
      let arr = ["ant", "bee", "cat", "dog", "elk"]

      Belt.Array.truncateToLengthUnsafe(arr, 3)

      assertEqual(arr, ["ant", "bee", "cat"])
    }
    ()
  })
  test("unzip", () => {
    module Test = {
      assertEqual(Belt.Array.unzip([(1, 2), (3, 4)]), ([1, 3], [2, 4]))

      assertEqual(Belt.Array.unzip([(1, 2), (3, 4), (5, 6), (7, 8)]), ([1, 3, 5, 7], [2, 4, 6, 8]))
    }
    ()
  })
  test("zip", () => {
    module Test = {
      assertEqual(Belt.Array.zip([1, 2], [3, 4, 5]), [(1, 3), (2, 4)])
    }
    ()
  })
  test("zipBy", () => {
    module Test = {
      assertEqual(Belt.Array.zipBy([1, 2, 3], [4, 5], (a, b) => 2 * a + b), [6, 9])
    }
    ()
  })
})

describe("Belt_Float", () => {
  test("*", () => {
    module Test = {
      open Belt.Float
      assertEqual(2.0 * 2.0, 4.0)
    }
    ()
  })
  test("+", () => {
    module Test = {
      open Belt.Float
      assertEqual(2.0 + 2.0, 4.0)
    }
    ()
  })
  test("-", () => {
    module Test = {
      open Belt.Float
      assertEqual(2.0 - 1.0, 1.0)
    }
    ()
  })
  test("/", () => {
    module Test = {
      open Belt.Float
      assertEqual(4.0 / 2.0, 2.0)
    }
    ()
  })
  test("fromInt", () => {
    module Test = {
      assertEqual(Belt.Float.fromInt(1), 1.0)
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(Belt.Float.fromString("1.0"), Some(1.0))
    }
    ()
  })
  test("toInt", () => {
    module Test = {
      assertEqual(Belt.Float.toInt(1.0), 1)
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Belt.Float.toString(1.0), "1")
    }
    ()
  })
})

describe("Belt_HashMap", () => {
  test("clear", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let hMap = Belt.HashMap.fromArray([(1, "1")], ~id=module(IntHash))
      Belt.HashMap.clear(hMap)
      assertEqual(Belt.HashMap.isEmpty(hMap), true)
    }
    ()
  })
  test("copy", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntHash))
      let s1 = Belt.HashMap.copy(s0)

      Belt.HashMap.set(s0, 2, "3")

      assertEqual(Belt.HashMap.get(s0, 2) != Belt.HashMap.get(s1, 2), true)
    }
    ()
  })
  test("fromArray", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.fromArray([(1, "value1"), (2, "value2")], ~id=module(IntHash))
      assertEqual(Belt.HashMap.toArray(s0), [(1, "value1"), (2, "value2")])
    }
    ()
  })
  test("get", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))
      Belt.HashMap.set(s0, 1, "value1")

      assertEqual(Belt.HashMap.get(s0, 1), Some("value1"))
      assertEqual(Belt.HashMap.get(s0, 2), None)
    }
    ()
  })
  test("has", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))
      Belt.HashMap.set(s0, 1, "value1")

      assertEqual(Belt.HashMap.has(s0, 1), true)
      assertEqual(Belt.HashMap.has(s0, 2), false)
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      assertEqual(
        Belt.HashMap.isEmpty(Belt.HashMap.fromArray([(1, "1")], ~id=module(IntHash))),
        false,
      )
    }
    ()
  })
  test("keysToArray", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))
      Belt.HashMap.set(s0, 1, "value1")
      Belt.HashMap.set(s0, 2, "value2")

      assertEqual(Belt.HashMap.keysToArray(s0), [1, 2])
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))

      Belt.HashMap.set(s0, 1, "value1")
      Belt.HashMap.set(s0, 2, "value2")

      assertEqual(
        s0->Belt.HashMap.reduce("", (acc, _, value) => acc ++ (", " ++ value)),
        ", value1, value2",
      )
    }
    ()
  })
  test("remove", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))
      Belt.HashMap.set(s0, 1, "value1")
      Belt.HashMap.remove(s0, 1)
      assertEqual(Belt.HashMap.has(s0, 1), false)
    }
    ()
  })
  test("set", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntHash))

      Belt.HashMap.set(s0, 2, "3")

      assertEqual(Belt.HashMap.valuesToArray(s0), ["1", "3", "3"])
    }
    ()
  })
  test("size", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))
      Belt.HashMap.set(s0, 1, "value1")
      Belt.HashMap.set(s0, 2, "value2")

      assertEqual(Belt.HashMap.size(s0), 2)
    }
    ()
  })
  test("toArray", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))
      Belt.HashMap.set(s0, 1, "value1")
      Belt.HashMap.set(s0, 2, "value2")

      assertEqual(Belt.HashMap.toArray(s0), [(1, "value1"), (2, "value2")])
    }
    ()
  })
  test("valuesToArray", () => {
    module Test = {
      module IntHash = Belt.Id.MakeHashable({
        type t = int
        let hash = a => a
        let eq = (a, b) => a == b
      })

      let s0 = Belt.HashMap.make(~hintSize=10, ~id=module(IntHash))
      Belt.HashMap.set(s0, 1, "value1")
      Belt.HashMap.set(s0, 2, "value2")

      assertEqual(Belt.HashMap.valuesToArray(s0), ["value1", "value2"])
    }
    ()
  })
})

describe("Belt_Int", () => {
  test("*", () => {
    module Test = {
      open Belt.Int
      assertEqual(2 * 2, 4)
    }
    ()
  })
  test("+", () => {
    module Test = {
      open Belt.Int
      assertEqual(2 + 2, 4)
    }
    ()
  })
  test("-", () => {
    module Test = {
      open Belt.Int
      assertEqual(2 - 1, 1)
    }
    ()
  })
  test("/", () => {
    module Test = {
      open Belt.Int
      assertEqual(4 / 2, 2)
    }
    ()
  })
  test("fromFloat", () => {
    module Test = {
      assertEqual(Belt.Int.fromFloat(1.0), 1)
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(Belt.Int.fromString("1"), Some(1))
    }
    ()
  })
  test("toFloat", () => {
    module Test = {
      assertEqual(Belt.Int.toFloat(1), 1.0)
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Belt.Int.toString(1), "1")
    }
    ()
  })
})

describe("Belt_List", () => {
  test("add", () => {
    module Test = {
      Belt.List.add(list{2, 3}, 1) // list{1, 2, 3}

      assertEqual(Belt.List.add(list{"World", "!"}, "Hello"), list{"Hello", "World", "!"})
    }
    ()
  })
  test("cmp", () => {
    module Test = {
      assertEqual(Belt.List.cmp(list{3}, list{3, 7}, (a, b) => compare(a, b)), -1)

      assertEqual(Belt.List.cmp(list{5, 3}, list{5}, (a, b) => compare(a, b)), 1)

      assertEqual(Belt.List.cmp(list{1, 3, 5}, list{1, 4, 2}, (a, b) => compare(a, b)), -1)

      assertEqual(Belt.List.cmp(list{1, 3, 5}, list{1, 2, 3}, (a, b) => compare(a, b)), 1)

      assertEqual(Belt.List.cmp(list{1, 3, 5}, list{1, 3, 5}, (a, b) => compare(a, b)), 0)
    }
    ()
  })
  test("cmpByLength", () => {
    module Test = {
      assertEqual(Belt.List.cmpByLength(list{1, 2}, list{3, 4, 5, 6}), -1)

      assertEqual(Belt.List.cmpByLength(list{1, 2, 3}, list{4, 5, 6}), 0)

      assertEqual(Belt.List.cmpByLength(list{1, 2, 3, 4}, list{5, 6}), 1)
    }
    ()
  })
  test("concat", () => {
    module Test = {
      assertEqual(Belt.List.concat(list{1, 2, 3}, list{4, 5}), list{1, 2, 3, 4, 5})
    }
    ()
  })
  test("concatMany", () => {
    module Test = {
      assertEqual(Belt.List.concatMany([list{1, 2, 3}, list{}, list{3}]), list{1, 2, 3, 3})
    }
    ()
  })
  test("drop", () => {
    module Test = {
      assertEqual(list{1, 2, 3}->Belt.List.drop(2), Some(list{3}))

      assertEqual(list{1, 2, 3}->Belt.List.drop(3), Some(list{}))

      assertEqual(list{1, 2, 3}->Belt.List.drop(4), None)
    }
    ()
  })
  test("eq", () => {
    module Test = {
      assertEqual(Belt.List.eq(list{1, 2, 3}, list{1, 2}, (a, b) => a == b), false)

      assertEqual(Belt.List.eq(list{1, 2}, list{1, 2}, (a, b) => a == b), true)

      assertEqual(
        Belt.List.eq(list{1, 2, 3}, list{-1, -2, -3}, (a, b) => Math.Int.abs(a) == Math.Int.abs(b)),
        true,
      )
    }
    ()
  })
  test("every", () => {
    module Test = {
      let isBelow10 = value => value < 10

      assertEqual(list{1, 9, 8, 2}->Belt.List.every(isBelow10), true)

      assertEqual(list{1, 99, 8, 2}->Belt.List.every(isBelow10), false)
    }
    ()
  })
  test("every2", () => {
    module Test = {
      assertEqual(Belt.List.every2(list{1, 2, 3}, list{0, 1}, (a, b) => a > b), true)

      assertEqual(Belt.List.every2(list{}, list{1}, (a, b) => a > b), true)

      assertEqual(Belt.List.every2(list{2, 3}, list{1}, (a, b) => a > b), true)

      assertEqual(Belt.List.every2(list{0, 1}, list{5, 0}, (a, b) => a > b), false)
    }
    ()
  })
  test("filter", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      assertEqual(Belt.List.filter(list{1, 2, 3, 4}, isEven), list{2, 4})

      assertEqual(
        Belt.List.filter(list{None, Some(2), Some(3), None}, Belt.Option.isSome),
        list{Some(2), Some(3)},
      )
    }
    ()
  })
  test("filterWithIndex", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      assertEqual(
        Belt.List.filterWithIndex(list{1, 2, 3, 4}, (_x, index) => isEven(index)),
        list{1, 3},
      )
    }
    ()
  })
  test("flatten", () => {
    module Test = {
      assertEqual(Belt.List.flatten(list{list{1, 2, 3}, list{}, list{3}}), list{1, 2, 3, 3})
    }
    ()
  })
  test("fromArray", () => {
    module Test = {
      assertEqual(Belt.List.fromArray([1, 2, 3]), list{1, 2, 3})
    }
    ()
  })
  test("get", () => {
    module Test = {
      let abc = list{"A", "B", "C"}

      assertEqual(abc->Belt.List.get(1), Some("B"))

      assertEqual(abc->Belt.List.get(4), None)
    }
    ()
  })
  test("getAssoc", () => {
    module Test = {
      list{(1, "a"), (2, "b"), (3, "c")}->Belt.List.getAssoc(3, (a, b) => a == b) /* Some("c") */

      /* 15 */
      assertEqual(
        list{(9, "morning"), (15, "afternoon"), (22, "night")}->Belt.List.getAssoc(
          15,
          (k, item) => k == item,
        ),
        Some("afternoon"),
      )
      /* 9, 5, 22 */
    }
    ()
  })
  test("getBy", () => {
    module Test = {
      assertEqual(Belt.List.getBy(list{1, 4, 3, 2}, x => x > 3), Some(4))

      assertEqual(Belt.List.getBy(list{1, 4, 3, 2}, x => x > 4), None)
    }
    ()
  })
  test("getExn", () => {
    module Test = {
      let abc = list{"A", "B", "C"}

      assertEqual(abc->Belt.List.getExn(1), "B")

      switch abc->Belt.List.getExn(4) {
      // Throws an Error
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("getOrThrow", () => {
    module Test = {
      let abc = list{"A", "B", "C"}

      assertEqual(abc->Belt.List.getOrThrow(1), "B")

      switch abc->Belt.List.getOrThrow(4) {
      // Throws an Error
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("has", () => {
    module Test = {
      assertEqual(list{1, 2, 3}->Belt.List.has(2, (a, b) => a == b), true)

      assertEqual(list{1, 2, 3}->Belt.List.has(4, (a, b) => a == b), false)

      assertEqual(
        list{-1, -2, -3}->Belt.List.has(2, (a, b) => Math.Int.abs(a) == Math.Int.abs(b)),
        true,
      )
    }
    ()
  })
  test("hasAssoc", () => {
    module Test = {
      assertEqual(list{(1, "a"), (2, "b"), (3, "c")}->Belt.List.hasAssoc(1, (a, b) => a == b), true)

      /* 25 */
      assertEqual(
        list{(9, "morning"), (15, "afternoon"), (22, "night")}->Belt.List.hasAssoc(
          25,
          (k, item) => k == item,
        ),
        false,
      )
      /* 9, 5, 22 */
    }
    ()
  })
  test("head", () => {
    module Test = {
      assertEqual(Belt.List.head(list{}), None)
      assertEqual(Belt.List.head(list{1, 2, 3}), Some(1))
    }
    ()
  })
  test("headExn", () => {
    module Test = {
      assertEqual(Belt.List.headExn(list{1, 2, 3}), 1)

      switch Belt.List.headExn(list{}) {
      // Throws an Error
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("headOrThrow", () => {
    module Test = {
      assertEqual(Belt.List.headOrThrow(list{1, 2, 3}), 1)

      switch Belt.List.headOrThrow(list{}) {
      // Throws an Error
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("keep", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      assertEqual(Belt.List.keep(list{1, 2, 3, 4}, isEven), list{2, 4})

      assertEqual(
        Belt.List.keep(list{None, Some(2), Some(3), None}, Belt.Option.isSome),
        list{Some(2), Some(3)},
      )
    }
    ()
  })
  test("keepMap", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      list{1, 2, 3, 4}->Belt.List.keepMap(
        x =>
          if isEven(x) {
            Some(x)
          } else {
            None
          },
      ) /* list{2, 4} */

      assertEqual(list{Some(1), Some(2), None}->Belt.List.keepMap(x => x), list{1, 2})
    }
    ()
  })
  test("keepWithIndex", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      assertEqual(
        Belt.List.keepWithIndex(list{1, 2, 3, 4}, (_x, index) => isEven(index)),
        list{1, 3},
      )
    }
    ()
  })
  test("length", () => {
    module Test = {
      assertEqual(Belt.List.length(list{1, 2, 3}), 3)
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(Belt.List.make(3, 1), list{1, 1, 1})
    }
    ()
  })
  test("makeBy", () => {
    module Test = {
      assertEqual(Belt.List.makeBy(5, i => i), list{0, 1, 2, 3, 4})

      assertEqual(Belt.List.makeBy(5, i => i * i), list{0, 1, 4, 9, 16})
    }
    ()
  })
  test("map", () => {
    module Test = {
      assertEqual(list{1, 2}->Belt.List.map(x => x + 1), list{2, 3})
    }
    ()
  })
  test("mapReverse", () => {
    module Test = {
      assertEqual(list{3, 4, 5}->Belt.List.mapReverse(x => x * x), list{25, 16, 9})
    }
    ()
  })
  test("mapReverse2", () => {
    module Test = {
      assertEqual(Belt.List.mapReverse2(list{1, 2, 3}, list{1, 2}, (a, b) => a + b), list{4, 2})
    }
    ()
  })
  test("mapWithIndex", () => {
    module Test = {
      assertEqual(list{1, 2, 3}->Belt.List.mapWithIndex((index, x) => index + x), list{1, 3, 5})
    }
    ()
  })
  test("partition", () => {
    module Test = {
      assertEqual(list{1, 2, 3, 4}->Belt.List.partition(x => x > 2), (list{3, 4}, list{1, 2}))
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      assertEqual(list{1, 2, 3, 4}->Belt.List.reduce(0, (a, b) => a + b), 10)

      /* same as */

      assertEqual(list{1, 2, 3, 4}->Belt.List.reduce(0, (acc, item) => acc + item), 10)
    }
    ()
  })
  test("reduce2", () => {
    module Test = {
      assertEqual(
        Belt.List.reduce2(list{1, 2, 3}, list{4, 5}, 0, (acc, x, y) => acc + x * x + y),
        0 + (1 * 1 + 4) + (2 * 2 + 5),
      )
    }
    ()
  })
  test("reduceReverse", () => {
    module Test = {
      assertEqual(list{1, 2, 3, 4}->Belt.List.reduceReverse(0, (a, b) => a + b), 10)

      assertEqual(list{1, 2, 3, 4}->Belt.List.reduceReverse(10, (a, b) => a - b), 0)

      assertEqual(
        list{1, 2, 3, 4}->Belt.List.reduceReverse(list{}, Belt.List.add),
        list{1, 2, 3, 4},
      )
    }
    ()
  })
  test("reduceReverse2", () => {
    module Test = {
      assertEqual(
        Belt.List.reduceReverse2(list{1, 2, 3}, list{4, 5}, 0, (acc, x, y) => acc + x * x + y),
        0 + (1 * 1 + 4) + (2 * 2 + 5),
      )
    }
    ()
  })
  test("reduceWithIndex", () => {
    module Test = {
      assertEqual(
        list{1, 2, 3, 4}->Belt.List.reduceWithIndex(0, (acc, item, index) => acc + item + index),
        16,
      )
    }
    ()
  })
  test("removeAssoc", () => {
    module Test = {
      assertEqual(
        list{(1, "a"), (2, "b"), (3, "c")}->Belt.List.removeAssoc(1, (a, b) => a == b),
        list{(2, "b"), (3, "c")},
      )

      /* 9 */
      assertEqual(
        list{(9, "morning"), (15, "afternoon"), (22, "night")}->Belt.List.removeAssoc(
          9,
          (k, item) => k == item,
        ),
        list{(15, "afternoon"), (22, "night")},
      )
      /* 9, 5, 22 */
    }
    ()
  })
  test("reverse", () => {
    module Test = {
      assertEqual(Belt.List.reverse(list{1, 2, 3}), list{3, 2, 1})
    }
    ()
  })
  test("reverseConcat", () => {
    module Test = {
      assertEqual(Belt.List.reverseConcat(list{1, 2}, list{3, 4}), list{2, 1, 3, 4})
    }
    ()
  })
  test("setAssoc", () => {
    module Test = {
      assertEqual(
        list{(1, "a"), (2, "b"), (3, "c")}->Belt.List.setAssoc(2, "x", (a, b) => a == b),
        list{(1, "a"), (2, "x"), (3, "c")},
      )

      assertEqual(
        list{(1, "a"), (3, "c")}->Belt.List.setAssoc(2, "b", (a, b) => a == b),
        list{(2, "b"), (1, "a"), (3, "c")},
      )

      assertEqual(
        list{(9, "morning"), (3, "morning?!"), (22, "night")}->Belt.List.setAssoc(
          15,
          "afternoon",
          (a, b) => mod(a, 12) == mod(b, 12),
        ),
        list{(9, "morning"), (15, "afternoon"), (22, "night")},
      )
    }
    ()
  })
  test("some", () => {
    module Test = {
      let isAbove100 = value => value > 100

      assertEqual(list{101, 1, 2, 3}->Belt.List.some(isAbove100), true)

      assertEqual(list{1, 2, 3, 4}->Belt.List.some(isAbove100), false)
    }
    ()
  })
  test("some2", () => {
    module Test = {
      assertEqual(Belt.List.some2(list{1, 2, 3}, list{0, 1}, (a, b) => a > b), true)

      assertEqual(Belt.List.some2(list{}, list{1}, (a, b) => a > b), false)

      assertEqual(Belt.List.some2(list{2, 3}, list{1}, (a, b) => a > b), true)

      assertEqual(Belt.List.some2(list{0, 1}, list{5, 0}, (a, b) => a > b), true)
    }
    ()
  })
  test("sort", () => {
    module Test = {
      assertEqual(Belt.List.sort(list{5, 4, 9, 3, 7}, (a, b) => a - b), list{3, 4, 5, 7, 9})
    }
    ()
  })
  test("splitAt", () => {
    module Test = {
      assertEqual(
        list{"Hello", "World"}->Belt.List.splitAt(1),
        Some((list{"Hello"}, list{"World"})),
      )

      assertEqual(list{0, 1, 2, 3, 4}->Belt.List.splitAt(2), Some((list{0, 1}, list{2, 3, 4})))
    }
    ()
  })
  test("tail", () => {
    module Test = {
      assertEqual(Belt.List.tail(list{1, 2, 3}), Some(list{2, 3}))

      assertEqual(Belt.List.tail(list{}), None)
    }
    ()
  })
  test("tailExn", () => {
    module Test = {
      assertEqual(Belt.List.tailExn(list{1, 2, 3}), list{2, 3})

      switch Belt.List.tailExn(list{}) {
      // Throws an Error
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("tailOrThrow", () => {
    module Test = {
      assertEqual(Belt.List.tailOrThrow(list{1, 2, 3}), list{2, 3})

      switch Belt.List.tailOrThrow(list{}) {
      // Throws an Error
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("take", () => {
    module Test = {
      assertEqual(list{1, 2, 3}->Belt.List.take(1), Some(list{1}))

      assertEqual(list{1, 2, 3}->Belt.List.take(2), Some(list{1, 2}))

      assertEqual(list{1, 2, 3}->Belt.List.take(4), None)
    }
    ()
  })
  test("toArray", () => {
    module Test = {
      assertEqual(Belt.List.toArray(list{1, 2, 3}), [1, 2, 3])
    }
    ()
  })
  test("unzip", () => {
    module Test = {
      assertEqual(Belt.List.unzip(list{(1, 2), (3, 4)}), (list{1, 3}, list{2, 4}))

      assertEqual(
        Belt.List.unzip(list{
          ("H", "W"),
          ("e", "o"),
          ("l", "r"),
          ("l", "l"),
          ("o", "d"),
          (" ", "!"),
        }),
        (list{"H", "e", "l", "l", "o", " "}, list{"W", "o", "r", "l", "d", "!"}),
      )
    }
    ()
  })
  test("zip", () => {
    module Test = {
      assertEqual(Belt.List.zip(list{1, 2}, list{3, 4, 5}), list{(1, 3), (2, 4)})
    }
    ()
  })
  test("zipBy", () => {
    module Test = {
      assertEqual(Belt.List.zipBy(list{1, 2, 3}, list{4, 5}, (a, b) => 2 * a + b), list{6, 9})
    }
    ()
  })
})

describe("Belt_Map", () => {
  test("findFirstBy", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      let s0 = Belt.Map.fromArray(~id=module(IntCmp), [(4, "4"), (1, "1"), (2, "2"), (3, "")])

      assertEqual(s0->Belt.Map.findFirstBy((k, _) => k == 4), Some(4, "4"))
    }
    ()
  })
  test("forEach", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      let s0 = Belt.Map.fromArray(~id=module(IntCmp), [(4, "4"), (1, "1"), (2, "2"), (3, "3")])

      let acc = ref(list{})

      Belt.Map.forEach(s0, (k, v) => acc := list{(k, v), ...acc.contents})

      assertEqual(acc.contents, list{(4, "4"), (3, "3"), (2, "2"), (1, "1")})
    }
    ()
  })
  test("fromArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(
        Belt.Map.toArray(Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp))),
        [(1, "1"), (2, "2"), (3, "3")],
      )
    }
    ()
  })
  test("get", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(
        Belt.Map.get(Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp)), 2),
        Some("2"),
      )

      assertEqual(
        Belt.Map.get(Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp)), 4),
        None,
      )
    }
    ()
  })
  test("has", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(Belt.Map.has(Belt.Map.fromArray([(1, "1")], ~id=module(IntCmp)), 1), true)
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(Belt.Map.isEmpty(Belt.Map.fromArray([(1, "1")], ~id=module(IntCmp))), false)
    }
    ()
  })
  test("keysToArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(
        Belt.Map.keysToArray(
          Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp)),
        ),
        [1, 2, 3],
      )
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      let s0 = Belt.Map.fromArray(~id=module(IntCmp), [(4, "4"), (1, "1"), (2, "2"), (3, "3")])

      assertEqual(
        Belt.Map.reduce(s0, list{}, (acc, k, v) => list{(k, v), ...acc}),
        list{(4, "4"), (3, "3"), (2, "2"), (1, "1")},
      )
    }
    ()
  })
  test("remove", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      let s0 = Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp))

      let s1 = Belt.Map.remove(s0, 1)

      let s2 = Belt.Map.remove(s1, 1)

      assertEqual(s1, s2)

      assertEqual(Belt.Map.keysToArray(s1), [2, 3])
    }
    ()
  })
  test("set", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      let s0 = Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp))

      let s1 = Belt.Map.set(s0, 2, "3")

      assertEqual(Belt.Map.valuesToArray(s1), ["1", "3", "3"])
    }
    ()
  })
  test("size", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(
        Belt.Map.size(Belt.Map.fromArray([(2, "2"), (2, "1"), (3, "3")], ~id=module(IntCmp))),
        2,
      )
    }
    ()
  })
  test("toArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(
        Belt.Map.toArray(Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp))),
        [(1, "1"), (2, "2"), (3, "3")],
      )
    }
    ()
  })
  test("valuesToArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = (a, b) => Pervasives.compare(a, b)
      })

      assertEqual(
        Belt.Map.valuesToArray(
          Belt.Map.fromArray([(2, "2"), (1, "1"), (3, "3")], ~id=module(IntCmp)),
        ),
        ["1", "2", "3"],
      )
    }
    ()
  })
})

describe("Belt_MapDict", () => {
  test("findFirstBy", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Map.Dict.fromArray([(4, "4"), (1, "1"), (2, "2"), (3, "3")], ~cmp=IntCmp.cmp)

      assertEqual(Belt.Map.Dict.findFirstBy(s0, (k, _) => k == 4), Some((4, "4")))
    }
    ()
  })
})

describe("Belt_MapInt", () => {
  test("findFirstBy", () => {
    module Test = {
      let mapInt = Belt.Map.Int.fromArray([(1, "one"), (2, "two"), (3, "three")])

      assertEqual(mapInt->Belt.Map.Int.findFirstBy((k, v) => k == 1 && v == "one"), Some(1, "one"))
    }
    ()
  })
})

describe("Belt_MapString", () => {
  test("findFirstBy", () => {
    module Test = {
      let mapString = Belt.Map.String.fromArray([("1", "one"), ("2", "two"), ("3", "three")])

      assertEqual(
        mapString->Belt.Map.String.findFirstBy((k, v) => k == "1" && v == "one"),
        Some("1", "one"),
      )
    }
    ()
  })
})

describe("Belt_MutableSet", () => {
  test("add", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.make(~id=module(IntCmp))
      s0->Belt.MutableSet.add(1)
      s0->Belt.MutableSet.add(2)
      s0->Belt.MutableSet.add(2)

      assertEqual(s0->Belt.MutableSet.toArray, [1, 2])
    }
    ()
  })
  test("copy", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([1, 3, 2, 4], ~id=module(IntCmp))

      let copied = s0->Belt.MutableSet.copy
      assertEqual(copied->Belt.MutableSet.toArray, [1, 2, 3, 4])
    }
    ()
  })
  test("diff", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.MutableSet.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))
      assertEqual(Belt.MutableSet.toArray(Belt.MutableSet.diff(s0, s1)), [6])
      assertEqual(Belt.MutableSet.toArray(Belt.MutableSet.diff(s1, s0)), [1, 4])
    }
    ()
  })
  test("eq", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([5, 2, 3], ~id=module(IntCmp))
      let s1 = Belt.MutableSet.fromArray([3, 2, 5], ~id=module(IntCmp))

      assertEqual(Belt.MutableSet.eq(s0, s1), true)
    }
    ()
  })
  test("every", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isEven = x => mod(x, 2) == 0

      let s0 = Belt.MutableSet.fromArray([2, 4, 6, 8], ~id=module(IntCmp))
      assertEqual(s0->Belt.MutableSet.every(isEven), true)
    }
    ()
  })
  test("forEach", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let acc = ref(list{})
      s0->Belt.MutableSet.forEach(x => acc := Belt.List.add(acc.contents, x))
      assertEqual(acc.contents, list{6, 5, 3, 2})
    }
    ()
  })
  test("fromArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([1, 3, 2, 4], ~id=module(IntCmp))

      assertEqual(s0->Belt.MutableSet.toArray, [1, 2, 3, 4])
    }
    ()
  })
  test("get", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.MutableSet.get(3), Some(3))
      assertEqual(s0->Belt.MutableSet.get(20), None)
    }
    ()
  })
  test("has", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.MutableSet.fromArray([1, 4, 2, 5], ~id=module(IntCmp))

      assertEqual(set->Belt.MutableSet.has(3), false)
      assertEqual(set->Belt.MutableSet.has(1), true)
    }
    ()
  })
  test("intersect", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.MutableSet.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))
      let intersect = Belt.MutableSet.intersect(s0, s1)
      assertEqual(intersect->Belt.MutableSet.toArray, [2, 3, 5])
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let empty = Belt.MutableSet.fromArray([], ~id=module(IntCmp))
      let notEmpty = Belt.MutableSet.fromArray([1], ~id=module(IntCmp))

      assertEqual(Belt.MutableSet.isEmpty(empty), true)
      assertEqual(Belt.MutableSet.isEmpty(notEmpty), false)
    }
    ()
  })
  test("keep", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isEven = x => mod(x, 2) == 0

      let s0 = Belt.MutableSet.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))
      let s1 = s0->Belt.MutableSet.keep(isEven)

      assertEqual(s1->Belt.MutableSet.toArray, [2, 4])
    }
    ()
  })
  test("maximum", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.make(~id=module(IntCmp))
      let s1 = Belt.MutableSet.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.MutableSet.maximum, None)
      assertEqual(s1->Belt.MutableSet.maximum, Some(5))
    }
    ()
  })
  test("mergeMany", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.MutableSet.make(~id=module(IntCmp))

      set->Belt.MutableSet.mergeMany([5, 4, 3, 2, 1])
      assertEqual(set->Belt.MutableSet.toArray, [1, 2, 3, 4, 5])
    }
    ()
  })
  test("minimum", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.make(~id=module(IntCmp))
      let s1 = Belt.MutableSet.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.MutableSet.minimum, None)
      assertEqual(s1->Belt.MutableSet.minimum, Some(1))
    }
    ()
  })
  test("partition", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isOdd = x => mod(x, 2) != 0

      let s0 = Belt.MutableSet.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))
      let (s1, s2) = s0->Belt.MutableSet.partition(isOdd)

      assertEqual(s1->Belt.MutableSet.toArray, [1, 3, 5])
      assertEqual(s2->Belt.MutableSet.toArray, [2, 4])
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))

      assertEqual(
        s0->Belt.MutableSet.reduce(list{}, (acc, element) => acc->Belt.List.add(element)),
        list{6, 5, 3, 2},
      )
    }
    ()
  })
  test("remove", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([2, 3, 1, 4, 5], ~id=module(IntCmp))
      s0->Belt.MutableSet.remove(1)
      s0->Belt.MutableSet.remove(3)
      s0->Belt.MutableSet.remove(3)

      assertEqual(s0->Belt.MutableSet.toArray, [2, 4, 5])
    }
    ()
  })
  test("removeMany", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.MutableSet.fromArray([1, 2, 3, 4], ~id=module(IntCmp))

      set->Belt.MutableSet.removeMany([5, 4, 3, 2, 1])
      assertEqual(set->Belt.MutableSet.toArray, [])
    }
    ()
  })
  test("size", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([1, 2, 3, 4], ~id=module(IntCmp))

      assertEqual(s0->Belt.MutableSet.size, 4)
    }
    ()
  })
  test("some", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isOdd = x => mod(x, 2) != 0

      let s0 = Belt.MutableSet.fromArray([1, 2, 4, 6, 8], ~id=module(IntCmp))
      assertEqual(s0->Belt.MutableSet.some(isOdd), true)
    }
    ()
  })
  test("split", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))

      let ((smaller, larger), present) = s0->Belt.MutableSet.split(3)

      assertEqual(present, true)
      assertEqual(smaller->Belt.MutableSet.toArray, [1, 2])
      assertEqual(larger->Belt.MutableSet.toArray, [4, 5])
    }
    ()
  })
  test("subset", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.MutableSet.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))
      let s2 = Belt.MutableSet.intersect(s0, s1)
      assertEqual(Belt.MutableSet.subset(s2, s0), true)
      assertEqual(Belt.MutableSet.subset(s2, s1), true)
      assertEqual(Belt.MutableSet.subset(s1, s0), false)
    }
    ()
  })
  test("toArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.MutableSet.toArray, [1, 2, 3, 5])
    }
    ()
  })
  test("toList", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.MutableSet.toList, list{1, 2, 3, 5})
    }
    ()
  })
  test("union", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.MutableSet.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.MutableSet.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))
      let union = Belt.MutableSet.union(s0, s1)
      assertEqual(union->Belt.MutableSet.toArray, [1, 2, 3, 4, 5, 6])
    }
    ()
  })
})

describe("Belt_Option", () => {
  test("cmp", () => {
    module Test = {
      let clockCompare = (a, b) => compare(mod(a, 12), mod(b, 12))

      open Belt.Option

      assertEqual(cmp(Some(3), Some(15), clockCompare), 0)

      assertEqual(cmp(Some(3), Some(14), clockCompare), 1)

      assertEqual(cmp(Some(2), Some(15), clockCompare), -1)

      assertEqual(cmp(None, Some(15), clockCompare), -1)

      assertEqual(cmp(Some(14), None, clockCompare), 1)

      assertEqual(cmp(None, None, clockCompare), 0)
    }
    ()
  })
  test("eq", () => {
    module Test = {
      let clockEqual = (a, b) => mod(a, 12) == mod(b, 12)

      open Belt.Option

      assertEqual(eq(Some(3), Some(15), clockEqual), true)

      assertEqual(eq(Some(3), None, clockEqual), false)

      assertEqual(eq(None, Some(3), clockEqual), false)

      assertEqual(eq(None, None, clockEqual), true)
    }
    ()
  })
  test("flatMap", () => {
    module Test = {
      let addIfAboveOne = value =>
        if value > 1 {
          Some(value + 1)
        } else {
          None
        }

      assertEqual(Belt.Option.flatMap(Some(2), addIfAboveOne), Some(3))

      assertEqual(Belt.Option.flatMap(Some(-4), addIfAboveOne), None)

      assertEqual(Belt.Option.flatMap(None, addIfAboveOne), None)
    }
    ()
  })
  test("getExn", () => {
    module Test = {
      assertEqual(Some(3)->Belt.Option.getExn, 3)

      switch Belt.Option.getExn(None) {
      // Throws an exception
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("getOrThrow", () => {
    module Test = {
      assertEqual(Some(3)->Belt.Option.getOrThrow, 3)

      switch Belt.Option.getOrThrow(None) {
      // Throws an exception
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("getWithDefault", () => {
    module Test = {
      let greet = (firstName: option<string>) =>
        "Greetings " ++ firstName->Belt.Option.getWithDefault("Anonymous")

      assertEqual(Some("Jane")->greet, "Greetings Jane")

      assertEqual(None->greet, "Greetings Anonymous")
    }
    ()
  })
  test("getWithDefault", () => {
    module Test = {
      assertEqual(Belt.Option.getWithDefault(None, "Banana"), "Banana")

      assertEqual(Belt.Option.getWithDefault(Some("Apple"), "Banana"), "Apple")
    }
    ()
  })
  test("isNone", () => {
    module Test = {
      assertEqual(Belt.Option.isNone(None), true)

      assertEqual(Belt.Option.isNone(Some(1)), false)
    }
    ()
  })
  test("isSome", () => {
    module Test = {
      assertEqual(Belt.Option.isSome(None), false)

      assertEqual(Belt.Option.isSome(Some(1)), true)
    }
    ()
  })
  test("keep", () => {
    module Test = {
      assertEqual(Belt.Option.keep(Some(10), x => x > 5), Some(10))
      assertEqual(Belt.Option.keep(Some(4), x => x > 5), None)
      assertEqual(Belt.Option.keep(None, x => x > 5), None)
    }
    ()
  })
  test("map", () => {
    module Test = {
      assertEqual(Belt.Option.map(Some(3), x => x * x), Some(9))

      assertEqual(Belt.Option.map(None, x => x * x), None)
    }
    ()
  })
  test("mapWithDefault", () => {
    module Test = {
      let someValue = Some(3)
      assertEqual(someValue->Belt.Option.mapWithDefault(0, x => x + 5), 8)

      let noneValue = None
      assertEqual(noneValue->Belt.Option.mapWithDefault(0, x => x + 5), 0)
    }
    ()
  })
  test("orElse", () => {
    module Test = {
      assertEqual(Belt.Option.orElse(Some(1812), Some(1066)), Some(1812))
      assertEqual(Belt.Option.orElse(None, Some(1066)), Some(1066))
      assertEqual(Belt.Option.orElse(None, None), None)
    }
    ()
  })
})

describe("Belt_Range", () => {
  test("every", () => {
    module Test = {
      assertEqual(Belt.Range.every(0, 4, i => i < 5), true)

      assertEqual(Belt.Range.every(0, 4, i => i < 4), false)
    }
    ()
  })
  test("everyBy", () => {
    module Test = {
      assertEqual(Belt.Range.everyBy(0, 4, ~step=1, i => mod(i, 2) === 0), false)

      assertEqual(Belt.Range.everyBy(0, 4, ~step=2, i => mod(i, 2) === 0), true)
    }
    ()
  })
  test("some", () => {
    module Test = {
      assertEqual(Belt.Range.some(0, 4, i => i > 5), false)

      assertEqual(Belt.Range.some(0, 4, i => i > 2), true)
    }
    ()
  })
  test("someBy", () => {
    module Test = {
      assertEqual(Belt.Range.someBy(1, 5, ~step=2, i => mod(i, 2) === 0), false)
      assertEqual(Belt.Range.someBy(0, 4, ~step=2, i => mod(i, 2) === 0), true)
    }
    ()
  })
})

describe("Belt_Result", () => {
  test("cmp", () => {
    module Test = {
      let good1 = Belt.Result.Ok(59)

      let good2 = Belt.Result.Ok(37)

      let bad1 = Belt.Result.Error("invalid")

      let bad2 = Belt.Result.Error("really invalid")

      let mod10cmp = (a, b) => Pervasives.compare(mod(a, 10), mod(b, 10))

      assertEqual(Belt.Result.cmp(Ok(39), Ok(57), mod10cmp), 1)

      assertEqual(Belt.Result.cmp(Ok(57), Ok(39), mod10cmp), -1)

      assertEqual(Belt.Result.cmp(Ok(39), Error("y"), mod10cmp), 1)

      assertEqual(Belt.Result.cmp(Error("x"), Ok(57), mod10cmp), -1)

      assertEqual(Belt.Result.cmp(Error("x"), Error("y"), mod10cmp), 0)
    }
    ()
  })
  test("eq", () => {
    module Test = {
      let good1 = Belt.Result.Ok(42)

      let good2 = Belt.Result.Ok(32)

      let bad1 = Belt.Result.Error("invalid")

      let bad2 = Belt.Result.Error("really invalid")

      let mod10equal = (a, b) => mod(a, 10) === mod(b, 10)

      assertEqual(Belt.Result.eq(good1, good2, mod10equal), true)

      assertEqual(Belt.Result.eq(good1, bad1, mod10equal), false)

      assertEqual(Belt.Result.eq(bad2, good2, mod10equal), false)

      assertEqual(Belt.Result.eq(bad1, bad2, mod10equal), true)
    }
    ()
  })
  test("flatMap", () => {
    module Test = {
      let recip = x =>
        if x !== 0.0 {
          Belt.Result.Ok(1.0 /. x)
        } else {
          Belt.Result.Error("Divide by zero")
        }

      assertEqual(Belt.Result.flatMap(Ok(2.0), recip), Ok(0.5))

      assertEqual(Belt.Result.flatMap(Ok(0.0), recip), Error("Divide by zero"))

      assertEqual(Belt.Result.flatMap(Error("Already bad"), recip), Error("Already bad"))
    }
    ()
  })
  test("getExn", () => {
    module Test = {
      assertEqual(Belt.Result.Ok(42)->Belt.Result.getExn, 42)

      switch Belt.Result.getExn(Belt.Result.Error("Invalid data")) {
      // throw a exception
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("getOrThrow", () => {
    module Test = {
      assertEqual(Belt.Result.Ok(42)->Belt.Result.getOrThrow, 42)

      switch Belt.Result.getOrThrow(Belt.Result.Error("Invalid data")) {
      // throw a exception
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("getWithDefault", () => {
    module Test = {
      assertEqual(Belt.Result.getWithDefault(Ok(42), 0), 42)

      assertEqual(Belt.Result.getWithDefault(Error("Invalid Data"), 0), 0)
    }
    ()
  })
  test("map", () => {
    module Test = {
      let f = x => Math.sqrt(Belt.Int.toFloat(x))

      assertEqual(Belt.Result.map(Ok(64), f), Ok(8.0))

      assertEqual(Belt.Result.map(Error("Invalid data"), f), Error("Invalid data"))
    }
    ()
  })
  test("mapWithDefault", () => {
    module Test = {
      let ok = Belt.Result.Ok(42)
      assertEqual(Belt.Result.mapWithDefault(ok, 0, x => x / 2), 21)

      let error = Belt.Result.Error("Invalid data")
      assertEqual(Belt.Result.mapWithDefault(error, 0, x => x / 2), 0)
    }
    ()
  })
})

describe("Belt_Set", () => {
  test("add", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.make(~id=module(IntCmp))

      let s1 = s0->Belt.Set.add(1)
      let s2 = s1->Belt.Set.add(2)
      let s3 = s2->Belt.Set.add(2)

      assertEqual(s0->Belt.Set.toArray, [])
      assertEqual(s1->Belt.Set.toArray, [1])
      assertEqual(s2->Belt.Set.toArray, [1, 2])
      assertEqual(s3->Belt.Set.toArray, [1, 2])
      assertEqual(s2, s3)
    }
    ()
  })
  test("diff", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.Set.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))

      assertEqual(Belt.Set.diff(s0, s1)->Belt.Set.toArray, [6])

      assertEqual(Belt.Set.diff(s1, s0)->Belt.Set.toArray, [1, 4])
    }
    ()
  })
  test("eq", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([5, 2, 3], ~id=module(IntCmp))
      let s1 = Belt.Set.fromArray([3, 2, 5], ~id=module(IntCmp))

      assertEqual(Belt.Set.eq(s0, s1), true)
    }
    ()
  })
  test("every", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isEven = x => mod(x, 2) == 0

      let s0 = Belt.Set.fromArray([2, 4, 6, 8], ~id=module(IntCmp))
      assertEqual(s0->Belt.Set.every(isEven), true)
    }
    ()
  })
  test("forEach", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))

      let acc = ref(list{})

      s0->Belt.Set.forEach(
        x => {
          acc := Belt.List.add(acc.contents, x)
        },
      )

      assertEqual(acc.contents, list{6, 5, 3, 2})
    }
    ()
  })
  test("fromArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([1, 3, 2, 4], ~id=module(IntCmp))

      assertEqual(s0->Belt.Set.toArray, [1, 2, 3, 4])
    }
    ()
  })
  test("get", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.Set.get(3), Some(3))
      assertEqual(s0->Belt.Set.get(20), None)
    }
    ()
  })
  test("has", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.Set.fromArray([1, 4, 2, 5], ~id=module(IntCmp))

      assertEqual(set->Belt.Set.has(3), false)
      assertEqual(set->Belt.Set.has(1), true)
    }
    ()
  })
  test("intersect", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.Set.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))

      let intersect = Belt.Set.intersect(s0, s1)

      assertEqual(intersect->Belt.Set.toArray, [2, 3, 5])
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let empty = Belt.Set.fromArray([], ~id=module(IntCmp))
      let notEmpty = Belt.Set.fromArray([1], ~id=module(IntCmp))

      assertEqual(Belt.Set.isEmpty(empty), true)
      assertEqual(Belt.Set.isEmpty(notEmpty), false)
    }
    ()
  })
  test("keep", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isEven = x => mod(x, 2) == 0

      let s0 = Belt.Set.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))
      let s1 = s0->Belt.Set.keep(isEven)

      assertEqual(s1->Belt.Set.toArray, [2, 4])
    }
    ()
  })
  test("make", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.Set.make(~id=module(IntCmp))

      assertEqual(Belt.Set.isEmpty(set), true)
    }
    ()
  })
  test("maximum", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.make(~id=module(IntCmp))
      let s1 = Belt.Set.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.Set.maximum, None)
      assertEqual(s1->Belt.Set.maximum, Some(5))
    }
    ()
  })
  test("mergeMany", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.Set.make(~id=module(IntCmp))

      let newSet = set->Belt.Set.mergeMany([5, 4, 3, 2, 1])

      assertEqual(newSet->Belt.Set.toArray, [1, 2, 3, 4, 5])
    }
    ()
  })
  test("minimum", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.make(~id=module(IntCmp))
      let s1 = Belt.Set.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.Set.minimum, None)
      assertEqual(s1->Belt.Set.minimum, Some(1))
    }
    ()
  })
  test("partition", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isOdd = x => mod(x, 2) != 0

      let s0 = Belt.Set.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))
      let (s1, s2) = s0->Belt.Set.partition(isOdd)

      assertEqual(s1->Belt.Set.toArray, [1, 3, 5])
      assertEqual(s2->Belt.Set.toArray, [2, 4])
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))

      assertEqual(
        s0->Belt.Set.reduce(list{}, (acc, element) => acc->Belt.List.add(element)),
        list{6, 5, 3, 2},
      )
    }
    ()
  })
  test("remove", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([2, 3, 1, 4, 5], ~id=module(IntCmp))
      let s1 = s0->Belt.Set.remove(1)
      let s2 = s1->Belt.Set.remove(3)
      let s3 = s2->Belt.Set.remove(3)

      assertEqual(s1->Belt.Set.toArray, [2, 3, 4, 5])
      assertEqual(s2->Belt.Set.toArray, [2, 4, 5])
      assertEqual(s2, s3)
    }
    ()
  })
  test("removeMany", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.Set.fromArray([1, 2, 3, 4], ~id=module(IntCmp))

      let newSet = set->Belt.Set.removeMany([5, 4, 3, 2, 1])

      assertEqual(newSet->Belt.Set.toArray, [])
    }
    ()
  })
  test("size", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([1, 2, 3, 4], ~id=module(IntCmp))

      assertEqual(s0->Belt.Set.size, 4)
    }
    ()
  })
  test("some", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isOdd = x => mod(x, 2) != 0

      let s0 = Belt.Set.fromArray([1, 2, 4, 6, 8], ~id=module(IntCmp))
      assertEqual(s0->Belt.Set.some(isOdd), true)
    }
    ()
  })
  test("split", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([1, 2, 3, 4, 5], ~id=module(IntCmp))

      let ((smaller, larger), present) = s0->Belt.Set.split(3)

      assertEqual(present, true)
      assertEqual(smaller->Belt.Set.toArray, [1, 2])
      assertEqual(larger->Belt.Set.toArray, [4, 5])
    }
    ()
  })
  test("subset", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.Set.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))
      let s2 = Belt.Set.intersect(s0, s1)

      assertEqual(Belt.Set.subset(s2, s0), true)
      assertEqual(Belt.Set.subset(s2, s1), true)
      assertEqual(Belt.Set.subset(s1, s0), false)
    }
    ()
  })
  test("toArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.Set.toArray, [1, 2, 3, 5])
    }
    ()
  })
  test("toList", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([3, 2, 1, 5], ~id=module(IntCmp))

      assertEqual(s0->Belt.Set.toList, list{1, 2, 3, 5})
    }
    ()
  })
  test("union", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.fromArray([5, 2, 3, 5, 6], ~id=module(IntCmp))
      let s1 = Belt.Set.fromArray([5, 2, 3, 1, 5, 4], ~id=module(IntCmp))
      let union = Belt.Set.union(s0, s1)

      assertEqual(union->Belt.Set.toArray, [1, 2, 3, 4, 5, 6])
    }
    ()
  })
})

describe("Belt_SetDict", () => {
  test("add", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.empty
      let s1 = s0->Belt.Set.Dict.add(1, ~cmp=IntCmp.cmp)
      let s2 = s1->Belt.Set.Dict.add(2, ~cmp=IntCmp.cmp)
      let s3 = s2->Belt.Set.Dict.add(2, ~cmp=IntCmp.cmp)
      assertEqual(s0->Belt.Set.Dict.toArray, [])
      assertEqual(s1->Belt.Set.Dict.toArray, [1])
      assertEqual(s2->Belt.Set.Dict.toArray, [1, 2])
      assertEqual(s3->Belt.Set.Dict.toArray, [1, 2])
      assertEqual(s2, s3)
    }
    ()
  })
  test("diff", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([5, 2, 3, 5, 6], ~cmp=IntCmp.cmp)
      let s1 = Belt.Set.Dict.fromArray([5, 2, 3, 1, 5, 4], ~cmp=IntCmp.cmp)

      let diff1 = Belt.Set.Dict.diff(s0, s1, ~cmp=IntCmp.cmp)
      let diff2 = Belt.Set.Dict.diff(s1, s0, ~cmp=IntCmp.cmp)

      assertEqual(diff1->Belt.Set.Dict.toArray, [6])
      assertEqual(diff2->Belt.Set.Dict.toArray, [1, 4])
    }
    ()
  })
  test("eq", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([5, 2, 3], ~cmp=IntCmp.cmp)
      let s1 = Belt.Set.Dict.fromArray([3, 2, 5], ~cmp=IntCmp.cmp)

      assertEqual(Belt.Set.Dict.eq(s0, s1, ~cmp=IntCmp.cmp), true)
    }
    ()
  })
  test("every", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isEven = x => mod(x, 2) == 0

      let s0 = Belt.Set.Dict.fromArray([2, 4, 6, 8], ~cmp=IntCmp.cmp)
      assertEqual(s0->Belt.Set.Dict.every(isEven), true)
    }
    ()
  })
  test("forEach", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([5, 2, 3, 5, 6], ~cmp=IntCmp.cmp)
      let acc = ref(list{})
      s0->Belt.Set.Dict.forEach(x => acc := Belt.List.add(acc.contents, x))
      assertEqual(acc.contents, list{6, 5, 3, 2})
    }
    ()
  })
  test("fromArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([1, 3, 2, 4], ~cmp=IntCmp.cmp)

      assertEqual(s0->Belt.Set.Dict.toArray, [1, 2, 3, 4])
    }
    ()
  })
  test("get", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([1, 2, 3, 4, 5], ~cmp=IntCmp.cmp)

      assertEqual(s0->Belt.Set.Dict.get(3, ~cmp=IntCmp.cmp), Some(3))
      assertEqual(s0->Belt.Set.Dict.get(20, ~cmp=IntCmp.cmp), None)
    }
    ()
  })
  test("has", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.Set.Dict.fromArray([1, 4, 2, 5], ~cmp=IntCmp.cmp)

      assertEqual(set->Belt.Set.Dict.has(3, ~cmp=IntCmp.cmp), false)
      assertEqual(set->Belt.Set.Dict.has(1, ~cmp=IntCmp.cmp), true)
    }
    ()
  })
  test("intersect", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([5, 2, 3, 5, 6], ~cmp=IntCmp.cmp)
      let s1 = Belt.Set.Dict.fromArray([5, 2, 3, 1, 5, 4], ~cmp=IntCmp.cmp)
      let intersect = Belt.Set.Dict.intersect(s0, s1, ~cmp=IntCmp.cmp)
      assertEqual(intersect->Belt.Set.Dict.toArray, [2, 3, 5])
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let empty = Belt.Set.Dict.fromArray([], ~cmp=IntCmp.cmp)
      let notEmpty = Belt.Set.Dict.fromArray([1], ~cmp=IntCmp.cmp)

      assertEqual(Belt.Set.Dict.isEmpty(empty), true)
      assertEqual(Belt.Set.Dict.isEmpty(notEmpty), false)
    }
    ()
  })
  test("keep", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isEven = x => mod(x, 2) == 0

      let s0 = Belt.Set.Dict.fromArray([1, 2, 3, 4, 5], ~cmp=IntCmp.cmp)
      let s1 = s0->Belt.Set.Dict.keep(isEven)

      assertEqual(s1->Belt.Set.Dict.toArray, [2, 4])
    }
    ()
  })
  test("maximum", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.empty
      let s1 = Belt.Set.Dict.fromArray([3, 2, 1, 5], ~cmp=IntCmp.cmp)

      assertEqual(s0->Belt.Set.Dict.maximum, None)
      assertEqual(s1->Belt.Set.Dict.maximum, Some(5))
    }
    ()
  })
  test("mergeMany", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.Set.Dict.empty

      let newSet = set->Belt.Set.Dict.mergeMany([5, 4, 3, 2, 1], ~cmp=IntCmp.cmp)
      assertEqual(newSet->Belt.Set.Dict.toArray, [1, 2, 3, 4, 5])
    }
    ()
  })
  test("minimum", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.empty
      let s1 = Belt.Set.Dict.fromArray([3, 2, 1, 5], ~cmp=IntCmp.cmp)

      assertEqual(s0->Belt.Set.Dict.minimum, None)
      assertEqual(s1->Belt.Set.Dict.minimum, Some(1))
    }
    ()
  })
  test("partition", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isOdd = x => mod(x, 2) != 0

      let s0 = Belt.Set.Dict.fromArray([1, 2, 3, 4, 5], ~cmp=IntCmp.cmp)
      let (s1, s2) = s0->Belt.Set.Dict.partition(isOdd)

      assertEqual(s1->Belt.Set.Dict.toArray, [1, 3, 5])
      assertEqual(s2->Belt.Set.Dict.toArray, [2, 4])
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([5, 2, 3, 5, 6], ~cmp=IntCmp.cmp)

      assertEqual(
        s0->Belt.Set.Dict.reduce(list{}, (acc, element) => acc->Belt.List.add(element)),
        list{6, 5, 3, 2},
      )
    }
    ()
  })
  test("remove", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([2, 3, 1, 4, 5], ~cmp=IntCmp.cmp)
      let s1 = s0->Belt.Set.Dict.remove(1, ~cmp=IntCmp.cmp)
      let s2 = s1->Belt.Set.Dict.remove(3, ~cmp=IntCmp.cmp)
      let s3 = s2->Belt.Set.Dict.remove(3, ~cmp=IntCmp.cmp)

      assertEqual(s1->Belt.Set.Dict.toArray, [2, 3, 4, 5])
      assertEqual(s2->Belt.Set.Dict.toArray, [2, 4, 5])
      assertEqual(s2, s3)
    }
    ()
  })
  test("removeMany", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let set = Belt.Set.Dict.fromArray([1, 2, 3, 4], ~cmp=IntCmp.cmp)

      let newSet = set->Belt.Set.Dict.removeMany([5, 4, 3, 2, 1], ~cmp=IntCmp.cmp)
      assertEqual(newSet->Belt.Set.Dict.toArray, [])
    }
    ()
  })
  test("size", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([1, 2, 3, 4], ~cmp=IntCmp.cmp)

      assertEqual(s0->Belt.Set.Dict.size, 4)
    }
    ()
  })
  test("some", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let isOdd = x => mod(x, 2) != 0

      let s0 = Belt.Set.Dict.fromArray([1, 2, 4, 6, 8], ~cmp=IntCmp.cmp)
      assertEqual(s0->Belt.Set.Dict.some(isOdd), true)
    }
    ()
  })
  test("split", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([1, 2, 3, 4, 5], ~cmp=IntCmp.cmp)

      let ((smaller, larger), present) = s0->Belt.Set.Dict.split(3, ~cmp=IntCmp.cmp)

      assertEqual(present, true)
      assertEqual(smaller->Belt.Set.Dict.toArray, [1, 2])
      assertEqual(larger->Belt.Set.Dict.toArray, [4, 5])
    }
    ()
  })
  test("subset", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([5, 2, 3, 5, 6], ~cmp=IntCmp.cmp)
      let s1 = Belt.Set.Dict.fromArray([5, 2, 3, 1, 5, 4], ~cmp=IntCmp.cmp)
      let s2 = Belt.Set.Dict.intersect(s0, s1, ~cmp=IntCmp.cmp)
      assertEqual(Belt.Set.Dict.subset(s2, s0, ~cmp=IntCmp.cmp), true)
      assertEqual(Belt.Set.Dict.subset(s2, s1, ~cmp=IntCmp.cmp), true)
      assertEqual(Belt.Set.Dict.subset(s1, s0, ~cmp=IntCmp.cmp), false)
    }
    ()
  })
  test("toArray", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([3, 2, 1, 5], ~cmp=IntCmp.cmp)

      assertEqual(s0->Belt.Set.Dict.toArray, [1, 2, 3, 5])
    }
    ()
  })
  test("toList", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([3, 2, 1, 5], ~cmp=IntCmp.cmp)

      assertEqual(s0->Belt.Set.Dict.toList, list{1, 2, 3, 5})
    }
    ()
  })
  test("union", () => {
    module Test = {
      module IntCmp = Belt.Id.MakeComparable({
        type t = int
        let cmp = Pervasives.compare
      })

      let s0 = Belt.Set.Dict.fromArray([5, 2, 3, 5, 6], ~cmp=IntCmp.cmp)
      let s1 = Belt.Set.Dict.fromArray([5, 2, 3, 1, 5, 4], ~cmp=IntCmp.cmp)
      let union = Belt.Set.Dict.union(s0, s1, ~cmp=IntCmp.cmp)
      assertEqual(union->Belt.Set.Dict.toArray, [1, 2, 3, 4, 5, 6])
    }
    ()
  })
})

describe("Belt_SortArray", () => {
  test("binarySearchBy", () => {
    module Test = {
      assertEqual(
        Belt.SortArray.binarySearchBy([1, 2, 3, 4, 33, 35, 36], 33, Pervasives.compare),
        4,
      )

      assertEqual(
        Int.bitwiseNot(Belt.SortArray.binarySearchBy([1, 3, 5, 7], 4, Pervasives.compare)),
        2,
      )
    }
    ()
  })
  test("strictlySortedLength", () => {
    module Test = {
      assertEqual(Belt.SortArray.strictlySortedLength([1, 2, 3, 4, 3], (x, y) => x < y), 4)

      assertEqual(Belt.SortArray.strictlySortedLength([], (x, y) => x < y), 0)

      assertEqual(Belt.SortArray.strictlySortedLength([1], (x, y) => x < y), 1)

      assertEqual(Belt.SortArray.strictlySortedLength([4, 3, 2, 1], (x, y) => x < y), -4)
    }
    ()
  })
})

describe("Pervasives", () => {
  test("throw", () => {
    module Test = {
      exception MyException(string)

      let result = try {
        throw(MyException("Out of milk"))
      } catch {
      | MyException(message) => "Caught exception: " ++ message
      }

      assertEqual(result, "Caught exception: Out of milk")
    }
    ()
  })
})

describe("Stdlib", () => {
  test("assertEqual", () => {
    module Test = {
      assertEqual(list{1, 2}->List.tailOrThrow, list{2})
    }
    ()
  })
  test("globalThis", () => {
    module Test = {
      assertEqual(typeof(globalThis["setTimeout"]), #function)

      globalThis["myAppName"] = "SuperApp"
      assertEqual(globalThis["myAppName"], "SuperApp")
    }
    ()
  })
  test("null", () => {
    module Test = {
      assertEqual(null->Nullable.toOption, None)
    }
    ()
  })
  test("panic", () => {
    module Test = {
      let caught = try panic("Invariant violated") catch {
      | JsExn(err) => JsExn.message(err)->Option.getOrThrow
      }

      assertEqual(caught, "Panic! Invariant violated")
    }
    ()
  })
  test("typeof", () => {
    module Test = {
      assertEqual(typeof(1), #number)
      assertEqual(typeof("a"), #string)
    }
    ()
  })
  test("undefined", () => {
    module Test = {
      assertEqual(undefined->Nullable.toOption, None)
    }
    ()
  })
})

describe("Stdlib_Array", () => {
  test("at", () => {
    module Test = {
      assertEqual(["a", "b", "c"]->Array.at(0), Some("a"))
      assertEqual(["a", "b", "c"]->Array.at(2), Some("c"))
      assertEqual(["a", "b", "c"]->Array.at(3), None)
      assertEqual(["a", "b", "c"]->Array.at(-1), Some("c"))
      assertEqual(["a", "b", "c"]->Array.at(-3), Some("a"))
      assertEqual(["a", "b", "c"]->Array.at(-4), None)
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(Array.compare([1, 3], [1, 2], Int.compare), Ordering.greater)
      assertEqual(Array.compare([1, 2], [1, 2], Int.compare), Ordering.equal)
    }
    ()
  })
  test("concat", () => {
    module Test = {
      let array1 = ["hi", "hello"]
      let array2 = ["yay", "wehoo"]

      let someArray = array1->Array.concat(array2)

      assertEqual(someArray, ["hi", "hello", "yay", "wehoo"])
    }
    ()
  })
  test("concatAll", () => {
    module Test = {
      let arrays = [["hi", "hello"], ["yay"], ["wehoo"]]

      let result = Array.concatAll(arrays)

      assertEqual(arrays, [["hi", "hello"], ["yay"], ["wehoo"]])
      assertEqual(result, ["hi", "hello", "yay", "wehoo"])
    }
    ()
  })
  test("copy", () => {
    module Test = {
      let myArray = [1, 2, 3]
      let copyOfMyArray = myArray->Array.copy

      assertEqual(copyOfMyArray, [1, 2, 3])
      assertEqual(myArray === copyOfMyArray, false)
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let arr = [100, 101, 102, 103, 104, 105]

      assertEqual(
        arr->Array.copyWithin(~target=1, ~start=2, ~end=5),
        [100, 102, 103, 104, 104, 105],
      )

      assertEqual(arr, [100, 102, 103, 104, 104, 105])
    }
    ()
  })
  test("entries", () => {
    module Test = {
      let array = [5, 6, 7]
      let iterator: IteratorObject.t<(int, int), unit, unknown> = array->Array.entries
      assertEqual(iterator->IteratorObject.asIterable->Array.fromIterable, [(0, 5), (1, 6), (2, 7)])
    }
    ()
  })
  test("equal", () => {
    module Test = {
      assertEqual(Array.equal([1, 2, 3], [1, 2, 3], Int.equal), true)
      assertEqual(Array.equal([1, 2, 3], [1, 3, 2], Int.equal), false)
    }
    ()
  })
  test("every", () => {
    module Test = {
      let array = [1, 2, 3, 4]

      assertEqual(array->Array.every(num => num <= 4), true)

      assertEqual(array->Array.every(num => num === 1), false)
    }
    ()
  })
  test("everyWithIndex", () => {
    module Test = {
      let array = [1, 2, 3, 4]

      assertEqual(array->Array.everyWithIndex((num, index) => index < 5 && num <= 4), true)

      assertEqual(array->Array.everyWithIndex((num, index) => index < 2 && num >= 2), false)
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let myArray = [1, 2, 3, 4]

      myArray->Array.fill(9)
      assertEqual(myArray, [9, 9, 9, 9])

      myArray->Array.fill(0, ~start=1)
      assertEqual(myArray, [9, 0, 0, 0])

      myArray->Array.fill(5, ~start=1, ~end=3)
      assertEqual(myArray, [9, 5, 5, 0])
    }
    ()
  })
  test("filter", () => {
    module Test = {
      assertEqual([1, 2, 3, 4]->Array.filter(num => num > 2), [3, 4])
    }
    ()
  })
  test("filterMap", () => {
    module Test = {
      assertEqual(
        ["Hello", "Hi", "Good bye"]->Array.filterMap(
          item =>
            switch item {
            | "Hello" => Some(item->String.length)
            | _ => None
            },
        ),
        [5],
      )

      assertEqual(
        [1, 2, 3, 4, 5, 6]->Array.filterMap(n => mod(n, 2) == 0 ? Some(n * n) : None),
        [4, 16, 36],
      )

      assertEqual(Array.filterMap([1, 2, 3, 4, 5, 6], _ => None), [])

      assertEqual(Array.filterMap([], n => mod(n, 2) == 0 ? Some(n * n) : None), [])
    }
    ()
  })
  test("filterMapWithIndex", () => {
    module Test = {
      assertEqual(
        ["Hello", "Hi", "Good bye"]->Array.filterMapWithIndex(
          (item, index) =>
            switch item {
            | "Hello" => Some(index)
            | _ => None
            },
        ),
        [0],
      )
    }
    ()
  })
  test("filterWithIndex", () => {
    module Test = {
      assertEqual(
        [1, 2, 3, 4]->Array.filterWithIndex((num, index) => index === 0 || num === 2),
        [1, 2],
      )
    }
    ()
  })
  test("find", () => {
    module Test = {
      type languages = ReScript | TypeScript | JavaScript

      let array = [ReScript, TypeScript, JavaScript]

      assertEqual(array->Array.find(item => item == ReScript), Some(ReScript))
    }
    ()
  })
  test("findIndex", () => {
    module Test = {
      type languages = ReScript | TypeScript | JavaScript

      let array = [ReScript, JavaScript]

      assertEqual(array->Array.findIndex(item => item == ReScript), 0)

      assertEqual(array->Array.findIndex(item => item == TypeScript), -1)
    }
    ()
  })
  test("findIndexOpt", () => {
    module Test = {
      type languages = ReScript | TypeScript | JavaScript

      let array = [ReScript, TypeScript, JavaScript]

      assertEqual(array->Array.findIndexOpt(item => item == ReScript), Some(0))
    }
    ()
  })
  test("findIndexWithIndex", () => {
    module Test = {
      type languages = ReScript | TypeScript | JavaScript

      let array = [ReScript, JavaScript]

      let isReScriptFirst =
        array->Array.findIndexWithIndex((item, index) => index === 0 && item == ReScript)

      let isTypeScriptFirst =
        array->Array.findIndexWithIndex((item, index) => index === 0 && item == TypeScript)

      assertEqual(isReScriptFirst, 0)
      assertEqual(isTypeScriptFirst, -1)
    }
    ()
  })
  test("findLast", () => {
    module Test = {
      let array = [1, 2, 3]

      assertEqual(array->Array.findLast(item => item > 0), Some(3))
    }
    ()
  })
  test("findLastIndex", () => {
    module Test = {
      type languages = ReScript | TypeScript | JavaScript

      let array = [ReScript, JavaScript, ReScript]

      assertEqual(array->Array.findLastIndex(item => item == ReScript), 2)

      assertEqual(array->Array.findLastIndex(item => item == TypeScript), -1)
    }
    ()
  })
  test("findLastIndexOpt", () => {
    module Test = {
      let array = ["hello", "world", "!"]

      assertEqual(array->Array.findLastIndexOpt(item => item->String.includes("o")), Some(1))
    }
    ()
  })
  test("findLastIndexWithIndex", () => {
    module Test = {
      type languages = ReScript | TypeScript | JavaScript

      let array = [ReScript, JavaScript, JavaScript, ReScript]

      let isReScriptLast =
        array->Array.findLastIndexWithIndex((item, index) => index === 3 && item == ReScript)

      let isTypeScriptLast =
        array->Array.findLastIndexWithIndex((item, index) => index === 3 && item == TypeScript)

      assertEqual(isReScriptLast, 3)
      assertEqual(isTypeScriptLast, -1)
    }
    ()
  })
  test("findLastWithIndex", () => {
    module Test = {
      let array = [1, 2, 3]

      assertEqual(array->Array.findLastWithIndex((item, index) => index < 2 && item > 0), Some(2))
    }
    ()
  })
  test("findMap", () => {
    module Test = {
      assertEqual(Array.findMap([1, 2, 3], n => mod(n, 2) == 0 ? Some(n - 2) : None), Some(0))

      assertEqual(
        Array.findMap([1, 2, 3, 4, 5, 6], n => mod(n, 2) == 0 ? Some(n - 8) : None),
        Some(-6),
      )

      assertEqual(Array.findMap([1, 2, 3, 4, 5, 6], _ => None), None)

      assertEqual(Array.findMap([], n => mod(n, 2) == 0 ? Some(n * n) : None), None)
    }
    ()
  })
  test("findWithIndex", () => {
    module Test = {
      type languages = ReScript | TypeScript | JavaScript

      let array = [TypeScript, JavaScript, ReScript]

      assertEqual(
        array->Array.findWithIndex((item, index) => index > 1 && item == ReScript),
        Some(ReScript),
      )
    }
    ()
  })
  test("flat", () => {
    module Test = {
      assertEqual([[1], [2], [3, 4]]->Array.flat, [1, 2, 3, 4])
    }
    ()
  })
  test("flatMap", () => {
    module Test = {
      type language = ReScript | TypeScript | JavaScript

      let array = [ReScript, TypeScript, JavaScript]

      assertEqual(
        array->Array.flatMap(
          item =>
            switch item {
            | ReScript => [1, 2, 3]
            | TypeScript => [4, 5, 6]
            | JavaScript => [7, 8, 9]
            },
        ),
        [1, 2, 3, 4, 5, 6, 7, 8, 9],
      )
    }
    ()
  })
  test("flatMapWithIndex", () => {
    module Test = {
      type language = ReScript | TypeScript | JavaScript

      let array = [ReScript, TypeScript, JavaScript]

      assertEqual(
        array->Array.flatMapWithIndex(
          (item, index) =>
            switch item {
            | ReScript => [index]
            | TypeScript => [index, index + 1]
            | JavaScript => [index, index + 1, index + 2]
            },
        ),
        [0, 1, 2, 2, 3, 4],
      )
    }
    ()
  })
  test("fromArrayLike", () => {
    module Test = {
      let source: Array.arrayLike<int> = %raw(`{0: 10, 1: 20, length: 2}`)
      assertEqual(Array.fromArrayLike(source), [10, 20])
    }
    ()
  })
  test("fromArrayLikeWithMap", () => {
    module Test = {
      let source: Array.arrayLike<int> = %raw(`{0: 1, 1: 2, length: 2}`)
      assertEqual(Array.fromArrayLikeWithMap(source, x => x * 10), [10, 20])
    }
    ()
  })
  test("fromInitializer", () => {
    module Test = {
      assertEqual(Array.fromInitializer(~length=3, i => i + 3), [3, 4, 5])

      assertEqual(Array.fromInitializer(~length=7, i => i + 3), [3, 4, 5, 6, 7, 8, 9])
    }
    ()
  })
  test("fromIterable", () => {
    module Test = {
      assertEqual(
        Map.fromArray([("foo", 1), ("bar", 2)])
        ->Map.values
        ->IteratorObject.asIterable
        ->Array.fromIterable,
        [1, 2],
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(Array.fromString("abcde"), ["a", "b", "c", "d", "e"])
    }
    ()
  })
  test("get", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]

      assertEqual(array->Array.get(0), Some("Hello"))

      assertEqual(array->Array.get(3), None)
    }
    ()
  })
  test("getSymbol", () => {
    module Test = {
      let key = Symbol.make("meta")
      let items = []
      items->Array.setSymbol(key, "hello")
      assertEqual(Array.getSymbol(items, key), Some("hello"))
    }
    ()
  })
  test("getSymbolUnsafe", () => {
    module Test = {
      let key = Symbol.make("meta")
      let items = []
      items->Array.setSymbol(key, "hello")
      assertEqual(Array.getSymbolUnsafe(items, key), "hello")
    }
    ()
  })
  test("includes", () => {
    module Test = {
      assertEqual([1, 2]->Array.includes(1), true)
      assertEqual([1, 2]->Array.includes(3), false)
      assertEqual([Float.Constants.nan]->Array.includes(Float.Constants.nan), true)

      assertEqual([{"language": "ReScript"}]->Array.includes({"language": "ReScript"}), false) // false, because objects compare by reference
    }
    ()
  })
  test("indexOf", () => {
    module Test = {
      assertEqual([1, 2]->Array.indexOf(2), 1)
      assertEqual([1, 2]->Array.indexOf(3), -1)
      assertEqual([1, 2, 1, 2]->Array.indexOf(2, ~from=2), 3)

      assertEqual([{"language": "ReScript"}]->Array.indexOf({"language": "ReScript"}), -1) // -1, because of strict equality
    }
    ()
  })
  test("indexOfOpt", () => {
    module Test = {
      assertEqual([1, 2]->Array.indexOfOpt(2), Some(1))
      assertEqual([1, 2]->Array.indexOfOpt(3), None)
      assertEqual([{"language": "ReScript"}]->Array.indexOfOpt({"language": "ReScript"}), None) // None, because of strict equality
    }
    ()
  })
  test("isArray", () => {
    module Test = {
      assertEqual(Array.isArray([1, 2, 3]), true)
      assertEqual(Array.isArray("not an array"), false)
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      []->Array.isEmpty->assertEqual(true)
      [1, 2, 3]->Array.isEmpty->assertEqual(false)

      let emptyArray = []
      emptyArray->Array.isEmpty->assertEqual(true)

      let nonEmptyArray = ["hello"]
      nonEmptyArray->Array.isEmpty->assertEqual(false)
    }
    ()
  })
  test("join", () => {
    module Test = {
      assertEqual(["One", "Two", "Three"]->Array.join(" -- "), "One -- Two -- Three")
    }
    ()
  })
  test("joinUnsafe", () => {
    module Test = {
      assertEqual([1, 2, 3]->Array.joinUnsafe(" -- "), "1 -- 2 -- 3")
    }
    ()
  })
  test("keepSome", () => {
    module Test = {
      assertEqual(Array.keepSome([Some(1), None, Some(3)]), [1, 3])

      assertEqual(Array.keepSome([Some(1), Some(2), Some(3)]), [1, 2, 3])

      assertEqual(Array.keepSome([None, None, None]), [])

      assertEqual(Array.keepSome([]), [])
    }
    ()
  })
  test("last", () => {
    module Test = {
      assertEqual(["Hello", "Hi", "Good bye"]->Array.last, Some("Good bye"))

      assertEqual([]->Array.last, None)
    }
    ()
  })
  test("lastIndexOf", () => {
    module Test = {
      assertEqual([1, 2, 1, 2]->Array.lastIndexOf(2), 3)
      assertEqual([1, 2]->Array.lastIndexOf(3), -1)
      assertEqual([1, 2, 1, 2]->Array.lastIndexOf(2, ~from=2), 1)

      assertEqual([{"language": "ReScript"}]->Array.lastIndexOf({"language": "ReScript"}), -1) // -1, because of strict equality
    }
    ()
  })
  test("length", () => {
    module Test = {
      let someArray = ["hi", "hello"]

      assertEqual(someArray->Array.length, 2)
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(Array.make(~length=3, #apple), [#apple, #apple, #apple])
      assertEqual(Array.make(~length=6, 7), [7, 7, 7, 7, 7, 7])
    }
    ()
  })
  test("map", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]
      let mappedArray = array->Array.map(greeting => greeting ++ " to you")

      assertEqual(mappedArray, ["Hello to you", "Hi to you", "Good bye to you"])
    }
    ()
  })
  test("mapWithIndex", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]

      let mappedArray =
        array->Array.mapWithIndex(
          (greeting, index) => greeting ++ " at position " ++ Int.toString(index),
        )

      assertEqual(
        mappedArray,
        ["Hello at position 0", "Hi at position 1", "Good bye at position 2"],
      )
    }
    ()
  })
  test("partition", () => {
    module Test = {
      assertEqual(Array.partition([1, 2, 3, 4, 5], x => mod(x, 2) == 0), ([2, 4], [1, 3, 5]))

      assertEqual(Array.partition([1, 2, 3, 4, 5], x => mod(x, 2) != 0), ([1, 3, 5], [2, 4]))
    }
    ()
  })
  test("pop", () => {
    module Test = {
      let someArray = ["hi", "hello"]

      assertEqual(someArray->Array.pop, Some("hello"))

      assertEqual(someArray, ["hi"]) // Notice last item is gone.
    }
    ()
  })
  test("push", () => {
    module Test = {
      let someArray = ["hi", "hello"]

      someArray->Array.push("yay")

      assertEqual(someArray, ["hi", "hello", "yay"])
    }
    ()
  })
  test("pushMany", () => {
    module Test = {
      let someArray = ["hi", "hello"]

      someArray->Array.pushMany(["yay", "wehoo"])
      assertEqual(someArray, ["hi", "hello", "yay", "wehoo"])
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      assertEqual(Array.reduce([2, 3, 4], 1, (a, b) => a + b), 10)

      assertEqual(Array.reduce(["a", "b", "c", "d"], "", (a, b) => a ++ b), "abcd")

      assertEqual([1, 2, 3]->Array.reduce(list{}, List.add), list{3, 2, 1})

      assertEqual(Array.reduce([], list{}, List.add), list{})
    }
    ()
  })
  test("reduceRight", () => {
    module Test = {
      assertEqual(Array.reduceRight(["a", "b", "c", "d"], "", (a, b) => a ++ b), "dcba")

      assertEqual(Array.reduceRight([1, 2, 3], list{}, List.add), list{1, 2, 3})

      assertEqual(Array.reduceRight([], list{}, List.add), list{})
    }
    ()
  })
  test("reduceRightWithIndex", () => {
    module Test = {
      assertEqual(Array.reduceRightWithIndex([1, 2, 3, 4], 0, (acc, x, i) => acc + x + i), 16)

      assertEqual(
        Array.reduceRightWithIndex([], list{}, (acc, v, i) => list{v + i, ...acc}),
        list{},
      )
    }
    ()
  })
  test("reduceWithIndex", () => {
    module Test = {
      assertEqual(Array.reduceWithIndex([1, 2, 3, 4], 0, (acc, x, i) => acc + x + i), 16)

      assertEqual(
        Array.reduceWithIndex([1, 2, 3], list{}, (acc, v, i) => list{v + i, ...acc}),
        list{5, 3, 1},
      )

      assertEqual(Array.reduceWithIndex([], list{}, (acc, v, i) => list{v + i, ...acc}), list{})
    }
    ()
  })
  test("removeInPlace", () => {
    module Test = {
      let array = []
      array->Array.removeInPlace(0)
      assertEqual(array, []) // Removing from an empty array does nothing

      let array2 = ["Hello", "Hi", "Good bye"]
      array2->Array.removeInPlace(1)
      assertEqual(array2, ["Hello", "Good bye"]) // Removes the item at index 1
    }
    ()
  })
  test("reverse", () => {
    module Test = {
      let someArray = ["hi", "hello"]
      someArray->Array.reverse

      assertEqual(someArray, ["hello", "hi"])
    }
    ()
  })
  test("set", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]
      array->Array.set(1, "Hello")

      assertEqual(array[1], Some("Hello"))
    }
    ()
  })
  test("setSymbol", () => {
    module Test = {
      let key = Symbol.make("count")
      let items = []
      items->Array.setSymbol(key, 5)
      assertEqual(Array.getSymbol(items, key), Some(5))
    }
    ()
  })
  test("setUnsafe", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]
      array->Array.setUnsafe(1, "Hello")

      assertEqual(array[1], Some("Hello"))
    }
    ()
  })
  test("shift", () => {
    module Test = {
      let someArray = ["hi", "hello"]

      assertEqual(someArray->Array.shift, Some("hi"))

      assertEqual(someArray, ["hello"]) // Notice first item is gone.
    }
    ()
  })
  test("shuffle", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]
      array->Array.shuffle
      Console.log(array)

      let array2 = [1, 2, 3]
      array2->Array.shuffle

      assertEqual(array2->Array.length, 3)
    }
    ()
  })
  test("slice", () => {
    module Test = {
      assertEqual([1, 2, 3, 4]->Array.slice(~start=1, ~end=3), [2, 3])
      assertEqual([1, 2, 3, 4]->Array.slice(~start=1), [2, 3, 4])
      assertEqual([1, 2, 3, 4]->Array.slice, [1, 2, 3, 4])
    }
    ()
  })
  test("some", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]

      assertEqual(array->Array.some(greeting => greeting === "Hello"), true)
    }
    ()
  })
  test("someWithIndex", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]

      assertEqual(
        array->Array.someWithIndex((greeting, index) => greeting === "Hello" && index === 0),
        true,
      )
    }
    ()
  })
  test("sort", () => {
    module Test = {
      let array = [3, 2, 1]
      array->Array.sort((a, b) => Int.toFloat(a - b))
      assertEqual(array, [1, 2, 3])
    }
    ()
  })
  test("splice", () => {
    module Test = {
      let items = ["a", "b", "c"]
      items->Array.splice(~start=1, ~remove=1, ~insert=["x"])
      assertEqual(items, ["a", "x", "c"])
    }
    ()
  })
  test("toLocaleString", () => {
    module Test = {
      assertEqual(["apple", "banana"]->Array.toLocaleString, "apple,banana")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let someArray = ["hi", "hello"]
      let reversed = someArray->Array.toReversed

      assertEqual(reversed, ["hello", "hi"])
      assertEqual(someArray, ["hi", "hello"]) // Original unchanged
    }
    ()
  })
  test("toShuffled", () => {
    module Test = {
      let array = ["Hello", "Hi", "Good bye"]
      let shuffledArray = array->Array.toShuffled
      Console.log(shuffledArray)

      assertEqual(Array.toShuffled([1, 2, 3])->Array.length, 3)
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let someArray = [3, 2, 1]

      assertEqual(someArray->Array.toSorted(Int.compare), [1, 2, 3])

      assertEqual(someArray, [3, 2, 1]) // Original unchanged
    }
    ()
  })
  test("toSpliced", () => {
    module Test = {
      let original = [1, 2, 3]
      let updated = original->Array.toSpliced(~start=1, ~remove=1, ~insert=[10])
      assertEqual(updated, [1, 10, 3])
      assertEqual(original, [1, 2, 3])
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual([1, 2, 3, 4]->Array.toString, "1,2,3,4")
    }
    ()
  })
  test("unshift", () => {
    module Test = {
      let someArray = ["hi", "hello"]
      someArray->Array.unshift("yay")
      assertEqual(someArray, ["yay", "hi", "hello"])
    }
    ()
  })
  test("unshiftMany", () => {
    module Test = {
      let someArray = ["hi", "hello"]
      someArray->Array.unshiftMany(["yay", "wehoo"])
      assertEqual(someArray, ["yay", "wehoo", "hi", "hello"])
    }
    ()
  })
  test("unzip", () => {
    module Test = {
      assertEqual(Array.unzip([(1, 2), (3, 4)]), ([1, 3], [2, 4]))

      assertEqual(Array.unzip([(1, 2), (3, 4), (5, 6), (7, 8)]), ([1, 3, 5, 7], [2, 4, 6, 8]))
    }
    ()
  })
  test("values", () => {
    module Test = {
      let array = [5, 6, 7]
      let iterator: IteratorObject.t<int, unit, unknown> = array->Array.values
      assertEqual(iterator->IteratorObject.asIterable->Array.fromIterable, [5, 6, 7])
    }
    ()
  })
  test("with", () => {
    module Test = {
      let original = ["a", "b", "c"]
      let replaced = original->Array.with(1, "x")
      assertEqual(replaced, ["a", "x", "c"])
      assertEqual(original, ["a", "b", "c"])
    }
    ()
  })
  test("zip", () => {
    module Test = {
      assertEqual(Array.zip([1, 2], [3, 4, 5]), [(1, 3), (2, 4)])
    }
    ()
  })
  test("zipBy", () => {
    module Test = {
      assertEqual(Array.zipBy([1, 2, 3], [4, 5], (a, b) => 2 * a + b), [6, 9])
    }
    ()
  })
})

describe("Stdlib_ArrayBuffer", () => {
  test("byteLength", () => {
    module Test = {
      let buffer = ArrayBuffer.make(16)
      assertEqual(ArrayBuffer.byteLength(buffer), 16)
    }
    ()
  })
  test("make", () => {
    module Test = {
      let buffer = ArrayBuffer.make(8)
      assertEqual(ArrayBuffer.byteLength(buffer), 8)
    }
    ()
  })
  test("slice", () => {
    module Test = {
      let buffer = ArrayBuffer.make(16)
      let sliced = buffer->ArrayBuffer.slice(~start=4, ~end=12)
      assertEqual(ArrayBuffer.byteLength(sliced), 8)
    }
    ()
  })
})

describe("Stdlib_BigInt", () => {
  test("add", () => {
    module Test = {
      assertEqual(BigInt.add(5n, 3n), 8n)
      assertEqual(BigInt.add(-2n, 7n), 5n)
    }
    ()
  })
  test("asIntN", () => {
    module Test = {
      assertEqual(BigInt.asIntN(~width=4, 25n), -7n)
      assertEqual(BigInt.asIntN(~width=4, 3n), 3n)
    }
    ()
  })
  test("asUintN", () => {
    module Test = {
      assertEqual(BigInt.asUintN(~width=4, 25n), 9n)
      assertEqual(BigInt.asUintN(~width=4, 3n), 3n)
    }
    ()
  })
  test("bitwiseAnd", () => {
    module Test = {
      assertEqual(BigInt.bitwiseAnd(7n, 4n), 4n)
      assertEqual(BigInt.bitwiseAnd(15n, 8n), 8n)
    }
    ()
  })
  test("bitwiseNot", () => {
    module Test = {
      assertEqual(BigInt.bitwiseNot(2n), -3n)
      assertEqual(BigInt.bitwiseNot(-1n), 0n)
    }
    ()
  })
  test("bitwiseOr", () => {
    module Test = {
      assertEqual(BigInt.bitwiseOr(7n, 4n), 7n)
      assertEqual(BigInt.bitwiseOr(8n, 4n), 12n)
    }
    ()
  })
  test("bitwiseXor", () => {
    module Test = {
      assertEqual(BigInt.bitwiseXor(7n, 4n), 3n)
      assertEqual(BigInt.bitwiseXor(15n, 8n), 7n)
    }
    ()
  })
  test("div", () => {
    module Test = {
      assertEqual(BigInt.div(15n, 3n), 5n)
      assertEqual(BigInt.div(14n, 3n), 4n)
    }
    ()
  })
  test("fromFloat", () => {
    module Test = {
      assertEqual(BigInt.fromFloat(123.0), Some(123n))
      assertEqual(BigInt.fromFloat(0.0), Some(0n))
      assertEqual(BigInt.fromFloat(-456.0), Some(-456n))
      assertEqual(BigInt.fromFloat(123.5), None)
    }
    ()
  })
  test("fromFloatOrThrow", () => {
    module Test = {
      assertEqual(BigInt.fromFloatOrThrow(123.0), 123n)

      assertEqual(BigInt.fromFloatOrThrow(0.0), 0n)

      assertEqual(BigInt.fromFloatOrThrow(-456.0), -456n)

      /* This will throw an exception */
      switch BigInt.fromFloatOrThrow(123.5) {
      | exception JsExn(_error) => assert(true)
      | _bigInt => assert(false)
      }
    }
    ()
  })
  test("fromInt", () => {
    module Test = {
      assertEqual(BigInt.fromInt(123), 123n)
      assertEqual(BigInt.fromInt(0), 0n)
      assertEqual(BigInt.fromInt(-456), -456n)
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(BigInt.fromString("123"), Some(123n))

      assertEqual(BigInt.fromString(""), Some(0n))

      assertEqual(BigInt.fromString("0x11"), Some(17n))

      assertEqual(BigInt.fromString("0b11"), Some(3n))

      assertEqual(BigInt.fromString("0o11"), Some(9n))

      assertEqual(BigInt.fromString("invalid"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(BigInt.fromStringOrThrow("123"), 123n)

      assertEqual(BigInt.fromStringOrThrow(""), 0n)

      assertEqual(BigInt.fromStringOrThrow("0x11"), 17n)

      assertEqual(BigInt.fromStringOrThrow("0b11"), 3n)

      assertEqual(BigInt.fromStringOrThrow("0o11"), 9n)

      /* catch exception */
      switch BigInt.fromStringOrThrow("a") {
      | exception JsExn(_error) => assert(true)
      | _bigInt => assert(false)
      }
    }
    ()
  })
  test("mod", () => {
    module Test = {
      assertEqual(BigInt.mod(15n, 4n), 3n)
      assertEqual(BigInt.mod(14n, 3n), 2n)
    }
    ()
  })
  test("mul", () => {
    module Test = {
      assertEqual(BigInt.mul(5n, 3n), 15n)
      assertEqual(BigInt.mul(-2n, 7n), -14n)
    }
    ()
  })
  test("shiftLeft", () => {
    module Test = {
      assertEqual(BigInt.shiftLeft(4n, 1n), 8n)
      assertEqual(BigInt.shiftLeft(1n, 3n), 8n)
    }
    ()
  })
  test("shiftRight", () => {
    module Test = {
      assertEqual(BigInt.shiftRight(8n, 1n), 4n)
      assertEqual(BigInt.shiftRight(16n, 2n), 4n)
    }
    ()
  })
  test("sub", () => {
    module Test = {
      assertEqual(BigInt.sub(8n, 3n), 5n)
      assertEqual(BigInt.sub(2n, 7n), -5n)
    }
    ()
  })
  test("toFloat", () => {
    module Test = {
      assertEqual(BigInt.toFloat(123n), 123.0)
      assertEqual(BigInt.toFloat(0n), 0.0)
      assertEqual(BigInt.toFloat(-456n), -456.0)
    }
    ()
  })
  test("toInt", () => {
    module Test = {
      assertEqual(BigInt.toInt(123n), 123)
      assertEqual(BigInt.toInt(0n), 0)
      assertEqual(BigInt.toInt(-456n), -456)
    }
    ()
  })
  test("toLocaleString", () => {
    module Test = {
      assertEqual(BigInt.toString(123n), "123")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(BigInt.toString(123n), "123")
    }
    ()
  })
})

describe("Stdlib_BigInt64Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_BigUint64Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Bool", () => {
  test("compare", () => {
    module Test = {
      assertEqual(Bool.compare(true, true), Ordering.equal)
      assertEqual(Bool.compare(false, false), Ordering.equal)
      assertEqual(Bool.compare(true, false), Ordering.greater)
      assertEqual(Bool.compare(false, true), Ordering.less)
    }
    ()
  })
  test("equal", () => {
    module Test = {
      assertEqual(Bool.equal(true, true), true)
      assertEqual(Bool.equal(false, false), true)
      assertEqual(Bool.equal(true, false), false)
      assertEqual(Bool.equal(false, true), false)
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(Bool.fromString("true"), Some(true))
      assertEqual(Bool.fromString("false"), Some(false))
      assertEqual(Bool.fromString("notAValidBoolean"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(Bool.fromStringOrThrow("true"), true)
      assertEqual(Bool.fromStringOrThrow("false"), false)

      switch Bool.fromStringOrThrow("notAValidBoolean") {
      | exception Invalid_argument(_) => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Bool.toString(true), "true")
      assertEqual(Bool.toString(false), "false")
    }
    ()
  })
})

describe("Stdlib_DataView", () => {
  test("buffer", () => {
    module Test = {
      let array_buffer = ArrayBuffer.make(16)
      let dv = DataView.fromBuffer(array_buffer)
      assertEqual(DataView.buffer(dv), array_buffer)
    }
    ()
  })
  test("byteLength", () => {
    module Test = {
      let array_buffer = ArrayBuffer.make(16)
      let dv = DataView.fromBuffer(array_buffer)
      assertEqual(DataView.byteLength(dv), 16)
    }
    ()
  })
  test("byteOffset", () => {
    module Test = {
      let array_buffer = ArrayBuffer.make(16)
      let dv = DataView.fromBuffer(array_buffer, ~byteOffset=4)
      assertEqual(DataView.byteOffset(dv), 4)
    }
    ()
  })
  test("getBigInt64", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setBigInt64(0, -123456789n)
      dv->DataView.setBigInt64(8, -123456789n, ~littleEndian=true)
      assertEqual(DataView.getBigInt64(dv, 0), -123456789n)
      assertEqual(DataView.getBigInt64(dv, 8, ~littleEndian=true), -123456789n)
    }
    ()
  })
  test("getBigUint64", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setBigUint64(0, 123456789n)
      dv->DataView.setBigUint64(8, 123456789n, ~littleEndian=true)
      assertEqual(DataView.getBigUint64(dv, 0), 123456789n)
      assertEqual(DataView.getBigUint64(dv, 8, ~littleEndian=true), 123456789n)
    }
    ()
  })
  test("getFloat16", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setFloat16(0, 1.5)
      dv->DataView.setFloat16(2, 1.5, ~littleEndian=true)
      assertEqual(DataView.getFloat16(dv, 0), 1.5)
      assertEqual(DataView.getFloat16(dv, 2, ~littleEndian=true), 1.5)
    }
    ()
  })
  test("getFloat64", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setFloat64(0, 6.28)
      dv->DataView.setFloat64(8, 6.28, ~littleEndian=true)
      assertEqual(DataView.getFloat64(dv, 0), 6.28)
      assertEqual(DataView.getFloat64(dv, 8, ~littleEndian=true), 6.28)
    }
    ()
  })
  test("getInt16", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setInt16(0, -1234)
      dv->DataView.setInt16(2, -1234, ~littleEndian=true)
      assertEqual(DataView.getInt16(dv, 0), -1234)
      assertEqual(DataView.getInt16(dv, 2, ~littleEndian=true), -1234)
    }
    ()
  })
  test("getInt32", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setInt32(0, -123456)
      dv->DataView.setInt32(4, -123456, ~littleEndian=true)
      assertEqual(DataView.getInt32(dv, 0), -123456)
      assertEqual(DataView.getInt32(dv, 4, ~littleEndian=true), -123456)
    }
    ()
  })
  test("getInt8", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setInt8(0, -12)
      assertEqual(DataView.getInt8(dv, 0), -12)
    }
    ()
  })
  test("getUint16", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setUint16(0, 1234)
      dv->DataView.setUint16(2, 1234, ~littleEndian=true)
      assertEqual(DataView.getUint16(dv, 0), 1234)
      assertEqual(DataView.getUint16(dv, 2, ~littleEndian=true), 1234)
    }
    ()
  })
  test("getUint32", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setUint32(0, 123456)
      dv->DataView.setUint32(4, 123456, ~littleEndian=true)
      assertEqual(DataView.getUint32(dv, 0), 123456)
      assertEqual(DataView.getUint32(dv, 4, ~littleEndian=true), 123456)
    }
    ()
  })
  test("getUint8", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      dv->DataView.setUint8(1, 255)
      assertEqual(DataView.getUint8(dv, 1), 255)
    }
    ()
  })
  test("setBigInt64", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setBigInt64(dv, 0, -123456789n)
      DataView.setBigInt64(dv, 8, -123456789n, ~littleEndian=true)
      assertEqual(dv->DataView.getBigInt64(0), -123456789n)
      assertEqual(dv->DataView.getBigInt64(8, ~littleEndian=true), -123456789n)
    }
    ()
  })
  test("setBigUint64", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setBigUint64(dv, 0, 123456789n)
      DataView.setBigUint64(dv, 8, 123456789n, ~littleEndian=true)
      assertEqual(dv->DataView.getBigUint64(0), 123456789n)
      assertEqual(dv->DataView.getBigUint64(8, ~littleEndian=true), 123456789n)
    }
    ()
  })
  test("setFloat16", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setFloat16(dv, 0, 1.5)
      DataView.setFloat16(dv, 2, 1.5, ~littleEndian=true)
      assertEqual(dv->DataView.getFloat16(0), 1.5)
      assertEqual(dv->DataView.getFloat16(2, ~littleEndian=true), 1.5)
    }
    ()
  })
  test("setFloat64", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setFloat64(dv, 0, 6.28)
      DataView.setFloat64(dv, 8, 6.28, ~littleEndian=true)
      assertEqual(dv->DataView.getFloat64(0), 6.28)
      assertEqual(dv->DataView.getFloat64(8, ~littleEndian=true), 6.28)
    }
    ()
  })
  test("setInt16", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setInt16(dv, 0, -1234)
      DataView.setInt16(dv, 2, -1234, ~littleEndian=true)
      assertEqual(dv->DataView.getInt16(0), -1234)
      assertEqual(dv->DataView.getInt16(2, ~littleEndian=true), -1234)
    }
    ()
  })
  test("setInt32", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setInt32(dv, 0, -123456)
      DataView.setInt32(dv, 4, -123456, ~littleEndian=true)
      assertEqual(dv->DataView.getInt32(0), -123456)
      assertEqual(dv->DataView.getInt32(4, ~littleEndian=true), -123456)
    }
    ()
  })
  test("setInt8", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setInt8(dv, 0, -12)
      assertEqual(dv->DataView.getInt8(0), -12)
    }
    ()
  })
  test("setUint16", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setUint16(dv, 0, 1234)
      DataView.setUint16(dv, 2, 1234, ~littleEndian=true)
      assertEqual(dv->DataView.getUint16(0), 1234)
      assertEqual(dv->DataView.getUint16(2, ~littleEndian=true), 1234)
    }
    ()
  })
  test("setUint32", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setUint32(dv, 0, 123456)
      DataView.setUint32(dv, 4, 123456, ~littleEndian=true)
      assertEqual(dv->DataView.getUint32(0), 123456)
      assertEqual(dv->DataView.getUint32(4, ~littleEndian=true), 123456)
    }
    ()
  })
  test("setUint8", () => {
    module Test = {
      let dv = DataView.fromBuffer(ArrayBuffer.make(16))
      DataView.setUint8(dv, 0, 255)
      assertEqual(dv->DataView.getUint8(0), 255)
    }
    ()
  })
})

describe("Stdlib_Date", () => {
  test("compare", () => {
    module Test = {
      assertEqual(
        Date.compare(Date.fromString("2023-01-01"), Date.fromString("2023-01-01")),
        Ordering.equal,
      )

      assertEqual(
        Date.compare(Date.fromString("2023-01-01"), Date.fromString("2023-01-02")),
        Ordering.less,
      )

      assertEqual(
        Date.compare(Date.fromString("2023-01-02"), Date.fromString("2023-01-01")),
        Ordering.greater,
      )
    }
    ()
  })
  test("equal", () => {
    module Test = {
      assertEqual(Date.equal(Date.fromString("2023-01-01"), Date.fromString("2023-01-01")), true)
      assertEqual(Date.equal(Date.fromString("2023-01-01"), Date.fromString("2023-01-02")), false)
    }
    ()
  })
  test("toTemporalInstant", () => {
    module Test = {
      assertEqual(
        Date.fromTime(0.)->Date.toTemporalInstant->Temporal.Instant.toString,
        "1970-01-01T00:00:00Z",
      )
    }
    ()
  })
})

describe("Stdlib_Dict", () => {
  test("assignMany", () => {
    module Test = {
      let target = dict{"firstKey": 1}
      let result = target->Dict.assignMany([dict{"someKey": 2}, dict{"someKey": 3, "someKey2": 4}])

      assertEqual(result, dict{"firstKey": 1, "someKey": 3, "someKey2": 4})
      assertEqual(result === target, true)
    }
    ()
  })
  test("concat", () => {
    module Test = {
      let dict1 = dict{"firstKey": 1}
      let dict2 = dict{"firstKey": 2, "someKey": 3}

      let merged = dict1->Dict.concat(dict2)

      assertEqual(dict1, dict{"firstKey": 1})
      assertEqual(merged, dict{"firstKey": 2, "someKey": 3})
      assertEqual(merged === dict1, false)
    }
    ()
  })
  test("concatAll", () => {
    module Test = {
      let dict1 = dict{"firstKey": 1}
      let dict2 = dict{"someKey": 2}
      let dict3 = dict{"someKey": 3, "someKey2": 4}

      let merged = Dict.concatAll([dict1, dict2, dict3])

      assertEqual(dict1, dict{"firstKey": 1})
      assertEqual(merged, dict{"firstKey": 1, "someKey": 3, "someKey2": 4})
      assertEqual(merged === dict1, false)
    }
    ()
  })
  test("concatMany", () => {
    module Test = {
      let target = dict{"firstKey": 1}
      let merged = target->Dict.concatMany([dict{"someKey": 2}, dict{"someKey": 3, "someKey2": 4}])

      assertEqual(target, dict{"firstKey": 1})
      assertEqual(merged, dict{"firstKey": 1, "someKey": 3, "someKey2": 4})
      assertEqual(merged === target, false)
    }
    ()
  })
  test("fromIterable", () => {
    module Test = {
      let iterable: Iterable.t<(string, int)> = [("first", 1), ("second", 2)]->Array.asIterable

      assertEqual(
        iterable
        ->Dict.fromIterable
        ->Dict.valuesToArray,
        [1, 2],
      )
    }
    ()
  })
  test("has", () => {
    module Test = {
      let dict = dict{"key1": Some(1), "key2": None}

      assertEqual(dict->Dict.has("key1"), true)
      assertEqual(dict->Dict.has("key2"), true)
      assertEqual(dict->Dict.has("key3"), false)
      assertEqual(dict->Dict.has("toString"), true)
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      let emptyDict = Dict.make()
      emptyDict->Dict.isEmpty->assertEqual(true)

      let dict = Dict.make()
      dict->Dict.set("someKey", 1)
      dict->Dict.isEmpty->assertEqual(false)

      // After clearing all keys
      dict->Dict.delete("someKey")
      dict->Dict.isEmpty->assertEqual(true)
    }
    ()
  })
  test("size", () => {
    module Test = {
      let dict = Dict.make()
      dict->Dict.size->assertEqual(0)

      dict->Dict.set("someKey", 1)
      dict->Dict.set("someKey2", 2)
      dict->Dict.size->assertEqual(2)

      // After deleting a key
      dict->Dict.delete("someKey")
      dict->Dict.size->assertEqual(1)
    }
    ()
  })
})

describe("Stdlib_Float", () => {
  test("clamp", () => {
    module Test = {
      assertEqual(Float.clamp(4.2), 4.2)
      assertEqual(Float.clamp(4.2, ~min=4.3), 4.3)
      assertEqual(Float.clamp(4.2, ~max=4.1), 4.1)
      assertEqual(Float.clamp(4.2, ~min=4.3, ~max=4.1), 4.3)
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(Float.compare(1.0, 1.0), Ordering.equal)
      assertEqual(Float.compare(1.0, 2.0), Ordering.less)
      assertEqual(Float.compare(2.0, 1.0), Ordering.greater)
    }
    ()
  })
  test("equal", () => {
    module Test = {
      assertEqual(Float.equal(1.0, 1.0), true)
      assertEqual(Float.equal(1.0, 2.0), false)
    }
    ()
  })
  test("fromInt", () => {
    module Test = {
      assertEqual(Float.fromInt(2), 2.0)
      assertEqual(Float.fromInt(1), 1.0)
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(Float.fromString("0"), Some(0.0))
      assertEqual(Float.fromString("NaN"), None)
      assertEqual(Float.fromString("6"), Some(6.0))
    }
    ()
  })
  test("isFinite", () => {
    module Test = {
      assertEqual(Float.isFinite(1.0), true)
      assertEqual(Float.isFinite(Float.Constants.nan), false)
      assertEqual(Float.isFinite(Float.Constants.positiveInfinity), false)
    }
    ()
  })
  test("mod", () => {
    module Test = {
      assertEqual(Float.mod(7.0, 4.0), 3.0)
    }
    ()
  })
  test("parseFloat", () => {
    module Test = {
      assertEqual(Float.parseFloat("1.0"), 1.0)
      assertEqual(Float.parseFloat("  3.14   "), 3.14)
      assertEqual(Float.parseFloat("3.0"), 3.0)
      assertEqual(Float.parseFloat("3.14some non-digit characters"), 3.14)
      assertEqual(Float.parseFloat("error")->Float.isNaN, true)
    }
    ()
  })
  test("parseInt", () => {
    module Test = {
      assertEqual(Float.parseInt("1.0"), 1.0)
      assertEqual(Float.parseInt("  3.14   "), 3.0)
      assertEqual(Float.parseInt(3), 3.0)
      assertEqual(Float.parseInt("3.14some non-digit characters"), 3.0)
      assertEqual(Float.parseInt("error")->Float.isNaN, true)
      assertEqual(Float.parseInt("10.0", ~radix=2), 2.0)
      assertEqual(Float.parseInt("15 * 3", ~radix=10), 15.0)
      assertEqual(Float.parseInt("12", ~radix=13), 15.0)
      assertEqual(Float.parseInt("17", ~radix=40)->Float.isNaN, true)
    }
    ()
  })
  test("toExponential", () => {
    module Test = {
      assertEqual(Float.toExponential(1000.0), "1e+3")
      assertEqual(Float.toExponential(-1000.0), "-1e+3")
      assertEqual(Float.toExponential(77.0, ~digits=2), "7.70e+1")
      assertEqual(Float.toExponential(5678.0, ~digits=2), "5.68e+3")
    }
    ()
  })
  test("toFixed", () => {
    module Test = {
      assertEqual(Float.toFixed(123456.0), "123456")
      assertEqual(Float.toFixed(10.0), "10")
      assertEqual(Float.toFixed(300.0, ~digits=4), "300.0000")
      assertEqual(Float.toFixed(300.0, ~digits=1), "300.0")
    }
    ()
  })
  test("toInt", () => {
    module Test = {
      assertEqual(Float.toInt(2.0), 2)
      assertEqual(Float.toInt(1.0), 1)
      assertEqual(Float.toInt(1.1), 1)
      assertEqual(Float.toInt(1.6), 1)
    }
    ()
  })
  test("toPrecision", () => {
    module Test = {
      assertEqual(Float.toPrecision(100.0), "100")
      assertEqual(Float.toPrecision(1.0), "1")
      assertEqual(Float.toPrecision(100.0, ~digits=2), "1.0e+2")
      assertEqual(Float.toPrecision(1.0, ~digits=1), "1")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Float.toString(1000.0), "1000")
      assertEqual(Float.toString(-1000.0), "-1000")
    }
    ()
  })
})

describe("Stdlib_Float32Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Float64Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Int", () => {
  test("bitwiseAnd", () => {
    module Test = {
      assertEqual(Int.bitwiseAnd(7, 4), 4)
    }
    ()
  })
  test("bitwiseNot", () => {
    module Test = {
      assertEqual(Int.bitwiseNot(2), -3)
    }
    ()
  })
  test("bitwiseOr", () => {
    module Test = {
      assertEqual(Int.bitwiseOr(7, 4), 7)
    }
    ()
  })
  test("bitwiseXor", () => {
    module Test = {
      assertEqual(Int.bitwiseXor(7, 4), 3)
    }
    ()
  })
  test("clamp", () => {
    module Test = {
      assertEqual(Int.clamp(42), 42)
      assertEqual(Int.clamp(42, ~min=50), 50)
      assertEqual(Int.clamp(42, ~max=40), 40)
      assertEqual(Int.clamp(42, ~min=50, ~max=40), 50)
    }
    ()
  })
  test("fromFloat", () => {
    module Test = {
      assertEqual(Int.fromFloat(2.0), 2)
      assertEqual(Int.fromFloat(1.999), 1)
      assertEqual(Int.fromFloat(1.5), 1)
      assertEqual(Int.fromFloat(0.9999), 0)
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(Int.fromString("0"), Some(0))
      assertEqual(Int.fromString("0x6"), Some(6))
      assertEqual(Int.fromString("2.5e2"), Some(250))
      assertEqual(Int.fromString("NaN"), None)
      assertEqual(Int.fromString("0b6"), None)
    }
    ()
  })
  test("mod", () => {
    module Test = {
      assertEqual(Int.mod(7, 4), 3)
    }
    ()
  })
  test("range", () => {
    module Test = {
      assertEqual(Int.range(3, 6), [3, 4, 5])
      assertEqual(Int.range(-3, -1), [-3, -2])
      assertEqual(Int.range(3, 1), [3, 2])
      assertEqual(Int.range(3, 7, ~options={step: 2}), [3, 5])
      assertEqual(Int.range(3, 7, ~options={step: 2, inclusive: true}), [3, 5, 7])
      Int.range(3, 6, ~options={step: -2}) // RangeError
    }
    ()
  })
  test("shiftLeft", () => {
    module Test = {
      assertEqual(Int.shiftLeft(4, 1), 8)
    }
    ()
  })
  test("shiftRight", () => {
    module Test = {
      assertEqual(Int.shiftRight(8, 1), 4)
    }
    ()
  })
  test("shiftRightUnsigned", () => {
    module Test = {
      assertEqual(Int.shiftRightUnsigned(4, 1), 2)
    }
    ()
  })
  test("toFloat", () => {
    module Test = {
      assertEqual(Int.toFloat(100), 100.0)
      assertEqual(Int.toFloat(2), 2.0)
    }
    ()
  })
})

describe("Stdlib_Int16Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Int32Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Int8Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Intl", () => {
  test("getCanonicalLocalesExn", () => {
    module Test = {
      assertEqual(Intl.getCanonicalLocalesExn("EN-US"), ["en-US"])
    }
    ()
  })
  test("getCanonicalLocalesManyExn", () => {
    module Test = {
      assertEqual(Intl.getCanonicalLocalesManyExn(["EN-US", "fr"]), ["en-US", "fr"])
    }
    ()
  })
  test("supportedValuesOfExn", () => {
    module Test = {
      assertEqual(Intl.supportedValuesOfExn("calendar")->Array.includes("gregory"), true)
    }
    ()
  })
})

describe("Stdlib_Intl_Collator", () => {
  test("resolvedOptions", () => {
    module Test = {
      let collator = Intl.Collator.make(~locales=["en-US"])
      assertEqual(Intl.Collator.resolvedOptions(collator).locale, "en-US")
    }
    ()
  })
  test("supportedLocalesOf", () => {
    module Test = {
      assertEqual(Intl.Collator.supportedLocalesOf(["en-US", "klingon"]), ["en-US"])
    }
    ()
  })
})

describe("Stdlib_Intl_DateTimeFormat", () => {
  test("resolvedOptions", () => {
    module Test = {
      let formatter = Intl.DateTimeFormat.make(~locales=["en-US"])
      assertEqual(Intl.DateTimeFormat.resolvedOptions(formatter).locale, "en-US")
    }
    ()
  })
  test("supportedLocalesOf", () => {
    module Test = {
      assertEqual(Intl.DateTimeFormat.supportedLocalesOf(["en-US", "klingon"]), ["en-US"])
    }
    ()
  })
})

describe("Stdlib_Intl_ListFormat", () => {
  test("format", () => {
    module Test = {
      let formatter = Intl.ListFormat.make(~locales=["en"])
      assertEqual(formatter->Intl.ListFormat.format(["a", "b"]), "a and b")
    }
    ()
  })
  test("make", () => {
    module Test = {
      let formatter = Intl.ListFormat.make(~locales=["en"], ~options={\"type": #conjunction})

      assertEqual(
        formatter->Intl.ListFormat.format(["apples", "bananas", "cherries"]),
        "apples, bananas, and cherries",
      )
    }
    ()
  })
  test("resolvedOptions", () => {
    module Test = {
      let formatter = Intl.ListFormat.make(~locales=["en"])
      assertEqual(Intl.ListFormat.resolvedOptions(formatter).locale, "en")
    }
    ()
  })
  test("supportedLocalesOf", () => {
    module Test = {
      assertEqual(Intl.ListFormat.supportedLocalesOf(["en-US", "klingon"]), ["en-US"])
    }
    ()
  })
})

describe("Stdlib_Intl_Locale", () => {
  test("baseName", () => {
    module Test = {
      let locale = Intl.Locale.make("fr-CA")
      assertEqual(locale->Intl.Locale.baseName, "fr-CA")
    }
    ()
  })
  test("calendar", () => {
    module Test = {
      let locale = Intl.Locale.make("en", ~options={calendar: #gregory})
      assertEqual(locale->Intl.Locale.calendar, Some("gregory"))
    }
    ()
  })
  test("caseFirst", () => {
    module Test = {
      let locale = Intl.Locale.make("en", ~options={caseFirst: #upper})
      assertEqual(locale->Intl.Locale.caseFirst, Some("upper"))
    }
    ()
  })
  test("collation", () => {
    module Test = {
      let locale = Intl.Locale.make("en", ~options={collation: #phonebk})
      assertEqual(locale->Intl.Locale.collation, Some("phonebk"))
    }
    ()
  })
  test("hourCycle", () => {
    module Test = {
      let locale = Intl.Locale.make("en", ~options={hourCycle: #h12})
      assertEqual(locale->Intl.Locale.hourCycle, Some("h12"))
    }
    ()
  })
  test("language", () => {
    module Test = {
      let locale = Intl.Locale.make("pt-BR")
      assertEqual(locale->Intl.Locale.language, "pt")
    }
    ()
  })
  test("make", () => {
    module Test = {
      let locale = Intl.Locale.make("en-US")
      assertEqual(locale->Intl.Locale.language, "en")
    }
    ()
  })
  test("maximize", () => {
    module Test = {
      let locale = Intl.Locale.make("en")
      assertEqual(locale->Intl.Locale.maximize->Intl.Locale.region, Some("US"))
    }
    ()
  })
  test("minimize", () => {
    module Test = {
      let locale = Intl.Locale.make("en-Latn-US")
      assertEqual(locale->Intl.Locale.minimize->Intl.Locale.baseName, "en")
    }
    ()
  })
  test("numberingSystem", () => {
    module Test = {
      let locale = Intl.Locale.make("en", ~options={numberingSystem: #latn})
      assertEqual(locale->Intl.Locale.numberingSystem, Some("latn"))
    }
    ()
  })
  test("numeric", () => {
    module Test = {
      let locale = Intl.Locale.make("en", ~options={numeric: true})
      assertEqual(locale->Intl.Locale.numeric, true)
    }
    ()
  })
  test("region", () => {
    module Test = {
      let locale = Intl.Locale.make("en-US")
      assertEqual(locale->Intl.Locale.region, Some("US"))
    }
    ()
  })
  test("script", () => {
    module Test = {
      let locale = Intl.Locale.make("sr-Cyrl")
      assertEqual(locale->Intl.Locale.script, Some("Cyrl"))
    }
    ()
  })
})

describe("Stdlib_Intl_NumberFormat", () => {
  test("format", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(~locales=["en-US"])
      assertEqual(formatter->Intl.NumberFormat.format(1234.5), "1,234.5")
    }
    ()
  })
  test("formatBigIntRange", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(~locales=["en"])
      assertEqual(formatter->Intl.NumberFormat.formatBigIntRange(~start=1n, ~end=2n), "1–2")
    }
    ()
  })
  test("formatInt", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(~locales=["en"])
      assertEqual(formatter->Intl.NumberFormat.formatInt(42), "42")
    }
    ()
  })
  test("formatString", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(~locales=["en"])
      assertEqual(formatter->Intl.NumberFormat.formatString("1234"), "1,234")
    }
    ()
  })
  test("make", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(
        ~locales=["en-US"],
        ~options={style: #currency, currency: "USD"},
      )

      assertEqual(formatter->Intl.NumberFormat.format(1234.5), "$1,234.50")
    }
    ()
  })
  test("resolvedOptions", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(~locales=["en-US"])
      assertEqual(Intl.NumberFormat.resolvedOptions(formatter).locale, "en-US")
    }
    ()
  })
  test("supportedLocalesOf", () => {
    module Test = {
      assertEqual(Intl.NumberFormat.supportedLocalesOf(["en-US", "klingon"]), ["en-US"])
    }
    ()
  })
})

describe("Stdlib_Intl_NumberFormat_Grouping", () => {
  test("fromBool", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(
        ~locales=["en-US"],
        ~options={useGrouping: Intl.NumberFormat.Grouping.fromBool(false)},
      )

      assertEqual(formatter->Intl.NumberFormat.format(1234.), "1234")
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      let formatter = Intl.NumberFormat.make(
        ~locales=["en-US"],
        ~options={useGrouping: Intl.NumberFormat.Grouping.fromString(#always)},
      )

      assertEqual(formatter->Intl.NumberFormat.format(1234.), "1,234")
    }
    ()
  })
  test("parseJsValue", () => {
    module Test = {
      assertEqual(Intl.NumberFormat.Grouping.parseJsValue("auto"), Some(#auto))
    }
    ()
  })
})

describe("Stdlib_Intl_PluralRules", () => {
  test("make", () => {
    module Test = {
      let rules = Intl.PluralRules.make(~locales=["en"])
      let category = rules->Intl.PluralRules.select(1.0)
      assertEqual(category, #one)
    }
    ()
  })
  test("resolvedOptions", () => {
    module Test = {
      let rules = Intl.PluralRules.make(~locales=["en"])
      assertEqual(Intl.PluralRules.resolvedOptions(rules).locale, "en")
    }
    ()
  })
  test("select", () => {
    module Test = {
      let rules = Intl.PluralRules.make(~locales=["en"])
      assertEqual(rules->Intl.PluralRules.select(1.), #one)
    }
    ()
  })
  test("selectInt", () => {
    module Test = {
      let rules = Intl.PluralRules.make(~locales=["en"])
      assertEqual(rules->Intl.PluralRules.selectInt(2), #other)
    }
    ()
  })
  test("selectRange", () => {
    module Test = {
      let rules = Intl.PluralRules.make(~locales=["en"])
      assertEqual(rules->Intl.PluralRules.selectRange(~start=1., ~end=2.), #other)
    }
    ()
  })
  test("selectRangeInt", () => {
    module Test = {
      let rules = Intl.PluralRules.make(~locales=["en"])
      assertEqual(rules->Intl.PluralRules.selectRangeInt(~start=1, ~end=1), #other)
    }
    ()
  })
  test("supportedLocalesOf", () => {
    module Test = {
      assertEqual(Intl.PluralRules.supportedLocalesOf(["en-US", "klingon"]), ["en-US"])
    }
    ()
  })
})

describe("Stdlib_Intl_RelativeTimeFormat", () => {
  test("resolvedOptions", () => {
    module Test = {
      let formatter = Intl.RelativeTimeFormat.make(~locales=["en-US"])
      assertEqual(Intl.RelativeTimeFormat.resolvedOptions(formatter).locale, "en-US")
    }
    ()
  })
  test("supportedLocalesOf", () => {
    module Test = {
      assertEqual(Intl.RelativeTimeFormat.supportedLocalesOf(["en-US", "klingon"]), ["en-US"])
    }
    ()
  })
})

describe("Stdlib_Intl_Segmenter", () => {
  test("make", () => {
    module Test = {
      let segmenter = Intl.Segmenter.make(~locales=["en"], ~options={granularity: #word})
      assertEqual(Intl.Segmenter.resolvedOptions(segmenter).granularity, #word)
    }
    ()
  })
  test("resolvedOptions", () => {
    module Test = {
      let segmenter = Intl.Segmenter.make(~locales=["en"], ~options={granularity: #sentence})
      assertEqual(Intl.Segmenter.resolvedOptions(segmenter).granularity, #sentence)
    }
    ()
  })
  test("segment", () => {
    module Test = {
      let segmenter = Intl.Segmenter.make(~locales=["en"], ~options={granularity: #word})
      let segments = segmenter->Intl.Segmenter.segment("Hello world")
      assertEqual(Intl.Segments.containingWithIndex(segments, 0).segment, "Hello")
    }
    ()
  })
  test("supportedLocalesOf", () => {
    module Test = {
      assertEqual(Intl.Segmenter.supportedLocalesOf(["en-US", "klingon"]), ["en-US"])
    }
    ()
  })
})

describe("Stdlib_Intl_Segments", () => {
  test("containingWithIndex", () => {
    module Test = {
      let segmenter = Intl.Segmenter.make(~locales=["en"], ~options={granularity: #word})
      let segments = segmenter->Intl.Segmenter.segment("Hello world")
      assertEqual(Intl.Segments.containingWithIndex(segments, 0).segment, "Hello")
    }
    ()
  })
})

describe("Stdlib_IterableIterator", () => {
  test("make", () => {
    module Test = {
      let current = ref(0)

      let iterableIterator = IterableIterator.make(
        () => {
          let value = current.contents
          current := value + 1

          if value >= 2 {
            Iterator.doneWithValue("done")
          } else {
            Iterator.value(value)
          }
        },
      )

      assertEqual(iterableIterator->IterableIterator.next, Yield({value: 0}))
    }
    ()
  })
})

describe("Stdlib_Iterator", () => {
  test("make", () => {
    module Test = {
      let current = ref(0)

      let iterator = Iterator.make(
        () => {
          let value = current.contents
          current := value + 1

          if value >= 2 {
            Iterator.doneWithValue("done")
          } else {
            Iterator.value(value)
          }
        },
      )

      assertEqual(iterator->Iterator.next, Yield({value: 0}))
    }
    ()
  })
  test("next", () => {
    module Test = {
      let iterator: Iterator.t<int, string, unit> = %raw(`({
  current: 0,
  next() {
    if (this.current < 2) {
      return {done: false, value: this.current++}
    }
    return {done: true, value: "done"}
  }
})`)

      assertEqual(iterator->Iterator.next, Yield({value: 0}))
    }
    ()
  })
})

describe("Stdlib_JSON", () => {
  test("stringifyAny", () => {
    module Test = {
      let dict = Dict.fromArray([
        ("foo", JSON.Encode.string("bar")),
        ("hello", JSON.Encode.string("world")),
        ("someNumber", JSON.Encode.int(42)),
      ])

      assertEqual(
        dict
        ->JSON.stringifyAny
        ->Option.getUnsafe,
        `{"foo":"bar","hello":"world","someNumber":42}`,
      )

      assertEqual(
        dict
        ->JSON.stringifyAny(~space=2)
        ->Option.getUnsafe,
        `{
  "foo": "bar",
  "hello": "world",
  "someNumber": 42
}`,
      )

      assertEqual(
        dict
        ->JSON.stringifyAny(~replacer=Keys(["foo", "someNumber"]))
        ->Option.getUnsafe,
        `{"foo":"bar","someNumber":42}`,
      )

      let replacer = JSON.Replacer(
        (_, value) => {
          let decodedValue = value->JSON.Decode.string

          switch decodedValue {
          | Some(string) => string->String.toUpperCase->JSON.Encode.string
          | None => value
          }
        },
      )

      assertEqual(
        dict
        ->JSON.stringifyAny(~replacer)
        ->Option.getUnsafe,
        `{"foo":"BAR","hello":"WORLD","someNumber":42}`,
      )

      assertEqual(JSON.stringifyAny(() => "hello world"), None)

      // Throw a exception
      switch BigInt.fromInt(0)->JSON.stringifyAny {
      | exception _ => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
})

describe("Stdlib_JsError", () => {
  test("make", () => {
    module Test = {
      let error = JsError.make("Some message here")
      assertEqual(error->JsError.message, "Some message here")
      assertEqual(error->JsError.name, "Error")
    }
    ()
  })
  test("message", () => {
    module Test = {
      let error = JsError.SyntaxError.make("Some message here")
      assertEqual(error->JsError.message, "Some message here")
    }
    ()
  })
  test("name", () => {
    module Test = {
      let error = JsError.SyntaxError.make("Some message here")
      assertEqual(error->JsError.name, "SyntaxError")
    }
    ()
  })
})

describe("Stdlib_List", () => {
  test("add", () => {
    module Test = {
      assertEqual(List.add(list{2, 3}, 1), list{1, 2, 3})

      assertEqual(List.add(list{"World", "!"}, "Hello"), list{"Hello", "World", "!"})
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(List.compare(list{3}, list{3, 7}, (a, b) => Int.compare(a, b)), -1.)
      assertEqual(List.compare(list{5, 3}, list{5}, (a, b) => Int.compare(a, b)), 1.)
      assertEqual(List.compare(list{1, 3, 5}, list{1, 4, 2}, (a, b) => Int.compare(a, b)), -1.)
      assertEqual(List.compare(list{1, 3, 5}, list{1, 2, 3}, (a, b) => Int.compare(a, b)), 1.)
      assertEqual(List.compare(list{1, 3, 5}, list{1, 3, 5}, (a, b) => Int.compare(a, b)), 0.)
    }
    ()
  })
  test("compareLength", () => {
    module Test = {
      assertEqual(List.compareLength(list{1, 2}, list{3, 4, 5, 6}), -1.)

      assertEqual(List.compareLength(list{1, 2, 3}, list{4, 5, 6}), 0.)

      assertEqual(List.compareLength(list{1, 2, 3, 4}, list{5, 6}), 1.)
    }
    ()
  })
  test("concat", () => {
    module Test = {
      assertEqual(List.concat(list{1, 2, 3}, list{4, 5}), list{1, 2, 3, 4, 5})
    }
    ()
  })
  test("concatMany", () => {
    module Test = {
      assertEqual(List.concatMany([list{1, 2, 3}, list{}, list{3}]), list{1, 2, 3, 3})
    }
    ()
  })
  test("drop", () => {
    module Test = {
      assertEqual(list{1, 2, 3}->List.drop(2), Some(list{3}))

      assertEqual(list{1, 2, 3}->List.drop(3), Some(list{}))

      assertEqual(list{1, 2, 3}->List.drop(4), None)
    }
    ()
  })
  test("equal", () => {
    module Test = {
      assertEqual(List.equal(list{1, 2, 3}, list{1, 2}, (a, b) => a == b), false)

      assertEqual(List.equal(list{1, 2}, list{1, 2}, (a, b) => a == b), true)

      assertEqual(
        List.equal(list{1, 2, 3}, list{-1, -2, -3}, (a, b) => Math.Int.abs(a) == Math.Int.abs(b)),
        true,
      )
    }
    ()
  })
  test("every", () => {
    module Test = {
      let isBelow10 = value => value < 10

      assertEqual(list{1, 9, 8, 2}->List.every(isBelow10), true)

      assertEqual(list{1, 99, 8, 2}->List.every(isBelow10), false)
    }
    ()
  })
  test("every2", () => {
    module Test = {
      assertEqual(List.every2(list{1, 2, 3}, list{0, 1}, (a, b) => a > b), true)

      assertEqual(List.every2(list{}, list{1}, (a, b) => a > b), true)

      assertEqual(List.every2(list{2, 3}, list{1}, (a, b) => a > b), true)

      assertEqual(List.every2(list{0, 1}, list{5, 0}, (a, b) => a > b), false)
    }
    ()
  })
  test("filter", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      assertEqual(List.filter(list{1, 2, 3, 4}, isEven), list{2, 4})

      assertEqual(
        List.filter(list{None, Some(2), Some(3), None}, Option.isSome),
        list{Some(2), Some(3)},
      )
    }
    ()
  })
  test("filterMap", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      list{1, 2, 3, 4}->List.filterMap(
        x =>
          if isEven(x) {
            Some(x)
          } else {
            None
          },
      ) // list{2, 4}

      assertEqual(list{Some(1), Some(2), None}->List.filterMap(x => x), list{1, 2})
    }
    ()
  })
  test("filterWithIndex", () => {
    module Test = {
      let isEven = x => mod(x, 2) == 0

      assertEqual(List.filterWithIndex(list{1, 2, 3, 4}, (_x, index) => isEven(index)), list{1, 3})
    }
    ()
  })
  test("find", () => {
    module Test = {
      assertEqual(List.find(list{1, 4, 3, 2}, x => x > 3), Some(4))

      assertEqual(List.find(list{1, 4, 3, 2}, x => x > 4), None)
    }
    ()
  })
  test("flat", () => {
    module Test = {
      assertEqual(List.flat(list{list{1, 2, 3}, list{}, list{3}}), list{1, 2, 3, 3})
    }
    ()
  })
  test("fromArray", () => {
    module Test = {
      assertEqual(List.fromArray([1, 2, 3]), list{1, 2, 3})
    }
    ()
  })
  test("fromInitializer", () => {
    module Test = {
      assertEqual(List.fromInitializer(~length=5, i => i), list{0, 1, 2, 3, 4})

      assertEqual(List.fromInitializer(~length=5, i => i * i), list{0, 1, 4, 9, 16})
    }
    ()
  })
  test("get", () => {
    module Test = {
      let abc = list{"A", "B", "C"}

      assertEqual(abc->List.get(1), Some("B"))

      assertEqual(abc->List.get(4), None)
    }
    ()
  })
  test("getOrThrow", () => {
    module Test = {
      let abc = list{"A", "B", "C"}

      assertEqual(abc->List.getOrThrow(1), "B")

      switch abc->List.getOrThrow(4) {
      | exception Not_found => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("head", () => {
    module Test = {
      assertEqual(List.head(list{}), None)
      assertEqual(List.head(list{1, 2, 3}), Some(1))
    }
    ()
  })
  test("headOrThrow", () => {
    module Test = {
      assertEqual(List.headOrThrow(list{1, 2, 3}), 1)

      switch List.headOrThrow(list{}) {
      | exception Not_found => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("includes", () => {
    module Test = {
      assertEqual(list{1, 2}->List.includes(1), true)
      assertEqual(list{1, 2}->List.includes(3), false)
      assertEqual(list{Float.Constants.nan}->List.includes(Float.Constants.nan), false)

      let item = {"language": "ReScript"}
      assertEqual(list{item}->List.includes(item), true)
      assertEqual(list{item}->List.includes({"language": "ReScript"}), false)
    }
    ()
  })
  test("length", () => {
    module Test = {
      assertEqual(List.length(list{1, 2, 3}), 3)
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(List.make(~length=3, 1), list{1, 1, 1})
    }
    ()
  })
  test("map", () => {
    module Test = {
      assertEqual(list{1, 2}->List.map(x => x + 1), list{2, 3})
    }
    ()
  })
  test("mapReverse2", () => {
    module Test = {
      assertEqual(List.mapReverse2(list{1, 2, 3}, list{1, 2}, (a, b) => a + b), list{4, 2})
    }
    ()
  })
  test("mapWithIndex", () => {
    module Test = {
      assertEqual(list{1, 2, 3}->List.mapWithIndex((x, index) => index + x), list{1, 3, 5})
    }
    ()
  })
  test("partition", () => {
    module Test = {
      // (elementsThatSatisfies, elementsThatDoesNotSatisfy)

      assertEqual(List.partition(list{1, 2, 3, 4}, x => x > 2), (list{3, 4}, list{1, 2}))
    }
    ()
  })
  test("reduce", () => {
    module Test = {
      assertEqual(list{1, 2, 3, 4}->List.reduce(0, (a, b) => a + b), 10)

      // same as

      assertEqual(list{1, 2, 3, 4}->List.reduce(0, (acc, item) => acc + item), 10)
    }
    ()
  })
  test("reduce2", () => {
    module Test = {
      assertEqual(
        List.reduce2(list{1, 2, 3}, list{4, 5}, 0, (acc, x, y) => acc + x * x + y),
        0 + (1 * 1 + 4) + (2 * 2 + 5),
      )
    }
    ()
  })
  test("reduceReverse", () => {
    module Test = {
      assertEqual(list{1, 2, 3, 4}->List.reduceReverse(0, (a, b) => a + b), 10)

      assertEqual(list{1, 2, 3, 4}->List.reduceReverse(10, (a, b) => a - b), 0)

      assertEqual(list{1, 2, 3, 4}->List.reduceReverse(list{}, List.add), list{1, 2, 3, 4})
    }
    ()
  })
  test("reduceReverse2", () => {
    module Test = {
      assertEqual(
        List.reduceReverse2(list{1, 2, 3}, list{4, 5}, 0, (acc, x, y) => acc + x * x + y),
        0 + (1 * 1 + 4) + (2 * 2 + 5),
      )
    }
    ()
  })
  test("reduceWithIndex", () => {
    module Test = {
      assertEqual(
        list{1, 2, 3, 4}->List.reduceWithIndex(0, (acc, item, index) => acc + item + index),
        16,
      )
    }
    ()
  })
  test("reverse", () => {
    module Test = {
      assertEqual(List.reverse(list{1, 2, 3}), list{3, 2, 1})
    }
    ()
  })
  test("reverseConcat", () => {
    module Test = {
      assertEqual(List.reverseConcat(list{1, 2}, list{3, 4}), list{2, 1, 3, 4})
    }
    ()
  })
  test("size", () => {
    module Test = {
      assertEqual(List.size(list{1, 2, 3}), 3)
    }
    ()
  })
  test("some", () => {
    module Test = {
      let isAbove100 = value => value > 100

      assertEqual(list{101, 1, 2, 3}->List.some(isAbove100), true)

      assertEqual(list{1, 2, 3, 4}->List.some(isAbove100), false)
    }
    ()
  })
  test("some2", () => {
    module Test = {
      assertEqual(List.some2(list{1, 2, 3}, list{0, 1}, (a, b) => a > b), true)

      assertEqual(List.some2(list{}, list{1}, (a, b) => a > b), false)

      assertEqual(List.some2(list{2, 3}, list{1}, (a, b) => a > b), true)

      assertEqual(List.some2(list{0, 1}, list{5, 0}, (a, b) => a > b), true)
    }
    ()
  })
  test("sort", () => {
    module Test = {
      assertEqual(List.sort(list{5, 4, 9, 3, 7}, Int.compare), list{3, 4, 5, 7, 9})
    }
    ()
  })
  test("splitAt", () => {
    module Test = {
      assertEqual(list{"Hello", "World"}->List.splitAt(1), Some((list{"Hello"}, list{"World"})))

      assertEqual(list{0, 1, 2, 3, 4}->List.splitAt(2), Some((list{0, 1}, list{2, 3, 4})))
    }
    ()
  })
  test("tail", () => {
    module Test = {
      assertEqual(List.tail(list{1, 2, 3}), Some(list{2, 3}))

      assertEqual(List.tail(list{}), None)
    }
    ()
  })
  test("tailOrThrow", () => {
    module Test = {
      assertEqual(List.tailOrThrow(list{1, 2, 3}), list{2, 3})

      switch List.tailOrThrow(list{}) {
      | exception Not_found => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("take", () => {
    module Test = {
      assertEqual(list{1, 2, 3}->List.take(1), Some(list{1}))

      assertEqual(list{1, 2, 3}->List.take(2), Some(list{1, 2}))

      assertEqual(list{1, 2, 3}->List.take(4), None)
    }
    ()
  })
  test("toArray", () => {
    module Test = {
      assertEqual(List.toArray(list{1, 2, 3}), [1, 2, 3])
    }
    ()
  })
  test("unzip", () => {
    module Test = {
      List.unzip(list{(1, 2), (3, 4)}) // (list{1, 3}, list{2, 4})

      assertEqual(
        List.unzip(list{("H", "W"), ("e", "o"), ("l", "r"), ("l", "l"), ("o", "d"), (" ", "!")}),
        (list{"H", "e", "l", "l", "o", " "}, list{"W", "o", "r", "l", "d", "!"}),
      )
    }
    ()
  })
  test("zip", () => {
    module Test = {
      assertEqual(List.zip(list{1, 2}, list{3, 4, 5}), list{(1, 3), (2, 4)})
    }
    ()
  })
  test("zipBy", () => {
    module Test = {
      assertEqual(List.zipBy(list{1, 2, 3}, list{4, 5}, (a, b) => 2 * a + b), list{6, 9})
    }
    ()
  })
})

describe("Stdlib_Map", () => {
  test("fromIterable", () => {
    module Test = {
      let iterable: Iterable.t<(string, string)> =
        [("first", "1"), ("second", "2")]->Array.asIterable

      assertEqual(
        iterable
        ->Map.fromIterable
        ->Map.size,
        2,
      )
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      let emptyMap = Map.make()
      emptyMap->Map.isEmpty->assertEqual(true)

      let map = Map.make()
      map->Map.set("someKey", "someValue")
      map->Map.isEmpty->assertEqual(false)

      // After clearing the map
      map->Map.clear
      map->Map.isEmpty->assertEqual(true)
    }
    ()
  })
})

describe("Stdlib_Math.Int", () => {
  test("abs", () => {
    module Test = {
      assertEqual(Math.Int.abs(-2), 2)
      assertEqual(Math.Int.abs(3), 3)
    }
    ()
  })
  test("ceil", () => {
    module Test = {
      assertEqual(Math.Int.ceil(3.7), 4)
      assertEqual(Math.Int.ceil(3.0), 3)
      assertEqual(Math.Int.ceil(-3.1), -3)
    }
    ()
  })
  test("clz32", () => {
    module Test = {
      // 00000000000000000000000000000001
      assertEqual(Math.Int.clz32(1), 31)
      // 00000000000000000000000000000100
      assertEqual(Math.Int.clz32(4), 29)
    }
    ()
  })
  test("floor", () => {
    module Test = {
      assertEqual(Math.Int.floor(3.7), 3)
      assertEqual(Math.Int.floor(3.0), 3)
      assertEqual(Math.Int.floor(-3.1), -4)
    }
    ()
  })
  test("imul", () => {
    module Test = {
      assertEqual(Math.Int.imul(3, 4), 12)
      assertEqual(Math.Int.imul(-5, 12), -60)
    }
    ()
  })
  test("max", () => {
    module Test = {
      assertEqual(Math.Int.max(1, 2), 2)
      assertEqual(Math.Int.max(-1, -2), -1)
    }
    ()
  })
  test("maxMany", () => {
    module Test = {
      assertEqual(Math.Int.maxMany([1, 2]), 2)
      assertEqual(Math.Int.maxMany([-1, -2]), -1)
      assertEqual(Math.Int.maxMany([])->Int.toFloat->Float.isFinite, false)
    }
    ()
  })
  test("min", () => {
    module Test = {
      assertEqual(Math.Int.min(1, 2), 1)
      assertEqual(Math.Int.min(-1, -2), -2)
    }
    ()
  })
  test("minMany", () => {
    module Test = {
      assertEqual(Math.Int.minMany([1, 2]), 1)
      assertEqual(Math.Int.minMany([-1, -2]), -2)
      assertEqual(Math.Int.minMany([])->Int.toFloat->Float.isFinite, false)
    }
    ()
  })
  test("pow", () => {
    module Test = {
      assertEqual(Math.Int.pow(2, ~exp=4), 16)
      assertEqual(Math.Int.pow(3, ~exp=4), 81)
    }
    ()
  })
  test("sign", () => {
    module Test = {
      assertEqual(Math.Int.sign(3), 1)
      assertEqual(Math.Int.sign(-3), -1)
      assertEqual(Math.Int.sign(0), 0)
    }
    ()
  })
})

describe("Stdlib_Math", () => {
  test("abs", () => {
    module Test = {
      assertEqual(Math.abs(-2.0), 2.0)
      assertEqual(Math.abs(3.0), 3.0)
    }
    ()
  })
  test("acos", () => {
    module Test = {
      assertEqual(Math.acos(-1.0), 3.141592653589793)
      assertEqual(Math.acos(-3.0)->Float.isNaN, true)
    }
    ()
  })
  test("acosh", () => {
    module Test = {
      assertEqual(Math.acosh(1.0), 0.0)
      assertEqual(Math.acosh(0.5)->Float.isNaN, true)
    }
    ()
  })
  test("asin", () => {
    module Test = {
      assertEqual(Math.asin(-1.0), -1.5707963267948966)
      assertEqual(Math.asin(-2.0)->Float.isNaN, true)
    }
    ()
  })
  test("asinh", () => {
    module Test = {
      assertEqual(Math.asinh(-1.0), -0.881373587019543)
      assertEqual(Math.asinh(-0.0), -0.0)
    }
    ()
  })
  test("atan", () => {
    module Test = {
      assertEqual(Math.atan(-0.0), -0.0)
      assertEqual(Math.atan(0.0), 0.0)
      assertEqual(Math.atan(1.0), 0.7853981633974483)
    }
    ()
  })
  test("atan2", () => {
    module Test = {
      assertEqual(Math.atan2(~y=0.0, ~x=10.0), 0.0)
      assertEqual(Math.atan2(~x=5.0, ~y=5.0), Math.Constants.pi /. 4.0)
      assertEqual(Math.atan2(~x=90.0, ~y=15.0), 0.16514867741462683)
      assertEqual(Math.atan2(~x=15.0, ~y=90.0), 1.4056476493802699)
    }
    ()
  })
  test("atanh", () => {
    module Test = {
      assertEqual(Math.atanh(-2.0)->Float.isNaN, true)
      assertEqual(Math.atanh(-1.0)->Float.isFinite, false)
      assertEqual(Math.atanh(-0.0), -0.0)
      assertEqual(Math.atanh(0.0), 0.0)
      assertEqual(Math.atanh(0.5), 0.5493061443340548)
    }
    ()
  })
  test("cbrt", () => {
    module Test = {
      assertEqual(Math.cbrt(-1.0), -1.0)
      assertEqual(Math.cbrt(-0.0), -0.0)
      assertEqual(Math.cbrt(0.0), 0.0)
    }
    ()
  })
  test("ceil", () => {
    module Test = {
      assertEqual(Math.ceil(3.1), 4.0)
      assertEqual(Math.ceil(3.0), 3.0)
      assertEqual(Math.ceil(-3.1), -3.0)
      assertEqual(Math.ceil(2_150_000_000.3), 2_150_000_001.0)
    }
    ()
  })
  test("cos", () => {
    module Test = {
      assertEqual(Math.cos(-0.0), 1.0)
      assertEqual(Math.cos(0.0), 1.0)
      assertEqual(Math.cos(1.0), 0.5403023058681398)
    }
    ()
  })
  test("cosh", () => {
    module Test = {
      assertEqual(Math.cosh(-1.0), 1.5430806348152437)
      assertEqual(Math.cosh(-0.0), 1.0)
      assertEqual(Math.cosh(0.0), 1.0)
    }
    ()
  })
  test("exp", () => {
    module Test = {
      assertEqual(Math.exp(-1.0), 0.36787944117144233)
      assertEqual(Math.exp(0.0), 1.0)
    }
    ()
  })
  test("expm1", () => {
    module Test = {
      assertEqual(Math.expm1(-1.0), -0.6321205588285577)
      assertEqual(Math.expm1(-0.0), -0.0)
    }
    ()
  })
  test("floor", () => {
    module Test = {
      assertEqual(Math.floor(-45.95), -46.0)
      assertEqual(Math.floor(-45.05), -46.0)
      assertEqual(Math.floor(-0.0), -0.0)
    }
    ()
  })
  test("fround", () => {
    module Test = {
      assertEqual(Math.fround(5.5), 5.5)
      assertEqual(Math.fround(5.05), 5.050000190734863)
    }
    ()
  })
  test("hypot", () => {
    module Test = {
      assertEqual(Math.hypot(3.0, 4.0), 5.0)
      assertEqual(Math.hypot(3.0, 5.0), 5.8309518948453)
    }
    ()
  })
  test("hypotMany", () => {
    module Test = {
      assertEqual(Math.hypotMany([3.0, 4.0, 5.0]), 7.0710678118654755)
      assertEqual(Math.hypotMany([]), 0.0)
    }
    ()
  })
  test("log", () => {
    module Test = {
      assertEqual(Math.log(-1.0)->Float.isNaN, true)
      assertEqual(Math.log(-0.0)->Float.isFinite, false)
      assertEqual(Math.log(0.0)->Float.isFinite, false)
      assertEqual(Math.log(1.0), 0.0)
    }
    ()
  })
  test("log10", () => {
    module Test = {
      assertEqual(Math.log10(-2.0)->Float.isNaN, true)
      assertEqual(Math.log10(-0.0)->Float.isFinite, false)
      assertEqual(Math.log10(0.0)->Float.isFinite, false)
      assertEqual(Math.log10(1.0), 0.0)
    }
    ()
  })
  test("log1p", () => {
    module Test = {
      assertEqual(Math.log1p(-2.0)->Float.isNaN, true)
      assertEqual(Math.log1p(-1.0)->Float.isFinite, false)
      assertEqual(Math.log1p(-0.0), -0.0)
    }
    ()
  })
  test("log2", () => {
    module Test = {
      assertEqual(Math.log2(-2.0)->Float.isNaN, true)
      assertEqual(Math.log2(-0.0)->Float.isFinite, false)
      assertEqual(Math.log2(0.0)->Float.isFinite, false)
      assertEqual(Math.log2(1.0), 0.0)
    }
    ()
  })
  test("max", () => {
    module Test = {
      assertEqual(Math.max(1.0, 2.0), 2.0)
      assertEqual(Math.max(-1.0, -2.0), -1.0)
    }
    ()
  })
  test("maxMany", () => {
    module Test = {
      assertEqual(Math.maxMany([1.0, 2.0]), 2.0)
      assertEqual(Math.maxMany([-1.0, -2.0]), -1.0)
      assertEqual(Math.maxMany([])->Float.isFinite, false)
    }
    ()
  })
  test("min", () => {
    module Test = {
      assertEqual(Math.min(1.0, 2.0), 1.0)
      assertEqual(Math.min(-1.0, -2.0), -2.0)
    }
    ()
  })
  test("minMany", () => {
    module Test = {
      assertEqual(Math.minMany([1.0, 2.0]), 1.0)
      assertEqual(Math.minMany([-1.0, -2.0]), -2.0)
      assertEqual(Math.minMany([])->Float.isFinite, false)
    }
    ()
  })
  test("pow", () => {
    module Test = {
      assertEqual(Math.pow(2.0, ~exp=4.0), 16.0)
      assertEqual(Math.pow(3.0, ~exp=4.0), 81.0)
    }
    ()
  })
  test("round", () => {
    module Test = {
      assertEqual(Math.round(-20.5), -20.0)
      assertEqual(Math.round(-0.1), -0.0)
      assertEqual(Math.round(0.0), 0.0)
      assertEqual(Math.round(-0.0), -0.0)
    }
    ()
  })
  test("sign", () => {
    module Test = {
      assertEqual(Math.sign(3.0), 1.0)
      assertEqual(Math.sign(-3.0), -1.0)
      assertEqual(Math.sign(0.0), 0.0)
    }
    ()
  })
  test("sin", () => {
    module Test = {
      assertEqual(Math.sin(-0.0), -0.0)
      assertEqual(Math.sin(0.0), 0.0)
      assertEqual(Math.sin(1.0), 0.8414709848078965)
    }
    ()
  })
  test("sinh", () => {
    module Test = {
      assertEqual(Math.sinh(-0.0), -0.0)
      assertEqual(Math.sinh(0.0), 0.0)
      assertEqual(Math.sinh(1.0), 1.1752011936438014)
    }
    ()
  })
  test("sqrt", () => {
    module Test = {
      assertEqual(Math.sqrt(-1.0)->Float.isNaN, true)
      assertEqual(Math.sqrt(-0.0), -0.0)
      assertEqual(Math.sqrt(0.0), 0.0)
      assertEqual(Math.sqrt(1.0), 1.0)
      assertEqual(Math.sqrt(9.0), 3.0)
    }
    ()
  })
  test("tan", () => {
    module Test = {
      assertEqual(Math.tan(-0.0), -0.0)
      assertEqual(Math.tan(0.0), 0.0)
      assertEqual(Math.tan(1.0), 1.5574077246549023)
    }
    ()
  })
  test("tanh", () => {
    module Test = {
      assertEqual(Math.tanh(-0.0), -0.0)
      assertEqual(Math.tanh(0.0), 0.0)
      assertEqual(Math.tanh(1.0), 0.7615941559557649)
    }
    ()
  })
  test("trunc", () => {
    module Test = {
      assertEqual(Math.trunc(0.123), 0.0)
      assertEqual(Math.trunc(1.999), 1.0)
      assertEqual(Math.trunc(13.37), 13.0)
      assertEqual(Math.trunc(42.84), 42.0)
    }
    ()
  })
})

describe("Stdlib_Null", () => {
  test("compare", () => {
    module Test = {
      let a = Null.Value(1)
      let b = Null.null
      let c = Null.Value(2)

      // A value is greater than null
      assertEqual(Null.compare(a, b, Int.compare), Stdlib_Ordering.greater)
      // A value is less than null
      assertEqual(Null.compare(b, a, Int.compare), Stdlib_Ordering.less)
      // A null is equal to null
      assertEqual(Null.compare(Null.null, Null.null, Int.compare), Stdlib_Ordering.equal)
      // The compare function is used if both are `Null.Value`
      assertEqual(Null.compare(a, c, Int.compare), Stdlib_Ordering.less)
    }
    ()
  })
  test("equal", () => {
    module Test = {
      let a = Null.Value(1)
      let b = Null.null
      let c = Null.Value(2)

      assertEqual(Null.equal(a, b, Int.equal), false)
      assertEqual(Null.equal(a, c, Int.equal), false)
      assertEqual(Null.equal(Null.null, Null.null, Int.equal), true)
    }
    ()
  })
  test("getOrThrow", () => {
    module Test = {
      assertEqual(Null.getOrThrow(Null.make(3)), 3)

      switch Null.getOrThrow(%raw("'ReScript'")) {
      | exception Invalid_argument(_) => assert(false)
      | value => value == "ReScript"
      }

      switch Null.getOrThrow(%raw("null")) {
      | exception Invalid_argument(_) => assert(true)
      | _ => assert(false)
      }
    }
    ()
  })
  test("getUnsafe", () => {
    module Test = {
      assertEqual(Null.getUnsafe(Null.make(3)), 3)
      Null.getUnsafe(Null.null) // Throws an error
    }
    ()
  })
})

describe("Stdlib_Nullable", () => {
  test("getUnsafe", () => {
    module Test = {
      assertEqual(Nullable.getUnsafe(Nullable.make(3)), 3)
      Nullable.getUnsafe(Nullable.null) // Throws an error
    }
    ()
  })
})

describe("Stdlib_Object", () => {
  test("copy", () => {
    module Test = {
      let original = {"name": "banana"}
      let cloned = Object.copy(original)
      assertEqual(cloned->Object.get("name"), Some("banana"))
      assertEqual(Object.is(original, cloned), false)
    }
    ()
  })
  test("createWithNull", () => {
    module Test = {
      let obj = Object.createWithNull()
      assertEqual(obj->Object.get("toString"), None)
    }
    ()
  })
  test("createWithNullAndProperties", () => {
    module Test = {
      let obj = Object.createWithNullAndProperties({"name": {"value": "banana"}})
      assertEqual(obj->Object.get("name"), Some("banana"))
      assertEqual(obj->Object.get("toString"), None)
    }
    ()
  })
  test("createWithProperties", () => {
    module Test = {
      let proto = {"kind": "fruit"}
      let obj = Object.createWithProperties(proto, {"name": {"value": "banana"}})
      assertEqual(obj->Object.get("name"), Some("banana"))
      assertEqual(obj->Object.get("kind"), Some("fruit"))
    }
    ()
  })
  test("getSymbol", () => {
    module Test = {
      let fruit = Symbol.make("fruit")
      let x = Object.make()
      x->Object.setSymbol(fruit, "banana")
      assertEqual(x->Object.getSymbol(fruit), Some("banana"))
    }
    ()
  })
  test("getSymbolUnsafe", () => {
    module Test = {
      let key = Symbol.make("meta")
      let obj = Object.make()
      obj->Object.setSymbol(key, "hello")
      assertEqual(Object.getSymbolUnsafe(obj, key), "hello")
    }
    ()
  })
  test("is", () => {
    module Test = {
      Object.is(25, 13) // false
      Object.is("abc", "abc") // true
      Object.is(undefined, undefined) // true
      Object.is(undefined, null) // false
      Object.is(-0.0, 0.0) // false
      Object.is(list{1, 2}, list{1, 2}) // false

      Object.is([1, 2, 3], [1, 2, 3]) // false
      assertEqual([1, 2, 3], [1, 2, 3]) // true
      [1, 2, 3] === [1, 2, 3] // false

      let fruit = {"name": "Apple"}
      Object.is(fruit, fruit) // true
      Object.is(fruit, {"name": "Apple"}) // false
      assertEqual(fruit, {"name": "Apple"}) // true
      fruit === {"name": "Apple"} // false
    }
    ()
  })
  test("setSymbol", () => {
    module Test = {
      let key = Symbol.make("count")
      let obj = Object.make()
      obj->Object.setSymbol(key, 5)
      assertEqual(Object.getSymbol(obj, key), Some(5))
    }
    ()
  })
})

describe("Stdlib_Option", () => {
  test("getOrThrow", () => {
    module Test = {
      assertEqual(Option.getOrThrow(Some(3)), 3)

      switch Option.getOrThrow(None) {
      | exception _ => assert(true)
      | _ => assert(false)
      }

      switch Option.getOrThrow(None, ~message="was None!") {
      | exception _ => assert(true) // Throws a JsError with the message "was None!"
      | _ => assert(false)
      }
    }
    ()
  })
  test("getUnsafe", () => {
    module Test = {
      assertEqual(Option.getUnsafe(Some(3)), 3)
      Option.getUnsafe((None: option<int>)) // Returns `undefined`, which is not a valid `int`
    }
    ()
  })
  test("orElse", () => {
    module Test = {
      assertEqual(Option.orElse(Some(1812), Some(1066)), Some(1812))
      assertEqual(Option.orElse(None, Some(1066)), Some(1066))
      assertEqual(Option.orElse(None, None), None)
    }
    ()
  })
})

describe("Stdlib_Ordering", () => {
  test("fromInt", () => {
    module Test = {
      assertEqual(Ordering.fromInt(-5), Ordering.less)
      assertEqual(Ordering.fromInt(0), Ordering.equal)
      assertEqual(Ordering.fromInt(3), Ordering.greater)
    }
    ()
  })
  test("invert", () => {
    module Test = {
      assertEqual(Ordering.invert(Ordering.less), Ordering.greater)
      assertEqual(Ordering.invert(Ordering.equal), Ordering.equal)
    }
    ()
  })
  test("isEqual", () => {
    module Test = {
      assertEqual(Ordering.isEqual(Ordering.equal), true)
      assertEqual(Ordering.isEqual(Ordering.greater), false)
    }
    ()
  })
  test("isGreater", () => {
    module Test = {
      assertEqual(Ordering.isGreater(Ordering.greater), true)
      assertEqual(Ordering.isGreater(Ordering.less), false)
    }
    ()
  })
  test("isLess", () => {
    module Test = {
      assertEqual(Ordering.isLess(Ordering.less), true)
      assertEqual(Ordering.isLess(Ordering.equal), false)
    }
    ()
  })
})

describe("Stdlib_Pair", () => {
  test("compare", () => {
    module Test = {
      assertEqual(Pair.compare((1, "a"), (1, "a"), Int.compare, String.compare), Ordering.equal)
      assertEqual(Pair.compare((1, "a"), (1, "b"), Int.compare, String.compare), Ordering.less)
      assertEqual(Pair.compare((2, "a"), (1, "b"), Int.compare, String.compare), Ordering.greater)
    }
    ()
  })
  test("equal", () => {
    module Test = {
      assertEqual(Pair.equal((1, "test"), (1, "test"), Int.equal, String.equal), true)

      assertEqual(Pair.equal((1, "test"), (2, "test"), Int.equal, String.equal), false)
    }
    ()
  })
  test("first", () => {
    module Test = {
      assertEqual(Pair.first((1, 2)), 1)
    }
    ()
  })
  test("second", () => {
    module Test = {
      assertEqual(Pair.second((1, 2)), 2)
    }
    ()
  })
})

describe("Stdlib_RegExp", () => {
  test("escape", () => {
    module Test = {
      let literal = "foo[bar]"
      let regexp = literal->RegExp.escape->RegExp.fromString
      assertEqual(regexp->RegExp.test("foo[bar]"), true)
    }
    ()
  })
})

describe("Stdlib_Result", () => {
  test("all", () => {
    module Test = {
      assertEqual(Result.all([Ok(1), Ok(2), Ok(3)]), Ok([1, 2, 3]))
      assertEqual(Result.all([Ok(1), Error(1)]), Error(1))
    }
    ()
  })
  test("compare", () => {
    module Test = {
      let good1 = Ok(59)

      let good2 = Ok(37)

      let bad1 = Error("invalid")

      let bad2 = Error("really invalid")

      let mod10cmp = (a, b) => Int.compare(mod(a, 10), mod(b, 10))

      assertEqual(Result.compare(Ok(39), Ok(57), mod10cmp, String.compare), 1.)

      assertEqual(Result.compare(Ok(57), Ok(39), mod10cmp, String.compare), -1.)

      assertEqual(Result.compare(Ok(39), Error("y"), mod10cmp, String.compare), 1.)

      assertEqual(Result.compare(Error("x"), Ok(57), mod10cmp, String.compare), -1.)

      assertEqual(Result.compare(Error("x"), Error("y"), mod10cmp, String.compare), -1.)
    }
    ()
  })
  test("equal", () => {
    module Test = {
      let good1 = Ok(42)

      let good2 = Ok(32)

      let bad1 = Error("invalid")

      let bad2 = Error("really invalid")

      let mod10equal = (a, b) => mod(a, 10) === mod(b, 10)

      assertEqual(Result.equal(good1, good2, mod10equal, String.equal), true)

      assertEqual(Result.equal(good1, bad1, mod10equal, String.equal), false)

      assertEqual(Result.equal(bad2, good2, mod10equal, String.equal), false)

      assertEqual(Result.equal(bad1, bad2, mod10equal, String.equal), false)
    }
    ()
  })
  test("flatMap", () => {
    module Test = {
      let recip = x =>
        if x !== 0.0 {
          Ok(1.0 /. x)
        } else {
          Error("Divide by zero")
        }

      assertEqual(Result.flatMap(Ok(2.0), recip), Ok(0.5))

      assertEqual(Result.flatMap(Ok(0.0), recip), Error("Divide by zero"))

      assertEqual(Result.flatMap(Error("Already bad"), recip), Error("Already bad"))
    }
    ()
  })
  testAsync("flatMapErrorAsync", async () => {
    module Test = {
      let asyncRecover = async error =>
        if error === "timeout" {
          Ok("default")
        } else {
          Error(error)
        }

      let result1 = await Result.flatMapErrorAsync(Promise.resolve(Error("timeout")), asyncRecover)
      assertEqual(result1, Ok("default"))

      let result2 = await Result.flatMapErrorAsync(Promise.resolve(Ok("default")), asyncRecover)
      assertEqual(result2, Ok("default"))
    }
    ()
  })
  testAsync("flatMapOkAsync", async () => {
    module Test = {
      let asyncValidate = async x =>
        if x > 0 {
          Ok(x * 2)
        } else {
          Error("Must be positive")
        }

      let result1 = await Result.flatMapOkAsync(Promise.resolve(Ok(5)), asyncValidate)
      assertEqual(result1, Ok(10))

      let result2 = await Result.flatMapOkAsync(
        Promise.resolve(Error("Already failed")),
        asyncValidate,
      )

      assertEqual(result2, Error("Already failed"))
    }
    ()
  })
  test("getOr", () => {
    module Test = {
      assertEqual(Result.getOr(Ok(42), 0), 42)

      assertEqual(Result.getOr(Error("Invalid Data"), 0), 0)
    }
    ()
  })
  test("getOrThrow", () => {
    module Test = {
      assertEqual(Result.getOrThrow(Result.Ok(42)), 42)

      assertEqual(
        switch Result.getOrThrow(Error("Invalid data")) {
        | exception _ => true
        | _ => false
        },
        true,
      )

      // Throws a JsError with the message "was Error!"

      assertEqual(
        switch Result.getOrThrow(Error("Invalid data"), ~message="was Error!") {
        | exception _ => true
        | _ => false
        },
        true,
      )
    }
    ()
  })
  test("map", () => {
    module Test = {
      let f = x => Math.sqrt(Int.toFloat(x))

      assertEqual(Result.map(Ok(64), f), Ok(8.0))

      assertEqual(Result.map(Error("Invalid data"), f), Error("Invalid data"))
    }
    ()
  })
  test("mapError", () => {
    module Test = {
      let format = n => `Error code: ${n->Int.toString}`
      assertEqual(Result.mapError(Error(14), format), Error("Error code: 14"))
      assertEqual(Result.mapError(Ok("abc"), format), Ok("abc"))
    }
    ()
  })
  testAsync("mapErrorAsync", async () => {
    module Test = {
      let formatError = e => `Error: ${e}`

      let result1 = await Result.mapErrorAsync(Promise.resolve(Ok(42)), formatError)
      assertEqual(result1, Ok(42))

      let result2 = await Result.mapErrorAsync(Promise.resolve(Error("invalid")), formatError)
      assertEqual(result2, Error("Error: invalid"))
    }
    ()
  })
  testAsync("mapOkAsync", async () => {
    module Test = {
      let square = x => x * x

      let result1 = await Result.mapOkAsync(Promise.resolve(Ok(4)), square)
      assertEqual(result1, Ok(16))

      let result2 = await Result.mapOkAsync(Promise.resolve(Error("invalid")), square)
      assertEqual(result2, Error("invalid"))
    }
    ()
  })
  test("mapOr", () => {
    module Test = {
      let ok = Ok(42)
      assertEqual(Result.mapOr(ok, 0, x => x / 2), 21)

      let error = Error("Invalid data")
      assertEqual(Result.mapOr(error, 0, x => x / 2), 0)
    }
    ()
  })
})

describe("Stdlib_Set", () => {
  test("fromIterable", () => {
    module Test = {
      let iterable: Iterable.t<string> = ["a", "b", "c"]->Array.asIterable

      assertEqual(
        iterable
        ->Set.fromIterable
        ->Set.size,
        3,
      )
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      let emptySet = Set.make()
      emptySet->Set.isEmpty->assertEqual(true)

      let set = Set.make()
      set->Set.add("someValue")
      set->Set.isEmpty->assertEqual(false)

      // After clearing the set
      set->Set.clear
      set->Set.isEmpty->assertEqual(true)
    }
    ()
  })
})

describe("Stdlib_String", () => {
  test("capitalize", () => {
    module Test = {
      assertEqual(String.capitalize("hello"), "Hello")
      assertEqual(String.capitalize("HELLO"), "HELLO")
      assertEqual(String.capitalize("hello world"), "Hello world")
      assertEqual(String.capitalize(""), "")
    }
    ()
  })
  test("charAt", () => {
    module Test = {
      assertEqual(String.charAt("ReScript", 0), "R")
      assertEqual(String.charAt("Hello", 12), "")
      assertEqual(String.charAt(`JS`, 5), "")
    }
    ()
  })
  test("charCodeAt", () => {
    module Test = {
      assertEqual(String.charCodeAt(`😺`, 0), Some(0xd83d))
      assertEqual(String.charCodeAt("", 0), None)
      assertEqual(String.codePointAt(`😺`, 0), Some(0x1f63a))
    }
    ()
  })
  test("charCodeAtUnsafe", () => {
    module Test = {
      assertEqual(String.charCodeAtUnsafe(`😺`, 0), 0xd83d)
      assertEqual(String.codePointAt(`😺`, 0), Some(0x1f63a))
    }
    ()
  })
  test("codePointAt", () => {
    module Test = {
      assertEqual(String.codePointAt(`¿😺?`, 1), Some(0x1f63a))
      assertEqual(String.codePointAt("abc", 5), None)
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(String.compare("hello", "hello"), Ordering.equal)
      assertEqual(String.compare("apple", "banana"), Ordering.less)
      assertEqual(String.compare("zebra", "apple"), Ordering.greater)
    }
    ()
  })
  test("concat", () => {
    module Test = {
      assertEqual(String.concat("cow", "bell"), "cowbell")
      assertEqual(String.concat("Re", "Script"), "ReScript")
    }
    ()
  })
  test("concatMany", () => {
    module Test = {
      assertEqual(String.concatMany("1st", ["2nd", "3rd", "4th"]), "1st2nd3rd4th")
    }
    ()
  })
  test("endsWith", () => {
    module Test = {
      assertEqual(String.endsWith("BuckleScript", "Script"), true)
      assertEqual(String.endsWith("BuckleShoes", "Script"), false)
    }
    ()
  })
  test("endsWithFrom", () => {
    module Test = {
      assertEqual(String.endsWithFrom("abcd", "cd", 4), true)
      assertEqual(String.endsWithFrom("abcde", "cd", 3), false)
      assertEqual(String.endsWithFrom("abcde", "cde", 99), true)
      assertEqual(String.endsWithFrom("example.dat", "ple", 7), true)
    }
    ()
  })
  test("equal", () => {
    module Test = {
      assertEqual(String.equal("hello", "hello"), true)
      assertEqual(String.equal("hello", "world"), false)
      assertEqual(String.equal("", ""), true)
    }
    ()
  })
  test("fromCharCode", () => {
    module Test = {
      assertEqual(String.fromCharCode(65), "A")
      assertEqual(String.fromCharCode(0x3c8), `ψ`)
      assertEqual(String.fromCharCode(0xd55c), `한`)
      assertEqual(String.fromCharCode(-64568), `ψ`)
    }
    ()
  })
  test("fromCharCodeMany", () => {
    module Test = {
      assertEqual(String.fromCharCodeMany([189, 43, 190, 61]), "½+¾=")
      assertEqual(String.fromCharCodeMany([65, 66, 67]), "ABC")
    }
    ()
  })
  test("fromCodePoint", () => {
    module Test = {
      assertEqual(String.fromCodePoint(65), "A")
      assertEqual(String.fromCodePoint(0x3c8), `ψ`)
      assertEqual(String.fromCodePoint(0xd55c), `한`)
      assertEqual(String.fromCodePoint(0x1f63a), `😺`)
    }
    ()
  })
  test("fromCodePointMany", () => {
    module Test = {
      assertEqual(String.fromCodePointMany([0xd55c, 0xae00, 0x1f63a]), `한글😺`)
    }
    ()
  })
  test("get", () => {
    module Test = {
      assertEqual(String.get("ReScript", 0), Some("R"))
      assertEqual(String.get("Hello", 4), Some("o"))
      assertEqual(String.get(`JS`, 4), None)
    }
    ()
  })
  test("getSymbolUnsafe", () => {
    module Test = {
      let it: IteratorObject.t<string, unit, unknown> = (
        "foo"->String.getSymbolUnsafe(Symbol.iterator)
      )()

      assertEqual(Nullable.make(it)->Nullable.isNullable, false)
    }
    ()
  })
  test("getUnsafe", () => {
    module Test = {
      assertEqual(String.getUnsafe("ReScript", 0), "R")
      assertEqual(String.getUnsafe("Hello", 4), "o")
    }
    ()
  })
  test("includes", () => {
    module Test = {
      assertEqual(String.includes("programmer", "gram"), true)
      assertEqual(String.includes("programmer", "er"), true)
      assertEqual(String.includes("programmer", "pro"), true)
      assertEqual(String.includes("programmer.dat", "xyz"), false)
    }
    ()
  })
  test("includesFrom", () => {
    module Test = {
      assertEqual(String.includesFrom("programmer", "gram", 1), true)
      assertEqual(String.includesFrom("programmer", "gram", 4), false)
      assertEqual(String.includesFrom(`대한민국`, `한`, 1), true)
    }
    ()
  })
  test("indexOf", () => {
    module Test = {
      assertEqual(String.indexOf("bookseller", "ok"), 2)
      assertEqual(String.indexOf("bookseller", "sell"), 4)
      assertEqual(String.indexOf("beekeeper", "ee"), 1)
      assertEqual(String.indexOf("bookseller", "xyz"), -1)
    }
    ()
  })
  test("indexOfFrom", () => {
    module Test = {
      assertEqual(String.indexOfFrom("bookseller", "ok", 1), 2)
      assertEqual(String.indexOfFrom("bookseller", "sell", 2), 4)
      assertEqual(String.indexOfFrom("bookseller", "sell", 5), -1)
    }
    ()
  })
  test("indexOfOpt", () => {
    module Test = {
      assertEqual(String.indexOfOpt("bookseller", "ok"), Some(2))
      assertEqual(String.indexOfOpt("bookseller", "xyz"), None)
    }
    ()
  })
  test("isEmpty", () => {
    module Test = {
      assertEqual(String.isEmpty(""), true)
      assertEqual(String.isEmpty("hello"), false)
      assertEqual(String.isEmpty("  "), false)
    }
    ()
  })
  test("lastIndexOf", () => {
    module Test = {
      assertEqual(String.lastIndexOf("bookseller", "ok"), 2)
      assertEqual(String.lastIndexOf("beekeeper", "ee"), 4)
      assertEqual(String.lastIndexOf("abcdefg", "xyz"), -1)
    }
    ()
  })
  test("lastIndexOfFrom", () => {
    module Test = {
      assertEqual(String.lastIndexOfFrom("bookseller", "ok", 6), 2)
      assertEqual(String.lastIndexOfFrom("beekeeper", "ee", 8), 4)
      assertEqual(String.lastIndexOfFrom("beekeeper", "ee", 3), 1)
      assertEqual(String.lastIndexOfFrom("abcdefg", "xyz", 4), -1)
    }
    ()
  })
  test("lastIndexOfOpt", () => {
    module Test = {
      assertEqual(String.lastIndexOfOpt("bookseller", "ok"), Some(2))
      assertEqual(String.lastIndexOfOpt("beekeeper", "ee"), Some(4))
      assertEqual(String.lastIndexOfOpt("abcdefg", "xyz"), None)
    }
    ()
  })
  test("length", () => {
    module Test = {
      assertEqual(String.length("abcd"), 4)
    }
    ()
  })
  test("localeCompare", () => {
    module Test = {
      assertEqual(String.localeCompare("a", "c") < 0.0, true)
      assertEqual(String.localeCompare("a", "a"), 0.0)
      assertEqual(String.localeCompare("a", "b", ~locales=["en-US"]) < 0.0, true)

      assertEqual(
        String.localeCompare("a", "A", ~locales=["en-US"], ~options={sensitivity: #base}),
        0.0,
      )
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(String.make(3.5), "3.5")
      assertEqual(String.make([1, 2, 3]), "1,2,3")
    }
    ()
  })
  test("match", () => {
    module Test = {
      assertEqual(String.match("The better bats", /b[aeiou]t/), Some([Some("bet")]))
      assertEqual(String.match("The better bats", /b[aeiou]t/g), Some([Some("bet"), Some("bat")]))

      assertEqual(
        String.match("Today is 2018-04-05.", /(\d+)-(\d+)-(\d+)/),
        Some([Some("2018-04-05"), Some("2018"), Some("04"), Some("05")]),
      )

      assertEqual(
        String.match("The optional example", /(foo)?(example)/),
        Some([Some("example"), None, Some("example")]),
      )

      assertEqual(String.match("The large container.", /b[aeiou]g/), None)
    }
    ()
  })
  test("normalize", () => {
    module Test = {
      let string1 = "\u00F1"
      let string2 = "\u006E\u0303"

      assert(string1 != string2) // true
      assertEqual(String.normalize(string1), String.normalize(string2))
    }
    ()
  })
  test("padEnd", () => {
    module Test = {
      assertEqual(String.padEnd("Hello", 10, "."), "Hello.....")
      assertEqual(String.padEnd("abc", 1, ""), "abc")
    }
    ()
  })
  test("padStart", () => {
    module Test = {
      assertEqual(String.padStart("abc", 5, " "), "  abc")
      assertEqual(String.padStart("abc", 6, "123465"), "123abc")
    }
    ()
  })
  test("repeat", () => {
    module Test = {
      assertEqual(String.repeat("ha", 3), "hahaha")
      assertEqual(String.repeat("empty", 0), "")
    }
    ()
  })
  test("replace", () => {
    module Test = {
      assertEqual(String.replace("old string", "old", "new"), "new string")
      assertEqual(String.replace("the cat and the dog", "the", "this"), "this cat and the dog")
    }
    ()
  })
  test("replaceAll", () => {
    module Test = {
      assertEqual(String.replaceAll("old old string", "old", "new"), "new new string")
      assertEqual(String.replaceAll("the cat and the dog", "the", "this"), "this cat and this dog")
    }
    ()
  })
  test("replaceAllRegExp", () => {
    module Test = {
      assertEqual(String.replaceAllRegExp("vowels be gone", /[aeiou]/g, "x"), "vxwxls bx gxnx")
      assertEqual(String.replaceAllRegExp("aabbcc", /b/g, "."), "aa..cc")
    }
    ()
  })
  test("replaceRegExp", () => {
    module Test = {
      assertEqual(String.replaceRegExp("vowels be gone", /[aeiou]/g, "x"), "vxwxls bx gxnx")
      assertEqual(String.replaceRegExp("Juan Fulano", /(\w+) (\w+)/, "$2, $1"), "Fulano, Juan")
    }
    ()
  })
  test("replaceRegExpBy0Unsafe", () => {
    module Test = {
      let str = "beautiful vowels"
      let re = /[aeiou]/g
      let matchFn = (~match, ~offset as _, ~input as _) => String.toUpperCase(match)
      assertEqual(String.replaceRegExpBy0Unsafe(str, re, matchFn), "bEAUtIfUl vOwEls")
    }
    ()
  })
  test("replaceRegExpBy1Unsafe", () => {
    module Test = {
      let str = "Jony is 40"
      let re = /(Jony is )\d+/g

      let matchFn = (~match as _, ~group1, ~offset as _, ~input as _) => {
        group1 ++ "41"
      }

      assertEqual(String.replaceRegExpBy1Unsafe(str, re, matchFn), "Jony is 41")
    }
    ()
  })
  test("replaceRegExpBy2Unsafe", () => {
    module Test = {
      let str = "7 times 6"
      let re = /(\d+) times (\d+)/

      let matchFn = (~match as _, ~group1, ~group2, ~offset as _, ~input as _) => {
        switch (Int.fromString(group1), Int.fromString(group2)) {
        | (Some(x), Some(y)) => Int.toString(x * y)
        | _ => "???"
        }
      }

      assertEqual(String.replaceRegExpBy2Unsafe(str, re, matchFn), "42")
    }
    ()
  })
  test("search", () => {
    module Test = {
      assertEqual(String.search("testing 1 2 3", /\d+/), 8)
      assertEqual(String.search("no numbers", /\d+/), -1)
    }
    ()
  })
  test("searchOpt", () => {
    module Test = {
      assertEqual(String.searchOpt("testing 1 2 3", /\d+/), Some(8))
      assertEqual(String.searchOpt("no numbers", /\d+/), None)
    }
    ()
  })
  test("slice", () => {
    module Test = {
      assertEqual(String.slice("abcdefg", ~start=2, ~end=5), "cde")
      assertEqual(String.slice("abcdefg", ~start=2, ~end=9), "cdefg")
      assertEqual(String.slice("abcdefg", ~start=-4, ~end=-2), "de")
      assertEqual(String.slice("abcdefg", ~start=5, ~end=1), "")
      assertEqual(String.slice("abcdefg", ~start=2), "cdefg")
      assertEqual(String.slice("Hello World", ~start=6), "World")
    }
    ()
  })
  test("split", () => {
    module Test = {
      assertEqual(String.split("2018-01-02", "-"), ["2018", "01", "02"])
      assertEqual(String.split("a,b,,c", ","), ["a", "b", "", "c"])

      assertEqual(
        String.split("good::bad as great::awful", "::"),
        ["good", "bad as great", "awful"],
      )

      assertEqual(String.split("has-no-delimiter", ";"), ["has-no-delimiter"])
    }
    ()
  })
  test("splitAtMost", () => {
    module Test = {
      assertEqual(String.splitAtMost("ant/bee/cat/dog/elk", "/", ~limit=3), ["ant", "bee", "cat"])
      assertEqual(String.splitAtMost("ant/bee/cat/dog/elk", "/", ~limit=0), [])

      assertEqual(
        String.splitAtMost("ant/bee/cat/dog/elk", "/", ~limit=9),
        ["ant", "bee", "cat", "dog", "elk"],
      )
    }
    ()
  })
  test("splitByRegExp", () => {
    module Test = {
      assertEqual(String.splitByRegExp("Jan,Feb,Mar", /,/), [Some("Jan"), Some("Feb"), Some("Mar")])
    }
    ()
  })
  test("splitByRegExpAtMost", () => {
    module Test = {
      assertEqual(
        String.splitByRegExpAtMost("Hello World. How are you doing?", / /, ~limit=3),
        [Some("Hello"), Some("World."), Some("How")],
      )
    }
    ()
  })
  test("startsWith", () => {
    module Test = {
      assertEqual(String.startsWith("BuckleScript", "Buckle"), true)
      assertEqual(String.startsWith("BuckleScript", ""), true)
      assertEqual(String.startsWith("JavaScript", "Buckle"), false)
    }
    ()
  })
  test("startsWithFrom", () => {
    module Test = {
      assertEqual(String.startsWithFrom("BuckleScript", "kle", 3), true)
      assertEqual(String.startsWithFrom("BuckleScript", "", 3), true)
      assertEqual(String.startsWithFrom("JavaScript", "Buckle", 2), false)
    }
    ()
  })
  test("substring", () => {
    module Test = {
      assertEqual(String.substring("playground", ~start=3, ~end=6), "ygr")
      assertEqual(String.substring("playground", ~start=6, ~end=3), "ygr")
      assertEqual(String.substring("playground", ~start=4, ~end=12), "ground")
      assertEqual(String.substring("playground", ~start=4), "ground")
      assertEqual(String.substring("Hello World", ~start=6), "World")
    }
    ()
  })
  test("toLowerCase", () => {
    module Test = {
      assertEqual(String.toLowerCase("ABC"), "abc")
      assertEqual(String.toLowerCase(`ΣΠ`), `σπ`)
      assertEqual(String.toLowerCase(`ΠΣ`), `πς`)
    }
    ()
  })
  test("toUpperCase", () => {
    module Test = {
      assertEqual(String.toUpperCase("abc"), "ABC")
      assertEqual(String.toUpperCase(`Straße`), `STRASSE`)
      assertEqual(String.toUpperCase(`πς`), `ΠΣ`)
    }
    ()
  })
  test("trim", () => {
    module Test = {
      assertEqual(String.trim("   abc def   "), "abc def")
      assertEqual(String.trim("\n\r\t abc def \n\n\t\r "), "abc def")
    }
    ()
  })
  test("trimEnd", () => {
    module Test = {
      assertEqual(String.trimEnd("   Hello world!   "), "   Hello world!")
      assertEqual(String.trimEnd("   Hello   world!   "), "   Hello   world!")
    }
    ()
  })
  test("trimStart", () => {
    module Test = {
      assertEqual(String.trimStart("   Hello world!   "), "Hello world!   ")
      assertEqual(String.trimStart("   Hello   world!   "), "Hello   world!   ")
    }
    ()
  })
})

describe("Stdlib_Symbol", () => {
  test("description", () => {
    module Test = {
      let sym = Symbol.make("sym1")
      assertEqual(Symbol.description(sym), Some("sym1"))
    }
    ()
  })
  test("getFor", () => {
    module Test = {
      assertEqual(Symbol.getFor("sym1"), Symbol.getFor("sym1"))
    }
    ()
  })
  test("keyFor", () => {
    module Test = {
      let globalSym = Symbol.getFor("sym1") // Global symbol

      assertEqual(globalSym->Option.flatMap(Symbol.description), Some("sym1"))
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(Symbol.make("sym1")->Symbol.description, Some("sym1"))
    }
    ()
  })
  test("toString", () => {
    module Test = {
      let sym = Symbol.make("sym1")

      assertEqual(Symbol.toString(sym), "Symbol(sym1)")
    }
    ()
  })
})

describe("", () => {
  test("Stdlib_Temporal", () => {
    module Test = {
      let date = Temporal.PlainDate.fromStringOrThrow("2024-02-29")
      let nextYear = date->Temporal.PlainDate.addFields({years: 1.})
      assertEqual(nextYear->Temporal.PlainDate.toString, "2025-02-28")
    }
    ()
  })
})

describe("Stdlib_Temporal_Duration", () => {
  test("abs", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: -1.})
        ->Temporal.Duration.abs
        ->Temporal.Duration.toString,
        "PT1H",
      )
    }
    ()
  })
  test("add", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 1.})
        ->Temporal.Duration.add(Temporal.Duration.fromFields({minutes: 90.}))
        ->Temporal.Duration.toString,
        "PT2H30M",
      )
    }
    ()
  })
  test("addFields", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 1.})
        ->Temporal.Duration.addFields({minutes: 90.})
        ->Temporal.Duration.toString,
        "PT2H30M",
      )
    }
    ()
  })
  test("blank", () => {
    module Test = {
      assertEqual(Temporal.Duration.make()->Temporal.Duration.blank, true)
    }
    ()
  })
  test("compare", () => {
    module Test = {
      let ninetyMinutes = Temporal.Duration.fromFields({minutes: 90.})
      let oneHour = Temporal.Duration.fromFields({hours: 1.})
      assertEqual(Temporal.Duration.compare(ninetyMinutes, oneHour), Ordering.greater)

      assertEqual(
        Temporal.Duration.compare(
          Temporal.Duration.fromFields({days: 1.}),
          Temporal.Duration.fromFields({hours: 24.}),
        ),
        Ordering.equal,
      )
    }
    ()
  })
  test("compareWithOptions", () => {
    module Test = {
      let oneMonth = Temporal.Duration.fromFields({months: 1.})
      let thirtyDays = Temporal.Duration.fromFields({days: 30.})
      let february = Temporal.PlainDate.fromStringOrThrow("2024-02-01")

      assertEqual(
        Temporal.Duration.compareWithOptions(
          oneMonth,
          thirtyDays,
          {relativeTo: Temporal.Duration.relativeToPlainDate(february)},
        ),
        Ordering.less,
      )
    }
    ()
  })
  test("fromFields", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 1., minutes: 30.})->Temporal.Duration.toString,
        "PT1H30M",
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromString("PT1H30M")->Option.map(Temporal.Duration.minutes),
        Some(30.),
      )

      assertEqual(Temporal.Duration.fromString("1 hour"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(Temporal.Duration.fromStringOrThrow("PT1H30M")->Temporal.Duration.minutes, 30.)
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(Temporal.Duration.make()->Temporal.Duration.toString, "PT0S")

      assertEqual(
        Temporal.Duration.make(~hours=1., ~minutes=30.)->Temporal.Duration.toString,
        "PT1H30M",
      )
    }
    ()
  })
  test("negated", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 1.})
        ->Temporal.Duration.negated
        ->Temporal.Duration.toString,
        "-PT1H",
      )
    }
    ()
  })
  test("round", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({minutes: 130.})
        ->Temporal.Duration.round({largestUnit: #hour})
        ->Temporal.Duration.toString,
        "PT2H10M",
      )
    }
    ()
  })
  test("sign", () => {
    module Test = {
      assertEqual(Temporal.Duration.fromFields({hours: -1.})->Temporal.Duration.sign, -1)
    }
    ()
  })
  test("subtract", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 2.})
        ->Temporal.Duration.subtract(Temporal.Duration.fromFields({minutes: 30.}))
        ->Temporal.Duration.toString,
        "PT1H30M",
      )
    }
    ()
  })
  test("subtractFields", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 2.})
        ->Temporal.Duration.subtractFields({minutes: 30.})
        ->Temporal.Duration.toString,
        "PT1H30M",
      )
    }
    ()
  })
  test("toString", () => {
    module Test = {
      let duration = Temporal.Duration.fromFields({seconds: 1., milliseconds: 500.})
      assertEqual(duration->Temporal.Duration.toString, "PT1.5S")

      assertEqual(
        duration->Temporal.Duration.toString(~options={fractionalSecondDigits: #3}),
        "PT1.500S",
      )
    }
    ()
  })
  test("total", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 1., minutes: 30.})->Temporal.Duration.total({
          unit: #minute,
        }),
        90.,
      )
    }
    ()
  })
  test("with", () => {
    module Test = {
      assertEqual(
        Temporal.Duration.fromFields({hours: 1.})
        ->Temporal.Duration.with({minutes: 15.})
        ->Temporal.Duration.toString,
        "PT1H15M",
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_Instant", () => {
  test("add", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromEpochMilliseconds(0.)
        ->Temporal.Instant.add(Temporal.Duration.fromFields({hours: 1.}))
        ->Temporal.Instant.toString,
        "1970-01-01T01:00:00Z",
      )
    }
    ()
  })
  test("addFields", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromEpochMilliseconds(0.)
        ->Temporal.Instant.addFields({minutes: 90.})
        ->Temporal.Instant.toString,
        "1970-01-01T01:30:00Z",
      )
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.compare(
          Temporal.Instant.fromEpochMilliseconds(0.),
          Temporal.Instant.fromEpochMilliseconds(1.),
        ),
        Ordering.less,
      )
    }
    ()
  })
  test("epochNanoseconds", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromEpochMilliseconds(1.)->Temporal.Instant.epochNanoseconds,
        1_000_000n,
      )
    }
    ()
  })
  test("equals", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromStringOrThrow("1970-01-01T09:00:00+09:00")->Temporal.Instant.equals(
          Temporal.Instant.fromEpochMilliseconds(0.),
        ),
        true,
      )
    }
    ()
  })
  test("fromEpochMilliseconds", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromEpochMilliseconds(0.)->Temporal.Instant.toString,
        "1970-01-01T00:00:00Z",
      )
    }
    ()
  })
  test("fromEpochNanoseconds", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromEpochNanoseconds(1_000_000_000n)->Temporal.Instant.epochMilliseconds,
        1000.,
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromString("2024-01-01T00:00:00Z")->Option.map(
          Temporal.Instant.epochMilliseconds,
        ),
        Some(1704067200000.),
      )

      assertEqual(Temporal.Instant.fromString("2024-01-01"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromStringOrThrow(
          "2024-01-01T00:00:00Z",
        )->Temporal.Instant.epochMilliseconds,
        1704067200000.,
      )
    }
    ()
  })
  test("round", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromStringOrThrow("2024-01-01T10:20:30.5Z")
        ->Temporal.Instant.round({smallestUnit: #second})
        ->Temporal.Instant.toString,
        "2024-01-01T10:20:31Z",
      )
    }
    ()
  })
  test("since", () => {
    module Test = {
      let start = Temporal.Instant.fromEpochMilliseconds(0.)
      let end = Temporal.Instant.fromEpochMilliseconds(5_400_000.)

      assertEqual(
        end
        ->Temporal.Instant.since(start, ~options={largestUnit: #minute})
        ->Temporal.Duration.toString,
        "PT90M",
      )
    }
    ()
  })
  test("subtractFields", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromEpochMilliseconds(0.)
        ->Temporal.Instant.subtractFields({seconds: 1.})
        ->Temporal.Instant.toString,
        "1969-12-31T23:59:59Z",
      )
    }
    ()
  })
  test("toString", () => {
    module Test = {
      let epoch = Temporal.Instant.fromEpochMilliseconds(0.)
      assertEqual(epoch->Temporal.Instant.toString, "1970-01-01T00:00:00Z")

      assertEqual(
        epoch->Temporal.Instant.toString(~options={timeZone: "Asia/Seoul"}),
        "1970-01-01T09:00:00+09:00",
      )
    }
    ()
  })
  test("toZonedDateTimeISO", () => {
    module Test = {
      assertEqual(
        Temporal.Instant.fromEpochMilliseconds(0.)
        ->Temporal.Instant.toZonedDateTimeISO("UTC")
        ->Temporal.ZonedDateTime.toString,
        "1970-01-01T00:00:00+00:00[UTC]",
      )
    }
    ()
  })
  test("until", () => {
    module Test = {
      let start = Temporal.Instant.fromEpochMilliseconds(0.)
      let end = Temporal.Instant.fromEpochMilliseconds(5_400_000.)
      assertEqual(start->Temporal.Instant.until(end)->Temporal.Duration.toString, "PT5400S")

      assertEqual(
        start
        ->Temporal.Instant.until(end, ~options={largestUnit: #hour})
        ->Temporal.Duration.toString,
        "PT1H30M",
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_Now", () => {
  test("zonedDateTimeISO", () => {
    module Test = {
      assertEqual(
        Temporal.Now.zonedDateTimeISO(~timeZone="UTC")->Temporal.ZonedDateTime.timeZoneId,
        "UTC",
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_PlainDate", () => {
  test("add", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-01-31")
        ->Temporal.PlainDate.add(Temporal.Duration.fromFields({months: 1.}))
        ->Temporal.PlainDate.toString,
        "2024-02-29",
      )
    }
    ()
  })
  test("addFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.addFields({days: 1.})
        ->Temporal.PlainDate.toString,
        "2024-03-01",
      )
    }
    ()
  })
  test("calendarId", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.calendarId,
        #iso8601,
      )
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(
        ["2024-03-01", "2024-01-01"]
        ->Array.map(Temporal.PlainDate.fromStringOrThrow)
        ->Array.toSorted(Temporal.PlainDate.compare)
        ->Array.map(date => date->Temporal.PlainDate.toString),
        ["2024-01-01", "2024-03-01"],
      )
    }
    ()
  })
  test("dayOfWeek", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.dayOfWeek,
        4,
      )
    }
    ()
  })
  test("dayOfYear", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.dayOfYear,
        60,
      )
    }
    ()
  })
  test("daysInMonth", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-01")->Temporal.PlainDate.daysInMonth,
        29,
      )
    }
    ()
  })
  test("equals", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.equals(
          Temporal.PlainDate.make(~year=2024, ~month=2, ~day=29),
        ),
        true,
      )
    }
    ()
  })
  test("era", () => {
    module Test = {
      assertEqual(Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.era, None)
    }
    ()
  })
  test("fromFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromFields({year: 2024, month: 2, day: 30})->Temporal.PlainDate.toString,
        "2024-02-29",
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromString("2024-02-29")->Option.map(Temporal.PlainDate.day),
        Some(29),
      )

      assertEqual(Temporal.PlainDate.fromString("2024-02-30"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.day, 29)
    }
    ()
  })
  test("inLeapYear", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.inLeapYear,
        true,
      )
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.make(~year=2024, ~month=2, ~day=29)->Temporal.PlainDate.toString,
        "2024-02-29",
      )
    }
    ()
  })
  test("month", () => {
    module Test = {
      assertEqual(Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.month, 2)
    }
    ()
  })
  test("monthCode", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.monthCode,
        "M02",
      )
    }
    ()
  })
  test("since", () => {
    module Test = {
      let start = Temporal.PlainDate.fromStringOrThrow("2024-01-01")
      let end = Temporal.PlainDate.fromStringOrThrow("2024-03-01")

      assertEqual(
        end
        ->Temporal.PlainDate.since(start, ~options={largestUnit: #month})
        ->Temporal.Duration.toString,
        "P2M",
      )
    }
    ()
  })
  test("subtractFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.subtractFields({years: 1.})
        ->Temporal.PlainDate.toString,
        "2023-02-28",
      )
    }
    ()
  })
  test("toLocaleString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.toLocaleString(
          ~locales=["en-US"],
        ),
        "2/29/2024",
      )
    }
    ()
  })
  test("toPlainDateTime", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.toPlainDateTime(~time=Temporal.PlainTime.make(~hour=9, ~minute=30))
        ->Temporal.PlainDateTime.toString,
        "2024-02-29T09:30:00",
      )
    }
    ()
  })
  test("toPlainMonthDay", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.toPlainMonthDay
        ->Temporal.PlainMonthDay.toString,
        "02-29",
      )
    }
    ()
  })
  test("toPlainYearMonth", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.toPlainYearMonth
        ->Temporal.PlainYearMonth.toString,
        "2024-02",
      )
    }
    ()
  })
  test("toString", () => {
    module Test = {
      let date = Temporal.PlainDate.fromStringOrThrow("2024-02-29")
      assertEqual(date->Temporal.PlainDate.toString, "2024-02-29")

      assertEqual(
        date->Temporal.PlainDate.toString(~options={calendarName: #always}),
        "2024-02-29[u-ca=iso8601]",
      )
    }
    ()
  })
  test("toZonedDateTime", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.toZonedDateTime({timeZone: "UTC"})
        ->Temporal.ZonedDateTime.toString,
        "2024-02-29T00:00:00+00:00[UTC]",
      )
    }
    ()
  })
  test("until", () => {
    module Test = {
      let start = Temporal.PlainDate.fromStringOrThrow("2024-01-01")
      let end = Temporal.PlainDate.fromStringOrThrow("2024-03-01")
      assertEqual(start->Temporal.PlainDate.until(end)->Temporal.Duration.toString, "P60D")

      assertEqual(
        start
        ->Temporal.PlainDate.until(end, ~options={largestUnit: #month})
        ->Temporal.Duration.toString,
        "P2M",
      )
    }
    ()
  })
  test("weekOfYear", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")->Temporal.PlainDate.weekOfYear,
        Some(9),
      )
    }
    ()
  })
  test("with", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.with({day: 1})
        ->Temporal.PlainDate.toString,
        "2024-02-01",
      )
    }
    ()
  })
  test("withCalendar", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-02-29")
        ->Temporal.PlainDate.withCalendar(#gregory)
        ->Temporal.PlainDate.calendarId,
        #gregory,
      )
    }
    ()
  })
  test("yearOfWeek", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDate.fromStringOrThrow("2024-12-30")->Temporal.PlainDate.yearOfWeek,
        Some(2025),
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_PlainDateTime", () => {
  test("addFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T23:00")
        ->Temporal.PlainDateTime.addFields({hours: 2.})
        ->Temporal.PlainDateTime.toString,
        "2024-03-01T01:00:00",
      )
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.compare(
          Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:30"),
          Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:00"),
        ),
        Ordering.greater,
      )
    }
    ()
  })
  test("fromFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromFields({
          year: 2024,
          month: 2,
          day: 29,
          hour: 9,
        })->Temporal.PlainDateTime.toString,
        "2024-02-29T09:00:00",
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromString("2024-02-29T09:30")->Option.map(
          Temporal.PlainDateTime.hour,
        ),
        Some(9),
      )

      assertEqual(Temporal.PlainDateTime.fromString("2024-02-29T25:00"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:30")->Temporal.PlainDateTime.hour,
        9,
      )
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.make(
          ~year=2024,
          ~month=2,
          ~day=29,
          ~hour=9,
          ~minute=30,
        )->Temporal.PlainDateTime.toString,
        "2024-02-29T09:30:00",
      )
    }
    ()
  })
  test("round", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T13:00")
        ->Temporal.PlainDateTime.round({smallestUnit: #day})
        ->Temporal.PlainDateTime.toString,
        "2024-03-01T00:00:00",
      )
    }
    ()
  })
  test("toPlainTime", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:30")
        ->Temporal.PlainDateTime.toPlainTime
        ->Temporal.PlainTime.toString,
        "09:30:00",
      )
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow(
          "2024-02-29T09:30",
        )->Temporal.PlainDateTime.toString(~options={smallestUnit: #minute}),
        "2024-02-29T09:30",
      )
    }
    ()
  })
  test("toZonedDateTime", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:30")
        ->Temporal.PlainDateTime.toZonedDateTime("Asia/Seoul")
        ->Temporal.ZonedDateTime.toString,
        "2024-02-29T09:30:00+09:00[Asia/Seoul]",
      )
    }
    ()
  })
  test("until", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:00")
        ->Temporal.PlainDateTime.until(Temporal.PlainDateTime.fromStringOrThrow("2024-03-01T10:30"))
        ->Temporal.Duration.toString,
        "P1DT1H30M",
      )
    }
    ()
  })
  test("with", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:30")
        ->Temporal.PlainDateTime.with({hour: 12})
        ->Temporal.PlainDateTime.toString,
        "2024-02-29T12:30:00",
      )
    }
    ()
  })
  test("withPlainTime", () => {
    module Test = {
      assertEqual(
        Temporal.PlainDateTime.fromStringOrThrow("2024-02-29T09:30")
        ->Temporal.PlainDateTime.withPlainTime
        ->Temporal.PlainDateTime.toString,
        "2024-02-29T00:00:00",
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_PlainMonthDay", () => {
  test("fromFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainMonthDay.fromFields({month: 2, day: 29})->Temporal.PlainMonthDay.toString,
        "02-29",
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainMonthDay.fromString("12-25")->Option.map(Temporal.PlainMonthDay.day),
        Some(25),
      )

      assertEqual(Temporal.PlainMonthDay.fromString("13-01"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(Temporal.PlainMonthDay.fromStringOrThrow("12-25")->Temporal.PlainMonthDay.day, 25)
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(
        Temporal.PlainMonthDay.make(~month=12, ~day=25)->Temporal.PlainMonthDay.toString,
        "12-25",
      )
    }
    ()
  })
  test("monthCode", () => {
    module Test = {
      assertEqual(
        Temporal.PlainMonthDay.fromStringOrThrow("12-25")->Temporal.PlainMonthDay.monthCode,
        "M12",
      )
    }
    ()
  })
  test("toLocaleString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainMonthDay.fromStringOrThrow("12-25")->Temporal.PlainMonthDay.toLocaleString(
          ~locales=["en-US"],
          ~options={calendar: #iso8601},
        ),
        "12-25",
      )
    }
    ()
  })
  test("toPlainDate", () => {
    module Test = {
      assertEqual(
        Temporal.PlainMonthDay.fromStringOrThrow("02-29")
        ->Temporal.PlainMonthDay.toPlainDate({year: 2023})
        ->Temporal.PlainDate.toString,
        "2023-02-28",
      )
    }
    ()
  })
  test("with", () => {
    module Test = {
      assertEqual(
        Temporal.PlainMonthDay.fromStringOrThrow("12-25")
        ->Temporal.PlainMonthDay.with({day: 24})
        ->Temporal.PlainMonthDay.toString,
        "12-24",
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_PlainTime", () => {
  test("addFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromStringOrThrow("23:30")
        ->Temporal.PlainTime.addFields({hours: 1.})
        ->Temporal.PlainTime.toString,
        "00:30:00",
      )
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.compare(
          Temporal.PlainTime.make(~hour=9),
          Temporal.PlainTime.make(~hour=17),
        ),
        Ordering.less,
      )
    }
    ()
  })
  test("equals", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromStringOrThrow("09:30")->Temporal.PlainTime.equals(
          Temporal.PlainTime.make(~hour=9, ~minute=30),
        ),
        true,
      )
    }
    ()
  })
  test("fromFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromFields({hour: 25})->Temporal.PlainTime.toString,
        "23:00:00",
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromString("09:30")->Option.map(Temporal.PlainTime.minute),
        Some(30),
      )

      assertEqual(Temporal.PlainTime.fromString("25:00"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(Temporal.PlainTime.fromStringOrThrow("09:30")->Temporal.PlainTime.minute, 30)
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.make(~hour=9, ~minute=30)->Temporal.PlainTime.toString,
        "09:30:00",
      )
    }
    ()
  })
  test("round", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromStringOrThrow("09:30")
        ->Temporal.PlainTime.round({smallestUnit: #hour})
        ->Temporal.PlainTime.toString,
        "10:00:00",
      )
    }
    ()
  })
  test("since", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromStringOrThrow("10:30")
        ->Temporal.PlainTime.since(
          Temporal.PlainTime.fromStringOrThrow("09:00"),
          ~options={largestUnit: #minute},
        )
        ->Temporal.Duration.toString,
        "PT90M",
      )
    }
    ()
  })
  test("subtractFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromStringOrThrow("00:30")
        ->Temporal.PlainTime.subtractFields({hours: 1.})
        ->Temporal.PlainTime.toString,
        "23:30:00",
      )
    }
    ()
  })
  test("toString", () => {
    module Test = {
      let time = Temporal.PlainTime.fromStringOrThrow("09:30")
      assertEqual(time->Temporal.PlainTime.toString, "09:30:00")
      assertEqual(time->Temporal.PlainTime.toString(~options={smallestUnit: #minute}), "09:30")
    }
    ()
  })
  test("until", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromStringOrThrow("09:00")
        ->Temporal.PlainTime.until(Temporal.PlainTime.fromStringOrThrow("10:30"))
        ->Temporal.Duration.toString,
        "PT1H30M",
      )
    }
    ()
  })
  test("with", () => {
    module Test = {
      assertEqual(
        Temporal.PlainTime.fromStringOrThrow("09:30")
        ->Temporal.PlainTime.with({minute: 0})
        ->Temporal.PlainTime.toString,
        "09:00:00",
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_PlainYearMonth", () => {
  test("addFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromStringOrThrow("2024-02")
        ->Temporal.PlainYearMonth.addFields({months: 11.})
        ->Temporal.PlainYearMonth.toString,
        "2025-01",
      )
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.compare(
          Temporal.PlainYearMonth.fromStringOrThrow("2024-02"),
          Temporal.PlainYearMonth.fromStringOrThrow("2024-02"),
        ),
        Ordering.equal,
      )
    }
    ()
  })
  test("fromFields", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromFields({
          year: 2024,
          month: 13,
        })->Temporal.PlainYearMonth.toString,
        "2024-12",
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromString("2024-02")->Option.map(Temporal.PlainYearMonth.month),
        Some(2),
      )

      assertEqual(Temporal.PlainYearMonth.fromString("2024-13"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromStringOrThrow("2024-02")->Temporal.PlainYearMonth.daysInMonth,
        29,
      )
    }
    ()
  })
  test("make", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.make(~year=2024, ~month=2)->Temporal.PlainYearMonth.toString,
        "2024-02",
      )
    }
    ()
  })
  test("toLocaleString", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromStringOrThrow(
          "2024-02",
        )->Temporal.PlainYearMonth.toLocaleString(
          ~locales=["en-US"],
          ~options={calendar: #iso8601},
        ),
        "2024-02",
      )
    }
    ()
  })
  test("toPlainDate", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromStringOrThrow("2024-02")
        ->Temporal.PlainYearMonth.toPlainDate({day: 15})
        ->Temporal.PlainDate.toString,
        "2024-02-15",
      )
    }
    ()
  })
  test("until", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromStringOrThrow("2024-02")
        ->Temporal.PlainYearMonth.until(Temporal.PlainYearMonth.fromStringOrThrow("2025-05"))
        ->Temporal.Duration.toString,
        "P1Y3M",
      )
    }
    ()
  })
  test("with", () => {
    module Test = {
      assertEqual(
        Temporal.PlainYearMonth.fromStringOrThrow("2024-02")
        ->Temporal.PlainYearMonth.with({month: 3})
        ->Temporal.PlainYearMonth.toString,
        "2024-03",
      )
    }
    ()
  })
})

describe("Stdlib_Temporal_ZonedDateTime", () => {
  test("addFields", () => {
    module Test = {
      let beforeDst = Temporal.ZonedDateTime.fromStringOrThrow(
        "2024-03-09T12:00:00-05:00[America/New_York]",
      )

      assertEqual(
        beforeDst->Temporal.ZonedDateTime.addFields({days: 1.})->Temporal.ZonedDateTime.toString,
        "2024-03-10T12:00:00-04:00[America/New_York]",
      )

      assertEqual(
        beforeDst->Temporal.ZonedDateTime.addFields({hours: 24.})->Temporal.ZonedDateTime.toString,
        "2024-03-10T13:00:00-04:00[America/New_York]",
      )
    }
    ()
  })
  test("compare", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.compare(
          Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:00:00+09:00[Asia/Seoul]"),
          Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T00:00:00+00:00[UTC]"),
        ),
        Ordering.equal,
      )
    }
    ()
  })
  test("fromEpochNanoseconds", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromEpochNanoseconds(
          0n,
          ~timeZone="UTC",
        )->Temporal.ZonedDateTime.toString,
        "1970-01-01T00:00:00+00:00[UTC]",
      )
    }
    ()
  })
  test("fromFields", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromFields({
          timeZone: "Asia/Seoul",
          year: 2024,
          month: 2,
          day: 29,
          hour: 9,
        })->Temporal.ZonedDateTime.toString,
        "2024-02-29T09:00:00+09:00[Asia/Seoul]",
      )
    }
    ()
  })
  test("fromString", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromString("2024-02-29T09:30:00+09:00[Asia/Seoul]")->Option.map(
          Temporal.ZonedDateTime.timeZoneId,
        ),
        Some("Asia/Seoul"),
      )

      assertEqual(Temporal.ZonedDateTime.fromString("2024-02-29T09:30:00+09:00"), None)
    }
    ()
  })
  test("fromStringOrThrow", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow(
          "2024-02-29T09:30:00+09:00[Asia/Seoul]",
        )->Temporal.ZonedDateTime.timeZoneId,
        "Asia/Seoul",
      )
    }
    ()
  })
  test("getTimeZoneTransition", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-01-01T00:00:00-05:00[America/New_York]")
        ->Temporal.ZonedDateTime.getTimeZoneTransition(#next)
        ->Option.map(transition => transition->Temporal.ZonedDateTime.toString),
        Some("2024-03-10T03:00:00-04:00[America/New_York]"),
      )

      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-01-01T00:00:00+00:00[UTC]")
        ->Temporal.ZonedDateTime.getTimeZoneTransition(#next)
        ->Option.isNone,
        true,
      )
    }
    ()
  })
  test("hour", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T00:30:00+00:00[UTC]")
        ->Temporal.ZonedDateTime.withTimeZone("Asia/Seoul")
        ->Temporal.ZonedDateTime.hour,
        9,
      )
    }
    ()
  })
  test("hoursInDay", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow(
          "2024-03-10T12:00:00-04:00[America/New_York]",
        )->Temporal.ZonedDateTime.hoursInDay,
        23.,
      )
    }
    ()
  })
  test("offset", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow(
          "2024-02-29T09:30:00+09:00[Asia/Seoul]",
        )->Temporal.ZonedDateTime.offset,
        "+09:00",
      )
    }
    ()
  })
  test("round", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:30:00+09:00[Asia/Seoul]")
        ->Temporal.ZonedDateTime.round({smallestUnit: #hour})
        ->Temporal.ZonedDateTime.toString,
        "2024-02-29T10:00:00+09:00[Asia/Seoul]",
      )
    }
    ()
  })
  test("startOfDay", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:30:00+09:00[Asia/Seoul]")
        ->Temporal.ZonedDateTime.startOfDay
        ->Temporal.ZonedDateTime.toString,
        "2024-02-29T00:00:00+09:00[Asia/Seoul]",
      )
    }
    ()
  })
  test("toInstant", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:30:00+09:00[Asia/Seoul]")
        ->Temporal.ZonedDateTime.toInstant
        ->Temporal.Instant.toString,
        "2024-02-29T00:30:00Z",
      )
    }
    ()
  })
  test("toPlainDateTime", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:30:00+09:00[Asia/Seoul]")
        ->Temporal.ZonedDateTime.toPlainDateTime
        ->Temporal.PlainDateTime.toString,
        "2024-02-29T09:30:00",
      )
    }
    ()
  })
  test("toString", () => {
    module Test = {
      let dateTime = Temporal.ZonedDateTime.fromStringOrThrow(
        "2024-02-29T09:30:00+09:00[Asia/Seoul]",
      )

      assertEqual(
        dateTime->Temporal.ZonedDateTime.toString(~options={smallestUnit: #minute}),
        "2024-02-29T09:30+09:00[Asia/Seoul]",
      )

      assertEqual(
        dateTime->Temporal.ZonedDateTime.toString(~options={offset: #never, timeZoneName: #never}),
        "2024-02-29T09:30:00",
      )
    }
    ()
  })
  test("until", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:00:00+09:00[Asia/Seoul]")
        ->Temporal.ZonedDateTime.until(
          Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T10:30:00+09:00[Asia/Seoul]"),
        )
        ->Temporal.Duration.toString,
        "PT1H30M",
      )
    }
    ()
  })
  test("with", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:30:00+09:00[Asia/Seoul]")
        ->Temporal.ZonedDateTime.with({hour: 12})
        ->Temporal.ZonedDateTime.toString,
        "2024-02-29T12:30:00+09:00[Asia/Seoul]",
      )
    }
    ()
  })
  test("withTimeZone", () => {
    module Test = {
      assertEqual(
        Temporal.ZonedDateTime.fromStringOrThrow("2024-02-29T09:30:00+09:00[Asia/Seoul]")
        ->Temporal.ZonedDateTime.withTimeZone("UTC")
        ->Temporal.ZonedDateTime.toString,
        "2024-02-29T00:30:00+00:00[UTC]",
      )
    }
    ()
  })
})

describe("Stdlib_TypedArray.Impl", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_TypedArray", () => {
  test("byteLength", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2]) :> TypedArray.t<int>)
      assertEqual(TypedArray.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = (Int32Array.fromArray([10, 20, 30]) :> TypedArray.t<int>)
      let _ = TypedArray.copyAllWithin(view, ~target=1)
      assertEqual(TypedArray.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3, 4]) :> TypedArray.t<int>)
      let _ = TypedArray.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(TypedArray.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3, 4]) :> TypedArray.t<int>)
      let _ = TypedArray.fill(view, 0, ~start=1, ~end=3)
      assertEqual(TypedArray.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3]) :> TypedArray.t<int>)
      let _ = TypedArray.fillAll(view, 9)
      assertEqual(TypedArray.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3]) :> TypedArray.t<int>)
      assertEqual(TypedArray.get(view, 0), Some(1))
      assertEqual(TypedArray.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3]) :> TypedArray.t<int>)
      assertEqual(TypedArray.includes(view, 2), true)
      assertEqual(TypedArray.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3]) :> TypedArray.t<int>)
      assertEqual(TypedArray.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3]) :> TypedArray.t<int>)
      assertEqual(TypedArray.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2]) :> TypedArray.t<int>)
      TypedArray.set(view, 1, 5)
      assertEqual(TypedArray.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = (Int32Array.fromArray([0, 0]) :> TypedArray.t<int>)
      TypedArray.setArray(view, [1, 2])
      assertEqual(TypedArray.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = (Int32Array.fromArray([0, 0, 0]) :> TypedArray.t<int>)
      TypedArray.setArrayFrom(view, [5, 6], 1)
      assertEqual(TypedArray.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3]) :> TypedArray.t<int>)
      let reversed = TypedArray.toReversed(view)
      assertEqual(TypedArray.toString(reversed), "3,2,1")
      assertEqual(TypedArray.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = (Int32Array.fromArray([3, 1, 2]) :> TypedArray.t<int>)
      let sorted = TypedArray.toSorted(view, Int.compare)
      assertEqual(TypedArray.toString(sorted), "1,2,3")
      assertEqual(TypedArray.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual((Int32Array.fromArray([1, 2]) :> TypedArray.t<int>)->TypedArray.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = (Int32Array.fromArray([1, 2, 3]) :> TypedArray.t<int>)
      let updated = TypedArray.with(view, 1, 10)
      assertEqual(TypedArray.toString(updated), "1,10,3")
      assertEqual(TypedArray.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Uint16Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Uint32Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Uint8Array", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_Uint8ClampedArray", () => {
  test("byteLength", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      assertEqual(Int32Array.byteLength(view), 8)
    }
    ()
  })
  test("copyAllWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([10, 20, 30])
      let _ = Int32Array.copyAllWithin(view, ~target=1)
      assertEqual(Int32Array.toString(view), "10,10,20")
    }
    ()
  })
  test("copyWithin", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.copyWithin(view, ~target=1, ~start=2, ~end=4)
      assertEqual(Int32Array.toString(view), "1,3,4,4")
    }
    ()
  })
  test("fill", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3, 4])
      let _ = Int32Array.fill(view, 0, ~start=1, ~end=3)
      assertEqual(Int32Array.toString(view), "1,0,0,4")
    }
    ()
  })
  test("fillAll", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let _ = Int32Array.fillAll(view, 9)
      assertEqual(Int32Array.toString(view), "9,9,9")
    }
    ()
  })
  test("get", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.get(view, 0), Some(1))
      assertEqual(Int32Array.get(view, 10), None)
    }
    ()
  })
  test("includes", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.includes(view, 2), true)
      assertEqual(Int32Array.includes(view, 10), false)
    }
    ()
  })
  test("joinWith", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.joinWith(view, "-"), "1-2-3")
    }
    ()
  })
  test("length", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      assertEqual(Int32Array.length(view), 3)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2])
      Int32Array.set(view, 1, 5)
      assertEqual(Int32Array.get(view, 1), Some(5))
    }
    ()
  })
  test("setArray", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0])
      Int32Array.setArray(view, [1, 2])
      assertEqual(Int32Array.toString(view), "1,2")
    }
    ()
  })
  test("setArrayFrom", () => {
    module Test = {
      let view = Int32Array.fromArray([0, 0, 0])
      Int32Array.setArrayFrom(view, [5, 6], 1)
      assertEqual(Int32Array.toString(view), "0,5,6")
    }
    ()
  })
  test("toReversed", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let reversed = Int32Array.toReversed(view)
      assertEqual(Int32Array.toString(reversed), "3,2,1")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
  test("toSorted", () => {
    module Test = {
      let view = Int32Array.fromArray([3, 1, 2])
      let sorted = Int32Array.toSorted(view, Int.compare)
      assertEqual(Int32Array.toString(sorted), "1,2,3")
      assertEqual(Int32Array.toString(view), "3,1,2")
    }
    ()
  })
  test("toString", () => {
    module Test = {
      assertEqual(Int32Array.fromArray([1, 2])->Int32Array.toString, "1,2")
    }
    ()
  })
  test("with", () => {
    module Test = {
      let view = Int32Array.fromArray([1, 2, 3])
      let updated = Int32Array.with(view, 1, 10)
      assertEqual(Int32Array.toString(updated), "1,10,3")
      assertEqual(Int32Array.toString(view), "1,2,3")
    }
    ()
  })
})

describe("Stdlib_WeakMap", () => {
  test("delete", () => {
    module Test = {
      let cache = Stdlib_WeakMap.make()
      let key = Stdlib_Object.make()
      assertEqual(Stdlib_WeakMap.delete(cache, key), false)
      let _ = Stdlib_WeakMap.set(cache, key, 1)
      assertEqual(Stdlib_WeakMap.delete(cache, key), true)
    }
    ()
  })
  test("get", () => {
    module Test = {
      let cache = Stdlib_WeakMap.make()
      let key = Stdlib_Object.make()
      assertEqual(Stdlib_WeakMap.get(cache, key), None)
      let _ = Stdlib_WeakMap.set(cache, key, "user")
      assertEqual(Stdlib_WeakMap.get(cache, key), Some("user"))
    }
    ()
  })
  test("has", () => {
    module Test = {
      let cache = Stdlib_WeakMap.make()
      let key = Stdlib_Object.make()
      assertEqual(Stdlib_WeakMap.has(cache, key), false)
      let _ = Stdlib_WeakMap.set(cache, key, ())
      assertEqual(Stdlib_WeakMap.has(cache, key), true)
    }
    ()
  })
  test("make", () => {
    module Test = {
      let cache = Stdlib_WeakMap.make()
      assertEqual(Stdlib_WeakMap.get(cache, Stdlib_Object.make()), None)
    }
    ()
  })
  test("set", () => {
    module Test = {
      let cache = Stdlib_WeakMap.make()
      let key = Stdlib_Object.make()
      let _ = Stdlib_WeakMap.set(cache, key, 42)
      assertEqual(Stdlib_WeakMap.get(cache, key), Some(42))
    }
    ()
  })
})

describe("Stdlib_WeakSet", () => {
  test("add", () => {
    module Test = {
      let set = WeakSet.make()
      let node = Object.make()
      WeakSet.add(set, node)
      assertEqual(WeakSet.has(set, node), true)
    }
    ()
  })
  test("delete", () => {
    module Test = {
      let set = WeakSet.make()
      let node = Object.make()
      let _ = WeakSet.add(set, node)
      assertEqual(WeakSet.delete(set, node), true)
      assertEqual(WeakSet.delete(set, node), false)
    }
    ()
  })
  test("has", () => {
    module Test = {
      let set = WeakSet.make()
      let node = Object.make()
      assertEqual(WeakSet.has(set, node), false)
      let _ = WeakSet.add(set, node)
      assertEqual(WeakSet.has(set, node), true)
    }
    ()
  })
  test("make", () => {
    module Test = {
      let visited = WeakSet.make()
      assertEqual(WeakSet.has(visited, Object.make()), false)
    }
    ()
  })
})
