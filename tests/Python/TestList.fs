module Fable.Tests.List

open Util.Testing
open Fable.Tests.Util

type List(x: int) =
    member val Value = x

type ExceptFoo = { Bar:string }

let tryListChoose xss =
    let f xss = xss |> List.choose (function Some a -> Some a | _ -> None)
    xss |> f |> List.collect (fun xs -> [ for s in xs do yield s ])
let rec sumFirstList (zs: float list) (n: int): float =
    match n with
    | 0 -> 0.
    | 1 -> zs.Head
    | _ -> zs.Head + sumFirstList zs.Tail (n-1)

type Point =
    { x: int; y: int }
    static member Zero = { x=0; y=0 }
    static member Neg(p: Point) = { x = -p.x; y = -p.y }
    static member (+) (p1, p2) = { x= p1.x + p2.x; y = p1.y + p2.y }

type MyNumber =
    | MyNumber of int
    static member Zero = MyNumber 0
    static member (+) (MyNumber x, MyNumber y) =
        MyNumber(x + y)
    static member DivideByInt (MyNumber x, i: int) =
        MyNumber(x / i)

type MyNumberWrapper =
    { MyNumber: MyNumber }

module List =
    let filteri f (xs: 'T list) =
        let mutable i = -1
        List.filter (fun x -> i <- i + 1; f i x) xs

[<Fact>]
let ``test Some [] works`` () =
    let xs: int list option = Some []
    let ys: int list option = None
    Option.isSome xs |> equal true
    Option.isNone ys |> equal true

[<Fact>]
let ``test List equality works`` () =
    let xs = [1;2;3]
    let ys = [1;2;3]
    let zs = [1;4;3]
    xs = ys |> equal true
    xs = zs |> equal false

[<Fact>]
let ``test List comparison works`` () =
    let xs = [1;2;3]
    let ys = [1;2;3]
    let zs = [1;4;3]
    xs < ys |> equal false
    xs < zs |> equal true

[<Fact>]
let ``test Pattern matching with lists works`` () =
    match [] with [] -> true | _ -> false
    |> equal true
    match [1] with [] -> 0 | [x] -> 1 | x::xs -> 2
    |> equal 1
    match [1;2;3] with [] -> 0 | _::x::xs -> x | _ -> 3
    |> equal 2
    match [1.;2.;3.;4.] with [] -> 0 | [x] -> 1 | x::xs -> xs.Length
    |> equal 3
    match ["a";"b"] with [] -> 0 | ["a";"b"] -> 1 | _ -> 2
    |> equal 1

[<Fact>]
let ``test List.empty works`` () =
    let xs = List.empty<int>
    List.length xs
    |> equal 0

[<Fact>]
let ``test List.length works`` () =
    let xs = [1.; 2.; 3.; 4.]
    equal 4 xs.Length
    equal 0 [].Length


[<Fact>]
let ``test xs.IsEmpty works`` () =
    let xs = [1; 2; 3; 4]
    let ys = []
    equal false xs.IsEmpty
    equal false [1; 2; 3; 4].IsEmpty
    equal true ys.IsEmpty
    equal true [].IsEmpty

[<Fact>]
let ``test List.Equals works`` () =
    let xs = [1;2;3]
    xs.Equals(xs) |> equal true

[<Fact>]
let ``test xs.Head works`` () =
    let xs = [1; 2; 3; 4]
    equal 1 xs.Head

[<Fact>]
let ``test xs.Tail works`` () =
    let xs = [1; 2; 3; 4]
    equal 2 xs.Tail.Head

[<Fact>]
let ``test xs.Item works`` () =
    let xs = [1; 2; 3; 4]
    equal 4 xs.[3]

[<Fact>]
let ``test List cons works`` () =
    let xs = [1; 2; 3; 4]
    let ys = 3 :: xs
    let zs = List.Cons(4, xs)
    ys.Head + xs.Head
    |> equal zs.Head

[<Fact>]
let ``test List.cons works II`` () =
    let li = [1;2;3;4;5]
    let li2 = li.Tail
    let li3 = [8;9;11] @ li2
    let li3b = [20;16] @ li3.Tail
    let li4 = 14 :: li3b
    li4.[1] |> equal 20
    li4.[3] |> equal 9
    List.length li4 |> equal 9
    List.sum li4 |> equal 84

[<Fact>]
let ``test List.empty works II`` () =
    let xs = 1 :: List.Empty
    let ys = 1 :: List.empty
    xs.Length + ys.Length |> equal 2

[<Fact>]
let ``test List.append works`` () =
    let xs = [1; 2; 3; 4]
    let ys = [0]
    let zs = List.append ys xs
    zs.Head + zs.Tail.Head
    |> equal 1

[<Fact>]
let ``test List.append works II`` () =
    let li = [1;2;3;4;5]
    let li2 = li.Tail
    let li3 = [8;9;11] @ li2
    let li3b = [20;16] @ li3.Tail
    let li4 = li3b @ li2
    li4.[1] |> equal 16
    li4.[9] |> equal 3
    List.length li4 |> equal 12
    List.sum li4 |> equal 84

[<Fact>]
let ``test List.append works with empty list`` () =
    let li = [{| value = 2|}; {| value = 4|};]
    let li = li @ []
    let li = [] @ li
    li
    |> Seq.map (fun x -> 20 / x.value)
    |> Seq.sum
    |> equal 15

[<Fact>]
let ``test List.choose works`` () =
    let xs = [1; 2; 3; 4]
    let result = xs |> List.choose (fun x ->
        if x > 2 then Some x
        else None)
    result.Head + result.Tail.Head
    |> equal 7

[<Fact>]
let ``test List.exactlyOne works`` () =
    let xs = [1.;]
    xs |> List.exactlyOne
    |> equal 1.

    let xs2 = [1.;2.]
    (try List.exactlyOne xs2 |> ignore; false with | _ -> true) |> equal true

    let xs3 = []
    (try List.exactlyOne xs3 |> ignore; false with | _ -> true) |> equal true

[<Fact>]
let ``test List.tryExactlyOne works`` () =
    [1.] |> List.tryExactlyOne |> equal (Some 1.)
    [1.;2.] |> List.tryExactlyOne |> equal None
    [] |> List.tryExactlyOne |> equal None

[<Fact>]
let ``test List.exists works`` () =
    let xs = [1; 2; 3; 4]
    xs |> List.exists (fun x -> x = 2)
    |> equal true

[<Fact>]
let ``test List.exists2 works`` () =
    let xs = [1; 2; 3; 4]
    let ys = [1; 2; 3; 4]
    List.exists2 (fun x y -> x * y = 16) xs ys
    |> equal true

[<Fact>]
let ``test List.filter works`` () =
    let xs = [1; 2; 3; 4]
    let ys = xs |> List.filter (fun x -> x > 5)
    equal ys.IsEmpty true

[<Fact>]
let ``test List.filter doesn't work backwards`` () =
    let li = [1; 2; 3; 4; 5]
    li |> List.filteri (fun i _ -> i <> 1) |> equal [1; 3; 4; 5]

[<Fact>]
let ``test List.find works`` () =
    [1; 2; 3; 4]
    |> List.find ((=) 2)
    |> equal 2

[<Fact>]
let ``test List.findIndex works`` () =
    [1; 2; 3; 4]
    |> List.findIndex ((=) 2)
    |> equal 1

[<Fact>]
let ``test List.fold works`` () =
    [1; 2; 3; 4]
    |> List.fold (+) 0
    |> equal 10

[<Fact>]
let ``test List.fold2 works`` () =
    let xs = [1; 2; 3; 4]
    let ys = [1; 2; 3; 4]
    List.fold2 (fun x y z -> x + y + z) 0 xs ys
    |> equal 20

[<Fact>]
let ``test List.foldBack works`` () =
    [1; 2; 3; 4]
    |> List.foldBack (fun x acc -> acc - x) <| 100
    |> equal 90

[<Fact>]
let ``test List.foldBack with composition works`` () =
    [1; 2; 3; 4]
    |> List.foldBack (fun x acc -> acc >> (+) x) <| id <| 2
    |> equal 12

// [<Fact>]
let ``test List.forall works`` () =
    [1; 2; 3; 4]
    |> List.forall (fun x -> x < 5)
    |> equal true

[<Fact>]
let ``test List.forall2 works`` () =
    ([1; 2; 3; 4], [1; 2; 3; 4])
    ||> List.forall2 (=)
    |> equal true

[<Fact>]
let ``test List.head works`` () =
    [1; 2; 3; 4]
    |> List.head
    |> equal 1

[<Fact>]
let ``test List.init works`` () =
    let xs = List.init 4 float
    xs.Head + xs.Tail.Head
    |> equal 1.

[<Fact>]
let ``test List.isEmpty works`` () =
    List.isEmpty [1] |> equal false
    List.isEmpty [] |> equal true

[<Fact>]
let ``test List.iter works`` () =
    let xs = [1; 2; 3; 4]
    let mutable total = 0
    xs |> List.iter (fun x ->
    total <- total + x)
    equal 10 total

[<Fact>]
let ``test List.iter2 works`` () =
    let xs = [1; 2; 3; 4]
    let ys = [2; 4; 6; 8]
    let total = ref 0
    List.iter2 (fun x y ->
    total.Value <- total.Value + (y - x)
    ) xs ys
    equal 10 total.Value

[<Fact>]
let ``test List.iteri works`` () =
    let mutable total = 0
    [1; 2; 3; 4]
    |> List.iteri (fun i x ->
        total <- total + (i * x))
    equal 20 total

[<Fact>]
let ``test List.iteri2 works`` () =
    let mutable total = 0
    let xs = [1; 2; 3; 4]
    let ys = [2; 4; 6; 8]
    List.iteri2 (fun i x y ->
    total <- total + i * (y - x)
    ) xs ys
    equal 20 total

[<Fact>]
let ``test List.length works II`` () =
    let xs = [1; 2; 3; 4]
    List.length xs
    |> equal 4


[<Fact>]
let ``test List.item works`` () =
    [1; 2] |> List.item 1 |> equal 2

[<Fact>]
let``test "List.map works`` () =
    let xs = [1;2;3]
    let ys = xs |> List.map ((*) 2)
    equal 4 ys.Tail.Head

[<Fact>]
let ``test List.mapi works`` () =
    let xs = [1]
    let ys = xs |> List.mapi (fun i x -> i * x)
    equal 0 ys.Head

[<Fact>]
let ``test List.map2 works`` () =
    let xs = [1;2]
    let ys = [2;3]
    let zs = List.map2 (fun x y -> x - y) xs ys
    equal -1 zs.Head

[<Fact>]
let ``test List.ofArray works`` () =
    let xs = [|1; 2|]
    let ys = List.ofArray xs
    ys.Head |> equal 1

    let xs1 = [|1.; 2.; 3.; 4.|]
    let ys1 = List.ofArray xs1
    sumFirstList ys1 3 |> equal 6.

[<Fact>]
let ``test List.ofSeq works`` () =
    // let xs = [|1; 2|] :> _ seq
    let ys = List.ofSeq <| seq { yield 1; yield 2 }
    ys.Head |> equal 1
    ys.Length |> equal 2

[<Fact>]
let ``test List.pick works`` () =
    let xs = [1; 2]
    xs |> List.pick (fun x ->
        match x with
        | 2 -> Some x
        | _ -> None)
    |> equal 2

[<Fact>]
let ``test List.reduce works`` () =
    let xs = [1; 2]
    xs |> List.reduce (+)
    |> equal 3

[<Fact>]
let ``test List.reduceBack works`` () =
    let xs = [1; 2]
    xs |> List.reduceBack (+)
    |> equal 3

[<Fact>]
let ``test List.replicate works`` () =
    List.replicate 3 3
    |> List.sum |> equal 9

[<Fact>]
let ``test List.rev works`` () =
    let xs = [1; 2; 3]
    let ys = xs |> List.rev
    equal 3 ys.Head

[<Fact>]
let ``test List.scan works`` () =
    let xs = [1; 2; 3; 4]
    let ys = (0, xs) ||> List.scan (fun acc x -> acc - x)
    ys.[3] + ys.[4]
    |> equal -16

[<Fact>]
let ``test List.scanBack works`` () =
    let xs = [1; 2; 3]
    let ys = List.scanBack (fun x acc -> acc - x) xs 0
    ys.Head + ys.Tail.Head
    |> equal -11

[<Fact>]
let ``test List.sort works`` () =
    let xs = [3; 4; 1; -3; 2; 10]
    let ys = ["a"; "c"; "B"; "d"]
    xs |> List.sort |> List.take 3 |> List.sum |> equal 0
    ys |> List.sort |> List.item 1 |> equal "a"

[<Fact>]
let ``test List.sort with tuples works`` () =
    let xs = [3; 1; 1; -3]
    let ys = ["a"; "c"; "B"; "d"]
    (xs, ys) ||> List.zip |> List.sort |> List.item 1 |> equal (1, "B")

[<Fact>]
let ``test List.sortBy works`` () =
    let xs = [3; 1; 4; 2]
    let ys = xs |> List.sortBy (fun x -> -x)
    ys.Head + ys.Tail.Head
    |> equal 7

[<Fact>]
let ``test List.sortBy projects each element once, in order`` () =
    let projected = ResizeArray()
    [3; 1; 2] |> List.sortBy (fun x -> projected.Add x; -x) |> equal [3; 2; 1]
    List.ofSeq projected |> equal [3; 1; 2]
    [4] |> List.sortBy (fun x -> projected.Add x; x) |> equal [4]
    projected.Count |> equal 3

[<Fact>]
let ``test List.sortWith works`` () =
    let xs = [3; 4; 1; 2]
    let ys = xs |> List.sortWith (fun x y -> int(x - y))
    ys.Head + ys.Tail.Head
    |> equal 3

[<Fact>]
let ``test List.sortDescending works`` () =
    let xs = [3; 4; 1; -3; 2; 10]
    xs |> List.sortDescending |> List.take 3 |> List.sum |> equal 17
    let ys = ["a"; "c"; "B"; "d"]
    ys |> List.sortDescending |> List.item 1 |> equal "c"

[<Fact>]
let ``test List.sortByDescending works`` () =
    let xs = [3; 1; 4; 2]
    let ys = xs |> List.sortByDescending (fun x -> -x)
    ys.Head + ys.Tail.Head
    |> equal 3

[<Fact>]
let ``test List.max works`` () =
    let xs = [1; 2]
    xs |> List.max
    |> equal 2

[<Fact>]
let ``test List.maxBy works`` () =
    let xs = [1; 2]
    xs |> List.maxBy (fun x -> -x)
    |> equal 1

[<Fact>]
let ``test List.min works`` () =
    let xs = [1; 2]
    xs |> List.min
    |> equal 1

[<Fact>]
let ``test List.minBy works`` () =
    let xs = [1; 2]
    xs |> List.minBy (fun x -> -x)
    |> equal 2

[<Fact>]
let ``test List.minBy and List.maxBy keep the first of tied elements`` () =
    let xs = [ "a", 1; "b", 0; "c", 0; "d", 1 ]
    xs |> List.minBy snd |> equal ("b", 0)
    xs |> List.maxBy snd |> equal ("a", 1)
    xs |> List.minBy (fun _ -> 0) |> equal ("a", 1)

[<Fact>]
let ``test List.minBy and List.maxBy call the projection once per element`` () =
    let mutable calls = 0
    let f x = calls <- calls + 1; x
    [ 5; 3; 8; 1; 9 ] |> List.minBy f |> equal 1
    [ 5; 3; 8; 1; 9 ] |> List.maxBy f |> equal 9
    calls |> equal 10

[<Fact>]
let ``test List.min and List.max keep the first of equal elements`` () =
    1. / List.min [ -0.; 0. ] |> equal System.Double.NegativeInfinity
    1. / List.max [ 0.; -0. ] |> equal System.Double.PositiveInfinity

[<Fact>]
let ``test List.sum works`` () =
    [1; 2] |> List.sum
    |> equal 3

[<Fact>]
let ``test List.sumBy works`` () =
    [1; 2] |> List.sumBy (fun x -> x*2)
    |> equal 6

[<Fact>]
let ``test List.sum with non numeric types works`` () =
  let p1 = {x=1; y=10}
  let p2 = {x=2; y=20}
  [p1; p2] |> List.sum |> (=) {x=3;y=30} |> equal true

[<Fact>]
let ``test List.sumBy with non numeric types works`` () =
  let p1 = {x=1; y=10}
  let p2 = {x=2; y=20}
  [p1; p2] |> List.sumBy Point.Neg |> (=) {x = -3; y = -30} |> equal true

[<Fact>]
let ``test List.sumBy with numeric projection works`` () =
  let p1 = {x=1; y=10}
  let p2 = {x=2; y=20}
  [p1; p2] |> List.sumBy (fun p -> p.y) |> equal 30

[<Fact>]
let ``test List.sum with non numeric types works II`` () =
    [MyNumber 1; MyNumber 2; MyNumber 3] |> List.sum |> equal (MyNumber 6)

[<Fact>]
let ``test List.sumBy with non numeric types works II`` () =
    [{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }]
    |> List.sumBy (fun x -> x.MyNumber) |> equal (MyNumber 12)

[<Fact>]
let ``test List.skip works`` () =
    let xs = [1.; 2.; 3.; 4.; 5.]
    let ys = xs |> List.skip 1
    ys |> List.head
    |> equal 2.

[<Fact>]
let ``test List.skipWhile works`` () =
    let xs = [1.; 2.; 3.; 4.; 5.]
    xs |> List.skipWhile (fun i -> i <= 3.)
    |> List.head
    |> equal 4.

[<Fact>]
let ``test List.take works`` () =
    let xs = [1.; 2.; 3.; 4.; 5.]
    xs |> List.take 2
    |> List.last
    |> equal 2.
    // List.take should throw an exception if there're not enough elements
    try xs |> List.take 20 |> List.length with _ -> -1
    |> equal -1

[<Fact>]
let ``test List.takeWhile works`` () =
    let xs = [1.; 2.; 3.; 4.; 5.]
    xs |> List.takeWhile (fun i -> i < 3.)
    |> List.last
    |> equal 2.

[<Fact>]
let ``test List.tail works`` () =
    let xs = [1; 2]
    let ys = xs |> List.tail
    equal 1 ys.Length

[<Fact>]
let ``test List.toArray works`` () =
    let ys = List.toArray [1; 2]
    ys.[0] + ys.[1] |> equal 3
    let xs = [1; 1]
    let ys2 = List.toArray (2::xs)
    ys2.[0] + ys2.[1] + ys2.[2] |> equal 4

[<Fact>]
let ``test List.toSeq works`` () =
    [1; 2]
    |> List.toSeq
    |> Seq.tail |> Seq.head
    |> equal 2

[<Fact>]
let ``test List.tryPick works`` () =
    [1; 2]
    |> List.tryPick (function
        | 2 -> Some 2
        | _ -> None)
    |> function
    | Some x -> x
    | None -> 0
    |> equal 2

[<Fact>]
let ``test List.tryFind works`` () =
    [1; 2]
    |> List.tryFind ((=) 5)
    |> equal None

[<Fact>]
let ``test List.tryFindIndex works`` () =
    let xs = [1; 2]
    let ys = xs |> List.tryFindIndex ((=) 2)
    ys.Value |> equal 1
    xs |> List.tryFindIndex ((=) 5) |> equal None

[<Fact>]
let ``test List.unzip works`` () =
    let xs = [1, 2]
    let ys, zs = xs |> List.unzip
    ys.Head + zs.Head
    |> equal 3

[<Fact>]
let ``test List.unzip3 works`` () =
    let xs = [(1, 2, 3); (4, 5, 6)]
    let ys, zs, ks = xs |> List.unzip3
    ys.[1] + zs.[1] + ks.[1]
    |> equal 15

[<Fact>]
let ``test List.zip works`` () =
    let xs = [1; 2; 3]
    let ys = [4; 5; 6]
    let zs = List.zip xs ys
    let x, y = zs.Tail.Head
    equal 2 x
    equal 5 y

[<Fact>]
let ``test List snail to append works`` () =
    let xs = [1; 2; 3; 4]
    let ys = [0]
    let zs = ys @ xs
    zs.Head + zs.Tail.Head
    |> equal 1

[<Fact>]
let ``test List slice works`` () =
    let xs = [1; 2; 3; 4]
    xs.[..2] |> List.sum |> equal 6
    xs.[2..] |> List.sum |> equal 7
    xs.[1..2] |> List.sum |> equal 5
    xs.[0..-1] |> List.sum |> equal 0
    xs.[-1..-1] |> List.sum |> equal 0
    xs.[-1..2] |> List.sum |> equal 6
    xs.[0..5] |> List.sum |> equal 10

[<Fact>]
let ``test List.truncate works`` () =
    [1..3] = (List.truncate 3 [1..5]) |> equal true
    [1..5] = (List.truncate 10 [1..5]) |> equal true
    [] = (List.truncate 0 [1..5]) |> equal true
    ["str1";"str2"] = (List.truncate 2 ["str1";"str2";"str3"]) |> equal true
    [] = (List.truncate 0 []) |> equal true
    [] = (List.truncate 1 []) |> equal true

[<Fact>]
let ``test List.choose works with generic arguments`` () =
    let res = tryListChoose [ Some [ "a" ] ]
    equal ["a"] res

[<Fact>]
let ``test List.collect works`` () =
    let xs = [[1]; [2]; [3]; [4]]
    let ys = xs |> List.collect id
    ys.Head + ys.Tail.Head
    |> equal 3

    let list1 = [10.; 20.; 30.]
    let collectList = List.collect (fun x -> [for i in 1.0..3.0 -> x * i]) list1
    sumFirstList collectList 9 |> equal 360.

    let xs = [[1.; 2.]; [3.]; [4.; 5.; 6.;]; [7.]]
    let ys = xs |> List.collect id
    sumFirstList ys 5
    |> equal 15.

[<Fact>]
let ``test List.concat works`` () =
    let xs = [[1]; [2]; [3]; [4]]
    let ys = xs |> List.concat
    ys.Head  + ys.Tail.Head
    |> equal 3

    let xs1 = [[1.; 2.; 3.]; [4.; 5.; 6.]; [7.; 8.; 9.]]
    let ys1 = xs1 |> List.concat
    sumFirstList ys1 7
    |> equal 28.

[<Fact>]
let ``test List.contains works`` () =
    let xs = [1; 2; 3; 4]
    xs |> List.contains 2 |> equal true
    xs |> List.contains 0 |> equal false

[<Fact>]
let ``test List.contains lambda doesn't clash`` () =
    let modifyList current x =
        let contains = current |> List.contains x
        match contains with
            | true -> current |> (List.filter (fun a -> a <> x))
            | false -> x::current
    let l = [1;2;3;4]
    (modifyList l 1) |> List.contains 1 |> equal false
    (modifyList l 5) |> List.contains 5 |> equal true

[<Fact>]
let ``test List.average works`` () =
    List.average [1.; 2.; 3.; 4.]
    |> equal 2.5

[<Fact>]
let ``test List.averageBy works`` () =
    [1.; 2.; 3.; 4.]
    |> List.averageBy (fun x -> x * 2.)
    |> equal 5.

[<Fact>]
let ``test List.average works with custom types`` () =
        [MyNumber 1; MyNumber 2; MyNumber 3] |> List.average |> equal (MyNumber 2)

[<Fact>]
let ``test List.averageBy works with custom types`` () =
    [{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }]
    |> List.averageBy (fun x -> x.MyNumber) |> equal (MyNumber 4)

[<Fact>]
let ``test List.distinct works`` () =
    let xs = [1; 1; 1; 2; 2; 3; 3]
    let ys = xs |> List.distinct
    ys |> List.length |> equal 3
    ys |> List.sum |> equal 6

[<Fact>]
let ``test List.distinct with tuples works`` () =
    let xs = [(1, 2); (2, 3); (1, 2)]
    let ys = xs |> List.distinct
    ys |> List.length |> equal 2
    ys |> List.sumBy fst |> equal 3

[<Fact>]
let ``test List.distinctBy works`` () =
    let xs = [4; 4; 4; 6; 6; 5; 5]
    let ys = xs |> List.distinctBy (fun x -> x % 2)
    ys |> List.length |> equal 2
    ys |> List.head >= 4 |> equal true

[<Fact>]
let ``test List.distinctBy with tuples works`` () =
    let xs = [4,1; 4,2; 4,3; 6,4; 6,5; 5,6; 5,7]
    let ys = xs |> List.distinctBy (fun (x,_) -> x % 2)
    ys |> List.length |> equal 2
    ys |> List.head |> fst >= 4 |> equal true

[<Fact>]
let ``test List.findBack works`` () =
    let xs = [1.; 2.; 3.; 4.]
    xs |> List.find ((>) 4.) |> equal 1.
    xs |> List.findBack ((>) 4.) |> equal 3.

[<Fact>]
let ``test List.findIndexBack works`` () =
    let xs = [1.; 2.; 3.; 4.]
    xs |> List.findIndex ((>) 4.) |> equal 0
    xs |> List.findIndexBack ((>) 4.) |> equal 2

[<Fact>]
let ``test List.tryFindBack works`` () =
    let xs = [1.; 2.; 3.; 4.]
    xs |> List.tryFind ((>) 4.) |> equal (Some 1.)
    xs |> List.tryFindBack ((>) 4.) |> equal (Some 3.)
    xs |> List.tryFindBack ((=) 5.) |> equal None

[<Fact>]
let ``test List.tryFindIndexBack works`` () =
    let xs = [1.; 2.; 3.; 4.]
    xs |> List.tryFindIndex ((>) 4.) |> equal (Some 0)
    xs |> List.tryFindIndexBack ((>) 4.) |> equal (Some 2)
    xs |> List.tryFindIndexBack ((=) 5.) |> equal None

[<Fact>]
let ``test List.foldBack2 works`` () =
        ([1; 2; 3; 4], [1; 2; 3; 4], 0)
        |||> List.foldBack2 (fun x y acc -> acc - y * x)
        |> equal -30

[<Fact>]
let ``test List.indexed works`` () =
    let xs = ["a"; "b"; "c"] |> List.indexed
    xs.Length |> equal 3
    fst xs.[2] |> equal 2
    snd xs.[2] |> equal "c"

[<Fact>]
let ``test List.map3 works`` () =
        let xs = [1;2;3]
        let ys = [5;4;3]
        let zs = [7;8;9]
        let ks = List.map3 (fun x y z -> z - y - x) xs ys zs
        List.sum ks
        |> equal 6

[<Fact>]
let ``test List.mapi2 works`` () =
        let xs = [7;8;9]
        let ys = [5;4;3]
        let zs = List.mapi2 (fun i x y -> i * (x - y)) xs ys
        List.sum zs |> equal 16

[<Fact>]
let ``test List.mapFold works`` () =
    let xs = [1y; 2y; 3y; 4y]
    let result = xs |> List.mapFold (fun acc x -> (x * 2y, acc + x)) 0y
    fst result |> List.sum |> equal 20y
    snd result |> equal 10y

[<Fact>]
let ``test List.singleton works`` () =
    let xs = List.singleton 42
    xs
    |> equal [42]

[<Fact>]
let ``test List.mapFoldBack works`` () =
    let xs = [1.; 2.; 3.; 4.]
    let result = List.mapFoldBack (fun x acc -> (x * -2., acc - x)) xs 0.
    fst result |> List.sum |> equal -20.
    snd result |> equal -10.

[<Fact>]
let ``test List.mapFoldBack keeps the order of the list`` () =
    List.mapFoldBack (fun x acc -> x, acc) [ 1; 2 ] 0 |> fst |> equal [ 1; 2 ]

// TODO: Runtime uncurry to arity 2
[<Fact>]
let ``test List.mapFold works II`` () =
    let f x y = x,y
    let xs,_ = List.mapFold f "a" ["b"]
    equal "a" xs.Head

[<Fact>]
let ``test List.mapFoldBack works II`` () =
    let f x y = x,y
    let xs,_ = List.mapFoldBack f ["a"] "b"
    equal "a" xs.Head

[<Fact>]
let ``test List.partition works`` () =
        let xs = [1; 2; 3; 4; 5; 6]
        let ys, zs = xs |> List.partition (fun x -> x % 2 = 0)
        List.sum zs |> equal 9
        equal 2 ys.[0]
        equal 5 zs.[2]

[<Fact>]
let ``test List.partitionWith works`` () =
    let split x = if x % 2 = 0 then Choice1Of2 x else Choice2Of2(string x)
    [ 1..5 ] |> List.partitionWith split |> equal ([ 2; 4 ], [ "1"; "3"; "5" ])

[<Fact>]
let ``test List.pairwise works`` () =
    List.pairwise<int> [] |> equal []
    List.pairwise [1] |> equal []
    let xs = [1; 2; 3; 4]
    let xs2 = xs |> List.pairwise
    equal [(1, 2); (2, 3); (3, 4)] xs2
    xs2 |> List.map (fun (x, y) -> sprintf "%i%i" x y)
    |> String.concat ""
    |> equal "122334"

[<Fact>]
let ``test List.permute works`` () =
    let xs = [1; 2; 3; 4; 5; 6]
    let ys = xs |> List.permute (fun i -> i + 1 - 2 * (i % 2))
    equal 4 ys.[2]
    equal 6 ys.[4]

[<Fact>]
let ``test List.chunkBySize works`` () =
    [1..8] |> List.chunkBySize 4 |> equal [ [1..4]; [5..8] ]
    [1..10] |> List.chunkBySize 4 |> equal [ [1..4]; [5..8]; [9..10] ]

[<Fact>]
let ``test List.range works`` () =
    [1..5]
    |> List.reduce (+)
    |> equal 15
    [0..2..9]
    |> List.reduce (+)
    |> equal 20

[<Fact>]
let ``test List.zip3 works`` () =
    let xs = [1; 2; 3]
    let ys = [4; 5; 6]
    let zs = [7; 8; 9]
    let ks = List.zip3 xs ys zs
    let x, y, z = List.last ks
    equal 3 x
    equal 6 y
    equal 9 z

[<Fact>]
let ``test List.tryItem works`` () =
    let xs = [1.; 2.; 3.; 4.]
    List.tryItem 3 xs |> equal (Some 4.)
    List.tryItem 4 xs |> equal None
    List.tryItem -1 xs |> equal None

[<Fact>]
let ``test List.tryHead works`` () =
    let xs = [1.; 2.; 3.; 4.]
    List.tryHead xs |> equal (Some 1.)
    List.tryHead [] |> equal None

[<Fact>]
let ``test List.last works`` () =
    let xs = [1.; 2.; 3.; 4.]
    xs |> List.last
    |> equal 4.

[<Fact>]
let ``test List.tryLast works`` () =
    let xs = [1.; 2.; 3.; 4.]
    List.tryLast xs |> equal (Some 4.)
    List.tryLast [] |> equal None

[<Fact>]
let ``test List.countBy works`` () =
     let xs = [1; 2; 3; 4]
     xs |> List.countBy (fun x -> x % 2)
     |> List.length |> equal 2

[<Fact>]
let ``test List.groupBy returns valid list`` () =
     let xs = [1; 2]
     let worked =
         match List.groupBy (fun _ -> true) xs with
         | [true, [1; 2]] -> true
         | _ -> false
     worked |> equal true

[<Fact>]
let ``test List.groupBy maintains order`` () =
     let xs = [ 0,5; 1,5; 2,5; 3,5; 0,6; 1,6; 2,6; 3,6 ]
     let mapped = xs |> List.take 4 |> List.map (fun (x,y) -> x, [x,y; x,y+1])
     let grouped = xs |> List.groupBy fst
     grouped |> equal mapped

[<Fact>]
let ``test List.unfold works`` () =
    let xs = 0. |> List.unfold (fun n -> if n < 3.0 then Some(n+1., n+1.) else None)
    let sum =
        match xs with
        | n1::n2::n3::[] -> n1 + n2 + n3
        | _ -> 0.0
    sum |> equal 6.0

[<Fact>]
let ``test List.splitAt works`` () =
    let li = [1;2;3;4]
    List.splitAt 0 li |> equal ([], [1;2;3;4])
    List.splitAt 3 li |> equal ([1;2;3], [4])
    List.splitAt 4 li |> equal ([1;2;3;4], [])

[<Fact>]
let ``test List.windowed works`` () = // See #1716
    let nums = [ 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 ]
    List.windowed 3 nums |> equal [[1.0; 1.5; 2.0]; [1.5; 2.0; 1.5]; [2.0; 1.5; 1.0]; [1.5; 1.0; 1.5]]
    List.windowed 5 nums |> equal [[ 1.0; 1.5; 2.0; 1.5; 1.0 ]; [ 1.5; 2.0; 1.5; 1.0; 1.5 ]]
    List.windowed 6 nums |> equal [[ 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 ]]
    List.windowed 7 nums |> List.isEmpty |> equal true

[<Fact>]
let ``test Types with same name as imports work`` () =
    let li = [List 5]
    equal 5 li.Head.Value

[<Fact>]
let ``test List.Item throws exception when index is out of range`` () =
    let xs = [0]
    (try (xs.Item 1) |> ignore; false with | _ -> true) |> equal true

[<Fact>]
let ``test List.except works`` () =
    List.except [2] [1; 3; 2] |> List.last |> equal 3
    List.except [2] [2; 4; 6] |> List.head |> equal 4
    List.except [1] [1; 1; 1; 1] |> List.isEmpty |> equal true
    List.except ['t'; 'e'; 's'; 't'] ['t'; 'e'; 's'; 't'] |> List.isEmpty |> equal true
    List.except ['t'; 'e'; 's'; 't'] ['t'; 't'] |> List.isEmpty |> equal true
    List.except [(1, 2)] [(1, 2)] |> List.isEmpty |> equal true
    List.except [Map.empty |> (fun m -> m.Add(1, 2))] [Map.ofList [(1, 2)]] |> List.isEmpty |> equal true
    List.except [{ Bar= "test" }] [{ Bar = "test" }] |> List.isEmpty |> equal true

[<Fact>]
let ``test List iterators from range do rewind`` () =
    let xs = [1..5] |> List.toSeq
    xs |> Seq.map string |> String.concat "," |> equal "1,2,3,4,5"
    xs |> Seq.map string |> String.concat "," |> equal "1,2,3,4,5"

[<Fact>]
let ``test List comprehensions returning None work`` () =
    let spam : string option list = [for _ in 0..5 -> None]
    List.length spam |> equal 6

[<Fact>]
let ``test Int list tail doesn't get wrapped with `| 0` ``  () = // See #1447
    let revert xs =
        let rec rev acc (ls: int list) =
            match ls with
            | [] -> acc
            | h::t -> rev (h::acc) t
        rev [] xs
    let res = revert [2;3;4]
    equal 3 res.Length
    equal 4 res.Head

[<Fact>]
let ``test List.allPairs works`` () =
    let xs = [1;2;3;4]
    let ys = ['a';'b';'c';'d';'e';'f']
    List.allPairs xs ys
    |> equal
        [(1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); (1, 'e'); (1, 'f'); (2, 'a');
         (2, 'b'); (2, 'c'); (2, 'd'); (2, 'e'); (2, 'f'); (3, 'a'); (3, 'b');
         (3, 'c'); (3, 'd'); (3, 'e'); (3, 'f'); (4, 'a'); (4, 'b'); (4, 'c');
         (4, 'd'); (4, 'e'); (4, 'f')]

[<Fact>]
let ``test Implicit yields work`` () =
    let makeList condition =
        [
            1
            2
            if condition then
                3
        ]
    makeList true |> List.sum |> equal 6
    makeList false |> List.sum |> equal 3

[<Fact>]
let ``test List.splitInto works`` () =
    [1..10] |> List.splitInto 3 |> equal [ [1..4]; [5..7]; [8..10] ]
    [1..11] |> List.splitInto 3 |> equal [ [1..4]; [5..8]; [9..11] ]
    [1..12] |> List.splitInto 3 |> equal [ [1..4]; [5..8]; [9..12] ]
    [1..5] |> List.splitInto 4 |> equal [ [1..2]; [3]; [4]; [5] ]
    [1..4] |> List.splitInto 20 |> equal [ [1]; [2]; [3]; [4] ]

[<Fact>]
let ``test List.transpose works`` () =
    // integer list
    List.transpose (seq [[1..3]; [4..6]])
    |> equal [[1; 4]; [2; 5]; [3; 6]]
    List.transpose [[1..3]]
    |> equal [[1]; [2]; [3]]
    List.transpose [[1]; [2]]
    |> equal [[1..2]]
    // string list
    List.transpose (seq [["a";"b";"c"]; ["d";"e";"f"]])
    |> equal [["a";"d"]; ["b";"e"]; ["c";"f"]]
    // empty list
    List.transpose []
    |> equal []
    // list of empty lists - m x 0 list transposes to 0 x m (i.e. empty)
    List.transpose [[]]
    |> equal []
    List.transpose [[]; []]
    |> equal []
    // jagged lists
    throwsAnyError (fun () -> List.transpose [[1; 2]; [3]])
    throwsAnyError (fun () -> List.transpose [[1]; [2; 3]])
    throwsAnyError (fun () -> List.transpose [[]; [1; 2]; [3; 4]])
    throwsAnyError (fun () -> List.transpose [[1; 2]; []; [3; 4]])
    throwsAnyError (fun () -> List.transpose [[1; 2]; [3; 4]; []])

[<Fact>]
let ``test Array.udpateAt works`` () =
    // integer list
    equal [|0; 2; 3; 4; 5|] (Array.updateAt 0 0 [|1..5|])
    equal [|1; 2; 0; 4; 5|] (Array.updateAt 2 0 [|1..5|])
    equal [|1; 2; 3; 4; 0|] (Array.updateAt 4 0 [|1..5|])

    //string list
    equal [|"0"; "2"; "3"; "4"; "5"|] (Array.updateAt 0 "0" [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "0"; "4"; "5"|] (Array.updateAt 2 "0" [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"; "4"; "0"|] (Array.updateAt 4 "0" [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    throwsAnyError (fun () -> Array.updateAt 0 0 [||] |> ignore)
    throwsAnyError (fun () -> Array.updateAt -1 0 [|1|] |> ignore)
    throwsAnyError (fun () -> Array.updateAt 2 0 [|1|] |> ignore)

[<Fact>]
let ``test Array.insertAt works`` () =
    // integer list
    equal [|0; 1; 2; 3; 4; 5|] (Array.insertAt 0 0 [|1..5|])
    equal [|1; 2; 0; 3; 4; 5|] (Array.insertAt 2 0 [|1..5|])
    equal [|1; 2; 3; 4; 0; 5|] (Array.insertAt 4 0 [|1..5|])

    //string list
    equal [|"0"; "1"; "2"; "3"; "4"; "5"|] (Array.insertAt 0 "0" [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "0"; "3"; "4"; "5"|] (Array.insertAt 2 "0" [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"; "4"; "0"; "5"|] (Array.insertAt 4 "0" [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    equal [|0|] (Array.insertAt 0 0 [||])
    throwsAnyError (fun () -> Array.insertAt -1 0 [|1|] |> ignore)
    throwsAnyError (fun () -> Array.insertAt 2 0 [|1|] |> ignore)

[<Fact>]
let ``test Array.insertManyAt works`` () =
    // integer list
    equal [|0; 0; 1; 2; 3; 4; 5|] (Array.insertManyAt 0 [0; 0] [|1..5|])
    equal [|1; 2; 0; 0; 3; 4; 5|] (Array.insertManyAt 2 [0; 0] [|1..5|])
    equal [|1; 2; 3; 4; 0; 0; 5|] (Array.insertManyAt 4 [0; 0] [|1..5|])

    //string list
    equal [|"0"; "0"; "1"; "2"; "3"; "4"; "5"|] (Array.insertManyAt 0 ["0"; "0"] [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "0"; "0"; "3"; "4"; "5"|] (Array.insertManyAt 2 ["0"; "0"] [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"; "4"; "0"; "0"; "5"|] (Array.insertManyAt 4 ["0"; "0"] [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    equal [|0; 0|] (Array.insertManyAt 0 [0; 0] [||])
    throwsAnyError (fun () -> Array.insertManyAt -1 [0; 0] [|1|] |> ignore)
    throwsAnyError (fun () -> Array.insertManyAt 2 [0; 0] [|1|] |> ignore)

[<Fact>]
let ``test Array.removeAt works`` () =
    // integer list
    equal [|2; 3; 4; 5|] (Array.removeAt 0 [|1..5|])
    equal [|1; 2; 4; 5|] (Array.removeAt 2 [|1..5|])
    equal [|1; 2; 3; 4|] (Array.removeAt 4 [|1..5|])

    //string list
    equal [|"2"; "3"; "4"; "5"|] (Array.removeAt 0 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "4"; "5"|] (Array.removeAt 2 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"; "4"|] (Array.removeAt 4 [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    throwsAnyError (fun () -> Array.removeAt 0 [||] |> ignore)
    throwsAnyError (fun () -> Array.removeAt -1 [|1|] |> ignore)
    throwsAnyError (fun () -> Array.removeAt 2 [|1|] |> ignore)

[<Fact>]
let ``test Array.removeManyAt works`` () =
    // integer list
    equal [|3; 4; 5|] (Array.removeManyAt 0 2 [|1..5|])
    equal [|1; 2; 5|] (Array.removeManyAt 2 2 [|1..5|])
    equal [|1; 2; 3|] (Array.removeManyAt 3 2 [|1..5|])

    //string list
    equal [|"3"; "4"; "5"|] (Array.removeManyAt 0 2 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "5"|] (Array.removeManyAt 2 2 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"|] (Array.removeManyAt 3 2 [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    throwsAnyError (fun () -> Array.removeManyAt 0 2 [||] |> ignore)
    throwsAnyError (fun () -> Array.removeManyAt -1 2 [|1|] |> ignore)
    throwsAnyError (fun () -> Array.removeManyAt 2 2 [|1|] |> ignore)

[<Fact>]
let ``test List.randomShuffle works`` () =
    let xs = [1; 2; 3; 4; 5]
    let shuffled = List.randomShuffle xs
    List.sort shuffled |> equal xs
    List.length shuffled |> equal 5

[<Fact>]
let ``test List.randomShuffleWith works`` () =
    let xs = [1; 2; 3; 4; 5]
    let rng = System.Random(42)
    let shuffled = List.randomShuffleWith rng xs
    List.sort shuffled |> equal xs
    List.length shuffled |> equal 5

[<Fact>]
let ``test List.randomShuffleBy works`` () =
    let shuffled = List.randomShuffleBy (fun () -> 0.0) [1; 2; 3; 4; 5]
    List.sort shuffled |> equal [1; 2; 3; 4; 5]
    throwsAnyError (fun () -> List.randomShuffleBy (fun () -> 1.0) [1; 2] |> ignore)
    throwsAnyError (fun () -> List.randomShuffleBy (fun () -> -0.1) [1; 2] |> ignore)

[<Fact>]
let ``test List.randomChoice works`` () =
    let xs = [1; 2; 3; 4; 5]
    let x = List.randomChoice xs
    List.contains x xs |> equal true
    throwsAnyError (fun () -> List.randomChoice<int> [] |> ignore)

[<Fact>]
let ``test List.randomChoiceWith works`` () =
    let xs = [10; 20; 30]
    let rng = System.Random(42)
    let x = List.randomChoiceWith rng xs
    List.contains x xs |> equal true

[<Fact>]
let ``test List.randomChoiceBy works`` () =
    let x = List.randomChoiceBy (fun () -> 0.0) [42; 99; 7]
    x |> equal 42
    throwsAnyError (fun () -> List.randomChoiceBy (fun () -> 1.0) [1] |> ignore)
    throwsAnyError (fun () -> List.randomChoiceBy (fun () -> 0.5) [] |> ignore)

[<Fact>]
let ``test List.randomChoices works`` () =
    let xs = [1; 2; 3]
    let choices = List.randomChoices 5 xs
    List.length choices |> equal 5
    choices |> List.forall (fun x -> List.contains x xs) |> equal true
    List.randomChoices 0 xs |> equal []
    throwsAnyError (fun () -> List.randomChoices -1 xs |> ignore)
    throwsAnyError (fun () -> List.randomChoices 1 [] |> ignore)

[<Fact>]
let ``test List.randomChoicesWith works`` () =
    let xs = [10; 20; 30]
    let rng = System.Random(42)
    let choices = List.randomChoicesWith rng 4 xs
    List.length choices |> equal 4
    choices |> List.forall (fun x -> List.contains x xs) |> equal true

[<Fact>]
let ``test List.randomChoicesBy works`` () =
    let choices = List.randomChoicesBy (fun () -> 0.5) 3 [10; 20; 30]
    List.length choices |> equal 3
    choices |> List.forall (fun x -> x = 20) |> equal true

[<Fact>]
let ``test List.randomSample works`` () =
    let xs = [1; 2; 3; 4; 5]
    let sample = List.randomSample 3 xs
    List.length sample |> equal 3
    sample |> List.forall (fun x -> List.contains x xs) |> equal true
    List.distinct sample |> List.length |> equal 3
    List.randomSample 0 xs |> equal []
    List.randomSample 5 xs |> List.sort |> equal xs
    throwsAnyError (fun () -> List.randomSample -1 xs |> ignore)
    throwsAnyError (fun () -> List.randomSample 6 xs |> ignore)
    throwsAnyError (fun () -> List.randomSample 1 [] |> ignore)

[<Fact>]
let ``test List.randomSampleWith works`` () =
    let xs = [1; 2; 3; 4; 5]
    let rng = System.Random(42)
    let sample = List.randomSampleWith rng 3 xs
    List.length sample |> equal 3
    sample |> List.forall (fun x -> List.contains x xs) |> equal true
    List.distinct sample |> List.length |> equal 3

[<Fact>]
let ``test List.randomSampleBy works`` () =
    let sample = List.randomSampleBy (fun () -> 0.0) 3 [1; 2; 3; 4; 5]
    List.length sample |> equal 3
    List.distinct sample |> List.length |> equal 3
    throwsAnyError (fun () -> List.randomSampleBy (fun () -> 1.0) 1 [1; 2] |> ignore)
    throwsAnyError (fun () -> List.randomSampleBy (fun () -> -0.1) 1 [1; 2] |> ignore)

[<Fact>]
let ``test List random functions match FSharp.Core`` () =
    List.randomShuffleBy (fun () -> 0.999) [0 .. 4] |> equal [4; 0; 1; 2; 3]
    List.randomSampleBy (fun () -> 0.0) 3 [0 .. 4] |> equal [0; 4; 3]
    throwsErrorContaining "randomizer returned NaN, should be in range [0.0, 1.0)." (fun () -> List.randomChoiceBy (fun () -> nan) [1; 2])
    throwsErrorContaining "The input sequence was empty." (fun () -> List.randomChoiceWith (System.Random(1)) ([]: int list))

[<Fact>]
let ``test List.collect works II`` () =
    let xs = ["a"; "fable"; "bar" ]
    xs
    |> List.collect (fun a -> [a.Length])
    |> equal [1; 5; 3]

[<Fact>]
let ``test List.reduce and List.reduceBack raise ArgumentException on empty input`` () =
    let xs: int list = []
    raisedExceptionType (fun () -> List.reduce (+) xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.reduceBack (+) xs) |> equal "ArgumentException"

[<Fact>]
let ``test List.min, List.max, List.minBy and List.maxBy raise ArgumentException on empty input`` () =
    let xs: int list = []
    raisedExceptionType (fun () -> List.min xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.max xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.minBy id xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.maxBy id xs) |> equal "ArgumentException"

[<Fact>]
let ``test List.last, List.head and List.tail raise ArgumentException on empty input`` () =
    let xs: int list = []
    raisedExceptionType (fun () -> List.last xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.head xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.tail xs) |> equal "ArgumentException"

[<Fact>]
let ``test list.Head and list.Tail raise InvalidOperationException on empty input`` () =
    let xs: int list = []
    raisedExceptionType (fun () -> xs.Head) |> equal "InvalidOperationException"
    raisedExceptionType (fun () -> xs.Tail) |> equal "InvalidOperationException"
    raisedExceptionType (fun () -> [1].Tail.Head) |> equal "InvalidOperationException"
    raisedExceptionType (fun () -> [1].Tail.Tail) |> equal "InvalidOperationException"

[<Fact>]
let ``test List.take and List.splitAt raise InvalidOperationException when the list is too short`` () =
    raisedExceptionType (fun () -> List.take 5 [1]) |> equal "InvalidOperationException"
    raisedExceptionType (fun () -> List.splitAt 5 [1]) |> equal "InvalidOperationException"
    raisedExceptionType (fun () -> List.take -1 [1]) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.splitAt -1 [1]) |> equal "ArgumentException"

[<Fact>]
let ``test List.skip raises ArgumentOutOfRangeException when the list is too short`` () =
    raisedExceptionType (fun () -> List.skip 5 [1]) |> equal "ArgumentOutOfRangeException"

[<Fact>]
let ``test List functions walking two lists raise ArgumentException when the lengths differ`` () =
    let xs = [1; 2]
    let ys = [1; 2; 3]
    raisedExceptionType (fun () -> List.fold2 (fun acc x y -> acc + x + y) 0 xs ys) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.fold2 (fun acc x y -> acc + x + y) 0 ys xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.foldBack2 (fun x y acc -> x + y + acc) [1] [1; 2] 0) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.map2 (+) xs ys) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.mapi2 (fun i x y -> i + x + y) ys xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.iter2 (fun _ _ -> ()) [] [1]) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.iteri2 (fun _ _ _ -> ()) [1] []) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.zip xs ys) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.zip ([]: int list) [1]) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.forall2 (fun _ _ -> true) xs ys) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.forall2 (fun _ _ -> false) [1] []) |> equal "ArgumentException"

[<Fact>]
let ``test List.map3 and List.zip3 raise ArgumentException when the lengths differ`` () =
    let add3 x y z = x + y + z
    raisedExceptionType (fun () -> List.map3 add3 [1; 2] [1; 2; 3] [1; 2; 3]) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.map3 add3 [1; 2; 3] [1; 2; 3] [1; 2]) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.zip3 [1] [] [1]) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.zip3 [1; 2] [1; 2] [1; 2; 3]) |> equal "ArgumentException"

[<Fact>]
let ``test List functions walking lists in step call back on the common prefix before raising`` () =
    let calls = ResizeArray<int>()
    raisedExceptionType (fun () -> List.iter2 (fun x _ -> calls.Add x) [1; 2] [1; 2; 3])
    |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.map3 (fun x _ _ -> calls.Add x) [3; 4; 5] [1; 2] [1; 2; 3])
    |> equal "ArgumentException"
    List.ofSeq calls |> equal [1; 2; 3; 4]

[<Fact>]
let ``test List.forall2 stops at the first false before checking the lengths`` () =
    List.forall2 (fun _ _ -> false) [1; 2] [1; 2; 3] |> equal false
    List.forall2 (fun x _ -> x < 2) [1; 2; 3] [1; 2] |> equal false
    List.forall2 (fun x y -> x = y) [1; 2] [1; 2] |> equal true

[<Fact>]
let ``test List.init and List.replicate raise ArgumentException for a negative count`` () =
    raisedExceptionType (fun () -> List.init -1 id) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.replicate -1 "a") |> equal "ArgumentException"
    List.init 0 id |> equal ([]: int list)
    List.replicate 0 "a" |> equal []

[<Fact>]
let ``test List.average and List.averageBy raise ArgumentException on empty input`` () =
    let xs: float list = []
    raisedExceptionType (fun () -> List.average xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.averageBy (fun x -> x * 2.) xs) |> equal "ArgumentException"

[<Fact>]
let ``test List.removeManyAt raises ArgumentException where FSharp.Core does`` () =
    let xs = [1; 2; 3]
    raisedExceptionType (fun () -> List.removeManyAt -1 1 xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.removeManyAt -1 0 xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.removeManyAt 2 2 xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.removeManyAt 4 0 xs) |> equal "ArgumentException"
    raisedExceptionType (fun () -> List.removeManyAt 0 1 ([]: int list)) |> equal "ArgumentException"

[<Fact>]
let ``test List.removeManyAt works and removes nothing for a count that is not positive`` () =
    let xs = [1; 2; 3]
    List.removeManyAt 1 2 xs |> equal [1]
    List.removeManyAt 1 0 xs |> equal [1; 2; 3]
    List.removeManyAt 1 -1 xs |> equal [1; 2; 3]
    List.removeManyAt 3 0 xs |> equal [1; 2; 3]
    List.removeManyAt 0 0 ([]: int list) |> equal []
