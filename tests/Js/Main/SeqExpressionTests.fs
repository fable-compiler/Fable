module Fable.Tests.SeqExpressions

open System
open Microsoft.FSharp.Core.CompilerServices
open Util.Testing
open Util

#if FABLE_COMPILER
open Fable.Core

[<Emit("String($0)")>]
let functionSource (f: obj) : string = ""
#endif

type 'a Tree =
    | Leaf
    | Node of 'a Tree * 'a * 'a Tree

type DisposableAction(f) =
    interface IDisposable with
        member _.Dispose() = f()

type Shape =
    | Circle of int
    | Rect of int * int
    | Group of Shape list
    | Nothing

let mutable private currentArray = [| 1; 2; 3 |]

let private moduleLevelList = [ for x in 1..3 do yield x * 2 ]

type Log() =
    let messages = ResizeArray<string>()
    member _.Add(message: string) = messages.Add message
    member _.Value(message: string, value: 'a) : 'a = messages.Add message; value
    member _.Messages = List.ofSeq messages

let private loggedSeq (log: Log) name (items: int list) =
    { new System.Collections.Generic.IEnumerable<int> with
        member _.GetEnumerator(): System.Collections.Generic.IEnumerator<int> =
            log.Add("open " + name)
            let mutable rest = 0 :: items
            { new System.Collections.Generic.IEnumerator<int> with
                member _.Current: int = List.head rest
              interface System.Collections.IEnumerator with
                member _.Current: obj = box (List.head rest)
                member _.MoveNext() =
                    rest <- List.tail rest
                    not (List.isEmpty rest)
                member _.Reset() = ()
              interface IDisposable with
                member _.Dispose() = log.Add("close " + name) }
      interface System.Collections.IEnumerable with
        member _.GetEnumerator(): System.Collections.IEnumerator = failwith "not used" }

let rec private flatten shape =
    [
        match shape with
        | Circle r when r > 10 -> yield -r
        | Circle r | Rect(r, 0) -> yield r
        | Rect(w, h) ->
            yield w
            yield h
        | Group shapes ->
            for shape in shapes do
                yield! flatten shape
        | Nothing -> ()
    ]

let private surround a (xs: int list) b = a :: b :: xs

let private optionToArray (o: int option) = Option.toArray o

let tests =
  testList "SeqExpressions" [
    testCase "empty seq expressions work" <| fun () ->
        seq { do () }
        |> Seq.length |> float |> equal 0.

    testCase "yield in seq expressions works" <| fun () ->
        seq { yield 1 }
        |> Seq.length |> equal 1

    testCase "yield from in seq expressions works" <| fun () ->
        let ys = seq { yield 1 }
        seq { yield! ys }
        |> Seq.length |> equal 1

    testCase "infinite seq expressions work" <| fun () ->
        let rec green () = seq {
            yield "green"
            yield! yellow() }
        and yellow () = seq {
            yield "yellow"
            yield! red() }
        and red () = seq {
            yield "red"
            yield! green() }
        green() |> Seq.item 12 |> equal "green"

    testCase "combine in seq expressions works" <| fun () ->
        seq { yield 1; yield 2 }
        |> Seq.length |> equal 2

    testCase "multiple yields in seq expressions work" <| fun () ->
        let upTo n = seq {
            for i = 1 to n do yield n
        }
        let numbers () = seq {
            yield 8
            yield! upTo 5
            yield 4
            yield! upTo 3
            yield 2
        }
        numbers() |> Seq.sum |> equal 48

    testCase "for in seq expressions works" <| fun () ->
        seq { for x in 1 .. 10 do yield x }
        |> Seq.length |> equal 10

    testCase "while in seq expressions works" <| fun () ->
        let mutable n = 0
        seq {
            while n < 10 do
                n <- n + 1
                yield n
        } |> Seq.sum |> equal 55

    testCase "recursive seq expressions work" <| fun () ->
        let rec traverse t = seq {
            match t with
            | Leaf -> ()
            | Node(xs, y, zs) ->
                yield y
                yield! traverse xs
                yield! traverse zs |> Seq.map (fun x -> 2 * x)
        }
        let t = Node(Node(Leaf, 1, Leaf), 2, Node(Leaf, 3, Leaf))
        traverse t |> Seq.sum |> equal 9

    testCase "try...finally in seq expressions works" <| fun () ->
        let mutable n = 0
        try seq {
            try
                raise (exn "My message")
            finally
                n <- n + 1
            } |> Seq.iter ignore
        with _ -> ()
        equal 1 n

    testCase "try...with in list expressions works" <| fun () ->
        [ try 1 with _ -> 0 ]
        |> equal [1]

    testCase "try...with in list expressions catches exceptions" <| fun () ->
        [ try raise (exn "boom") with _ -> 42 ]
        |> equal [42]

    testCase "try...with in array expressions works" <| fun () ->
        [| try raise (exn "boom") with _ -> 7 |]
        |> equal [| 7 |]

    testCase "try...with in seq expressions preserves yielded elements before the exception" <| fun () ->
        let mutable caught = false
        let xs =
            seq {
                try
                    yield 1
                    raise (exn "boom")
                    yield 2
                with _ ->
                    caught <- true
                    yield 3
            } |> Seq.toList
        equal [1; 3] xs
        equal true caught

    testCase "try...with in seq expressions rethrows unmatched exceptions" <| fun () ->
        let mutable propagated = false
        try
            seq {
                try
                    yield 1
                    raise (System.InvalidOperationException "boom")
                    yield 2
                with :? System.ArgumentException ->
                    yield 0
            }
            |> Seq.toList
            |> ignore
        with :? System.InvalidOperationException ->
            propagated <- true
        equal true propagated

    testCase "use in seq expressions works" <| fun () ->
        let mutable n = 0
        seq {
            use x = new DisposableAction(fun () ->
                n <- n + 1)
            ignore x
        } |> Seq.iter ignore
        equal 1 n

    testCase "array expressions work" <| fun () ->
        [| for x in 1 .. 10 do yield x |]
        |> Array.length |> equal 10

    testCase "list expressions work" <| fun () ->
        [ for x in 1 .. 10 do yield x ]
        |> List.length |> equal 10

    testCase "list and array expressions with all kinds of sources work" <| fun () ->
        let array = [| 1; 2; 3 |]
        let list = [ 1; 2; 3 ]
        let resizeArray = ResizeArray [ 1; 2; 3 ]
        let lazySeq = seq { yield 1; yield 2; yield 3 }
        let expected = [ 2; 4; 6 ]
        [ for x in array -> x * 2 ] |> equal expected
        [ for x in list -> x * 2 ] |> equal expected
        [ for x in resizeArray -> x * 2 ] |> equal expected
        [ for x in lazySeq -> x * 2 ] |> equal expected
        [ for x in [ 1; 2; 3 ] -> x * 2 ] |> equal expected
        [ for x in (list :> seq<int>) -> x * 2 ] |> equal expected
        [| for x in array -> x * 2 |] |> equal [| 2; 4; 6 |]
        moduleLevelList |> equal [ 2; 4; 6 ]

    testCase "list expressions over strings get the chars" <| fun () ->
        let text = "a\U0001F600b"
        [ for c in text do yield c ] |> List.length |> equal 4

    testCase "list expressions over ranges work" <| fun () ->
        let start, stop = 1, 7
        [ for i in start..stop do yield i ] |> equal [ 1; 2; 3; 4; 5; 6; 7 ]
        [ for i in stop .. -1 .. start do yield i ] |> equal [ 7; 6; 5; 4; 3; 2; 1 ]
        [ for i in start .. 2 .. stop do yield i ] |> equal [ 1; 3; 5; 7 ]
        [ for i in Int32.MinValue .. 2147483647 .. Int32.MaxValue do yield i ]
        |> equal [ Int32.MinValue; -1; 2147483646 ]
        [ for i in 1L .. 2L .. 5L do yield i ] |> equal [ 1L; 3L; 5L ]

    testCase "range bounds in list expressions are evaluated once and in order" <| fun () ->
        let log = Log()
        [ for i in log.Value("start", 1) .. 2 .. log.Value("stop", 5) do yield log.Value("body", i) ]
        |> equal [ 1; 3; 5 ]
        log.Messages |> equal [ "start"; "stop"; "body"; "body"; "body" ]
        let log = Log()
        [ for i in log.Value("start", 1) .. log.Value("stop", 2) do yield log.Value("body", i) ]
        |> equal [ 1; 2 ]
        log.Messages |> equal [ "start"; "stop"; "body"; "body" ]

    testCase "list expressions evaluate the items in order" <| fun () ->
        let log = Log()
        surround (log.Value("before", 1)) [
            yield log.Value("a", 2)
            if log.Value("guard", true) then
                yield log.Value("b", 3)
            let x = log.Value("let", 4)
            yield x
            log.Add "effect"
            yield! [ log.Value("c", 5); log.Value("d", 6) ]
        ] (log.Value("after", 7))
        |> equal [ 1; 7; 2; 3; 4; 5; 6 ]
        log.Messages |> equal [ "before"; "a"; "guard"; "b"; "let"; "effect"; "c"; "d"; "after" ]

    testCase "source of a loop in a list expression is evaluated once" <| fun () ->
        currentArray <- [| 1; 2; 3 |]
        [
            for x in currentArray do
                currentArray <- [||]
                yield x
        ]
        |> equal [ 1; 2; 3 ]

    testCase "yield! of appended sequences in list expressions evaluates the second one last" <| fun () ->
        let log = Log()
        let items name =
            log.Add name
            seq { yield log.Value(name + "1", 1); yield log.Value(name + "2", 2) }
        [ yield! Seq.append (items "a") (items "b") ] |> equal [ 1; 2; 1; 2 ]
        log.Messages |> equal [ "a"; "a1"; "a2"; "b"; "b1"; "b2" ]

    testCase "Seq.append in Array.ofSeq of Seq.delay evaluates both sequences first" <| fun () ->
        let log = Log()
        let items name =
            log.Add name
            seq { yield log.Value(name + "1", 1) }
        Array.ofSeq (Seq.delay (fun () -> Seq.append (items "a") (items "b"))) |> equal [| 1; 1 |]
        log.Messages |> equal [ "a"; "b"; "a1"; "b1" ]

    testCase "yield! in list and array expressions works" <| fun () ->
        let xs = [ 1; 2 ]
        let ys = [| 3; 4 |]
        let zs = seq { yield 5; yield 6 }
        let flag = List.length xs = 2
        [ yield! xs; yield! ys; if flag then yield! zs ] |> equal [ 1 .. 6 ]
        [| yield! xs; yield! ys; if flag then yield! zs |] |> equal [| 1 .. 6 |]
        [ yield! xs; yield! [ if flag then yield 3 ] ] |> equal [ 1 .. 3 ]
        xs |> equal [ 1; 2 ]
        let copy = [| yield! ys |]
        copy.[0] <- 10
        ys |> equal [| 3; 4 |]

    testCase "match in list expressions works" <| fun () ->
        Group [ Circle 1; Circle 11; Rect(2, 0); Rect(3, 4); Nothing; Group [ Circle 5 ] ]
        |> flatten
        |> equal [ 1; -11; 2; 3; 4; 5 ]

    testCase "closures in list expressions capture the values of the iteration" <| fun () ->
        let call fs = fs |> List.map (fun f -> f ())
        [ for x in [ 1; 2 ] do yield (fun () -> x) ] |> call |> equal [ 1; 2 ]
        [
            for x in 1..2 do
                let y = x * 10
                for z in [| 1; 2 |] do
                    let w = y + z
                    yield (fun () -> w)
        ]
        |> call
        |> equal [ 11; 12; 21; 22 ]
        let i = ref 0
        [
            while i.Value < 2 do
                let current = i.Value
                yield (fun () -> current)
                i.Value <- i.Value + 1
        ]
        |> call
        |> equal [ 0; 1 ]

    testCase "list expressions in tail-recursive functions work" <| fun () ->
        let rec loop n (acc: (unit -> int) list) =
            if n = 0 then
                acc
            else
                loop (n - 1) [
                    yield (fun () -> n)
                    for f in acc do
                        yield (fun () -> f () + n)
                ]
        loop 3 [] |> List.map (fun f -> f ()) |> equal [ 1; 3; 6 ]

    testCase "list expressions with unit items work" <| fun () ->
        let log = Log()
        [ for _ in 1..3 do yield log.Add "item" ] |> List.length |> equal 3
        log.Messages.Length |> equal 3
        [ for _ in 1..3 do yield () ] |> List.length |> equal 3
        [| for _ in 1..3 do yield () |] |> Array.length |> equal 3

    testCase "conversions of list expressions work" <| fun () ->
        let items = [| 3; 1; 2 |]
        let resizeArray = ResizeArray [ for x in items do yield x ]
        resizeArray.Add 4
        resizeArray.Count |> equal 4
        Array.ofList [ for x in items do if x > 1 then yield x ] |> equal [| 3; 2 |]
        Array.ofSeq (seq { for x in items do yield byte x }) |> equal [| 3uy; 1uy; 2uy |]
        List.ofSeq (seq { yield 0; yield! items }) |> equal [ 0; 3; 1; 2 ]

    testCase "empty list and array expressions work" <| fun () ->
        let flag = List.isEmpty moduleLevelList
        [ if flag then yield 1 ] |> equal []
        [| if flag then yield 1 |] |> equal [||]

    testCase "list expressions dispose the enumerators of their sources if the body throws" <| fun () ->
        let log = Log()
        throwsAnyError (fun () -> [
            for x in loggedSeq log "a" [ 1; 2 ] do
                for y in loggedSeq log "b" [ 10 ] do
                    if x = 2 then failwith "error"
                    yield x + y
        ])
        log.Messages |> equal [ "open a"; "open b"; "close b"; "open b"; "close b"; "close a" ]

    testCase "use in list expressions works" <| fun () ->
        let log = Log()
        [
            yield 1
            for x in 1..2 do
                use _d = new DisposableAction(fun () -> log.Add "dispose")
                yield log.Value("body", x)
            use _d = (null: IDisposable)
            yield log.Value("end", 3)
        ]
        |> equal [ 1; 1; 2; 3 ]
        log.Messages |> equal [ "body"; "dispose"; "body"; "dispose"; "end" ]

    testCase "try...finally in list expressions works" <| fun () ->
        let log = Log()
        throwsAnyError (fun () -> [
            try
                yield log.Value("a", 1)
            finally
                log.Add "finally a"
            try
                yield log.Value("b", 2)
                failwith "error"
            finally
                log.Add "finally b"
            yield log.Value("c", 3)
        ])
        log.Messages |> equal [ "a"; "finally a"; "b"; "finally b" ]

    testCase "try...with in list expressions keeps the items before the exception" <| fun () ->
        let fail () = if moduleLevelList.Length = 3 then raise (InvalidOperationException "error")
        [
            try
                yield 1
                for x in 2..5 do
                    if x = 4 then fail ()
                    yield x
            with
            | :? ArgumentException -> yield 10
            | :? InvalidOperationException as e when e.Message = "error" ->
                yield 20
                yield e.Message.Length
            | _ -> yield 30
            yield 6
        ]
        |> equal [ 1; 2; 3; 20; 5; 6 ]

    testCase "try...with in list expressions does not keep the items of a nested list" <| fun () ->
        let fail () = if moduleLevelList.Length = 3 then failwith "error" else 0
        [
            try
                yield 1
                yield! [ yield 2; yield fail () ]
            with _ -> yield 3
        ]
        |> equal [ 1; 3 ]
        [
            try
                yield 1
                yield! [| 2; fail () |]
            with _ -> yield 3
        ]
        |> equal [ 1; 3 ]
        [|
            try
                yield 1
                yield! seq { yield 2; yield fail () }
            with _ -> yield 3
        |]
        |> equal [| 1; 2; 3 |]

    testCase "try...with in list expressions keeps the items of a sequence that fails" <| fun () ->
        let items = seq {
            yield 2
            if moduleLevelList.Length = 3 then failwith "error"
        }
        [
            try
                yield 1
                yield! items
            with _ -> yield 3
        ]
        |> equal [ 1; 2; 3 ]

    testCase "try...with in list expressions propagates the other exceptions" <| fun () ->
        throwsError "error" (fun () -> [
            try
                yield 1
                raise (InvalidOperationException "error")
            with :? ArgumentException -> yield 2
        ])

    testCase "seq expressions that contain list expressions remain lazy" <| fun () ->
        let log = Log()
        let xs = seq {
            yield log.Value("a", [ for x in 1..2 do yield log.Value("item", x) ])
            yield log.Value("b", [])
        }
        log.Add "start"
        xs |> Seq.head |> equal [ 1; 2 ]
        log.Messages |> List.filter ((=) "b") |> equal []
        log.Messages |> List.head |> equal "start"

    testCase "list expressions over Option.toArray work" <| fun () ->
        let some = Some 1
        [ for x in optionToArray some do yield x + 1 ] |> equal [ 2 ]

    testCase "closures in a while guard capture the let variables of the iteration" <| fun () ->
        let functions = ResizeArray<unit -> int>()
        let i = ref 0
        while (let c = i.Value in functions.Add(fun () -> c); i.Value < 3) do
            i.Value <- i.Value + 1
        [ for f in functions -> f () ] |> equal [ 0; 1; 2; 3 ]

    testCase "range bounds in list expressions are evaluated once if the body changes the array" <| fun () ->
        let reset () = currentArray <- [| 1; 2; 3 |]
        reset ()
        [ for x in 0 .. currentArray.Length - 1 do currentArray <- [| 9; 9; 9; 9 |]; yield x ]
        |> equal [ 0; 1; 2 ]
        [
            let mutable array = [| 1; 2; 3 |]
            for x in 0 .. array.Length - 1 do
                array <- [| 9; 9; 9; 9 |]
                yield x
        ]
        |> equal [ 0; 1; 2 ]

    testCase "list expressions over a ResizeArray that the body changes only get existing items" <| fun () ->
        let removeFirst () =
            let items = ResizeArray [ {| Name = "a" |}; {| Name = "b" |}; {| Name = "c" |} ]
            [
                for item in items do
                    if items.Count > 2 then
                        items.RemoveAt 0
                    yield item.Name
            ]
        let add () =
            let items = ResizeArray [ 1; 2 ]
            [|
                for item in items do
                    if items.Count < 4 then
                        items.Add(item * 10)
                    yield item
            |]
#if FABLE_COMPILER
        removeFirst () |> equal [ "a"; "c" ]
        add () |> equal [| 1; 2; 10; 20 |]
#else
        throwsAnyError removeFirst
        throwsAnyError add
#endif

    testCase "Seq.append in try...with in list expressions evaluates both sequences first" <| fun () ->
        let log = Log()
        let items name =
            log.Add name
            seq { yield log.Value(name + "1", 1) }
        [
            try
                yield! Seq.append (items "a") (items "b")
            with _ -> yield 9
        ]
        |> equal [ 1; 1 ]
        log.Messages |> equal [ "a"; "b"; "a1"; "b1" ]

    testCase "Seq.delay with a named unit argument works in list expressions" <| fun () ->
        [ yield! Seq.delay (fun u -> Seq.singleton (Some u)) ] |> equal [ Some() ]

    testCase "unused values in list expressions work" <| fun () ->
        let k = List.length moduleLevelList
        surround 1 [ let _next = k + 1 in yield 3 ] 2 |> equal [ 1; 2; 3 ]

    testCase "Seq.append in a with handler evaluates both sequences first" <| fun () ->
        let log = Log()
        let items name =
            log.Add name
            seq { yield log.Value(name + "1", 1) }
        let fail () = if moduleLevelList.Length = 3 then failwith "error"
        [
            try
                fail ()
            with _ -> yield! Seq.append (items "a") (items "b")
        ]
        |> equal [ 1; 1 ]
        log.Messages |> equal [ "a"; "b"; "a1"; "b1" ]

    testCase "Seq.append in a nested seq in try...with evaluates the second sequence later" <| fun () ->
        let fail () : int list = if moduleLevelList.Length = 3 then failwith "error" else []
        [
            try
                yield! seq { yield! Seq.append [ 1 ] (fail ()) }
            with _ -> yield 9
        ]
        |> equal [ 1; 9 ]
        [|
            try
                yield! Seq.append [ 0 ] (seq { yield! Seq.append [ 1 ] (fail ()) })
            with _ -> yield 9
        |]
        |> equal [| 0; 1; 9 |]

    testCase "unused values in branches of list expressions work" <| fun () ->
        let k = 3
        surround 1 [ if k > 1 then (let _next = k + 1 in ()); yield 3 ] 2 |> equal [ 1; 2; 3 ]

    testCase "closures in a while guard capture the pattern variables of the iteration" <| fun () ->
        let functions = ResizeArray<unit -> int>()
        let mutable items = [ 1; 2; 3 ]
        let next () =
            match items with
            | head :: tail ->
                items <- tail
                [ head; head * 10 ]
            | [] -> []
        while (match next () with
               | [ a; b ] -> functions.Add(fun () -> a + b); true
               | _ -> false) do
            ()
        [ for f in functions -> f () ] |> equal [ 11; 22; 33 ]

    testCase "RuntimeHelpers calls in Array.ofSeq of Seq.delay evaluate an eager source once" <| fun () ->
        let log = Log()
        let source () = log.Add "source"; Seq.singleton 1
        let fails () : seq<int> = log.Add "fails"; failwith "source"
        Array.ofSeq (Seq.delay (fun () -> RuntimeHelpers.EnumerateWhile (fun () -> false) (source ())))
        |> equal [||]
        throwsAnyError (fun () ->
            Array.ofSeq (Seq.delay (fun () -> RuntimeHelpers.EnumerateThenFinally (fails ()) (fun () -> log.Add "finally"))))
        throwsAnyError (fun () ->
            Array.ofSeq (Seq.delay (fun () -> RuntimeHelpers.EnumerateTryWith (fails ()) (fun _ -> 1) (fun _ -> Seq.singleton 9))))
        log.Messages |> equal [ "source"; "fails"; "fails" ]

#if FABLE_COMPILER
    testCase "list expressions compile to loops" <| fun () ->
        let increment (arr: int[]) = [ for x in arr -> x + 1 ]
        let source = functionSource increment
        [ "delay("; "toList(" ] |> List.filter source.Contains |> equal []
#endif
  ]
