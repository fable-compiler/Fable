module Fable.Tests.Dart.Applicative

open System
open System.Text
open Util

let checkPartialCalls (expected: string) (f: (int -> int) -> string) =
    let calls = ResizeArray<string>()

    let trackArg (x: int) =
        calls.Add(x.ToString())
        x

    let result = f trackArg
    result + "|" + String.Join(" ", calls) |> equal expected

let join2 (a: int) (b: int) = a.ToString() + b.ToString()

let join3 (a: int) (b: int) (c: int) = a.ToString() + b.ToString() + c.ToString()

type PartialCounter(start: int) =
    member _.Join (a: int) (b: int) = join3 start a b

type PartialRecord = { mutable Current: int }

let joinName (a: int) (b: string) = a.ToString() + b

type GenericFieldRecord<'T> = { G: int -> int -> 'T }

let partialApplications() =
    testCase "Partial application of a lambda evaluates its arguments first" <| fun () ->
        checkPartialCalls "21|1 2" (fun trackArg ->
            let f = fun a b -> join2 b a
            let g = f (trackArg 1)
            g (trackArg 2)
        )

    testCase "Partial application of a module function evaluates its arguments first" <| fun () ->
        checkPartialCalls "123|1 2 3" (fun trackArg ->
            let g = join3 (trackArg 1)
            let h = g (trackArg 2)
            h (trackArg 3)
        )

    testCase "Partial application of a module function to several arguments evaluates them in order" <| fun () ->
        checkPartialCalls "123|1 2 3" (fun trackArg ->
            let g = join3 (trackArg 1) (trackArg 2)
            g (trackArg 3)
        )

    testCase "Partial application in several steps evaluates each step once" <| fun () ->
        checkPartialCalls "none|1 2" (fun trackArg ->
            let g = join3 (trackArg 1)
            let h = g (trackArg 2)
            ignore h
            "none"
        )

        checkPartialCalls "123124|1 2 3 4" (fun trackArg ->
            let g = join3 (trackArg 1)
            let h = g (trackArg 2)
            let first = h (trackArg 3)
            let second = h (trackArg 4)
            first + second
        )

    testCase "Partial application of methods evaluates its arguments first" <| fun () ->
        checkPartialCalls "712|7 1 2" (fun trackArg ->
            let g = PartialCounter(trackArg 7).Join(trackArg 1)
            g (trackArg 2)
        )

    testCase "Partial application reads mutable values at once" <| fun () ->
        checkPartialCalls "21|" (fun trackArg ->
            let r = { Current = 1 }
            let setCurrent value =
                r.Current <- value
                value
            
            let g = (fun a b -> join2 b a) r.Current
            g (setCurrent 2)
        )

    testCase "Partial application of a generic field whose type argument is a function" <| fun () ->
        let r = { G = fun a b -> fun c -> join3 a b c }
        let g = r.G 1
        equal "123" (g 2 3)

    testCase "Values bound before a returned closure are evaluated first" <| fun () ->
        checkPartialCalls "12|1 2" (fun trackArg ->
            let g =
                let a = trackArg 1
                fun b -> join2 a b
            
            g (trackArg 2)
        )

    testCase "Arguments of a lambda applied at once are evaluated in order" <| fun () ->
        checkPartialCalls "21|1 2" (fun trackArg ->
            (fun a b -> join2 b a) (trackArg 1) (trackArg 2)
        )

    testCase "Pipes evaluate the value before the function" <| fun () ->
        checkPartialCalls "12|1 2" (fun trackArg ->
            let g = join2 (trackArg 1)
            trackArg 2 |> g
        )

    testCase "Composed functions are evaluated in order" <| fun () ->
        checkPartialCalls "123|1 3 2" (fun trackArg ->
            let f = join2 (trackArg 1) >> (let suffix = trackArg 3 in fun s -> s + suffix.ToString())
            f (trackArg 2)
        )

        checkPartialCalls "123|3 1 2" (fun trackArg ->
            let f = (let suffix = trackArg 3 in fun s -> s + suffix.ToString()) << join2 (trackArg 1)
            f (trackArg 2)
        )

    testCase "Pipes read mutable state before the arguments of the function" <| fun () ->
        checkPartialCalls "3<ab>|" (fun _ ->
            let sb = StringBuilder("ab")
            $"<{sb}>" |> joinName (sb.Append("c").Length)
        )

let tests() =
  partialApplications()
