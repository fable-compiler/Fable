module Fable.Tests.ConsoleTests

open Util.Testing
open System
open System.IO

let private writeLineTo (writer: TextWriter) (s: string) = writer.WriteLine(s)

let private sameWriter (a: TextWriter) (b: TextWriter) = obj.ReferenceEquals(a, b)

let private equalWriter (a: TextWriter) (b: TextWriter) = a = b

[<Fact>]
let ``Console.Out and Console.Error WriteLine work`` () =
    Console.Error.WriteLine("Rust stderr")
    Console.Out.WriteLine("Rust stdout")
    Console.Error.WriteLine()
    Console.Out.WriteLine()

[<Fact>]
let ``Console.Out and Console.Error are singletons`` () =
    obj.ReferenceEquals(Console.Out, Console.Out) |> equal true
    obj.ReferenceEquals(Console.Error, Console.Error) |> equal true
    obj.ReferenceEquals(Console.Out, Console.Error) |> equal false
    (Console.Out = Console.Out) |> equal true
    (Console.Error = Console.Error) |> equal true
    (Console.Out = Console.Error) |> equal false
    sameWriter Console.Out Console.Out |> equal true
    sameWriter Console.Out Console.Error |> equal false

[<Fact>]
let ``TextWriter equality is reference equality`` () =
    let nullWriter: TextWriter = null
    sameWriter nullWriter Console.Out |> equal false
    sameWriter Console.Out nullWriter |> equal false
    sameWriter nullWriter Console.Error |> equal false
    sameWriter Console.Error nullWriter |> equal false
    sameWriter nullWriter nullWriter |> equal true
    sameWriter Console.Out Console.Out |> equal true
    sameWriter Console.Error Console.Error |> equal true
    sameWriter Console.Out Console.Error |> equal false
    sameWriter Console.Error Console.Out |> equal false
    equalWriter nullWriter Console.Out |> equal false
    equalWriter Console.Out nullWriter |> equal false
    equalWriter nullWriter Console.Error |> equal false
    equalWriter Console.Error nullWriter |> equal false
    equalWriter nullWriter nullWriter |> equal true
    equalWriter Console.Out Console.Out |> equal true
    equalWriter Console.Error Console.Error |> equal true
    equalWriter Console.Out Console.Error |> equal false
    (nullWriter, 1) = (Console.Out, 1) |> equal false
    (Console.Error, 1) = (nullWriter, 1) |> equal false
    (nullWriter, 1) = (nullWriter, 1) |> equal true
    (Console.Out, 1) = (Console.Out, 1) |> equal true
    (Console.Out, 1) = (Console.Error, 1) |> equal false

[<Fact>]
let ``TextWriter can be used as a type`` () =
    writeLineTo Console.Error "TextWriter parameter stderr"
    writeLineTo Console.Out "TextWriter parameter stdout"
    let mutable writer = Console.Out
    sameWriter writer Console.Out |> equal true
    writer.WriteLine("TextWriter mutable stdout")
    writer <- Console.Error
    sameWriter writer Console.Error |> equal true
    writer.WriteLine("TextWriter mutable stderr")

[<Fact>]
let ``TextWriter.WriteLine overloads work`` () =
    Console.Error.WriteLine(42)
    Console.Error.WriteLine(3.5)
    Console.Error.WriteLine(true)
    Console.Error.WriteLine('c')
    Console.Error.WriteLine(box 7)
    Console.Out.WriteLine(box "boxed")
    Console.Error.WriteLine([| 'a'; 'b' |])
    Console.Out.WriteLine([| 'c'; 'd' |])
    Console.Error.WriteLine("fmt {0} {1}", 1, "x")
    Console.Out.WriteLine("fmt {0}", 2)
    Console.Error.WriteLine("a {0} {} b")
    Console.Error.WriteLine((null: string))

[<Fact>]
let ``Console.WriteLine works with a char array`` () =
    Console.WriteLine([| 'a'; 'b' |])
    Console.Write([| 'c'; 'd' |])
    Console.WriteLine()

[<Fact>]
let ``print and printn work`` () =
    print "Hello "
    printn "print"

[<Fact>]
let ``TextWriter.Write and Flush work`` () =
    Console.Error.Write("stderr ")
    Console.Error.Write(1)
    Console.Error.WriteLine()
    Console.Out.Write("stdout ")
    Console.Out.Write(2)
    Console.Out.WriteLine()
    Console.Out.Flush()
    Console.Error.Flush()

[<Fact>]
let ``stdout and stderr work`` () =
    obj.ReferenceEquals(stdout, Console.Out) |> equal true
    obj.ReferenceEquals(stderr, Console.Error) |> equal true
    obj.ReferenceEquals(stdout, stderr) |> equal false
    stderr.WriteLine("stderr.WriteLine")
    stdout.WriteLine("stdout.WriteLine")

[<Fact>]
let ``fprintf and fprintfn work`` () =
    fprintfn stderr "fprintfn stderr %d" 1
    fprintfn Console.Error "fprintfn Console.Error %d" 2
    fprintfn stdout "fprintfn stdout %d" 3
    fprintf stderr "fprintf stderr %s" "4"
    fprintfn stderr ""
    fprintf Console.Out "fprintf Console.Out %s" "5"
    fprintfn Console.Out ""
