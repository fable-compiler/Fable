module Fable.Tests.Strings

open System
open Util.Testing
open Fable.Tests.Util
open System.Globalization

#if FABLE_COMPILER
open Fable.Core
open Fable.Core.JsInterop
#endif

module M =
    let f x = nameof x

// LINE SEPARATOR char doesn't cause an error #1283
let LINE_SEPARATOR = "\u2028"

let [<Literal>] aLiteral = "foo"
let notALiteral = "foo"

[<Literal>]
let formatCoordinateBody = "(%f,%f)"

[<Literal>]
let formatPrefix = "Person at coordinates"

[<Literal>]
let fullFormat = formatPrefix + formatCoordinateBody

[<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
let negativeZero () = -0.0

[<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
let negativeZeroSingle () = -0.0f

type MyUnion = Bar of int * int | Foo1 of float | Foo3 | Foo4 of MyUnion

type Test(i: int) =
      override _.ToString() = string(i + i)

type NullToString() =
    override _.ToString() = null

[<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
let nullString () : string = null

[<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]
let opaque (x: 'T) : 'T = x

let inline wrapInTemplate (s: string) = $"<{s}>"

let inline stringOf (s: string) = string s

type B() =
      let mutable a = 5
      override x.ToString() =
            a <- a + 1
            $"a=%O{a}"

let spr fmt =
    let fmt = Printf.StringFormat<_>(fmt)
    sprintf fmt

let containsInOrder (substrings: string list) (str: string) =
    let mutable lastIndex = -1
    substrings |> List.forall (fun s ->
      let i = str.IndexOf(s)
      let success = i >= 0 && i > lastIndex
      lastIndex <- i
      success)

let tests = testList "Strings" [

    testCase "F# nameof works" <| fun () ->
        M.f 12 |> equal "x"
        nameof M |> equal "M"
        nameof M.f |> equal "f"

    testCase "String literal addition is optimized" <| fun () ->
        "bar" + aLiteral |> equal "barfoo"
        "bar" + notALiteral |> equal "barfoo"

    testCase "String chunkBySize works" <| fun () -> // See #1296
        "fffff" |> Seq.chunkBySize 3 |> Seq.map String |> Seq.toList
        |> equal ["fff"; "ff"]

    // StringBuilder

    testCase "StringBuilder works" <| fun () ->
        let sb = System.Text.StringBuilder()
        sb.Append "Hello" |> ignore
        sb.AppendLine () |> ignore
        sb.AppendLine "World!" |> ignore
        let expected = System.Text.StringBuilder()
                            .AppendFormat("Hello{0}World!{0}", Environment.NewLine)
                            .ToString()
        sb.ToString() |> equal expected

    testCase "StringBuilder.Length works" <| fun () ->
        let sb = System.Text.StringBuilder()
        sb.Append("Hello") |> ignore
        // We don't test the AppendLine for Length because depending on the OS
        // the result is different. Unix \n VS Windows \r\n
        // sb.AppendLine() |> ignore
        sb.Length |> equal 5

    testCase "StringBuilder.ToString works with index and length" <| fun () ->
        let sb = System.Text.StringBuilder()
        sb.Append("Hello") |> ignore
        sb.AppendLine() |> ignore
        sb.ToString(2, 2) |> equal "ll"

    testCase "StringBuilder.Clear works" <| fun () ->
        let sb = new System.Text.StringBuilder()
        sb.Append("1111") |> ignore
        sb.Clear() |> ignore
        sb.ToString() |> equal ""

    testCase "StringBuilder.Append works with various overloads" <| fun () ->
        let sb = System.Text.StringBuilder()
                            .Append(System.Text.StringBuilder "aaa")
                            .Append("bcd".ToCharArray())
                            .Append('/')
                            .Append(true)
                            .Append(5.2)
                            .Append(34)
                            .Append('x', 4)
        let actual = sb.ToString().Replace(",", ".").ToLower()
        actual |> equal "aaabcd/true5.234xxxx"

    testCase "StringBuilder.Append works with numeric type overloads" <| fun () ->
        let sb = System.Text.StringBuilder()
        sb.Append(1y) |> ignore   // int8
        sb.Append(2uy) |> ignore  // byte
        sb.Append(3s) |> ignore   // int16
        sb.Append(4us) |> ignore  // uint16
        sb.Append(5u) |> ignore   // uint32
        sb.Append(6L) |> ignore   // int64
        sb.Append(7UL) |> ignore  // uint64
        sb.Append(8.0f) |> ignore // float32
        sb.ToString().Replace(",", ".") |> equal "12345678"

    testCase "StringBuilder.Append works with decimals" <| fun () ->
        System.Text.StringBuilder().Append(1.50M).ToString().Replace(",", ".") |> equal "1.50"

    testCase "StringBuilder.Append works with a part of a char array or of a StringBuilder" <| fun () ->
        let sb = System.Text.StringBuilder()
        sb.Append([| 'a'; 'b'; 'c' |], 1, 2).Append(System.Text.StringBuilder("def"), 1, 2) |> ignore
        sb.ToString() |> equal "bcef"

    testCase "StringBuilder.Append treats null as empty" <| fun () -> // See #5162
        let n: string = null
        let o: obj = null
        let sb = System.Text.StringBuilder()
        sb.Append("a").Append(n).Append(o).Append("b").ToString() |> equal "ab"

    testCase "StringBuilder.Append converts the value of each overload" <| fun () ->
        let n: string = null
        let o: obj = null
        let sb = System.Text.StringBuilder()
        sb.Append(n).Append("").Append("a").Append(box "b").Append(box 1).Append(o).Append('c').Append(box 'd').Append(n, 0, 0) |> ignore
        sb.ToString() |> equal "ab1cd"
        sb.Length |> equal 5
        sb.Append(n).Append("e").Append(n) |> ignore
        sb.ToString() |> equal "ab1cde"
        sb.Length |> equal 6
        sb[5] |> equal 'e'
        System.Text.StringBuilder().Append(n).ToString() |> equal ""
        System.Text.StringBuilder().Append(n).Length |> equal 0

#if FABLE_COMPILER
    testCase "StringBuilder.Append converts a value that is not a string at run time" <| fun () ->
        let s: string = unbox (Fable.Core.JS.JSON.parse "5")
        let sb = System.Text.StringBuilder()
        sb.Append("a").Append(s).Append("b") |> ignore
        sb.ToString() |> equal "a5b"
        sb.Length |> equal 3
#endif

    testCase "StringBuilder.AppendFormat works" <| fun () ->
        let sb = System.Text.StringBuilder()
        sb.AppendFormat("Hello{0}World{1}", " ", "!") |> ignore
        sb.ToString() |> equal "Hello World!"

    testCase "StringBuilder.AppendFormat with provider works" <| fun () ->
        let sb = System.Text.StringBuilder()
        sb.AppendFormat(CultureInfo.InvariantCulture, "Hello{0}World{1}", " ", "!") |> ignore
        sb.ToString() |> equal "Hello World!"

    testCase "StringBuilder.Chars works" <| fun () ->
        let sb = System.Text.StringBuilder()
                            .Append("abc")
                            .Append("def")
        sb.Chars(0) |> equal 'a'
        sb.Chars(1) |> equal 'b'
        sb.Chars(2) |> equal 'c'
        sb.Chars(3) |> equal 'd'
        sb.Chars(4) |> equal 'e'
        sb.Chars(5) |> equal 'f'

    testCase "StringBuilder.Chars throws when index is out of bounds" <| fun () ->
        let sb = System.Text.StringBuilder()
                            .Append("abc")
        throwsAnyError <| fun () ->
            sb.Chars(-1) |> ignore
        throwsAnyError <| fun () ->
            sb.Chars(3) |> ignore

    testCase "StringBuilder.Replace inserts the replacement literally" <| fun () ->
        System.Text.StringBuilder("a$b").Replace("$", "$$").ToString() |> equal "a$$b"
        System.Text.StringBuilder("abc").Replace("b", Unchecked.defaultof<string>).ToString() |> equal "ac"

    testCase "StringBuilder.Replace works" <| fun () ->
        let sb = System.Text.StringBuilder()
                            .Append("abc")
                            .Append("abc")
                            .Replace('a', 'x')
                            .Replace("cx", "yz")
        sb.ToString() |> equal "xbyzbc"

    testCase "StringBuilder index getter works" <| fun () ->
        let sb = System.Text.StringBuilder()
                            .Append("abc")
        sb[1] |> equal 'b'

    testCase "StringBuilder index setter works" <| fun () ->
        let sb = System.Text.StringBuilder()
                            .Append("abc")
        sb[1] <- 'x'
        sb.ToString() |> equal "axc"
        throwsAnyError <| fun () ->
            sb[-1] <- 'y'
        throwsAnyError <| fun () ->
            sb[3] <- 'z'

    // Formatting

    testCase "kprintf works" <| fun () ->
        let f (s:string) = s + "XX"
        Printf.kprintf f "hello" |> equal "helloXX"
        Printf.kprintf f "%X" 255 |> equal "FFXX"
        Printf.kprintf f "%.2f %g" 0.5468989 5. |> equal "0.55 5XX"

    testCase "kprintf works indirectly" <| fun () -> // See #1204
        let lines = ResizeArray<string>()
        let linef fmt = Printf.ksprintf lines.Add fmt // broken
        linef "open %s" "Foo"
        lines |> Seq.toList |> equal ["open Foo"]

    testCase "kbprintf works" <| fun () ->
        let sb = System.Text.StringBuilder()
        let mutable i = 0
        let f () = i <- i + 1
        Printf.kbprintf f sb "Hello"
        Printf.kbprintf f sb " %s!" "world"
        i |> equal 2
        sb.ToString() |> equal "Hello world!"

    testCase "ksprintf curries correctly" <| fun () ->
        let append (a: string) b = a + b
        let step1 = Printf.ksprintf append "%d"
        let step2 = step1 42
        let result = step2 "The answer is: "
        result |> equal "42The answer is: "

    testCase "bprintf works" <| fun () ->
        let sb = System.Text.StringBuilder(10)
        Printf.bprintf sb "Hello"
        Printf.bprintf sb " %s!" "world"
        sb.ToString() |> equal "Hello world!"

    testCase "sprintf works" <| fun () ->
        // Immediately applied
        sprintf "%.2f %g" 0.5468989 5.
        |> equal "0.55 5"
        // Curried
        let printer = sprintf "Hi %s, good %s!"
        let printer = printer "Alfonso"
        printer "morning" |> equal "Hi Alfonso, good morning!"
        printer "evening" |> equal "Hi Alfonso, good evening!"

    testCase "sprintf works II" <| fun () ->
        let printer2 = sprintf "Hi %s, good %s%s" "Maxime"
        let printer2 = printer2 "afternoon"
        printer2 "?" |> equal "Hi Maxime, good afternoon?"

    testCase "sprintf with different decimal digits works" <| fun () -> // See #1932
        sprintf "Percent: %.0f%%" 5.0 |> equal "Percent: 5%"
        sprintf "Percent: %.2f%%" 5. |> equal "Percent: 5.00%"
        sprintf "Percent: %.1f%%" 5.24 |> equal "Percent: 5.2%"
        sprintf "Percent: %.2f%%" 5.268 |> equal "Percent: 5.27%"
        sprintf "Percent: %f%%" 5.67 |> equal "Percent: 5.670000%"

    testCase "sprintf displays sign correctly" <| fun () -> // See #1937
        sprintf "%i" 1 |> equal "1"
        sprintf "%d" 1 |> equal "1"
        sprintf "%d" 1L |> equal "1"
        sprintf "%.2f" 1. |> equal "1.00"
        sprintf "%i" -1 |> equal "-1"
        sprintf "%d" -1 |> equal "-1"
        sprintf "%d" -1L |> equal "-1"
        sprintf "%.2f" -1. |> equal "-1.00"

    testCase "format string can use and compose string literals" <| fun () ->
        let renderedCoordinates = sprintf formatCoordinateBody 0.25 0.75
        let renderedText = sprintf fullFormat 0.25 0.75

        equal "(0.250000,0.750000)" renderedCoordinates
        equal "Person at coordinates(0.250000,0.750000)" renderedText

    testCase "Print.sprintf works" <| fun () -> // See #1216
        let res = Printf.sprintf "%s" "abc"
        equal "res: abc" ("res: " + res)

    testCase "sprintf without arguments works" <| fun () ->
        sprintf "hello" |> equal "hello"

    testCase "sprintf \"%s\" prints null as empty" <| fun () -> // See #5162
        let n: string = null
        sprintf "%s" n |> equal ""
        sprintf "a%sb" n |> equal "ab"
        sprintf "[%5s]" n |> equal "[     ]"
        sprintf "[%-5s]" n |> equal "[     ]"
        (try failwithf "x%sy" n with e -> e.Message) |> equal "xy"

    testCase "input of print format can be retrieved" <| fun () ->
        let pathScan (pf:PrintfFormat<_,_,_,_,'t>) =
            let formatStr = pf.Value
            formatStr

        equal "/hello/%s" (pathScan "/hello/%s")

    testCase "input of interpolated print format can be retrieved" <| fun () -> // See #3969
        let f (fmt: Printf.StringFormat<string>) = fmt.Value, sprintf fmt
        let x, s = 42, "z"
        f $"wow %d{x}" |> equal ("wow %d%P()", "wow 42")
        f $"a %d{x} b %s{s} c {x + 1}" |> equal ("a %d%P() b %s%P() c %P()", "a 42 b z c 43")

    testCase "ksprintf and kprintf work with interpolated strings" <| fun () -> // See #3969
        let x = 3
        Printf.ksprintf (fun s -> s + "!") $"ks %d{x} {x + 1}" |> equal "ks 3 4!"
        Printf.kprintf (fun s -> s + "?") $"kp {x}" |> equal "kp 3?"

    testCase "sprintf with escaped percent symbols works" <| fun () -> // See #195
        let r, r1, r2 = "Ratio", 0.213849, 0.799898
        sprintf "%s1: %.2f%% %s2: %.2f%%" r (r1*100.) r (r2*100.)
        |> equal "Ratio1: 21.38% Ratio2: 79.99%"

    testCase "sprintf with percent symbols in arguments works" <| fun () -> // See #329
        let same s = sprintf "%s" s |> equal s
        same "%"
        same "%%"
        same "%%%"
        same "%%%%"
        same "% %"
        same "%% %%"
        same "%% % % %%"

    testCase "Fix #2398: Exception when two successive string format placeholders and value of first one ends in `%`" <| fun () ->
        sprintf "%c%s" '%' "text" |> equal "%text"

    // See https://github.com/fable-compiler/Fable/issues/4732
    testCase "sprintf \"%A\" quotes strings" <| fun () ->
        sprintf "%A" "test" |> equal "\"test\""
        sprintf "%A" "" |> equal "\"\""
        // %O and %s don't quote a bare string
        sprintf "%O" "test" |> equal "test"
        sprintf "%s" "test" |> equal "test"

    // See https://github.com/fable-compiler/Fable/issues/4732
    testCase "sprintf \"%A\" wraps strings without escaping" <| fun () ->
        // F#'s %A only wraps a string in quotes; it does NOT escape embedded
        // double-quotes, backslashes, or control characters (verified on .NET).
        sprintf "%A" "a\"b" |> equal "\"a\"b\""
        sprintf "%A" "a\\b" |> equal "\"a\\b\""
        sprintf "%A" "a\nb" |> equal "\"a\nb\""
        sprintf "%A" "a\tb" |> equal "\"a\tb\""
        // Same behavior when the string is nested inside a container
        sprintf "%A" [ "a\"b" ] |> equal "[\"a\"b\"]"

    testCase "Unions with sprintf %A" <| fun () ->
        Bar(1,5) |> sprintf "%A" |> equal "Bar (1, 5)"
        Foo1 4.5 |> sprintf "%A" |> equal "Foo1 4.5"
        Foo4 Foo3 |> sprintf "%A" |> equal "Foo4 Foo3"
        Foo4(Foo1 4.5) |> sprintf "%A" |> equal "Foo4 (Foo1 4.5)"
        Foo3 |> sprintf "%A" |> equal "Foo3"

    testCase "Unions with string operator" <| fun () ->
        Bar(1,5) |> string |> equal "Bar (1, 5)"
        Foo1 4.5 |> string |> equal "Foo1 4.5"
        Foo4 Foo3 |> string |> equal "Foo4 Foo3"
        Foo4(Foo1 4.5) |>string |> equal "Foo4 (Foo1 4.5)"
        Foo3 |> string |> equal "Foo3"

    testCase "sprintf \"%O\" with overloaded string works" <| fun () ->
        let o = Test(5)
        sprintf "%O" o |> equal "10"

    testCase "sprintf \"%A\" with overloaded string works" <| fun () ->
        let o = Test(5)
        (sprintf "%A" o).Replace("\"", "") |> equal "10"

#if FABLE_COMPILER
    testCase "sprintf \"%A\" with circular references doesn't crash" <| fun () -> // See #338
        let o = obj()
        o?self <- o
        sprintf "%A" o |> ignore
#endif

    testCase "string interpolation works" <| fun () ->
        let name = "Phillip"
        let age = 29
        sprintf $"Name: %s{name}, Age: %i{age}"
        |> equal "Name: Phillip, Age: 29"

    testCase "string interpolation works with inline expressions" <| fun () ->
        $"I think {3.0 + 0.14} is close to %.8f{Math.PI}!".Replace(",", ".")
        |> equal "I think 3.14 is close to 3.14159265!"

    testCase "string interpolation works with .NET format specifiers" <| fun () -> // See Fable.Python #36
        let i = 123
        $"{i:X4}" |> equal "007B"
        $"{i:x4}" |> equal "007b"
        $"{i:D5}" |> equal "00123"
        $"{5:B}" |> equal "101"
        $"\\u{i:X4}" |> equal "\\u007B"
        $"{3.14159:F2}" |> equal "3.14"

    testCase "string interpolation works with alignment" <| fun () ->
        let i = 123
        $"[{i,6}]" |> equal "[   123]"
        $"[{i,-6}]" |> equal "[123   ]"
        $"[{i,6:X4}]" |> equal "[  007B]"
        $"[{i,-6:X4}]" |> equal "[007B  ]"

    testCase "string interpolation works with anonymous records" <| fun () ->
        let person =
            {|
                Name = "John"
                Surname = "Doe"
                Age = 32
                Country = "The United Kingdom"
            |}
        $"Hi! My name is %s{person.Name} %s{person.Surname.ToUpper()}. I'm %i{person.Age} years old and I'm from %s{person.Country}!"
        |> equal "Hi! My name is John DOE. I'm 32 years old and I'm from The United Kingdom!"

    testCase "Printf %A works with anonymous records" <| fun () -> // See #4029
        let person  = {| FirstName = "John"; LastName = "Doe" |}
        sprintf "%A" person
        |> equal "{| FirstName = \"John\"\n   LastName = \"Doe\" |}"
        string {| A = 1 |} |> equal "{| A = 1 |}"
        $"{person}" |> equal "{| FirstName = \"John\"\n   LastName = \"Doe\" |}"

    testCase "Interpolated strings keep empty lines" <| fun () ->
        let s1 = $"""1


    {1+1}


3"""
        let s2 = """1


    2


3"""
        equal s1 s2
        equal s1.Length s2.Length
        equal 13 s1.Length

    testCase "Can use backslash is interpolated strings" <| fun () ->
        $"\n{1+1}\n" |> equal """
2
"""

    testCase "Backslash is escaped in interpolated strings" <| fun () -> // See #2649
        $"\\" |> equal @"\"
        $"\\".Length |> equal 1
        $@"\" |> equal @"\"
        $@"\".Length |> equal 1
        @$"\" |> equal @"\"
        @$"\".Length |> equal 1
        $"\\{4}" |> equal @"\4"
        $"\\{4}".Length |> equal 2
        $@"\{4}" |> equal @"\4"
        $@"\{4}".Length |> equal 2
        @$"\{4}" |> equal @"\4"
        @$"\{4}".Length |> equal 2

    testCase "%O in interpolated strings works recursively" <| fun () -> // See #3078
        let b = B()
        $"b=(%O{b})" |> equal "b=(a=6)"
        $"%O{b}%O{b}" |> equal "a=7a=8"

    testCase "Extended string interpolation syntax" <| fun () ->
        let classAttr = "item-panel"
        let cssNew = $$""".{{classAttr}}:hover {background-color: #eee;}"""
        cssNew |> equal ".item-panel:hover {background-color: #eee;}"

    testCase "sprintf \"%A\" with lists works" <| fun () ->
        let xs = ["Hi"; "Hello"; "Hola"]
        sprintf "%A" xs |> equal "[\"Hi\"; \"Hello\"; \"Hola\"]"

    testCase "sprintf \"%A\" with nested lists works" <| fun () ->
        let xs = [["Hi"]; ["Hello"]; ["Hola"]]
        sprintf "%A" xs |> equal "[[\"Hi\"]; [\"Hello\"]; [\"Hola\"]]"

    testCase "sprintf \"%A\" with sequences works" <| fun () ->
        let xs = seq { "Hi"; "Hello"; "Hola" }
        sprintf "%A" xs |> containsInOrder ["Hi"; "Hello"; "Hola"] |> equal true

    testCase "Storing result of Seq.tail and printing the result several times works. Related to #1996" <| fun () ->
        let tweets = seq { "Hi"; "Hello"; "Hola" }
        let tweetsTailR: seq<string> = tweets |> Seq.tail

        let a = sprintf "%A" (tweetsTailR)
        let b = sprintf "%A" (tweetsTailR)

        containsInOrder ["Hello"; "Hola"] a |> equal true
        containsInOrder ["Hello"; "Hola"] b |> equal true

    testCase "sprintf \"%o\" works" <| fun () ->
        sprintf "%o" 8 |> equal "10"
        sprintf "%o" 0 |> equal "0"
        sprintf "%o" -1 |> equal "37777777777"
        sprintf "%o" -8 |> equal "37777777770"
        sprintf "%o" (1 <<< 31) |> equal "20000000000"
        sprintf "%o" 255uy |> equal "377"
        sprintf "%o" 65535us |> equal "177777"
        sprintf "%o" 4095L |> equal "7777"
        sprintf "%o" -1L |> equal "1777777777777777777777"
        sprintf "%o" 18446744073709551615UL |> equal "1777777777777777777777"

    testCase "sprintf \"%o\" padding and flags work" <| fun () ->
        sprintf "%5o|%-5o|%05o" 8 8 8 |> equal "   10|10   |00010"
        sprintf "%+o|% o|%+05o" 8 8 8 |> equal "+10| 10|+0010"
        sprintf "%+o" -1 |> equal "+37777777777"

    testCase "interpolated \"%o\" works" <| fun () ->
        $"%o{-1}|%o{8}|%5o{8}" |> equal "37777777777|10|   10"

    testCase "sprintf \"%x\" sign flags work" <| fun () ->
        sprintf "%+x|% x|%+X" 8 8 255 |> equal "+8| 8|+FF"
        sprintf "%+x" -1 |> equal "+ffffffff"

    testCase "sprintf \"%X\" works" <| fun () ->
        //These should all be the Native JS Versions (except int64 / uint64)
        //See #1530 for more information.

        sprintf "255: %X" 255 |> equal "255: FF"
        sprintf "255: %x" 255 |> equal "255: ff"
        sprintf "-255: %X" -255 |> equal "-255: FFFFFF01"
        sprintf "4095L: %X" 4095L |> equal "4095L: FFF"
        sprintf "-4095L: %X" -4095L |> equal "-4095L: FFFFFFFFFFFFF001"
        sprintf "1 <<< 31: %x" (1 <<< 31) |> equal "1 <<< 31: 80000000"
        sprintf "1u <<< 31: %x" (1u <<< 31) |> equal "1u <<< 31: 80000000"
        sprintf "2147483649L: %x" 2147483649L |> equal "2147483649L: 80000001"
        sprintf "2147483650uL: %x" 2147483650uL |> equal "2147483650uL: 80000002"
        sprintf "1L <<< 63: %x" (1L <<< 63) |> equal "1L <<< 63: 8000000000000000"
        sprintf "1uL <<< 63: %x" (1uL <<< 63) |> equal "1uL <<< 63: 8000000000000000"

    testCase "sprintf integers with sign and padding works" <| fun () -> // See #1931
        sprintf "%+04i" 1 |> equal "+001"
        sprintf "%+04i" -1 |> equal "-001"
        sprintf "%5d" -5 |> equal "   -5"
        sprintf "%5d" -5L |> equal "   -5"
        sprintf "%- 4i" 5 |> equal " 5  "

    testCase "parameterized padding works" <| fun () -> // See #2336
        sprintf "[%*s][%*s]" 6 "Hello" 5 "Foo"
        |> equal "[ Hello][  Foo]"

    testCase "String.Format should fail if there are less arguments than placeholders" <| fun () -> // See #2768
        throwsAnyError <| fun () -> String.Format ("Hello {0}", args = Array.empty)

    testCase "String.Format treats null arguments as empty" <| fun () -> // See #5162
        let n: string = null
        let o: obj = null
        String.Format("a{0}b", n) |> equal "ab"
        String.Format("a{0}b", o) |> equal "ab"
        String.Format("[{0,3}]", n) |> equal "[   ]"

    testCase "String.Format combining padding and zeroes pattern works" <| fun () ->
        String.Format(CultureInfo.InvariantCulture, "{0:++0.00++}", -5000.5657) |> equal "-++5000.57++"
        String.Format(CultureInfo.InvariantCulture, "{0:000.00}foo", 5) |> equal "005.00foo"
        String.Format(CultureInfo.InvariantCulture, "{0,-8:000.00}foo", 12.456) |> equal "012.46  foo"

    testCase "String.Format {0:x} works" <| fun () ->
        //See above comment on expected values
        String.Format(CultureInfo.InvariantCulture, "255: {0:X}", 255) |> equal "255: FF"
        String.Format(CultureInfo.InvariantCulture, "255: {0:x}", 255) |> equal "255: ff"
        String.Format(CultureInfo.InvariantCulture, "-255: {0:X}", -255) |> equal "-255: FFFFFF01"
        String.Format(CultureInfo.InvariantCulture, "4095L: {0:X}", 4095L) |> equal "4095L: FFF"
        String.Format(CultureInfo.InvariantCulture, "-4095L: {0:X}", -4095L) |> equal "-4095L: FFFFFFFFFFFFF001"
        String.Format(CultureInfo.InvariantCulture, "1 <<< 31: {0:x}", (1 <<< 31)) |> equal "1 <<< 31: 80000000"
        String.Format(CultureInfo.InvariantCulture, "1u <<< 31: {0:x}", (1u <<< 31)) |> equal "1u <<< 31: 80000000"
        String.Format(CultureInfo.InvariantCulture, "2147483649L: {0:x}", 2147483649L) |> equal "2147483649L: 80000001"
        String.Format(CultureInfo.InvariantCulture, "2147483650uL: {0:x}", 2147483650uL) |> equal "2147483650uL: 80000002"
        String.Format(CultureInfo.InvariantCulture, "1L <<< 63: {0:x}", (1L <<< 63)) |> equal "1L <<< 63: 8000000000000000"
        String.Format(CultureInfo.InvariantCulture, "1uL <<< 63: {0:x}", (1uL <<< 63)) |> equal "1uL <<< 63: 8000000000000000"

    testCase "String.Format {0:x} with precision works" <| fun () ->
        String.Format(CultureInfo.InvariantCulture, "#{0:X3}", 0xC149D) |> equal "#C149D"
        String.Format(CultureInfo.InvariantCulture, "#{0:X6}", 0xC149D) |> equal "#0C149D"

    testCase "String.Format works with thousands separator" <| fun () ->
        String.Format(CultureInfo.InvariantCulture, "{0}", 12343235354.6547757) |> equal "12343235354.654776"
        String.Format(CultureInfo.InvariantCulture, "{0:#,##.000}", 12343235354.6547757) |> equal "12,343,235,354.655"
        String.Format(CultureInfo.InvariantCulture, "{0:#,##.000}", 12343235354.6547757M) |> equal "12,343,235,354.655"
        String.Format(CultureInfo.InvariantCulture, "{0:#,##.00}", 123.456) |> equal "123.46"
        String.Format(CultureInfo.InvariantCulture, "{0:#,##.00}", 123.456M) |> equal "123.46"
        String.Format(CultureInfo.InvariantCulture, "{0:#,##.00}", 123438192123.456M) |> equal "123,438,192,123.46"
        String.Format(CultureInfo.InvariantCulture, "{0:#,##}", 1.456M) |> equal "1"
        String.Format(CultureInfo.InvariantCulture, "{0:0,0}", 1.456M) |> equal "01"

    testCase "String.Format can omit decimal digits" <| fun () ->
        String.Format(CultureInfo.InvariantCulture, "{0:#,##}", 12343235354.6547757) |> equal "12,343,235,355"
        String.Format(CultureInfo.InvariantCulture, "{0:0,00}", 12343235354.6547757) |> equal "12,343,235,355"
        String.Format(CultureInfo.InvariantCulture, "{0:0,00}", 12343235354.) |> equal "12,343,235,354"
        String.Format(CultureInfo.InvariantCulture, "{0:#}", 12343235354.) |> equal "12343235354"
        String.Format(CultureInfo.InvariantCulture, "{0:0}", 12343235354.) |> equal "12343235354"

        String.Format(CultureInfo.InvariantCulture, "{0:#,#}", 12343235354.6547757M) |> equal "12,343,235,355"
        String.Format(CultureInfo.InvariantCulture, "{0:0,0}", 12343235354.6547757M) |> equal "12,343,235,355"

        String.Format(CultureInfo.InvariantCulture, "{0:0,0}", 1234323535) |> equal "1,234,323,535"
        String.Format(CultureInfo.InvariantCulture, "{0:#}", 1234323535) |> equal "1234323535"
        String.Format(CultureInfo.InvariantCulture, "{0:0}", 1234323535) |> equal "1234323535"

        String.Format(CultureInfo.InvariantCulture, "{0:0,0}", 12343235354M) |> equal "12,343,235,354"
        String.Format(CultureInfo.InvariantCulture, "{0:0,0}", 343235354M) |> equal "343,235,354"
        String.Format(CultureInfo.InvariantCulture, "{0:#}", 12343235354M) |> equal "12343235354"
        String.Format(CultureInfo.InvariantCulture, "{0:0}", 12343235354M) |> equal "12343235354"

    testCase "String.Format works with N format specifier" <| fun () -> // See #2582
        String.Format(CultureInfo.InvariantCulture, "{0:N0}", 1000) |> equal "1,000"
        String.Format(CultureInfo.InvariantCulture, "{0:N0}", 12345678) |> equal "12,345,678"
        String.Format(CultureInfo.InvariantCulture, "{0:N0}", -1000) |> equal "-1,000"
        String.Format(CultureInfo.InvariantCulture, "{0:N2}", 1000) |> equal "1,000.00"
        String.Format(CultureInfo.InvariantCulture, "{0:N}", 1000) |> equal "1,000.00"
        (1000).ToString("N0") |> equal "1,000"
        (1000).ToString("N2") |> equal "1,000.00"

    testCase "String.Format trims trailing zeroes when using # placeholder" <| fun () -> // Fix #2950
        String.Format(CultureInfo.InvariantCulture, "{0:######,###.000####}", -6789.5688) |> equal "-6,789.5688"
        String.Format(CultureInfo.InvariantCulture, "{0:######,###.000####}", 6789.5688) |> equal "6,789.5688"
        String.Format(CultureInfo.InvariantCulture, "{0:0######,###.000####0}", -6789.5688) |> equal "-0,000,006,789.56880000"
        String.Format(CultureInfo.InvariantCulture, "{0:0######,###.000####0}", 6789.5688) |> equal "0,000,006,789.56880000"

    testCase "C and P format specifiers work with zero precision" <| fun () -> // See #2582
        String.Format(CultureInfo.InvariantCulture, "{0:C0}", 1000) |> equal "¤1,000"
        String.Format(CultureInfo.InvariantCulture, "{0:C0}", -1000) |> equal "(¤1,000)"
        String.Format(CultureInfo.InvariantCulture, "{0:P0}", 0.5) |> equal "50 %"
        String.Format(CultureInfo.InvariantCulture, "{0:P2}", 0.1234) |> equal "12.34 %"
        String.Format(CultureInfo.InvariantCulture, "{0:C2}", 1000) |> equal "¤1,000.00"

    testCase "sprintf rounds exact midpoints of floats to even" <| fun () -> // See #5202
        sprintf "%.2f" 0.125 |> equal "0.12"
        sprintf "%.0f" 2.5 |> equal "2"
        sprintf "%.0f" 0.5 |> equal "0"
        sprintf "%.0f" 1.5 |> equal "2"
        sprintf "%.0f" -2.5 |> equal "-2"
        sprintf "%.0f" -0.5 |> equal "-0"
        sprintf "%.0f" 2.5f |> equal "2"
        sprintf "%.2g" 0.125 |> equal "0.12"
        sprintf "%.2f" 1.005 |> equal "1.00"
        sprintf "%.2f" 0.375 |> equal "0.38"
        sprintf "%.1f" 0.05 |> equal "0.1"
        sprintf "%.0f" 2.5m |> equal "3"
        sprintf "%.2f" 0.125m |> equal "0.13"

    testCase "sprintf float formats match .NET" <| fun () -> // See #5281
        sprintf "%e" 3.0 |> equal "3.000000e+000"
        sprintf "%E" 3.0 |> equal "3.000000E+000"
        sprintf "%.2e" -1.5e301 |> equal "-1.50e+301"
        sprintf "%.4e" -0.0 |> equal "-0.0000e+000"
        sprintf "%015.2e" -1.5 |> equal "-000001.50e+000"
        sprintf "%g" 1234567.0 |> equal "1.23457e+06"
        sprintf "%G" 0.00001 |> equal "1E-05"
        sprintf "%g" 0.0001 |> equal "0.0001"
        sprintf "%g" 0.1f |> equal "0.1"
        sprintf "%g" -0.0 |> equal "-0"
        sprintf "%.2g" 1e301 |> equal "1e+301"
        sprintf "%.2g" 100.0 |> equal "1e+02"
        sprintf "%.8g" 0.0 |> equal "0"
        sprintf "%.0g" 2.5 |> equal "2.5"
        sprintf "%f" -0.0 |> equal "-0.000000"
        sprintf "%.0f" 1e21 |> equal "1000000000000000000000"
        sprintf "%.1f" -1e22 |> equal "-10000000000000000000000.0"
        sprintf "%e" 1234567.891m |> equal "1.234568e+006"
        sprintf "%g" 1234567.891m |> equal "1.23457e+06"
        sprintf "%g" 1.50m |> equal "1.5"
        sprintf "%.0g" 2.5m |> equal "2.5"

    testCase "sprintf keeps the sign of negative zero with flags and padding" <| fun () ->
        let nz = negativeZero ()
        sprintf "%f" nz |> equal "-0.000000"
        sprintf "%F" nz |> equal "-0.000000"
        sprintf "%.2f" nz |> equal "-0.00"
        sprintf "%.0f" nz |> equal "-0"
        sprintf "%g" nz |> equal "-0"
        sprintf "%e" nz |> equal "-0.000000e+000"
        sprintf "%O" nz |> equal "-0"
        sprintf "%8.2f|%-8.2f|" nz nz |> equal "   -0.00|-0.00   |"
        sprintf "%*.2f" 8 nz |> equal "   -0.00"
        sprintf "%0*.2f" 8 nz |> equal "-0000.00"
        sprintf "%+.1f|% .1f|%08.2f" nz nz nz |> equal "-0.0|-0.0|-0000.00"
        sprintf "%+e|% g|%+08g" nz nz nz |> equal "-0.000000e+000|-0|-0000000"
        sprintf "%0-8.2f|" nz |> equal "-0.00000|"
        sprintf "%+.2f|%08.2f" -0.001 -0.001 |> equal "-0.00|-0000.00"
        sprintf "%.2f" (negativeZeroSingle ()) |> equal "-0.00"
        sprintf "%+.2f|%g" (negativeZeroSingle ()) (negativeZeroSingle ()) |> equal "-0.00|-0"
        $"%.2f{nz}" |> equal "-0.00"
        $"%+.2f{nz}" |> equal "-0.00"
        sprintf "%f" 0.0 |> equal "0.000000"
        sprintf "%+.1f" 0.0 |> equal "+0.0"
        sprintf "%.2f" -0.0m |> equal "0.00"
        sprintf "%+.2f|%g|%e" -0.0m -0.0m -0.0m |> equal "+0.00|0|0.000000e+000"
        sprintf "%d|%+d|%i" -0 -0 (int nz) |> equal "0|+0|0"

    testCase "sprintf float formats pad with zeros on the right for the 0 and - flags" <| fun () ->
        sprintf "%0-8.3g" 1e-4 |> equal "0.000100"
        sprintf "%0-8.0e" 1.0 |> equal "1e+00000"
        sprintf "%0-12.1E" 1.5 |> equal "1.5E+0000000"
        sprintf "%0-8.2f" 1.5 |> equal "1.500000"
        sprintf "%0-8.2f" -1.5 |> equal "-1.50000"
        sprintf "%0-+8.2f" 1.5 |> equal "+1.50000"
        sprintf "%-08.0f" 3.0 |> equal "30000000"
        sprintf "%0-*.2f" 8 1.5 |> equal "1.500000"
        sprintf "%0-8g" 1.5 |> equal "1.500000"
        sprintf "%0-8g" 1e-10 |> equal "1e-10000"
        sprintf "%0-8g" 3.0 |> equal "3       "
        sprintf "%0-8g" nan |> equal "NaN     "
        sprintf "%0-8.2f" 1.5f |> equal "1.500000"
        sprintf "%0-8.2f" 1.5m |> equal "1.500000"
        sprintf "%0-8g" 3.00m |> equal "3       "
        sprintf "%0-8M" 1.5m |> equal "1.500000"
        sprintf "%0-8M" -0.125m |> equal "-0.12500"
        sprintf "%0-+8M" 1.5m |> equal "+1.50000"
        sprintf "%0-8M" 3m |> equal "3       "
        sprintf "%0-8M" 3.0m |> equal "3.0     "
        sprintf "%08M" 1.5m |> equal "000001.5"
        sprintf "%0-8d" 42 |> equal "42      "
        sprintf "%0-8x" 255 |> equal "ff      "
        sprintf "%-8.2f|%08.2f" 1.5 1.5 |> equal "1.50    |00001.50"

    testCase "sprintf decimal formats match .NET" <| fun () ->
        sprintf "%g" 0.00001234m |> equal "1.234e-05"
        sprintf "%G" 0.00001m |> equal "1E-05"
        sprintf "%g" 0.0001m |> equal "0.0001"
        sprintf "%.3g" 0.00001234m |> equal "1.23e-05"
        sprintf "%.2g" 100m |> equal "1e+02"
        sprintf "%.0g" 1.50m |> equal "1.5"
        sprintf "%.0g" 0.00001m |> equal "1e-05"
        sprintf "%.0g" 79228162514264337593543950335m |> equal "79228162514264337593543950335"
        sprintf "%.0e" 999999.5m |> equal "1e+006"
        sprintf "%.2e" 9.999m |> equal "1.00e+001"
        sprintf "%.0f" -0.125m |> equal "0"
        sprintf "%.2f" -0.001m |> equal "0.00"
        sprintf "%+.0f" -0.125m |> equal "+0"
        sprintf "%.0f" -0.5m |> equal "-1"
        (9.999m).ToString("E2", CultureInfo.InvariantCulture) |> equal "1.00E+001"
        (9.999m).ToString("G2", CultureInfo.InvariantCulture) |> equal "10"
        (0.00001234m).ToString("G3", CultureInfo.InvariantCulture) |> equal "1.23E-05"
        (1.50m).ToString("G0", CultureInfo.InvariantCulture) |> equal "1.5"

    testCase "sprintf %g without precision digits prints the shortest digits of a float32" <| fun () ->
        sprintf "%.0g" 0.1f |> equal "0.1"
        sprintf "%.0G" 1.5e-5f |> equal "1.5E-05"
        sprintf "%.0g" 1e10f |> equal "1e+10"
        sprintf "%.0g" 123456789f |> equal "123456790"
        sprintf "%.0g" -0.0f |> equal "-0"
        sprintf "%.9g" 0.1f |> equal "0.100000001"
        sprintf "%*.0g|%.0g|%.0g" 8 0.1f (float 0.1f) 0.3f |> equal "     0.1|0.10000000149011612|0.3"
        sprintf "%d %.0g %s %-6.0g|" 1 0.1 "a" 0.1f |> equal "1 0.1 a 0.1   |"
        let format = sprintf "%+.0g"
        format 0.3f |> equal "+0.3"
        $"%.0g{0.1f}" |> equal "0.1"
        $"%8.0g{0.1f}|%.0g{float 0.1f}" |> equal "     0.1|0.10000000149011612"

    testCase "sprintf float formats have 99 digits at most" <| fun () ->
        sprintf "%.99f" 0.1 |> equal ("0.1000000000000000055511151231257827021181583404541015625" + String.replicate 44 "0")
        sprintf "%.100f" 0.1 |> equal (sprintf "%.99f" 0.1)
        sprintf "%.150e" 0.1 |> equal ("1.000000000000000055511151231257827021181583404541015625" + String.replicate 45 "0" + "e-001")
        sprintf "%.200g" 0.1 |> equal "0.1000000000000000055511151231257827021181583404541015625"
        sprintf "%.101f" 0.5f |> equal ("0.5" + String.replicate 98 "0")
        sprintf "%.100f" 0.1m |> equal ("0.1" + String.replicate 98 "0")
        sprintf "%.150e" 0.1m |> equal ("1." + String.replicate 99 "0" + "e-001")
        sprintf "%.200g" 0.1m |> equal "0.1"

    testCase "sprintf gives NaN and infinity no sign prefix and no zero padding" <| fun () ->
        sprintf "%+f" nan |> equal "NaN"
        sprintf "% g" infinity |> equal "Infinity"
        sprintf "%+e" -infinity |> equal "-Infinity"
        sprintf "%08.2f" nan |> equal "     NaN"
        sprintf "%012g" -infinity |> equal "   -Infinity"
        sprintf "%+010.1f" infinityf |> equal "  Infinity"
        sprintf "%+8.1f|%-+8.1f|" nan nan |> equal "     NaN|NaN     |"
        sprintf "%+f|%08.2f" 1.5 1.5 |> equal "+1.500000|00001.50"

    testCase "sprintf prefers the + flag to the space flag" <| fun () ->
        // The F# compiler rejects a format literal with both flags
        let format (fmt: string) (value: 'T) = sprintf (Printf.StringFormat<'T -> string>(fmt)) value
        format "%+ g" 1.0 |> equal "+1"
        format "% +.2f" 1.5 |> equal "+1.50"
        format "%+ 08.2f" 1.5 |> equal "+0001.50"
        format "%+ e" -1.0 |> equal "-1.000000e+000"
        format "%+ d" 42 |> equal "+42"
        format "% +.1f" 1.5m |> equal "+1.5"
        format "% +-6d|" 42L |> equal "+42   |"
        sprintf "% g|%+g" 1.0 1.0 |> equal " 1|+1"

    testCase "sprintf %e and %g round floats that are close to their shortest digits like .NET" <| fun () ->
        sprintf "%.14e" 81186102000000000000.0 |> equal "8.11861020000000e+019"
        sprintf "%.15e" 81186102000000000000.0 |> equal "8.118610200000001e+019"
        sprintf "%.15g" 9.4557e-9 |> equal "9.4557e-09"
        sprintf "%.16g" 9.4557e-9 |> equal "9.455700000000001e-09"
        sprintf "%.15g" 5.357695 |> equal "5.357695"
        sprintf "%.17g" 5.357695 |> equal "5.3576949999999997"
        sprintf "%.13e" 6.039721192792e-311 |> equal "6.0397211927919e-311"
        sprintf "%.5e" 55897.25 |> equal "5.58972e+004"
        sprintf "%.6g" 55897.25 |> equal "55897.2"
        sprintf "%.6g" 55897.75 |> equal "55897.8"
        sprintf "%.15g" 999999999999999.0 |> equal "999999999999999"
        sprintf "%.15g" 1e15 |> equal "1e+15"
        sprintf "%.16g" 1e15 |> equal "1000000000000000"
        sprintf "%g" 0.000099999999 |> equal "0.0001"
        sprintf "%.1e" 250.0 |> equal "2.5e+002"
        sprintf "%.2g" 100.0 |> equal "1e+02"

    testCase "Standard numeric formats don't use an exponent for large floats" <| fun () -> // See #5281
        (1e21).ToString("F2", CultureInfo.InvariantCulture) |> equal "1000000000000000000000.00"
        (-1e21).ToString("F0", CultureInfo.InvariantCulture) |> equal "-1000000000000000000000"
        (1e21).ToString("N1", CultureInfo.InvariantCulture) |> equal "1,000,000,000,000,000,000,000.0"

    testCase "Standard numeric formats round exact midpoints of floats to even" <| fun () -> // See #5202
        (0.125).ToString("F2", CultureInfo.InvariantCulture) |> equal "0.12"
        (2.5).ToString("F0", CultureInfo.InvariantCulture) |> equal "2"
        (-2.5).ToString("F0", CultureInfo.InvariantCulture) |> equal "-2"
        (0.125f).ToString("F2", CultureInfo.InvariantCulture) |> equal "0.12"
        (0.125).ToString("E1", CultureInfo.InvariantCulture) |> equal "1.2E-001"
        (9.5).ToString("E0", CultureInfo.InvariantCulture) |> equal "1E+001"
        (2.5e20).ToString("E0", CultureInfo.InvariantCulture) |> equal "2E+020"
        (3.5e20).ToString("E0", CultureInfo.InvariantCulture) |> equal "4E+020"
        (0.125).ToString("P0", CultureInfo.InvariantCulture) |> equal "12 %"
        (-0.125).ToString("P0", CultureInfo.InvariantCulture) |> equal "-12 %"
        (0.00125).ToString("P1", CultureInfo.InvariantCulture) |> equal "0.1 %"
        (0.005).ToString("P0", CultureInfo.InvariantCulture) |> equal "1 %"
        (2.5).ToString("N0", CultureInfo.InvariantCulture) |> equal "2"
        (2.5).ToString("C0", CultureInfo.InvariantCulture) |> equal "¤2"
        (0.125).ToString("G2", CultureInfo.InvariantCulture) |> equal "0.12"
        String.Format(CultureInfo.InvariantCulture, "{0:F2}", 0.125) |> equal "0.12"
        (1.005).ToString("F2", CultureInfo.InvariantCulture) |> equal "1.00"
        (0.375).ToString("F2", CultureInfo.InvariantCulture) |> equal "0.38"
        (0.125).ToString("0.00", CultureInfo.InvariantCulture) |> equal "0.13"
        (2.5m).ToString("F0", CultureInfo.InvariantCulture) |> equal "3"
        (0.125m).ToString("F2", CultureInfo.InvariantCulture) |> equal "0.13"

    testCase "G format specifier trims trailing zeros without corrupting exponential notation" <| fun () ->
        (123.45).ToString("G17", CultureInfo.InvariantCulture) |> equal "123.45"
        (10000.0).ToString("G17", CultureInfo.InvariantCulture) |> equal "10000"
        (0.000222).ToString("G17", CultureInfo.InvariantCulture) |> equal "0.000222"
        (1e-10).ToString("G17", CultureInfo.InvariantCulture) |> equal "1E-10"
        (1e-10).ToString("g17", CultureInfo.InvariantCulture) |> equal "1e-10"
        (1.5e10).ToString("G17", CultureInfo.InvariantCulture) |> equal "15000000000"

    testCase "G format specifier pads exponent to at least 2 digits" <| fun () ->
        (1e-7).ToString("G2", CultureInfo.InvariantCulture) |> equal "1E-07"
        (1e7).ToString("G2", CultureInfo.InvariantCulture) |> equal "1E+07"
        (1.5e-7).ToString("G2", CultureInfo.InvariantCulture) |> equal "1.5E-07"
        (-1e-7).ToString("G2", CultureInfo.InvariantCulture) |> equal "-1E-07"
        (1e-7).ToString("g2", CultureInfo.InvariantCulture) |> equal "1e-07"

    testCase "x and X format specifiers work with no defined precision" <| fun () ->
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 0) |> equal "0"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 0u) |> equal "0"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 0l) |> equal "0"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 0UL) |> equal "0"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 0L) |> equal "0"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 1) |> equal "1"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 1u) |> equal "1"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 1l) |> equal "1"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 1UL) |> equal "1"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 1L) |> equal "1"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 8) |> equal "8"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 8u) |> equal "8"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 8l) |> equal "8"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 8UL) |> equal "8"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 8L) |> equal "8"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 15) |> equal "f"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 15) |> equal "F"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 15u) |> equal "f"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 15u) |> equal "F"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 15l) |> equal "f"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 15l) |> equal "F"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 15UL) |> equal "f"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 15UL) |> equal "F"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 15L) |> equal "f"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 15L) |> equal "F"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 16) |> equal "10"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 16u) |> equal "10"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 16l) |> equal "10"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 16UL) |> equal "10"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 16L) |> equal "10"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 26) |> equal "1a"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 26) |> equal "1A"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 26u) |> equal "1a"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 26u) |> equal "1A"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 26l) |> equal "1a"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 26l) |> equal "1A"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 26UL) |> equal "1a"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 26UL) |> equal "1A"
        String.Format(CultureInfo.InvariantCulture, "{0:x}", 26L) |> equal "1a"
        String.Format(CultureInfo.InvariantCulture, "{0:X}", 26L) |> equal "1A"

        (0).ToString("X") |> equal "0"
        (0u).ToString("X") |> equal "0"
        (0l).ToString("X") |> equal "0"
        (0UL).ToString("X") |> equal "0"
        (0L).ToString("X") |> equal "0"
        (1).ToString("X") |> equal "1"
        (1u).ToString("X") |> equal "1"
        (1l).ToString("X") |> equal "1"
        (1UL).ToString("X") |> equal "1"
        (1L).ToString("X") |> equal "1"
        (8).ToString("X") |> equal "8"
        (8u).ToString("X") |> equal "8"
        (8l).ToString("X") |> equal "8"
        (8UL).ToString("X") |> equal "8"
        (8L).ToString("X") |> equal "8"
        (15).ToString("x") |> equal "f"
        (15).ToString("X") |> equal "F"
        (15u).ToString("x") |> equal "f"
        (15u).ToString("X") |> equal "F"
        (15l).ToString("x") |> equal "f"
        (15l).ToString("X") |> equal "F"
        (15UL).ToString("x") |> equal "f"
        (15UL).ToString("X") |> equal "F"
        (15L).ToString("x") |> equal "f"
        (15L).ToString("X") |> equal "F"
        (16).ToString("X") |> equal "10"
        (16u).ToString("X") |> equal "10"
        (16l).ToString("X") |> equal "10"
        (16UL).ToString("X") |> equal "10"
        (16L).ToString("X") |> equal "10"
        (26).ToString("x") |> equal "1a"
        (26).ToString("X") |> equal "1A"
        (26u).ToString("x") |> equal "1a"
        (26u).ToString("X") |> equal "1A"
        (26l).ToString("x") |> equal "1a"
        (26l).ToString("X") |> equal "1A"
        (26UL).ToString("x") |> equal "1a"
        (26UL).ToString("X") |> equal "1A"
        (26L).ToString("x") |> equal "1a"
        (26L).ToString("X") |> equal "1A"

    testCase "ToString formatted works with decimals" <| fun () -> // See #2276
        let decimal = 78.6M
        decimal.ToString("0.000").Replace(",", ".") |> equal "78.600"

    testCase "Printf works with generic argument" <| fun () ->
        spr "bar %s" "a" |> equal "bar a"
        spr "foo %i %i" 3 5 |> equal "foo 3 5"
        let f1 = spr "foo %i %i"
        let f2 = f1 2
        f2 2 |> equal "foo 2 2"
        let f1 = spr "foo %i %i %i"
        let f2 = f1 2
        let f3 = f2 2
        f3 2 |> equal "foo 2 2 2"

    testCase "Printf in sequence is not erased" <| fun () ->
        let x = sprintf "Foo"
        let y = sprintf "B%sr" "a"
        x + y |> equal "FooBar"

    testCase "String slicing works" <| fun () ->
        let s = "cat and dog"
        sprintf "%s" s.[2..8] |> equal "t and d"
        sprintf "%s" s.[2..] |> equal "t and dog"
        sprintf "%s" s.[..8] |> equal "cat and d"

    testCase "String slices clamp the bounds like .NET" <| fun () -> // See #5164
        let s = "abc"
        s.[-1..1] |> equal "ab"
        s.[-5..] |> equal "abc"
        s.[1..5] |> equal "bc"
        s.[.. -2] |> equal ""
        s.[-3.. -2] |> equal ""
        s.[2..1] |> equal ""
        let lower, upper = -1, 1
        s.[lower..upper] |> equal "ab"

    testCase "String.Format works" <| fun () ->
        let arg1, arg2, arg3 = "F#", "Fable", "Babel"
        String.Format(CultureInfo.InvariantCulture, "{2} is to {1} what {1} is to {0}", arg1, arg2, arg3)
        |> equal "Babel is to Fable what Fable is to F#"

    testCase "String.Format with extra formatting works" <| fun () ->
        let i = 0.5466788
        let dt = DateTime(2014, 9, 26).AddMinutes(19.)
        String.Format(CultureInfo.InvariantCulture, "{0:F2} {0:P2} {1:yyyy-MM-dd HH:mm}", i, dt)
                .Replace(",", ".").Replace(" %", "%")
        |> equal "0.55 54.67% 2014-09-26 00:19"

    testCase "String.Format unescapes doubled braces" <| fun () -> // See #5163
        String.Format(CultureInfo.InvariantCulture, "{{{0}}}", 5) |> equal "{5}"
        String.Format(CultureInfo.InvariantCulture, "{{x}} {0}", 1) |> equal "{x} 1"
        String.Format(CultureInfo.InvariantCulture, "}}{{", 1) |> equal "}{"
        String.Format(CultureInfo.InvariantCulture, "{{{0:N1}}}", 2.26) |> equal "{2.3}"
        String.Format(CultureInfo.InvariantCulture, "{{{0,4}}}", 5) |> equal "{   5}"

// String.Format has to recognise the value at runtime. The default JS
// representation passes a Date for DateOnly and a number for TimeOnly and
// TimeSpan, which are indistinguishable from a DateTime and a float, so only
// .NET and the Temporal representation can format these as .NET does.
#if !FABLE_COMPILER || FABLE_COMPILER_JAVASCRIPT_TEMPORAL
    testCase "String.Format uses .NET formatting for DateOnly, TimeOnly and TimeSpan" <| fun () ->
        let d = DateOnly(2024, 1, 2)
        let t = TimeOnly(1, 2, 3)
        let ts = TimeSpan.FromHours(1.)
        String.Format(CultureInfo.InvariantCulture, "{0}", d) |> equal "01/02/2024"
        String.Format(CultureInfo.InvariantCulture, "{0:O}", d) |> equal "2024-01-02"
        String.Format(CultureInfo.InvariantCulture, "{0}", t) |> equal "01:02"
        String.Format(CultureInfo.InvariantCulture, "{0:T}", t) |> equal "01:02:03"
        String.Format(CultureInfo.InvariantCulture, "{0}", ts) |> equal "01:00:00"
        String.Format(CultureInfo.InvariantCulture, "{0:g}", ts) |> equal "1:00:00"
        String.Format(CultureInfo.InvariantCulture, "{0} {1} {2}", d, t, ts)
        |> equal "01/02/2024 01:02 01:00:00"
#endif

    testCase "Padding works" <| fun () ->
        "3.14".PadLeft(10)      |> equal "      3.14"
        "3.14".PadRight(10)     |> equal "3.14      "
        "22".PadLeft(10, '0')   |> equal "0000000022"
        "-22".PadRight(10, 'X') |> equal "-22XXXXXXX"
        "333".PadLeft(1) |> equal "333"

    testCase "Padding with sprintf works" <| fun () ->
        sprintf "%10.1f" 3.14  |> equal "       3.1"
        sprintf "%-10.1f" 3.14 |> equal "3.1       "
        sprintf "%+010i" 22    |> equal "+000000022"
        sprintf "%+0-10i" -22  |> equal "-22       "

    testCase "Padding with String.Format works" <| fun () ->
        String.Format(CultureInfo.InvariantCulture, "{0,10:F1}", 3.14)  |> equal "       3.1"
        String.Format(CultureInfo.InvariantCulture, "{0,-10:F1}", 3.14) |> equal "3.1       "
        String.Format(CultureInfo.InvariantCulture, "{0,10}", 22)       |> equal "        22"
        String.Format(CultureInfo.InvariantCulture, "{0,-10}", -22)     |> equal "-22       "

    // Conversions

    testCase "Conversion unit to string works" <| fun () ->
        string () |> equal ""

    testCase "Conversion char to int works" <| fun () ->
        equal 97 (int 'a')
        equal 'a' (char 97)

    testCase "Conversion of char literals to numbers works" <| fun () ->
        equal -1y (sbyte '\u00FF')
        equal 48L (int64 '0')
        equal 48. (float '0')
        equal 48M (decimal '0')

    testCase "Conversion of char variables to numbers works" <| fun () ->
        let c = '\uFFFF'
        equal 65535 (int c)
        equal 255uy (byte c)
        equal -1y (sbyte c)
        equal -1s (int16 c)
        equal 65535L (int64 c)

    testCase "Conversion string to char works" <| fun () ->
        equal 'a' (char "a")
        equal "a" (string 'a')

    testCase "Conversion string to negative int8 works" <| fun () ->
        equal -5y (int8 "-5")
        equal "-5" (string -5y)

    testCase "Conversion string to negative int16 works" <| fun () ->
        equal -5s (int16 "-5")
        equal "-5" (string -5s)

    testCase "Conversion string to negative int32 works" <| fun () ->
        equal -5 (int32 "-5")
        equal "-5" (string -5)

    testCase "Conversion string to negative int64 works" <| fun () ->
        equal -5L (int64 "-5")
        equal "-5" (string -5L)

    testCase "Conversion string to int8 works" <| fun () ->
        equal 5y (int8 "5")
        equal "5" (string 5y)

    testCase "Conversion string to int16 works" <| fun () ->
        equal 5s (int16 "5")
        equal "5" (string 5s)

    testCase "Conversion string to int32 works" <| fun () ->
        equal 5 (int32 "5")
        equal "5" (string 5)

    testCase "Conversion string to int64 works" <| fun () ->
        equal 5L (int64 "5")
        equal "5" (string 5L)

    testCase "Conversion string to uint8 works" <| fun () ->
        equal 5uy (uint8 "5")
        equal "5" (string 5uy)

    testCase "Conversion string to uint16 works" <| fun () ->
        equal 5us (uint16 "5")
        equal "5" (string 5us)

    testCase "Conversion string to uint32 works" <| fun () ->
        equal 5u (uint32 "5")
        equal "5" (string 5u)

    testCase "Conversion string to uint64 works" <| fun () ->
        equal 5uL (uint64 "5")
        equal "5" (string 5uL)

    testCase "Conversion string to single works" <| fun () ->
        equal 5.f (float32 "5.0")
        equal -5.f (float32 "-5.0")
        (string 5.f).StartsWith("5") |> equal true
        equal 5.25f (float32 "5.25")
        (string 5.25f).StartsWith("5.25") |> equal true

    testCase "Conversion string to double works" <| fun () ->
        equal 5. (float "5.0")
        equal -5. (float "-5.0")
        (string 5.).StartsWith("5") |> equal true
        equal 5.25 (float "5.25")
        (string 5.25).StartsWith("5.25") |> equal true

    testCase "Conversion string to decimal works" <| fun () ->
        equal 5.m (decimal "5.0")
        equal -5.m (decimal "-5.0")
        (string 5.m).StartsWith("5") |> equal true
        equal 5.25m (decimal "5.25")
        (string 5.25m).StartsWith("5.25") |> equal true

    // System.String - constructors

    testCase "String.ctor(char[]) works" <| fun () ->
        System.String([|'f'; 'a'; 'b'; 'l'; 'e'|])
        |> equal "fable"

    testCase "String.ctor(char, int) works" <| fun () ->
        System.String('f', 5)
        |> equal "fffff"

    testCase "String.ctor(char[], int, int) works" <| fun () ->
        System.String([|'f'; 'a'; 'b'; 'l'; 'e'|], 1, 3)
        |> equal "abl"

    // System.String - static methods

    testCase "System.String.Equals works" <| fun () ->
        System.String.Equals("abc", "abc") |> equal true
        // TypeScript will complain if we use equality with two different literals
        let mutable a = "a" // make it mutable so Fable doesn't inline it
        System.String.Equals("ABC", a + "bc") |> equal false
        System.String.Equals("abc", a + "bd") |> equal false
        "abc".Equals("abc") |> equal true
        "ABC".Equals(a + "bc") |> equal false
        "abc".Equals(a + "bd") |> equal false
        System.String.Equals("ABC", "abc", StringComparison.Ordinal) |> equal false
        System.String.Equals("ABC", "abc", StringComparison.OrdinalIgnoreCase) |> equal true
        "ABC".Equals("abc", StringComparison.Ordinal) |> equal false
        "ABC".Equals("abc", StringComparison.OrdinalIgnoreCase) |> equal true

    testCase "String.Compare works" <| fun () ->
        "ABC".CompareTo("abc") > 0 |> equal true
        System.String.Compare("abc", "abc") |> equal 0
        System.String.Compare("ABC", "abc") |> equal 1
        System.String.Compare("abc", "abd") |> equal -1
        System.String.Compare("bbc", "abd") |> equal 1
        System.String.Compare("ABC", "abc", false) |> equal 1
        System.String.Compare("ABC", "abc", true) |> equal 0
        System.String.Compare("ABC", "abd", true) |> equal -1
        System.String.Compare("BBC", "abd", true) |> equal 1
        System.String.Compare("ABC", "abc", StringComparison.CurrentCulture) > 0 |> equal true
        System.String.Compare("ABC", "abc", StringComparison.Ordinal) < 0 |> equal true
        System.String.Compare("ABC", "abc", StringComparison.OrdinalIgnoreCase) |> equal 0
        System.String.Compare("abc", 0, "bcd", 0, 3) |> equal -1
        System.String.Compare("abc", 1, "bcd", 0, 2) |> equal 0
        System.String.Compare("ABC", 1, "bcd", 0, 2, StringComparison.CurrentCulture) > 0 |> equal true
        System.String.Compare("ABC", 1, "bcd", 0, 2, StringComparison.Ordinal) < 0 |> equal true
        System.String.Compare("ABC", 1, "bcd", 0, 2, StringComparison.OrdinalIgnoreCase) |> equal 0

    testCase "String.IsNullOrEmpty works" <| fun () ->
        let args = [("", true); (null, true); ("test", false); (" \t", false)]
        for arg in args do
                System.String.IsNullOrEmpty(fst arg)
                |> equal (snd arg)

    testCase "String.IsNullOrWhiteSpace works" <| fun () ->
        let args = [("", true); (null, true); ("test", false); (" \t", true)]
        for arg in args do
                System.String.IsNullOrWhiteSpace(fst arg)
                |> equal (snd arg)

    // System.String - instance methods

    testCase "String.Contains works" <| fun () ->
        "ABC".Contains("B") |> equal true
        "ABC".Contains("Z") |> equal false

    testCase "String.Contains with StringComparison works" <| fun () ->
        "ABC".Contains("b", StringComparison.Ordinal) |> equal false
        "ABC".Contains("b", StringComparison.OrdinalIgnoreCase) |> equal true
        "ABC".Contains("b", StringComparison.InvariantCultureIgnoreCase) |> equal true

    testCase "String.Split works" <| fun () ->
        "a b c  d".Split(' ')
        |> equal [|"a";"b";"c";"";"d"|]
        "a b c  d ".Split()
        |> equal [|"a";"b";"c";"";"d";""|]
        "a-b-c".Split()
        |> equal [|"a-b-c"|]
        "a-b-c".Split("")
        |> equal [|"a-b-c"|]
        "a\tb".Split()
        |> equal [|"a";"b"|]
        "a\nb".Split()
        |> equal [|"a";"b"|]
        "a\rb".Split()
        |> equal [|"a";"b"|]
        "a\u2003b".Split() // em space
        |> equal [|"a";"b"|]
        "a b c  d".Split(null)
        |> equal [|"a";"b";"c";"";"d"|]
        "a\tb".Split(null)
        |> equal [|"a";"b"|]
        "a\u2003b".Split(null) // em space
        |> equal [|"a";"b"|]
        let array = "a;b,c".Split(',', ';')
        "abc" = array.[0] + array.[1] + array.[2]
        |> equal true
        "a--b-c".Split([|"--"|], StringSplitOptions.None)
        |> equal [|"a";"b-c"|]
        " a-- b- c ".Split('-', 2, StringSplitOptions.None)
        |> equal [|" a"; "- b- c "|]
        "---o---o---".Split("--", StringSplitOptions.None)
        |> equal [|""; "-o"; "-o"; "-"|];

    testCase "String.Split with remove empties works" <| fun () ->
        "a b c  d ".Split([|" "|], StringSplitOptions.RemoveEmptyEntries)
        |> (=) [|"a";"b";"c";"d"|] |> equal true
        " a-- b- c ".Split("-", 2, StringSplitOptions.RemoveEmptyEntries)
        |> (=) [|" a"; " b- c "|] |> equal true
        "---o---o---".Split("--", StringSplitOptions.RemoveEmptyEntries)
        |> (=) [|"-o"; "-o"; "-"|] |> equal true
        let array = ";,a;b,c".Split([|','; ';'|], StringSplitOptions.RemoveEmptyEntries)
        "abc" = array.[0] + array.[1] + array.[2]
        |> equal true

    testCase "String.Split with count works" <| fun () ->
        let array = "a b  c d".Split ([|' '|], 2)
        equal "a" array.[0]
        equal "b  c d" array.[1]
        "a;,b,c;d".Split([|','; ';'|], 3, StringSplitOptions.RemoveEmptyEntries)
        |> (=) [|"a";"b";"c;d"|] |> equal true
        "a-b-c".Split("", System.Int32.MaxValue)
        |> (=) [|"a-b-c"|] |> equal true

    testCase "String.Split with empty works" <| fun () ->
        let array = "a b cd".Split()
        array |> equal [| "a"; "b"; "cd" |]

    testCase "String.Split with trim entries works" <| fun () ->
        " a-- b- c ".Split('-', 2, StringSplitOptions.TrimEntries)
        |> (=) [|"a"; "- b- c"|] |> equal true
        " a-- b- c ".Split('-', 3, StringSplitOptions.TrimEntries)
        |> (=) [|"a"; ""; "b- c"|] |> equal true

    testCase "String.Split with trim and remove entries works" <| fun () ->
        " a-- b- c ".Split([| "-" |], 2, StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
        |> equal [|"a"; "b- c"|]
        " a-- b- c ".Split([| '-' |], 3, StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
        |> equal  [|"a"; "b"; "c"|]

    testCase "String.Split with consecutive separators works" <| fun () ->
        "       ".Split(" ", 4,  StringSplitOptions.None)
        |> equal [|"";"";"";"    "|]
        "       ".Split(" ", 4,  StringSplitOptions.RemoveEmptyEntries)
        |> equal [||]
        "       ".Split(" ", 4,  StringSplitOptions.TrimEntries)
        |> equal [|"";"";"";""|]
        "       ".Split(" ", 4,  StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
        |> equal [||]

    testCase "String.Replace works" <| fun () ->
        "abc abc abc".Replace("abc", "d") |> equal "d d d"
        // String.Replace does not get stuck in endless loop
        "...".Replace(".", "..") |> equal "......"

    testCase "String.Replace inserts the replacement literally" <| fun () ->
        "a$b".Replace("$", "$$") |> equal "a$$b"
        "price: X".Replace("X", "$&") |> equal "price: $&"
        "abc".Replace("b", "$`") |> equal "a$`c"
        "abc".Replace("b", "$'") |> equal "a$'c"
        "abc".Replace("b", "$1") |> equal "a$1c"
        "aBc".Replace("b", "$&", StringComparison.OrdinalIgnoreCase) |> equal "a$&c"

    testCase "String.Replace with a null replacement removes the matches" <| fun () ->
        let replacement = Unchecked.defaultof<string>
        "abc".Replace("b", replacement) |> equal "ac"
        "aBc".Replace("b", replacement, StringComparison.OrdinalIgnoreCase) |> equal "ac"

    testCase "String.Replace rejects an empty or null search string" <| fun () ->
        let thrownBy (f: unit -> string) =
            try
                f () |> ignore
                "none"
            with
            | :? ArgumentNullException -> "ArgumentNullException"
            | :? ArgumentException -> "ArgumentException"
            | _ -> "other"

        let search = Unchecked.defaultof<string>
        thrownBy (fun () -> "abc".Replace("", "x")) |> equal "ArgumentException"
        thrownBy (fun () -> "".Replace("", "x")) |> equal "ArgumentException"
        thrownBy (fun () -> "abc".Replace("", "x", StringComparison.OrdinalIgnoreCase)) |> equal "ArgumentException"
        thrownBy (fun () -> "abc".Replace("", "x", StringComparison.InvariantCulture)) |> equal "ArgumentException"
        thrownBy (fun () -> "abc".Replace(search, "x")) |> equal "ArgumentNullException"
        thrownBy (fun () -> "abc".Replace(search, "x", StringComparison.Ordinal)) |> equal "ArgumentNullException"

    testCase "String.Replace with StringComparison works" <| fun () ->
        "aBc".Replace("b", "x", StringComparison.Ordinal) |> equal "aBc"
        "aBc".Replace("b", "x", StringComparison.OrdinalIgnoreCase) |> equal "axc"
        "aBc".Replace("b", "x", StringComparison.CurrentCulture) |> equal "aBc"
        "aBc".Replace("b", "x", StringComparison.CurrentCultureIgnoreCase) |> equal "axc"
        "aBc".Replace("b", "x", StringComparison.InvariantCulture) |> equal "aBc"
        "aBc".Replace("b", "x", StringComparison.InvariantCultureIgnoreCase) |> equal "axc"
        "".Replace("a", "x", StringComparison.OrdinalIgnoreCase) |> equal ""
        let replaceWith (comparison: StringComparison) = "aBc".Replace("b", "x", comparison)
        replaceWith StringComparison.OrdinalIgnoreCase |> equal "axc"

    testCase "String.Replace with ignoreCase and CultureInfo works" <| fun () ->
        "aBc".Replace("b", "x", true, CultureInfo.InvariantCulture) |> equal "axc"
        "aBc".Replace("b", "x", false, CultureInfo.InvariantCulture) |> equal "aBc"

    testCase "String.Replace with a StringComparison value works" <| fun () ->
        [ StringComparison.Ordinal; StringComparison.OrdinalIgnoreCase ]
        |> List.map (fun comparison -> "aBc".Replace("b", "x", comparison))
        |> equal [ "aBc"; "axc" ]
        [ ("b", "x", StringComparison.OrdinalIgnoreCase) ] |> List.map "aBc".Replace |> equal [ "axc" ]

    testCase "String.Replace with ignoreCase and CultureInfo evaluates every argument in order" <| fun () ->
        let log = ResizeArray<string>()
        let t (s: string) =
            log.Add s
            s
        (t "aBc").Replace(t "b", t "x", (log.Add "ic"; true), (log.Add "culture"; CultureInfo.InvariantCulture))
        |> equal "axc"
        List.ofSeq log |> equal [ "aBc"; "b"; "x"; "ic"; "culture" ]

    testCase "String.Replace with an empty search string throws the .NET message" <| fun () ->
        let messageOf (f: unit -> string) =
            try
                f () |> ignore
                "none"
            with e ->
                e.Message
        let expected = "The value cannot be an empty string. (Parameter 'oldValue')"
        messageOf (fun () -> "abc".Replace("", "x")) |> equal expected
        messageOf (fun () -> "abc".Replace("", "x", StringComparison.OrdinalIgnoreCase)) |> equal expected
        messageOf (fun () -> System.Text.StringBuilder("abc").Replace("", "x").ToString()) |> equal expected

    testCase "String.Replace with StringComparison does not rescan matches" <| fun () ->
        "aaa".Replace("aa", "b") |> equal "ba"
        "aaaa".Replace("aa", "aaa") |> equal "aaaaaa"
        "aAa".Replace("aa", "b", StringComparison.OrdinalIgnoreCase) |> equal "ba"
        "AAA".Replace("a", "aa", StringComparison.OrdinalIgnoreCase) |> equal "aaaaaa"

    testCase "String.Replace with StringComparison treats the search string literally" <| fun () ->
        "a.b*c".Replace(".", "!") |> equal "a!b*c"
        "(a)[b]\\^$|?+{}".Replace("(a)[b]\\^$|?+{}", "ok") |> equal "ok"
        "a.b".Replace("A.", "!", StringComparison.OrdinalIgnoreCase) |> equal "!b"
        "axb".Replace("A.", "!", StringComparison.OrdinalIgnoreCase) |> equal "axb"

    testCase "String.Replace with StringComparison matches UTF-16 code units" <| fun () ->
        let emoji = "\U0001F600"
        let high = string emoji[0]
        let low = string emoji[1]
        ("a" + emoji + "b").Replace(emoji, "x") |> equal "axb"
        ("a" + emoji + "b").Replace(high, "x") |> equal ("ax" + low + "b")
        ("a" + emoji + "b").Replace(low, "x") |> equal ("a" + high + "xb")
        ("a" + emoji + "b").Replace(high, "x", StringComparison.OrdinalIgnoreCase) |> equal ("ax" + low + "b")
        "\U00010400".Replace("\U00010428", "x", StringComparison.OrdinalIgnoreCase) |> equal "x"

    testCase "String comparisons that ignore case fold characters like .NET" <| fun () ->
        "K".Replace("k", "x", StringComparison.OrdinalIgnoreCase) |> equal "K"
        "Å".Replace("å", "x", StringComparison.OrdinalIgnoreCase) |> equal "Å"
        "ı".Replace("i", "x", StringComparison.OrdinalIgnoreCase) |> equal "ı"
        "ſ".Replace("s", "x", StringComparison.OrdinalIgnoreCase) |> equal "ſ"
        "ς".Replace("σ", "x", StringComparison.OrdinalIgnoreCase) |> equal "x"
        "ᾀ".Replace("ᾈ", "x", StringComparison.OrdinalIgnoreCase) |> equal "x"
        "ς".Replace("Σ", "x", true, CultureInfo.InvariantCulture) |> equal "x"
        sign (String.Compare("_", "a", StringComparison.OrdinalIgnoreCase)) |> equal 1

    testCase "Access char by index works" <| fun () ->
        let c = "abcd".[2]
        equal 'c' c
        equal 'd' (char ((int c) + 1))

    testCase "String.IndexOf char works" <| fun () ->
        "abcd".IndexOf('b') * 100 + "abcd".IndexOf('e')
        |> equal 99

    testCase "String.IndexOf char works with offset" <| fun () ->
        "abcdbc".IndexOf('b', 3)
        |> equal 4

    testCase "String.IndexOf with StringComparison" <| fun () ->
        "abcdbc".IndexOf("b", StringComparison.Ordinal)
        |> equal 1

    testCase "String.IndexOf with index and StringComparison" <| fun () ->
        "abcdbc".IndexOf("b", 3, StringComparison.Ordinal)
        |> equal 4

    testCase "String.IndexOf with OrdinalIgnoreCase StringComparison" <| fun () ->
        "ABCDBC".IndexOf("b", StringComparison.OrdinalIgnoreCase) |> equal 1
        "ABCDBC".IndexOf("b", StringComparison.Ordinal) |> equal -1
        "ABCDBC".IndexOf("b", StringComparison.InvariantCultureIgnoreCase) |> equal 1

    testCase "String.IndexOf with index and OrdinalIgnoreCase StringComparison" <| fun () ->
        "ABCDBC".IndexOf("b", 2, StringComparison.OrdinalIgnoreCase) |> equal 4
        "ABCDBC".IndexOf("b", 2, StringComparison.Ordinal) |> equal -1

    testCase "String.LastIndexOf char works" <| fun () ->
        "abcdbc".LastIndexOf('b') * 100 + "abcd".LastIndexOf('e')
        |> equal 399

    testCase "String.LastIndexOf char works with offset" <| fun () ->
        "abcdbcebc".LastIndexOf('b', 3)
        |> equal 1

    testCase "String.LastIndexOf with StringComparison" <| fun () ->
        "abcdbc".LastIndexOf("b", StringComparison.Ordinal)
        |> equal 4

    testCase "String.LastIndexOf with OrdinalIgnoreCase StringComparison" <| fun () ->
        "ABCDBC".LastIndexOf("b", StringComparison.OrdinalIgnoreCase) |> equal 4
        "ABCDBC".LastIndexOf("b", StringComparison.Ordinal) |> equal -1
        "ABCDBC".LastIndexOf("b", StringComparison.InvariantCultureIgnoreCase) |> equal 4

    testCase "String.LastIndexOf with index and OrdinalIgnoreCase StringComparison" <| fun () ->
        "ABCDBC".LastIndexOf("b", 3, StringComparison.OrdinalIgnoreCase) |> equal 1
        "ABCDBC".LastIndexOf("b", 3, StringComparison.Ordinal) |> equal -1

    testCase "String.LastIndexOf with index and StringComparison" <| fun () ->
        "abcdbc".LastIndexOf("b", 3, StringComparison.Ordinal)
        |> equal 1

    testCase "String.IndexOf works" <| fun () ->
        "abcd".IndexOf("bc") * 100 + "abcd".IndexOf("bd")
        |> equal 99

    testCase "String.IndexOf works with offset" <| fun () ->
        "abcdbc".IndexOf("bc", 3)
        |> equal 4

    testCase "String.LastIndexOf works" <| fun () ->
        "abcdbc".LastIndexOf("bc") * 100 + "abcd".LastIndexOf("bd")
        |> equal 399

    testCase "String.LastIndexOf works with offset" <| fun () ->
        "abcdbcebc".LastIndexOf("bc", 3)
        |> equal 1

    testCase "String.IndexOfAny works" <| fun () ->
        "abcdbcebc".IndexOfAny([|'b'|]) |> equal 1
        "abcdbcebc".IndexOfAny([|'b'|], 2) |> equal 4
        "abcdbcebc".IndexOfAny([|'b'|], 2, 2) |> equal -1
        "abcdbcebc".IndexOfAny([|'f';'e'|]) |> equal 6
        "abcdbcebc".IndexOfAny([|'f';'e'|], 2) |> equal 6
        "abcdbcebc".IndexOfAny([|'f';'e'|], 2, 4) |> equal -1
        "abcdbcebc".IndexOfAny([|'c';'b'|]) |> equal 1

    // testCase "String.StartsWith char works" <| fun () ->
    //     "abcd".StartsWith('a') |> equal true
    //     "abcd".StartsWith('d') |> equal false

    // testCase "String.EndsWith char works" <| fun () ->
    //     "abcd".EndsWith('a') |> equal false
    //     "abcd".EndsWith('d') |> equal true

    testCase "String.StartsWith works" <| fun () ->
        let args = [("ab", true); ("bc", false); ("cd", false); ("abcdx", false); ("abcd", true)]
        for arg in args do
            "abcd".StartsWith(fst arg)
            |> equal (snd arg)

    testCase "String.StartsWith with OrdinalIgnoreCase works" <| fun () ->
        let args = [("ab", true); ("AB", true); ("BC", false); ("cd", false); ("abcdx", false); ("abcd", true)]
        for arg in args do
            "ABCD".StartsWith(fst arg, StringComparison.OrdinalIgnoreCase)
            |> equal (snd arg)

    testCase "String.StartsWith with ignoreCase boolean works" <| fun () ->
        let args = [("ab", true); ("AB", true); ("BC", false); ("cd", false); ("abcdx", false); ("abcd", true)]
        for arg in args do
            "ABCD".StartsWith(fst arg, true, CultureInfo.InvariantCulture)
            |> equal (snd arg)

    testCase "String.EndsWith works" <| fun () ->
        let args = [("ab", false); ("cd", true);  ("bc", false); ("abcdx", false); ("abcd", true)]
        for arg in args do
            "abcd".EndsWith(fst arg)
            |> equal (snd arg)

    testCase "String.EndsWith with OrdinalIgnoreCase works" <| fun () ->
        let args = [("ab", false); ("CD", true); ("cd", true); ("bc", false); ("xabcd", false); ("abcd", true)]
        for arg in args do
            "ABCD".EndsWith(fst arg, StringComparison.OrdinalIgnoreCase)
            |> equal (snd arg)

    testCase "String.EndsWith with ignoreCase boolean works" <| fun () ->
        let args = [("ab", false); ("CD", true); ("cd", true); ("bc", false); ("xabcd", false); ("abcd", true)]
        for arg in args do
            "ABCD".EndsWith(fst arg, true, CultureInfo.InvariantCulture)
            |> equal (snd arg)

    testCase "String.EndsWith with empty pattern and StringComparison works" <| fun () ->
        // .NET: every string ends with "" for all StringComparison values
        "hello".EndsWith("", StringComparison.CurrentCulture) |> equal true
        "hello".EndsWith("", StringComparison.InvariantCulture) |> equal true
        "hello".EndsWith("", StringComparison.Ordinal) |> equal true
        "hello".EndsWith("", StringComparison.OrdinalIgnoreCase) |> equal true
        "hello".EndsWith("", StringComparison.InvariantCultureIgnoreCase) |> equal true
        "".EndsWith("", StringComparison.CurrentCulture) |> equal true
        "hello".StartsWith("", StringComparison.CurrentCulture) |> equal true
        "hello".StartsWith("", StringComparison.Ordinal) |> equal true
        "hello".StartsWith("", StringComparison.OrdinalIgnoreCase) |> equal true

    testCase "String.EndsWith with non-empty pattern and StringComparison works" <| fun () ->
        "hello".EndsWith("LO", StringComparison.OrdinalIgnoreCase) |> equal true
        "hello".EndsWith("LO", StringComparison.InvariantCultureIgnoreCase) |> equal true
        "hello".EndsWith("lo", StringComparison.Ordinal) |> equal true
        "hello".EndsWith("LO", StringComparison.Ordinal) |> equal false
        "hello".EndsWith("he", StringComparison.Ordinal) |> equal false
        "hello".EndsWith("hello", StringComparison.CurrentCulture) |> equal true
        "hello".EndsWith("xhello", StringComparison.Ordinal) |> equal false

    testCase "String.Trim works" <| fun () ->
        "   abc   ".Trim()
        |> equal "abc"

    testCase "String.Trim with chars works" <| fun () ->
        @"\\\abc///".Trim('\\','/')
        |> equal "abc"

    testCase "String.Trim with special chars works" <| fun () ->
        @"()[]{}abc/.?*+-^$|\".Trim(@"()[]{}/.?*+-^$|\".ToCharArray())
        |> equal "abc"

    testCase "String.TrimStart works" <| fun () ->
        "!!--abc   ".TrimStart('!','-')
        |> equal "abc   "

    testCase "String.TrimStart with chars works" <| fun () ->
        "   abc   ".TrimStart()
        |> equal "abc   "

    testCase "String.TrimEnd works" <| fun () ->
        "   abc   ".TrimEnd()
        |> equal "   abc"

    testCase "String.TrimEnd with chars works" <| fun () ->
        "   abc??**".TrimEnd('*','?')
        |> equal "   abc"
        @"\foo\bar\".Replace("\\", "/").TrimEnd('/')
        |> equal "/foo/bar"

    testCase "String.Empty works" <| fun () ->
        let s = String.Empty
        s |> equal ""

    testCase "String.Chars works" <| fun () ->
        let input = "hello"
        input.Chars(2)
        |> equal 'l'

    testCase "String.Chars throws when index is out of bounds" <| fun () ->
        let input = "abc"
        throwsAnyError <| fun () ->
            input.Chars(-1) |> ignore
        throwsAnyError <| fun () ->
            input.Chars(3) |> ignore

    testCase "String indexer evaluates the string and the index once" <| fun () ->
        let mutable calls = 0
        let next () =
            calls <- calls + 1
            calls
        let pick () =
            calls <- calls + 1
            "abc"
        "abc".[next ()] |> equal 'b'
        calls |> equal 1
        (pick ()).[2] |> equal 'c'
        calls |> equal 2
        throwsAnyError (fun () -> "abc".[next () + 2])
        calls |> equal 3

    testCase "String indexer works" <| fun () ->
        let input = "hello"
        input.[1] |> equal 'e'
        input.[4] |> equal 'o'

    testCase "String indexer throws when index is out of bounds" <| fun () ->
        let input = "abc"
        throwsAnyError <| fun () ->
            input.[-1] |> ignore
        throwsAnyError <| fun () ->
            input.[3] |> ignore

    testCase "Conversion of indexed chars to numbers works" <| fun () ->
        let input = "a\uFFFF"
        int input.[1] |> equal 65535
        int64 input.[1] |> equal 65535L
        float input.[0] |> equal 97.
        decimal (input.Chars(0)) |> equal 97M

    testCase "Conversion of a let-bound indexed char to float keeps the fraction" <| fun () ->
        let input = "a"
        let c = input.[0]
        float c / 2. |> equal 48.5
        int c |> equal 97

    testCase "Conversion of indexed chars to numbers throws when index is out of bounds" <| fun () ->
        let mutable calls = 0
        let pick () =
            calls <- calls + 1
            "abc"
        int (pick ()).[2] |> equal 99
        calls |> equal 1
        throwsAnyError <| fun () ->
            int "abc".[-1] |> ignore

    testCase "Indexed chars bound with let and compared to char literals work" <| fun () ->
        let classify (s: string) i =
            let c = s.[i]
            if '_' = c then -1
            elif c <= '9' then int c - int '0'
            else
                match c with
                | 'a' -> 1
                | '\uFFFF' -> 2
                | _ -> -2
        let input = "a_\uFFFF7z"
        [ for i in 0 .. 4 -> classify input i ] |> equal [ 1; -1; 2; 7; -2 ]
        throwsAnyError <| fun () ->
            classify input 5 |> ignore
        let mutable calls = 0
        let pick () =
            calls <- calls + 1
            input
        let c = (pick ()).Chars(3)
        let isQ = fun () -> c = 'q'
        isQ () |> equal false
        int c |> equal 55
        calls |> equal 1
        let d = input.[1]
        (if d = '_' then string d else "") |> equal "_"

    testCase "Indexed chars compared to char literals work" <| fun () ->
        let input = "a_"
        input.[1] = '_' |> equal true
        'a' < input.[0] |> equal false

    testCase "Char tests on indexed chars bound with let work" <| fun () ->
        let classify (s: string) i =
            let c = s.[i]
            if Char.IsWhiteSpace c then 1
            elif Char.IsDigit c then 2
            elif Char.IsUpper c then 3
            elif Char.IsLower c then 4
            elif Char.IsLetter c then 5
            elif Char.IsPunctuation c then 6
            elif Char.IsSymbol c then 7
            elif Char.IsControl c then 8
            else 0
        let flags (s: string) i =
            let c = s.[i]
            [ Char.IsLetterOrDigit c; Char.IsNumber c; Char.IsSeparator c ]
        let input = " 1Aa!+\u0001"
        [ for i in 0 .. 6 -> classify input i ] |> equal [ 1; 2; 3; 4; 6; 7; 8 ]
        [ for i in 0 .. 2 -> flags input i ]
        |> equal [ [ false; false; true ]; [ true; true; false ]; [ true; false; false ] ]
        throwsAnyError <| fun () ->
            classify input 7 |> ignore

    testCase "Char tests on indexed chars work" <| fun () ->
        let input = "a"
        Char.IsLetter input.[0] |> equal true

    testCase "String.Substring works" <| fun () ->
        "abcdefg".Substring(2)
        |> equal "cdefg"

    testCase "String.Substring works with length" <| fun () ->
        "abcdefg".Substring(2, 2)
        |> equal "cd"

    testCase "String.Substring throws error if startIndex or length are out of bounds" <| fun () -> // See #1955
        let throws f =
            try f () |> ignore; false
            with _ -> true
        throws (fun _ -> "abcdefg".Substring(20)) |> equal true
        throws (fun _ -> "abcdefg".Substring(2, 10)) |> equal true

    testCase "String.ToUpper works" <| fun () ->
        "AbC".ToUpper() |> equal "ABC"

    testCase "String.ToLower works" <| fun () ->
        "aBc".ToLower() |> equal "abc"

    testCase "String.ToUpperInvariant works" <| fun () ->
        "AbC".ToUpperInvariant() |> equal "ABC"

    testCase "String.ToLowerInvariant works" <| fun () ->
        "aBc".ToLowerInvariant() |> equal "abc"

    testCase "String.Length works" <| fun () ->
        "AbC".Length |> equal 3

    testCase "String item works" <| fun () ->
        "AbC".[1] |> equal 'b'

    testCase "String.ToCharArray works" <| fun () ->
        let arr = "abcd".ToCharArray()
        arr |> equal [|'a';'b';'c';'d'|]

    testCase "String.ToCharArray with range works" <| fun () ->
        let arr = "abcd".ToCharArray(1, 2)
        arr |> equal [|'b';'c'|]

    testCase "String enumeration handles surrogates pairs" <| fun () -> // See #1279
        let unicodeString = ".\U0001f404."
        unicodeString |> List.ofSeq |> Seq.length |> equal 4
        String.length unicodeString |> equal 4
        let mutable len = 0
        for i in unicodeString do
            len <- len + 1
        equal 4 len

    testCase "String.Join works" <| fun () ->
        String.Join("--", "a", "b", "c")
        |> equal "a--b--c"
        String.Join("--", seq { yield "a"; yield "b"; yield "c" })
        |> equal "a--b--c"

    testCase "String.Join with indices works" <| fun () ->
        String.Join("**", [|"a"; "b"; "c"; "d"|], 1, 2)
        |> equal "b**c"
        String.Join("*", [|"a"; "b"; "c"; "d"|], 1, 3)
        |> equal "b*c*d"

    testCase "String.Join works with chars" <| fun () -> // See #1524
        String.Join("--", 'a', 'b', 'c')
        |> equal "a--b--c"
        String.Join("--", seq { yield 'a'; yield 'b'; yield 'c' })
        |> equal "a--b--c"
        [0..10]
        |> List.map (fun _ -> '*')
        |> fun chars -> String.Join("", chars)
        |> equal "***********"

    testCase "String.Join with big integers works" <| fun () ->
        String.Join("--", [|3I; 5I|])
        |> equal "3--5"
        String.Join("--", 3I, 5I)
        |> equal "3--5"

    testCase "String.Join with single argument works" <| fun () -> // See #1182
        String.Join(",", "abc") |> equal "abc"
        String.Join(",", [|"abc"|]) |> equal "abc"
        String.Join(",", ["abc"]) |> equal "abc"

    testCase "String.Join treats a null separator as empty" <| fun () -> // See #5167
        String.Join((null: string), [| "a"; "b" |]) |> equal "ab"
        String.Join((null: string), seq { yield "a"; yield "b" }) |> equal "ab"
        String.Join((null: string), "a", "b") |> equal "ab"
        String.Join((null: string), [| "a"; "b"; "c" |], 1, 2) |> equal "bc"

    testCase "String.Join treats null elements as empty" <| fun () ->
        String.Join(",", [| "a"; null; "b" |]) |> equal "a,,b"
        String.Join(",", [| box "a"; null; box 1 |]) |> equal "a,,1"

    testCase "System.String.Concat treats null arguments as empty" <| fun () -> // See #5167
        String.Concat("a", (null: string), "b") |> equal "ab"
        String.Concat((null: string), "b") |> equal "b"
        String.Concat([| "a"; null; "b" |]) |> equal "ab"
        String.Concat(box "a", null, box 1) |> equal "a1"

    testCase "string treats null as empty" <| fun () -> // See #5162
        let n: string = null
        let o: obj = null
        string n |> equal ""
        string (box n) |> equal ""
        string o |> equal ""
        string (None: int option) |> equal ""
        string "a" |> equal "a"

    testCase "System.String.Concat works" <| fun () ->
        String.Concat("a", "b", "c")
        |> equal "abc"
        String.Concat(seq { yield "a"; yield "b"; yield "c" })
        |> equal "abc"

    testCase "System.String.Concat with long string arg works" <| fun () ->
        // Fixed-arity overload (string, string) must not spread the last argument
        // as characters, otherwise large strings overflow the call stack.
        let n = 1_000_000
        let big = String.replicate n "a"
        let s = String.Concat("p", big)
        s.Length |> equal (n + 1)

    testCase "Interpolated string with %s and long string value works" <| fun () ->
        // Lowered by the F# compiler to String.Concat(prefix, value), which must
        // not spread the value as characters into the runtime call.
        let n = 1_000_000
        let data = String.replicate n "a"
        let s = $"prefix:%s{data}"
        s.Length |> equal (n + 7)

    testCase "System.String.Normalize works" <| fun () ->
        let name1 = "\u0041\u006d\u00e9\u006c\u0069\u0065";
        let name2 = "\u0041\u006d\u0065\u0301\u006c\u0069\u0065";
        notEqual name1 name2

        let normalized1 = name1.Normalize System.Text.NormalizationForm.FormC
        let normalized2 = name2.Normalize System.Text.NormalizationForm.FormC
        equal normalized1 normalized2

    testCase "System.String.Join with long array works" <| fun () ->
        let n = 1_000_000
        let a = Array.init n (fun _i -> "a")
        let s = String.Join("", a)
        s.Length |> equal n

    testCase "System.String.Join with long seq works" <| fun () ->
        let n = 1_000_000
        let a = seq { for i in 1..n -> "a" }
        let s = String.Join("", a)
        s.Length |> equal n

    testCase "System.String.Concat with long array works" <| fun () ->
        let n = 1_000_000
        let a = Array.init n (fun _i -> "a")
        let s = String.Concat(a)
        s.Length |> equal n

    testCase "System.String.Concat with long seq works" <| fun () ->
        let n = 1_000_000
        let a = seq { for i in 1..n -> "a" }
        let s = String.Concat(a)
        s.Length |> equal n

    testCase "String.concat with long array works" <| fun () ->
        let n = 1_000_000
        let a = Array.init n (fun _i -> "a")
        let s = String.concat "" a
        s.Length |> equal n

    testCase "String.concat with long seq works" <| fun () ->
        let n = 1_000_000
        let a = seq { for i in 1..n -> "a" }
        let s = String.concat "" a
        s.Length |> equal n

    testCase "String.Remove works" <| fun () ->
        "abcd".Remove(2)
        |> equal "ab"
        "abcd".Remove(1,2)
        |> equal "ad"
        "abcd".Remove(0,2)
        |> equal "cd"
        "abcd".Remove(0,4)
        |> equal ""
        "abcd".Remove(0,0)
        |> equal "abcd"
        "abc".Remove(3) |> equal "abc"
        "abc".Remove(3, 0) |> equal "abc"
        "".Remove(0) |> equal ""
        "".Remove(0, 0) |> equal ""
        throwsAnyError <| fun () -> "abc".Remove(3, -1) |> ignore
        throwsAnyError <| fun () -> "abc".Remove(3, 1) |> ignore

    testCase "String.Insert work" <| fun () ->
        "foobar".Insert(3, " is ")
        |> equal "foo is bar"

    testCase "Enumerating string works" <| fun () ->
        let mutable res = ""
        for c in "HELLO" |> Seq.rev do
                res <- res + (string c)
        equal "OLLEH" res

    // String - F# module functions

    testCase "String.concat works" <| fun () ->
        String.concat "--" ["a"; "b"; "c"] |> equal "a--b--c"
        seq { yield "a"; yield "b"; yield "c" }
        |> String.concat "-" |> equal "a-b-c"

    testCase "String.forall and exists work" <| fun () ->
        "!!!" |> String.forall (fun c -> c = '!') |> equal true
        "a!a" |> String.forall (fun c -> c = '!') |> equal false
        "aaa" |> String.forall (fun c -> c = '!') |> equal false

    testCase "String.init works" <| fun () ->
        String.init 3 (fun i -> "a")
        |> equal "aaa"

    testCase "String.collect works" <| fun () ->
        "abc" |> String.collect (fun c -> "bcd")
        |> equal "bcdbcdbcd"

    testCase "String.iter works" <| fun () ->
        let res = ref ""
        "Hello world!"
        |> String.iter (fun c -> res := !res + c.ToString())
        equal "Hello world!" !res

    testCase "String.iteri works" <| fun () ->
        let mutable res = ""
        "Hello world!"
        |> String.iteri (fun c i -> res <- res + i.ToString() + c.ToString())
        equal "H0e1l2l3o4 5w6o7r8l9d10!11" res

    testCase "String.length (function) works" <| fun () ->
        "AbC" |> String.length
        |> equal 3

    testCase "String.map works" <| fun () ->
        "Hello world!" |> String.map (fun c -> if c = 'H' then '_' else c)
        |> equal "_ello world!"

    testCase "String.mapi works" <| fun () ->
        "Hello world!" |> String.mapi (fun i c -> if i = 1 || c = 'H' then '_' else c)
        |> equal "__llo world!"

    testCase "String.replicate works" <| fun () ->
        String.replicate 3 "hi there"
        |> equal "hi therehi therehi there"

    testCase "String.IsNullOrWhiteSpace works on string with blanks" <| fun () ->
        String.IsNullOrWhiteSpace "Fri Jun 30 2017 12:30:00 GMT+0200 (Mitteleuropäische Sommerzeit)"
        |> equal false


    testCase "String.IsNullOrWhiteSpace works on blank only string" <| fun () ->
        String.IsNullOrWhiteSpace "      "
        |> equal true

    testCase "String.filter works" <| fun () ->
        String.filter (fun x -> x <> '.') "a.b.c"
        |> equal "abc"

    testCase "String.filter works when predicate matches everything" <| fun () ->
        String.filter (fun x -> x <> '.') "abc"
        |> equal "abc"

    testCase "String.filter works when predicate doesn't match" <| fun () ->
        String.filter (fun x -> x <> '.') "..."
        |> equal ""

    testCase "String.filter works with empty string" <| fun () ->
        String.filter (fun x -> x <> '.') ""
        |> equal ""

    #if FABLE_COMPILER
    testCase "System.Environment.NewLine works" <| fun () ->
        System.Environment.NewLine
        |> equal "\n"
    #endif

    testCase "System.Uri.UnescapeDataString works" <| fun () ->
        System.Uri.UnescapeDataString("Kevin%20van%20Zonneveld%21") |> equal "Kevin van Zonneveld!"
        System.Uri.UnescapeDataString("http%3A%2F%2Fkvz.io%2F") |> equal "http://kvz.io/"
        System.Uri.UnescapeDataString("http%3A%2F%2Fwww.google.nl%2Fsearch%3Fq%3DLocutus%26ie%3Dutf-8%26oe%3Dutf-8%26aq%3Dt%26rls%3Dcom.ubuntu%3Aen-US%3Aunofficial%26client%3Dfirefox-a")
        |> equal "http://www.google.nl/search?q=Locutus&ie=utf-8&oe=utf-8&aq=t&rls=com.ubuntu:en-US:unofficial&client=firefox-a"

    testCase "System.Uri.EscapeDataString works" <| fun () ->
        System.Uri.EscapeDataString("Kevin van Zonneveld!") |> equal "Kevin%20van%20Zonneveld%21"
        System.Uri.EscapeDataString("http://kvz.io/") |> equal "http%3A%2F%2Fkvz.io%2F"
        System.Uri.EscapeDataString("http://www.google.nl/search?q=Locutus&ie=utf-8&oe=utf-8&aq=t&rls=com.ubuntu:en-US:unofficial&client=firefox-a")
        |> equal "http%3A%2F%2Fwww.google.nl%2Fsearch%3Fq%3DLocutus%26ie%3Dutf-8%26oe%3Dutf-8%26aq%3Dt%26rls%3Dcom.ubuntu%3Aen-US%3Aunofficial%26client%3Dfirefox-a"

    testCase "System.Uri.EscapeUriString works" <| fun () ->
        System.Uri.EscapeUriString("Kevin van Zonneveld!") |> equal "Kevin%20van%20Zonneveld!"
        System.Uri.EscapeUriString("http://kvz.io/") |> equal "http://kvz.io/"
        System.Uri.EscapeUriString("http://www.google.nl/search?q=Locutus&ie=utf-8&oe=utf-8&aq=t&rls=com.ubuntu:en-US:unofficial&client=firefox-a")
        |> equal "http://www.google.nl/search?q=Locutus&ie=utf-8&oe=utf-8&aq=t&rls=com.ubuntu:en-US:unofficial&client=firefox-a"

    // See #1628, though I'm not sure if the compiled tests are passing just the function reference without wrapping it
    testCase "Passing Char.IsDigit as a function reference doesn't make String.filter hang" <| fun () ->
        "Hello! 123" |> String.filter System.Char.IsDigit |> equal "123"

    testCase "sprintf with double % should be unescaped" <| fun () ->
        sprintf "%d%%" 100 |> equal "100%"

    testCase "interpolated string with double % should be unescaped" <| fun () ->
        $"{100}%%" |> equal "100%"

    testCase "interpolated string with format and double % should be unescaped" <| fun () ->
        $"%.2f{100.4566666}%%" |> equal "100.46%"

    testCase "interpolated string with double % should not interfere with holes afterwards " <| fun () ->
        $"%%{99. - 1.5}".Replace(",", ".") |> equal "%97.5"

    testCase "interpolated string with double braces should be unescaped" <| fun () ->
        $"{{ {100} }}" |> equal "{ 100 }"

    testCase "interpolated string with format and double braces should be unescaped" <| fun () ->
        $"{{ %.2f{100.4566666} }}" |> equal "{ 100.46 }"

    testCase "interpolated string with consecutive holes work" <| fun () ->
        $"""{"foo"}{5}""" |> equal "foo5"
        $"""%s{"foo"}%i{5}""" |> equal "foo5"
        $"""{"foo"}/{5}.fsi""" |> equal "foo/5.fsi"

    testCase "interpolated string formats holes like the string operator" <| fun () ->
        let nullString: string = null
        let none: int option = None
        let record = {| A = 1 |}
        $"[{nullString}]" |> equal "[]"
        $"[{none}]" |> equal "[]"
        $"[{()}]" |> equal "[]"
        $"[{1.0}][{1.5}][{0.1 + 0.2}][{1e21}][{nan}]" |> equal "[1][1.5][0.30000000000000004][1E+21][NaN]"
        $"[{'a'}][{12L}][{255uy}][{-1}]" |> equal "[a][12][255][-1]"
        $"[{[ 1; 2 ]}]" |> equal "[[1; 2]]"
        $"[{record}]" |> equal ("[" + string record + "]")

    testCase "interpolated string evaluates holes once and in order" <| fun () ->
        let mutable count = 0
        let next () =
            count <- count + 1
            count
        $"{next ()}-{next ()}-{next ()}" |> equal "1-2-3"
        count |> equal 3

    testCase "interpolated string keeps its literal text" <| fun () ->
        let f (x: int) =
            [
                $"a{{{{b{x}"
                $"{x}}}}}z"
                $"a${{1}}{x}"
                $"${{{x}}}"
                $"a\\\\{x}"
                $"a\\\\\\{x}b\\\\"
                $"a\r\n{x}\rb"
                $"`{x}`  "
            ]
        f 1 |> equal [
            "a{{b1"
            "1}}z"
            "a${1}1"
            "${1}"
            "a\\\\1"
            "a\\\\\\1b\\\\"
            "a\r\n1\rb"
            "`1`  "
        ]

    testCase "sprintf with an interpolated string keeps its literal text" <| fun () ->
        let f (x: int) =
            [
                sprintf $"a{{{{b{x}"
                sprintf $"a${{1}}{x}"
                sprintf $"a\\\\{x}%%"
                sprintf $"a\r\n{x}\rb"
            ]
        f 1 |> equal [ "a{{b1"; "a${1}1"; "a\\\\1%"; "a\r\n1\rb" ]

    testCase "string and interpolated string format the sum of two null strings as empty" <| fun () ->
        let s = nullString ()
        string (s + s) |> equal ""
        $"{s + s}" |> equal ""
        $"a{s + s}b" |> equal "ab"

    testCase "string and interpolated string format a conditional of string constants" <| fun () ->
        let c = opaque true
        let n = opaque 2
        $"""x{(if c then "a" else "b")}y""" |> equal "xay"
        $"""{(if c then "a" else "b")}""" |> equal "a"
        $"""x{(match n with 1 -> "one" | 2 -> "two" | _ -> "many")}y""" |> equal "xtwoy"
        $"""x{(match n, c with 1, true -> "one" | 2, _ -> "two" | _, false -> "f" | _ -> "many")}y""" |> equal "xtwoy"
        $"""x{(if c then (if n = 1 then "a" else "b") else $"{n}")}y""" |> equal "xby"
        $"""x{(let m = n + 1 in if m > 2 then "a" else "b")}y""" |> equal "xay"
        wrapInTemplate (if c then "a" else "b") |> equal "<a>"
        wrapInTemplate "a" |> equal "<a>"
        String.Concat("a", (if c then "x" else "y")) |> equal "ax"
        string (if c then "a" else "b") |> equal "a"
        stringOf (if c then "a" else "b") |> equal "a"
        stringOf "a" |> equal "a"
        $"""<{unbox<string> (box "q")}>""" |> equal "<q>"
        $"""<{(box "q" :?> string)}>""" |> equal "<q>"
        $"""<{id "q"}>""" |> equal "<q>"
        $"""<{fst ("q", 1)}>""" |> equal "<q>"
        String.Concat("<", unbox<string> (box "q")) |> equal "<q"
        $"""<{(if c then unbox<string> (box "q") else "r")}>""" |> equal "<q>"
        $"""x{(if c then "a" else string 'b')}y""" |> equal "xay"
        string (unbox<string> (box "a")) |> equal "a"
        string (id "q") |> equal "q"
        string (if c then "" else "a") |> equal ""

    testCase "string and interpolated string format a null branch of a conditional as empty" <| fun () ->
        let c = opaque true
        let n = opaque 2
        let s = nullString ()
        $"""x{(if c then null else "b")}y""" |> equal "xy"
        $"""x{(if c then s else "b")}y""" |> equal "xy"
        $"""x{(if c then "a" else null)}y""" |> equal "xay"
        $"""x{(match n with 1 -> "one" | 2 -> null | _ -> "many")}y""" |> equal "xy"
        wrapInTemplate (if c then null else "b") |> equal "<>"
        string (if c then null else "b") |> equal ""
        stringOf (if c then s else "b") |> equal ""
        $"""<{unbox<string> null}>""" |> equal "<>"
        $"""<{(box null :?> string)}>""" |> equal "<>"
        $"""<{unbox<string> (box s)}>""" |> equal "<>"
        $"""<{(box s :?> string)}>""" |> equal "<>"
        $"""<{(if c then s else unbox<string> (box "q"))}>""" |> equal "<>"
        string (unbox<string> null) |> equal ""
        string (box s :?> string) |> equal ""
        String.Concat("<", unbox<string> (box s)) |> equal "<"

        let generic (x: 'T) = $"a{x}b"
        $"a{NullToString()}b" |> equal "ab"
        generic (NullToString()) |> equal "ab"
        string (NullToString()) |> equal ""

    testCase "Can create FormattableString" <| fun () ->
        let orderAmount = 100
        let convert (s: FormattableString) = s
        let s = convert $"You owe: {orderAmount:N5} {3} {5 = 5}"
        s.Format |> equal "You owe: {0:N5} {1} {2}"
        s.ArgumentCount |> equal 3
        s.GetArgument(2) |> equal (box true)
        s.GetArguments() |> equal [|100; 3; true|]
        let s2: FormattableString = $"""{5 + 2}This is "{"really"}" awesome!"""
        s2.Format |> equal "{0}This is \"{1}\" awesome!"
        s2.GetArguments() |> equal [|box 7; box "really"|]
        let s3: FormattableString = $"""I have no holes"""
        s3.Format |> equal "I have no holes"
        s3.GetArguments() |> equal [||]
        let s4: FormattableString = $"I have `backticks`"
        s4.Format |> equal "I have `backticks`"
        let s5: FormattableString = $"I have {{escaped braces}} and %%percentage%%"
        s5.Format |> equal "I have {{escaped braces}} and %percentage%"
        let s6: FormattableString = $$$$"""I have {{escaped braces}} and %%percentage%%"""
        s6.Format |> equal "I have {{{{escaped braces}}}} and %%percentage%%"
        ()

#if FABLE_COMPILER
    testCase "Can use FormattableString.GetStrings() extension" <| fun () ->
// TypeScript will complain because TemplateStringsArray is not equivalent to string[]
#if FABLE_COMPILER_TYPESCRIPT
        let toArray = Seq.toArray
#else
        let toArray = id
#endif
        let orderAmount = 100
        let convert (s: FormattableString) = s
        let s = convert $"You owe: {orderAmount:N5} {3} {5 = 5}"
        s.GetStrings() |> toArray |> equal [|"You owe: "; " "; " "; ""|]
        let s2: FormattableString = $"""{5 + 2}This is "{"really"}" awesome!"""
        s2.GetStrings() |> toArray |> equal [|""; "This is \""; "\" awesome!"|]
        let s3: FormattableString = $"""I have no holes"""
        s3.GetStrings() |> toArray |> equal [|"I have no holes"|]

    testCase "FormattableString fragments handle { and }" <| fun () ->
// TypeScript will complain because TemplateStringsArray is not equivalent to string[]
#if FABLE_COMPILER_TYPESCRIPT
        let toArray = Seq.toArray
#else
        let toArray = id
#endif
        let classAttr = "item-panel"
        let cssNew :FormattableString = $$""".{{classAttr}}:hover {background-color: #eee;}"""
        let strs = cssNew.GetStrings() |> toArray
        strs |> equal [|"."; ":hover {background-color: #eee;}"|]
        let args = cssNew.GetArguments()
        args |> equal [|classAttr|]

        let cssNew :FormattableString = $""".{classAttr}:hover {{background-color: #eee;}}"""
        let strs = cssNew.GetStrings() |> toArray
        strs |> equal [|"."; ":hover {background-color: #eee;}"|]
        let args = cssNew.GetArguments()
        args |> equal [|classAttr|]

        let cssNew :FormattableString = $".{classAttr}:hover {{background-color: #eee;}}"
        let strs = cssNew.GetStrings() |> toArray
        strs |> equal [|"."; ":hover {background-color: #eee;}"|]
        let args = cssNew.GetArguments()
        args |> equal [|classAttr|]

        let another :FormattableString = $$"""{ { } {{classAttr}} } } }"""
        let strs = another.GetStrings() |> toArray
        strs |> equal [|"{ { } "; " } } }"|]
        let args = another.GetArguments()
        args |> equal [|classAttr|]

        let another :FormattableString = $"""{{ {{{{ }}}}}} {classAttr} }}}} }} }}}}"""
        let strs = another.GetStrings() |> toArray
        strs |> equal [|"{ {{ }}} "; " }} } }}"|]
        let args = another.GetArguments()
        args |> equal [|classAttr|]
#endif

    testCase "StringBuilder.Chars works across appended parts" <| fun () ->
        let sb = System.Text.StringBuilder("ab").Append("cd").Append('e')
        sb[4] <- 'Z'
        sb.ToString() |> equal "abcdZ"
        sb.Append(sb).Length |> equal 10
]
