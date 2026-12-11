module Fable.Tests.Arithmetic

open System
open System.Globalization
open Util.Testing
open Fable.Tests.Util

let [<Literal>] aLiteral = 5
let notALiteral = 5
let [<Literal>] literalNegativeValue = -345

let checkTo3dp (expected: float) actual =
    floor (actual * 1000.) |> equal expected

let positiveInfinity = Double.PositiveInfinity
let negativeInfinity = Double.NegativeInfinity
let isNaN = fun x -> Double.IsNaN(x)

let equals (x:'a) (y:'a) = x = y
let compareTo (x:'a) (y:'a) = compare x y

let decimalOne = 1M
let decimalTwo = 2M

let tests =
  testList "Arithmetic" [
    testCase "Infix add can be generated" <| fun () ->
        4 + 2 |> equal 6

    testCase "Int32 literal addition is optimized" <| fun () ->
        aLiteral + 7 |> equal 12
        notALiteral + 7 |> equal 12

    testCase "Unary negation with negative literal values works" <| fun () ->
        -literalNegativeValue |> equal 345

    testCase "Negating negative literals inlined in computation expressions works" <| fun () -> // #4251
        let f x = x
        let result =
            [
                let x = -5.0
                f (-x)
            ]
        result |> equal [5.0]

    testCase "Negating a negative zero float literal works" <| fun () -> // #5280
        let x = -(-0.0)
        x |> equal 0.0
        1.0 / x |> equal positiveInfinity
        let f (x: float) = -x
        1.0 / f -0.0 |> equal positiveInfinity
        let y = -(-0.0f)
        1.0f / y |> equal infinityf

    testCase "Unary negation with integer MinValue works" <| fun () ->
        -(-128y) |> equal SByte.MinValue
        -(-32768s) |> equal Int16.MinValue
        -(-2147483648) |> equal Int32.MinValue
        -(-9223372036854775808L) |> equal Int64.MinValue

    testCase "Infix subtract can be generated" <| fun () ->
        4 - 2 |> equal 2

    testCase "Infix multiply can be generated" <| fun () ->
        4 * 2 |> equal 8

    testCase "Infix divide can be generated" <| fun () ->
        4 / 2 |> equal 2

    testCase "Integer division doesn't produce floats" <| fun () ->
        5. / 2. |> equal 2.5
        5 / 2 |> equal 2
        5 / 3 |> equal 1
        // float 5 / 2. |> equal 2.5 // TODO: Number conversion

    testCase "Infix modulo can be generated" <| fun () ->
        4 % 3 |> equal 1
        5 % 3 |> equal 2

    testCase "Infix modulo with negative numbers" <| fun () ->
        -5 % 3 |> equal -2
        5 % -3 |> equal 2
        -5 % -3 |> equal -2

    testCase "Integer addition and subtraction wrap to the width of the type" <| fun () ->
        let mutable i = 2147483640
        let mutable u = 4294967290u
        let mutable b = 250uy
        let mutable sb = 120y
        let mutable s = 32760s
        let mutable us = 65530us
        i + 10 |> equal -2147483646
        10u - u |> equal 16u
        b + 10uy |> equal 4uy
        -10y - sb |> equal 126y
        s + 10s |> equal -32766s
        10us - us |> equal 16us

    testCase "Integer multiplication wraps to the width of the type" <| fun () ->
        let mutable i = (1 <<< 28) + 1
        let mutable u = 4000000005u
        let mutable sb = 120y
        i * i |> equal 536870913
        u * u |> equal 3329200153u
        sb * 10y |> equal -80y

    testCase "Integer division wraps to the width of the type" <| fun () ->
        let mutable u = 4294967290u
        let mutable sb = -128y
        let mutable minusOne = -1y
        u / 1u |> equal 4294967290u
        sb / minusOne |> equal -128y

    testCase "Nested integer operations wrap to the width of the type" <| fun () ->
        let mutable i = 0x1234
        let mutable j = 0x1FF
        let mutable u = 4294967290u
        let mutable ten = 10u
        let mutable b = 200uy
        let mutable sb = 100y
        let mutable us = 65535us
        let mutable s = 255s
        i + 2147483647 + 2147483647 |> equal 4658
        u + ten + ten |> equal 14u
        (u + ten) * 3u |> equal 12u
        ((1 <<< 28) + i) * ((1 <<< 28) + i) * 3 |> equal -2082336848
        (i &&& 0xFF) + 1 |> equal 0x35
        (i &&& 0xFF) * 3 |> equal 156
        (i &&& 0xFF) ^^^ 1 |> equal 0x35
        (i &&& 0xFF) <<< 1 |> equal 0x68
        ((j <<< 24) >>> 24) + 1 |> equal 0
        sb + sb * 3y |> equal -112y
        ~~~(sb + sb) |> equal 55y
        (sb + sb) >>> 1 |> equal -28y
        (sb + sb) / 2y |> equal -28y
        (sb / 8y) - 13y |> equal -1y
        b + b + b |> equal 88uy
        (b + b) ^^^ 1uy |> equal 145uy
        (b + b) >>> 1 |> equal 72uy
        (b + b) <<< 1 |> equal 32uy
        ~~~(b + b) |> equal 111uy
        (b + b) % 7uy |> equal 4uy
        us * us * us * us |> equal 1us
        s * s * s * s * s * s * s |> equal 1791s
        (u + ten) / 2u |> equal 2u
        ten - 5u / 2u |> equal 8u
        (u + ten) >>> 1 |> equal 2u
        (u + ten) ^^^ 1u |> equal 5u
        (if sb + sb < 0y then 1 else 0) |> equal 1
        (if u + ten < ten then 1 else 0) |> equal 1

    testCase "Math.DivRem works with ints" <| fun () ->
        Math.DivRem(5, 2) |> equal (2, 1)
        Math.DivRem(4, 2) |> equal (2, 0)

    testCase "Math.DivRem works with ints and ref" <| fun () ->
        let rem = ref -1
        Math.DivRem(5, 2, rem) |> equal 2
        rem.Value |> equal 1
        Math.DivRem(4, 2, rem) |> equal 2
        rem.Value |> equal 0

    testCase "Math.DivRem works with longs" <| fun () ->
        Math.DivRem(5L, 2L) |> equal (2L, 1L)
        Math.DivRem(4L, 2L) |> equal (2L, 0L)

    testCase "Math.DivRem works with longs and ref" <| fun () ->
        let rem = ref -1L
        Math.DivRem(5L, 2L, rem) |> equal 2L
        rem.Value |> equal 1L
        Math.DivRem(4L, 2L, rem) |> equal 2L
        rem.Value |> equal 0L

    testCase "Evaluation order is preserved by generated code" <| fun () ->
        (4 - 2) * 2 + 1 |> equal 5

    testCase "Bitwise and can be generated" <| fun () ->
        6 &&& 2 |> equal 2

    testCase "Bitwise or can be generated" <| fun () ->
        4 ||| 2 |> equal 6

    testCase "Bitwise shift left can be generated" <| fun () ->
        4 <<< 2 |> equal 16

    testCase "Bitwise shift left with unsigned integer works" <| fun () ->
        1u <<< 31 |> equal 2147483648u

    testCase "Bitwise OR on large unsigned integer works" <| fun () ->
        0x80000000u ||| 0u |> equal (0x80000000u ||| 0u >>> 0)
        0x80000000UL||| 0UL|> equal (0x80000000UL||| 0UL>>> 0)

    testCase "Bitwise AND on large unsigned integer works" <| fun () ->
        0x80000000u &&& 0xffffffffu |> equal (0x80000000u &&& 0xffffffffu >>> 0)
        0x80000000UL&&& 0xffffffffUL|> equal (0x80000000UL&&& 0xffffffffUL>>> 0)

    testCase "Bitwise XOR on large unsigned integer works" <| fun () ->
        0x80000000u ^^^ 0u |> equal (0x80000000u ^^^ 0u >>> 0)
        0x80000000UL^^^ 0UL|> equal (0x80000000UL^^^ 0UL>>> 0)

    testCase "Bitwise NOT on large unsigned integer works" <| fun () ->
        (~~~0x80000000u >>> 0) |> equal ~~~0x80000000u
        (~~~0x80000000UL>>> 0) |> equal ~~~0x80000000UL

    testCase "Bitwise NOT is truncated to the width of the integer type" <| fun () ->
        let mutable u8 = 5uy
        let mutable u16 = 5us
        let mutable i8 = 0y
        ~~~u8 |> equal 250uy
        ~~~u16 |> equal 65530us
        string (~~~i8) |> equal "-1"
        string (~~~0y) |> equal "-1"

    testCase "Left shift is truncated to the width of the integer type" <| fun () ->
        let mutable u8 = 250uy
        let mutable i8 = 120y
        let mutable u16 = 65530us
        let mutable i16 = 32000s
        u8 <<< 1 |> equal 244uy
        i8 <<< 1 |> equal -16y
        u16 <<< 1 |> equal 65524us
        i16 <<< 1 |> equal -1536s

    testCase "8-bit and 16-bit shift count is masked to 3 and 4 bits" <| fun () ->
        let mutable n = 9
        1uy <<< 9 |> equal 2uy
        -128y >>> n |> equal -64y
        n <- 17
        1s <<< n |> equal 2s
        32768us >>> 17 |> equal 16384us

    testCase "Bitwise shift right can be generated" <| fun () -> // See #1530
        4 >>> 2 |> equal 1

    testCase "Zero fill shift right for unsigned" <| fun () -> // See #646
        0x80000000 >>> 1 |> equal -1073741824
        0x80000000u >>> 1 |> equal 1073741824u
        0x80000000UL >>> 1 |> equal 1073741824UL

    testCase "Zero fill right shift is logical for unsigned integer types" <| fun () ->
        // For unsigned types, >>> is zero-fill (logical) - the high bit is NOT sign-extended
        0xFFuy >>> 1 |> equal 127uy                      // uint8:  0x7F
        0xFFFFus >>> 1 |> equal 32767us                  // uint16: 0x7FFF
        0xFFFFFFFFu >>> 1 |> equal 2147483647u           // uint32: 0x7FFFFFFF
        0xFFFFFFFFFFFFFFFFUL >>> 1 |> equal 9223372036854775807UL  // uint64: 0x7FFFFFFFFFFFFFFF

    testCase "Arithmetic right shift preserves sign for signed integer types" <| fun () ->
        // For signed types, >>> is arithmetic (sign-propagating) - the sign bit IS extended
        -2y >>> 1 |> equal -1y   // int8:  0xFF = -1
        -2s >>> 1 |> equal -1s   // int16: 0xFFFF = -1
        -2 >>> 1 |> equal -1     // int32: 0xFFFFFFFF = -1
        -2L >>> 1 |> equal -1L   // int64: 0xFFFFFFFFFFFFFFFF = -1

    testCase "UInt64 multiplication with 0 returns uint" <| fun () -> // See #1480
        0x0UL * 0x1UL |> equal 0x0UL

    testCase "Decimal literals can be generated" <| fun () ->
        0M |> equal Decimal.Zero
        1M |> equal Decimal.One
        -1M |> equal Decimal.MinusOne
        79228162514264337593543950335M |> equal Decimal.MaxValue
        -79228162514264337593543950335M |> equal Decimal.MinValue

    testCase "Decimal.ToString works" <| fun () ->
        string 001.23456M |> equal "1.23456"
        string 1.23456M |> equal "1.23456"
        string 0.12345M |> equal "0.12345"
        string 0.01234M |> equal "0.01234"
        string 0.00123M |> equal "0.00123"
        string 0.00012M |> equal "0.00012"
        string 0.00001M |> equal "0.00001"
        string 0.00000M |> equal "0.00000"
        string 0.12300M |> equal "0.12300"
        string 0.0M |> equal "0.0"
        string 0M |> equal "0"
        string 1M |> equal "1"
        string -1M |> equal "-1"
        string 00000000000000000000000000000.M |> equal "0"
        string 0.0000000000000000000000000000M |> equal "0.0000000000000000000000000000"
        string 79228162514264337593543950335M |> equal "79228162514264337593543950335"
        string -79228162514264337593543950335M |> equal "-79228162514264337593543950335"

    testCase "Decimal precision is kept" <| fun () ->
        let items = [ 290.8M
                      290.8M
                      337.12M
                      6.08M
                      -924.8M ]
        List.sum items |> equal 0M

    testCase "Decimal max precision is kept" <| fun () ->
        let pi = 3.141592653589793238462643383279502884197169399375105820974944592307816406286M
        string pi |> equal "3.1415926535897932384626433833"

    testCase "Decimal average precision is kept" <| fun () ->
        let items = [1M; 2M; 5M]
        List.average items |> equal 2.6666666666666666666666666667M

    testCase "Decimal division precision is kept" <| fun () ->
        string (8M / 3M) |> equal "2.6666666666666666666666666667"

    testCase "Decimal ToString keeps the sign of values below 0.1" <| fun () ->
        string (decimal -0.001) |> equal "-0.001"
        string (decimal -0.05) |> equal "-0.05"
        string (decimal -0.1) |> equal "-0.1"
        string (decimal -1.5) |> equal "-1.5"
        string -0.001M |> equal "-0.001"
        string (decimal 0) |> equal "0"

    testCase "Decimal ToString round-trips negative values parsed from a string" <| fun () ->
        string (decimal "-0.000001") |> equal "-0.000001"
        string (decimal "-0.001") |> equal "-0.001"
        string (decimal "-0.05") |> equal "-0.05"
        string (decimal "-0.5") |> equal "-0.5"
        string (decimal "-0.000") |> equal "0.000"

    testCase "Decimal fixed-point formatting respects the precision" <| fun () ->
        let inv = System.Globalization.CultureInfo.InvariantCulture
        (decimal 0.001).ToString("F2", inv) |> equal "0.00"
        (decimal 0.05).ToString("F1", inv) |> equal "0.1"
        (decimal 0.001).ToString("N2", inv) |> equal "0.00"
        (decimal "0.001").ToString("F2", inv) |> equal "0.00"
        sprintf "%.2f" (decimal 0.001) |> equal "0.00"

    testCase "Decimal fixed-point formatting omits the sign when the result rounds to zero" <| fun () ->
        let inv = System.Globalization.CultureInfo.InvariantCulture
        (-0.001M).ToString("F2", inv) |> equal "0.00"
        (-0.1M).ToString("F0", inv) |> equal "0"
        (-0.4M).ToString("F0", inv) |> equal "0"
        (-0.001M).ToString("N2", inv) |> equal "0.00"
        (-0.6M).ToString("F0", inv) |> equal "-1"
        (-1.5M).ToString("F0", inv) |> equal "-2"

    testCase "Decimal division works" <| fun () ->
        let a = decimal 0.00001
        let b = 1000.M
        let c = decimal 0.00000001
        a / b |> equal c

    testCase "Decimal Infix add works" <| fun () ->
        4.0868M + 2.289348M |> equal 6.376148M

    testCase "Decimal Infix subtract works" <| fun () ->
        4.0868M - 2.289348M |> equal 1.797452M

    testCase "Decimal Infix multiply works" <| fun () ->
        4.0868M * 2.289348M |> equal 9.3561074064M

    testCase "Decimal Infix divide works" <| fun () ->
        4M / 2M |> equal 2M

    testCase "Decimal Infix modulo works" <| fun () ->
        4.0868M % 2.289348M |> equal 1.797452M

    testCase "Decimal.Add works" <| fun () ->
        Decimal.Add(4.0868M, 2.289348M) |> equal 6.376148M

    testCase "Decimal.Subtract works" <| fun () ->
        Decimal.Subtract(4.0868M, 2.289348M) |> equal 1.797452M

    testCase "Decimal.Multiply works" <| fun () ->
        Decimal.Multiply(4.0868M, 2.289348M) |> equal 9.3561074064M

    testCase "Decimal.Divide works" <| fun () ->
        Decimal.Divide(4M, 2M) |> equal 2M

    testCase "Decimal.Remainder works" <| fun () ->
        Decimal.Remainder(4.0868M, 2.289348M) |> equal 1.797452M

    testCase "Decimal.Negate works" <| fun () ->
        Decimal.Negate(4M) |> equal -4M

    testCase "Decimal Evaluation order is preserved by generated code" <| fun () ->
        (4.4567M - 2.2234M) * 2.6492M + 1.2493M |> equal 7.16575836M

    testCase "Decimal constructors work" <| fun () ->
        let d = 1.2493M
        let bits = Decimal.GetBits(d)
        let d2 = Decimal(bits)
        let d3 = Decimal(bits.[0], bits.[1], bits.[2], false, 4uy)
        d2 |> equal d
        d3 |> equal d

    testCase "Decimal GetBits works" <| fun () ->
        let d = Decimal([| -1; -1; -2; 0 |])
        let bits = Decimal.GetBits(d)
        let d2 = Decimal(bits)
        let d3 = Decimal(bits.[0], bits.[1], bits.[2], true, 0uy)
        d2 |> equal d
        d3 |> equal -d

    testCase "Decimal GetBits works with arithmetic operations" <| fun () ->
        let check (d: decimal) =
            let bits = Decimal.GetBits(d)
            Decimal(bits) |> equal d

        check (10M + 10M)
        check (100.5M - 0.5M)
        check (5M * 200M)
        check (-0.1M * 100M)
        check (2000M / 10M)
        check (1.5M + 0.5M)

    testCase "Decimal abs works" <| fun () ->
        abs -4M |> equal 4M

    testCase "Decimal round works" <| fun () ->
        round 11.0M |> equal 11.M
        round 11.01M |> equal 11.M
        round 11.25M |> equal 11.M
        round 11.50M |> equal 12.M
        round 11.75M |> equal 12.M
        round -11.0M |> equal -11.M
        round -11.01M |> equal -11.M
        round -11.25M |> equal -11.M
        round -11.50M |> equal -12.M
        round -11.75M |> equal -12.M
        Math.Round 1.425M |> equal 1.M
        Math.Round -1.425M |> equal -1.M
        Math.Round 1.546M |> equal 2.M
        Math.Round -1.546M |> equal -2.M

    testCase "Decimal round half to even works" <| fun () ->
        round 1.5M |> equal 2.M
        round 2.5M |> equal 2.M
        round 3.5M |> equal 4.M
        round -1.5M |> equal -2.M
        round -2.5M |> equal -2.M
        round -3.5M |> equal -4.M

    testCase "Decimal round with digits works" <| fun () ->
        Math.Round(1.426M, 3) |> equal 1.426M
        Math.Round(1.426M, 2) |> equal 1.43M
        Math.Round(1.426M, 1) |> equal 1.4M
        Math.Round(-1.426M, 3) |> equal -1.426M
        Math.Round(-1.426M, 2) |> equal -1.43M
        Math.Round(-1.426M, 1) |> equal -1.4M

    testCase "Decimal round with MidpointRounding works" <| fun () ->
        let round mode = [ 2.5M; -2.5M; 3.5M; -3.5M; 2.4M; -2.6M ] |> List.map (fun x -> Math.Round(x, (mode: MidpointRounding)))
        round MidpointRounding.ToEven |> equal [ 2.M; -2.M; 4.M; -4.M; 2.M; -3.M ]
        round MidpointRounding.AwayFromZero |> equal [ 3.M; -3.M; 4.M; -4.M; 2.M; -3.M ]
        round MidpointRounding.ToZero |> equal [ 2.M; -2.M; 3.M; -3.M; 2.M; -2.M ]
        round MidpointRounding.ToNegativeInfinity |> equal [ 2.M; -3.M; 3.M; -4.M; 2.M; -3.M ]
        round MidpointRounding.ToPositiveInfinity |> equal [ 3.M; -2.M; 4.M; -3.M; 3.M; -2.M ]
        let roundDigits mode = [ 1.25M, 1; -1.25M, 1; 1.235M, 2; -1.235M, 2; 1.426M, 2 ] |> List.map (fun (x, d) -> Math.Round(x, d, (mode: MidpointRounding)))
        roundDigits MidpointRounding.ToEven |> equal [ 1.2M; -1.2M; 1.24M; -1.24M; 1.43M ]
        roundDigits MidpointRounding.AwayFromZero |> equal [ 1.3M; -1.3M; 1.24M; -1.24M; 1.43M ]
        roundDigits MidpointRounding.ToZero |> equal [ 1.2M; -1.2M; 1.23M; -1.23M; 1.42M ]
        roundDigits MidpointRounding.ToNegativeInfinity |> equal [ 1.2M; -1.3M; 1.23M; -1.24M; 1.42M ]
        roundDigits MidpointRounding.ToPositiveInfinity |> equal [ 1.3M; -1.2M; 1.24M; -1.23M; 1.43M ]
        Decimal.Round(2.5M, MidpointRounding.AwayFromZero) |> equal 3.M
        Decimal.Round(-1.25M, 1, MidpointRounding.AwayFromZero) |> equal -1.3M

    testCase "Decimal round with MidpointRounding validates its arguments" <| fun () ->
        (fun () -> Math.Round(1.5M, enum<MidpointRounding> 5)) |> throwsAnyError
        (fun () -> Math.Round(1.5M, 2, enum<MidpointRounding> -1)) |> throwsAnyError
        (fun () -> Math.Round(1.5M, 29, MidpointRounding.AwayFromZero)) |> throwsAnyError
        (fun () -> Math.Round(1.5M, -1, MidpointRounding.AwayFromZero)) |> throwsAnyError
        Math.Round(1.5M, 28, MidpointRounding.AwayFromZero) |> equal 1.5M

    testCase "Decimal truncate works" <| fun () ->
        truncate 11.0M |> equal 11.M
        truncate 11.01M |> equal 11.M
        truncate 11.25M |> equal 11.M
        truncate 11.50M |> equal 11.M
        truncate 11.75M |> equal 11.M
        truncate -11.0M |> equal -11.M
        truncate -11.01M |> equal -11.M
        truncate -11.25M |> equal -11.M
        truncate -11.50M |> equal -11.M
        truncate -11.75M |> equal -11.M
        Math.Truncate -12.5M |> equal -12.M
        Math.Truncate 1.425M |> equal 1.M
        Math.Truncate -1.425M |> equal -1.M
        Math.Truncate 1.546M |> equal 1.M
        Math.Truncate -1.546M |> equal -1.M

    testCase "Decimal ceil works" <| fun () ->
        ceil 11.0M |> equal 11.M
        ceil 11.01M |> equal 12.M
        ceil 11.25M |> equal 12.M
        ceil 11.50M |> equal 12.M
        ceil 11.75M |> equal 12.M
        ceil -11.0M |> equal -11.M
        ceil -11.01M |> equal -11.M
        ceil -11.25M |> equal -11.M
        ceil -11.50M |> equal -11.M
        ceil -11.75M |> equal -11.M
        Math.Ceiling 11.25M |> equal 12.M
        Math.Ceiling -11.25M |> equal -11.M

    testCase "Decimal floor works" <| fun () ->
        floor 11.0M |> equal 11.M
        floor 11.01M |> equal 11.M
        floor 11.25M |> equal 11.M
        floor 11.50M |> equal 11.M
        floor 11.75M |> equal 11.M
        floor -11.0M |> equal -11.M
        floor -11.01M |> equal -12.M
        floor -11.25M |> equal -12.M
        floor -11.50M |> equal -12.M
        floor -11.75M |> equal -12.M
        Math.Floor 11.25M |> equal 11.M
        Math.Floor -11.25M |> equal -12.M

    testCase "Decimal rounding works for values below 0.1" <| fun () ->
        Math.Floor (decimal -0.0836) |> equal -1.M
        Math.Floor (decimal (sin (-5. * Math.PI / 180.))) |> equal -1.M
        Math.Floor (decimal "-0.0836") |> equal -1.M
        Math.Floor (decimal "-0.0000123") |> equal -1.M
        Math.Floor -0.0836M |> equal -1.M
        Math.Floor (decimal 0.0836) |> equal 0.M
        Math.Ceiling (decimal 0.0836) |> equal 1.M
        Math.Ceiling (decimal "0.0000123") |> equal 1.M
        Math.Ceiling (decimal -0.0836) |> equal 0.M
        Math.Round (decimal 0.06) |> equal 0.M
        Math.Round (decimal 0.0836, 2) |> equal 0.08M
        Math.Round (decimal -0.0836, 3) |> equal -0.084M
        Math.Truncate (decimal -0.0836) |> equal 0.M
        Math.Floor (0.M - 0.0836M) |> equal -1.M

    testCase "Decimal values below 0.1 hash the same however they are built" <| fun () ->
        (decimal -0.0836).GetHashCode() |> equal ((0.M - 0.0836M).GetHashCode())
        (decimal "0.05").GetHashCode() |> equal ((0.1M / 2.M).GetHashCode())
        let set = Collections.Generic.HashSet<decimal>()
        set.Add(decimal -0.0836) |> equal true
        set.Add(0.M - 0.0836M) |> equal false
        let dict = Collections.Generic.Dictionary<decimal, string>()
        dict.[decimal "0.05"] <- "a"
        dict.ContainsKey(0.1M / 2.M) |> equal true

    testCase "Decimal hash ignores trailing zeros and the sign of zero" <| fun () ->
        (decimal "1.0").GetHashCode() |> equal ((decimal "1").GetHashCode())
        (decimal "0.050").GetHashCode() |> equal ((0.1M / 2.M).GetHashCode())
        (decimal "0.00").GetHashCode() |> equal ((decimal "0").GetHashCode())
        (-(0.M)).GetHashCode() |> equal ((0.M).GetHashCode())
        let set = Collections.Generic.HashSet<decimal>([ 1.M ])
        set.Contains 1.0M |> equal true
        set.Add 0.M |> equal true
        set.Add(Math.Truncate -0.0836M) |> equal false
        let dict = Collections.Generic.Dictionary<decimal, string>()
        dict.[0.050M] <- "a"
        dict.ContainsKey(0.1M / 2.M) |> equal true

    testCase "Decimal parsing rounds to 28 places and keeps the scale of zero" <| fun () ->
        string (decimal "0.0000000000000000000000000000004") |> equal "0.0000000000000000000000000000"
        string (decimal "0.00000000000000000000000000005") |> equal "0.0000000000000000000000000000"
        string (decimal "0.00000000000000000000000000015") |> equal "0.0000000000000000000000000002"
        string (decimal "0.000000000000000000000000000012") |> equal "0.0000000000000000000000000000"
        Decimal.GetBits(decimal "0.0000000000000000000000000000004") |> equal [| 0; 0; 0; 1835008 |]
        Decimal.GetBits(decimal "0.00") |> equal [| 0; 0; 0; 131072 |]
        string (-(0.00M)) |> equal "0.00"
        string (abs 0.00M) |> equal "0.00"
        string (Math.Round(0.004M, 2)) |> equal "0.00"
        (0.00M).ToString("E3", System.Globalization.CultureInfo.InvariantCulture) |> equal "0.000E+000"
        (decimal "0.00").GetHashCode() |> equal (Decimal(0, 0, 0, false, 2uy).GetHashCode())

    testCase "Decimal addition and subtraction keep the larger scale" <| fun () ->
        string (1.50M + 0.5M) |> equal "2.00"
        string (1.5M + 0.50M) |> equal "2.00"
        string (0.1M + 0.2M) |> equal "0.3"
        string (1M + 1M) |> equal "2"
        string (0.00M + 0M) |> equal "0.00"
        string (0.00M + 1.5M) |> equal "1.50"
        string (1.0M + (-1.0M)) |> equal "0.0"
        string (0.05M - 0.05M) |> equal "0.00"
        string (1.00M - 0.50M) |> equal "0.50"
        string (100.5M - 0.5M) |> equal "100.0"
        string (1.5M - 0.00M) |> equal "1.50"

    testCase "Decimal multiplication adds the scales up to 28 places" <| fun () ->
        string (2.0M * 3.0M) |> equal "6.00"
        string (1.5M * 2M) |> equal "3.0"
        string (0.5M * 0.5M) |> equal "0.25"
        string (1.50M * 1.0M) |> equal "1.500"
        string (10M * 0.1M) |> equal "1.0"
        string (1.10M * 1.10M) |> equal "1.2100"
        string (0.0M * 5M) |> equal "0.0"
        string (0M * 1.50M) |> equal "0.00"
        string (pown 1.50M 2) |> equal "2.2500"
        string (0.1234567890123456789012345678M * 0.1M) |> equal "0.0123456789012345678901234568"
        string (0.0000000000000000000000000025M * 0.1M) |> equal "0.0000000000000000000000000002"
        string (0.0000000000000000000000000035M * 0.1M) |> equal "0.0000000000000000000000000004"
        string (123456789012345678901234567.89M * 1.1M) |> equal "135802467913580246791358024.68"

    testCase "Decimal division keeps the scale of an exact quotient" <| fun () ->
        string (1.00M / 2M) |> equal "0.50"
        string (10M / 2M) |> equal "5"
        string (1M / 4M) |> equal "0.25"
        string (1.0M / 0.5M) |> equal "2"
        string (2M / 1.0M) |> equal "2"
        string (5.0M / 2.0M) |> equal "2.5"
        string (1.000M / 8M) |> equal "0.125"
        string (1.23M / 0.1M) |> equal "12.3"
        string (0.0M / 5M) |> equal "0.0"

    testCase "Decimal division rounds an inexact quotient half to even to fit a decimal" <| fun () ->
        string (1M / 3M) |> equal "0.3333333333333333333333333333"
        string (2M / 3M) |> equal "0.6666666666666666666666666667"
        string (10M / 3M) |> equal "3.3333333333333333333333333333"
        string (100M / 3M) |> equal "33.333333333333333333333333333"
        string (1M / 30000M) |> equal "0.0000333333333333333333333333"
        string (1M / 7M) |> equal "0.1428571428571428571428571429"
        string (80M / 9M) |> equal "8.888888888888888888888888889"
        string (1000000000000000000000000000M / 3M) |> equal "333333333333333333333333333.33"
        string (10000000000000000000000000001M / 2M) |> equal "5000000000000000000000000000.5"
        string (0.0000000000000000000000000005M / 2M) |> equal "0.0000000000000000000000000002"
        string (0.0000000000000000000000000007M / 2M) |> equal "0.0000000000000000000000000004"
        string (0.0000000000000000000000000001M / 2M) |> equal "0"

    testCase "Decimal remainder keeps the larger scale" <| fun () ->
        string (5.0M % 2M) |> equal "1.0"
        string (5M % 2.0M) |> equal "1.0"
        string (5.5M % 2M) |> equal "1.5"
        string (7.00M % 2.5M) |> equal "2.00"
        string (-5.0M % 2M) |> equal "-1.0"
        string (1.5M % 2.00M) |> equal "1.5"

    testCase "Decimal arithmetic and parsing throw on overflow" <| fun () ->
        (fun () -> Decimal.MaxValue + 1M) |> throwsError ""
        (fun () -> Decimal.MaxValue + 0.5M) |> throwsError ""
        string (Decimal.MaxValue + 0.4M) |> equal "79228162514264337593543950335"
        string ((Decimal.MaxValue - 1M) + 1M) |> equal "79228162514264337593543950335"
        (fun () -> Decimal.MinValue - 1M) |> throwsError ""
        (fun () -> Decimal.MaxValue * 1.1M) |> throwsError ""
        string (Decimal.MaxValue * 1.0M) |> equal "79228162514264337593543950335"
        (fun () -> Decimal.MaxValue / 0.5M) |> throwsError ""
        (fun () -> decimal "1e30") |> throwsError ""
        (fun () -> decimal "79228162514264337593543950336") |> throwsError ""
        (fun () -> decimal "79228162514264337593543950335.5") |> throwsError ""
        string (decimal "79228162514264337593543950335.4") |> equal "79228162514264337593543950335"
        (fun () -> decimal 1e30) |> throwsError ""

    testCase "Decimal from float rounds to 15 significant digits" <| fun () ->
        let inv = CultureInfo.InvariantCulture
        string (decimal 0.1) |> equal "0.1"
        string (decimal (0.1 + 0.2)) |> equal "0.3"
        string (decimal 123456789.123456789) |> equal "123456789.123457"
        string (decimal (1.0 / 3.0)) |> equal "0.333333333333333"
        string (decimal 123456789012345.6789) |> equal "123456789012346"
        string (decimal 123456789012345678.0) |> equal "123456789012346000"
        string (decimal 1e20) |> equal "100000000000000000000"
        string (decimal 1e28) |> equal "10000000000000000000000000000"
        string (decimal 1e-10) |> equal "0.0000000001"
        string (decimal 1.5e-28) |> equal "0.0000000000000000000000000002"
        string (decimal 5e-29) |> equal "0"
        string (decimal 1e-30) |> equal "0"
        string (decimal -0.0) |> equal "0"
        string (decimal 100000000000001.5) |> equal "100000000000002"
        string (decimal 100000000000002.5) |> equal "100000000000002"
        (fun () -> decimal 1e29) |> throwsError ""
        (fun () -> decimal nan) |> throwsError ""
        (fun () -> decimal infinity) |> throwsError ""

    testCase "Decimal from float32 rounds to 7 significant digits" <| fun () ->
        let inv = CultureInfo.InvariantCulture
        string (decimal 1.1f) |> equal "1.1"
        string (decimal (0.1f + 0.2f)) |> equal "0.3"
        string (decimal 16777216.f) |> equal "16777220"
        string (decimal 1.23456789f) |> equal "1.234568"
        string (decimal 123456.789f) |> equal "123456.8"
        string (decimal 1000001.5f) |> equal "1000002"
        string (decimal 1000002.5f) |> equal "1000002"
        string (decimal 1e-30f) |> equal "0"
        (fun () -> decimal 3.4e38f) |> throwsError ""

    testCase "Decimal.Parse follows NumberStyles" <| fun () ->
        let inv = CultureInfo.InvariantCulture
        Decimal.Parse("+5", inv) |> equal 5M
        Decimal.Parse(" 5 ", inv) |> equal 5M
        Decimal.Parse("5-", inv) |> equal -5M
        Decimal.Parse("1,234.5", inv) |> equal 1234.5M
        Decimal.Parse("1,23,4", inv) |> equal 1234M
        Decimal.Parse(".5", inv) |> equal 0.5M
        Decimal.Parse("5.", inv) |> equal 5M
        string (Decimal.Parse("-0.00", inv)) |> equal "0.00"
        (fun () -> Decimal.Parse("1e3", inv)) |> throwsError ""
        (fun () -> Decimal.Parse(",5", inv)) |> throwsError ""
        (fun () -> Decimal.Parse("1,234.5,6", inv)) |> throwsError ""
        (fun () -> Decimal.Parse("(5)", inv)) |> throwsError ""
        (fun () -> Decimal.Parse("", inv)) |> throwsError ""
        Decimal.Parse("1.5E+2", NumberStyles.Float, inv) |> equal 150M
        string (Decimal.Parse("1.50e1", NumberStyles.Float, inv)) |> equal "15.0"
        Decimal.Parse("1e3", NumberStyles.Any, inv) |> equal 1000M
        Decimal.Parse("(5)", NumberStyles.Any, inv) |> equal -5M
        (fun () -> Decimal.Parse("1,234", NumberStyles.Float, inv)) |> throwsError ""
        (fun () -> Decimal.Parse("1e30", NumberStyles.Float, inv)) |> throwsError ""
        let ok1, v1 = Decimal.TryParse("1,5", NumberStyles.Number, inv)
        ok1 |> equal true
        v1 |> equal 15M
        let ok2, _ = Decimal.TryParse("1e3", NumberStyles.Number, inv)
        ok2 |> equal false

    testCase "Decimal G format keeps the scale without a precision" <| fun () ->
        let inv = CultureInfo.InvariantCulture
        (1.10M).ToString("G", inv) |> equal "1.10"
        (0.00M).ToString("G", inv) |> equal "0.00"
        (1.10M).ToString("G5", inv) |> equal "1.1"
        (123456M).ToString("G3", inv) |> equal "1.23E+05"
        (0.0001234M).ToString("G3", inv) |> equal "0.000123"
        (2.5M).ToString("G1", inv) |> equal "3"
        (1.5M).ToString("G1", inv) |> equal "2"

    testCase "Decimal max returns the first of two equal values" <| fun () ->
        let inv = CultureInfo.InvariantCulture
        string (max 1.0M 1.00M) |> equal "1.0"
        string (min 1.0M 1.00M) |> equal "1.00"
        string (Math.Max(1.0M, 1.00M)) |> equal "1.0"
        string (Math.Min(1.0M, 1.00M)) |> equal "1.00"

    testCase "Decimal static conversions truncate and check the range" <| fun () ->
        Decimal.ToInt32 2.9M |> equal 2
        Decimal.ToInt32 -2.9M |> equal -2
        Decimal.ToInt64 -2.9M |> equal -2L
        Decimal.ToInt64 9223372036854775807.5M |> equal 9223372036854775807L
        Decimal.ToUInt64 18446744073709551615M |> equal 18446744073709551615UL
        Decimal.ToInt16 32767.5M |> equal 32767s
        Decimal.ToUInt16 65535.9M |> equal 65535us
        Decimal.ToByte 255.9M |> equal 255uy
        Decimal.ToSByte -128.9M |> equal -128y
        Decimal.ToUInt32 4294967295.9M |> equal 4294967295u
        Decimal.ToDouble 0.1M |> equal 0.1
        Decimal.ToSingle 1.5M |> equal 1.5f
        (fun () -> Decimal.ToInt32 2147483648M) |> throwsError ""
        (fun () -> Decimal.ToByte -1M) |> throwsError ""
        Decimal.ToUInt64 -0.5M |> equal 0UL

    testCase "Decimal rounding keeps the requested scale" <| fun () ->
        string (Math.Round(1.20001M, 2)) |> equal "1.20"
        string (Math.Round(1.2M, 3)) |> equal "1.2"
        string (Math.Round(1.99M, 1)) |> equal "2.0"
        string (Math.Floor 1.50M) |> equal "1"
        string (Math.Ceiling 1.50M) |> equal "2"
        string (Math.Truncate 1.50M) |> equal "1"

    testCase "Decimal rounding is half to even when a trailing zero follows the 5" <| fun () ->
        Math.Round 2.50M |> equal 2.M
        Math.Round 0.50M |> equal 0.M
        Math.Round(1.250M, 1) |> equal 1.2M
        Math.Round(0.050M, 1) |> equal 0.0M
        Math.Round(0.0050M, 2) |> equal 0.00M

    testCase "Decimal pown works" <| fun () ->
        pown 2.2M 3 |> equal 10.648M

    testCase "Int64 Infix add can be generated" <| fun () ->
        4L + 2L |> equal 6L

    testCase "Int64 Infix subtract can be generated" <| fun () ->
        4L - 2L |> equal 2L

    testCase "Int64 Infix multiply can be generated" <| fun () ->
        4L * 2L |> equal 8L

    testCase "Int64 Infix divide can be generated" <| fun () ->
        4L / 2L |> equal 2L

    testCase "Int64 Integer division doesn't produce floats" <| fun () ->
        5. / 2. |> equal 2.5
        5L / 2L |> equal 2L
        5L / 3L |> equal 1L
        // float 5L / 2. |> equal 2.5 // TODO: Number conversion

    testCase "Int64 Infix modulo can be generated" <| fun () ->
        4L % 3L |> equal 1L
        5L % 3L |> equal 2L

    testCase "Int64 Infix modulo with negative numbers" <| fun () ->
        -5L % 3L |> equal -2L
        5L % -3L |> equal 2L
        -5L % -3L |> equal -2L

    testCase "Int64 Evaluation order is preserved by generated code" <| fun () ->
        (4L - 2L) * 2L + 1L |> equal 5L

    testCase "Int64 Bitwise and can be generated" <| fun () ->
        6L &&& 2L |> equal 2L

    testCase "Int64 Bitwise or can be generated" <| fun () ->
        4L ||| 2L |> equal 6L

    testCase "Int64 Bitwise shift left can be generated" <| fun () ->
        4L <<< 2 |> equal 16L

    testCase "Int64 Bitwise shift right can be generated" <| fun () ->
        4L >>> 2 |> equal 1L

    testCase "UInt64 Bitwise shift right can be generated" <| fun () -> // See #1482
      15210016002388773605UL >>> 33 |> equal 1770678907UL

    testCase "64-bit shift count is masked to 6 bits" <| fun () ->
        1L <<< 65 |> equal 2L
        -8L >>> -1 |> equal -1L
        let mutable n = 65
        1L <<< n |> equal 2L
        1UL <<< n |> equal 2UL
        1n <<< n |> equal 2n
        1un <<< n |> equal 2un
        1I <<< n |> equal 36893488147419103232I
        n <- -1
        -8L >>> n |> equal -1L

    testCase "Int64 and UInt64 arithmetic wraps to 64 bits" <| fun () ->
        let mutable i = Int64.MaxValue
        let mutable minI = Int64.MinValue
        let mutable u = UInt64.MaxValue
        let mutable one = 1L
        let mutable oneU = 1UL
        i + one |> equal Int64.MinValue
        minI - one |> equal Int64.MaxValue
        i * 2L |> equal -2L
        u + oneU |> equal 0UL
        0UL - oneU |> equal UInt64.MaxValue
        u * u |> equal 1UL
        -minI |> equal Int64.MinValue
        ~~~one |> equal -2L
        ~~~minI |> equal Int64.MaxValue
        ~~~oneU |> equal 18446744073709551614UL
        ~~~u |> equal 0UL

    testCase "Int64 and UInt64 shifts wrap to 64 bits" <| fun () ->
        let mutable i = Int64.MaxValue
        let mutable minI = Int64.MinValue
        let mutable u = UInt64.MaxValue
        let mutable n = 1
        i <<< 1 |> equal -2L
        i <<< n |> equal -2L
        u <<< 63 |> equal 9223372036854775808UL
        u <<< n |> equal 18446744073709551614UL
        i <<< 0 |> equal i
        i <<< 64 |> equal i
        u >>> 64 |> equal u
        n <- 64
        i <<< n |> equal i
        u >>> n |> equal u
        n <- 63
        minI >>> n |> equal -1L
        u >>> n |> equal 1UL
        n <- -63
        u >>> n |> equal 9223372036854775807UL
        minI >>> n |> equal -4611686018427387904L

    testCase "Int64 and UInt64 bitwise operations keep the range of the type" <| fun () ->
        let mutable i = -1L
        let mutable m = 0x00FF00FF00FF00FFL
        let mutable u = UInt64.MaxValue
        i &&& m |> equal m
        i ||| m |> equal -1L
        i ^^^ m |> equal -71777214294589696L
        u &&& 0x8000000000000000UL |> equal 9223372036854775808UL
        u ^^^ 1UL |> equal 18446744073709551614UL
        u ||| 0UL |> equal u

    testCase "Int64 abs works" <| fun () ->
        abs -4L |> equal 4L

    testCase "Big integers addition works" <| fun () ->
        let x = 59823749821707124891298739821798327321028091380980I
        let y = bigint 1L
        let z = 1I
        (x + y + z) |> equal 59823749821707124891298739821798327321028091380982I

    testCase "BigInt Infix add can be generated" <| fun () ->
        4I + 2I |> equal 6I

    testCase "BigInt Infix subtract can be generated" <| fun () ->
        4I - 2I |> equal 2I

    testCase "BigInt Infix multiply can be generated" <| fun () ->
        4I * 2I |> equal 8I

    testCase "BigInt Infix divide can be generated" <| fun () ->
        4I / 2I |> equal 2I

    testCase "BigInt Integer division doesn't produce floats" <| fun () ->
        5. / 2. |> equal 2.5
        5I / 2I |> equal 2I
        5I / 3I |> equal 1I
        // float 5I / 2. |> equal 2.5

    testCase "BigInt Infix modulo can be generated" <| fun () ->
        4I % 3I |> equal 1I
        5I % 3I |> equal 2I

    testCase "BigInt Infix modulo with negative numbers" <| fun () ->
        -5I % 3I |> equal -2I
        5I % -3I |> equal 2I
        -5I % -3I |> equal -2I

    testCase "BigInt.DivRem works" <| fun () -> // See #1744
        let quotient,remainder = bigint.DivRem(5I,2I)
        2I |> equal quotient
        1I |> equal remainder

    testCase "BigInt Evaluation order is preserved by generated code" <| fun () ->
        (4I - 2I) * 2I + 1I |> equal 5I

    testCase "BigInt Bitwise and can be generated" <| fun () ->
        6I &&& 2I |> equal 2I

    testCase "BigInt Bitwise or can be generated" <| fun () ->
        4I ||| 2I |> equal 6I

    testCase "BigInt Bitwise xor can be generated" <| fun () ->
        6I ^^^ 2I |> equal 4I

    testCase "BigInt Bitwise shift left can be generated" <| fun () ->
        4I <<< 2 |> equal 16I

    testCase "BigInt Bitwise shift right can be generated" <| fun () ->
        4I >>> 2 |> equal 1I

    testCase "BigInt abs works" <| fun () ->
        abs -4I |> equal 4I

    testCase "abs works" <| fun () ->
        abs -4 |> equal 4

    testCase "abs of the minimum value of a signed integer throws OverflowException" <| fun () ->
        let mutable i8 = SByte.MinValue
        let mutable i16 = Int16.MinValue
        let mutable i32 = Int32.MinValue
        let mutable i64 = Int64.MinValue
        let mutable n = nativeint Int64.MinValue
        raisedExceptionType (fun () -> abs i8) |> equal "OverflowException"
        raisedExceptionType (fun () -> abs i16) |> equal "OverflowException"
        raisedExceptionType (fun () -> abs i32) |> equal "OverflowException"
        raisedExceptionType (fun () -> abs i64) |> equal "OverflowException"
        raisedExceptionType (fun () -> abs n) |> equal "OverflowException"
        raisedExceptionType (fun () -> Math.Abs i32) |> equal "OverflowException"
        raisedExceptionType (fun () -> Math.Abs i64) |> equal "OverflowException"
        abs (i8 + 1y) |> equal 127y
        abs (i32 + 1) |> equal Int32.MaxValue
        abs (i64 + 1L) |> equal Int64.MaxValue
        abs (bigint i64) |> equal 9223372036854775808I
        -i32 |> equal Int32.MinValue

    testCase "round works" <| fun () ->
        round -12.5 |> equal -12.
        round 1.5 |> equal 2.
        round 1.535 |> equal 2.
        round 1.525 |> equal 2.

    testCase "ceil works" <| fun () ->
        ceil 11.25 |> equal 12.
        ceil -11.25 |> equal -11.
        Math.Ceiling 11.25 |> equal 12.

    testCase "floor works" <| fun () ->
        floor 11.75 |> equal 11.
        floor -11.75 |> equal -12.
        Math.Floor 11.25 |> equal 11.

    testCase "pown works" <| fun () ->
        pown 2.2 3 |> checkTo3dp 10648.

    testCase "pown works with integers" <| fun () ->
        let mutable two = 2
        let mutable twoL = 2L
        pown two 30 |> equal 1073741824
        pown -two 31 |> equal Int32.MinValue
        pown two -1 |> equal 0
        pown -1 -3 |> equal -1
        pown 2uy 7 |> equal 128uy
        pown 2u 31 |> equal 2147483648u
        pown twoL 62 |> equal 4611686018427387904L
        pown -twoL 63 |> equal Int64.MinValue
        pown 3L 39 |> equal 4052555153018976267L
        pown twoL -1 |> equal 0L
        pown 2UL 63 |> equal 9223372036854775808UL
        pown 2I 100 |> equal 1267650600228229401496703205376I
        pown 2I -1 |> equal 0I

    testCase "pown throws OverflowException when the result is out of range" <| fun () ->
        let mutable two = 2
        let mutable twoL = 2L
        raisedExceptionType (fun () -> pown two 31) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown -two 32) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown -3 21) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 46341 two) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2y 7) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2uy 8) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2s 15) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2us 16) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2u 32) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown twoL 63) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 3L 40) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2UL 64) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2n 63) |> equal "OverflowException"
        raisedExceptionType (fun () -> pown 2un 64) |> equal "OverflowException"

    testCase "pown of zero with a negative exponent throws DivideByZeroException" <| fun () ->
        let mutable zero = 0
        let mutable zeroL = 0L
        throwsError "Attempted to divide by zero." (fun () -> pown zero -1)
        throwsError "Attempted to divide by zero." (fun () -> pown zeroL -1)

    testCase "pow works" <| fun () ->
        2.2 ** 3.0 |> checkTo3dp 10648.

    testCase "sqrt works" <| fun () ->
        sqrt 4.5 |> checkTo3dp 2121.

    // As per https://github.com/dotnet/corefx/blob/master/src/System.Runtime.Extensions/tests/System/Math.cs#L217
    testCase "sqrt matches .net core implementation" <| fun () ->
        checkTo3dp 1732. (sqrt 3.0)
        sqrt 0.0  |> equal 0.0
        isNaN (sqrt -3.0) |> equal true
        isNaN (sqrt Double.NaN) |> equal true
        isNaN (sqrt negativeInfinity) |> equal true
        sqrt positiveInfinity |> equal positiveInfinity

    testCase "Double.Parse works with IFormatProvider" <| fun () ->
        // culture compiles to { } for now and it is ignored on the call-site
        let culture = Globalization.CultureInfo.InvariantCulture
        let result = Double.Parse("10.5", culture)
        result |> equal 10.5

    testCase "float32 arithmetic rounds every operation like .NET" <| fun () ->
        let a, b, c = 1.5f, 1.2f, 3.3f
        (a + b) * c |> equal 8.9099998f
        a + b + c |> equal 6.f
        0.1f + 0.2f |> equal 0.3f
        16777216.f + 1.f |> equal 16777216.f
        1.f / 3.f |> equal 0.33333334f
        5.5f % 2.2f |> equal 1.0999999f
        -(a + b) |> equal -2.7f
        let arr = [| 0.f |]
        arr.[0] <- a * c
        arr.[0] |> equal 4.95f

    testCase "float32 conversions round like .NET" <| fun () ->
        float32 2.7 |> equal 2.7f
        float32 16777217 |> equal 16777216.f
        float32 16777217L |> equal 16777216.f
        float32 2.7M |> equal 2.7f
        float32 "2.7" |> equal 2.7f
        Single.Parse("2.7", CultureInfo.InvariantCulture) |> equal 2.7f
        let mutable parsed = 0.f
        Single.TryParse("2.7", NumberStyles.Float, CultureInfo.InvariantCulture, &parsed) |> equal true
        parsed |> equal 2.7f

    testCase "Single.Parse works with IFormatProvider" <| fun () ->
        // culture compiles to { } for now and it is ignored on the call-site
        let culture = Globalization.CultureInfo.InvariantCulture
        let result = Single.Parse("10.5", culture)
        float result |> equal 10.5

    testCase "acos works" <| fun () ->
        acos 0.25 |> checkTo3dp 1318.

    testCase "asin works" <| fun () ->
        asin 0.25 |> checkTo3dp 252.

    testCase "atan works" <| fun () ->
        atan 0.25 |> checkTo3dp 244.

    testCase "atan2 works" <| fun () ->
        atan2 90. 15. |> checkTo3dp 1405.

    testCase "cos works" <| fun () ->
        cos 0.25 |> checkTo3dp 968.

    testCase "sin works" <| fun () ->
        sin 0.25 |> checkTo3dp 247.

    testCase "tan works" <| fun () ->
        tan 0.25 |> checkTo3dp 255.

    testCase "cosh works" <| fun () ->
        cosh 0.25 |> checkTo3dp 1031.

    testCase "sinh works" <| fun () ->
        sinh 0.25 |> checkTo3dp 252.

    testCase "tanh works" <| fun () ->
        tanh 0.25 |> checkTo3dp 244.

    testCase "exp works" <| fun () ->
        exp 8.0 |> checkTo3dp 2980957.

    // https://github.com/dotnet/corefx/blob/master/src/System.Runtime.Extensions/tests/System/Math.cs#L228
    testCase "log works" <| fun () ->
        log 232.12 |> checkTo3dp 5447.
        checkTo3dp 1098. (log 3.0)
        log 0.0 |> equal negativeInfinity
        isNaN (log -2.0) |> equal true
        isNaN (log Double.NaN) |> equal true
        isNaN (log negativeInfinity) |> equal true
        log positiveInfinity |> equal positiveInfinity

    // https://github.com/dotnet/corefx/blob/master/src/System.Runtime.Extensions/tests/System/Math.cs#L239
    testCase "Math.Log with base works" <| fun () ->
        Math.Log(8.0, 2.0) |> equal 3.0
        Math.Log(3.0, 3.0) |> equal 1.0
        Math.Log(14., 3.0) |> checkTo3dp 2402.
        Math.Log(0.0, 3.0) |> equal negativeInfinity
        Math.Log(positiveInfinity, 3.0) |> equal positiveInfinity
        isNaN (Math.Log(-3.0, 3.0)) |> equal true
        isNaN (Math.Log(Double.NaN, 3.0)) |> equal true
        isNaN (Math.Log(negativeInfinity, 3.0)) |> equal true

    testCase "log10 works" <| fun () ->
        log10 232.12 |> checkTo3dp 2365.

    testCase "Math.PI works" <| fun () ->
        checkTo3dp 3141. Math.PI

    testCase "Math.E works" <| fun () ->
        checkTo3dp 2718. Math.E

    testCase "Math.Abs works" <| fun () ->
        Math.Abs -4 |> equal 4

    testCase "Math.Pow works" <| fun () ->
        Math.Pow(2.2, 3.0) |> checkTo3dp 10648.

    testCase "Math.Sqrt works" <| fun () ->
        Math.Sqrt 4.5 |> checkTo3dp 2121.

    testCase "Math.Round works" <| fun () ->
        Math.Round -12.5 |> equal -12.
        Math.Round 1.425 |> equal 1.
        Math.Round -1.425 |> equal -1.
        Math.Round 1.546 |> equal 2.
        Math.Round -1.546 |> equal -2.

    testCase "Math.Round with digits works" <| fun () ->
        Math.Round(1.426, 2) |> equal 1.43
        Math.Round(1.426, 1) |> equal 1.4
        Math.Round(-1.426, 2) |> equal -1.43
        Math.Round(-1.426, 1) |> equal -1.4

    testCase "Math.Round rounds the exact value" <| fun () -> // See #5251
        Math.Round 2.500000001 |> equal 3.
        Math.Round 3.4999999999 |> equal 3.
        Math.Round -2.500000001 |> equal -3.
        Math.Round -3.4999999999 |> equal -3.
        Math.Round 2.5 |> equal 2.
        Math.Round 3.5 |> equal 4.
        Math.Round 0.49999999999999994 |> equal 0.
        1. / Math.Round(-0.5) |> equal -infinity
        Math.Round(1.2500000001, 1) |> equal 1.3
        Math.Round(2.0000000050001, 8) |> equal 2.00000001
        Math.Round(2.675, 2) |> equal 2.68
        Math.Round(123456.785, 2) |> equal 123456.78
        round 2.500000001 |> equal 3.
        round 3.4999999999 |> equal 3.
        Convert.ToInt32 2.500000001 |> equal 3
        Convert.ToInt32 3.4999999999 |> equal 3
        MathF.Round 2.500001f |> equal 3.f
        MathF.Round 3.499999f |> equal 3.f
        MathF.Round 2.5f |> equal 2.f

    testCase "Math.Round validates its digits" <| fun () ->
        (fun () -> Math.Round(1., 16)) |> throwsAnyError
        (fun () -> Math.Round(1., -1)) |> throwsAnyError
        (fun () -> MathF.Round(1.f, 7)) |> throwsAnyError
        Math.Round(1.2345678901234567, 15) |> equal 1.234567890123457
        Math.Round(1e16, 2) |> equal 1e16

    testCase "Math.Round with MidpointRounding works" <| fun () ->
        let round mode = [ 2.5; -2.5; 3.5; -3.5; 2.4; -2.6; 0.5; -0.5 ] |> List.map (fun x -> Math.Round(x, (mode: MidpointRounding)))
        round MidpointRounding.ToEven |> equal [ 2.; -2.; 4.; -4.; 2.; -3.; 0.; -0. ]
        round MidpointRounding.AwayFromZero |> equal [ 3.; -3.; 4.; -4.; 2.; -3.; 1.; -1. ]
        round MidpointRounding.ToZero |> equal [ 2.; -2.; 3.; -3.; 2.; -2.; 0.; -0. ]
        round MidpointRounding.ToNegativeInfinity |> equal [ 2.; -3.; 3.; -4.; 2.; -3.; 0.; -1. ]
        round MidpointRounding.ToPositiveInfinity |> equal [ 3.; -2.; 4.; -3.; 3.; -2.; 1.; -0. ]
        Math.Round(0.49999999999999994, MidpointRounding.AwayFromZero) |> equal 0.
        Math.Round(4503599627370497., MidpointRounding.AwayFromZero) |> equal 4503599627370497.
        1. / Math.Round(-0.4, MidpointRounding.AwayFromZero) |> equal -infinity

    testCase "Math.Round with digits and MidpointRounding works" <| fun () ->
        let round mode = [ 1.25, 1; -1.25, 1; 1.235, 2; 2.675, 2; -2.675, 2; 1.426, 2; 0.125, 2; -1.005, 2 ] |> List.map (fun (x, d) -> Math.Round(x, d, (mode: MidpointRounding)))
        round MidpointRounding.ToEven |> equal [ 1.2; -1.2; 1.24; 2.68; -2.68; 1.43; 0.12; -1. ]
        round MidpointRounding.AwayFromZero |> equal [ 1.3; -1.3; 1.24; 2.68; -2.68; 1.43; 0.13; -1. ]
        round MidpointRounding.ToZero |> equal [ 1.2; -1.2; 1.23; 2.67; -2.67; 1.42; 0.12; -1. ]
        round MidpointRounding.ToNegativeInfinity |> equal [ 1.2; -1.3; 1.23; 2.67; -2.68; 1.42; 0.12; -1.01 ]
        round MidpointRounding.ToPositiveInfinity |> equal [ 1.3; -1.2; 1.24; 2.68; -2.67; 1.43; 0.13; -1. ]
        Math.Round(1e17, 2, MidpointRounding.AwayFromZero) |> equal 1e17

    testCase "Math.Round with MidpointRounding.ToEven rounds the exact value" <| fun () ->
        Math.Round(2.500000001, MidpointRounding.ToEven) |> equal 3.
        Math.Round(-2.500000001, MidpointRounding.ToEven) |> equal -3.
        Math.Round(2.499999999, MidpointRounding.ToEven) |> equal 2.
        Math.Round(1.015, 2, MidpointRounding.ToEven) |> equal 1.01
        Math.Round(1.015, 2, MidpointRounding.AwayFromZero) |> equal 1.01
        Math.Round(1.025, 2, MidpointRounding.ToEven) |> equal 1.02
        1. / Math.Round(-0.5, MidpointRounding.ToEven) |> equal -infinity
        1. / Math.Round(-0.04, 1, MidpointRounding.ToEven) |> equal -infinity

    testCase "Math.Round with MidpointRounding keeps NaN and infinities" <| fun () ->
        let modes = [ MidpointRounding.ToEven; MidpointRounding.AwayFromZero; MidpointRounding.ToZero; MidpointRounding.ToNegativeInfinity; MidpointRounding.ToPositiveInfinity ]
        for mode in modes do
            Double.IsNaN(Math.Round(nan, mode)) |> equal true
            Double.IsNaN(Math.Round(nan, 2, mode)) |> equal true
            Math.Round(infinity, mode) |> equal infinity
            Math.Round(-infinity, 2, mode) |> equal -infinity

    testCase "Math.Round with MidpointRounding validates its arguments" <| fun () ->
        (fun () -> Math.Round(1.5, enum<MidpointRounding> 5)) |> throwsAnyError
        (fun () -> Math.Round(1e17, enum<MidpointRounding> 5)) |> throwsAnyError
        (fun () -> Math.Round(nan, enum<MidpointRounding> 5)) |> throwsAnyError
        (fun () -> Math.Round(1.5, 2, enum<MidpointRounding> -1)) |> throwsAnyError
        (fun () -> Math.Round(1.5, 16, MidpointRounding.AwayFromZero)) |> throwsAnyError
        (fun () -> Math.Round(1.5, -1, MidpointRounding.ToEven)) |> throwsAnyError
        (fun () -> Math.Round(nan, 16, MidpointRounding.ToEven)) |> throwsAnyError
        Math.Round(1.5, 15, MidpointRounding.AwayFromZero) |> equal 1.5

    testCase "Math.Round with digits and MidpointRounding skips mode validation for unrounded values" <| fun () ->
        Math.Round(1e17, 2, enum<MidpointRounding> 5) |> equal 1e17
        Math.Round(infinity, 2, enum<MidpointRounding> 5) |> equal infinity
        Double.IsNaN(Math.Round(nan, 2, enum<MidpointRounding> 5)) |> equal true

    testCase "MathF.Round with MidpointRounding works" <| fun () ->
        MathF.Round(2.5f, MidpointRounding.AwayFromZero) |> equal 3.f
        MathF.Round(-2.5f, MidpointRounding.AwayFromZero) |> equal -3.f
        MathF.Round(2.5f, MidpointRounding.ToEven) |> equal 2.f
        MathF.Round(2.5f, MidpointRounding.ToZero) |> equal 2.f
        MathF.Round(-2.5f, MidpointRounding.ToNegativeInfinity) |> equal -3.f
        MathF.Round(-2.5f, MidpointRounding.ToPositiveInfinity) |> equal -2.f
        MathF.Round(1.5f, 6, MidpointRounding.AwayFromZero) |> equal 1.5f
        MathF.Round(1e9f, 2, enum<MidpointRounding> 5) |> equal 1e9f
        (fun () -> MathF.Round(1.5f, 7, MidpointRounding.AwayFromZero)) |> throwsAnyError
        (fun () -> MathF.Round(1e9f, enum<MidpointRounding> 5)) |> throwsAnyError

    testCase "Math.Truncate works" <| fun () ->
        Math.Truncate -12.5 |> equal -12.
        Math.Truncate 1.425 |> equal 1.
        Math.Truncate -1.425 |> equal -1.
        Math.Truncate 1.546 |> equal 1.
        Math.Truncate -1.546 |> equal -1.

    testCase "Math.Ceil works" <| fun () ->
        Math.Ceiling 11.25 |> equal 12.

    testCase "Math.Floor works" <| fun () ->
        Math.Floor 11.75 |> equal 11.

    testCase "Math.Acos works" <| fun () ->
        Math.Acos 0.25 |> checkTo3dp 1318.

    testCase "Math.Asin works" <| fun () ->
        Math.Asin 0.25 |> checkTo3dp 252.

    testCase "Math.Atan works" <| fun () ->
        Math.Atan 0.25 |> checkTo3dp 244.

    testCase "Math.Atan2 works" <| fun () ->
        Math.Atan2(90., 15.) |> checkTo3dp 1405.

    testCase "Math.Cos works" <| fun () ->
        Math.Cos(0.1 * Math.PI) |> checkTo3dp 951.

    testCase "Math.Sin works" <| fun () ->
        Math.Sin(0.25 * Math.PI) |> checkTo3dp 707.

    testCase "Math.Tan works" <| fun () ->
        Math.Tan(0.5) |> checkTo3dp 546.

    testCase "Math.Exp works" <| fun () ->
        Math.Exp 8.0 |> checkTo3dp 2980957.

    testCase "Math.Log works" <| fun () ->
        Math.Log 232.12 |> checkTo3dp 5447.

    testCase "Math.Log2 works" <| fun () ->
        Math.Log2 8.0 |> checkTo3dp 3000.

    testCase "Math.log10 works" <| fun () ->
        Math.Log10 232.12 |> checkTo3dp 2365.

    testCase "BigInt.Log works" <| fun () ->
        bigint.Log 123I |> checkTo3dp 4812.

    testCase "BigInt.Log with base works" <| fun () ->
        bigint.Log(123I, 10.0) |> checkTo3dp 2089.

    testCase "BigInt.Log10 works" <| fun () ->
        bigint.Log10 123I |> checkTo3dp 2089.

    testCase "Numeric Log2 works" <| fun () ->
        SByte.Log2 8y |> equal 3y
        Int16.Log2 8s |> equal 3s
        Int32.Log2 8  |> equal 3
        Int64.Log2 8L |> equal 3L
        Byte.Log2 8uy |> equal 3uy
        UInt16.Log2 8us |> equal 3us
        UInt32.Log2 8u  |> equal 3u
        UInt64.Log2 8UL |> equal 3UL
        Double.Log2 8.0 |> equal 3.0
        Single.Log2 8.0f |> equal 3.0f
        bigint.Log2 8I |> equal 3I

    testCase "Numeric Min works" <| fun () ->
        SByte.Min(-4y, 3y) |> equal -4y
        Int16.Min(-4s, 3s) |> equal -4s
        Int32.Min(-4, 3)  |> equal -4
        Int64.Min(-4L, 3L) |> equal -4L
        Byte.Min(4uy, 3uy) |> equal 3uy
        UInt16.Min(4us, 3us) |> equal 3us
        UInt32.Min(4u, 3u)  |> equal 3u
        UInt64.Min(4UL, 3UL) |> equal 3UL
        Double.Min(-4.0, 3.0) |> equal -4.0
        Single.Min(-4.0f, 3.0f) |> equal -4.0f
        Decimal.Min(-4.0M, 3.0M) |> equal -4.0M
        bigint.Min(-4I, 3I) |> equal -4I

    testCase "Numeric Max works" <| fun () ->
        SByte.Max(-4y, 3y) |> equal 3y
        Int16.Max(-4s, 3s) |> equal 3s
        Int32.Max(-4, 3)  |> equal 3
        Int64.Max(-4L, 3L) |> equal 3L
        Byte.Max(4uy, 3uy) |> equal 4uy
        UInt16.Max(4us, 3us) |> equal 4us
        UInt32.Max(4u, 3u)  |> equal 4u
        UInt64.Max(4UL, 3UL) |> equal 4UL
        Double.Max(-4.0, 3.0) |> equal 3.0
        Single.Max(-4.0f, 3.0f) |> equal 3.0f
        Decimal.Max(-4.0M, 3.0M) |> equal 3.0M
        bigint.Max(-4I, 3I) |> equal 3I

    testCase "Numeric MinMagnitude works" <| fun () ->
        SByte.MinMagnitude(-4y, 3y) |> equal 3y
        Int16.MinMagnitude(-4s, 3s) |> equal 3s
        Int32.MinMagnitude(-4, 3)  |> equal 3
        Int64.MinMagnitude(-4L, 3L) |> equal 3L
        Double.MinMagnitude(-4.0, 3.0) |> equal 3.0
        Single.MinMagnitude(-4.0f, 3.0f) |> equal 3.0f
        Decimal.MinMagnitude(-4.0M, 3.0M) |> equal 3.0M
        bigint.MinMagnitude(-4I, 3I) |> equal 3I

    testCase "Numeric MaxMagnitude works" <| fun () ->
        SByte.MaxMagnitude(-4y, 3y) |> equal -4y
        Int16.MaxMagnitude(-4s, 3s) |> equal -4s
        Int32.MaxMagnitude(-4, 3)  |> equal -4
        Int64.MaxMagnitude(-4L, 3L) |> equal -4L
        Double.MaxMagnitude(-4.0, 3.0) |> equal -4.0
        Single.MaxMagnitude(-4.0f, 3.0f) |> equal -4.0f
        Decimal.MaxMagnitude(-4.0M, 3.0M) |> equal -4.0M
        bigint.MaxMagnitude(-4I, 3I) |> equal -4I

    testCase "Numeric Min/Max/MinMagnitude/MaxMagnitude propagate NaN" <| fun () ->
        Double.IsNaN(Double.Min(nan, 1.0)) |> equal true
        Double.IsNaN(Double.Min(1.0, nan)) |> equal true
        Double.IsNaN(Double.Max(nan, 1.0)) |> equal true
        Double.IsNaN(Double.Max(1.0, nan)) |> equal true
        Double.IsNaN(Double.MinMagnitude(nan, 1.0)) |> equal true
        Double.IsNaN(Double.MinMagnitude(1.0, nan)) |> equal true
        Double.IsNaN(Double.MaxMagnitude(nan, 1.0)) |> equal true
        Double.IsNaN(Double.MaxMagnitude(1.0, nan)) |> equal true

    testCase "Numeric Clamp works" <| fun () ->
        SByte.Clamp(5y, -4y, 3y) |> equal 3y
        Int16.Clamp(5s, -4s, 3s) |> equal 3s
        Int32.Clamp(5, -4, 3)  |> equal 3
        Int64.Clamp(5L, -4L, 3L) |> equal 3L
        Byte.Clamp(5uy, 3uy, 4uy) |> equal 4uy
        UInt16.Clamp(5us, 3us, 4us) |> equal 4us
        UInt32.Clamp(5u, 3u, 4u)  |> equal 4u
        UInt64.Clamp(5UL, 3UL, 4UL) |> equal 4UL
        Double.Clamp(5.0, -4.0, 3.0) |> equal 3.0
        Single.Clamp(5.0f, -4.0f, 3.0f) |> equal 3.0f
        Decimal.Clamp(5.0M, -4.0M, 3.0M) |> equal 3.0M
        bigint.Clamp(5I, -4I, 3I) |> equal 3I

    testCase "Math.Clamp works" <| fun () ->
        Math.Clamp(5y, -4y, 3y) |> equal 3y
        Math.Clamp(5s, -4s, 3s) |> equal 3s
        Math.Clamp(5, -4, 3)  |> equal 3
        Math.Clamp(5L, -4L, 3L) |> equal 3L
        Math.Clamp(5uy, 3uy, 4uy) |> equal 4uy
        Math.Clamp(5us, 3us, 4us) |> equal 4us
        Math.Clamp(5u, 3u, 4u)  |> equal 4u
        Math.Clamp(5UL, 3UL, 4UL) |> equal 4UL
        Math.Clamp(5.0, -4.0, 3.0) |> equal 3.0
        Math.Clamp(5.0f, -4.0f, 3.0f) |> equal 3.0f
        Math.Clamp(5.0M, -4.0M, 3.0M) |> equal 3.0M

    testCase "Math.Min works" <| fun () ->
        Math.Min(-4.0, 3.0) |> equal -4.0
        MathF.Min(-4.0f, 3.0f) |> equal -4.0f

    testCase "Math.Max works" <| fun () ->
        Math.Max(-4.0, 3.0) |> equal 3.0
        MathF.Max(-4.0f, 3.0f) |> equal 3.0f

    testCase "Math.MinMagnitude works" <| fun () ->
        Math.MinMagnitude(-4.0, 3.0) |> equal 3.0
        MathF.MinMagnitude(-4.0f, 3.0f) |> equal 3.0f

    testCase "Math.MaxMagnitude works" <| fun () ->
        Math.MaxMagnitude(-4.0, 3.0) |> equal -4.0
        MathF.MaxMagnitude(-4.0f, 3.0f) |> equal -4.0f

    testCase "Math.Min/Max/MinMagnitude/MaxMagnitude propagate NaN" <| fun () ->
        Double.IsNaN(Math.Min(nan, 1.0)) |> equal true
        Double.IsNaN(Math.Min(1.0, nan)) |> equal true
        Double.IsNaN(Math.Max(nan, 1.0)) |> equal true
        Double.IsNaN(Math.Max(1.0, nan)) |> equal true
        Double.IsNaN(Math.MinMagnitude(nan, 1.0)) |> equal true
        Double.IsNaN(Math.MinMagnitude(1.0, nan)) |> equal true
        Double.IsNaN(Math.MaxMagnitude(nan, 1.0)) |> equal true
        Double.IsNaN(Math.MaxMagnitude(1.0, nan)) |> equal true

    // fable-compiler-js (used by both the npm package and the Standalone build) loses the sign
    // when printing a `-0.0` literal, so this can only be tested against Fable.Cli.
#if !NPM_PACKAGE_FABLE_COMPILER_JAVASCRIPT
    testCase "Math.Min/Max prefer +0.0 over -0.0 regardless of operand order" <| fun () ->
        Double.IsPositiveInfinity(1.0 / Math.Max(0.0, -0.0)) |> equal true
        Double.IsPositiveInfinity(1.0 / Math.Max(-0.0, 0.0)) |> equal true
        Double.IsNegativeInfinity(1.0 / Math.Min(0.0, -0.0)) |> equal true
        Double.IsNegativeInfinity(1.0 / Math.Min(-0.0, 0.0)) |> equal true
#endif

    testCase "incr works" <| fun () ->
        let i = ref 5
        incr i
        !i |> equal 6

    testCase "decr works" <| fun () ->
        let i = ref 5
        decr i
        !i |> equal 4

    testCase "incr wraps and evaluates its argument once" <| fun () ->
        let mutable calls = 0
        let cell = ref 2147483647
        let getCell () =
            calls <- calls + 1
            cell
        incr (getCell ())
        cell.Value |> equal -2147483648
        calls |> equal 1

    testCase "Long integers equality works" <| fun () ->
        let x = 5L
        let y = 5L
        let z = 6L
        (x = y) |> equal true
        (y = z) |> equal false
        equals y x |> equal true
        equals z x |> equal false

    testCase "Long integers comparison works" <| fun () ->
        let x = 5L
        let y = 5L
        let z = 6L
        compare x y |> equal 0
        compare y z |> equal -1
        compareTo y x |> equal 0
        compareTo z x |> equal 1

    testCase "bigint equality works" <| fun () ->
        let a = 9007199254740992I
        let b = 9007199254740993I
        (a = b) |> equal false

    testCase "Big integers equality works" <| fun () ->
        let x = 59823749821707124891298739821798327321028091380980I
        let y = 59823749821707124891298739821798327321028091380980I
        let z = 59823749821707124891298739821798327321028091380981I
        (x = y) |> equal true
        (y = z) |> equal false
        equals y x |> equal true
        equals z x |> equal false

    testCase "Big integers comparison works" <| fun () ->
        let x = 5I
        let y = 5I
        let z = 6I
        compare x y |> equal 0
        compare y z |> equal -1
        compareTo y x |> equal 0
        compareTo z x |> equal 1

    testCase "Big integer to byte array works" <| fun () ->
        // values with high bit both 0 and 1 for different array lengths
        32767I.ToByteArray() |> equal [|255uy; 127uy|]
        32768I.ToByteArray() |> equal [|0uy; 128uy; 0uy|]
        -32768I.ToByteArray() |> equal [|0uy; 128uy|]
        -32769I.ToByteArray() |> equal [|255uy; 127uy; 255uy|]
        // large numbers
        111222333444555666777888999I.ToByteArray() |> equal [|231uy; 216uy; 2uy; 164uy; 86uy; 149uy; 8uy; 199uy; 62uy; 0uy; 92uy|]
        -111222333444555666777888999I.ToByteArray() |> equal [|25uy; 39uy; 253uy; 91uy; 169uy; 106uy; 247uy; 56uy; 193uy; 255uy; 163uy|]

    testCase "Big integer from byte array works" <| fun () ->
        // values with high bit both 0 and 1 for different array lengths
        Numerics.BigInteger([|255uy; 127uy|]) |> equal 32767I
        Numerics.BigInteger([|0uy; 128uy; 0uy|]) |> equal 32768I
        Numerics.BigInteger([|0uy; 128uy|]) |> equal -32768I
        Numerics.BigInteger([|255uy; 127uy; 255uy|]) |> equal -32769I
        // large numbers
        Numerics.BigInteger([|231uy; 216uy; 2uy; 164uy; 86uy; 149uy; 8uy; 199uy; 62uy; 0uy; 92uy|]) |> equal 111222333444555666777888999I
        Numerics.BigInteger([|25uy; 39uy; 253uy; 91uy; 169uy; 106uy; 247uy; 56uy; 193uy; 255uy; 163uy|]) |> equal -111222333444555666777888999I

    testCase "Big integer to byte array round-trips negatives" <| fun () ->
        // See regression where -62837 corrupted the sign extension
        (bigint -62837).ToByteArray() |> equal [|0x8Buy; 0x0Auy; 0xFFuy|]
        Numerics.BigInteger((bigint -62837).ToByteArray()) |> equal -62837I
        (bigint -129).ToByteArray() |> equal [|0x7Fuy; 0xFFuy|]
        Numerics.BigInteger((bigint -129).ToByteArray()) |> equal -129I
        (bigint -256).ToByteArray() |> equal [|0x00uy; 0xFFuy|]
        Numerics.BigInteger((bigint -256).ToByteArray()) |> equal -256I
        (bigint 255).ToByteArray() |> equal [|0xFFuy; 0x00uy|]
        Numerics.BigInteger((bigint 255).ToByteArray()) |> equal 255I

    testCase "BigInteger.GreatestCommonDivisor works with negatives" <| fun () ->
        bigint.GreatestCommonDivisor(-4I, 6I) |> equal 2I
        bigint.GreatestCommonDivisor(4I, -6I) |> equal 2I
        bigint.GreatestCommonDivisor(-4I, -6I) |> equal 2I
        bigint.GreatestCommonDivisor(0I, -5I) |> equal 5I

    testCase "BigInteger.Log2 works for non-powers-of-two" <| fun () ->
        bigint.Log2 5I |> equal 2I
        bigint.Log2 8I |> equal 3I

    testCase "BigInteger.GetBitLength works" <| fun () ->
        (0I).GetBitLength() |> equal 0L
        (-1I).GetBitLength() |> equal 0L
        (255I).GetBitLength() |> equal 8L
        (-8I).GetBitLength() |> equal 3L

    testCase "BigInteger checked conversions throw on overflow" <| fun () ->
        (fun () -> int8 200I) |> throwsError ""
        (fun () -> uint8 -1I) |> throwsError ""
        (fun () -> int32 3000000000I) |> throwsError ""
        (fun () -> byte 256I) |> throwsError ""
        (fun () -> sbyte 200I) |> throwsError ""

    testCase "Member values of decimal type can be compared" <| fun () -> // See #747
        decimalOne < decimalTwo |> equal true
        decimalOne > decimalTwo |> equal false

    testCase "Sign operator works" <| fun () -> // See #1311
        sign 1 |> equal 1
        sign 34 |> equal 1
        sign 1L |> equal 1
        sign 36L |> equal 1
        sign 1. |> equal 1
        sign 89 |> equal 1
        sign 1 |> equal 1
        sign 0 |> equal 0
        sign 0L |> equal 0
        sign 0. |> equal 0
        sign -1 |> equal -1
        sign -56 |> equal -1
        sign -1L |> equal -1
        sign -72L |> equal -1
        sign -1. |> equal -1
        sign -89. |> equal -1

    testCase "Formatting of decimal works" <| fun () ->

        let formatNumber (d:decimal) =
            (sprintf "%.2f" d).Replace(",","").Replace(".",",")

        formatNumber 0.0M |> equal "0,00"
        formatNumber 0.020M |> equal "0,02"
        formatNumber 0.20M |> equal "0,20"
        formatNumber 2.0M |> equal "2,00"


    testCase "Formatting of decimal works with inline" <| fun () ->

        let inline formatNumber (d:decimal) =
            (sprintf "%.2f" d).Replace(",","").Replace(".",",")

        formatNumber 0.0M |> equal "0,00"
        formatNumber 0.020M |> equal "0,02"
        formatNumber 0.20M |> equal "0,20"
        formatNumber 2.0M |> equal "2,00"

    testCase "Formatting of € works with inline" <| fun () ->

        let inline formatNumber (d:decimal) =
            (sprintf "%.2f" d).Replace(",","").Replace(".",",")

        let inline formatEuro (d:decimal) = (formatNumber d) + " €"

        formatEuro 0.0M |> equal "0,00 €"
        formatEuro 0.020M |> equal "0,02 €"
        formatEuro 0.20M |> equal "0,20 €"
        formatEuro 2.0M |> equal "2,00 €"
]
