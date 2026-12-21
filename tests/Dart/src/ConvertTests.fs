module Fable.Tests.Dart.Convert

open System
open System.Globalization
open Util

//-------------------------------------
// Parse and TryParse
//-------------------------------------

let tryParse f initial (value: string) =
    let res = ref initial
#if FABLE_COMPILER
    let success = f(value, res)
#else
    let success = f(value, NumberStyles.Number, CultureInfo("en-US"), res)
#endif
    (success, !res)

let parse f (a: string) =
#if FABLE_COMPILER
    f(a)
#else
    f(a, CultureInfo("en-US"))
#endif


// The one-argument overload depends on the current culture on .NET, and the explicit style would trigger FABLE0103 on Fable
let tryParseFloat (s: string) =
    Double.TryParse(s, NumberStyles.Float ||| NumberStyles.AllowThousands, CultureInfo.InvariantCulture)

let private toPlainArray (bytes: byte[]) : byte[] =
#if FABLE_COMPILER
    ResizeArray bytes |> unbox
#else
    bytes
#endif

// Computed, since the standalone compiler writes a -0. literal as 0
let private negZero = 1. / Double.NegativeInfinity

let private adaptExponentValue (value: string) =
    value.ToLowerInvariant().Replace("e+00", "e+").Replace("e+0", "e+")

let tests () =
  testList "Convert" [
    testCase "System.Double.Parse works" <| fun () ->
        parse Double.Parse "1.5" |> equal 1.5

    testCase "System.Double.TryParse works" <| fun () ->
        tryParse Double.TryParse 0.0 "1" |> equal (true, 1.0)
        tryParse Double.TryParse 0.0 "    1     " |> equal (true, 1.0)
        tryParse Double.TryParse 0.0 "1.5" |> equal (true, 1.5)
        tryParse Double.TryParse 0.0 "    1.5     " |> equal (true, 1.5)
        tryParse Double.TryParse 0.0 "foo" |> equal (false, 0.0)
        tryParse Double.TryParse 0.0 "" |> equal (false, 0.0)
        tryParse Double.TryParse 0.0 "      " |> equal (false, 0.0)
        tryParse Double.TryParse 0.0 "9X" |> equal (false, 0.0)
        tryParse Double.TryParse 0.0 "X9" |> equal (false, 0.0)
        tryParse Double.TryParse 0.0 "X9TRE34" |> equal (false, 0.0)
        tryParse Double.TryParse 0.0 "9SayWhat12Huh" |> equal (false, 0.0)
        tryParse Double.TryParse 0.0 "-1.5" |> equal (true, -1.5)

    testCase "System.Decimal.Parse works" <| fun () ->
        parse Decimal.Parse "1.5" |> equal 1.5M

    testCase "System.Decimal.TryParse works" <| fun () ->
        let equal expected (success, actual) =
            match expected with
            | Some expected -> equal true success; equal expected actual
            | None -> equal false success
        tryParse Decimal.TryParse 0.0M "1" |> equal (Some 1.0M)
        tryParse Decimal.TryParse 0.0M "    1     " |> equal (Some 1.0M)
        tryParse Decimal.TryParse 0.0M "1.5" |> equal (Some 1.5M)
        tryParse Decimal.TryParse 0.0M "    1.5     " |> equal (Some 1.5M)
        tryParse Decimal.TryParse 0.0M "foo" |> equal None
        tryParse Decimal.TryParse 0.0M "9X" |> equal None
        tryParse Decimal.TryParse 0.0M "X9" |> equal None
        tryParse Decimal.TryParse 0.0M "X9TRE34" |> equal None
        tryParse Decimal.TryParse 0.0M "9SayWhat12Huh" |> equal None
        tryParse Decimal.TryParse 0.0M "-1.5" |> equal (Some -1.5M)

    testCase "System.Single.Parse works" <| fun () ->
        parse Single.Parse "1.5" |> equal 1.5f

    testCase "System.Single.TryParse works" <| fun () ->
        tryParse Single.TryParse 0.0f "1" |> equal (true, 1.0f)
        tryParse Single.TryParse 0.0f "    1     " |> equal (true, 1.0f)
        tryParse Single.TryParse 0.0f "1.5" |> equal (true, 1.5f)
        tryParse Single.TryParse 0.0f "    1.5     " |> equal (true, 1.5f)
        tryParse Single.TryParse 0.0f "foo" |> equal (false, 0.0f)
        tryParse Single.TryParse 0.0f "9X" |> equal (false, 0.0f)
        tryParse Single.TryParse 0.0f "X9" |> equal (false, 0.0f)
        tryParse Single.TryParse 0.0f "X9TRE34" |> equal (false, 0.0f)
        tryParse Single.TryParse 0.0f "9SayWhat12Huh" |> equal (false, 0.0f)
        tryParse Single.TryParse 0.0f "-1.5" |> equal (true, -1.5f)

    testCase "System.Double.Parse follows .NET's Float grammar" <| fun () ->
        let parse (s: string) = Double.Parse(s, CultureInfo.InvariantCulture)
        parse "1." |> equal 1.0
        parse ".5" |> equal 0.5
        parse "+.5" |> equal 0.5
        parse "-1.5e3" |> equal -1500.0
        parse "25E-2" |> equal 0.25
        parse "\t1\n" |> equal 1.0
        parse "\v1\f" |> equal 1.0
        parse "1\u0000" |> equal 1.0
        parse "1 \u0000\u0000" |> equal 1.0
        parse "1e99999" |> equal Double.PositiveInfinity
        for s in [ "0x10"; "0X1A"; "0b101"; "0o7"; "\u00a01"; "\ufeff1"; "1\ufeff"; "\u20281"; "\u30001"; "1\u0000 "; "\u00001"; "1e"; "e5"; "."; "+"; "\uff11" ] do
            (fun () -> parse s) |> throwsAnyError

    testCase "System.Double.Parse accepts the NaN and infinity symbols ignoring case" <| fun () ->
        let parse (s: string) = Double.Parse(s, CultureInfo.InvariantCulture)
        for s in [ "NaN"; "nan"; "NAN"; "-NaN"; "+nan"; " NaN\n" ] do
            parse s |> Double.IsNaN |> equal true
        parse "infinity" |> equal Double.PositiveInfinity
        parse "+Infinity" |> equal Double.PositiveInfinity
        parse " -INFINITY " |> equal Double.NegativeInfinity
        parse " NaN" |> Double.IsNaN |> equal true
        parse "\u0085Infinity\u2028" |> equal Double.PositiveInfinity
        parse "\u3000-Infinity" |> equal Double.NegativeInfinity
        for s in [ "inf"; "\u221e"; "NaN\u0000"; "\ufeffNaN"; "NaN\ufeff"; "- NaN"; "+-Infinity"; "Infinityx"; "NaN0" ] do
            (fun () -> parse s) |> throwsAnyError

    testCase "System.Double.TryParse follows .NET's Float grammar" <| fun () ->
        tryParseFloat "1." |> equal (true, 1.0)
        tryParseFloat "  .5\r\n" |> equal (true, 0.5)
        tryParseFloat "1\u0000" |> equal (true, 1.0)
        tryParseFloat "-infinity" |> equal (true, Double.NegativeInfinity)
        tryParseFloat "nan" |> fst |> equal true
        tryParseFloat "0x10" |> equal (false, 0.0)
        tryParseFloat "\u00a01" |> equal (false, 0.0)
        tryParseFloat "1_0" |> equal (false, 0.0)
        tryParseFloat "_" |> equal (false, 0.0)
        tryParseFloat null |> equal (false, 0.0)

    testCase "System.Single.Parse follows .NET's Float grammar" <| fun () ->
        let parse (s: string) = Single.Parse(s, CultureInfo.InvariantCulture)
        parse ".5" |> equal 0.5f
        parse "-Infinity" |> float |> equal Double.NegativeInfinity
        parse "nan" |> float |> Double.IsNaN |> equal true
        (fun () -> parse "0x10") |> throwsAnyError
        (fun () -> parse "1_0") |> throwsAnyError

    testCase "System.Double.Parse accepts group separators like invariant .NET" <| fun () ->
        let parse (s: string) = Double.Parse(s, CultureInfo.InvariantCulture)
        parse "1,5" |> equal 15.0
        parse "1,000.5" |> equal 1000.5
        parse "1,,0" |> equal 10.0
        parse "1," |> equal 1.0
        parse "1,.5" |> equal 1.5
        parse "1,e2" |> equal 100.0
        parse "-1,000" |> equal -1000.0
        Single.Parse("1,5", CultureInfo.InvariantCulture) |> equal 15.0f
        Convert.ToDouble("1,000", CultureInfo.InvariantCulture) |> equal 1000.0
        tryParseFloat "1,000" |> equal (true, 1000.0)
        for s in [ ","; ",1"; "1.5,0"; "1e1,0"; "-,1" ] do
            (fun () -> parse s) |> throwsAnyError
        (fun () -> float "1,5") |> throwsAnyError
        (fun () -> float32 "1,5") |> throwsAnyError

    testCase "System.Double.Parse honors NumberStyles" <| fun () ->
        let parse (s: string) (style: NumberStyles) = Double.Parse(s, style, CultureInfo.InvariantCulture)
        parse "1e3" NumberStyles.Float |> equal 1000.0
        parse "1,000" NumberStyles.Number |> equal 1000.0
        parse "1.5-" NumberStyles.Number |> equal -1.5
        parse "(1.5)" (NumberStyles.Float ||| NumberStyles.AllowParentheses) |> equal -1.5
        parse "1" NumberStyles.None |> equal 1.0
        for s, style in [ "1,5", NumberStyles.Float; "1e3", NumberStyles.Number; "1.5", NumberStyles.Integer; " 1 ", NumberStyles.None; "-1", NumberStyles.None; "+1", NumberStyles.AllowTrailingSign ] do
            (fun () -> parse s style) |> throwsAnyError
        let result = ref 0.0
        Double.TryParse("1,5", NumberStyles.Float, CultureInfo.InvariantCulture, result) |> equal false
        Double.TryParse("1,5", NumberStyles.Number, CultureInfo.InvariantCulture, result) |> equal true
        result.Value |> equal 15.0
        Single.Parse("1,5", NumberStyles.Float ||| NumberStyles.AllowThousands, CultureInfo.InvariantCulture) |> equal 15.0f
        (fun () -> Single.Parse("1,5", NumberStyles.Float, CultureInfo.InvariantCulture)) |> throwsAnyError

    testCase "System.Decimal.Parse accepts .NET's group separator placements" <| fun () ->
        let parse (s: string) = Decimal.Parse(s, CultureInfo.InvariantCulture)
        parse "1,,0" |> equal 10M
        parse "1," |> equal 1M
        parse "1,.5" |> equal 1.5M
        for s in [ ","; ",1"; "1.5,0" ] do
            (fun () -> parse s) |> throwsAnyError

    testCase "Double.Parse and Convert.ToDouble reject underscores" <| fun () ->
        for s in [ "1_0"; "_1"; "1_"; "_"; "1e1_0"; "1._5" ] do
            (fun () -> Double.Parse(s, CultureInfo.InvariantCulture)) |> throwsAnyError
            (fun () -> Convert.ToDouble(s, CultureInfo.InvariantCulture)) |> throwsAnyError

    testCase "float and float32 remove underscores like FSharp.Core" <| fun () ->
        float "1_0_0" |> equal 100.0
        float "_1" |> equal 1.0
        float "1_" |> equal 1.0
        float "1e1_0" |> equal 1e10
        float " _1" |> equal 1.0
        float "Na_N" |> Double.IsNaN |> equal true
        float32 "1__0" |> equal 10.0f
        (fun () -> float "_") |> throwsAnyError
        (fun () -> float32 "__") |> throwsAnyError
        (fun () -> float "0x10") |> throwsAnyError
        (fun () -> float "\u00a01") |> throwsAnyError

    testCase "System.Decimal.Parse trims only .NET's white space" <| fun () ->
        let parse (s: string) = Decimal.Parse(s, CultureInfo.InvariantCulture)
        parse "\t12\r\n" |> equal 12M
        parse "12\u0000" |> equal 12M
        parse "12 \u0000" |> equal 12M
        for s in [ "\u00a012"; "\ufeff12"; "12\u3000"; "12\u0000 " ] do
            (fun () -> parse s) |> throwsAnyError

    testCase "decimal parses like System.Decimal.Parse with NumberStyles.Float" <| fun () ->
        decimal " 12 " |> equal 12M
        decimal "+12" |> equal 12M
        decimal "\t12\n" |> equal 12M
        decimal "12\u0000" |> equal 12M
        decimal "1e3" |> equal 1000M
        for s in [ "1,000"; "(1)"; "1-"; "1_0"; "\u00a012"; "0x10"; "NaN" ] do
            (fun () -> decimal s) |> throwsAnyError

    testCase "Convert.ToDecimal parses like System.Decimal.Parse" <| fun () ->
        Convert.ToDecimal(" 12 ", CultureInfo.InvariantCulture) |> equal 12M
        Convert.ToDecimal("1,000", CultureInfo.InvariantCulture) |> equal 1000M
        Convert.ToDecimal("1-", CultureInfo.InvariantCulture) |> equal -1M
        (fun () -> Convert.ToDecimal("1e3", CultureInfo.InvariantCulture)) |> throwsAnyError

    testCase "BigInteger.Parse follows .NET's Integer grammar" <| fun () ->
        bigint.Parse " 12 " |> equal 12I
        bigint.Parse "+12" |> equal 12I
        bigint.Parse "-12\u0000" |> equal -12I
        for s in [ ""; " "; "-"; "0x10"; "1_0"; "1.5"; "1e3"; "\u00a012" ] do
            (fun () -> bigint.Parse s) |> throwsAnyError
        tryParse bigint.TryParse 0I "" |> equal (false, 0I)
        tryParse bigint.TryParse 0I "0x10" |> equal (false, 0I)
        tryParse bigint.TryParse 0I " 12 " |> equal (true, 12I)

    testCase "BigInteger.Parse with HexNumber reads two's complement" <| fun () ->
        bigint.Parse("1F", NumberStyles.HexNumber) |> equal 31I
        bigint.Parse("F", NumberStyles.HexNumber) |> equal -1I
        bigint.Parse("0F", NumberStyles.HexNumber) |> equal 15I
        bigint.Parse("f", NumberStyles.HexNumber) |> equal -1I
        bigint.Parse("80", NumberStyles.HexNumber) |> equal -128I
        bigint.Parse("00FF", NumberStyles.HexNumber) |> equal 255I
        bigint.Parse("0", NumberStyles.HexNumber) |> equal 0I
        bigint.Parse(" 1F ", NumberStyles.HexNumber) |> equal 31I
        bigint.Parse("\t1F\n", NumberStyles.HexNumber) |> equal 31I
        bigint.Parse("1F\u0000", NumberStyles.HexNumber) |> equal 31I
        bigint.Parse("1e3", NumberStyles.HexNumber) |> equal 483I
        bigint.Parse("FFFFFFFFFFFFFFFFFFFF", NumberStyles.HexNumber) |> equal -1I
        bigint.Parse("0FFFFFFFFFFFFFFFFFFFF", NumberStyles.HexNumber) |> equal 1208925819614629174706175I
        bigint.Parse("1F", NumberStyles.AllowHexSpecifier) |> equal 31I
        for s in [ ""; " "; "G"; "1G"; "-1"; "+1"; "0x1F"; "(1)"; "1 2"; "1.0"; "1,0"; " 1F"; "1F-" ] do
            raisedExceptionType (fun () -> bigint.Parse(s, NumberStyles.HexNumber)) |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse(" 1F", NumberStyles.AllowHexSpecifier)) |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse("1F ", NumberStyles.AllowHexSpecifier)) |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse(null, NumberStyles.HexNumber)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> bigint.Parse("1F", NumberStyles.HexNumber ||| NumberStyles.AllowLeadingSign)) |> equal "ArgumentException"

    testCase "BigInteger.Parse follows the decimal NumberStyles" <| fun () ->
        bigint.Parse("12", NumberStyles.None) |> equal 12I
        bigint.Parse("12\u0000", NumberStyles.None) |> equal 12I
        for s in [ " 12"; "12 "; "-12"; "+12"; "(12)"; "1,000"; "1.0"; "1e3"; "1F"; "" ] do
            raisedExceptionType (fun () -> bigint.Parse(s, NumberStyles.None)) |> equal "FormatException"
        bigint.Parse(" -12 ", NumberStyles.Integer) |> equal -12I
        for s in [ "12-"; "(12)"; "1,000"; "1.0"; "1e3"; "1F" ] do
            raisedExceptionType (fun () -> bigint.Parse(s, NumberStyles.Integer)) |> equal "FormatException"
        bigint.Parse("1,000", NumberStyles.AllowThousands) |> equal 1000I
        bigint.Parse("12-", NumberStyles.AllowTrailingSign) |> equal -12I
        bigint.Parse("(12)", NumberStyles.AllowParentheses) |> equal -12I
        bigint.Parse("1.00", NumberStyles.AllowDecimalPoint) |> equal 1I
        bigint.Parse("1e3", NumberStyles.AllowExponent) |> equal 1000I
        bigint.Parse("1,000.00", NumberStyles.Number) |> equal 1000I
        raisedExceptionType (fun () -> bigint.Parse("1.5", NumberStyles.Number)) |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse("1e3", NumberStyles.Number)) |> equal "FormatException"
        bigint.Parse("1.5e1", NumberStyles.Float) |> equal 15I
        raisedExceptionType (fun () -> bigint.Parse("1,000", NumberStyles.Float)) |> equal "FormatException"

    testCase "BigInteger.Parse with NumberStyles.Any" <| fun () ->
        let parse (s: string) = bigint.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        parse " 12 " |> equal 12I
        parse "-12" |> equal -12I
        parse "+12" |> equal 12I
        parse "12-" |> equal -12I
        parse "12 -" |> equal -12I
        parse "(12)" |> equal -12I
        parse " (12) " |> equal -12I
        parse "(12 )" |> equal -12I
        parse "1,000" |> equal 1000I
        parse "1,0,0" |> equal 100I
        parse "1,000.00" |> equal 1000I
        parse "1.0" |> equal 1I
        parse "1." |> equal 1I
        parse ".0" |> equal 0I
        parse "1e3" |> equal 1000I
        parse "1E+3" |> equal 1000I
        parse "1.5e1" |> equal 15I
        parse "10e-1" |> equal 1I
        parse "-1.0" |> equal -1I
        parse "0e99999999999" |> equal 0I
        parse "1e30" |> equal 1000000000000000000000000000000I
        parse "123456789012345678901234567890" |> equal 123456789012345678901234567890I
        for s in [ ""; " "; "-"; "1F"; "0x1F"; "1.5"; ".5"; "1e-3"; "15e-1"; "1.25e1"; "(-12)"; "-(12)"; "(12-)"; "-12-"; "- 12"; "(12"; "12)"; "1 2"; ",1"; "12e"; "e3"; "1_000"; " 12" ] do
            raisedExceptionType (fun () -> parse s) |> equal "FormatException"
        raisedExceptionType (fun () -> parse "1e99999999999") |> equal "OverflowException"

    testCase "BigInteger.TryParse follows NumberStyles" <| fun () ->
        let tryParseStyle (s: string) (style: NumberStyles) =
            let res = ref 5I
            let success = bigint.TryParse(s, style, CultureInfo.InvariantCulture, res)
            success, res.Value
        tryParseStyle "1F" NumberStyles.HexNumber |> equal (true, 31I)
        tryParseStyle "F" NumberStyles.HexNumber |> equal (true, -1I)
        tryParseStyle " 0F " NumberStyles.HexNumber |> equal (true, 15I)
        tryParseStyle "G" NumberStyles.HexNumber |> equal (false, 0I)
        tryParseStyle "-1" NumberStyles.HexNumber |> equal (false, 0I)
        tryParseStyle "1F" NumberStyles.Any |> equal (false, 0I)
        tryParseStyle "(1,000.0)" NumberStyles.Any |> equal (true, -1000I)
        tryParseStyle "1.5" NumberStyles.Any |> equal (false, 0I)
        tryParseStyle "1e99999999999" NumberStyles.Any |> equal (false, 0I)
        tryParseStyle " -12 " NumberStyles.Integer |> equal (true, -12I)
        tryParseStyle "12-" NumberStyles.Integer |> equal (false, 0I)
        tryParseStyle "12" NumberStyles.None |> equal (true, 12I)
        tryParseStyle " 12" NumberStyles.None |> equal (false, 0I)
        tryParseStyle null NumberStyles.HexNumber |> equal (false, 0I)
        raisedExceptionType (fun () -> tryParseStyle "1F" (NumberStyles.AllowHexSpecifier ||| NumberStyles.AllowThousands)) |> equal "ArgumentException"

    testCase "BigInteger.Parse with BinaryNumber reads two's complement" <| fun () ->
        bigint.Parse("101", NumberStyles.BinaryNumber) |> equal -3I
        bigint.Parse("0101", NumberStyles.BinaryNumber) |> equal 5I
        bigint.Parse("1", NumberStyles.BinaryNumber) |> equal -1I
        bigint.Parse("0", NumberStyles.BinaryNumber) |> equal 0I
        bigint.Parse("01", NumberStyles.BinaryNumber) |> equal 1I
        bigint.Parse("10", NumberStyles.BinaryNumber) |> equal -2I
        bigint.Parse("11111111", NumberStyles.BinaryNumber) |> equal -1I
        bigint.Parse("011111111", NumberStyles.BinaryNumber) |> equal 255I
        bigint.Parse("1000000000000000000000000000000000000000000000000000000000000000000000", NumberStyles.BinaryNumber) |> equal -590295810358705651712I
        bigint.Parse("0111111111111111111111111111111111111111111111111111111111111111111111", NumberStyles.BinaryNumber) |> equal 590295810358705651711I
        bigint.Parse(" 101 ", NumberStyles.BinaryNumber) |> equal -3I
        bigint.Parse("\t0101\n", NumberStyles.BinaryNumber) |> equal 5I
        bigint.Parse("0101\u0000", NumberStyles.BinaryNumber) |> equal 5I
        bigint.Parse("0101\u0000 ", NumberStyles.BinaryNumber) |> equal 5I
        bigint.Parse("101", NumberStyles.AllowBinarySpecifier) |> equal -3I
        bigint.Parse(" 101", NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowLeadingWhite) |> equal -3I
        bigint.Parse("101 ", NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowTrailingWhite) |> equal -3I
        bigint.Parse("101", NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowLeadingSign) |> equal -3I
        for s in [ ""; " "; "12"; "-1"; "+1"; "1-"; "(1)"; "0b101"; "1 0"; "1.0"; "1,0"; "1F"; "\u00000101"; "0101 \u0000"; "\u00a0101" ] do
            raisedExceptionType (fun () -> bigint.Parse(s, NumberStyles.BinaryNumber)) |> equal "FormatException"
        for s in [ " 101"; "101 "; " 101 " ] do
            raisedExceptionType (fun () -> bigint.Parse(s, NumberStyles.AllowBinarySpecifier)) |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse(" 101 ", NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowLeadingWhite)) |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse(" 101 ", NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowTrailingWhite)) |> equal "FormatException"
        for s in [ "-1"; "1.0"; "1,0"; "1e1"; "(1)" ] do
            raisedExceptionType (fun () -> bigint.Parse(s, NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowLeadingSign ||| NumberStyles.AllowDecimalPoint ||| NumberStyles.AllowThousands ||| NumberStyles.AllowExponent ||| NumberStyles.AllowParentheses)) |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse(null, NumberStyles.BinaryNumber)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> bigint.Parse("101", NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowHexSpecifier)) |> equal "ArgumentException"

    testCase "BigInteger.TryParse with BinaryNumber reads two's complement" <| fun () ->
        let tryParseStyle (s: string) (style: NumberStyles) =
            let res = ref 5I
            let success = bigint.TryParse(s, style, CultureInfo.InvariantCulture, res)
            success, res.Value
        tryParseStyle "11111111" NumberStyles.AllowBinarySpecifier |> equal (true, -1I)
        tryParseStyle "0101" NumberStyles.BinaryNumber |> equal (true, 5I)
        tryParseStyle " 101 " NumberStyles.BinaryNumber |> equal (true, -3I)
        tryParseStyle " 101 " NumberStyles.AllowBinarySpecifier |> equal (false, 0I)
        tryParseStyle "12" NumberStyles.BinaryNumber |> equal (false, 0I)
        tryParseStyle null NumberStyles.BinaryNumber |> equal (false, 0I)
        raisedExceptionType (fun () -> tryParseStyle "101" (NumberStyles.AllowBinarySpecifier ||| NumberStyles.AllowHexSpecifier)) |> equal "ArgumentException"

    testCase "BigInteger.Parse checks for null before the NumberStyles, TryParse checks the NumberStyles first" <| fun () ->
        let undefinedStyle = enum<NumberStyles> 2048
        let invalidHexStyle = NumberStyles.AllowHexSpecifier ||| NumberStyles.AllowLeadingSign
        let tryParseStyle (s: string) (style: NumberStyles) =
            let res = ref 5I
            bigint.TryParse(s, style, CultureInfo.InvariantCulture, res)
        raisedExceptionType (fun () -> bigint.Parse(null, undefinedStyle)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> bigint.Parse(null, invalidHexStyle)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> bigint.Parse("1", undefinedStyle)) |> equal "ArgumentException"
        raisedExceptionType (fun () -> bigint.Parse("1", invalidHexStyle)) |> equal "ArgumentException"
        raisedExceptionType (fun () -> tryParseStyle null undefinedStyle) |> equal "ArgumentException"
        raisedExceptionType (fun () -> tryParseStyle null invalidHexStyle) |> equal "ArgumentException"

    testCase "BigInteger.Parse handles exponents too big for a BigInteger" <| fun () ->
        let parse (s: string) = bigint.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        let tryParseStyle (s: string) =
            let res = ref 5I
            let success = bigint.TryParse(s, NumberStyles.Any, CultureInfo.InvariantCulture, res)
            success, res.Value
        for s in [ "1e1000000000"; "-1e1000000000"; "1.0e1000000000"; "0.0001e99999999999"; "1e1073741823" ] do
            raisedExceptionType (fun () -> parse s) |> equal "OverflowException"
            tryParseStyle s |> equal (false, 0I)
        parse "1e100000" |> equal (bigint.Pow(10I, 100000))
        parse "1.5e100000" |> equal (15I * bigint.Pow(10I, 99999))
        parse "0e99999999999" |> equal 0I
        tryParseStyle "1e100000" |> equal (true, bigint.Pow(10I, 100000))
        tryParseStyle "0e99999999999" |> equal (true, 0I)
        raisedExceptionType (fun () -> parse "1e-99999999999") |> equal "FormatException"
        tryParseStyle "1e-99999999999" |> equal (false, 0I)

    testCase "BigInteger.Parse reads long runs of zeros and white space quickly" <| fun () ->
        let zeros = String.replicate 200000 "0"
        let expected = bigint.Pow(10I, 200001) + 1I
        let parse (s: string) = bigint.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        parse ("1" + zeros + "1") |> equal expected
        parse ("1" + zeros + "1e5") |> equal (expected * 100000I)
        parse ("(1," + zeros + ".0)") |> equal (-bigint.Pow(10I, 200000))
        parse (zeros + "1") |> equal 1I
        parse (String.replicate 200000 " " + "1") |> equal 1I
        raisedExceptionType (fun () -> parse ("1." + zeros + "1")) |> equal "FormatException"
        raisedExceptionType (fun () -> parse ("1" + String.replicate 200000 " " + "1")) |> equal "FormatException"
        raisedExceptionType (fun () -> parse ("1" + String.replicate 200000 "\u0000" + "1")) |> equal "FormatException"
        bigint.Parse("1" + zeros + "1", NumberStyles.HexNumber) |> equal (bigint.Pow(16I, 200001) + 1I)
        bigint.Parse("1" + zeros + "1", NumberStyles.BinaryNumber) |> equal (1I - bigint.Pow(2I, 200001))
        let res = ref 5I
        bigint.TryParse("1" + zeros + "1", NumberStyles.Integer, CultureInfo.InvariantCulture, res) |> equal true
        res.Value |> equal expected

    testCase "BigInteger parsing evaluates the format provider in order" <| fun () ->
        let log = ResizeArray()
        let note name x =
            log.Add name
            x
        let ok, v = bigint.TryParse(note "s" "42", note "style" NumberStyles.Integer, note "provider" CultureInfo.InvariantCulture)
        (ok, v) |> equal (true, 42I)
        bigint.Parse(note "s" "43", note "style" NumberStyles.Integer, note "provider" CultureInfo.InvariantCulture) |> equal 43I
        bigint.Parse(note "s" "44", note "provider" CultureInfo.InvariantCulture) |> equal 44I
        let ok, v = bigint.TryParse(note "s" "45", note "provider" CultureInfo.InvariantCulture)
        (ok, v) |> equal (true, 45I)
        List.ofSeq log |> equal [ "s"; "style"; "provider"; "s"; "style"; "provider"; "s"; "provider"; "s"; "provider" ]

    testCase "BigInteger.TryParse without NumberStyles uses Integer" <| fun () ->
        let res = ref 5I
        bigint.TryParse("x", res) |> equal false
        res.Value |> equal 0I
        bigint.TryParse(" 12 ", res) |> equal true
        res.Value |> equal 12I
        bigint.TryParse("1F", CultureInfo.InvariantCulture, res) |> equal false
        res.Value |> equal 0I
        bigint.TryParse("-12", CultureInfo.InvariantCulture, res) |> equal true
        res.Value |> equal -12I
        bigint.Parse("-12", CultureInfo.InvariantCulture) |> equal -12I

    testCase "Parsing with NumberStyles.Any reads the invariant currency symbol" <| fun () ->
        let parseBigInt (s: string) = bigint.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        let parseFloat (s: string) = Double.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        let parseDecimal (s: string) = Decimal.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        for s in [ "\u00a412"; "12\u00a4"; "\u00a4 12"; "12 \u00a4" ] do
            parseBigInt s |> equal 12I
            parseFloat s |> equal 12.0
            parseDecimal s |> equal 12M
        for s in [ "-\u00a412"; "\u00a4 -12"; "-\u00a4 12"; "(\u00a412)"; "\u00a4(12)"; "12\u00a4-" ] do
            parseBigInt s |> equal -12I
            parseFloat s |> equal -12.0
            parseDecimal s |> equal -12M
        for s in [ "- \u00a412"; "\u00a4\u00a412"; "\u00a412\u00a4"; "$12"; "\u00a4" ] do
            raisedExceptionType (fun () -> parseBigInt s) |> equal "FormatException"
            raisedExceptionType (fun () -> parseFloat s) |> equal "FormatException"
            raisedExceptionType (fun () -> parseDecimal s) |> equal "FormatException"
        parseFloat "\u00a41,000.5" |> equal 1000.5
        parseDecimal "\u00a41,000.5" |> equal 1000.5M
        raisedExceptionType (fun () -> bigint.Parse("\u00a412", NumberStyles.Float)) |> equal "FormatException"
        raisedExceptionType (fun () -> Double.Parse("\u00a412", NumberStyles.Float, CultureInfo.InvariantCulture)) |> equal "FormatException"
        let res = ref 5I
        bigint.TryParse("\u00a4 -12", NumberStyles.Currency, CultureInfo.InvariantCulture, res) |> equal true
        res.Value |> equal -12I

    testCase "Parentheses exclude a sign and allow trailing white space when parsing floats" <| fun () ->
        let parseFloat (s: string) = Double.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        let parseDecimal (s: string) = Decimal.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        for s in [ "(12 )"; "12 -"; "12 - " ] do
            parseFloat s |> equal -12.0
            parseDecimal s |> equal -12M
        for s in [ "(-12)"; "(+12)"; "(12-)"; "(12+)" ] do
            raisedExceptionType (fun () -> parseFloat s) |> equal "FormatException"
            raisedExceptionType (fun () -> parseDecimal s) |> equal "FormatException"

    testCase "Parsing numbers raises .NET's exception types" <| fun () ->
        raisedExceptionType (fun () -> Double.Parse("1e", CultureInfo.InvariantCulture)) |> equal "FormatException"
        raisedExceptionType (fun () -> Double.Parse(null, CultureInfo.InvariantCulture)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Single.Parse("abc", CultureInfo.InvariantCulture)) |> equal "FormatException"
        raisedExceptionType (fun () -> float "abc") |> equal "FormatException"
        raisedExceptionType (fun () -> float32 (null: string)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Int32.Parse "abc") |> equal "FormatException"
        raisedExceptionType (fun () -> Int32.Parse(null: string)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Int32.Parse "2147483648") |> equal "OverflowException"
        raisedExceptionType (fun () -> UInt32.Parse "4294967296") |> equal "OverflowException"
        raisedExceptionType (fun () -> Byte.Parse "256") |> equal "OverflowException"
        raisedExceptionType (fun () -> SByte.Parse "-129") |> equal "OverflowException"
        raisedExceptionType (fun () -> UInt16.Parse "-1") |> equal "OverflowException"
        raisedExceptionType (fun () -> Int64.Parse "abc") |> equal "FormatException"
        raisedExceptionType (fun () -> Int64.Parse(null: string)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> UInt64.Parse "-1") |> equal "OverflowException"
        raisedExceptionType (fun () -> int "1.5") |> equal "FormatException"
        raisedExceptionType (fun () -> uint32 "4294967296") |> equal "OverflowException"
        raisedExceptionType (fun () -> int64 "99999999999999999999") |> equal "OverflowException"
        raisedExceptionType (fun () -> Decimal.Parse("abc", CultureInfo.InvariantCulture)) |> equal "FormatException"
        raisedExceptionType (fun () -> Decimal.Parse(null, CultureInfo.InvariantCulture)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Decimal.Parse("79228162514264337593543950336", CultureInfo.InvariantCulture)) |> equal "OverflowException"
        raisedExceptionType (fun () -> decimal "abc") |> equal "FormatException"
        raisedExceptionType (fun () -> decimal "1e30") |> equal "OverflowException"
        raisedExceptionType (fun () -> bigint.Parse "abc") |> equal "FormatException"
        raisedExceptionType (fun () -> bigint.Parse null) |> equal "ArgumentNullException"
        tryParse Int32.TryParse 0 null |> equal (false, 0)
        tryParse Decimal.TryParse 0M null |> equal (false, 0M)

    testCase "Parsing numbers raises .NET's exception messages" <| fun () ->
        (fun () -> Int32.Parse "abc") |> throwsError "The input string 'abc' was not in a correct format."
        (fun () -> Double.Parse("abc", CultureInfo.InvariantCulture)) |> throwsError "The input string 'abc' was not in a correct format."
        (fun () -> Int32.Parse(null: string)) |> throwsError "Value cannot be null. (Parameter 's')"
        (fun () -> Int32.Parse "2147483648") |> throwsError "Value was either too large or too small for an Int32."
        (fun () -> UInt32.Parse "4294967296") |> throwsError "Value was either too large or too small for a UInt32."
        (fun () -> Byte.Parse "256") |> throwsError "Value was either too large or too small for an unsigned byte."
        (fun () -> SByte.Parse "128") |> throwsError "Value was either too large or too small for a signed byte."
        (fun () -> Int64.Parse "9223372036854775808") |> throwsError "Value was either too large or too small for an Int64."
        (fun () -> bigint.Parse "abc") |> throwsError "The value could not be parsed."

    testCase "System.Boolean.Parse works" <| fun () ->
        Boolean.Parse "true" |> equal true
        Boolean.Parse "True" |> equal true
        Boolean.Parse " true " |> equal true
        Boolean.Parse "false" |> equal false
        Boolean.Parse "False" |> equal false
        Boolean.Parse " false " |> equal false

        throwsAnyError (fun () -> Boolean.Parse "tru")
        throwsAnyError (fun () -> Boolean.Parse "falsee")

    testCase "System.Boolean.TryParse works" <| fun () ->
        // expect parse success
        Boolean.TryParse "true" |> equal (true, true)
        Boolean.TryParse "True" |> equal (true, true)
        Boolean.TryParse " true " |> equal (true, true)
        Boolean.TryParse "false" |> equal (true, false)
        Boolean.TryParse "False" |> equal (true, false)
        Boolean.TryParse " false " |> equal (true, false)

        // expect parse failure
        Boolean.TryParse "tru" |> equal (false, false)
        Boolean.TryParse "falsee" |> equal (false, false)
        Boolean.TryParse  "0"  |> equal (false, false)
        Boolean.TryParse  ""   |> equal (false, false)
        Boolean.TryParse  "1"  |> equal (false, false)
        Boolean.TryParse  null |> equal (false, false)

    testCase "System.SByte.Parse works" <| fun () ->
        SByte.Parse("5") |> equal 5y
        SByte.Parse("-5") |> equal -5y
        SByte.Parse("-128") |> equal -128y
        (fun () -> SByte.Parse("128")) |> throwsError ""
        (fun () -> SByte.Parse("5f")) |> throwsError ""
        (fun () -> SByte.Parse("F")) |> throwsError ""
        (fun () -> SByte.Parse("5o")) |> throwsError ""

    testCase "System.SByte.Parse with hex works" <| fun () ->
        SByte.Parse("55", System.Globalization.NumberStyles.HexNumber) |> equal 85y
        SByte.Parse("5f", System.Globalization.NumberStyles.HexNumber) |> equal 95y
        SByte.Parse("FF", System.Globalization.NumberStyles.HexNumber) |> equal -1y
        (fun () -> SByte.Parse("1FF", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> SByte.Parse("5o", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> SByte.Parse("o5", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""

    testCase "System.Int16.Parse works" <| fun () ->
        Int16.Parse("5") |> equal 5s
        Int16.Parse("-5") |> equal -5s
        Int16.Parse("-32768") |> equal -32768s
        (fun () -> Int16.Parse("32768")) |> throwsError ""
        (fun () -> Int16.Parse("5f")) |> throwsError ""
        (fun () -> Int16.Parse("FFF")) |> throwsError ""
        (fun () -> Int16.Parse("5fo0")) |> throwsError ""

    testCase "System.Int16.Parse with hex works" <| fun () ->
        Int16.Parse("5555", System.Globalization.NumberStyles.HexNumber) |> equal 21845s
        Int16.Parse("5f", System.Globalization.NumberStyles.HexNumber) |> equal 95s
        Int16.Parse("FFFF", System.Globalization.NumberStyles.HexNumber) |> equal -1s
        (fun () -> Int16.Parse("1FFFF", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> Int16.Parse("5foo", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> Int16.Parse("foo5", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""

    testCase "System.Int32.Parse works" <| fun () ->
        Int32.Parse("5") |> equal 5
        Int32.Parse("-5") |> equal -5
        Int32.Parse("-2147483648") |> equal -2147483648
        (fun () -> Int32.Parse("2147483648")) |> throwsError ""
        (fun () -> Int32.Parse("5f")) |> throwsError ""
        (fun () -> Int32.Parse("f5")) |> throwsError ""
        (fun () -> Int32.Parse("foo")) |> throwsError ""

    testCase "System.Int32.Parse with hex works" <| fun () ->
        Int32.Parse("555555", System.Globalization.NumberStyles.HexNumber) |> equal 5592405
        Int32.Parse("5f", System.Globalization.NumberStyles.HexNumber) |> equal 95
        Int32.Parse("FFFFFFFF", System.Globalization.NumberStyles.HexNumber) |> equal -1
        (fun () -> Int32.Parse("1FFFFFFFF", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> Int32.Parse("5foo", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> Int32.Parse("foo5", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        // Multi-byte UTF-8 input must fail to parse, not crash (see #4823)
        (fun () -> Int32.Parse("–", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""

    testCase "NumberStyles.HexNumber accepts only hex digits and white space" <| fun () ->
        let hex = System.Globalization.NumberStyles.HexNumber
        for s in [ "-1F"; "+1F"; "0x1F"; "0X1f"; "1_F" ] do
            (fun () -> Int32.Parse(s, hex)) |> throwsError ""
            (fun () -> Int64.Parse(s, hex)) |> throwsError ""
            (fun () -> Byte.Parse(s, hex)) |> throwsError ""
        Int32.TryParse("-1F", hex, CultureInfo.InvariantCulture) |> equal (false, 0)
        Int32.TryParse("0x1F", hex, CultureInfo.InvariantCulture) |> equal (false, 0)
        Int32.Parse(" 1F ", hex) |> equal 31
        Int32.Parse("0b1", hex) |> equal 177
        Int64.Parse("0b1", hex) |> equal 177L
        Byte.Parse("0b1", hex) |> equal 177uy

    testCase "NumberStyles.AllowHexSpecifier accepts only the white space the style allows" <| fun () ->
        let hexOnly = System.Globalization.NumberStyles.AllowHexSpecifier
        let hexLeading = hexOnly ||| System.Globalization.NumberStyles.AllowLeadingWhite
        (fun () -> Int32.Parse(" 1F", hexOnly)) |> throwsError ""
        (fun () -> Int32.Parse("1F ", hexLeading)) |> throwsError ""
        Int32.Parse(" 1F", hexLeading) |> equal 31
        Int32.Parse("\t1F\n", System.Globalization.NumberStyles.HexNumber) |> equal 31
        (fun () -> Int32.Parse("\u00A01F", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        Int32.TryParse("1F\u3000", System.Globalization.NumberStyles.HexNumber, CultureInfo.InvariantCulture) |> equal (false, 0)

    testCase "A plus sign before a radix specifier is rejected" <| fun () ->
        for s in [ "+0x11"; "+0X11"; "+0o7"; "+0b1"; " +0x11 " ] do
            (fun () -> int s) |> throwsError ""
            (fun () -> int64 s) |> throwsError ""
            (fun () -> byte s) |> throwsError ""
        int "+11" |> equal 11
        int64 "+11" |> equal 11L
        Convert.ToInt32("+0x1F", 16) |> equal 31
        Convert.ToInt64("+0x1F", 16) |> equal 31L

    testCase "System.Int64.Parse works" <| fun () ->
        Int64.Parse("5") |> equal 5L
        Int64.Parse("-5") |> equal -5L
        Int64.Parse("-9223372036854775808") |> equal -9223372036854775808L
        (fun () -> Int64.Parse("9223372036854775808")) |> throwsError ""
        (fun () -> Int64.Parse("5f")) |> throwsError ""
        (fun () -> Int64.Parse("f5")) |> throwsError ""
        (fun () -> Int64.Parse("foo")) |> throwsError ""

    testCase "System.Int64.Parse with hex works" <| fun () ->
        Int64.Parse("555555", System.Globalization.NumberStyles.HexNumber) |> equal 5592405L
        Int64.Parse("5f", System.Globalization.NumberStyles.HexNumber) |> equal 95L
        Int64.Parse("FFFFFFFFFFFFFFFF", System.Globalization.NumberStyles.HexNumber) |> equal -1L
        (fun () -> Int64.Parse("1FFFFFFFFFFFFFFFF", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> Int64.Parse("5foo", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""
        (fun () -> Int64.Parse("foo5", System.Globalization.NumberStyles.HexNumber)) |> throwsError ""

    testCase "System.Int64.TryParse works" <| fun () ->
        tryParse Int64.TryParse 0L "99" |> equal (true, 99L)
        tryParse Int64.TryParse 0L "foo" |> equal (false, 0L)

    testCase "System.UInt32.TryParse works" <| fun () ->
        tryParse UInt32.TryParse 0u "99" |> equal (true, 99u)
        tryParse UInt32.TryParse 0u "foo" |> equal (false, 0u)

    testCase "System.UInt64.TryParse works" <| fun () ->
        tryParse UInt64.TryParse 0UL "99" |> equal (true, 99UL)
        tryParse UInt64.TryParse 0UL "foo" |> equal (false, 0UL)

    testCase "System.UInt64.TryParse works above Int64.MaxValue" <| fun () ->
        tryParse UInt64.TryParse 0UL "9223372036854775808" |> equal (true, 9223372036854775808UL)
        tryParse UInt64.TryParse 0UL "18446744073709551615" |> equal (true, UInt64.MaxValue)
        tryParse UInt64.TryParse 0UL "18446744073709551616" |> equal (false, 0UL)
        tryParse UInt64.TryParse 0UL "-1" |> equal (false, 0UL)

    testCase "Parsing integers with different radices works" <| fun () ->
        equal 11 (int "11")
        equal 17 (int "0x11")
        equal 9  (int "0o11")
        equal 3  (int "0b11")
        // Leading whitespace and the sign both precede the radix specifier
        equal 17 (int " 0x11")
        equal 9  (int "  0o11  ")
        equal -17 (int "-0x11")
        equal -3 (int " -0b11 ")
        equal -17L (int64 "-0x11")
        equal -11 (int "-1_1")

    testCase "Integer Parse and Convert reject the formats only the F# conversions accept" <| fun () ->
        for s in [ "0x1F"; "-0x1"; "0b101"; "1_000"; " 12" ] do
            raisedExceptionType (fun () -> Int32.Parse s) |> equal "FormatException"
            raisedExceptionType (fun () -> Int64.Parse s) |> equal "FormatException"
            raisedExceptionType (fun () -> Convert.ToInt32 s) |> equal "FormatException"
            raisedExceptionType (fun () -> Convert.ToInt64 s) |> equal "FormatException"
            raisedExceptionType (fun () -> Convert.ToInt32(s, CultureInfo.InvariantCulture)) |> equal "FormatException"
            tryParse Int32.TryParse 0 s |> equal (false, 0)
        raisedExceptionType (fun () -> Byte.Parse "0xFF") |> equal "FormatException"
        Int32.Parse " 12 " |> equal 12
        Int64.Parse "+12" |> equal 12L
        Convert.ToInt32 " 12 " |> equal 12
        Convert.ToInt64 " 12 " |> equal 12L
        int " 12" |> equal 12
        uint8 "0xFF" |> equal 255uy

    testCase "Convert to an integer returns zero for a null string" <| fun () ->
        let s: string = null
        Convert.ToSByte s |> equal 0y
        Convert.ToByte s |> equal 0uy
        Convert.ToInt16 s |> equal 0s
        Convert.ToUInt16 s |> equal 0us
        Convert.ToInt32 s |> equal 0
        Convert.ToUInt32 s |> equal 0u
        Convert.ToInt64 s |> equal 0L
        Convert.ToUInt64 s |> equal 0UL
        Convert.ToInt32(s, CultureInfo.InvariantCulture) |> equal 0
        Convert.ToByte(s, CultureInfo.InvariantCulture) |> equal 0uy
        Convert.ToInt64(s, CultureInfo.InvariantCulture) |> equal 0L
        Convert.ToUInt64(s, CultureInfo.InvariantCulture) |> equal 0UL

    testCase "Integer Parse honours NumberStyles" <| fun () ->
        let parse (s: string) = Int32.Parse(s, NumberStyles.Any, CultureInfo.InvariantCulture)
        parse "1,000" |> equal 1000
        parse "1.0" |> equal 1
        parse "(5)" |> equal -5
        parse "1e3" |> equal 1000
        parse "10e-1" |> equal 1
        parse "-0.0" |> equal 0
        parse "(2147483648)" |> equal -2147483648
        raisedExceptionType (fun () -> parse "1.5") |> equal "OverflowException"
        raisedExceptionType (fun () -> parse "1e10") |> equal "OverflowException"
        raisedExceptionType (fun () -> parse "0x1F") |> equal "FormatException"
        raisedExceptionType (fun () -> Int32.Parse("-12", NumberStyles.None)) |> equal "FormatException"
        Int32.TryParse("1.5", NumberStyles.Any, CultureInfo.InvariantCulture) |> equal (false, 0)
        Int64.Parse("1e10", NumberStyles.Any, CultureInfo.InvariantCulture) |> equal 10000000000L
        Int64.Parse("(9223372036854775808)", NumberStyles.Any, CultureInfo.InvariantCulture) |> equal Int64.MinValue
        UInt64.Parse("18446744073709551615", NumberStyles.Any, CultureInfo.InvariantCulture) |> equal UInt64.MaxValue
        raisedExceptionType (fun () -> UInt64.Parse("-0.0", NumberStyles.Any, CultureInfo.InvariantCulture)) |> equal "OverflowException"
        raisedExceptionType (fun () -> Byte.Parse("1,000", NumberStyles.Any, CultureInfo.InvariantCulture)) |> equal "OverflowException"
        Int32.Parse("101", NumberStyles.BinaryNumber) |> equal 5
        SByte.Parse("11111111", NumberStyles.BinaryNumber) |> equal -1y

    testCase "Integer Parse accepts trailing NULs after hex and binary digits" <| fun () ->
        Int32.Parse("FF\000", NumberStyles.HexNumber) |> equal 255
        Int32.Parse("FF\000\000", NumberStyles.AllowHexSpecifier) |> equal 255
        Int32.Parse("FF \000", NumberStyles.HexNumber) |> equal 255
        Int32.Parse("101\000", NumberStyles.BinaryNumber) |> equal 5
        Int32.TryParse("FF\000", NumberStyles.HexNumber, CultureInfo.InvariantCulture) |> equal (true, 255)
        Int64.Parse("FF\000", NumberStyles.HexNumber) |> equal 255L
        Int64.Parse("FF \000", NumberStyles.HexNumber) |> equal 255L
        Int64.Parse("101\000", NumberStyles.BinaryNumber) |> equal 5L
        Int64.TryParse("FF\000", NumberStyles.HexNumber, CultureInfo.InvariantCulture) |> equal (true, 255L)
        raisedExceptionType (fun () -> Int32.Parse("FF\000 ", NumberStyles.HexNumber)) |> equal "FormatException"
        raisedExceptionType (fun () -> Int32.Parse("FF \000", NumberStyles.AllowHexSpecifier)) |> equal "FormatException"
        raisedExceptionType (fun () -> Int64.Parse("F\000F", NumberStyles.HexNumber)) |> equal "FormatException"

    testCase "Integer Parse and TryParse reject invalid NumberStyles" <| fun () ->
        let invalidStyles =
            [
                NumberStyles.HexNumber ||| NumberStyles.AllowLeadingSign
                NumberStyles.AllowHexSpecifier ||| NumberStyles.AllowDecimalPoint
                NumberStyles.AllowHexSpecifier ||| NumberStyles.AllowCurrencySymbol
                NumberStyles.BinaryNumber ||| NumberStyles.AllowLeadingSign
                NumberStyles.AllowHexSpecifier ||| NumberStyles.AllowBinarySpecifier
                enum<NumberStyles> 0x800
                enum<NumberStyles> 0x1000
                enum<NumberStyles> -1
            ]
        for style in invalidStyles do
            raisedExceptionType (fun () -> Int32.Parse("1", style)) |> equal "ArgumentException"
            raisedExceptionType (fun () -> Byte.Parse("1", style)) |> equal "ArgumentException"
            raisedExceptionType (fun () -> Int64.Parse("1", style)) |> equal "ArgumentException"
            raisedExceptionType (fun () -> Int32.TryParse("1", style, CultureInfo.InvariantCulture)) |> equal "ArgumentException"
            raisedExceptionType (fun () -> UInt64.TryParse("1", style, CultureInfo.InvariantCulture)) |> equal "ArgumentException"
            raisedExceptionType (fun () -> Int32.Parse(null, style)) |> equal "ArgumentNullException"
            raisedExceptionType (fun () -> Int64.Parse(null, style)) |> equal "ArgumentNullException"
            raisedExceptionType (fun () -> Int32.TryParse(null, style, CultureInfo.InvariantCulture)) |> equal "ArgumentException"
            raisedExceptionType (fun () -> Int64.TryParse(null, style, CultureInfo.InvariantCulture)) |> equal "ArgumentException"
        Int32.TryParse(null, NumberStyles.HexNumber, CultureInfo.InvariantCulture) |> equal (false, 0)

    testCase "TryParse sets the out value to zero when it fails" <| fun () ->
        let i32 = ref 5
        Int32.TryParse("x", i32) |> equal false
        i32.Value |> equal 0
        let u8 = ref 5uy
        Byte.TryParse("x", u8) |> equal false
        u8.Value |> equal 0uy
        let i64 = ref 5L
        Int64.TryParse("x", i64) |> equal false
        i64.Value |> equal 0L
        let f64 = ref 5.0
        Double.TryParse("x", f64) |> equal false
        f64.Value |> equal 0.0
        let f32 = ref 5.0f
        Single.TryParse("x", f32) |> equal false
        f32.Value |> equal 0.0f
        let dec = ref 5M
        Decimal.TryParse("x", dec) |> equal false
        dec.Value |> equal 0M

    testCase "System.Int32.TryParse works" <| fun () ->
        tryParse Int32.TryParse 0 "1" |> equal (true, 1)
        tryParse Int32.TryParse 0 "    1     " |> equal (true, 1)
        tryParse Int32.TryParse 0 "1.5" |> equal (false, 0)
        tryParse Int32.TryParse 0 "    1.5     " |> equal (false, 0)
        tryParse Int32.TryParse 0 "foo" |> equal (false, 0)
        tryParse Int32.TryParse 0 "9X" |> equal (false, 0)
        tryParse Int32.TryParse 0 "X9" |> equal (false, 0)
        tryParse Int32.TryParse 0 "X9TRE34" |> equal (false, 0)
        tryParse Int32.TryParse 0 "9SayWhat12Huh" |> equal (false, 0)
        tryParse Int32.TryParse 0 "-1" |> equal (true, -1)
        // Multi-byte UTF-8 input must fail to parse, not crash (see #4823)
        tryParse Int32.TryParse 0 "–" |> equal (false, 0)
        tryParse Int32.TryParse 0 "é" |> equal (false, 0)
        tryParse Int32.TryParse 0 "𝟙" |> equal (false, 0)

    testCase "Integer conversions read plain decimal strings" <| fun () ->
        int "0" |> equal 0
        int "+0" |> equal 0
        int "5" |> equal 5
        int "+5" |> equal 5
        int "-5" |> equal -5
        int "007" |> equal 7
        int "-007" |> equal -7
        int "+007" |> equal 7
        int "123456789" |> equal 123456789
        int "-123456789" |> equal -123456789
        int "2147483647" |> equal Int32.MaxValue
        int "-2147483648" |> equal Int32.MinValue
        int "000000000000002147483647" |> equal Int32.MaxValue
        sbyte "127" |> equal 127y
        sbyte "-128" |> equal -128y
        byte "255" |> equal 255uy
        byte "+255" |> equal 255uy
        byte "0255" |> equal 255uy
        int16 "32767" |> equal 32767s
        int16 "-32768" |> equal -32768s
        uint16 "65535" |> equal 65535us
        uint32 "4294967295" |> equal UInt32.MaxValue
        uint32 "+5" |> equal 5u
        int64 "5" |> equal 5L
        int64 "+5" |> equal 5L
        int64 "-5" |> equal -5L
        int64 "-007" |> equal -7L
        int64 "999999999999999" |> equal 999999999999999L
        int64 "-999999999999999" |> equal -999999999999999L
        int64 "1234567890123456" |> equal 1234567890123456L
        int64 "9007199254740993" |> equal 9007199254740993L
        int64 "9223372036854775807" |> equal Int64.MaxValue
        int64 "-9223372036854775808" |> equal Int64.MinValue
        uint64 "999999999999999" |> equal 999999999999999UL
        uint64 "99999999999999999" |> equal 99999999999999999UL
        uint64 "18446744073709551615" |> equal UInt64.MaxValue

    testCase "Integer conversions read a negative zero as zero" <| fun () ->
        1.0 / float (int "-0") |> equal Double.PositiveInfinity
        1.0 / float (sbyte "-0") |> equal Double.PositiveInfinity
        1.0 / float (int16 "-000") |> equal Double.PositiveInfinity
        1.0 / float (int " -0") |> equal Double.PositiveInfinity
        1.0 / float (int "-0x0") |> equal Double.PositiveInfinity
        1.0 / float (int "-0000000000000000") |> equal Double.PositiveInfinity
        1.0 / float (Int32.Parse "-0") |> equal Double.PositiveInfinity
        byte "-0" |> equal 0uy
        uint16 "-0" |> equal 0us
        uint32 "-0" |> equal 0u
        uint64 "-0" |> equal 0UL
        int64 "-0" |> equal 0L
        Byte.Parse "-0" |> equal 0uy
        UInt16.Parse "-0" |> equal 0us
        UInt32.Parse "-0" |> equal 0u
        UInt64.Parse "-0" |> equal 0UL
        Int64.Parse "-0" |> equal 0L

    testCase "Integer conversions of plain decimal strings check the range of each width" <| fun () ->
        raisedExceptionType (fun () -> sbyte "128") |> equal "OverflowException"
        raisedExceptionType (fun () -> sbyte "-129") |> equal "OverflowException"
        raisedExceptionType (fun () -> byte "256") |> equal "OverflowException"
        raisedExceptionType (fun () -> byte "-1") |> equal "OverflowException"
        raisedExceptionType (fun () -> int16 "32768") |> equal "OverflowException"
        raisedExceptionType (fun () -> int16 "-32769") |> equal "OverflowException"
        raisedExceptionType (fun () -> uint16 "65536") |> equal "OverflowException"
        raisedExceptionType (fun () -> uint16 "-1") |> equal "OverflowException"
        raisedExceptionType (fun () -> int "2147483648") |> equal "OverflowException"
        raisedExceptionType (fun () -> int "-2147483649") |> equal "OverflowException"
        raisedExceptionType (fun () -> int "999999999999999") |> equal "OverflowException"
        raisedExceptionType (fun () -> uint32 "4294967296") |> equal "OverflowException"
        raisedExceptionType (fun () -> uint32 "-1") |> equal "OverflowException"
        raisedExceptionType (fun () -> uint32 "-007") |> equal "OverflowException"
        raisedExceptionType (fun () -> uint64 "-1") |> equal "OverflowException"
        raisedExceptionType (fun () -> uint64 "-007") |> equal "OverflowException"
        raisedExceptionType (fun () -> int64 "9223372036854775808") |> equal "OverflowException"
        raisedExceptionType (fun () -> SByte.Parse "128") |> equal "OverflowException"
        raisedExceptionType (fun () -> Byte.Parse "-1") |> equal "OverflowException"
        raisedExceptionType (fun () -> Int16.Parse "-32769") |> equal "OverflowException"
        raisedExceptionType (fun () -> UInt16.Parse "65536") |> equal "OverflowException"
        raisedExceptionType (fun () -> Int32.Parse "999999999999999") |> equal "OverflowException"
        raisedExceptionType (fun () -> UInt32.Parse "-007") |> equal "OverflowException"
        raisedExceptionType (fun () -> UInt64.Parse "-007") |> equal "OverflowException"
        tryParse Byte.TryParse 5uy "256" |> equal (false, 0uy)
        tryParse UInt32.TryParse 5u "-1" |> equal (false, 0u)
        SByte.Parse "-128" |> equal -128y
        Byte.Parse "255" |> equal 255uy
        Int16.Parse "-32768" |> equal -32768s
        UInt16.Parse "65535" |> equal 65535us
        UInt32.Parse "4294967295" |> equal UInt32.MaxValue

    testCase "Integer conversions reject strings that only look like plain decimals" <| fun () ->
        for s in [ ""; "+"; "-"; "--5"; "+-5"; "-+5"; "5-"; "5+"; "1e2"; "1.0"; "1 2"; "\uff15"; "\u0665"; "5a"; "/5"; ":5" ] do
            raisedExceptionType (fun () -> int s) |> equal "FormatException"
            raisedExceptionType (fun () -> byte s) |> equal "FormatException"
            raisedExceptionType (fun () -> uint32 s) |> equal "FormatException"
            raisedExceptionType (fun () -> int64 s) |> equal "FormatException"
            raisedExceptionType (fun () -> uint64 s) |> equal "FormatException"
            raisedExceptionType (fun () -> Int32.Parse s) |> equal "FormatException"
            raisedExceptionType (fun () -> Int64.Parse s) |> equal "FormatException"
            raisedExceptionType (fun () -> Convert.ToInt32 s) |> equal "FormatException"
            Int32.TryParse(s, NumberStyles.Integer, CultureInfo.InvariantCulture) |> equal (false, 0)
            Int64.TryParse(s, NumberStyles.Integer, CultureInfo.InvariantCulture) |> equal (false, 0L)
        raisedExceptionType (fun () -> int (null: string)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> int64 (null: string)) |> equal "ArgumentNullException"

    testCase "Integer Parse reads plain decimal strings with each NumberStyles" <| fun () ->
        Int32.Parse "5" |> equal 5
        Int32.Parse "+5" |> equal 5
        Int32.Parse "-5" |> equal -5
        Int32.Parse "-007" |> equal -7
        Int64.Parse "-007" |> equal -7L
        Int64.Parse "999999999999999" |> equal 999999999999999L
        Int64.Parse "-12345678901234567" |> equal -12345678901234567L
        UInt64.Parse "+5" |> equal 5UL
        Convert.ToInt32 "+5" |> equal 5
        Convert.ToInt64 "-5" |> equal -5L
        tryParse Int32.TryParse 0 "+123456789" |> equal (true, 123456789)
        tryParse Int64.TryParse 0L "-123456789012345" |> equal (true, -123456789012345L)
        Int32.Parse("5", NumberStyles.None) |> equal 5
        Int64.Parse("5", NumberStyles.None) |> equal 5L
        Int32.Parse("5", NumberStyles.AllowTrailingSign) |> equal 5
        Int32.Parse("5-", NumberStyles.AllowTrailingSign) |> equal -5
        Int32.Parse("-5", NumberStyles.AllowLeadingSign) |> equal -5
        Int32.Parse("-5", NumberStyles.AllowLeadingSign ||| NumberStyles.AllowTrailingSign) |> equal -5
        Int32.Parse("10", NumberStyles.HexNumber) |> equal 16
        Int64.Parse("10", NumberStyles.HexNumber) |> equal 16L
        Int32.Parse("10", NumberStyles.BinaryNumber) |> equal 2
        Convert.ToInt32("10", 16) |> equal 16
        Convert.ToInt32("10", 8) |> equal 8
        Convert.ToInt32("10", 2) |> equal 2
        Convert.ToInt32("10", 10) |> equal 10
        Convert.ToInt64("10", 16) |> equal 16L
        for s in [ "+5"; "-5" ] do
            raisedExceptionType (fun () -> Int32.Parse(s, NumberStyles.None)) |> equal "FormatException"
            raisedExceptionType (fun () -> Int64.Parse(s, NumberStyles.None)) |> equal "FormatException"
            raisedExceptionType (fun () -> Int32.Parse(s, NumberStyles.AllowTrailingSign)) |> equal "FormatException"
            raisedExceptionType (fun () -> Int32.Parse(s, NumberStyles.HexNumber)) |> equal "FormatException"
            Int32.TryParse(s, NumberStyles.None, CultureInfo.InvariantCulture) |> equal (false, 0)

    testCase "Float conversions read plain decimal strings" <| fun () ->
        let parse (s: string) = Double.Parse(s, CultureInfo.InvariantCulture)
        for read in [ float; parse ] do
            read "0" |> equal 0.0
            1.0 / read "0" |> equal Double.PositiveInfinity
            1.0 / read "+0" |> equal Double.PositiveInfinity
            1.0 / read "-0" |> equal Double.NegativeInfinity
            1.0 / read "-0.0" |> equal Double.NegativeInfinity
            1.0 / read "-00.00" |> equal Double.NegativeInfinity
            read "5" |> equal 5.0
            read "+5" |> equal 5.0
            read "-5" |> equal -5.0
            read "007" |> equal 7.0
            read "1.5" |> equal 1.5
            read "+1.5" |> equal 1.5
            read "-1.5" |> equal -1.5
            read "5." |> equal 5.0
            read "-5." |> equal -5.0
            read ".5" |> equal 0.5
            read "-.5" |> equal -0.5
            read "00.50" |> equal 0.5
            read "0.1" |> equal 0.1
            read "0.30000000000000004" |> equal 0.30000000000000004
            read "9007199254740993" |> equal 9007199254740992.0
            read "123456789012345678901234567890" |> equal 1.2345678901234568e29
            for s in [ ""; "+"; "-"; "."; "-."; "+."; "1.2.3"; "1..2"; "--1"; "+-1"; "1-"; "1.5x"; "\uff11"; "/1"; ":1" ] do
                raisedExceptionType (fun () -> read s) |> equal "FormatException"
        raisedExceptionType (fun () -> float (null: string)) |> equal "ArgumentNullException"
        float "1_0.5" |> equal 10.5
        float "1_5" |> equal 15.0
        float32 "0.1" |> equal 0.1f
        float32 "16777217" |> equal 16777216.0f
        Single.Parse("0.1", CultureInfo.InvariantCulture) |> equal 0.1f
        1.0f / Single.Parse("-0", CultureInfo.InvariantCulture) |> equal Single.NegativeInfinity
        tryParseFloat "-1.5" |> equal (true, -1.5)
        tryParseFloat "1.2.3" |> equal (false, 0.0)

    testCase "Double.Parse reads plain decimal strings with each NumberStyles" <| fun () ->
        let parse (s: string) (style: NumberStyles) = Double.Parse(s, style, CultureInfo.InvariantCulture)
        parse "5" NumberStyles.None |> equal 5.0
        parse "5" NumberStyles.Integer |> equal 5.0
        parse "-5" NumberStyles.Integer |> equal -5.0
        1.0 / parse "-0" NumberStyles.Integer |> equal Double.NegativeInfinity
        parse "5." NumberStyles.AllowDecimalPoint |> equal 5.0
        parse ".5" NumberStyles.AllowDecimalPoint |> equal 0.5
        parse "0.1" NumberStyles.AllowDecimalPoint |> equal 0.1
        parse "-1.5" NumberStyles.Number |> equal -1.5
        parse "-1.5" (NumberStyles.AllowLeadingSign ||| NumberStyles.AllowDecimalPoint) |> equal -1.5
        for s, style in
            [ "-5", NumberStyles.None
              "+5", NumberStyles.None
              "5.", NumberStyles.None
              "5.", NumberStyles.Integer
              ".5", NumberStyles.Integer
              "-.5", NumberStyles.Integer
              "0.1", NumberStyles.Integer
              "-5.", NumberStyles.AllowDecimalPoint
              "-.5", NumberStyles.AllowDecimalPoint
              "+5", NumberStyles.AllowDecimalPoint
              "-5", NumberStyles.AllowTrailingSign
              " 5", NumberStyles.AllowLeadingSign ||| NumberStyles.AllowDecimalPoint
              "5 ", NumberStyles.AllowLeadingSign ||| NumberStyles.AllowDecimalPoint ] do
            raisedExceptionType (fun () -> parse s style) |> equal "FormatException"
        (fun () -> parse "10" (NumberStyles.AllowHexSpecifier ||| NumberStyles.AllowLeadingSign ||| NumberStyles.AllowDecimalPoint)) |> throwsAnyError
        Double.TryParse("-1.5", NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture) |> equal (false, 0.0)
        Double.TryParse("1.5", NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture) |> equal (true, 1.5)

    testCase "BigInt.TryParse works" <| fun () ->
        tryParse bigint.TryParse 0I "4234523548923954" |> equal (true, 4234523548923954I)
        tryParse bigint.TryParse 0I "9SayWhat12Huh" |> equal (false, 0I)

    testCase "byte.ToString 'B' works" <| fun () ->
        (255uy).ToString("B2") |> equal "11111111"
        (255uy).ToString("B15") |> equal "000000011111111"

        (255uy).ToString("b2") |> equal "11111111"
        (255uy).ToString("b15") |> equal "000000011111111"

    testCase "sbyte.ToString 'B' works" <| fun () ->
        (127y).ToString("B2") |> equal "1111111"
        (127y).ToString("B15") |> equal "000000001111111"
        // (-127y).ToString("B") |> equal "10000001"

        (127y).ToString("b2") |> equal "1111111"
        (127y).ToString("b15") |> equal "000000001111111"
        // (-127y).ToString("b") |> equal "10000001"

    testCase "int16.ToString 'B' works" <| fun () ->
        (255s).ToString("B2") |> equal "11111111"
        (255s).ToString("B15") |> equal "000000011111111"
        // (-255s).ToString("B") |> equal "1111111100000001"

        (255s).ToString("b2") |> equal "11111111"
        (255s).ToString("b15") |> equal "000000011111111"
        // (-255s).ToString("b") |> equal "1111111100000001"

    testCase "uint16.ToString 'B' works" <| fun () ->
        (255us).ToString("B2") |> equal "11111111"
        (255us).ToString("B15") |> equal "000000011111111"

        (255us).ToString("b2") |> equal "11111111"
        (255us).ToString("b15") |> equal "000000011111111"

    testCase "int32.ToString 'B' works" <| fun () ->
        (255).ToString("B2") |> equal "11111111"
        (255).ToString("B15") |> equal "000000011111111"
        (-255).ToString("B") |> equal "11111111111111111111111100000001"

        (255).ToString("b2") |> equal "11111111"
        (255).ToString("b15") |> equal "000000011111111"
        (-255).ToString("b") |> equal "11111111111111111111111100000001"

    testCase "uint32.ToString 'B' works" <| fun () ->
        (255u).ToString("B2") |> equal "11111111"
        (255u).ToString("B15") |> equal "000000011111111"

        (255u).ToString("b2") |> equal "11111111"
        (255u).ToString("b15") |> equal "000000011111111"

    // Can't mix BigInt and other types, on JavaScript
    // so we don't test int64, uint64, nativeint, unativeint

    testCase "decimal.ToString 'B' throws" <| fun () ->
        throwsAnyError( fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "B"
            (2323.2368723m).ToString(format())
        )

    testCase "float.ToString 'B' throws" <| fun () ->
        throwsAnyError( fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "B"
            (2323.2368723).ToString(format())
        )

    testCase "float32.ToString 'B' throws" <| fun () ->
        throwsAnyError( fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "B"
            (2323.2368723f).ToString(format())
        )

    testCase "byte.ToString 'C' works" <| fun () ->
        (255uy).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255uy).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

        (255uy).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255uy).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

    testCase "sbyte.ToString 'C' works" <| fun () ->
        (127y).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤127.00"
        (127y).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤127.000000000000000"
        (-127y).ToString("C", CultureInfo.InvariantCulture) |> equal "(¤127.00)"

        (127y).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤127.00"
        (127y).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤127.000000000000000"
        (-127y).ToString("c", CultureInfo.InvariantCulture) |> equal "(¤127.00)"

    testCase "int16.ToString 'C' works" <| fun () ->
        (255s).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255s).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"
        (-255s).ToString("C", CultureInfo.InvariantCulture) |> equal "(¤255.00)"

        (255s).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255s).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"
        (-255s).ToString("c", CultureInfo.InvariantCulture) |> equal "(¤255.00)"

    testCase "uint16.ToString 'C' works" <| fun () ->
        (255us).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255us).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

        (255us).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255us).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

    testCase "int32.ToString 'C' works" <| fun () ->
        (255).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"
        (-255).ToString("C", CultureInfo.InvariantCulture) |> equal "(¤255.00)"

        (255).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"
        (-255).ToString("c", CultureInfo.InvariantCulture) |> equal "(¤255.00)"

        (235672367).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤235,672,367.00"

        // #2582: zero precision must not leave a trailing dot
        (255).ToString("C0", CultureInfo.InvariantCulture) |> equal "¤255"
        (-255).ToString("C0", CultureInfo.InvariantCulture) |> equal "(¤255)"
        (235672367).ToString("C0", CultureInfo.InvariantCulture) |> equal "¤235,672,367"

    testCase "uint32.ToString 'C' works" <| fun () ->
        (255u).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255u).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

        (255u).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255u).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

    testCase "int64.ToString 'C' works" <| fun () ->
        (255L).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255L).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"
        (-255L).ToString("C", CultureInfo.InvariantCulture) |> equal "(¤255.00)"

        (255L).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255L).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"
        (-255L).ToString("c", CultureInfo.InvariantCulture) |> equal "(¤255.00)"

        (25523678236826386L).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤25,523,678,236,826,386.00"

    testCase "uint64.ToString 'C' works" <| fun () ->
        (255UL).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255UL).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

        (255UL).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.00"
        (255UL).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.000000000000000"

    testCase "float.ToString 'C' works" <| fun () ->
        (255.2357).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.24"
        (255.2357).ToString("C15", CultureInfo.InvariantCulture) |> equal "¤255.235700000000008"
        (-255.2357).ToString("C", CultureInfo.InvariantCulture) |> equal "(¤255.24)"

        (255.2357).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.24"
        (255.2357).ToString("c15", CultureInfo.InvariantCulture) |> equal "¤255.235700000000008"
        (-255.2357).ToString("c", CultureInfo.InvariantCulture) |> equal "(¤255.24)"

    testCase "float32.ToString 'C' works" <| fun () ->
        (255.2357f).ToString("C2", CultureInfo.InvariantCulture) |> equal "¤255.24"
        (255.2357f).ToString("C5", CultureInfo.InvariantCulture) |> equal "¤255.23570"
        (-255.2357f).ToString("C", CultureInfo.InvariantCulture) |> equal "(¤255.24)"

        (255.2357f).ToString("c2", CultureInfo.InvariantCulture) |> equal "¤255.24"
        (255.2357f).ToString("c5", CultureInfo.InvariantCulture) |> equal "¤255.23570"
        (-255.2357f).ToString("c", CultureInfo.InvariantCulture) |> equal "(¤255.24)"

    testCase "byte.ToString 'D' works" <| fun () ->
        (255uy).ToString("D2") |> equal "255"
        (255uy).ToString("D15") |> equal "000000000000255"

        (255uy).ToString("d2") |> equal "255"
        (255uy).ToString("d15") |> equal "000000000000255"

    testCase "sbyte.ToString 'D' works" <| fun () ->
        (127y).ToString("D2") |> equal "127"
        (127y).ToString("D15") |> equal "000000000000127"
        (-127y).ToString("D") |> equal "-127"

        (127y).ToString("d2") |> equal "127"
        (127y).ToString("d15") |> equal "000000000000127"
        (-127y).ToString("d") |> equal "-127"
        (-127y).ToString("d15") |> equal "-000000000000127"

    testCase "int16.ToString 'D' works" <| fun () ->
        (255s).ToString("D2") |> equal "255"
        (255s).ToString("D15") |> equal "000000000000255"
        // (-255s).ToString("D") |> equal "255"

        (255s).ToString("d2") |> equal "255"
        (255s).ToString("d15") |> equal "000000000000255"
        // (-255s).ToString("d") |> equal "255"

    testCase "uint16.ToString 'D' works" <| fun () ->
        (255us).ToString("D2") |> equal "255"
        (255us).ToString("D15") |> equal "000000000000255"

        (255us).ToString("d2") |> equal "255"
        (255us).ToString("d15") |> equal "000000000000255"

    testCase "int32.ToString 'D' works" <| fun () ->
        (255).ToString("D2") |> equal "255"
        (255).ToString("D15") |> equal "000000000000255"
        (-255).ToString("D") |> equal "-255"

        (255).ToString("d2") |> equal "255"
        (255).ToString("d15") |> equal "000000000000255"
        (-255).ToString("d") |> equal "-255"

    testCase "uint32.ToString 'D' works" <| fun () ->
        (255u).ToString("D2") |> equal "255"
        (255u).ToString("D15") |> equal "000000000000255"

        (255u).ToString("d2") |> equal "255"
        (255u).ToString("d15") |> equal "000000000000255"

    testCase "int64.ToString 'D' works" <| fun () ->
        (255L).ToString("D2", CultureInfo.InvariantCulture) |> equal "255"
        (255L).ToString("D15", CultureInfo.InvariantCulture) |> equal "000000000000255"
        (-255L).ToString("D", CultureInfo.InvariantCulture) |> equal "-255"

        (255L).ToString("d2", CultureInfo.InvariantCulture) |> equal "255"
        (255L).ToString("d15", CultureInfo.InvariantCulture) |> equal "000000000000255"
        (-255L).ToString("d", CultureInfo.InvariantCulture) |> equal "-255"

    testCase "uint64.ToString 'D' works" <| fun () ->
        (255UL).ToString("D2", CultureInfo.InvariantCulture) |> equal "255"
        (255UL).ToString("D15", CultureInfo.InvariantCulture) |> equal "000000000000255"

        (255UL).ToString("d2", CultureInfo.InvariantCulture) |> equal "255"
        (255UL).ToString("d15", CultureInfo.InvariantCulture) |> equal "000000000000255"

    testCase "decimal.ToString 'D' throws" <| fun () ->
        throwsAnyError(fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "D"
            (2323.2368723m).ToString(format())
        )

    testCase "float.ToString 'D' throws" <| fun () ->
        throwsAnyError(fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "D"
            (2323.2368723).ToString(format())
        )

    testCase "float32.ToString 'D' throws" <| fun () ->
        throwsAnyError(fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "D"
            (2323.2368723f).ToString(format())
        )

    testCase "byte.ToString 'E' works"
    <| fun () ->
        (255uy).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255uy).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        (255uy).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255uy).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

    testCase "sbyte.ToString 'E' works"
    <| fun () ->
        (127y).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "1.27e+2"

        (127y).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "1.270000000000000e+2"

        // (-127y).ToString("E", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-1.270000e+2"

        (127y).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "1.27e+2"

        (127y).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "1.270000000000000e+2"

        // (-127y).ToString("e", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-1.270000e+2"

    testCase "int16.ToString 'E' works"
    <| fun () ->
        (255s).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255s).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        // (-255s).ToString("E", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.550000e+2"

        (255s).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255s).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        // (-255s).ToString("e", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.550000e+2"

    testCase "uint16.ToString 'E' works"
    <| fun () ->
        (255us).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255us).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        (255us).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255us).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

    testCase "int32.ToString 'E' works"
    <| fun () ->
        (255).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        // (-255).ToString("E", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.550000e+2"

        (255).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        // (-255).ToString("e", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.550000e+2"

        (235672367).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.36e+8"

    testCase "uint32.ToString 'E' works"
    <| fun () ->
        (255u).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        // (255u).ToString("E15", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "2.550000000000000e+2"

        (255u).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        // (255u).ToString("e15", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "2.550000000000000e+2"

    testCase "int64.ToString 'E' works"
    <| fun () ->
        (255L).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255L).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        (-255L).ToString("E", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-2.550000e+2"

        (255L).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255L).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        (-255L).ToString("e", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-2.550000e+2"

    testCase "uint64.ToString 'E' works"
    <| fun () ->
        (255UL).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255UL).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

        (255UL).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255UL).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.550000000000000e+2"

    testCase "float.ToString 'E' works"
    <| fun () ->
        (255.2357).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255.2357).ToString("E15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.552357000000000e+2"

        // (-255.2357).ToString("E", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.552357e+2"

        (255.2357).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255.2357).ToString("e15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.552357000000000e+2"

        // (-255.2357).ToString("e", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.552357e+2"

    testCase "float32.ToString 'E' works"
    <| fun () ->
        (255.2357f).ToString("E2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255.2357f).ToString("E5", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55236e+2"

        // (-255.2357f).ToString("E", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.552357e+2"

        (255.2357f).ToString("e2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55e+2"

        (255.2357f).ToString("e5", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.55236e+2"

        // (-255.2357f).ToString("e", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "-2.552357e+2"

    testCase "byte.ToString 'F' works"
    <| fun () ->
        (255uy).ToString("F2") |> equal "255.00"

        (255uy).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.000000000000000"

    testCase "sbyte.ToString 'F' works"
    <| fun () ->
        (127y).ToString("F2", CultureInfo.InvariantCulture) |> equal "127.00"

        (127y).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "127.000000000000000"

        (-127y).ToString("F", CultureInfo.InvariantCulture) |> equal "-127.00"

    testCase "int16.ToString 'F' works"
    <| fun () ->
        (255s).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.00"

        (255s).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.000000000000000"

        (-255s).ToString("F", CultureInfo.InvariantCulture) |> equal "-255.00"

    testCase "uint16.ToString 'F' works"
    <| fun () ->
        (255us).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.00"

        (255us).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.000000000000000"

    testCase "int32.ToString 'F' works"
    <| fun () ->
        (255).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.00"

        (255).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.000000000000000"

        (-255).ToString("F", CultureInfo.InvariantCulture) |> equal "-255.00"

        (235672367).ToString("F2", CultureInfo.InvariantCulture) |> equal "235672367.00"

        (235672367).ToString("F0", CultureInfo.InvariantCulture) |> equal "235672367"

    testCase "uint32.ToString 'F' works"
    <| fun () ->
        (255u).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.00"

        (255u).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.000000000000000"

    testCase "int64.ToString 'F' works"
    <| fun () ->
        (255L).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.00"

        (255L).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.000000000000000"

        (-255L).ToString("F", CultureInfo.InvariantCulture) |> equal "-255.00"

    testCase "uint64.ToString 'F' works"
    <| fun () ->
        // (255UL).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.00"

        (255UL).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.000000000000000"

    testCase "float.ToString 'F' works"
    <| fun () ->
        (255.2357).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.24"

        (255.2357).ToString("F15", CultureInfo.InvariantCulture)
        |> equal "255.235700000000008"

        (-255.2357).ToString("F", CultureInfo.InvariantCulture) |> equal "-255.24"

    testCase "float32.ToString 'F' works"
    <| fun () ->
        (255.2357f).ToString("F2", CultureInfo.InvariantCulture) |> equal "255.24"

        (255.2357f).ToString("F5", CultureInfo.InvariantCulture)
        |> equal "255.23570"

        (-255.2357f).ToString("F", CultureInfo.InvariantCulture) |> equal "-255.24"

    testCase "byte.ToString 'G' works"
    <| fun () ->
        (255uy).ToString("G2") |> adaptExponentValue |> equal "2.6e+2"

        (255uy).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255"

    testCase "sbyte.ToString 'G' works"
    <| fun () ->
        (127y).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "1.3e+2"

        (127y).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "127"

        (-127y).ToString("G", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-127"

    testCase "int16.ToString 'G' works"
    <| fun () ->
        (255s).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.6e+2"

        (255s).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255"

        (-255s).ToString("G", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-255"

    testCase "uint16.ToString 'G' works"
    <| fun () ->
        (255us).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.6e+2"

        (255us).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255"

    testCase "int32.ToString 'G' works"
    <| fun () ->
        (255).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.6e+2"

        (255).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255"

        (-255).ToString("G", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-255"

        (235672367).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.4e+8"

        // JS holds this int as -0
        [ -("0".Length - 1) ]
        |> List.map (fun x -> x.ToString("G", CultureInfo.InvariantCulture), x.ToString("g5", CultureInfo.InvariantCulture))
        |> equal [ ("0", "0") ]

    testCase "uint32.ToString 'G' works"
    <| fun () ->
        (255u).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.6e+2"

        (255u).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255"

    testCase "int64.ToString 'G' works"
    <| fun () ->
        // (255L).ToString("G2", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "2.6e+2"

        (255L).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255"

        (-255L).ToString("G", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-255"

    testCase "uint64.ToString 'G' works"
    <| fun () ->
        // (255UL).ToString("G2", CultureInfo.InvariantCulture)
        // |> adaptExponentValue
        // |> equal "2.6e+2"

        (255UL).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255"

    testCase "float.ToString 'G' works"
    <| fun () ->
        (255.2357).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.6e+2"

        (255.2357).ToString("G15", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255.2357"

        (-255.2357).ToString("G", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-255.2357"

    testCase "float32.ToString 'G' works"
    <| fun () ->
        (255.2357f).ToString("G2", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "2.6e+2"

        (255.2357f).ToString("G5", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "255.24"

        (-255.2357f).ToString("G", CultureInfo.InvariantCulture)
        |> adaptExponentValue
        |> equal "-255.2357"

    testCase "float.ToString 'G' chooses the notation like .NET"
    <| fun () ->
        (1e-4).ToString("G", CultureInfo.InvariantCulture) |> equal "0.0001"
        (1.5e-5).ToString("G", CultureInfo.InvariantCulture) |> equal "1.5E-05"
        (1.5e-5).ToString("g", CultureInfo.InvariantCulture) |> equal "1.5e-05"
        (1e16).ToString("G", CultureInfo.InvariantCulture) |> equal "10000000000000000"
        (1e17).ToString("G", CultureInfo.InvariantCulture) |> equal "1E+17"
        (123456789012345678901.0).ToString("G", CultureInfo.InvariantCulture) |> equal "1.2345678901234568E+20"
        negZero.ToString("G", CultureInfo.InvariantCulture) |> equal "-0"
        (123.456).ToString("G0", CultureInfo.InvariantCulture) |> equal "123.456"
        (1.5e-5).ToString("G3", CultureInfo.InvariantCulture) |> equal "1.5E-05"
        (1.5e-5).ToString("G17", CultureInfo.InvariantCulture) |> equal "1.5E-05"
        (5e-5).ToString("G17", CultureInfo.InvariantCulture) |> equal "5.0000000000000002E-05"
        negZero.ToString("G17", CultureInfo.InvariantCulture) |> equal "-0"
        (1e16).ToString("G16", CultureInfo.InvariantCulture) |> equal "1E+16"
        (1e17).ToString("G20", CultureInfo.InvariantCulture) |> equal "100000000000000000"
        (0.1 + 0.2).ToString("G20", CultureInfo.InvariantCulture) |> equal "0.30000000000000004441"
        $"{1.5e-5:G}" |> equal "1.5E-05"
        String.Format(CultureInfo.InvariantCulture, "{0:g}", 1e17) |> equal "1e+17"

    testCase "float32.ToString 'G' chooses the digits and notation like .NET"
    <| fun () ->
        (0.1f).ToString("G", CultureInfo.InvariantCulture) |> equal "0.1"
        (float32 negZero).ToString("G", CultureInfo.InvariantCulture) |> equal "-0"
        (1.5e-5f).ToString("G", CultureInfo.InvariantCulture) |> equal "1.5E-05"
        (1e8f).ToString("G", CultureInfo.InvariantCulture) |> equal "100000000"
        (1e9f).ToString("g", CultureInfo.InvariantCulture) |> equal "1e+09"
        (123456789.f).ToString("G", CultureInfo.InvariantCulture) |> equal "123456790"
        (0.1f).ToString("G9", CultureInfo.InvariantCulture) |> equal "0.100000001"
        (1e8f).ToString("G5", CultureInfo.InvariantCulture) |> equal "1E+08"

    testCase "ToString 'G' keeps the trailing zeros of the integer part"
    <| fun () ->
        (100000).ToString("G", CultureInfo.InvariantCulture) |> equal "100000"
        (100).ToString("G", CultureInfo.InvariantCulture) |> equal "100"
        (0).ToString("G", CultureInfo.InvariantCulture) |> equal "0"
        (-1200).ToString("G", CultureInfo.InvariantCulture) |> equal "-1200"
        (100.0).ToString("G", CultureInfo.InvariantCulture) |> equal "100"
        (100000L).ToString("G", CultureInfo.InvariantCulture) |> equal "100000"
        (100000).ToString("G4", CultureInfo.InvariantCulture) |> equal "1E+05"
        (100000).ToString("g4", CultureInfo.InvariantCulture) |> equal "1e+05"
        (1.5).ToString("G4", CultureInfo.InvariantCulture) |> equal "1.5"

    testCase "ToString 'E' pads the exponent and keeps its case"
    <| fun () ->
        (100000).ToString("E", CultureInfo.InvariantCulture) |> equal "1.000000E+005"
        (100000).ToString("e", CultureInfo.InvariantCulture) |> equal "1.000000e+005"
        (100000).ToString("E0", CultureInfo.InvariantCulture) |> equal "1E+005"
        (100000).ToString("E2", CultureInfo.InvariantCulture) |> equal "1.00E+005"
        (1234.5678).ToString("E", CultureInfo.InvariantCulture) |> equal "1.234568E+003"
        (0.00012).ToString("E2", CultureInfo.InvariantCulture) |> equal "1.20E-004"
        (-1234.5).ToString("E2", CultureInfo.InvariantCulture) |> equal "-1.23E+003"
        $"{100000L:E}" |> equal "1.000000E+005"
        $"{100000L:E2}" |> equal "1.00E+005"

    testCase "ToString 'E' keeps every digit of a 64 bit integer"
    <| fun () ->
        (0L).ToString("E2", CultureInfo.InvariantCulture) |> equal "0.00E+000"
        (100000L).ToString("e4", CultureInfo.InvariantCulture) |> equal "1.0000e+005"
        (999999L).ToString("E2", CultureInfo.InvariantCulture) |> equal "1.00E+006"
        (9223372036854775807L).ToString("E17", CultureInfo.InvariantCulture)
        |> equal "9.22337203685477581E+018"
        (-9223372036854775808L).ToString("E2", CultureInfo.InvariantCulture) |> equal "-9.22E+018"
        (18446744073709551615UL).ToString("E", CultureInfo.InvariantCulture) |> equal "1.844674E+019"

    testCase "ToString with a custom percent format multiplies by 100"
    <| fun () ->
        (100000).ToString("0.0%", CultureInfo.InvariantCulture) |> equal "10000000.0%"
        (0.1234).ToString("0.00%", CultureInfo.InvariantCulture) |> equal "12.34%"
        (0.5).ToString("#.##%", CultureInfo.InvariantCulture) |> equal "50%"
        (0.42).ToString("0%", CultureInfo.InvariantCulture) |> equal "42%"
        (-0.5).ToString("0.0%", CultureInfo.InvariantCulture) |> equal "-50.0%"
        (0.5).ToString("0.0%%", CultureInfo.InvariantCulture) |> equal "5000.0%%"
        (0.5).ToString("%0.0", CultureInfo.InvariantCulture) |> equal "%50.0"

    testCase "ToString with a custom format scales by trailing commas"
    <| fun () ->
        (100000).ToString("0,", CultureInfo.InvariantCulture) |> equal "100"
        (100000).ToString("0,,", CultureInfo.InvariantCulture) |> equal "0"
        (-123456789).ToString("0,,", CultureInfo.InvariantCulture) |> equal "-123"
        (1234567890).ToString("#,#,,", CultureInfo.InvariantCulture) |> equal "1,235"
        (123456789).ToString("0,,.0", CultureInfo.InvariantCulture) |> equal "123.5"
        (1234567.0).ToString("0,,", CultureInfo.InvariantCulture) |> equal "1"
        // A comma that is not next to the decimal point only turns on digit grouping
        (123456789).ToString("#,,#", CultureInfo.InvariantCulture) |> equal "123,456,789"
        (100000).ToString("#,#", CultureInfo.InvariantCulture) |> equal "100,000"
        // .NET ignores commas placed after the decimal placeholders
        (123456789).ToString("0.0,,", CultureInfo.InvariantCulture) |> equal "123456789.0"

    testCase "byte.ToString 'N' works"
    <| fun () ->
        (255uy).ToString("N2") |> equal "255.00"

        // (255uy).ToString("N15", CultureInfo.InvariantCulture) |> equal "255.000000000000000"

        (255uy).ToString("N", CultureInfo.InvariantCulture) |> equal "255.00"

    testCase "sbyte.ToString 'N' works"
    <| fun () ->
        (127y).ToString("N2", CultureInfo.InvariantCulture) |> equal "127.00"

        // (127y).ToString("N15", CultureInfo.InvariantCulture) |> equal "127.000000000000000"

        (-127y).ToString("N", CultureInfo.InvariantCulture) |> equal "-127.00"

    testCase "int16.ToString 'N' works"
    <| fun () ->
        (255s).ToString("N2", CultureInfo.InvariantCulture) |> equal "255.00"

        // (255s).ToString("N15", CultureInfo.InvariantCulture) |> equal "255.000000000000000"

        (-255s).ToString("N", CultureInfo.InvariantCulture) |> equal "-255.00"

    testCase "uint16.ToString 'N' works"
    <| fun () ->
        (255us).ToString("N2", CultureInfo.InvariantCulture) |> equal "255.00"

        // (255us).ToString("N15", CultureInfo.InvariantCulture) |> equal "255.000000000000000"

        (255us).ToString("N", CultureInfo.InvariantCulture) |> equal "255.00"

    testCase "int32.ToString 'N' works"
    <| fun () ->
        (255).ToString("N2", CultureInfo.InvariantCulture) |> equal "255.00"

        // (255).ToString("N15", CultureInfo.InvariantCulture) |> equal "255.000000000000000"

        (-255).ToString("N", CultureInfo.InvariantCulture) |> equal "-255.00"

        (235672367).ToString("N2", CultureInfo.InvariantCulture) |> equal "235,672,367.00"

        // #2582: zero precision must not leave a trailing dot
        (255).ToString("N0", CultureInfo.InvariantCulture) |> equal "255"
        (-255).ToString("N0", CultureInfo.InvariantCulture) |> equal "-255"
        (1000000).ToString("N0", CultureInfo.InvariantCulture) |> equal "1,000,000"

    testCase "uint32.ToString 'N' works"
    <| fun () ->
        (255u).ToString("N2", CultureInfo.InvariantCulture) |> equal "255.00"

        // (255u).ToString("N15", CultureInfo.InvariantCulture) |> equal "255.000000000000000"

        (255u).ToString("N", CultureInfo.InvariantCulture) |> equal "255.00"

    testCase "int64.ToString 'N' works"
    <| fun () ->
        (255L).ToString("N2", CultureInfo.InvariantCulture)
        |> equal "255.00"

        (255L).ToString("N15", CultureInfo.InvariantCulture) |> equal "255.000000000000000"

        (-255L).ToString("N", CultureInfo.InvariantCulture) |> equal "-255.00"

    testCase "uint64.ToString 'N' works"
    <| fun () ->
        (255UL).ToString("N2", CultureInfo.InvariantCulture)
        |> equal "255.00"

        (255UL).ToString("N15", CultureInfo.InvariantCulture) |> equal "255.000000000000000"

        (255UL).ToString("N", CultureInfo.InvariantCulture) |> equal "255.00"

    testCase "float.ToString 'N' works"
    <| fun () ->
        (255.2357).ToString("N2", CultureInfo.InvariantCulture) |> equal "255.24"

        (255.2357).ToString("N4", CultureInfo.InvariantCulture) |> equal "255.2357"

        (-255.2357).ToString("N", CultureInfo.InvariantCulture) |> equal "-255.24"

        // #2582: zero precision must not leave a trailing dot
        (255.7).ToString("N0", CultureInfo.InvariantCulture) |> equal "256"
        (-255.7).ToString("N0", CultureInfo.InvariantCulture) |> equal "-256"

    testCase "float32.ToString 'N' works"
    <| fun () ->
        (255.2357f).ToString("N2", CultureInfo.InvariantCulture) |> equal "255.24"

        (255.2357).ToString("N4", CultureInfo.InvariantCulture) |> equal "255.2357"

        (-255.2357f).ToString("N", CultureInfo.InvariantCulture)
        |> equal "-255.24"

    testCase "byte.ToString 'P' works"
    <| fun () ->
        (255uy).ToString("P2")
        // In .NET byte seems to not have a space before the % sign
        |> fun str -> str.Replace(" %", "%")
        |> equal "25,500.00%"

        (255uy).ToString("P15", CultureInfo.InvariantCulture) |> equal "25,500.000000000000000 %"

        (255uy).ToString("P", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

    testCase "sbyte.ToString 'P' works"
    <| fun () ->
        (127y).ToString("P2", CultureInfo.InvariantCulture) |> equal "12,700.00 %"

        (127y).ToString("P15", CultureInfo.InvariantCulture) |> equal "12,700.000000000000000 %"

        (-127y).ToString("P", CultureInfo.InvariantCulture) |> equal "-12,700.00 %"

    testCase "int16.ToString 'P' works"
    <| fun () ->
        (255s).ToString("P2", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

        (255s).ToString("P15", CultureInfo.InvariantCulture) |> equal "25,500.000000000000000 %"

        (-255s).ToString("P", CultureInfo.InvariantCulture) |> equal "-25,500.00 %"

    testCase "uint16.ToString 'P' works"
    <| fun () ->
        (255us).ToString("P2", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

        (255us).ToString("P15", CultureInfo.InvariantCulture) |> equal "25,500.000000000000000 %"

        (255us).ToString("P", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

    testCase "int32.ToString 'P' works"
    <| fun () ->
        (255).ToString("P2", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

        (255).ToString("P15", CultureInfo.InvariantCulture) |> equal "25,500.000000000000000 %"

        (-255).ToString("P", CultureInfo.InvariantCulture) |> equal "-25,500.00 %"

        (235672367).ToString("P2", CultureInfo.InvariantCulture) |> equal "23,567,236,700.00 %"
        (1).ToString("P2", CultureInfo.InvariantCulture) |> equal "100.00 %"
        (0.34).ToString("P2", CultureInfo.InvariantCulture) |> equal "34.00 %"

        // #2582: zero precision must not leave a trailing dot
        (1).ToString("P0", CultureInfo.InvariantCulture) |> equal "100 %"
        (-1).ToString("P0", CultureInfo.InvariantCulture) |> equal "-100 %"
        (0.5).ToString("P0", CultureInfo.InvariantCulture) |> equal "50 %"

    testCase "uint32.ToString 'P' works"
    <| fun () ->
        (255u).ToString("P2", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

        (255u).ToString("P15", CultureInfo.InvariantCulture) |> equal "25,500.000000000000000 %"

        (255u).ToString("P", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

    testCase "int64.ToString 'P' works"
    <| fun () ->
        (255L).ToString("P2", CultureInfo.InvariantCulture)
        |> equal "25,500.00 %"

        (255L).ToString("P15", CultureInfo.InvariantCulture) |> equal "25,500.000000000000000 %"

        (-255L).ToString("P", CultureInfo.InvariantCulture) |> equal "-25,500.00 %"

    testCase "uint64.ToString 'P' works"
    <| fun () ->
        (255UL).ToString("P2", CultureInfo.InvariantCulture)
        |> equal "25,500.00 %"

        (255UL).ToString("P15", CultureInfo.InvariantCulture) |> equal "25,500.000000000000000 %"

        (255UL).ToString("P", CultureInfo.InvariantCulture) |> equal "25,500.00 %"

    testCase "float.ToString 'P' works"
    <| fun () ->
        (255.2357).ToString("P2", CultureInfo.InvariantCulture) |> equal "25,523.57 %"

        (255.2357).ToString("P5", CultureInfo.InvariantCulture) |> equal "25,523.57000 %"

        (-255.2357).ToString("P", CultureInfo.InvariantCulture) |> equal "-25,523.57 %"

    testCase "float32.ToString 'P' works"
    <| fun () ->
        (255.2357f).ToString("P2", CultureInfo.InvariantCulture) |> equal "25,523.57 %"

        (255.2357f).ToString("P3", CultureInfo.InvariantCulture)
        |> equal "25,523.570 %"

        (-255.2357f).ToString("P", CultureInfo.InvariantCulture)
        |> equal "-25,523.57 %"

    testCase "float.ToString 'R' works"
    <| fun () ->
        (0.).ToString("R", CultureInfo.InvariantCulture) |> equal "0"
        negZero.ToString("R", CultureInfo.InvariantCulture) |> equal "-0"
        (1.5).ToString("R") |> equal "1.5"
        (0.1 + 0.2).ToString("R", CultureInfo.InvariantCulture) |> equal "0.30000000000000004"
        (1e-4).ToString("R", CultureInfo.InvariantCulture) |> equal "0.0001"
        (1.5e-5).ToString("R", CultureInfo.InvariantCulture) |> equal "1.5E-05"
        (1.5e-5).ToString("r", CultureInfo.InvariantCulture) |> equal "1.5e-05"
        (1.5e-5).ToString("R3", CultureInfo.InvariantCulture) |> equal "1.5E-05"
        (1e-7).ToString("R", CultureInfo.InvariantCulture) |> equal "1E-07"
        (1e15).ToString("R", CultureInfo.InvariantCulture) |> equal "1000000000000000"
        (1e16).ToString("R", CultureInfo.InvariantCulture) |> equal "10000000000000000"
        (1e17).ToString("R", CultureInfo.InvariantCulture) |> equal "1E+17"
        (12345678901234567.0).ToString("R", CultureInfo.InvariantCulture) |> equal "12345678901234568"
        (123456789012345678901.0).ToString("R", CultureInfo.InvariantCulture) |> equal "1.2345678901234568E+20"
        (1e21).ToString("r", CultureInfo.InvariantCulture) |> equal "1e+21"
        Double.Epsilon.ToString("R", CultureInfo.InvariantCulture) |> equal "5E-324"
        Double.MaxValue.ToString("R", CultureInfo.InvariantCulture) |> equal "1.7976931348623157E+308"
        Double.MinValue.ToString("R", CultureInfo.InvariantCulture) |> equal "-1.7976931348623157E+308"
        nan.ToString("R", CultureInfo.InvariantCulture) |> equal "NaN"
        infinity.ToString("R", CultureInfo.InvariantCulture) |> equal "Infinity"
        (-infinity).ToString("R", CultureInfo.InvariantCulture) |> equal "-Infinity"

    testCase "float32.ToString 'R' works"
    <| fun () ->
        (0.1f).ToString("R", CultureInfo.InvariantCulture) |> equal "0.1"
        (0.1f + 0.2f).ToString("R", CultureInfo.InvariantCulture) |> equal "0.3"
        (float32 negZero).ToString("R", CultureInfo.InvariantCulture) |> equal "-0"
        (1.5e-5f).ToString("r", CultureInfo.InvariantCulture) |> equal "1.5e-05"
        (1e8f).ToString("R", CultureInfo.InvariantCulture) |> equal "100000000"
        (1e9f).ToString("R", CultureInfo.InvariantCulture) |> equal "1E+09"
        (123456789.f).ToString("R", CultureInfo.InvariantCulture) |> equal "123456790"
        (1234.5678f).ToString("R", CultureInfo.InvariantCulture) |> equal "1234.5677"
        (-306242.625f).ToString("R", CultureInfo.InvariantCulture) |> equal "-306242.62"
        (1.2621775e-29f).ToString("R", CultureInfo.InvariantCulture) |> equal "1.2621775E-29"
        Single.Epsilon.ToString("R", CultureInfo.InvariantCulture) |> equal "1E-45"
        Single.MaxValue.ToString("R", CultureInfo.InvariantCulture) |> equal "3.4028235E+38"
        nanf.ToString("R", CultureInfo.InvariantCulture) |> equal "NaN"

    testCase "ToString 'R' works for integers and decimals"
    <| fun () ->
        (5).ToString("R", CultureInfo.InvariantCulture) |> equal "5"
        (-2147483648).ToString("r", CultureInfo.InvariantCulture) |> equal "-2147483648"
        (5uy).ToString("R", CultureInfo.InvariantCulture) |> equal "5"
        Int64.MaxValue.ToString("R", CultureInfo.InvariantCulture) |> equal "9223372036854775807"
        UInt64.MaxValue.ToString("R", CultureInfo.InvariantCulture) |> equal "18446744073709551615"
        (1.50M).ToString("R", CultureInfo.InvariantCulture) |> equal "1.50"
        (1.2345M).ToString("R3", CultureInfo.InvariantCulture) |> equal "1.23"
        // JS holds this int as -0
        [ -("0".Length - 1) ] |> List.map (fun x -> x.ToString("R", CultureInfo.InvariantCulture)) |> equal [ "0" ]

    testCase "String.Format and interpolation support 'R'"
    <| fun () ->
        String.Format("{0:R}", 1.5e-5) |> equal "1.5E-05"
        String.Format(CultureInfo.InvariantCulture, "{0:r}", negZero) |> equal "-0"
        String.Format(CultureInfo.InvariantCulture, "{0,8:R}", 1.5) |> equal "     1.5"
        String.Format("{0:R}", 12345678901234567890I) |> equal "12345678901234567890"
        $"{1e17:R}" |> equal "1E+17"
        $"{0.1 + 0.2:R}" |> equal "0.30000000000000004"
        let format = "R"
        (1e-7).ToString(format, CultureInfo.InvariantCulture) |> equal "1E-07"

    testCase "float.ToString() chooses the notation like .NET"
    <| fun () ->
        let values = [ negZero; 1e-4; 1.5e-5; 1e-7; 1e16; 1e17; 123456789012345678901.0; 1e21; Double.Epsilon ]

        let expected =
            [
                "-0"
                "0.0001"
                "1.5E-05"
                "1E-07"
                "10000000000000000"
                "1E+17"
                "1.2345678901234568E+20"
                "1E+21"
                "5E-324"
            ]

        values |> List.map string |> equal expected
        values |> List.map (fun x -> x.ToString()) |> equal expected
        values |> List.map (fun x -> $"{x}") |> equal expected
        values |> List.map (fun x -> String.Format("{0}", x)) |> equal expected
        values |> List.map (sprintf "%O") |> equal expected
        $"%.1f{2.5} {1e17}" |> equal "2.5 1E+17"
        String.Format("{0,6}", negZero) |> equal "    -0"

    testCase "float32.ToString() chooses the digits and notation like .NET"
    <| fun () ->
        let values = [ float32 negZero; 1.5e-5f; 3.14f; 1e8f; 1e15f ]
        let expected = [ "-0"; "1.5E-05"; "3.14"; "100000000"; "1E+15" ]
        values |> List.map string |> equal expected
        values |> List.map (fun x -> x.ToString()) |> equal expected
        values |> List.map (fun x -> $"{x}") |> equal expected

    testCase "float.ToString() keeps the .NET digits on both sides of the notation thresholds"
    <| fun () ->
        let cases =
            [
                0.0,                     "0"
                1e-4,                    "0.0001"
                -1e-4,                   "-0.0001"
                9.999999999999999e-5,    "9.999999999999999E-05"
                0.00010000000000000002,  "0.00010000000000000002"
                0.1 + 0.2,               "0.30000000000000004"
                123456789.125,           "123456789.125"
                -1234.5,                 "-1234.5"
                2251799813685248.25,     "2251799813685248"
                9007199254740993.0,      "9007199254740992"
                1e15,                    "1000000000000000"
                1e16,                    "10000000000000000"
                99999999999999984.0,     "99999999999999980"
                -99999999999999984.0,    "-99999999999999980"
                1e17,                    "1E+17"
                1.0000000000000002e17,   "1.0000000000000002E+17"
                Double.MaxValue,         "1.7976931348623157E+308"
                2.2250738585072014e-308, "2.2250738585072014E-308"
                4.94065645841247e-322,   "4.94E-322"
            ]

        let values, expected = List.unzip cases

        values |> List.map string |> equal expected
        values |> List.map (fun x -> x.ToString()) |> equal expected
        values |> List.map (fun x -> $"{x}") |> equal expected
        values |> List.map (fun x -> String.Format("{0}", x)) |> equal expected
        values |> List.map (sprintf "%O") |> equal expected
        [ nan; infinity; -infinity ] |> List.map string |> equal [ "NaN"; "Infinity"; "-Infinity" ]

    testCase "float32.ToString() keeps the .NET digits for integers, short and long values"
    <| fun () ->
        let cases =
            [
                0f,                     "0"
                16777215f,              "16777215"
                16777216f,              "16777216"
                16777218f,              "16777218"
                -8388609f,              "-8388609"
                33554432f,              "33554432"
                8388608.5f,             "8388608"
                0.1f,                   "0.1"
                0.3f,                   "0.3"
                -1.5f,                  "-1.5"
                100000f,                "100000"
                999999f,                "999999"
                1234567f,               "1234567"
                123456.7f,              "123456.7"
                1.0000001f,             "1.0000001"
                18.0078125f,            "18.007812"
                -1.00390625f,           "-1.0039062"
                0.0001f,                "0.0001"
                9.999999e-5f,           "9.999999E-05"
                1e-5f,                  "1E-05"
                999999940f,             "999999940"
                1e9f,                   "1E+09"
                1.5474250491067253e26f, "1.5474251E+26"
                1.262177448353619e-29f, "1.2621775E-29"
                1.17549435e-38f,        "1.1754944E-38"
                1.1754942e-38f,         "1.1754942E-38"
                Single.Epsilon,         "1E-45"
                Single.MaxValue,        "3.4028235E+38"
            ]

        let values, expected = List.unzip cases

        values |> List.map string |> equal expected
        values |> List.map (fun x -> x.ToString()) |> equal expected
        values |> List.map (fun x -> $"{x}") |> equal expected
        [ nanf; infinityf; -infinityf ] |> List.map string |> equal [ "NaN"; "Infinity"; "-Infinity" ]

    testCase "Negated integer zero is written without a sign"
    <| fun () ->
        let x = List.head [ 0 ]
        String.Format("{0}", -x) |> equal "0"
        String.Format("{0}", x * -1) |> equal "0"
        String.Format("{0} {1} {2} {3}", -x, x * -1, -0.0, 1.5) |> equal "0 0 -0 1.5"
        String.Format("{0} {1}", byte x, -(int16 x)) |> equal "0 0"
        String.Format("{0:N0} {0:G}", -x) |> equal "0 0"
        sprintf "%O" (-x) |> equal "0"
        string (-x) |> equal "0"
        (-x).ToString() |> equal "0"
        $"{-x}" |> equal "0"

    testCase "byte.ToString 'X' works" <| fun () ->
        (255uy).ToString("X2") |> equal "FF"
        (255uy).ToString("X15") |> equal "0000000000000FF"

    testCase "sbyte.ToString 'X' works" <| fun () ->
        (1y).ToString("X2") |> equal "01"
        (127y).ToString("X2") |> equal "7F"
        (127y).ToString("X15") |> equal "00000000000007F"
        // (-127y).ToString("X") |> equal "81"

    testCase "int16.ToString 'X' works" <| fun () ->
        (255s).ToString("X2") |> equal "FF"
        (255s).ToString("X15") |> equal "0000000000000FF"
        // (-255s).ToString("X") |> equal "FF01"

    testCase "uint16.ToString 'X' works" <| fun () ->
        (255us).ToString("X2") |> equal "FF"
        (255us).ToString("X15") |> equal "0000000000000FF"

    testCase "int32.ToString 'X' works" <| fun () ->
        (255).ToString("X2") |> equal "FF"
        (255).ToString("X15") |> equal "0000000000000FF"
        (-255).ToString("X") |> equal "FFFFFF01"

    testCase "uint32.ToString 'X' works" <| fun () ->
        (255u).ToString("X2") |> equal "FF"
        (255u).ToString("X15") |> equal "0000000000000FF"

    testCase "int64.ToString 'X' works" <| fun () ->
        (255L).ToString("X2", CultureInfo.InvariantCulture) |> equal "FF"
        (255L).ToString("X15", CultureInfo.InvariantCulture) |> equal "0000000000000FF"
        (-255L).ToString("X", CultureInfo.InvariantCulture) |> equal "FFFFFFFFFFFFFF01"

        (25523678236826386L).ToString("x2", CultureInfo.InvariantCulture) |> equal "5aada66eaadb12"

    testCase "uint64.ToString 'X' works" <| fun () ->
        (255UL).ToString("X2", CultureInfo.InvariantCulture) |> equal "FF"
        (255UL).ToString("X15", CultureInfo.InvariantCulture) |> equal "0000000000000FF"

    testCase "decimal.ToString 'X' throws" <| fun () ->
        throwsAnyError( fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "X"
            (2323.2368723m).ToString(format())
        )

    testCase "float.ToString 'X' throws" <| fun () ->
        throwsAnyError( fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "X"
            (2323.2368723).ToString(format())
        )

    testCase "float32.ToString 'X' throws" <| fun () ->
        throwsAnyError( fun _ ->
            // Use a function to prevet detection at the compile time by Fable
            let format () = "X"
            (2323.2368723f).ToString(format())
        )

    testCase "System.Int32.ToString works" <| fun () ->
        (5592405).ToString() |> equal "5592405"

    testCase "System.Int64.ToString works" <| fun () ->
        (5592405L).ToString() |> equal "5592405"

    testCase "System.BigInt.ToString works" <| fun () ->
        (5592405I).ToString() |> equal "5592405"

    testCase "System.Decimal.ToString works" <| fun () ->
        (5592405M).ToString() |> equal "5592405"

    //-------------------------------------
    // System.Convert
    //-------------------------------------

    testCase "System.Convert.ToChar works" <| fun () ->
        let x = 'a'
        char(97y) |> equal x
        char(97uy) |> equal x
        char(97s) |> equal x
        char(97) |> equal x
        char(0xFFFF + 98) |> equal x
        char(97L) |> equal x
        char(97u) |> equal x
        char(97us) |> equal x
        char(97uL) |> equal x
        char(97.f) |> equal x
        char(97.0) |> equal x
        char(97.m) |> equal x
        char(97I) |> equal x
        char("a") |> equal x
        char('a') |> equal x

        Convert.ToChar(97y) |> equal x
        Convert.ToChar(97uy) |> equal x
        Convert.ToChar(97s) |> equal x
        Convert.ToChar(97) |> equal x
        Convert.ToChar(97L) |> equal x
        Convert.ToChar(97u) |> equal x
        Convert.ToChar(97us) |> equal x
        Convert.ToChar(97ul) |> equal x
        Convert.ToChar(97uL) |> equal x
        Convert.ToChar("a") |> equal x
        Convert.ToChar('a') |> equal x

    testCase "Negative fractions truncate toward zero when converted to small integers" <| fun () ->
        sbyte(-7.9) |> equal -7y
        sbyte(-7.9f) |> equal -7y
        int16(-7.9) |> equal -7s
        int16(-7.9f) |> equal -7s
        byte(7.9) |> equal 7uy
        uint16(7.9) |> equal 7us

    testCase "System.Convert.ToSByte works" <| fun () ->
        let x = 1y
        sbyte(1y) |> equal x
        sbyte(1uy) |> equal x
        sbyte(257s) |> equal x
        sbyte(257) |> equal x
        sbyte(257L) |> equal x
        sbyte(257u) |> equal x
        sbyte(257us) |> equal x
        sbyte(257ul) |> equal x
        sbyte(257uL) |> equal x
        sbyte(1.f) |> equal x
        sbyte(1.) |> equal x
        sbyte(1.4) |> equal x
        sbyte(1.5) |> equal x
        sbyte(1.6) |> equal x
        sbyte(1.m) |> equal x
        sbyte("1") |> equal x
        (fun () -> sbyte("1.4")) |> throwsError ""
        (fun () -> sbyte("foo")) |> throwsError ""

        Convert.ToSByte(1y) |> equal x
        Convert.ToSByte(1uy) |> equal x
        Convert.ToSByte(1s) |> equal x
        Convert.ToSByte(1) |> equal x
        Convert.ToSByte(1L) |> equal x
        Convert.ToSByte(1u) |> equal x
        Convert.ToSByte(1us) |> equal x
        Convert.ToSByte(1ul) |> equal x
        Convert.ToSByte(1uL) |> equal x
        Convert.ToSByte(1.f) |> equal x
        Convert.ToSByte(1.) |> equal x
        Convert.ToSByte(1.m) |> equal x
        Convert.ToSByte(1.4) |> equal x
        Convert.ToSByte(1.5) |> equal (x+x)
        Convert.ToSByte(1.6) |> equal (x+x)
        Convert.ToSByte(2.5) |> equal (x+x)
        Convert.ToSByte(2.6) |> equal (x+x+x)
        Convert.ToSByte(3.5) |> equal (x+x+x+x)
        Convert.ToSByte("1") |> equal x
        Convert.ToSByte('a') |> equal 97y
        (fun () -> Convert.ToSByte("1.4")) |> throwsError ""
        (fun () -> Convert.ToSByte("foo")) |> throwsError ""

    testCase "System.Convert.ToInt16 works" <| fun () ->
        let x = 1s
        int16(1y) |> equal x
        int16(1uy) |> equal x
        int16(1s) |> equal x
        int16(65537) |> equal x
        int16(65537L) |> equal x
        int16(65537u) |> equal x
        int16(1us) |> equal x
        int16(65537ul) |> equal x
        int16(65537uL) |> equal x
        int16(1.f) |> equal x
        int16(1.) |> equal x
        int16(1.4) |> equal x
        int16(1.5) |> equal x
        int16(1.6) |> equal x
        int16(1.m) |> equal x
        int16("1") |> equal x
        (fun () -> int16("1.4")) |> throwsError ""
        (fun () -> int16("foo")) |> throwsError ""

        Convert.ToInt16(1y) |> equal x
        Convert.ToInt16(1uy) |> equal x
        Convert.ToInt16(1s) |> equal x
        Convert.ToInt16(1) |> equal x
        Convert.ToInt16(1L) |> equal x
        Convert.ToInt16(1u) |> equal x
        Convert.ToInt16(1us) |> equal x
        Convert.ToInt16(1ul) |> equal x
        Convert.ToInt16(1uL) |> equal x
        Convert.ToInt16(1.f) |> equal x
        Convert.ToInt16(1.) |> equal x
        Convert.ToInt16(1.m) |> equal x
        Convert.ToInt16(1.4) |> equal x
        Convert.ToInt16(1.5) |> equal (x+x)
        Convert.ToInt16(1.6) |> equal (x+x)
        Convert.ToInt16(2.5) |> equal (x+x)
        Convert.ToInt16(2.6) |> equal (x+x+x)
        Convert.ToInt16(3.5) |> equal (x+x+x+x)
        Convert.ToInt16("1") |> equal x
        Convert.ToInt16('a') |> equal 97s
        (fun () -> Convert.ToInt16("1.4")) |> throwsError ""
        (fun () -> Convert.ToInt16("foo")) |> throwsError ""

    testCase "System.Convert.ToInt32 works" <| fun () ->
        let x = 1
        int(1y) |> equal x
        int(1uy) |> equal x
        int(1s) |> equal x
        int(1) |> equal x
        int(1L) |> equal x
        int(1u) |> equal x
        int(1us) |> equal x
        int(1ul) |> equal x
        int(1uL) |> equal x
        int(1.f) |> equal x
        int(1.) |> equal x
        int(1.4) |> equal x
        int(1.5) |> equal x
        int(1.6) |> equal x
        int(1.m) |> equal x
        int("1") |> equal x
        (fun () -> int("1.4")) |> throwsError ""
        (fun () -> int("foo")) |> throwsError ""

        Convert.ToInt32(1y) |> equal x
        Convert.ToInt32(1uy) |> equal x
        Convert.ToInt32(1s) |> equal x
        Convert.ToInt32(1) |> equal x
        Convert.ToInt32(1L) |> equal x
        Convert.ToInt32(1u) |> equal x
        Convert.ToInt32(1us) |> equal x
        Convert.ToInt32(1ul) |> equal x
        Convert.ToInt32(1uL) |> equal x
        Convert.ToInt32(1.f) |> equal x
        Convert.ToInt32(1.) |> equal x
        Convert.ToInt32(1.m) |> equal x
        Convert.ToInt32(1.4) |> equal x
        Convert.ToInt32(1.5) |> equal (x+x)
        Convert.ToInt32(1.6) |> equal (x+x)
        Convert.ToInt32(2.5) |> equal (x+x)
        Convert.ToInt32(2.6) |> equal (x+x+x)
        Convert.ToInt32(3.5) |> equal (x+x+x+x)
        Convert.ToInt32("1") |> equal x
        Convert.ToInt32('a') |> equal 97
        (fun () -> Convert.ToInt32("1.4")) |> throwsError ""
        (fun () -> Convert.ToInt32("foo")) |> throwsError ""

    testCase "Special cases conversion to/from Int64 work" <| fun () ->
        let xn = -1L
        let xnu = 0xFFFFFFFFFFFFFFFFuL
        -1 |> uint64 |> equal xnu
        0xFFFFFFFFu |> int64 |> equal 0xFFFFFFFFL
        xn |> uint64 |> equal xnu
        xnu |> int64 |> equal -1L
        xn |> int32 |> equal -1
        xn |> uint32 |> equal 0xFFFFFFFFu
        xnu |> int32 |> equal -1
        xnu |> uint32 |> equal 0xFFFFFFFFu

    testCase "Special cases conversion to UInt64 work" <| fun () -> // See #1880
        uint64 "0x9fffffffffffffff" |> equal 11529215046068469759UL
        uint64 "0xafffffffffffffff" |> equal 12682136550675316735UL
        uint64 "0xAFFFFFFFFFFFFFFF" |> equal 12682136550675316735UL
        uint64 "0x9fffffff_ffffffff" |> equal 11529215046068469759UL
        uint64 "0x9fff_ffff_ffff_ffff" |> equal 11529215046068469759UL

    testCase "Special cases conversion to Int64 work" <| fun () ->
        int64 "0xFFFFFFFFFFFFFFFF" |> equal -1L
        int64 "0x8000000000000000" |> equal -9223372036854775808L
        int64 "0x7FFFFFFFFFFFFFFF" |> equal 9223372036854775807L
        int64 "-0xFF" |> equal -255L
        Int64.Parse("FFFFFFFFFFFFFFFF", System.Globalization.NumberStyles.HexNumber) |> equal -1L

    testCase "System.Convert.ToInt64 works" <| fun () ->
        let x = 1L
        int64(1y) |> equal x
        int64(1uy) |> equal x
        int64(1s) |> equal x
        int64(1) |> equal x
        int64(1L) |> equal x
        int64(1u) |> equal x
        int64(1us) |> equal x
        int64(1ul) |> equal x
        int64(1uL) |> equal x
        int64(1.f) |> equal x
        int64(1.) |> equal x
        int64(1.4) |> equal x
        int64(1.5) |> equal x
        int64(1.6) |> equal x
        int64(1.m) |> equal x
        int64("1") |> equal x
        (fun () -> int64("1.4")) |> throwsError ""
        (fun () -> int64("foo")) |> throwsError ""

        Convert.ToInt64(1y) |> equal x
        Convert.ToInt64(1uy) |> equal x
        Convert.ToInt64(1s) |> equal x
        Convert.ToInt64(1) |> equal x
        Convert.ToInt64(1L) |> equal x
        Convert.ToInt64(1u) |> equal x
        Convert.ToInt64(1us) |> equal x
        Convert.ToInt64(1ul) |> equal x
        Convert.ToInt64(1uL) |> equal x
        Convert.ToInt64(1.f) |> equal x
        Convert.ToInt64(1.) |> equal x
        Convert.ToInt64(1.m) |> equal x
        Convert.ToInt64(1.4) |> equal x
        Convert.ToInt64(1.5) |> equal (x+x)
        Convert.ToInt64(1.6) |> equal (x+x)
        Convert.ToInt64(2.5) |> equal (x+x)
        Convert.ToInt64(2.6) |> equal (x+x+x)
        Convert.ToInt64(3.5) |> equal (x+x+x+x)
        Convert.ToInt64("1") |> equal x
        Convert.ToInt64('a') |> equal 97L
        (fun () -> Convert.ToInt64("1.4")) |> throwsError ""
        (fun () -> Convert.ToInt64("foo")) |> throwsError ""

    testCase "System.Convert.ToByte works" <| fun () ->
        let x = 1uy
        byte(1y) |> equal x
        byte(1uy) |> equal x
        byte(257s) |> equal x
        byte(257) |> equal x
        byte(257L) |> equal x
        byte(257u) |> equal x
        byte(257us) |> equal x
        byte(257ul) |> equal x
        byte(257uL) |> equal x
        byte(1.f) |> equal x
        byte(1.) |> equal x
        byte(1.4) |> equal x
        byte(1.5) |> equal x
        byte(1.6) |> equal x
        byte(1.m) |> equal x
        byte("1") |> equal x
        (fun () -> byte("1.4")) |> throwsError ""
        (fun () -> byte("foo")) |> throwsError ""

        Convert.ToByte(1y) |> equal x
        Convert.ToByte(1uy) |> equal x
        Convert.ToByte(1s) |> equal x
        Convert.ToByte(1) |> equal x
        Convert.ToByte(1L) |> equal x
        Convert.ToByte(1u) |> equal x
        Convert.ToByte(1us) |> equal x
        Convert.ToByte(1ul) |> equal x
        Convert.ToByte(1uL) |> equal x
        Convert.ToByte(1.f) |> equal x
        Convert.ToByte(1.) |> equal x
        Convert.ToByte(1.m) |> equal x
        Convert.ToByte(1.4) |> equal x
        Convert.ToByte(1.5) |> equal (x+x)
        Convert.ToByte(1.6) |> equal (x+x)
        Convert.ToByte(2.5) |> equal (x+x)
        Convert.ToByte(2.6) |> equal (x+x+x)
        Convert.ToByte(3.5) |> equal (x+x+x+x)
        Convert.ToByte("1") |> equal x
        Convert.ToByte('a') |> equal 97uy
        (fun () -> Convert.ToByte("1.4")) |> throwsError ""
        (fun () -> Convert.ToByte("foo")) |> throwsError ""

    testCase "System.Convert.ToUInt16 works" <| fun () ->
        let x = 1us
        uint16(1y) |> equal x
        uint16(1uy) |> equal x
        uint16(1s) |> equal x
        uint16(65537) |> equal x
        uint16(65537L) |> equal x
        uint16(65537u) |> equal x
        uint16(1us) |> equal x
        uint16(65537ul) |> equal x
        uint16(65537uL) |> equal x
        uint16(1.f) |> equal x
        uint16(1.) |> equal x
        uint16(1.4) |> equal x
        uint16(1.5) |> equal x
        uint16(1.6) |> equal x
        uint16(1.m) |> equal x
        uint16("1") |> equal x
        (fun () -> uint16("1.4")) |> throwsError ""
        (fun () -> uint16("foo")) |> throwsError ""

        Convert.ToUInt16(1y) |> equal x
        Convert.ToUInt16(1uy) |> equal x
        Convert.ToUInt16(1s) |> equal x
        Convert.ToUInt16(1) |> equal x
        Convert.ToUInt16(1L) |> equal x
        Convert.ToUInt16(1u) |> equal x
        Convert.ToUInt16(1us) |> equal x
        Convert.ToUInt16(1ul) |> equal x
        Convert.ToUInt16(1uL) |> equal x
        Convert.ToUInt16(1.f) |> equal x
        Convert.ToUInt16(1.) |> equal x
        Convert.ToUInt16(1.m) |> equal x
        Convert.ToUInt16(1.4) |> equal x
        Convert.ToUInt16(1.5) |> equal (x+x)
        Convert.ToUInt16(1.6) |> equal (x+x)
        Convert.ToUInt16(2.5) |> equal (x+x)
        Convert.ToUInt16(2.6) |> equal (x+x+x)
        Convert.ToUInt16(3.5) |> equal (x+x+x+x)
        Convert.ToUInt16("1") |> equal x
        Convert.ToUInt16('a') |> equal 97us
        (fun () -> Convert.ToUInt16("1.4")) |> throwsError ""
        (fun () -> Convert.ToUInt16("foo")) |> throwsError ""

    testCase "System.Convert.ToUInt32 works" <| fun () ->
        let x = 1u
        uint32(1y) |> equal x
        uint32(1uy) |> equal x
        uint32(1s) |> equal x
        uint32(1) |> equal x
        uint32(1L) |> equal x
        uint32(1u) |> equal x
        uint32(1us) |> equal x
        uint32(1ul) |> equal x
        uint32(1uL) |> equal x
        uint32(1.f) |> equal x
        uint32(1.) |> equal x
        uint32(1.4) |> equal x
        uint32(1.5) |> equal x
        uint32(1.6) |> equal x
        uint32(1.m) |> equal x
        uint32("1") |> equal x
        (fun () -> uint32("1.4")) |> throwsError ""
        (fun () -> uint32("foo")) |> throwsError ""

        Convert.ToUInt32(1y) |> equal x
        Convert.ToUInt32(1uy) |> equal x
        Convert.ToUInt32(1s) |> equal x
        Convert.ToUInt32(1) |> equal x
        Convert.ToUInt32(1L) |> equal x
        Convert.ToUInt32(1u) |> equal x
        Convert.ToUInt32(1us) |> equal x
        Convert.ToUInt32(1ul) |> equal x
        Convert.ToUInt32(1uL) |> equal x
        Convert.ToUInt32(1.f) |> equal x
        Convert.ToUInt32(1.) |> equal x
        Convert.ToUInt32(1.m) |> equal x
        Convert.ToUInt32(1.4) |> equal x
        Convert.ToUInt32(1.5) |> equal (x+x)
        Convert.ToUInt32(1.6) |> equal (x+x)
        Convert.ToUInt32(2.5) |> equal (x+x)
        Convert.ToUInt32(2.6) |> equal (x+x+x)
        Convert.ToUInt32(3.5) |> equal (x+x+x+x)
        Convert.ToUInt32("1") |> equal x
        Convert.ToUInt32('a') |> equal 97u
        (fun () -> Convert.ToUInt32("1.4")) |> throwsError ""
        (fun () -> Convert.ToUInt32("foo")) |> throwsError ""

    testCase "System.Convert.ToUInt64 works" <| fun () ->
        let x = 1uL
        uint64(1y) |> equal x
        uint64(1uy) |> equal x
        uint64(1s) |> equal x
        uint64(1) |> equal x
        uint64(1L) |> equal x
        uint64(1u) |> equal x
        uint64(1us) |> equal x
        uint64(1ul) |> equal x
        uint64(1uL) |> equal x
        uint64(1.f) |> equal x
        uint64(1.) |> equal x
        uint64(1.4) |> equal x
        uint64(1.5) |> equal x
        uint64(1.6) |> equal x
        uint64(1.m) |> equal x
        uint64("1") |> equal x
        (fun () -> uint64("1.4")) |> throwsError ""
        (fun () -> uint64("foo")) |> throwsError ""

        Convert.ToUInt64(1y) |> equal x
        Convert.ToUInt64(1uy) |> equal x
        Convert.ToUInt64(1s) |> equal x
        Convert.ToUInt64(1) |> equal x
        Convert.ToUInt64(1L) |> equal x
        Convert.ToUInt64(1u) |> equal x
        Convert.ToUInt64(1us) |> equal x
        Convert.ToUInt64(1ul) |> equal x
        Convert.ToUInt64(1uL) |> equal x
        Convert.ToUInt64(1.f) |> equal x
        Convert.ToUInt64(1.) |> equal x
        Convert.ToUInt64(1.m) |> equal x
        Convert.ToUInt64(1.4) |> equal x
        Convert.ToUInt64(1.5) |> equal (x+x)
        Convert.ToUInt64(1.6) |> equal (x+x)
        Convert.ToUInt64(2.5) |> equal (x+x)
        Convert.ToUInt64(2.6) |> equal (x+x+x)
        Convert.ToUInt64(3.5) |> equal (x+x+x+x)
        Convert.ToUInt64("1") |> equal x
        Convert.ToUInt64('a') |> equal 97UL
        (fun () -> Convert.ToUInt64("1.4")) |> throwsError ""
        (fun () -> Convert.ToUInt64("foo")) |> throwsError ""

    testCase "Convert between (un)signed long" <| fun () -> // See #1485
        int64 System.UInt64.MaxValue |> equal -1L
        uint64 -1L |> equal System.UInt64.MaxValue

    testCase "Conversions between integers and Int64 or UInt64 wrap" <| fun () ->
        let mutable i32 = -1
        let mutable u32 = UInt32.MaxValue
        let mutable i8 = -128y
        let mutable u16 = 65535us
        let mutable i64 = -1L
        let mutable u64 = UInt64.MaxValue
        let mutable c = 'A'
        int64 i32 |> equal -1L
        uint64 i32 |> equal UInt64.MaxValue
        int64 u32 |> equal 4294967295L
        uint64 u32 |> equal 4294967295UL
        int64 i8 |> equal -128L
        uint64 i8 |> equal 18446744073709551488UL
        int64 u16 |> equal 65535L
        uint64 u16 |> equal 65535UL
        uint64 i64 |> equal UInt64.MaxValue
        int64 u64 |> equal -1L
        int64 c |> equal 65L
        uint64 c |> equal 65UL
        int32 u64 |> equal -1
        uint32 i64 |> equal UInt32.MaxValue
        int16 (int64 u32) |> equal -1s
        byte i64 |> equal 255uy
        sbyte (u64 - 127UL) |> equal -128y

    testCase "int64 can parse signed longs" <| fun () -> // See #1586
        let a = int64 "5"
        let b = int64 "-5"
        let c = int64 "+5"
        equal 5L a
        equal -5L b
        a = b |> equal false
        a = c |> equal true

    testCase "System.Convert.ToSingle works" <| fun () ->
        let x = 1.f
        float32(1y) |> equal x
        float32(1uy) |> equal x
        float32(1s) |> equal x
        float32(1) |> equal x
        float32(1L) |> equal x
        float32(1u) |> equal x
        float32(1us) |> equal x
        float32(1ul) |> equal x
        float32(1uL) |> equal x
        float32(1.f) |> equal x
        float32(1.) |> equal x
        float32(1.m) |> equal x
        float32("1.") |> equal x
        (fun () -> float32("foo")) |> throwsError ""

        Convert.ToSingle(1y) |> equal x
        Convert.ToSingle(1uy) |> equal x
        Convert.ToSingle(1s) |> equal x
        Convert.ToSingle(1) |> equal x
        Convert.ToSingle(1L) |> equal x
        Convert.ToSingle(1u) |> equal x
        Convert.ToSingle(1us) |> equal x
        Convert.ToSingle(1ul) |> equal x
        Convert.ToSingle(1uL) |> equal x
        Convert.ToSingle(1.f) |> equal x
        Convert.ToSingle(1.) |> equal x
        Convert.ToSingle(1.m) |> equal x
        parse Convert.ToSingle "1." |> equal x
        (fun () -> Convert.ToSingle("foo")) |> throwsError ""

    testCase "System.Convert.ToDouble works" <| fun () ->
        let x = 1.
        float(1y) |> equal x
        float(1uy) |> equal x
        float(1s) |> equal x
        float(1) |> equal x
        float(1L) |> equal x
        float(1u) |> equal x
        float(1us) |> equal x
        float(1ul) |> equal x
        float(1uL) |> equal x
        float(1.f) |> equal x
        float(1.) |> equal x
        float(1.m) |> equal x
        float("1.") |> equal x
        (fun () -> float("foo")) |> throwsError ""

        Convert.ToDouble(1y) |> equal x
        Convert.ToDouble(1uy) |> equal x
        Convert.ToDouble(1s) |> equal x
        Convert.ToDouble(1) |> equal x
        Convert.ToDouble(1L) |> equal x
        Convert.ToDouble(1u) |> equal x
        Convert.ToDouble(1us) |> equal x
        Convert.ToDouble(1ul) |> equal x
        Convert.ToDouble(1uL) |> equal x
        Convert.ToDouble(1.f) |> equal x
        Convert.ToDouble(1.) |> equal x
        Convert.ToDouble(1.m) |> equal x
        parse Convert.ToDouble "1." |> equal x
        (fun () -> Convert.ToDouble("foo")) |> throwsError ""

    testCase "System.Convert.ToDecimal works" <| fun () ->
        let x = 1.m
        decimal(1y) |> equal x
        decimal(1uy) |> equal x
        decimal(1s) |> equal x
        decimal(1) |> equal x
        decimal(1L) |> equal x
        decimal(1u) |> equal x
        decimal(1us) |> equal x
        decimal(1ul) |> equal x
        decimal(1.f) |> equal x
        decimal(1.) |> equal x
        decimal(1.m) |> equal x
        decimal("1.") |> equal x
        (fun () -> decimal("foo")) |> throwsError ""

        Convert.ToDecimal(1y) |> equal x
        Convert.ToDecimal(1uy) |> equal x
        Convert.ToDecimal(1s) |> equal x
        Convert.ToDecimal(1) |> equal x
        Convert.ToDecimal(1L) |> equal x
        Convert.ToDecimal(1u) |> equal x
        Convert.ToDecimal(1us) |> equal x
        Convert.ToDecimal(1ul) |> equal x
        Convert.ToDecimal(1uL) |> equal x
        Convert.ToDecimal(1.f) |> equal x
        Convert.ToDecimal(1.) |> equal x
        Convert.ToDecimal(1.m) |> equal x
        parse Convert.ToDecimal "1." |> equal x
        (fun () -> Convert.ToDecimal("foo")) |> throwsError ""

    // String to number convertions (with base)

    testCase "System.Convert.ToSByte with base works" <| fun () ->
        let x = "101"
        Convert.ToSByte(x) |> equal 101y
        Convert.ToSByte(x, 2) |> equal 5y
        Convert.ToSByte(x, 8) |> equal 65y
        Convert.ToSByte(x, 10) |> equal 101y
        #if FABLE_COMPILER
        (fun () -> Convert.ToSByte("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToSByte("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    testCase "System.Convert.ToInt16 with base works" <| fun () ->
        let x = "101"
        Convert.ToInt16(x) |> equal 101s
        Convert.ToInt16(x, 2) |> equal 5s
        Convert.ToInt16(x, 8) |> equal 65s
        Convert.ToInt16(x, 10) |> equal 101s
        Convert.ToInt16(x, 16) |> equal 257s
        #if FABLE_COMPILER
        (fun () -> Convert.ToInt16("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToInt16("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    testCase "System.Convert.ToInt32 with base works" <| fun () ->
        let x = "101"
        Convert.ToInt32(x) |> equal 101
        Convert.ToInt32(x, 2) |> equal 5
        Convert.ToInt32(x, 8) |> equal 65
        Convert.ToInt32(x, 10) |> equal 101
        Convert.ToInt32(x, 16) |> equal 257
        #if FABLE_COMPILER
        (fun () -> Convert.ToInt32("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToInt32("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    testCase "System.Convert.ToInt64 with base works" <| fun () ->
        let x = "101"
        Convert.ToInt64(x) |> equal 101L
        Convert.ToInt64(x, 2) |> equal 5L
        Convert.ToInt64(x, 8) |> equal 65L
        Convert.ToInt64(x, 10) |> equal 101L
        Convert.ToInt64(x, 16) |> equal 257L
        #if FABLE_COMPILER
        (fun () -> Convert.ToInt64("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToInt64("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    testCase "System.Convert.ToByte with base works" <| fun () ->
        let x = "101"
        Convert.ToByte(x) |> equal 101uy
        Convert.ToByte(x, 2) |> equal 5uy
        Convert.ToByte(x, 8) |> equal 65uy
        Convert.ToByte(x, 10) |> equal 101uy
        #if FABLE_COMPILER
        (fun () -> Convert.ToByte("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToByte("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    testCase "System.Convert.ToUInt16 with base works" <| fun () ->
        let x = "101"
        Convert.ToUInt16(x) |> equal 101us
        Convert.ToUInt16(x, 2) |> equal 5us
        Convert.ToUInt16(x, 8) |> equal 65us
        Convert.ToUInt16(x, 10) |> equal 101us
        Convert.ToUInt16(x, 16) |> equal 257us
        #if FABLE_COMPILER
        (fun () -> Convert.ToUInt16("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToUInt16("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    testCase "System.Convert.ToUInt32 with base works" <| fun () ->
        let x = "101"
        Convert.ToUInt32(x) |> equal 101u
        Convert.ToUInt32(x, 2) |> equal 5u
        Convert.ToUInt32(x, 8) |> equal 65u
        Convert.ToUInt32(x, 10) |> equal 101u
        Convert.ToUInt32(x, 16) |> equal 257u
        #if FABLE_COMPILER
        (fun () -> Convert.ToUInt32("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToUInt32("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    testCase "System.Convert.ToUInt64 with base works" <| fun () ->
        let x = "101"
        Convert.ToUInt64(x) |> equal 101uL
        Convert.ToUInt64(x, 2) |> equal 5uL
        Convert.ToUInt64(x, 8) |> equal 65uL
        Convert.ToUInt64(x, 10) |> equal 101uL
        Convert.ToUInt64(x, 16) |> equal 257uL
        #if FABLE_COMPILER
        (fun () -> Convert.ToUInt64("255", 2)) |> throwsError ""
        #else
        (fun () -> Convert.ToUInt64("255", 2)) |> throwsError "Could not find any recognizable digits."
        #endif

    // Number to string convertions (with base)

    testCase "System.Convert.ToString with base works" <| fun () ->
        Convert.ToString(Byte.MaxValue,2) |> equal "11111111"
        Convert.ToString(Int16.MaxValue,2) |> equal "111111111111111"
        Convert.ToString(Int32.MaxValue,2) |> equal "1111111111111111111111111111111"
        Convert.ToString(Int64.MaxValue,2) |> equal "111111111111111111111111111111111111111111111111111111111111111"

    testCase "System.Convert.ToString SByte works" <| fun () ->
        let x = "101"
        Convert.ToString(101y) |> equal x

    testCase "System.Convert.ToString Int16 works" <| fun () ->
        let x = "101"
        Convert.ToString(101s) |> equal x
        Convert.ToString(5s, 2) |> equal x
        Convert.ToString(65s, 8) |> equal x
        Convert.ToString(101s, 10) |> equal x
        Convert.ToString(257s, 16) |> equal x
        Convert.ToString(-5s, 16) |> equal "fffb"

    testCase "System.Convert.ToString Int32 works" <| fun () ->
        let x = "101"
        Convert.ToString(101) |> equal x
        Convert.ToString(5, 2) |> equal x
        Convert.ToString(65, 8) |> equal x
        Convert.ToString(101, 10) |> equal x
        Convert.ToString(257, 16) |> equal x
        Convert.ToString(-5, 16) |> equal "fffffffb"

    testCase "System.Convert.ToString Int64 works" <| fun () ->
        let x = "101"
        Convert.ToString(101L) |> equal x
        Convert.ToString(5L, 2) |> equal x
        Convert.ToString(65L, 8) |> equal x
        Convert.ToString(101L, 10) |> equal x
        Convert.ToString(257L, 16) |> equal x
        // TODO long.js lib always use negative sign to convert negative longs to strings
        // Convert.ToString(-5L, 16) |> equal "fffffffffffffffb"

    testCase "System.Convert.ToString Byte works" <| fun () ->
        let x = "101"
        Convert.ToString(101uy) |> equal x
        Convert.ToString(5uy, 2) |> equal x
        Convert.ToString(65uy, 8) |> equal x
        Convert.ToString(101uy, 10) |> equal x

    testCase "System.Convert.ToString UInt16 works" <| fun () ->
        let x = "101"
        Convert.ToString(101us) |> equal x

    testCase "System.Convert.ToString UInt32 works" <| fun () ->
        let x = "101"
        Convert.ToString(101u) |> equal x

    testCase "System.Convert.ToString UInt64 works" <| fun () ->
        let x = "101"
        Convert.ToString(101uL) |> equal x

    testCase "System.Convert.ToString Single works" <| fun () ->
        let x = "101"
        Convert.ToString(101.f) |> equal x

    testCase "System.Convert.ToString Double works" <| fun () ->
        let x = "101"
        Convert.ToString(101.) |> equal x

    testCase "System.Convert.ToString Decimal works" <| fun () ->
        let x = "101"
        Convert.ToString(101.m) |> equal x

    testCase "Convert.ToHexString works" <| fun () ->
        let bytes = [| 250uy; 251uy; 252uy; 253uy; 254uy |]
        Convert.ToHexString(bytes)
        |> equal "FAFBFCFDFE"
        Convert.ToHexString([| 0uy; 1uy; 15uy; 16uy |]) |> equal "00010F10"
        Convert.ToHexString([||]) |> equal ""
        Convert.ToHexString(bytes, 1, 3) |> equal "FBFCFD"
        Convert.ToHexString(bytes, 5, 0) |> equal ""

    testCase "Convert.ToHexStringLower works" <| fun () ->
        let bytes = [| 250uy; 251uy; 252uy; 253uy; 254uy |]
        Convert.ToHexStringLower(bytes)
        |> equal "fafbfcfdfe"
        Convert.ToHexStringLower([| 0uy; 1uy; 15uy; 16uy |]) |> equal "00010f10"
        Convert.ToHexStringLower([||]) |> equal ""
        Convert.ToHexStringLower(bytes, 1, 3) |> equal "fbfcfd"

    testCase "Convert.ToHexString checks its arguments" <| fun () ->
        let bytes = [| 250uy; 251uy; 252uy; 253uy; 254uy |]
        raisedExceptionType (fun () -> Convert.ToHexString(null: byte[])) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Convert.ToHexString((null: byte[]), 0, 0)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Convert.ToHexString(bytes, -1, 1)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Convert.ToHexString(bytes, 1, -1)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Convert.ToHexString(bytes, 3, 3)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Convert.ToHexString(bytes, 6, 0)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Convert.ToHexStringLower(null: byte[])) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Convert.ToHexStringLower(bytes, -1, 1)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Convert.ToHexStringLower(bytes, 3, 3)) |> equal "ArgumentOutOfRangeException"

    testCase "Convert.FromHexString works" <| fun () ->
        Convert.FromHexString("fafBFCFDFE")
        |> equal [| 250uy; 251uy; 252uy; 253uy; 254uy |]
        Convert.FromHexString("0123456789abcdefABCDEF")
        |> equal [| 1uy; 35uy; 69uy; 103uy; 137uy; 171uy; 205uy; 239uy; 171uy; 205uy; 239uy |]
        Convert.FromHexString("") |> equal [||]

    testCase "Convert.FromHexString checks its input" <| fun () ->
        raisedExceptionType (fun () -> Convert.FromHexString(null: string)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Convert.FromHexString("abc")) |> equal "FormatException"
        raisedExceptionType (fun () -> Convert.FromHexString("zz")) |> equal "FormatException"
        raisedExceptionType (fun () -> Convert.FromHexString("0x10")) |> equal "FormatException"
        raisedExceptionType (fun () -> Convert.FromHexString("00 1")) |> equal "FormatException"
        raisedExceptionType (fun () -> Convert.FromHexString("+1")) |> equal "FormatException"

    testCase "Convert.ToBase64String works" <| fun () ->
        let bytes = [| 2uy; 4uy; 6uy; 8uy; 10uy; 12uy; 14uy; 16uy; 18uy; 20uy |]
        Convert.ToBase64String(bytes)
        |> equal "AgQGCAoMDhASFA=="

    testCase "Convert.FromBase64String works" <| fun () ->
        Convert.FromBase64String("AgQGCAoMDhASFA==")
        |> equal [| 2uy; 4uy; 6uy; 8uy; 10uy; 12uy; 14uy; 16uy; 18uy; 20uy |]

    testCase "FSharp.Core type converters can combined via the >> operator" <| fun () ->
        "1" |> (sbyte >> Ok) |> equal (Ok 1y)
        "1" |> (int16 >> Ok) |> equal (Ok 1s)
        "1" |> (int >> Ok) |> equal (Ok 1)
        "1" |> (int64 >> Ok) |> equal (Ok 1L)
        "1" |> (byte >> Ok) |> equal (Ok 1uy)
        "1" |> (uint16 >> Ok) |> equal (Ok 1us)
        "1" |> (uint32 >> Ok) |> equal (Ok 1u)
        "1" |> (uint64 >> Ok) |> equal (Ok 1uL)
        "1" |> (float32 >> Ok) |> equal (Ok 1.f)
        "1" |> (float >> Ok) |> equal (Ok 1.)
        "1" |> (double >> Ok) |> equal (Ok 1.)
        "1" |> (decimal >> Ok) |> equal (Ok 1.m)

    //-------------------------------------
    // System.BitConverter
    //-------------------------------------

    testCase "BitConverter.IsLittleEndian works" <| fun () ->
        BitConverter.IsLittleEndian |> equal true

    testCase "BitConverter.GetBytes Boolean works" <| fun () ->
        let value = true
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 1uy |]

    testCase "BitConverter.GetBytes Char works" <| fun () ->
        let value = 'A'
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 65uy; 0uy |]

    testCase "BitConverter.GetBytes Int16 works" <| fun () ->
        let value = 0x0102s
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 2uy; 1uy |]

    testCase "BitConverter.GetBytes Int32 works" <| fun () ->
        let value = 0x01020304
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 4uy; 3uy; 2uy; 1uy |]

    testCase "BitConverter.GetBytes Int64 works" <| fun () ->
        let value = 0x0102030405060708L
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 8uy; 7uy; 6uy; 5uy; 4uy; 3uy; 2uy; 1uy |]

    testCase "BitConverter.GetBytes UInt16 works" <| fun () ->
        let value = 0xFF02us
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 2uy; 255uy |]

    testCase "BitConverter.GetBytes UInt32 works" <| fun () ->
        let value = 0xFF020304u
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 4uy; 3uy; 2uy; 255uy |]

    testCase "BitConverter.GetBytes UInt64 works" <| fun () ->
        let value = 0xFF02030405060708UL
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 8uy; 7uy; 6uy; 5uy; 4uy; 3uy; 2uy; 255uy |]

    testCase "BitConverter.GetBytes Single works" <| fun () ->
        let value = 1.0f
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 0uy; 0uy; 128uy; 63uy |]

    testCase "BitConverter.GetBytes Double works" <| fun () ->
        let value = 1.0
        let bytes = BitConverter.GetBytes(value)
        bytes |> equal [| 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 240uy; 63uy |]

    testCase "BitConverter.Int64BitsToDouble works" <| fun () ->
        let f = BitConverter.Int64BitsToDouble(1L)
        f |> equal 4.9406564584124654E-324

    testCase "BitConverter.DoubleToInt64Bits works" <| fun () ->
        let i = BitConverter.DoubleToInt64Bits(1.0)
        i |> equal 4607182418800017408L

    testCase "BitConverter.ToBoolean works" <| fun () ->
        let value = true
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToBoolean(bytes, 0) |> equal value

    testCase "BitConverter.ToChar works" <| fun () ->
        let value = 'A'
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToChar(bytes, 0) |> equal value

    testCase "BitConverter.ToInt16 works" <| fun () ->
        let value = 0x0102s
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToInt16(bytes, 0) |> equal value

    testCase "BitConverter.ToInt32 works" <| fun () ->
        let value = 0x01020304
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToInt32(bytes, 0) |> equal value

    testCase "BitConverter.ToInt64 works" <| fun () ->
        let value = 0x0102030405060708L
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToInt64(bytes, 0) |> equal value

    testCase "BitConverter.ToUInt16 works" <| fun () ->
        let value = 0xFF02us
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToUInt16(bytes, 0) |> equal value

    testCase "BitConverter.ToUInt32 works" <| fun () ->
        let value = 0xFF020304u
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToUInt32(bytes, 0) |> equal value

    testCase "BitConverter.ToUInt64 works" <| fun () ->
        let value = 0xFF02030405060708UL
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToUInt64(bytes, 0) |> equal value

    testCase "BitConverter.ToSingle works" <| fun () ->
        let value = 1.0f
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToSingle(bytes, 0) |> equal value

    testCase "BitConverter.ToDouble works" <| fun () ->
        let value = 1.0
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToDouble(bytes, 0) |> equal value

    testCase "BitConverter.ToString works" <| fun () ->
        let value = 0x01020304
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToString(bytes) |> equal "04-03-02-01"

    testCase "BitConverter.ToString 2 works" <| fun () ->
        let value = 0x01020304
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToString(bytes, 1) |> equal "03-02-01"

    testCase "BitConverter.ToString 3 works" <| fun () ->
        let value = 0x01020304
        let bytes = BitConverter.GetBytes(value)
        BitConverter.ToString(bytes, 1, 2) |> equal "03-02"

    //-------------------------------------
    testCase "BitConverter.ToBoolean with any nonzero byte works" <| fun () ->
        BitConverter.ToBoolean([|0uy|], 0) |> equal false
        BitConverter.ToBoolean([|1uy|], 0) |> equal true
        BitConverter.ToBoolean([|2uy|], 0) |> equal true
        BitConverter.ToBoolean([|255uy|], 0) |> equal true

    testCase "BitConverter.ToString uppercase works" <| fun () ->
        BitConverter.ToString([|0uy; 1uy; 0xABuy; 0xFFuy|]) |> equal "00-01-AB-FF"

    // System.Decimal
    //-------------------------------------

    testCase "Decimal.ToChar works" <| fun () ->
        let value = 'A'
        char (decimal (int32 value)) |> equal value

    testCase "Decimal.ToSByte works" <| fun () ->
        let value = 0x02y
        sbyte (decimal (int32 value)) |> equal value

    testCase "Decimal.ToInt16 works" <| fun () ->
        let value = 0x0102s
        int16 (decimal (int32 value)) |> equal value

    testCase "Decimal.ToInt32 works" <| fun () ->
        let value = 0x01020304
        int32 (decimal value) |> equal value

    testCase "Decimal.ToInt64 works" <| fun () ->
        let value = 0x0102030405060708L
        int64 (decimal value) |> equal value

    testCase "Decimal.ToByte works" <| fun () ->
        let value = 0x02uy
        byte (decimal (uint32 value)) |> equal value

    testCase "Decimal.ToUInt16 works" <| fun () ->
        let value = 0xFF02us
        uint16 (decimal (uint32 value)) |> equal value

    testCase "Decimal.ToUInt32 works" <| fun () ->
        let value = 0xFF020304u
        uint32 (decimal value) |> equal value

    testCase "Decimal.ToUInt64 works" <| fun () ->
        let value = 0xFF02030405060708UL
        uint64 (decimal value) |> equal value

    testCase "Decimal.ToSingle works" <| fun () ->
        let value = 1.0f
        single (decimal value) |> equal value

    testCase "Decimal.ToDouble works" <| fun () ->
        let value = -1.0
        double (decimal value) |> equal value

    testCase "Decimal to integer conversions are min-checked" <| fun () ->
        let x = Decimal.MinValue
        throwsAnyError (fun () -> char x)
        throwsAnyError (fun () -> int8 x)
        throwsAnyError (fun () -> uint8 x)
        throwsAnyError (fun () -> int16 x)
        throwsAnyError (fun () -> uint16 x)
        throwsAnyError (fun () -> int32 x)
        throwsAnyError (fun () -> uint32 x)
        throwsAnyError (fun () -> int64 x)
        throwsAnyError (fun () -> uint64 x)
        // throwsAnyError (fun () -> nativeint x)
        // throwsAnyError (fun () -> unativeint x)

    testCase "Decimal to integer conversions are max-checked" <| fun () ->
        let x = Decimal.MaxValue
        throwsAnyError (fun () -> char x)
        throwsAnyError (fun () -> int8 x)
        throwsAnyError (fun () -> uint8 x)
        throwsAnyError (fun () -> int16 x)
        throwsAnyError (fun () -> uint16 x)
        throwsAnyError (fun () -> int32 x)
        throwsAnyError (fun () -> uint32 x)
        throwsAnyError (fun () -> int64 x)
        throwsAnyError (fun () -> uint64 x)
        // throwsAnyError (fun () -> nativeint x)
        // throwsAnyError (fun () -> unativeint x)

    //-------------------------------------
    // System.Numerics.BigInteger
    //-------------------------------------

    testCase "BigInt from uint32 works" <| fun () ->
        bigint System.UInt32.MaxValue |> equal 4294967295I

    testCase "BigInt.ToChar works" <| fun () ->
        let value = 'A'
        char (bigint (int32 value)) |> equal value

    testCase "BigInt.ToSByte works" <| fun () ->
        let value = 0x02y
        sbyte (bigint (int32 value)) |> equal value

    testCase "BigInt.ToInt16 works" <| fun () ->
        let value = 0x0102s
        int16 (bigint (int32 value)) |> equal value

    testCase "BigInt.ToInt32 works" <| fun () ->
        let value = 0x01020304
        int32 (bigint value) |> equal value

    testCase "BigInt.ToInt64 works" <| fun () ->
        let value = 0x0102030405060708L
        int64 (bigint value) |> equal value

    testCase "BigInt.ToByte works" <| fun () ->
        let value = 0x02uy
        byte (bigint (uint32 value)) |> equal value

    testCase "BigInt.ToUInt16 works" <| fun () ->
        let value = 0xFF02us
        uint16 (bigint (uint32 value)) |> equal value

    testCase "BigInt.ToUInt32 works" <| fun () ->
        let value = 0xFF020304u
        uint32 (bigint value) |> equal value

    testCase "BigInt.ToUInt64 works" <| fun () ->
        let value = 0xFF02030405060708UL
        uint64 (bigint value) |> equal value

    testCase "BigInt.ToSingle works" <| fun () ->
        let value = 1.0f
        single (bigint value) |> equal value

    testCase "BigInt.ToDouble works" <| fun () ->
        let value = -1.0
        double (bigint value) |> equal value

    testCase "BigInt.ToDecimal works" <| fun () ->
        let value = 1.0m
        decimal (bigint value) |> equal value

    testCase "BigInt.ToDecimal with Decimal.MinValue works" <| fun () ->
        let value = Decimal.MinValue
        decimal (bigint value) |> equal value

    testCase "BigInt.ToDecimal with Decimal.MaxValue works" <| fun () ->
        let value = Decimal.MaxValue
        decimal (bigint value) |> equal value

    testCase "BigInt.ToString works" <| fun () ->
        let value = 1234567890
        string (bigint value) |> equal "1234567890"

    testCase "BigInt to integer conversions are min-checked" <| fun () ->
        let x = -79228162514264337593543950335000I
        throwsAnyError (fun () -> char x)
        throwsAnyError (fun () -> int8 x)
        throwsAnyError (fun () -> uint8 x)
        throwsAnyError (fun () -> int16 x)
        throwsAnyError (fun () -> uint16 x)
        throwsAnyError (fun () -> int32 x)
        throwsAnyError (fun () -> uint32 x)
        throwsAnyError (fun () -> int64 x)
        throwsAnyError (fun () -> uint64 x)
        // throwsAnyError (fun () -> nativeint x)
        // throwsAnyError (fun () -> unativeint x)

    testCase "BigInt to integer conversions are max-checked" <| fun () ->
        let x = 79228162514264337593543950335000I
        throwsAnyError (fun () -> char x)
        throwsAnyError (fun () -> int8 x)
        throwsAnyError (fun () -> uint8 x)
        throwsAnyError (fun () -> int16 x)
        throwsAnyError (fun () -> uint16 x)
        throwsAnyError (fun () -> int32 x)
        throwsAnyError (fun () -> uint32 x)
        throwsAnyError (fun () -> int64 x)
        throwsAnyError (fun () -> uint64 x)
        // throwsAnyError (fun () -> nativeint x)
        // throwsAnyError (fun () -> unativeint x)

    //-------------------------------------
    // System.Guid
    //-------------------------------------

    // id is prefixed for guid creation as we check at compile time (if able) to create a string const
    testCase "Guid.Parse works" <| fun () ->
        let guids = [
            Guid.Parse("96258006-c4ba-4a7f-80c4-de7f2b2898c5")
            Guid.Parse(id "96258006-c4ba-4a7f-80c4-de7f2b2898c5")
            Guid.Parse("96258006c4ba4a7f80c4de7f2b2898c5")
            Guid.Parse(id "96258006c4ba4a7f80c4de7f2b2898c5")
            Guid.Parse("{96258006-c4ba-4a7f-80c4-de7f2b2898c5}")
            Guid.Parse(id "{96258006-c4ba-4a7f-80c4-de7f2b2898c5}")
            Guid.Parse("(96258006-c4ba-4a7f-80c4-de7f2b2898c5)")
            Guid.Parse(id "(96258006-c4ba-4a7f-80c4-de7f2b2898c5)")
            Guid.Parse("{0x96258006,0xc4ba,0x4a7f,{0x80,0xc4,0xde,0x7f,0x2b,0x28,0x98,0xc5}}")
            Guid.Parse(id "{0x96258006,0xc4ba,0x4a7f,{0x80,0xc4,0xde,0x7f,0x2b,0x28,0x98,0xc5}}")
            Guid("96258006-c4ba-4a7f-80c4-de7f2b2898c5")
            Guid(id "96258006-c4ba-4a7f-80c4-de7f2b2898c5")
            Guid("96258006c4ba4a7f80c4de7f2b2898c5")
            Guid(id "96258006c4ba4a7f80c4de7f2b2898c5")
            Guid("{96258006-c4ba-4a7f-80c4-de7f2b2898c5}")
            Guid(id "{96258006-c4ba-4a7f-80c4-de7f2b2898c5}")
            Guid("(96258006-c4ba-4a7f-80c4-de7f2b2898c5)")
            Guid(id "(96258006-c4ba-4a7f-80c4-de7f2b2898c5)")
            Guid("{0x96258006,0xc4ba,0x4a7f,{0x80,0xc4,0xde,0x7f,0x2b,0x28,0x98,0xc5}}")
            Guid(id "{0x96258006,0xc4ba,0x4a7f,{0x80,0xc4,0xde,0x7f,0x2b,0x28,0x98,0xc5}}")
        ]

        guids
        |> List.iter (fun g -> g.ToString() |> equal "96258006-c4ba-4a7f-80c4-de7f2b2898c5")

    // testCase "Guid.Parse fails if string is not well formed" <| fun () ->
    //     let success =
    //         try
    //             let g1 = Guid.Parse(id "foo")
    //             true
    //         with _ -> false
    //     equal false success

    testCase "Guid.TryParse works" <| fun () ->
        let successGuids = [
            Guid.TryParse("96258006-c4ba-4a7f-80c4-de7f2b2898c5")
            Guid.TryParse(id "96258006-c4ba-4a7f-80c4-de7f2b2898c5")
            Guid.TryParse("96258006c4ba4a7f80c4de7f2b2898c5")
            Guid.TryParse(id "96258006c4ba4a7f80c4de7f2b2898c5")
            Guid.TryParse("{96258006-c4ba-4a7f-80c4-de7f2b2898c5}")
            Guid.TryParse(id "{96258006-c4ba-4a7f-80c4-de7f2b2898c5}")
            Guid.TryParse("(96258006-c4ba-4a7f-80c4-de7f2b2898c5)")
            Guid.TryParse(id "(96258006-c4ba-4a7f-80c4-de7f2b2898c5)")
            Guid.TryParse("{0x96258006,0xc4ba,0x4a7f,{0x80,0xc4,0xde,0x7f,0x2b,0x28,0x98,0xc5}}")
            Guid.TryParse(id "{0x96258006,0xc4ba,0x4a7f,{0x80,0xc4,0xde,0x7f,0x2b,0x28,0x98,0xc5}}")
        ]

        let failGuids = [
            Guid.TryParse("96258006-c4ba-4a7f-80c4")
            Guid.TryParse(id "96258006-c4ba-4a7f-80c4")
            Guid.TryParse("96258007f80c4de7f2b2898c5")
            Guid.TryParse(id "96258007f80c4de7f2b2898c5")
            Guid.TryParse("{96258006-c4ba-4a7f-80c4}")
            Guid.TryParse(id "{96258006-c4ba-4a7f-80c4}")
            Guid.TryParse("(96258006-c4ba-80c4-de7f2b2898c5)")
            Guid.TryParse(id "(96258006-c4ba-80c4-de7f2b2898c5)")
            Guid.TryParse("{0x96258006,0xc4ba,{0x80,0xc4,0xde,0x7f,0x28,0x98,0xc5}}")
            Guid.TryParse(id "{0x96258006,0xc4ba,{0x80,0xc4,0xde,0x7f,0x28,0x98,0xc5}}")
        ]

        successGuids
        |> List.iter (fst >> (equal true))

        failGuids
        |> List.iter (fst >> (equal false))

    testCase "Parsed guids with different case are considered the same" <| fun () -> // See #1718
        let aGuid = Guid.NewGuid()

        let lower = aGuid.ToString().ToLower()
        let upper = aGuid.ToString().ToUpper()
        lower = upper |> equal false

        let lowerGuid = Guid.Parse lower
        let upperGuid = Guid.Parse upper
        lowerGuid = upperGuid |> equal true

    testCase "Convert Guid to byte array works" <| fun () ->
        let g = Guid.Parse("96258006-c4ba-4a7f-80c4-de7f2b2898c5")
        let g2 = Guid.Parse(id "96258006-c4ba-4a7f-80c4-de7f2b2898c5")

        g.ToByteArray() |> equal [|6uy; 128uy; 37uy; 150uy; 186uy; 196uy; 127uy; 74uy; 128uy; 196uy; 222uy; 127uy; 43uy; 40uy; 152uy; 197uy|]
        g2.ToByteArray() |> equal [|6uy; 128uy; 37uy; 150uy; 186uy; 196uy; 127uy; 74uy; 128uy; 196uy; 222uy; 127uy; 43uy; 40uy; 152uy; 197uy|]

    testCase "Convert byte array to Guid works" <| fun () ->
        let g = Guid [|6uy; 128uy; 37uy; 150uy; 186uy; 196uy; 127uy; 74uy; 128uy; 196uy; 222uy; 127uy; 43uy; 40uy; 152uy; 197uy|]
        g.ToString() |> equal "96258006-c4ba-4a7f-80c4-de7f2b2898c5"

    testCase "Convert byte array built from a list or seq to Guid works" <| fun () ->
        let bytes = id [6uy; 128uy; 37uy; 150uy; 186uy; 196uy; 127uy; 74uy; 128uy; 196uy; 222uy; 127uy; 43uy; 40uy; 152uy; 197uy]
        Guid(List.toArray bytes).ToString() |> equal "96258006-c4ba-4a7f-80c4-de7f2b2898c5"
        Guid(Array.ofList bytes).ToString() |> equal "96258006-c4ba-4a7f-80c4-de7f2b2898c5"
        Guid(Array.ofSeq (Seq.ofList bytes)).ToString() |> equal "96258006-c4ba-4a7f-80c4-de7f2b2898c5"

    testCase "Guid.ToString works with formats" <| fun () ->
        let g = Guid.Parse("96258006-c4ba-4a7f-80c4-de7f2b2898c5")
        let g2 = Guid.Parse(id "96258006-c4ba-4a7f-80c4-de7f2b2898c5")

        let testGuid (g: Guid) =
            g.ToString() |> equal "96258006-c4ba-4a7f-80c4-de7f2b2898c5"
            g.ToString("N") |> equal "96258006c4ba4a7f80c4de7f2b2898c5"
            g.ToString("D") |> equal "96258006-c4ba-4a7f-80c4-de7f2b2898c5"
            g.ToString("B") |> equal "{96258006-c4ba-4a7f-80c4-de7f2b2898c5}"
            g.ToString("P") |> equal "(96258006-c4ba-4a7f-80c4-de7f2b2898c5)"
            g.ToString("X") |> equal "{0x96258006,0xc4ba,0x4a7f,{0x80,0xc4,0xde,0x7f,0x2b,0x28,0x98,0xc5}}"

        testGuid g
        testGuid g2

    //-------------------------------------
    // System.Text.Encoding
    //-------------------------------------

    testCase "Encoding.Unicode.GetBytes works" <| fun () ->
        System.Text.Encoding.Unicode.GetBytes("za\u0306\u01FD\u03B2\uD8FF\uDCFF")
        |> equal [| 0x7Auy; 0x00uy; 0x61uy; 0x00uy; 0x06uy; 0x03uy; 0xFDuy; 0x01uy; 0xB2uy; 0x03uy; 0xFFuy; 0xD8uy; 0xFFuy; 0xDCuy |]

    testCase "Encoding.Unicode.GetBytes for range works" <| fun () ->
        System.Text.Encoding.Unicode.GetBytes("za\u0306\u01FD\u03B2\uD8FF\uDCFF".ToCharArray(), 4, 3)
        |> equal [| 0xB2uy; 0x03uy; 0xFFuy; 0xD8uy; 0xFFuy; 0xDCuy |]

    testCase "Encoding.Unicode.GetString works" <| fun () ->
        let bytes = [| 0x7Auy; 0x00uy; 0x61uy; 0x00uy; 0x06uy; 0x03uy; 0xFDuy; 0x01uy; 0xB2uy; 0x03uy; 0xFFuy; 0xD8uy; 0xFFuy; 0xDCuy |]
        System.Text.Encoding.Unicode.GetString(bytes)
        |> equal "za\u0306\u01FD\u03B2\uD8FF\uDCFF"

    testCase "Encoding.Unicode.GetString for range works" <| fun () ->
        let bytes = [| 0x7Auy; 0x00uy; 0x61uy; 0x00uy; 0x06uy; 0x03uy; 0xFDuy; 0x01uy; 0xB2uy; 0x03uy; 0xFFuy; 0xD8uy; 0xFFuy; 0xDCuy |]
        System.Text.Encoding.Unicode.GetString(bytes, 8, 6)
        |> equal "\u03B2\uD8FF\uDCFF"

    testCase "Encoding.Unicode.GetString for range works with non-typed array" <| fun () ->
        let bytes = toPlainArray [| 0x7Auy; 0x00uy; 0x61uy; 0x00uy; 0x06uy; 0x03uy; 0xFDuy; 0x01uy; 0xB2uy; 0x03uy; 0xFFuy; 0xD8uy; 0xFFuy; 0xDCuy |]
        System.Text.Encoding.Unicode.GetString(bytes, 8, 6)
        |> equal "\u03B2\uD8FF\uDCFF"

    testCase "Encoding.UTF8.GetBytes works" <| fun () ->
        System.Text.Encoding.UTF8.GetBytes("za\u0306\u01FD\u03B2\uD8FF\uDCFF")
        |> equal [| 0x7Auy; 0x61uy; 0xCCuy; 0x86uy; 0xC7uy; 0xBDuy; 0xCEuy; 0xB2uy; 0xF1uy; 0x8Fuy; 0xB3uy; 0xBFuy |]

    testCase "Encoding.UTF8.GetBytes for range works" <| fun () ->
        System.Text.Encoding.UTF8.GetBytes("za\u0306\u01FD\u03B2\uD8FF\uDCFF".ToCharArray(), 4, 3)
        |> equal [| 0xCEuy; 0xB2uy; 0xF1uy; 0x8Fuy; 0xB3uy; 0xBFuy |]

    testCase "Encoding.UTF8.GetString works" <| fun () ->
        let bytes = [| 0x7Auy; 0x61uy; 0xCCuy; 0x86uy; 0xC7uy; 0xBDuy; 0xCEuy; 0xB2uy; 0xF1uy; 0x8Fuy; 0xB3uy; 0xBFuy |]
        System.Text.Encoding.UTF8.GetString(bytes)
        |> equal "za\u0306\u01FD\u03B2\uD8FF\uDCFF"

    testCase "Encoding.UTF8.GetString for range works" <| fun () ->
        let bytes = [| 0x7Auy; 0x61uy; 0xCCuy; 0x86uy; 0xC7uy; 0xBDuy; 0xCEuy; 0xB2uy; 0xF1uy; 0x8Fuy; 0xB3uy; 0xBFuy |]
        System.Text.Encoding.UTF8.GetString(bytes, 6, 6)
        |> equal "\u03B2\uD8FF\uDCFF"

    testCase "Encoding.UTF8.GetString for range works with non-typed array" <| fun () ->
        let bytes = toPlainArray [| 0x7Auy; 0x61uy; 0xCCuy; 0x86uy; 0xC7uy; 0xBDuy; 0xCEuy; 0xB2uy; 0xF1uy; 0x8Fuy; 0xB3uy; 0xBFuy |]
        System.Text.Encoding.UTF8.GetString(bytes, 6, 6)
        |> equal "\u03B2\uD8FF\uDCFF"

    testCase "Encoding.UTF8.GetBytes replaces lone surrogates with U+FFFD" <| fun () ->
        System.Text.Encoding.UTF8.GetBytes [| char 0xD800 |] |> equal [| 0xEFuy; 0xBFuy; 0xBDuy |]
        System.Text.Encoding.UTF8.GetBytes [| char 0xDC00 |] |> equal [| 0xEFuy; 0xBFuy; 0xBDuy |]

    testCase "Encoding.UTF32 round trip works" <| fun () ->
        let bytes = System.Text.Encoding.UTF32.GetBytes "Hi"
        bytes.Length |> equal 8
        System.Text.Encoding.UTF32.GetString bytes |> equal "Hi"

    testCase "Int32.Parse respects asymmetric whitespace styles" <| fun () ->
        Int32.Parse(" 42", NumberStyles.AllowLeadingWhite) |> equal 42
        (fun () -> Int32.Parse("42 ", NumberStyles.AllowLeadingWhite)) |> throwsAnyError
        Int32.Parse("42 ", NumberStyles.AllowTrailingWhite) |> equal 42
        (fun () -> Int32.Parse(" 42", NumberStyles.AllowTrailingWhite)) |> throwsAnyError

    testCase "Convert.ToInt64 from double overflows" <| fun () ->
        (fun () -> Convert.ToInt64(9223372036854775808.0)) |> throwsAnyError
        (fun () -> Convert.ToInt64(Double.NaN)) |> throwsAnyError
        (fun () -> Convert.ToInt64(Double.PositiveInfinity)) |> throwsAnyError
        (fun () -> Convert.ToInt64(Double.NegativeInfinity)) |> throwsAnyError
        Convert.ToInt64(42.5) |> equal 42L
        Convert.ToInt64(43.5) |> equal 44L

    testCase "BitConverter.GetBytes works for chars >= 0x8000" <| fun () ->
        BitConverter.GetBytes(char 0xD800) |> equal [| 0x00uy; 0xD8uy |]
        BitConverter.GetBytes(char 0xFFFF) |> equal [| 0xFFuy; 0xFFuy |]

    testCase "Guid.ToString accepts lowercase format specifiers" <| fun () ->
        let g = Guid.Parse "00112233-4455-6677-8899-aabbccddeeff"
        g.ToString "d" |> equal "00112233-4455-6677-8899-aabbccddeeff"
        g.ToString "b" |> equal "{00112233-4455-6677-8899-aabbccddeeff}"
        g.ToString "B" |> equal "{00112233-4455-6677-8899-aabbccddeeff}"

  ]
