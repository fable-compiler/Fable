module Fable.Tests.Arithmetic

open System
open Fable.Tests.Util
open Util.Testing

let [<Literal>] posLiteral = 5
let [<Literal>] negLiteral = -345
let notALiteral = 5

let checkTo3dp (expected: float) actual =
    floor (actual * 1000.) |> equal expected

[<Fact>]
let ``test Infix add can be generated`` () =
    4 + 2 |> equal 6

[<Fact>]
let ``test Infix subtract can be generated`` () =
    4 - 2 |> equal 2

[<Fact>]
let ``test Infix multiply can be generated`` () =
    4 * 2 |> equal 8

[<Fact>]
let ``test Infix divide can be generated`` () =
    4 / 2 |> equal 2

[<Fact>]
let ``test Integer division doesn't produce floats`` () =
    5. / 2. |> equal 2.5
    5 / 2 |> equal 2
    5 / 3 |> equal 1
    float 5 / 2. |> equal 2.5

[<Fact>]
let ``test Infix modulo can be generated`` () =
    4 % 3 |> equal 1
    5 % 3 |> equal 2

[<Fact>]
let ``test Infix modulo with negative numbers`` () =
    -5 % 3 |> equal -2
    5 % -3 |> equal 2
    -5 % -3 |> equal -2

[<Fact>]
let ``test Evaluation order is preserved by generated code`` () =
    (4 - 2) * 2 + 1 |> equal 5

[<Fact>]
let ``test Adding floats works`` () =
    3.141 + 2.85 |> equal 5.991

[<Fact>]
let ``test Unary negation works`` () =
    let x = 5
    -x |> equal -5

[<Fact>]
let ``test Unary plus works`` () =
    let x = 5
    +x |> equal 5

[<Fact>]
let ``test Bitwise and can be generated`` () =
    6 &&& 2 |> equal 2

[<Fact>]
let ``test Bitwise or can be generated`` () =
    4 ||| 2 |> equal 6

[<Fact>]
let ``test Bitwise xor can be generated`` () =
    6 ^^^ 2 |> equal 4

[<Fact>]
let ``test Bitwise shift left can be generated`` () =
    4 <<< 2 |> equal 16

[<Fact>]
let ``test Bitwise shift right can be generated`` () =
    4 >>> 2 |> equal 1

[<Fact>]
let ``test Logical and works`` () =
    (true && true) |> equal true
    (true && false) |> equal false
    (false && true) |> equal false
    (false && false) |> equal false

[<Fact>]
let ``test Logical or works`` () =
    (true || true) |> equal true
    (true || false) |> equal true
    (false || true) |> equal true
    (false || false) |> equal false

[<Fact>]
let ``test Logical not works`` () =
    not true |> equal false
    not false |> equal true

[<Fact>]
let ``test Int64 Infix add can be generated`` () =
    4L + 2L |> equal 6L

[<Fact>]
let ``test Int64 Infix subtract can be generated`` () =
    4L - 2L |> equal 2L

[<Fact>]
let ``test Int64 Infix multiply can be generated`` () =
    4L * 2L |> equal 8L

[<Fact>]
let ``test Int64 Infix divide can be generated`` () =
    4L / 2L |> equal 2L

[<Fact>]
let ``test Equality works`` () =
    (1 = 1) |> equal true
    (1 = 2) |> equal false

[<Fact>]
let ``test Inequality works`` () =
    (1 <> 2) |> equal true
    (1 <> 1) |> equal false

[<Fact>]
let ``test Less than works`` () =
    (1 < 2) |> equal true
    (2 < 1) |> equal false

[<Fact>]
let ``test Greater than works`` () =
    (2 > 1) |> equal true
    (1 > 2) |> equal false

[<Fact>]
let ``test Less than or equal works`` () =
    (1 <= 2) |> equal true
    (1 <= 1) |> equal true
    (2 <= 1) |> equal false

[<Fact>]
let ``test Greater than or equal works`` () =
    (2 >= 1) |> equal true
    (1 >= 1) |> equal true
    (1 >= 2) |> equal false

// --- Int64 expanded ---

[<Fact>]
let ``test Int64 Integer division doesn't produce floats`` () =
    5L / 2L |> equal 2L
    5L / 3L |> equal 1L

[<Fact>]
let ``test Int64 Infix modulo can be generated`` () =
    4L % 3L |> equal 1L
    5L % 3L |> equal 2L

[<Fact>]
let ``test Int64 Infix modulo with negative numbers`` () =
    -5L % 3L |> equal -2L
    5L % -3L |> equal 2L
    -5L % -3L |> equal -2L

[<Fact>]
let ``test Int64 Evaluation order is preserved by generated code`` () =
    (4L - 2L) * 2L + 1L |> equal 5L

[<Fact>]
let ``test Int64 Bitwise and can be generated`` () =
    6L &&& 2L |> equal 2L

[<Fact>]
let ``test Int64 Bitwise or can be generated`` () =
    4L ||| 2L |> equal 6L

[<Fact>]
let ``test Int64 Bitwise shift left can be generated`` () =
    4L <<< 2 |> equal 16L

[<Fact>]
let ``test Int64 Bitwise shift right can be generated`` () =
    4L >>> 2 |> equal 1L

[<Fact>]
let ``test Int64 abs works`` () =
    abs -4L |> equal 4L

// --- BigInt ---

[<Fact>]
let ``test Big integers addition works`` () =
    let x = 59823749821707124891298739821798327321028091380980I
    let y = bigint 1L
    let z = 1I
    (x + y + z) |> equal 59823749821707124891298739821798327321028091380982I

// Erlang integers are already arbitrary-precision, so a bigint conversion is mostly the identity —
// but a float has to be truncated toward zero the way BigInteger(double) does. Left as a float it
// reaches the integer arithmetic below and fails with `badarith`.
[<Fact>]
let ``test BigInt from float truncates toward zero`` () =
    let positive = 2.7
    let negative = -2.7
    let fraction = 0.9
    // Toward zero, not floor: -2, not -3.
    bigint positive |> equal 2I
    bigint negative |> equal -2I
    bigint fraction |> equal 0I

// `3.0 == 3` is true in Erlang, so asserting the value alone cannot see a float left where an
// integer belongs. `div`/`rem` accept integers only, so they do see it.
[<Fact>]
let ``test BigInt from float is an integer, not just equal to one`` () =
    let x = 3.0
    let b = bigint x
    b % 2I |> equal 1I
    b / 2I |> equal 1I
    bigint.DivRem(b, 2I) |> equal (1I, 1I)

[<Fact>]
let ``test BigInt converted from a float can be used in arithmetic`` () =
    let x = 2.5
    let b = bigint x
    b + 1I |> equal 3I
    b * 2I |> equal 4I

[<Fact>]
let ``test BigInt from float32 truncates toward zero`` () =
    let positive = 2.7f
    let negative = -2.7f
    bigint positive |> equal 2I
    bigint negative |> equal -2I

[<Fact>]
let ``test BigInt round-trips through float`` () =
    let b = 42I
    let f = float b
    bigint f |> equal 42I
    bigint (round 2.7) |> equal 3I

// The shape that broke Hedgehog's Range.exponential: bigint arithmetic, out to float, `**`, round,
// and back into bigint — the result feeding integer arithmetic again.
[<Fact>]
let ``test BigInt exponential scaling round-trip works`` () =
    let scale (origin: bigint) (bound: bigint) (sz: float) =
        let diff =
            ((float (abs (bound - origin) + 1I)) ** (sz / 99.0) - 1.0)
            * float (sign (bound - origin))

        bigint (round (float origin + diff))

    scale 0I 100I 99.0 |> equal 100I
    scale 0I 100I 0.0 |> equal 0I
    // The result must still be an integer: `rem` would fail on a float.
    (scale 0I 100I 99.0) % 7I |> equal 2I

[<Fact>]
let ``test BigInt Infix add can be generated`` () =
    4I + 2I |> equal 6I

[<Fact>]
let ``test BigInt Infix subtract can be generated`` () =
    4I - 2I |> equal 2I

[<Fact>]
let ``test BigInt Infix multiply can be generated`` () =
    4I * 2I |> equal 8I

[<Fact>]
let ``test BigInt Infix divide can be generated`` () =
    4I / 2I |> equal 2I

[<Fact>]
let ``test BigInt Integer division doesn't produce floats`` () =
    5I / 2I |> equal 2I
    5I / 3I |> equal 1I

[<Fact>]
let ``test BigInt Infix modulo can be generated`` () =
    4I % 3I |> equal 1I
    5I % 3I |> equal 2I

[<Fact>]
let ``test BigInt Infix modulo with negative numbers`` () =
    -5I % 3I |> equal -2I
    5I % -3I |> equal 2I
    -5I % -3I |> equal -2I

[<Fact>]
let ``test BigInt Evaluation order is preserved by generated code`` () =
    (4I - 2I) * 2I + 1I |> equal 5I

[<Fact>]
let ``test BigInt Bitwise and can be generated`` () =
    6I &&& 2I |> equal 2I

[<Fact>]
let ``test BigInt Bitwise or can be generated`` () =
    4I ||| 2I |> equal 6I

[<Fact>]
let ``test BigInt Bitwise xor can be generated`` () =
    6I ^^^ 2I |> equal 4I

[<Fact>]
let ``test BigInt Bitwise shift left can be generated`` () =
    4I <<< 2 |> equal 16I

[<Fact>]
let ``test BigInt Bitwise shift right can be generated`` () =
    4I >>> 2 |> equal 1I

[<Fact>]
let ``test BigInt abs works`` () =
    abs -4I |> equal 4I

// --- Math functions ---

[<Fact>]
let ``test abs works`` () =
    abs -4 |> equal 4

// Note: Erlang round/1 uses "round half away from zero", not .NET's "round half to even" (banker's rounding).
// round(-12.5) = -13 in Erlang, -12 in .NET. We test the values that are consistent.
[<Fact>]
let ``test round works`` () =
    round 1.5 |> equal 2.
    round 1.535 |> equal 2.
    round 1.525 |> equal 2.

[<Fact>]
let ``test ceil works`` () =
    ceil 11.25 |> equal 12.
    ceil -11.25 |> equal -11.

[<Fact>]
let ``test floor works`` () =
    floor 11.75 |> equal 11.
    floor -11.75 |> equal -12.

[<Fact>]
let ``test pow works`` () =
    2.2 ** 3.0 |> checkTo3dp 10648.

[<Fact>]
let ``test sqrt works`` () =
    sqrt 4.5 |> checkTo3dp 2121.

[<Fact>]
let ``test acos works`` () =
    acos 0.25 |> checkTo3dp 1318.

[<Fact>]
let ``test asin works`` () =
    asin 0.25 |> checkTo3dp 252.

[<Fact>]
let ``test atan works`` () =
    atan 0.25 |> checkTo3dp 244.

[<Fact>]
let ``test atan2 works`` () =
    atan2 90. 15. |> checkTo3dp 1405.

[<Fact>]
let ``test cos works`` () =
    cos 0.25 |> checkTo3dp 968.

[<Fact>]
let ``test sin works`` () =
    sin 0.25 |> checkTo3dp 247.

[<Fact>]
let ``test tan works`` () =
    tan 0.25 |> checkTo3dp 255.

[<Fact>]
let ``test cosh works`` () =
    cosh 0.25 |> checkTo3dp 1031.

[<Fact>]
let ``test sinh works`` () =
    sinh 0.25 |> checkTo3dp 252.

[<Fact>]
let ``test tanh works`` () =
    tanh 0.25 |> checkTo3dp 244.

[<Fact>]
let ``test exp works`` () =
    exp 8.0 |> checkTo3dp 2980957.

[<Fact>]
let ``test log works`` () =
    log 232.12 |> checkTo3dp 5447.

[<Fact>]
let ``test log10 works`` () =
    log10 232.12 |> checkTo3dp 2365.

// --- Math class methods ---

[<Fact>]
let ``test Math.PI works`` () =
    checkTo3dp 3141. Math.PI

[<Fact>]
let ``test Math.E works`` () =
    checkTo3dp 2718. Math.E

[<Fact>]
let ``test Math.Abs works`` () =
    Math.Abs -4 |> equal 4

[<Fact>]
let ``test Math.Pow works`` () =
    Math.Pow(2.2, 3.0) |> checkTo3dp 10648.

[<Fact>]
let ``test Math.Sqrt works`` () =
    Math.Sqrt 4.5 |> checkTo3dp 2121.

[<Fact>]
let ``test Math.Round works`` () =
    Math.Round 1.425 |> equal 1.
    Math.Round -1.425 |> equal -1.
    Math.Round 1.546 |> equal 2.
    Math.Round -1.546 |> equal -2.

[<Fact>]
let ``test Math.Truncate works`` () =
    Math.Truncate -12.5 |> equal -12.
    Math.Truncate 1.425 |> equal 1.
    Math.Truncate -1.425 |> equal -1.
    Math.Truncate 1.546 |> equal 1.
    Math.Truncate -1.546 |> equal -1.

[<Fact>]
let ``test Math.Ceil works`` () =
    Math.Ceiling 11.25 |> equal 12.

[<Fact>]
let ``test Math.Floor works`` () =
    Math.Floor 11.75 |> equal 11.

[<Fact>]
let ``test Math.Acos works`` () =
    Math.Acos 0.25 |> checkTo3dp 1318.

[<Fact>]
let ``test Math.Asin works`` () =
    Math.Asin 0.25 |> checkTo3dp 252.

[<Fact>]
let ``test Math.Atan works`` () =
    Math.Atan 0.25 |> checkTo3dp 244.

[<Fact>]
let ``test Math.Atan2 works`` () =
    Math.Atan2(90., 15.) |> checkTo3dp 1405.

[<Fact>]
let ``test Math.Cos works`` () =
    Math.Cos(0.1 * Math.PI) |> checkTo3dp 951.

[<Fact>]
let ``test Math.Sin works`` () =
    Math.Sin(0.25 * Math.PI) |> checkTo3dp 707.

[<Fact>]
let ``test Math.Tan works`` () =
    Math.Tan(0.5) |> checkTo3dp 546.

[<Fact>]
let ``test Math.Exp works`` () =
    Math.Exp 8.0 |> checkTo3dp 2980957.

[<Fact>]
let ``test Math.Log works`` () =
    Math.Log 232.12 |> checkTo3dp 5447.

[<Fact>]
let ``test Math.Log with base works`` () =
    Math.Log(8.0, 2.0) |> equal 3.0
    Math.Log(3.0, 3.0) |> equal 1.0

[<Fact>]
let ``test Math.Log10 works`` () =
    Math.Log10 232.12 |> checkTo3dp 2365.

[<Fact>]
let ``test Math.Min works`` () =
    Math.Min(-4.0, 3.0) |> equal -4.0

[<Fact>]
let ``test Math.Max works`` () =
    Math.Max(-4.0, 3.0) |> equal 3.0

[<Fact>]
let ``test Math.Clamp works`` () =
    Math.Clamp(5, -4, 3) |> equal 3
    Math.Clamp(-10, -4, 3) |> equal -4
    Math.Clamp(0, -4, 3) |> equal 0

// --- Sign ---

[<Fact>]
let ``test Sign operator works with ints`` () =
    sign 1 |> equal 1
    sign 2 |> equal 1
    sign 0 |> equal 0
    sign -1 |> equal -1
    sign -2 |> equal -1

[<Fact>]
let ``test Sign operator works with longs`` () =
    sign 1L |> equal 1
    sign 2L |> equal 1
    sign 0L |> equal 0
    sign -1L |> equal -1
    sign -2L |> equal -1

[<Fact>]
let ``test Sign operator works with floats`` () =
    sign 1. |> equal 1
    sign 2. |> equal 1
    sign 0. |> equal 0
    sign -1. |> equal -1
    sign -2. |> equal -1

// --- Equality and comparison ---

[<Fact>]
let ``test Long integer equality works`` () =
    let x = 5L
    let y = 5L
    let z = 6L
    (x = y) |> equal true
    (y = z) |> equal false
    (y = x) |> equal true
    (z = x) |> equal false

[<Fact>]
let ``test Long integer comparison works`` () =
    let x = 5L
    let y = 5L
    let z = 6L
    compare x y |> equal 0
    compare y z |> equal -1
    compare y x |> equal 0
    compare z x |> equal 1

[<Fact>]
let ``test Big integer equality works`` () =
    let x = 59823749821707124891298739821798327321028091380980I
    let y = 59823749821707124891298739821798327321028091380980I
    let z = 59823749821707124891298739821798327321028091380981I
    (x = y) |> equal true
    (y = z) |> equal false
    (y = x) |> equal true
    (z = x) |> equal false

[<Fact>]
let ``test Big integers comparison works`` () =
    let x = 5I
    let y = 5I
    let z = 6I
    compare x y |> equal 0
    compare y z |> equal -1
    compare y x |> equal 0
    compare z x |> equal 1

[<Fact>]
let ``test Sign operator works with bigints`` () =
    sign 1I |> equal 1
    sign 2I |> equal 1
    sign 0I |> equal 0
    sign -1I |> equal -1
    sign -2I |> equal -1

[<Fact>]
let ``test Decimal literals can be generated`` () =
    0M |> equal Decimal.Zero
    1M |> equal Decimal.One
    -1M |> equal Decimal.MinusOne
    79228162514264337593543950335M |> equal Decimal.MaxValue
    -79228162514264337593543950335M |> equal Decimal.MinValue

[<Fact>]
let ``test Decimal.ToString works`` () =
    string 001.23456M |> equal "1.23456"
    string 1.23456M |> equal "1.23456"

[<Fact>]
let ``test Decimal Infix add works`` () =
    4.0868M + 2.289348M |> equal 6.376148M

[<Fact>]
let ``test Decimal Infix subtract works`` () =
    4.0868M - 2.289348M |> equal 1.797452M

[<Fact>]
let ``test Decimal Infix multiply works`` () =
    4.0868M * 2.289348M |> equal 9.3561074064M

[<Fact>]
let ``test Decimal Infix divide works`` () =
    4M / 2M |> equal 2M

[<Fact>]
let ``test Decimal Infix modulo works`` () =
    4.0868M % 2.289348M |> equal 1.797452M

[<Fact>]
let ``test Decimal.Add works`` () =
    Decimal.Add(4.0868M, 2.289348M) |> equal 6.376148M

[<Fact>]
let ``test Decimal.Subtract works`` () =
    Decimal.Subtract(4.0868M, 2.289348M) |> equal 1.797452M

[<Fact>]
let ``test Decimal.Multiply works`` () =
    Decimal.Multiply(4.0868M, 2.289348M) |> equal 9.3561074064M

[<Fact>]
let ``test Decimal.Divide works`` () =
    Decimal.Divide(4M, 2M) |> equal 2M

[<Fact>]
let ``test Decimal.Remainder works`` () =
    Decimal.Remainder(4.0868M, 2.289348M) |> equal 1.797452M

[<Fact>]
let ``test Decimal.Negate works`` () =
    Decimal.Negate(4M) |> equal -4M

[<Fact>]
let ``test Decimal Evaluation order is preserved by generated code`` () =
    (4.4567M - 2.2234M) * 2.6492M + 1.2493M |> equal 7.16575836M

[<Fact>]
let ``test Decimal abs works`` () =
    abs -4M |> equal 4M

[<Fact>]
let ``test Decimal equality works`` () =
    let x = 5m
    let y = 5m
    let z = 6m
    (x = y) |> equal true
    (x = z) |> equal false

[<Fact>]
let ``test Decimal comparison works`` () =
    let x = 5m
    let y = 5m
    let z = 6m
    compare x y |> equal 0
    compare x z |> equal -1
    compare z x |> equal 1

[<Fact>]
let ``test Member values of decimal type can be compared`` () =
    1M < 2M |> equal true
    1M > 2M |> equal false

[<Fact>]
let ``test Sign operator works with decimals`` () =
    sign 1m |> equal 1
    sign 2m |> equal 1
    sign 0m |> equal 0
    sign -1m |> equal -1
    sign -2m |> equal -1

[<Fact>]
let ``test incr works`` () =
    let i = ref 5
    incr i
    i := !i + 1
    !i |> equal 7
    i.Value <- i.Value + 1
    i.Value |> equal 8

[<Fact>]
let ``test decr works`` () =
    let i = ref 5
    decr i
    i := !i - 1
    !i |> equal 3
    i.Value <- i.Value - 1
    i.Value |> equal 2

[<Fact>]
let ``test ref cell basic operations work`` () =
    let x = ref 10
    equal 10 !x
    x.Value <- 20
    equal 20 x.Value
    x := 30
    equal 30 !x

// --- More tests ported from Python ---

[<Fact>]
let ``test Int32 literal addition is optimized`` () =
    posLiteral + 7 |> equal 12
    notALiteral + 7 |> equal 12

[<Fact>]
let ``test Unary negation with negative literal values works`` () =
    -negLiteral |> equal 345

[<Fact>]
let ``test Unary negation with integer MinValue works`` () =
    -(-128y) |> equal SByte.MinValue
    -(-32768s) |> equal Int16.MinValue
    -(-2147483648) |> equal Int32.MinValue
    -(-9223372036854775808L) |> equal Int64.MinValue

[<Fact>]
let ``test pown works`` () =
    pown 2.2 3 |> checkTo3dp 10648.

[<Fact>]
let ``test Math.Round with digits works`` () =
    Math.Round(1.426, 2) |> equal 1.43
    Math.Round(1.426, 1) |> equal 1.4
    Math.Round(-1.426, 2) |> equal -1.43
    Math.Round(-1.426, 1) |> equal -1.4

[<Fact>]
let ``test sqrt matches .NET core implementation`` () =
    checkTo3dp 1732. (sqrt 3.0)
    sqrt 0.0 |> equal 0.0

[<Fact>]
let ``test Bitwise shift left with unsigned integer works`` () =
    1u <<< 31 |> equal 2147483648u

[<Fact>]
let ``test UInt64 multiplication with 0 returns uint`` () =
    0x0UL * 0x1UL |> equal 0x0UL

[<Fact>]
let ``test Bitwise OR on large unsigned integer works`` () =
    0x80000000u ||| 0u |> equal (0x80000000u ||| 0u >>> 0)
    0x80000000UL||| 0UL|> equal (0x80000000UL||| 0UL>>> 0)

[<Fact>]
let ``test Bitwise AND on large unsigned integer works`` () =
    0x80000000u &&& 0xffffffffu |> equal (0x80000000u &&& 0xffffffffu >>> 0)
    0x80000000UL&&& 0xffffffffUL|> equal (0x80000000UL&&& 0xffffffffUL>>> 0)

[<Fact>]
let ``test Bitwise XOR on large unsigned integer works`` () =
    0x80000000u ^^^ 0u |> equal (0x80000000u ^^^ 0u >>> 0)
    0x80000000UL^^^ 0UL|> equal (0x80000000UL^^^ 0UL>>> 0)

[<Fact>]
let ``test Zero fill shift right for unsigned`` () =
    0x80000000 >>> 1 |> equal -1073741824
    0x80000000u >>> 1 |> equal 1073741824u
    0x80000000UL >>> 1 |> equal 1073741824UL

[<Fact>]
let ``Zero fill right shift is logical for unsigned integer types`` () =
    // For unsigned types, >>> is zero-fill (logical) - the high bit is NOT sign-extended
    0xFFuy >>> 1 |> equal 127uy                      // uint8:  0x7F
    0xFFFFus >>> 1 |> equal 32767us                  // uint16: 0x7FFF
    0xFFFFFFFFu >>> 1 |> equal 2147483647u           // uint32: 0x7FFFFFFF
    0xFFFFFFFFFFFFFFFFUL >>> 1 |> equal 9223372036854775807UL  // uint64: 0x7FFFFFFFFFFFFFFF

[<Fact>]
let ``Arithmetic right shift preserves sign for signed integer types`` () =
    // For signed types, >>> is arithmetic (sign-propagating) - the sign bit IS extended
    -2y >>> 1 |> equal -1y   // int8:  0xFF = -1
    -2s >>> 1 |> equal -1s   // int16: 0xFFFF = -1
    -2 >>> 1 |> equal -1     // int32: 0xFFFFFFFF = -1
    -2L >>> 1 |> equal -1L   // int64: 0xFFFFFFFFFFFFFFFF = -1

[<Fact>]
let ``test Bitwise NOT on large unsigned integer works`` () =
    (~~~0x80000000u >>> 0) |> equal ~~~0x80000000u
    (~~~0x80000000UL>>> 0) |> equal ~~~0x80000000UL

[<Fact>]
let ``test UInt64 Bitwise shift right can be generated`` () =
    15210016002388773605UL >>> 33 |> equal 1770678907UL

// TODO: infinity/NaN not available in Erlang (1.0/0.0 raises badarith)
// [<Fact>]
// let ``test extreme values work`` () =
//     0.0 / 0.0 |> Double.IsNaN |> equal true

// --- More tests ported from Python (batch 2) ---

[<Fact>]
let ``test MathF.Min works`` () =
    MathF.Min(-4.0f, 3.0f) |> equal -4.0f

[<Fact>]
let ``test MathF.Max works`` () =
    MathF.Max(-4.0f, 3.0f) |> equal 3.0f

[<Fact>]
let ``test infinity works`` () =
    infinity > 1000000.0 |> equal true

[<Fact>]
let ``test negative infinity works`` () =
    -infinity < -1000000.0 |> equal true

[<Fact>]
let ``test infinity comparison works`` () =
    let dist = infinity
    dist = infinity |> equal true

[<Fact>]
let ``test Float literals with an exponent work`` () =
    let mutable acc = 1.0
    for _ in 1..20 do
        acc <- acc * 10.0
    1e20 |> equal acc
    int64 1e17 |> equal 100000000000000000L

// --- Math.Log2 ---

[<Fact>]
let ``test Math.Log2 works`` () =
    Math.Log2 8.0 |> checkTo3dp 3000.

// --- Math.DivRem ---

[<Fact>]
let ``test Math.DivRem works with ints`` () =
    Math.DivRem(5, 2) |> equal (2, 1)
    Math.DivRem(4, 2) |> equal (2, 0)

[<Fact>]
let ``test Math.DivRem works with ints and ref`` () =
    let rem = ref -1
    Math.DivRem(5, 2, rem) |> equal 2
    rem.Value |> equal 1
    Math.DivRem(4, 2, rem) |> equal 2
    rem.Value |> equal 0

[<Fact>]
let ``test Math.DivRem works with longs`` () =
    Math.DivRem(5L, 2L) |> equal (2L, 1L)
    Math.DivRem(4L, 2L) |> equal (2L, 0L)

[<Fact>]
let ``test Math.DivRem works with longs and ref`` () =
    let rem = ref -1L
    Math.DivRem(5L, 2L, rem) |> equal 2L
    rem.Value |> equal 1L
    Math.DivRem(4L, 2L, rem) |> equal 2L
    rem.Value |> equal 0L

// --- Math.MinMagnitude / MaxMagnitude ---

[<Fact>]
let ``test Math.MinMagnitude works`` () =
    Math.MinMagnitude(-4.0, 3.0) |> equal 3.0
    MathF.MinMagnitude(-4.0f, 3.0f) |> equal 3.0f

[<Fact>]
let ``test Math.MaxMagnitude works`` () =
    Math.MaxMagnitude(-4.0, 3.0) |> equal -4.0
    MathF.MaxMagnitude(-4.0f, 3.0f) |> equal -4.0f

// --- BigInt.Log / Log10 / DivRem ---

[<Fact>]
let ``test BigInt.Log works`` () =
    bigint.Log 123I |> checkTo3dp 4812.

[<Fact>]
let ``test BigInt.Log with base works`` () =
    bigint.Log(123I, 10.0) |> checkTo3dp 2089.

[<Fact>]
let ``test BigInt.Log10 works`` () =
    bigint.Log10 123I |> checkTo3dp 2089.

[<Fact>]
let ``test BigInt.DivRem works`` () =
    let quotient, remainder = bigint.DivRem(5I, 2I)
    2I |> equal quotient
    1I |> equal remainder

// --- Numeric type methods ---

[<Fact>]
let ``test Numeric Min works`` () =
    Int32.Min(-4, 3) |> equal -4
    Int64.Min(-4L, 3L) |> equal -4L
    Double.Min(-4.0, 3.0) |> equal -4.0
    Single.Min(-4.0f, 3.0f) |> equal -4.0f
    Decimal.Min(-4.0M, 3.0M) |> equal -4.0M
    bigint.Min(-4I, 3I) |> equal -4I

[<Fact>]
let ``test Numeric Max works`` () =
    Int32.Max(-4, 3) |> equal 3
    Int64.Max(-4L, 3L) |> equal 3L
    Double.Max(-4.0, 3.0) |> equal 3.0
    Single.Max(-4.0f, 3.0f) |> equal 3.0f
    Decimal.Max(-4.0M, 3.0M) |> equal 3.0M
    bigint.Max(-4I, 3I) |> equal 3I

[<Fact>]
let ``test Numeric MinMagnitude works`` () =
    Int32.MinMagnitude(-4, 3) |> equal 3
    Int64.MinMagnitude(-4L, 3L) |> equal 3L
    Double.MinMagnitude(-4.0, 3.0) |> equal 3.0
    Single.MinMagnitude(-4.0f, 3.0f) |> equal 3.0f
    Decimal.MinMagnitude(-4.0M, 3.0M) |> equal 3.0M
    bigint.MinMagnitude(-4I, 3I) |> equal 3I

[<Fact>]
let ``test Numeric MaxMagnitude works`` () =
    Int32.MaxMagnitude(-4, 3) |> equal -4
    Int64.MaxMagnitude(-4L, 3L) |> equal -4L
    Double.MaxMagnitude(-4.0, 3.0) |> equal -4.0
    Single.MaxMagnitude(-4.0f, 3.0f) |> equal -4.0f
    Decimal.MaxMagnitude(-4.0M, 3.0M) |> equal -4.0M
    bigint.MaxMagnitude(-4I, 3I) |> equal -4I

[<Fact>]
let ``test Numeric Clamp works`` () =
    Int32.Clamp(5, -4, 3) |> equal 3
    Int64.Clamp(5L, -4L, 3L) |> equal 3L
    Double.Clamp(5.0, -4.0, 3.0) |> equal 3.0
    Single.Clamp(5.0f, -4.0f, 3.0f) |> equal 3.0f
    Decimal.Clamp(5.0M, -4.0M, 3.0M) |> equal 3.0M
    bigint.Clamp(5I, -4I, 3I) |> equal 3I

[<Fact>]
let ``test Numeric Log2 works`` () =
    SByte.Log2 8y |> equal 3y
    Int16.Log2 8s |> equal 3s
    Int32.Log2 8 |> equal 3
    Int64.Log2 8L |> equal 3L
    Byte.Log2 8uy |> equal 3uy
    UInt16.Log2 8us |> equal 3us
    UInt32.Log2 8u |> equal 3u
    UInt64.Log2 8UL |> equal 3UL
    Double.Log2 8.0 |> equal 3.0
    Single.Log2 8.0f |> equal 3.0f
    bigint.Log2 8I |> equal 3I

    Int32.Log2 0 |> equal 0
    Int32.Log2 5 |> equal 2
    Int64.Log2 Int64.MaxValue |> equal 62L
    UInt64.Log2 UInt64.MaxValue |> equal 63UL
    bigint.Log2 ((1I <<< 256) + 1I) |> equal 256I

    throwsAnyError (fun () -> Int64.Log2 -1L |> ignore)
    throwsAnyError (fun () -> bigint.Log2 -1I |> ignore)

[<Fact>]
let ``test Math.Clamp expanded works`` () =
    Math.Clamp(5, -4, 3) |> equal 3
    Math.Clamp(5L, -4L, 3L) |> equal 3L
    Math.Clamp(5.0, -4.0, 3.0) |> equal 3.0
    Math.Clamp(5.0f, -4.0f, 3.0f) |> equal 3.0f
    Math.Clamp(5.0M, -4.0M, 3.0M) |> equal 3.0M

// --- Decimal round/ceil/floor/truncate ---

[<Fact>]
let ``test Decimal round works`` () =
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

[<Fact>]
let ``test Decimal round half to even works`` () =
    round 1.5M |> equal 2.M
    round 2.5M |> equal 2.M
    round 3.5M |> equal 4.M
    round -1.5M |> equal -2.M
    round -2.5M |> equal -2.M
    round -3.5M |> equal -4.M

[<Fact>]
let ``test Decimal round with digits works`` () =
    Math.Round(1.426M, 3) |> equal 1.426M
    Math.Round(1.426M, 2) |> equal 1.43M
    Math.Round(1.426M, 1) |> equal 1.4M
    Math.Round(-1.426M, 3) |> equal -1.426M
    Math.Round(-1.426M, 2) |> equal -1.43M
    Math.Round(-1.426M, 1) |> equal -1.4M

[<Fact>]
let ``test Decimal truncate works`` () =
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

[<Fact>]
let ``test Decimal ceil works`` () =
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

[<Fact>]
let ``test Decimal floor works`` () =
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

[<Fact>]
let ``test Decimal pown works`` () =
    pown 2.2M 3 |> equal 10.648M

[<Fact>]
let ``test Decimal constructors work`` () =
    let d = 1.2493M
    let bits = Decimal.GetBits(d)
    let d2 = Decimal(bits)
    let d3 = Decimal(bits.[0], bits.[1], bits.[2], false, 4uy)
    bits |> equal [| 12493; 0; 0; 262144 |]
    d2 |> equal d
    d3 |> equal d

[<Fact>]
let ``test Decimal GetBits works`` () =
    let d = Decimal([| -1; -1; -2; 0 |])
    let bits = Decimal.GetBits(d)
    let d2 = Decimal(bits)
    let d3 = Decimal(bits.[0], bits.[1], bits.[2], true, 0uy)
    bits |> equal [| -1; -1; -2; 0 |]
    d2 |> equal d
    d3 |> equal -d

[<Fact>]
let ``test Decimal bit constructors reject invalid layouts`` () =
    throwsAnyError (fun () -> Decimal([| 0; 0; 0 |]) |> ignore)
    throwsAnyError (fun () -> Decimal([| 0; 0; 0; 1 |]) |> ignore)
    throwsAnyError (fun () -> Decimal(0, 0, 0, false, 29uy) |> ignore)

[<Fact>]
let ``test Decimal GetBits works with arithmetic operations`` () =
    let check (d: decimal) =
        let bits = Decimal.GetBits(d)
        Decimal(bits) |> equal d

    check (10M + 10M)
    check (100.5M - 0.5M)
    check (5M * 200M)
    check (-0.1M * 100M)
    check (2000M / 10M)
    check (1.5M + 0.5M)

[<Fact>]
let ``test Big integer to byte array works`` () =
    0I.ToByteArray() |> equal [| 0uy |]
    32767I.ToByteArray() |> equal [| 255uy; 127uy |]
    32768I.ToByteArray() |> equal [| 0uy; 128uy; 0uy |]
    -32768I.ToByteArray() |> equal [| 0uy; 128uy |]
    -32769I.ToByteArray() |> equal [| 255uy; 127uy; 255uy |]

    111222333444555666777888999I.ToByteArray()
    |> equal [| 231uy; 216uy; 2uy; 164uy; 86uy; 149uy; 8uy; 199uy; 62uy; 0uy; 92uy |]

    -111222333444555666777888999I.ToByteArray()
    |> equal [| 25uy; 39uy; 253uy; 91uy; 169uy; 106uy; 247uy; 56uy; 193uy; 255uy; 163uy |]

[<Fact>]
let ``test Big integer from byte array works`` () =
    Numerics.BigInteger([||]) |> equal 0I
    Numerics.BigInteger([| 255uy; 127uy |]) |> equal 32767I
    Numerics.BigInteger([| 0uy; 128uy; 0uy |]) |> equal 32768I
    Numerics.BigInteger([| 0uy; 128uy |]) |> equal -32768I
    Numerics.BigInteger([| 255uy; 127uy; 255uy |]) |> equal -32769I

    Numerics.BigInteger([| 231uy; 216uy; 2uy; 164uy; 86uy; 149uy; 8uy; 199uy; 62uy; 0uy; 92uy |])
    |> equal 111222333444555666777888999I

    Numerics.BigInteger([| 25uy; 39uy; 253uy; 91uy; 169uy; 106uy; 247uy; 56uy; 193uy; 255uy; 163uy |])
    |> equal -111222333444555666777888999I

[<Fact>]
let ``test Big integer byte arrays round-trip sign boundaries`` () =
    [ -62837I; -256I; -129I; -128I; -1I; 0I; 127I; 128I; 255I; 256I ]
    |> List.iter (fun value -> Numerics.BigInteger(value.ToByteArray()) |> equal value)

[<Fact>]
let ``test BigInteger Pow stays exact`` () =
    bigint.Pow(0I, 0) |> equal 1I
    bigint.Pow(-3I, 5) |> equal -243I
    bigint.Pow(2I, 256) |> equal (1I <<< 256)
    bigint.Pow(1I <<< 4_000_000, 1) |> equal (1I <<< 4_000_000)
    throwsAnyError (fun () -> bigint.Pow(2I, -1) |> ignore)

[<Fact>]
let ``test BigInteger GreatestCommonDivisor works with negatives`` () =
    bigint.GreatestCommonDivisor(-4I, 6I) |> equal 2I
    bigint.GreatestCommonDivisor(4I, -6I) |> equal 2I
    bigint.GreatestCommonDivisor(-4I, -6I) |> equal 2I
    bigint.GreatestCommonDivisor(0I, -5I) |> equal 5I

// --- Fixed-width integer semantics ---
// .NET integers wrap on overflow; Erlang integers are arbitrary precision and never do.
// The operands go through functions so the results are computed at run time rather than
// folded into constants by the F# compiler.

let private addInt32 (a: int) (b: int) = a + b
let private subInt32 (a: int) (b: int) = a - b
let private negInt32 (a: int) = -a
let private addInt64 (a: int64) (b: int64) = a + b
let private mulInt64 (a: int64) (b: int64) = a * b
let private addByte (a: byte) (b: byte) = a + b
let private subByte (a: byte) (b: byte) = a - b
let private addSByte (a: sbyte) (b: sbyte) = a + b
let private addInt16 (a: int16) (b: int16) = a + b
let private addUInt16 (a: uint16) (b: uint16) = a + b
let private addUInt32 (a: uint32) (b: uint32) = a + b
let private addUInt64 (a: uint64) (b: uint64) = a + b
let private mulUInt32 (a: uint32) (b: uint32) = a * b
let private mulUInt64 (a: uint64) (b: uint64) = a * b
let private notUInt32 (a: uint32) = ~~~a
let private shiftLeftInt32 (a: int) (n: int) = a <<< n
let private shiftLeftInt64 (a: int64) (n: int) = a <<< n
let private shiftLeftUInt64 (a: uint64) (n: int) = a <<< n
let private shiftLeftByte (a: byte) (n: int) = a <<< n
let private shiftLeftInt16 (a: int16) (n: int) = a <<< n
let private toByte (n: int) = byte n
let private toSByte (n: int) = sbyte n
let private toInt16 (n: int) = int16 n
let private toInt32 (n: int64) = int n
let private toUInt32 (n: int) = uint32 n
let private toUInt64 (n: int64) = uint64 n
let private toChar (n: int) = char n

[<Fact>]
let ``test Int32 addition wraps on overflow`` () =
    addInt32 Int32.MaxValue 1 |> equal Int32.MinValue

[<Fact>]
let ``test Int32 subtraction wraps on underflow`` () =
    subInt32 Int32.MinValue 1 |> equal Int32.MaxValue

[<Fact>]
let ``test Int32 negation wraps for MinValue`` () =
    negInt32 Int32.MinValue |> equal Int32.MinValue

[<Fact>]
let ``test Int64 addition wraps on overflow`` () =
    addInt64 Int64.MaxValue 1L |> equal Int64.MinValue

[<Fact>]
let ``test Int16 and SByte addition wrap on overflow`` () =
    addInt16 Int16.MaxValue 1s |> equal Int16.MinValue
    addSByte SByte.MaxValue 1y |> equal SByte.MinValue

[<Fact>]
let ``test Unsigned addition wraps on overflow`` () =
    addByte Byte.MaxValue 1uy |> equal 0uy
    addUInt16 UInt16.MaxValue 1us |> equal 0us
    addUInt32 UInt32.MaxValue 1u |> equal 0u
    addUInt64 UInt64.MaxValue 1UL |> equal 0UL

[<Fact>]
let ``test Unsigned subtraction wraps on underflow`` () =
    subByte 0uy 1uy |> equal 255uy

[<Fact>]
let ``test UInt64 MaxValue keeps its unsigned value`` () =
    UInt64.MaxValue |> equal 18446744073709551615UL
    string UInt64.MaxValue |> equal "18446744073709551615"

[<Fact>]
let ``test Bitwise complement of unsigned stays unsigned`` () =
    notUInt32 0u |> equal UInt32.MaxValue

[<Fact>]
let ``test Shift left wraps out of the width`` () =
    shiftLeftInt64 1L 63 |> equal Int64.MinValue
    shiftLeftUInt64 1UL 63 |> equal 9223372036854775808UL
    shiftLeftInt32 1 31 |> equal Int32.MinValue

[<Fact>]
let ``test Unsigned multiplication wraps on overflow`` () =
    mulUInt32 UInt32.MaxValue 3u |> equal 4294967293u
    mulUInt64 UInt64.MaxValue 2UL |> equal 18446744073709551614UL

[<Fact>]
let ``test Shift count is masked to the width`` () =
    // .NET only uses the low 5 bits of an int32 shift count, and the low 6 of an int64 one
    shiftLeftInt32 1 32 |> equal 1
    shiftLeftInt64 1L 64 |> equal 1L

[<Fact>]
let ``test Shift count is masked per width for narrow integers`` () =
    // F# masks the count to the width of the type, not to 31 the way C# and JavaScript do:
    // the low 3 bits for an 8-bit shift and the low 4 for a 16-bit one
    shiftLeftByte 1uy 9 |> equal 2uy
    shiftLeftInt16 1s 17 |> equal 2s

[<Fact>]
let ``test Narrowing conversions truncate`` () =
    toByte 300 |> equal 44uy
    toSByte 200 |> equal -56y
    toInt16 70000 |> equal 4464s
    toInt32 4294967297L |> equal 1

[<Fact>]
let ``test Narrowing conversion to char truncates`` () =
    toChar 70000 |> equal (char 4464)
    toChar 65 |> equal 'A'

[<Fact>]
let ``test Signed to unsigned conversions reinterpret the bits`` () =
    toUInt32 -1 |> equal UInt32.MaxValue
    toUInt64 -1L |> equal UInt64.MaxValue
    toInt32 (int64 (toUInt32 -1)) |> equal -1

// splitmix64, as used by Hedgehog's random seed. It only produces the right numbers if
// the int64 multiplications wrap.
let private mix64 (x: int64) =
    let y = (x ^^^ (x >>> 33)) * -49064778989728563L
    let z = (y ^^^ (y >>> 33)) * -4265267296055464877L
    z ^^^ (z >>> 33)

[<Fact>]
let ``test splitmix64 hashing matches .NET`` () =
    mix64 42L |> equal 7599677983577462802L
    mix64 (mix64 42L) |> equal 528134590981056164L
    mulInt64 6364136223846793005L 1442695040888963407L |> equal 433315962919513059L

// FNV-1a, the same for uint32
let private fnv1a (s: string) =
    let mutable hash = 2166136261u

    for c in s do
        hash <- (hash ^^^ uint32 (byte c)) * 16777619u

    hash

[<Fact>]
let ``test FNV-1a hashing matches .NET`` () =
    fnv1a "Fable" |> equal 959428905u
    fnv1a "hello world" |> equal 3582672807u

// splitmix64 is what Hedgehog's PRNG is built on. Every step depends on uint64 multiplication
// wrapping at 64 bits, so a single non-wrapping operation shows up as a completely different
// stream — which makes it a far sharper detector of fixed-width bugs than any single arithmetic
// assertion. The expected values are .NET's.
let private splitmix64 (seed: uint64) =
    let mutable state = seed

    fun () ->
        state <- state + 0x9E3779B97F4A7C15UL
        let mutable z = state
        z <- (z ^^^ (z >>> 30)) * 0xBF58476D1CE4E5B9UL
        z <- (z ^^^ (z >>> 27)) * 0x94D049BB133111EBUL
        z ^^^ (z >>> 31)

[<Fact>]
let ``test splitmix64 stream is bit-exact with .NET`` () =
    let next = splitmix64 0UL
    next () |> equal 16294208416658607535UL
    next () |> equal 7960286522194355700UL
    next () |> equal 487617019471545679UL

    let next42 = splitmix64 42UL
    next42 () |> equal 13679457532755275413UL
