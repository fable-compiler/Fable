module Fable.Tests.Chars

open System
open Util.Testing
open Fable.Tests.Util
open Fable.Core.JsInterop
open System.Collections.Generic
open System.Globalization

// System.Char

let tests =
    testList "Chars" [
        testCase "Char.ToUpper works" <| fun () ->
            Char.ToUpper('b') |> equal 'B'

        testCase "Char.ToLower works" <| fun () ->
            Char.ToLower('B') |> equal 'b'

        testCase "Char.ToUpperInvariant works" <| fun () ->
            Char.ToUpperInvariant('b') |> equal 'B'

        testCase "Char.ToLowerInvariant works" <| fun () ->
            Char.ToLowerInvariant('B') |> equal 'b'

        testCase "Char.ToUpper keeps a char with no one-char uppercase" <| fun () ->
            Char.ToUpper('ß') |> equal 'ß'
            Char.ToUpper('ŉ') |> equal 'ŉ'
            int (Char.ToUpper('ŉ')) |> equal 329

        testCase "Char.ToUpperInvariant uses the simple uppercase mapping" <| fun () ->
            Char.ToUpperInvariant('ß') |> equal 'ß'
            string (Char.ToUpperInvariant('ß')) |> equal "ß"
            int (Char.ToUpperInvariant('ß')) |> equal 223
            Char.ToUpperInvariant('ǰ') |> equal 'ǰ'
            Char.ToUpperInvariant('ﬁ') |> equal 'ﬁ'
            Char.ToUpperInvariant('ᾈ') |> equal 'ᾈ'
            int (Char.ToUpperInvariant('ᾈ')) |> equal 8072
            Char.ToUpperInvariant('ᾀ') |> equal 'ᾈ'
            Char.ToUpperInvariant('ᾧ') |> equal 'ᾯ'
            Char.ToUpperInvariant('ᾳ') |> equal 'ᾼ'
            Char.ToUpperInvariant('ῃ') |> equal 'ῌ'
            Char.ToUpperInvariant('ῳ') |> equal 'ῼ'
            Char.ToUpperInvariant('ı') |> equal 'ı'
            Char.ToUpper('ı', CultureInfo.InvariantCulture) |> equal 'ı'

        testCase "Char.ToLowerInvariant keeps a char with no one-char lowercase" <| fun () ->
            Char.ToLowerInvariant('İ') |> equal 'İ'
            int (Char.ToLowerInvariant('İ')) |> equal 304

        testCase "Char.ToString works" <| fun () ->
            Char.ToString('b') |> equal "b"

        testCase "Char.MinValue works" <| fun () ->
            Char.MinValue |> equal '\u0000'

        testCase "Char.MaxValue works" <| fun () ->
            Char.MaxValue |> equal '\uFFFF'

        testCase "Char.ToUpper works with a culture argument" <| fun () ->
            Char.ToUpper('b', CultureInfo.InvariantCulture) |> equal 'B'

        testCase "Char.ToLower works with a culture argument" <| fun () ->
            Char.ToLower('B', CultureInfo.InvariantCulture) |> equal 'b'

        testCase "Char.GetUnicodeCategory works" <| fun () ->
            Char.GetUnicodeCategory('a') |> equal UnicodeCategory.LowercaseLetter
            Char.GetUnicodeCategory('1') |> equal UnicodeCategory.DecimalDigitNumber

        testCase "Char.GetUnicodeCategory with two args works" <| fun () ->
            let str = "Ba6"
            Char.GetUnicodeCategory(str,0) |> int |> equal 0 //UnicodeCategory.UppercaseLetter
            Char.GetUnicodeCategory(str,1) |> int |> equal 1 //UnicodeCategory.LowercaseLetter
            Char.GetUnicodeCategory(str,2) |> int |> equal 8 //UnicodeCategory.DecimalDigitNumber

        testCase "Char.GetUnicodeCategory reads a surrogate pair as one code point" <| fun () ->
            for _ in 1..2 do
                Char.GetUnicodeCategory("\U0001F600", 0) |> equal UnicodeCategory.OtherSymbol
                Char.GetUnicodeCategory("a\U00020000", 1) |> equal UnicodeCategory.OtherLetter
                Char.GetUnicodeCategory("\U00020000", 1) |> equal UnicodeCategory.Surrogate

        testCase "Char.GetUnicodeCategory works for every category" <| fun () ->
            [
                0x00C9, UnicodeCategory.UppercaseLetter
                0x00DF, UnicodeCategory.LowercaseLetter
                0x01C5, UnicodeCategory.TitlecaseLetter
                0x02B0, UnicodeCategory.ModifierLetter
                0x5BB6, UnicodeCategory.OtherLetter
                0x0301, UnicodeCategory.NonSpacingMark
                0x0903, UnicodeCategory.SpacingCombiningMark
                0x20DD, UnicodeCategory.EnclosingMark
                0x0663, UnicodeCategory.DecimalDigitNumber
                0x2160, UnicodeCategory.LetterNumber
                0x00BD, UnicodeCategory.OtherNumber
                0x00A0, UnicodeCategory.SpaceSeparator
                0x2028, UnicodeCategory.LineSeparator
                0x2029, UnicodeCategory.ParagraphSeparator
                0x0085, UnicodeCategory.Control
                0x00AD, UnicodeCategory.Format
                0xD800, UnicodeCategory.Surrogate
                0xE000, UnicodeCategory.PrivateUse
                0x005F, UnicodeCategory.ConnectorPunctuation
                0x2014, UnicodeCategory.DashPunctuation
                0x0028, UnicodeCategory.OpenPunctuation
                0x0029, UnicodeCategory.ClosePunctuation
                0x00AB, UnicodeCategory.InitialQuotePunctuation
                0x00BB, UnicodeCategory.FinalQuotePunctuation
                0x00A7, UnicodeCategory.OtherPunctuation
                0x00D7, UnicodeCategory.MathSymbol
                0x20AC, UnicodeCategory.CurrencySymbol
                0x00B4, UnicodeCategory.ModifierSymbol
                0x00A9, UnicodeCategory.OtherSymbol
                0xFFFF, UnicodeCategory.OtherNotAssigned
            ]
            |> List.iter (fun (code, category) ->
                Char.GetUnicodeCategory(char code) |> equal category
                // The second call can read a cached value
                Char.GetUnicodeCategory(string (char code), 0) |> equal category
            )

        testCase "Char predicates agree with the category of ASCII chars" <| fun () ->
            for code in 0 .. 127 do
                let c = char code
                let category = Char.GetUnicodeCategory c

                let isLetter =
                    category = UnicodeCategory.UppercaseLetter
                    || category = UnicodeCategory.LowercaseLetter

                let isDigit = category = UnicodeCategory.DecimalDigitNumber

                Char.IsLetter c |> equal isLetter
                Char.IsDigit c |> equal isDigit
                Char.IsNumber c |> equal isDigit
                Char.IsLetterOrDigit c |> equal (isLetter || isDigit)
                Char.IsUpper c |> equal (category = UnicodeCategory.UppercaseLetter)
                Char.IsLower c |> equal (category = UnicodeCategory.LowercaseLetter)
                Char.IsControl c |> equal (category = UnicodeCategory.Control)
                Char.IsSeparator c |> equal (category = UnicodeCategory.SpaceSeparator)
                Char.IsWhiteSpace c |> equal (code = 32 || (code >= 9 && code <= 13))

        testCase "Char predicates work with ASCII punctuation and symbols" <| fun () ->
            let select predicate =
                [| for code in 0 .. 127 -> char code |] |> Array.filter predicate |> String

            select Char.IsPunctuation |> equal "!\"#%&'()*,-./:;?@[\\]_{}"
            select Char.IsSymbol |> equal "$+<=>^`|~"

        testCase "Char predicates work outside ASCII" <| fun () ->
            let chars =
                [| 0x80; 0x85; 0xA0; 0xA9; 0xAB; 0xBD; 0xC9; 0xDF; 0x1C5; 0x301; 0x663; 0x2028; 0x2160; 0x20AC; 0x3000; 0x5BB6; 0xD800; 0xFEFF |]

            let select predicate =
                chars |> Array.filter (fun code -> predicate (char code)) |> Array.toList

            select Char.IsControl |> equal [ 0x80; 0x85 ]
            select Char.IsWhiteSpace |> equal [ 0x85; 0xA0; 0x2028; 0x3000 ]
            select Char.IsSeparator |> equal [ 0xA0; 0x2028; 0x3000 ]
            select Char.IsSymbol |> equal [ 0xA9; 0x20AC ]
            select Char.IsPunctuation |> equal [ 0xAB ]
            select Char.IsNumber |> equal [ 0xBD; 0x663; 0x2160 ]
            select Char.IsDigit |> equal [ 0x663 ]
            select Char.IsUpper |> equal [ 0xC9 ]
            select Char.IsLower |> equal [ 0xDF ]
            select Char.IsLetter |> equal [ 0xC9; 0xDF; 0x1C5; 0x5BB6 ]
            select Char.IsLetterOrDigit |> equal [ 0xC9; 0xDF; 0x1C5; 0x663; 0x5BB6 ]

        testCase "Char methods with two args read a surrogate pair as one code point" <| fun () ->
            Char.IsLetter("a\U00020000", 1) |> equal true
            Char.IsLetterOrDigit("\U00020000", 0) |> equal true
            Char.IsUpper("\U0001D400", 0) |> equal true
            Char.IsLower("\U0001D41A", 0) |> equal true
            Char.IsDigit("\U0001D7D8", 0) |> equal true
            Char.IsLetterOrDigit("\U0001D7D8", 0) |> equal true
            Char.IsNumber("\U00010107", 0) |> equal true
            Char.IsPunctuation("\U00010100", 0) |> equal true
            Char.IsSymbol("\U0001F600", 0) |> equal true
            Char.IsControl("\U0001F600", 0) |> equal false
            Char.IsSeparator("\U0001F600", 0) |> equal false
            Char.IsWhiteSpace("\U0001F600", 0) |> equal false
            Char.GetUnicodeCategory("\U00020000", 0) |> equal UnicodeCategory.OtherLetter
            Char.GetUnicodeCategory("\U0001F600", 0) |> equal UnicodeCategory.OtherSymbol

        testCase "Half a surrogate pair works as a literal" <| fun () ->
            let isHighSurrogate c = c >= '\uD800' && c <= '\uDBFF'
            let isLowSurrogate c = c >= '\uDC00' && c <= '\uDFFF'
            let str = "a😀"
            str |> Seq.map isHighSurrogate |> Seq.toList |> equal [ false; true; false ]
            str |> Seq.map isLowSurrogate |> Seq.toList |> equal [ false; false; true ]
            int '\uD83D' |> equal 0xD83D
            System.String([| '\uD83D'; '\uDE00' |]) |> equal "😀"

        testCase "Char methods with two args read half a surrogate pair as a surrogate" <| fun () ->
            let pair = "\U00020000"
            Char.IsLetter(pair, 1) |> equal false
            Char.GetUnicodeCategory(pair, 1) |> equal UnicodeCategory.Surrogate
            Char.IsLetter(pair.Substring(0, 1), 0) |> equal false
            Char.GetUnicodeCategory(pair.[0]) |> equal UnicodeCategory.Surrogate

        testCase "Char methods with two args fail when the index is out of range" <| fun () ->
            throwsAnyError (fun () -> Char.IsLetter("a", 1))
            throwsAnyError (fun () -> Char.IsLetter("a", -1))
            throwsAnyError (fun () -> Char.IsDigit("", 0))
            throwsAnyError (fun () -> Char.GetUnicodeCategory("a", 1))

        testCase "Char.IsControl works" <| fun () ->
            Char.IsControl('a') |> equal false
            Char.IsControl('\u0000') |> equal true
            Char.IsControl('\u001F') |> equal true
            Char.IsControl('\u007F') |> equal true
            Char.IsControl('\u009F') |> equal true

        testCase "Char.IsControl with two args works" <| fun () ->
            let str = "a\u0001\u0002\u0003"
            Char.IsControl(str,0) |> equal false
            Char.IsControl(str,1) |> equal true
            Char.IsControl(str,2) |> equal true
            Char.IsControl(str,3) |> equal true

        testCase "Char.IsLetter works" <| fun () ->
            Char.IsLetter('a') |> equal true
            Char.IsLetter('1') |> equal false
            Char.IsLetter('β') |> equal true
            Char.IsLetter('家') |> equal true
            Char.IsLetter('“') |> equal false
            Char.IsLetter('”') |> equal false

        testCase "Char.IsLetter with two args works" <| fun () ->
            let str = "al1"
            Char.IsLetter(str,0) |> equal true
            Char.IsLetter(str,2) |> equal false

        testCase "Char.IsDigit works" <| fun () ->
            Char.IsDigit('a') |> equal false
            Char.IsDigit('1') |> equal true

        testCase "Char.IsDigit with two args works" <| fun () ->
            let str = "ba6"
            Char.IsDigit(str,0) |> equal false
            Char.IsDigit(str,2) |> equal true

        testCase "Char.IsLetterOrDigit works" <| fun () ->
            Char.IsLetterOrDigit('a') |> equal true
            Char.IsLetterOrDigit('1') |> equal true
            Char.IsLetterOrDigit('β') |> equal true
            Char.IsLetterOrDigit('-') |> equal false

        testCase "Char.IsLetterOrDigit with two args works" <| fun () ->
            let str = "x-6"
            Char.IsLetterOrDigit(str,0) |> equal true
            Char.IsLetterOrDigit(str,1) |> equal false
            Char.IsLetterOrDigit(str,2) |> equal true

        testCase "Char.IsUpper works" <| fun () ->
            Char.IsUpper('A') |> equal true
            Char.IsUpper('b') |> equal false
            Char.IsUpper('2') |> equal false

        testCase "Char.IsUpper with two args works" <| fun () ->
            let str = "Ab2"
            Char.IsUpper(str,0) |> equal true
            Char.IsUpper(str,1) |> equal false

        testCase "Char.IsLower works" <| fun () ->
            Char.IsLower('A') |> equal false
            Char.IsLower('b') |> equal true
            Char.IsLower('2') |> equal false

        testCase "Char.IsLower with two args works" <| fun () ->
            let str = "Ab2"
            Char.IsLower(str,0) |> equal false
            Char.IsLower(str,1) |> equal true

        testCase "Char.IsNumber works" <| fun () ->
            Char.IsNumber('a') |> equal false
            Char.IsNumber('1') |> equal true

        testCase "Char.IsNumber with two args works" <| fun () ->
            let str = "ba6"
            Char.IsNumber(str,0) |> equal false
            Char.IsNumber(str,2) |> equal true

        testCase "Char.IsPunctuation works" <| fun () ->
            Char.IsPunctuation('a') |> equal false
            Char.IsPunctuation('.') |> equal true

        testCase "Char.IsPunctuation with two args works" <| fun () ->
            let str = "ba,"
            Char.IsPunctuation(str,0) |> equal false
            Char.IsPunctuation(str,2) |> equal true

        testCase "Char.IsSeparator works" <| fun () ->
            Char.IsSeparator('a') |> equal false
            Char.IsSeparator(' ') |> equal true

        testCase "Char.IsSeparator with two args works" <| fun () ->
            let str = "ba "
            Char.IsSeparator(str,0) |> equal false
            Char.IsSeparator(str,2) |> equal true

        testCase "Char.IsSymbol works" <| fun () ->
            Char.IsSymbol('a') |> equal false
            Char.IsSymbol('+') |> equal true

        testCase "Char.IsSymbol with two args works" <| fun () ->
            let str = "ba+"
            Char.IsSymbol(str,0) |> equal false
            Char.IsSymbol(str,2) |> equal true

        testCase "Char.IsWhitespace works" <| fun () ->
            Char.IsWhiteSpace(' ') |> equal true
            Char.IsWhiteSpace('\n') |> equal true
            Char.IsWhiteSpace('\t') |> equal true
            Char.IsWhiteSpace('\009') |> equal true
            Char.IsWhiteSpace('\013') |> equal true
            Char.IsWhiteSpace('\133') |> equal true
            Char.IsWhiteSpace('\160') |> equal true
            Char.IsWhiteSpace('-') |> equal false

        testCase "Char.IsWhitespace works with two args" <| fun () ->
            let input = " \r"
            Char.IsWhiteSpace(input, 0) |> equal true
            Char.IsWhiteSpace(input, 1) |> equal true

        testCase "Char.IsAscii works" <| fun () ->
            Char.IsAscii('a') |> equal true
            Char.IsAscii('\u007F') |> equal true
            Char.IsAscii('\u0080') |> equal false
            Char.IsAscii('é') |> equal false
            Char.IsAscii("abc".[0]) |> equal true
            Char.IsAscii("é".[0]) |> equal false

        testCase "Char.IsAsciiDigit works" <| fun () ->
            Char.IsAsciiDigit('5') |> equal true
            Char.IsAsciiDigit('a') |> equal false
            Char.IsAsciiDigit('٠') |> equal false
            Char.IsAsciiDigit('²') |> equal false
            Char.IsAsciiDigit("a5".[1]) |> equal true
            Char.IsAsciiDigit("a5".[0]) |> equal false

        testCase "Char.IsAsciiLetterLower works" <| fun () ->
            Char.IsAsciiLetterLower('a') |> equal true
            Char.IsAsciiLetterLower('z') |> equal true
            Char.IsAsciiLetterLower('A') |> equal false
            Char.IsAsciiLetterLower('5') |> equal false
            Char.IsAsciiLetterLower("aZ".[0]) |> equal true
            Char.IsAsciiLetterLower("aZ".[1]) |> equal false

        testCase "Char.IsAsciiLetterUpper works" <| fun () ->
            Char.IsAsciiLetterUpper('A') |> equal true
            Char.IsAsciiLetterUpper('Z') |> equal true
            Char.IsAsciiLetterUpper('a') |> equal false
            Char.IsAsciiLetterUpper("aZ".[1]) |> equal true
            Char.IsAsciiLetterUpper("aZ".[0]) |> equal false

        testCase "Char.IsAsciiLetter works" <| fun () ->
            Char.IsAsciiLetter('a') |> equal true
            Char.IsAsciiLetter('Z') |> equal true
            Char.IsAsciiLetter('5') |> equal false
            Char.IsAsciiLetter('é') |> equal false
            Char.IsAsciiLetter("a1".[0]) |> equal true
            Char.IsAsciiLetter("a1".[1]) |> equal false

        testCase "Char.IsAsciiLetterOrDigit works" <| fun () ->
            Char.IsAsciiLetterOrDigit('a') |> equal true
            Char.IsAsciiLetterOrDigit('9') |> equal true
            Char.IsAsciiLetterOrDigit('-') |> equal false
            Char.IsAsciiLetterOrDigit('é') |> equal false
            Char.IsAsciiLetterOrDigit("a9".[1]) |> equal true
            Char.IsAsciiLetterOrDigit("-a".[0]) |> equal false

        testCase "Char.IsAsciiHexDigitLower works" <| fun () ->
            Char.IsAsciiHexDigitLower('f') |> equal true
            Char.IsAsciiHexDigitLower('9') |> equal true
            Char.IsAsciiHexDigitLower('F') |> equal false
            Char.IsAsciiHexDigitLower('g') |> equal false
            Char.IsAsciiHexDigitLower("fF".[0]) |> equal true
            Char.IsAsciiHexDigitLower("fF".[1]) |> equal false

        testCase "Char.IsAsciiHexDigitUpper works" <| fun () ->
            Char.IsAsciiHexDigitUpper('F') |> equal true
            Char.IsAsciiHexDigitUpper('9') |> equal true
            Char.IsAsciiHexDigitUpper('f') |> equal false
            Char.IsAsciiHexDigitUpper('g') |> equal false
            Char.IsAsciiHexDigitUpper("fF".[1]) |> equal true
            Char.IsAsciiHexDigitUpper("fF".[0]) |> equal false

        testCase "Char.IsAsciiHexDigit works" <| fun () ->
            Char.IsAsciiHexDigit('f') |> equal true
            Char.IsAsciiHexDigit('F') |> equal true
            Char.IsAsciiHexDigit('9') |> equal true
            Char.IsAsciiHexDigit('g') |> equal false
            Char.IsAsciiHexDigit("g9".[1]) |> equal true
            Char.IsAsciiHexDigit("g9".[0]) |> equal false

        testCase "Char.IsHighSurrogate works" <| fun () ->
            Char.IsHighSurrogate('a') |> equal false
            Char.IsHighSurrogate("\U00010F00".[0]) |> equal true

        testCase "Char.IsHighSurrogate with two args works" <| fun () ->
            let str = "a\U00010F00z"
            Char.IsHighSurrogate(str,0) |> equal false
            Char.IsHighSurrogate(str,1) |> equal true
            Char.IsHighSurrogate(str,2) |> equal false
            Char.IsHighSurrogate(str,3) |> equal false

        testCase "Char.IsLowSurrogate works" <| fun () ->
            Char.IsLowSurrogate('a') |> equal false
            Char.IsLowSurrogate("\U00010F00".[1]) |> equal true

        testCase "Char.IsLowSurrogate with two args works" <| fun () ->
            let str = "a\U00010F00z"
            Char.IsLowSurrogate(str,0) |> equal false
            Char.IsLowSurrogate(str,1) |> equal false
            Char.IsLowSurrogate(str,2) |> equal true
            Char.IsLowSurrogate(str,3) |> equal false

        testCase "Char.IsSurrogate works" <| fun () ->
            Char.IsSurrogate('a') |> equal false
            Char.IsSurrogate("\U00010F00".[1]) |> equal true

        testCase "Char.IsSurrogate with two args works" <| fun () ->
            let str = "a\U00010F00z"
            Char.IsSurrogate(str,0) |> equal false
            Char.IsSurrogate(str,1) |> equal true
            Char.IsSurrogate(str,2) |> equal true
            Char.IsSurrogate(str,3) |> equal false

        testCase "Char.IsSurrogatePair works" <| fun () ->
            Char.IsSurrogatePair('a', 'b') |> equal false
            Char.IsSurrogatePair("\U00010F00".[0], "\U00010F00".[1]) |> equal true

        testCase "Char.IsSurrogatePair with two args works" <| fun () ->
            let str = "a\U00010F00z"
            Char.IsSurrogatePair(str,0) |> equal false
            Char.IsSurrogatePair(str,1) |> equal true
            Char.IsSurrogatePair(str,2) |> equal false

        testCase "Char.IsSurrogatePair at the end of a string works" <| fun () ->
            Char.IsSurrogatePair("\U00010F00", 0) |> equal true
            Char.IsSurrogatePair("a\U00010F00", 1) |> equal true
            Char.IsSurrogatePair("a\U00010F00", 2) |> equal false
            Char.IsSurrogatePair("a", 0) |> equal false

        testCase "Char.IsBetween works" <| fun () ->
            Char.IsBetween('b', 'a', 'c') |> equal true
            Char.IsBetween('a', 'a', 'c') |> equal true
            Char.IsBetween('c', 'a', 'c') |> equal true
            Char.IsBetween('d', 'a', 'c') |> equal false
            Char.IsBetween('`', 'a', 'c') |> equal false

        testCase "Char.GetNumericValue works" <| fun () ->
            Char.GetNumericValue('5') |> equal 5.
            Char.GetNumericValue('½') |> equal 0.5
            Char.GetNumericValue('Ⅰ') |> equal 1.
            Char.GetNumericValue('٠') |> equal 0.
            Char.GetNumericValue('a') |> equal -1.
            Char.GetNumericValue("a5", 1) |> equal 5.
            Char.GetNumericValue("5a", 0) |> equal 5.
            Char.GetNumericValue("\U0001F600", 0) |> equal -1.
            throwsAnyError (fun () -> Char.GetNumericValue("a", 1))

        testCase "Char.ConvertFromUtf32 works" <| fun () ->
            Char.ConvertFromUtf32 65 |> equal "A"
            Char.ConvertFromUtf32 0x1F600 |> equal "\U0001F600"
            Char.ConvertFromUtf32 0 |> equal "\u0000"
            Char.ConvertFromUtf32 0x10FFFF |> equal "\U0010FFFF"
            throwsAnyError (fun () -> Char.ConvertFromUtf32 0xD800)
            throwsAnyError (fun () -> Char.ConvertFromUtf32 -1)
            throwsAnyError (fun () -> Char.ConvertFromUtf32 0x110000)

        testCase "Char.ConvertToUtf32 works" <| fun () ->
            Char.ConvertToUtf32("\U0001F600".[0], "\U0001F600".[1]) |> equal 128512
            Char.ConvertToUtf32("\U0001F600", 0) |> equal 128512
            Char.ConvertToUtf32("A", 0) |> equal 65
            throwsAnyError (fun () -> Char.ConvertToUtf32('a', 'b'))
            throwsAnyError (fun () -> Char.ConvertToUtf32("\U0001F600".[1], "\U0001F600".[0]))

        testCase "Char.Parse works" <| fun () ->
            equal 'A' (Char.Parse "A")

        testCase "Char.Parse fails with empty string" <| fun () ->
            throwsAnyError (fun () -> Char.Parse "")

        testCase "Char.Parse fails with longer string" <| fun () ->
            throwsAnyError (fun () -> Char.Parse "AA")

        testCase "Char.Parse fails with null" <| fun () ->
            throwsAnyError (fun () -> Char.Parse null)

        testCase "Char.TryParse works" <| fun () ->
            Char.TryParse "A" |> equal (true, 'A')
            Char.TryParse "" |> equal (false, '\u0000')
            Char.TryParse "AA" |> equal (false, '\u0000')

        testCase "Char.CompareTo works" <| fun () ->
            ('a'.CompareTo('b') < 0) |> equal true
            ('b'.CompareTo('a') > 0) |> equal true
            ('a'.CompareTo('a') = 0) |> equal true

        testCase "Char.Equals works" <| fun () ->
            Char.Equals('a', 'a') |> equal true
            Char.Equals('a', 'b') |> equal false
            ('a'.Equals('a' |> box)) |> equal true
            ('a'.Equals('b' |> box)) |> equal false

        // testCase "Char.GetHashCode works" <| fun () ->
        //     'a'.GetHashCode() |> equal 6357089
        //     '\u0000'.GetHashCode() |> equal 0

        testCase "Char addition works" <| fun _ ->
            'A' + 'B' |> int |> equal 131
            'A' + char 7 |> int |> equal 72

        // testCase "Char subtraction works" <| fun _ ->
        //     'B' - 'A' |> int |> equal 1
        //     char 9 - char 7 |> int |> equal 2

        testCase "Adding char converted to string works" <| fun _ -> // See #2832
            let formatAmountNumber (d:decimal) =
                let rounded = Math.Round(d,2)
                if rounded = 0.M then "0,00" else
                let number = if rounded < 0.M then ceil rounded else floor rounded
                let decimalPart = abs(rounded - number)
                let negative = d < 0.M
                let number = string (abs number)
                let mutable s = (sprintf "%.2f" decimalPart).Replace("0.",",")
                for i in 0..number.Length-1 do
                    if i > 0 && i % 3 = 0 then
                        s <- "." + s
                    let char = number.[number.Length-1-i]
                    s <- char.ToString() + s
                if negative then "-" + s else s

            formatAmountNumber 50.M |> equal "50,00"
    ]