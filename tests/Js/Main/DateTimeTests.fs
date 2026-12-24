module Fable.Tests.DateTime

open System
open Util
open Util.Testing
open Fable.Tests
open System.Globalization

let toSigFigs nSigFigs x =
    let absX = abs x
    let digitsToStartOfNumber = floor(log10 absX) + 1. // x > 0 => +ve | x < 0 => -ve
    let digitsToAdjustNumberBy = int digitsToStartOfNumber - nSigFigs
    let scale = pown 10. digitsToAdjustNumberBy
    round(x / scale) * scale

let thatYearSeconds (dt: DateTime) =
    (dt - DateTime(dt.Year, 1, 1, 0, 0, 0, DateTimeKind.Utc)).TotalSeconds

let thatYearMilliseconds (dt: DateTime) =
    (dt - DateTime(dt.Year, 1, 1, 0, 0, 0, DateTimeKind.Utc)).TotalMilliseconds

let waitUntil (timeoutMs: int) (condition: unit -> bool) =
    let rec loop remaining =
        async {
            if not (condition ()) && remaining > 0 then
                do! Async.Sleep 10
                return! loop (remaining - 10)
        }

    loop timeoutMs

let tests =
  testList "DateTime" [
    testCase "DateTime.ToString with custom format works" <| fun () ->
        DateTime(2014, 7, 1, 16, 37, 1, 2).ToString("r d", CultureInfo.InvariantCulture)
        |> equal "r 1"
        DateTime(2014, 7, 13, 16, 37, 1, 2).ToString("r d", CultureInfo.InvariantCulture)
        |> equal "r 13"

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r dd", CultureInfo.InvariantCulture)
        |> equal "r 01"
        DateTime(2014, 7, 21, 16, 37, 0).ToString("r dd", CultureInfo.InvariantCulture)
        |> equal "r 21"

        DateTime(2014, 7, 7, 16, 37, 0).ToString("r ddd", CultureInfo.InvariantCulture)
        |> equal "r Mon"
        DateTime(2014, 7, 8, 16, 37, 0).ToString("r ddd", CultureInfo.InvariantCulture)
        |> equal "r Tue"
        DateTime(2014, 7, 9, 16, 37, 0).ToString("r ddd", CultureInfo.InvariantCulture)
        |> equal "r Wed"
        DateTime(2014, 7, 10, 16, 37, 0).ToString("r ddd", CultureInfo.InvariantCulture)
        |> equal "r Thu"
        DateTime(2014, 7, 11, 16, 37, 0).ToString("r ddd", CultureInfo.InvariantCulture)
        |> equal "r Fri"
        DateTime(2014, 7, 12, 16, 37, 0).ToString("r ddd", CultureInfo.InvariantCulture)
        |> equal "r Sat"
        DateTime(2014, 7, 13, 16, 37, 0).ToString("r ddd", CultureInfo.InvariantCulture)
        |> equal "r Sun"

        DateTime(2014, 7, 7, 16, 37, 0).ToString("r dddd", CultureInfo.InvariantCulture)
        |> equal "r Monday"
        DateTime(2014, 7, 8, 16, 37, 0).ToString("r dddd", CultureInfo.InvariantCulture)
        |> equal "r Tuesday"
        DateTime(2014, 7, 9, 16, 37, 0).ToString("r dddd", CultureInfo.InvariantCulture)
        |> equal "r Wednesday"
        DateTime(2014, 7, 10, 16, 37, 0).ToString("r dddd", CultureInfo.InvariantCulture)
        |> equal "r Thursday"
        DateTime(2014, 7, 11, 16, 37, 0).ToString("r dddd", CultureInfo.InvariantCulture)
        |> equal "r Friday"
        DateTime(2014, 7, 12, 16, 37, 0).ToString("r dddd", CultureInfo.InvariantCulture)
        |> equal "r Saturday"
        DateTime(2014, 7, 13, 16, 37, 0).ToString("r dddd", CultureInfo.InvariantCulture)
        |> equal "r Sunday"

        DateTime.Parse("2009-06-15T13:45:30.6175425").ToString("r f", CultureInfo.InvariantCulture)
        |> equal "r 6"
        DateTime.Parse("2009-06-15T13:45:30.05").ToString("r f", CultureInfo.InvariantCulture)
        |> equal "r 0"
        DateTime.Parse("2009-06-15T13:45:30.6175425").ToString("r ff", CultureInfo.InvariantCulture)
        |> equal "r 61"
        DateTime.Parse("2009-06-15T13:45:30.0050000").ToString("r ff", CultureInfo.InvariantCulture)
        |> equal "r 00"
        DateTime.Parse("2009-06-15T13:45:30.6175425").ToString("r fff", CultureInfo.InvariantCulture)
        |> equal "r 617"
        DateTime.Parse("2009-06-15T13:45:30.0005000").ToString("r fff", CultureInfo.InvariantCulture)
        |> equal "r 000"
        // JavaScript Date only support precision to the millisecond so we fill with 0
        DateTime.Parse("2009-06-15T13:45:30.617").ToString("r ffff", CultureInfo.InvariantCulture)
        |> equal "r 6170"
        DateTime.Parse("2009-06-15T13:45:30.000").ToString("r ffff", CultureInfo.InvariantCulture)
        |> equal "r 0000"
        DateTime.Parse("2009-06-15T13:45:30.617").ToString("r fffff", CultureInfo.InvariantCulture)
        |> equal "r 61700"
        DateTime.Parse("2009-06-15T13:45:30.000").ToString("r fffff", CultureInfo.InvariantCulture)
        |> equal "r 00000"
        DateTime.Parse("2009-06-15T13:45:30.617").ToString("r ffffff", CultureInfo.InvariantCulture)
        |> equal "r 617000"
        DateTime.Parse("2009-06-15T13:45:30.000").ToString("r ffffff", CultureInfo.InvariantCulture)
        |> equal "r 000000"
        DateTime.Parse("2009-06-15T13:45:30.617").ToString("r fffffff", CultureInfo.InvariantCulture)
        |> equal "r 6170000"

        DateTime.Parse("2009-06-15T13:45:30.6175425").ToString("r F", CultureInfo.InvariantCulture)
        |> equal "r 6"
        DateTime.Parse("2009-06-15T13:45:30.05").ToString("r F", CultureInfo.InvariantCulture)
        |> equal "r "
        DateTime.Parse("2009-06-15T13:45:30.6175425").ToString("r FF", CultureInfo.InvariantCulture)
        |> equal "r 61"
        DateTime.Parse("2009-06-15T13:45:30.0050000").ToString("r FF", CultureInfo.InvariantCulture)
        |> equal "r "
        DateTime.Parse("2009-06-15T13:45:30.6175425").ToString("r FFF", CultureInfo.InvariantCulture)
        |> equal "r 617"
        DateTime.Parse("2009-06-15T13:45:30.0005000").ToString("r FFF", CultureInfo.InvariantCulture)
        |> equal "r "
        // JavaScript Date only support precision to the millisecond so we fill with 0
        DateTime.Parse("2009-06-15T13:45:30.617").ToString("r FFFF", CultureInfo.InvariantCulture)
        |> equal "r 617"
        DateTime.Parse("2009-06-15T13:45:30.000").ToString("r FFFF", CultureInfo.InvariantCulture)
        |> equal "r "
        DateTime.Parse("2009-06-15T13:45:30.617").ToString("r FFFFF", CultureInfo.InvariantCulture)
        |> equal "r 617"
        DateTime.Parse("2009-06-15T13:45:30.000").ToString("r FFFFF", CultureInfo.InvariantCulture)
        |> equal "r "
        DateTime.Parse("2009-06-15T13:45:30.061").ToString("r FFFFFF", CultureInfo.InvariantCulture)
        |> equal "r 061"
        DateTime.Parse("2009-06-15T13:45:30.000").ToString("r FFFFFF", CultureInfo.InvariantCulture)
        |> equal "r "
        DateTime.Parse("2009-06-15T13:45:30.617").ToString("r FFFFFFF", CultureInfo.InvariantCulture)
        |> equal "r 617"
        DateTime.Parse("2009-06-15T13:45:30.000").ToString("r FFFFFFF", CultureInfo.InvariantCulture)
        |> equal "r "

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r g", CultureInfo.InvariantCulture)
        |> equal "r A.D."

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r gg", CultureInfo.InvariantCulture)
        |> equal "r A.D."

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r h", CultureInfo.InvariantCulture)
        |> equal "r 4"
        DateTime(2014, 7, 1, 4, 37, 0).ToString("r h", CultureInfo.InvariantCulture)
        |> equal "r 4"
        // Test edge case where hour is 12
        DateTime(2014, 7, 1, 0, 0, 0).ToString("r h", CultureInfo.InvariantCulture)
        |> equal "r 12"
        DateTime(2014, 7, 1, 12, 0, 0).ToString("r h", CultureInfo.InvariantCulture)
        |> equal "r 12"

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r hh", CultureInfo.InvariantCulture)
        |> equal "r 04"
        DateTime(2014, 7, 1, 4, 37, 0).ToString("r hh", CultureInfo.InvariantCulture)
        |> equal "r 04"
        // Test edge case where hour is 12
        DateTime(2014, 7, 1, 0, 0, 0).ToString("r hh", CultureInfo.InvariantCulture)
        |> equal "r 12"
        DateTime(2014, 7, 1, 12, 0, 0).ToString("r hh", CultureInfo.InvariantCulture)
        |> equal "r 12"

        DateTime(2014, 7, 1, 4, 37, 0).ToString("r H", CultureInfo.InvariantCulture)
        |> equal "r 4"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r H", CultureInfo.InvariantCulture)
        |> equal "r 16"

        DateTime(2014, 7, 1, 4, 37, 0).ToString("r HH", CultureInfo.InvariantCulture)
        |> equal "r 04"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r HH", CultureInfo.InvariantCulture)
        |> equal "r 16"

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r K", CultureInfo.InvariantCulture)
        |> equal "r "
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r K", CultureInfo.InvariantCulture)
        |> equal "r Z"

        // // Timezone dependent (test is configured for Europe/Paris timezone)
        // DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Local).ToString("r K", CultureInfo.InvariantCulture)
        // |> equal "r +02:00"

        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Unspecified).ToString("r K", CultureInfo.InvariantCulture)
        |> equal "r "

        DateTime(2014, 7, 1, 16, 3, 0).ToString("r m", CultureInfo.InvariantCulture)
        |> equal "r 3"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r m", CultureInfo.InvariantCulture)
        |> equal "r 37"

        DateTime(2014, 7, 1, 16, 3, 0).ToString("r mm", CultureInfo.InvariantCulture)
        |> equal "r 03"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r mm", CultureInfo.InvariantCulture)
        |> equal "r 37"

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r M", CultureInfo.InvariantCulture)
        |> equal "r 7"
        DateTime(2014, 11, 1, 16, 37, 0).ToString("r M", CultureInfo.InvariantCulture)
        |> equal "r 11"

        DateTime(2014, 7, 1, 16, 37, 0).ToString("r MM", CultureInfo.InvariantCulture)
        |> equal "r 07"
        DateTime(2014, 11, 1, 16, 37, 0).ToString("r MM", CultureInfo.InvariantCulture)
        |> equal "r 11"

        DateTime(2014, 1, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Jan"
        DateTime(2014, 2, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Feb"
        DateTime(2014, 3, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Mar"
        DateTime(2014, 4, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Apr"
        DateTime(2014, 5, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r May"
        DateTime(2014, 6, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Jun"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Jul"
        DateTime(2014, 8, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Aug"
        DateTime(2014, 9, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Sep"
        DateTime(2014, 10, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Oct"
        DateTime(2014, 11, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Nov"
        DateTime(2014, 12, 1, 16, 37, 0).ToString("r MMM", CultureInfo.InvariantCulture)
        |> equal "r Dec"

        DateTime(2014, 1, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r January"
        DateTime(2014, 2, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r February"
        DateTime(2014, 3, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r March"
        DateTime(2014, 4, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r April"
        DateTime(2014, 5, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r May"
        DateTime(2014, 6, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r June"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r July"
        DateTime(2014, 8, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r August"
        DateTime(2014, 9, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r September"
        DateTime(2014, 10, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r October"
        DateTime(2014, 11, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r November"
        DateTime(2014, 12, 1, 16, 37, 0).ToString("r MMMM", CultureInfo.InvariantCulture)
        |> equal "r December"

        DateTime(2014, 7, 1, 16, 37, 3).ToString("r s", CultureInfo.InvariantCulture)
        |> equal "r 3"
        DateTime(2014, 7, 1, 16, 37, 31).ToString("r s", CultureInfo.InvariantCulture)
        |> equal "r 31"

        DateTime(2014, 7, 1, 16, 37, 3).ToString("r ss", CultureInfo.InvariantCulture)
        |> equal "r 03"
        DateTime(2014, 7, 1, 16, 37, 31).ToString("r ss", CultureInfo.InvariantCulture)
        |> equal "r 31"

        DateTime(2014, 7, 1, 1, 37, 0).ToString("r t", CultureInfo.InvariantCulture)
        |> equal "r A"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r t", CultureInfo.InvariantCulture)
        |> equal "r P"
        DateTime(2014, 7, 1, 1, 37, 0).ToString("r tt", CultureInfo.InvariantCulture)
        |> equal "r AM"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r tt", CultureInfo.InvariantCulture)
        |> equal "r PM"

        DateTime(1,1,1).ToString("r y", CultureInfo.InvariantCulture)
        |> equal "r 1"
        DateTime(0900,1,1).ToString("r y", CultureInfo.InvariantCulture)
        |> equal "r 0"
        DateTime(1900,1,1).ToString("r y", CultureInfo.InvariantCulture)
        |> equal "r 0"
        DateTime(2009,1,1).ToString("r y", CultureInfo.InvariantCulture)
        |> equal "r 9"
        DateTime(2019,1,1).ToString("r y", CultureInfo.InvariantCulture)
        |> equal "r 19"

        DateTime(1,1,1).ToString("r yy", CultureInfo.InvariantCulture)
        |> equal "r 01"
        DateTime(0900,1,1).ToString("r yy", CultureInfo.InvariantCulture)
        |> equal "r 00"
        DateTime(1900,1,1).ToString("r yy", CultureInfo.InvariantCulture)
        |> equal "r 00"
        DateTime(2009,1,1).ToString("r yy", CultureInfo.InvariantCulture)
        |> equal "r 09"
        DateTime(2019,1,1).ToString("r yy", CultureInfo.InvariantCulture)
        |> equal "r 19"

        DateTime(1,1,1).ToString("r yyy", CultureInfo.InvariantCulture)
        |> equal "r 001"
        DateTime(0900,1,1).ToString("r yyy", CultureInfo.InvariantCulture)
        |> equal "r 900"
        DateTime(1900,1,1).ToString("r yyy", CultureInfo.InvariantCulture)
        |> equal "r 1900"
        DateTime(2009,1,1).ToString("r yyy", CultureInfo.InvariantCulture)
        |> equal "r 2009"
        DateTime(2019,1,1).ToString("r yyy", CultureInfo.InvariantCulture)
        |> equal "r 2019"

        DateTime(1,1,1).ToString("r yyyy", CultureInfo.InvariantCulture)
        |> equal "r 0001"
        DateTime(0900,1,1).ToString("r yyyy", CultureInfo.InvariantCulture)
        |> equal "r 0900"
        DateTime(1900,1,1).ToString("r yyyy", CultureInfo.InvariantCulture)
        |> equal "r 1900"
        DateTime(2009,1,1).ToString("r yyyy", CultureInfo.InvariantCulture)
        |> equal "r 2009"
        DateTime(2019,1,1).ToString("r yyyy", CultureInfo.InvariantCulture)
        |> equal "r 2019"


        DateTime(1,1,1).ToString("r yyyyy", CultureInfo.InvariantCulture)
        |> equal "r 00001"
        DateTime(0900,1,1).ToString("r yyyyy", CultureInfo.InvariantCulture)
        |> equal "r 00900"
        DateTime(1900,1,1).ToString("r yyyyy", CultureInfo.InvariantCulture)
        |> equal "r 01900"
        DateTime(2009,1,1).ToString("r yyyyy", CultureInfo.InvariantCulture)
        |> equal "r 02009"
        DateTime(2019,1,1).ToString("r yyyyy", CultureInfo.InvariantCulture)
        |> equal "r 02019"


        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r z", CultureInfo.InvariantCulture)
        |> equal "r +0"

        // Timezone dependent (test is configured for Europe/Paris timezone)
        // DateTime(2014, 7, 1, 16, 37, 0).ToString("r z", CultureInfo.InvariantCulture)
        // |> equal "r +2"
        // DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Local).ToString("r z", CultureInfo.InvariantCulture)
        // |> equal "r +2"


        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r zz", CultureInfo.InvariantCulture)
        |> equal "r +00"
        // Timezone dependent (test is configured for Europe/Paris timezone)
        // DateTime(2014, 7, 1, 16, 37, 0).ToString("r zz", CultureInfo.InvariantCulture)
        // |> equal "r +02"
        // DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Local).ToString("r zz", CultureInfo.InvariantCulture)
        // |> equal "r +02"

        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r zzz", CultureInfo.InvariantCulture)
        |> equal "r +00:00"
        // Timezone dependent (test is configured for Europe/Paris timezone)
        // DateTime(2014, 7, 1, 16, 37, 0).ToString("r zzz", CultureInfo.InvariantCulture)
        // |> equal "r +02:00"
        // DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Local).ToString("r zzz", CultureInfo.InvariantCulture)
        // |> equal "r +02:00"

        // Time separator
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r :", CultureInfo.InvariantCulture)
        |> equal "r :"

        // Date separator
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r /", CultureInfo.InvariantCulture)
        |> equal "r /"

        // String quotation
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r \"hh\" h", CultureInfo.InvariantCulture)
        |> equal "r hh 4"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r 'hh' h", CultureInfo.InvariantCulture)
        |> equal "r hh 4"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r \'hh\'", CultureInfo.InvariantCulture)
        |> equal "r hh"

        // Format character
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r %h", CultureInfo.InvariantCulture)
        |> equal "r 4"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r %hh", CultureInfo.InvariantCulture)
        |> equal "r 44"

        // Escape character
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r \zz", CultureInfo.InvariantCulture)
        |> equal "r z+0"
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r \\zz", CultureInfo.InvariantCulture)
        |> equal "r z+0"
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r \\\zz", CultureInfo.InvariantCulture)
        |> equal "r \+00"
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("r \\z\\z", CultureInfo.InvariantCulture)
        |> equal "r zz"

        // Escape character with verbatim string
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("""r \zz""", CultureInfo.InvariantCulture)
        |> equal "r z+0"
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("""r \\zz""", CultureInfo.InvariantCulture)
        |> equal "r \+00"
        DateTime(2014, 7, 1, 16, 37, 0, DateTimeKind.Utc).ToString("""r \\\zz""", CultureInfo.InvariantCulture)
        |> equal "r \z+0"

        // The tests below are for testing the behaviour when going outside
        // of the standard token ranges.
        // For example, the known tokens range for 'H' are "H", "HH", so
        // we want to test what happens when we do "HHH" or "HHHH" or "HHHHH"
        // In general, the tests below check what happens when right outside of the known
        // token ranges and in another exagerated case

        DateTime(2014, 7, 13, 16, 37, 0).ToString("r dddd dddddd", CultureInfo.InvariantCulture)
        |> equal "r Sunday Sunday"

        throwsAnyError (fun _ ->
            DateTime(2014, 7, 13, 16, 37, 0).ToString("r ffffffff", CultureInfo.InvariantCulture)
        )

        throwsAnyError (fun _ ->
            DateTime(2014, 7, 13, 16, 37, 0).ToString("r FFFFFFFFF", CultureInfo.InvariantCulture)
        )

        DateTime(2014, 7, 1, 12, 0, 0).ToString("r ggg ggggg", CultureInfo.InvariantCulture)
        |> equal "r A.D. A.D."

        DateTime(2014, 7, 1, 12, 0, 0).ToString("r hhh hhhhh", CultureInfo.InvariantCulture)
        |> equal "r 12 12"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r HHH HHHHHHHH", CultureInfo.InvariantCulture)
        |> equal "r 16 16"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r KK KKK")
        |> equal "r  "
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r mmm mmmm", CultureInfo.InvariantCulture)
        |> equal "r 37 37"
        DateTime(2014, 12, 1, 16, 37, 0).ToString("r MMMMM MMMMMMMMM", CultureInfo.InvariantCulture)
        |> equal "r December December"
        DateTime(2014, 7, 1, 16, 37, 31).ToString("r sss ssssss", CultureInfo.InvariantCulture)
        |> equal "r 31 31"
        DateTime(2014, 7, 1, 16, 37, 0).ToString("r ttt ttttttt", CultureInfo.InvariantCulture)
        |> equal "r PM PM"
        DateTime(2019,1,1).ToString("r yyyyyy yyyyyyyyyy", CultureInfo.InvariantCulture)
        |> equal "r 002019 0000002019"

        // Timezone dependent (test is configured for Europe/Paris timezone)
        // DateTime(2014, 7, 1, 16, 37, 0).ToString("r zzzz zzzzzz", CultureInfo.InvariantCulture)
        // |> equal "r +02:00 +02:00"

    testCase "DateTime.ToString without separator works" <| fun () -> // See #1131
        DateTime(2017, 9, 5).ToString("yyyyMM")
        |> equal "201709"

    testCase "DateTime.ToString with milliseconds" <| fun () -> // See #1726
        DateTime(2014, 9, 11, 16, 37, 11, 345).ToString("ss.fff")
        |> equal "11.345"

    testCase "DateTime.ToString with Round-trip format works for Utc" <| fun () ->
        let str = DateTime(2014, 9, 11, 16, 37, 2, DateTimeKind.Utc).ToString("O")
        System.Text.RegularExpressions.Regex.Replace(str, "0{3,}", "000")
        |> equal "2014-09-11T16:37:02.000Z"

    testCase "DateTime.ToString('D') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("D", CultureInfo.InvariantCulture)

        DateTime(2014, 9, 1, 16, 37, 2)
        |> format
        |> equal "Monday, 01 September 2014"

        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Local)
        |> format
        |> equal "Monday, 01 September 2014"

        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "Monday, 01 September 2014"

    testCase "DateTime.ToString('d') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("d", CultureInfo.InvariantCulture)

        DateTime(2014, 9, 1, 16, 37, 2)
        |> format
        |> equal "09/01/2014"

        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Local)
        |> format
        |> equal "09/01/2014"

        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "09/01/2014"

    testCase "DateTime.ToString('T') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("T", CultureInfo.InvariantCulture)

        DateTime(2014, 9, 1, 5, 7, 2)
        |> format
        |> equal "05:07:02"

        DateTime(2014, 9, 1, 5, 7, 2, DateTimeKind.Local)
        |> format
        |> equal "05:07:02"

        DateTime(2014, 9, 1, 5, 7, 2, DateTimeKind.Utc)
        |> format
        |> equal "05:07:02"

    testCase "DateTime.ToString('t') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("t", CultureInfo.InvariantCulture)

        DateTime(2014, 9, 1, 5, 7, 2)
        |> format
        |> equal "05:07"

        DateTime(2014, 9, 1, 5, 7, 2, DateTimeKind.Local)
        |> format
        |> equal "05:07"

        DateTime(2014, 9, 1, 5, 7, 2, DateTimeKind.Utc)
        |> format
        |> equal "05:07"

    // TODO
    // Next test is disabled because it's depends on the time zone of the machine
    //A fix could be to use a regex or detect the time zone
    //
    // testCase "DateTime.ToString with Round-trip format works for local" <| fun () ->
    //     DateTime(2014, 9, 11, 16, 37, 2, DateTimeKind.Local).ToString("O")
    //     |> equal "2014-09-11T16:37:02.000+02:00" // Here the time zone is Europe/Paris (GMT+2)

    testCase "DateTime.ToString('R') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("R", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "Mon, 01 Sep 2014 16:37:02 GMT"

    testCase "DateTime.ToString('s') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("s", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "2014-09-01T16:37:02"

    testCase "DateTime.ToString('u') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("u", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "2014-09-01 16:37:02Z"

    testCase "DateTime.ToString('F') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("F", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "Monday, 01 September 2014 16:37:02"

    testCase "DateTime.ToString('f') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("f", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "Monday, 01 September 2014 16:37"

    testCase "DateTime.ToString('G') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("G", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "09/01/2014 16:37:02"

    testCase "DateTime.ToString pads the year to four digits" <| fun _ ->
        let d = DateTime(99, 3, 4, 5, 6, 7, DateTimeKind.Utc)
        d.ToString() |> equal "03/04/0099 05:06:07"
        d.ToString("d", CultureInfo.InvariantCulture) |> equal "03/04/0099"
        d.ToString("G", CultureInfo.InvariantCulture) |> equal "03/04/0099 05:06:07"
        d.ToString("g", CultureInfo.InvariantCulture) |> equal "03/04/0099 05:06"
        DateTime.MinValue.ToString() |> equal "01/01/0001 00:00:00"

    testCase "DateTime.ToString('g') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("g", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "09/01/2014 16:37"

    testCase "DateTime.ToString('M') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("M", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "September 01"

    testCase "DateTime.ToString('Y') works" <| fun _ ->
        let format (d: DateTime) = d.ToString("Y", CultureInfo.InvariantCulture)
        DateTime(2014, 9, 1, 16, 37, 2, DateTimeKind.Utc)
        |> format
        |> equal "2014 September"

    testCase "DateTime from Year 1 to 99 works" <| fun () ->
        let date = DateTime(1, 1, 2)
        date.Year |> equal 1
        let date = DateTime(99, 1, 2)
        date.Year |> equal 99

    testCase "DateTime UTC from Year 1 to 99 works" <| fun () ->
        let date = DateTime(1, 1, 2, 3, 4, 5, DateTimeKind.Utc)
        date.Year |> equal 1
        date.Month |> equal 1
        date.Day |> equal 2
        date.Hour |> equal 3
        date.Minute |> equal 4
        date.Second |> equal 5
        let date = DateTime(99, 1, 2, 3, 4, 5, DateTimeKind.Utc)
        date.Year |> equal 99
        date.Month |> equal 1
        date.Day |> equal 2
        date.Hour |> equal 3
        date.Minute |> equal 4
        date.Second |> equal 5

    testCase "DateTime constructors with microseconds work" <| fun () ->
        let fields (d: DateTime) =
            d.Year, d.Month, d.Day, d.Hour, d.Minute, d.Second, d.Millisecond

        let d = DateTime(2014, 10, 9, 13, 23, 30, 500, 250)
        d.Kind |> equal DateTimeKind.Unspecified
        fields d |> equal (2014, 10, 9, 13, 23, 30, 500)

        for kind in [ DateTimeKind.Utc; DateTimeKind.Local; DateTimeKind.Unspecified ] do
            let d = DateTime(2014, 10, 9, 13, 23, 30, 500, 250, kind)
            d.Kind |> equal kind
            fields d |> equal (2014, 10, 9, 13, 23, 30, 500)
            d.Ticks / 10_000L |> equal 63548457810500L
#if !FABLE_COMPILER || FABLE_COMPILER_JAVASCRIPT_TEMPORAL
            d.Ticks |> equal 635484578105002500L
#endif

    testCase "DateTime constructor with microseconds works from Year 1 to 99" <| fun () ->
        let d = DateTime(1, 1, 1, 0, 0, 0, 0, 99, DateTimeKind.Utc)
        d.Kind |> equal DateTimeKind.Utc
        d.Year |> equal 1
        d.Ticks / 10_000L |> equal 0L
        let d2 = DateTime(99, 1, 2, 3, 4, 5, 6, 5, DateTimeKind.Utc)
        d2.Year |> equal 99
        d2.Ticks / 10_000L |> equal 3092699045006L
#if !FABLE_COMPILER || FABLE_COMPILER_JAVASCRIPT_TEMPORAL
        d.Ticks |> equal 990L
        d2.Ticks |> equal 30926990450060050L
#endif

    testCase "DateTime constructors reject out of range microseconds" <| fun () ->
        throwsAnyError (fun () -> DateTime(2014, 10, 9, 13, 23, 30, 500, 1000))
        throwsAnyError (fun () -> DateTime(2014, 10, 9, 13, 23, 30, 500, -1, DateTimeKind.Utc))

    // TODO: These two tests give different values for .NET and JS because DateTime
    // becomes as a plain JS Date object, so I'm just checking the fields get translated
    testCase "DateTime.MaxValue works" <| fun () ->
        let d1 = DateTime.Now
        let d2 = DateTime.MaxValue
        d1 < d2 |> equal true

    testCase "DateTime.MinValue works" <| fun () ->
        let d1 = DateTime.Now
        let d2 = DateTime.MinValue
        d1 < d2 |> equal false

    testCase "DateTime.UnixEpoch works" <| fun () ->
        let d = DateTime.UnixEpoch
        d.Ticks |> equal 621355968000000000L
        d.Kind |> equal DateTimeKind.Utc
        d |> equal (DateTime(1970, 1, 1, 0, 0, 0, DateTimeKind.Utc))

    testCase "DateTime.MinValue works in pattern match" <| fun () ->
        let d1 = Some DateTime.Now
        match d1 with
        | Some date when date <> DateTime.MinValue -> ()
        | _ -> failwith "expected pattern match above"

    testCase "DateTime.ToLocalTime works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        let d' = d.ToLocalTime()
        d.Kind <> d'.Kind
        |> equal true

    testCase "Creating DateTimeOffset from DateTime and back works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        let dto = DateTimeOffset(d)
        let d' = dto.DateTime
        d' |> equal d

    testCase "Formatting DateTimeOffset works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        let dto = DateTimeOffset(d)
        // dto.ToString() |> equal "2014-10-09 13:23:30 +00:00"
        dto.ToString("HH:mm:ss", CultureInfo.InvariantCulture) |> equal "13:23:30"

    testCase "DateTimeOffset.UtcDateTime works" <| fun () ->
        let timeStr = "2016-07-07T01:00:00.000Z"
        let dtOffset = System.DateTimeOffset.Parse timeStr
        let dt = dtOffset.UtcDateTime
        equal 7 dt.Day
        equal 1 dt.Hour
        equal 0 dt.Minute
        equal DateTimeKind.Utc dt.Kind

    testCase "DateTimeOffset.LocalDateTime works" <| fun () ->
        let timeStr = "2016-07-07T01:00:00.000Z"
        let dtOffset = System.DateTimeOffset.Parse timeStr
        let dt = dtOffset.LocalDateTime
        equal DateTimeKind.Local dt.Kind
        let dt2 = DateTime.Parse(timeStr, CultureInfo.InvariantCulture).ToLocalTime()
        equal dt2.Day dt.Day
        equal dt2.Hour dt.Hour
        equal dt2.Minute dt.Minute

    testCase "DateTime.Hour works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Local)
        d.Hour |> equal 13

    // TODO: These four tests don't match exactly between .NET and JS
    // Think of a way to compare the results approximately
    testCase "DateTime.ToLongDateString works" <| fun () ->
        let dt = DateTime(2014, 9, 11, 16, 37, 0)
        let s = dt.ToLongDateString()
        s.Length > 0
        |> equal true

    testCase "DateTime.ToShortDateString works" <| fun () ->
        let dt = DateTime(2014, 9, 11, 16, 37, 0)
        let s = dt.ToShortDateString()
        s.Length > 0
        |> equal true

    testCase "DateTime.ToLongTimeString works" <| fun () ->
        let dt = DateTime(2014, 9, 11, 16, 37, 0)
        let s = dt.ToLongTimeString()
        s.Length > 0
        |> equal true

    testCase "DateTime.ToShortTimeString works" <| fun () ->
        let dt = DateTime(2014, 9, 11, 16, 37, 0)
        let s = dt.ToShortTimeString()
        s.Length > 0
        |> equal true

    // TODO: Unfortunately, JS will happily create invalid dates like DateTime(2014,2,29)
    //       But this problem also happens when parsing, so I haven't tried to fix it
    testCase "DateTime constructors work" <| fun () ->
        let d1 = DateTime(2014, 10, 9)
        let d2 = DateTime(2014, 10, 9, 13, 23, 30)
        let d3 = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        let d4 = DateTime(2014, 10, 9, 13, 23, 30, 500)
        let d5 = DateTime(2014, 10, 9, 13, 23, 30, 500, DateTimeKind.Utc)
        d1.Day + d2.Second + d3.Second + d4.Millisecond + d5.Millisecond
        |> equal 1069

    testCase "DateTime constructor from DateOnly and TimeOnly works" <| fun () ->
        let d = DateOnly(2014, 10, 9)
        let t = TimeOnly(13, 23, 30, 500)
        let dt1 = DateTime(d, t)
        let dt2 = DateTime(d, t, DateTimeKind.Utc)
        let dt1_exp = DateTime(2014, 10, 9, 13, 23, 30, 500, DateTimeKind.Unspecified)
        let dt2_exp = DateTime(2014, 10, 9, 13, 23, 30, 500, DateTimeKind.Utc)
        dt1.Ticks |> equal dt1_exp.Ticks
        dt2.Ticks |> equal dt2_exp.Ticks

    testCase "DateTime constructor from Ticks works" <| fun () ->
        let d = DateTime(624059424000000000L, DateTimeKind.Utc)
        equal 1978 d.Year
        equal 7 d.Month
        equal 27 d.Day
        equal 0 d.Hour
        equal 0 d.Minute

        let d = DateTime(624059424000000000L, DateTimeKind.Local)
        equal 1978 d.Year
        equal 7 d.Month
        equal 27 d.Day
        equal 0 d.Hour
        equal 0 d.Minute

        let d = DateTime(624059424000000000L)
        equal 1978 d.Year
        equal 7 d.Month
        equal 27 d.Day
        equal 0 d.Hour
        equal 0 d.Minute

    testCase "DateTime.Ticks does not care about kind" <| fun () ->
        let d1 = DateTime(2014, 10, 9, 13, 23, 30, 500, DateTimeKind.Local)
        let d2 = DateTime(2014, 10, 9, 13, 23, 30, 500, DateTimeKind.Utc)
        let d3 = DateTime(2014, 10, 9, 13, 23, 30, 500, DateTimeKind.Unspecified)
        equal d1.Ticks d2.Ticks
        equal d1.Ticks d3.Ticks
        equal d2.Ticks d3.Ticks

        let t = DateTime.UtcNow.Ticks
        let d1 = DateTime(t, DateTimeKind.Local)
        let d2 = DateTime(t, DateTimeKind.Utc)
        let d3 = DateTime(t, DateTimeKind.Unspecified)
        equal d1.Ticks d2.Ticks
        equal d1.Ticks d3.Ticks
        equal d2.Ticks d3.Ticks

    testCase "DateTime <-> Ticks isomorphism" <| fun () ->
        let checkIsomorphism (d: DateTime) =
            try
                let ticks = d.Ticks
                let kind = d.Kind
                let fromTicks = DateTime ticks
                let fromTicksWithKind = DateTime (ticks, kind)

                equal d fromTicks
                equal ticks fromTicks.Ticks
                equal d fromTicksWithKind
                equal ticks fromTicksWithKind.Ticks
                equal kind fromTicksWithKind.Kind
            with e ->
                failwithf "%A: %O" d e

            try
                equal d.Ticks (DateTime d.Ticks).Ticks
            with e ->
                failwithf "%s%O" "replacement bug. " e

        checkIsomorphism DateTime.MinValue
        checkIsomorphism DateTime.MaxValue
        checkIsomorphism DateTime.Now
        checkIsomorphism DateTime.UtcNow
        checkIsomorphism <| DateTime(2014, 10, 9)
        checkIsomorphism <| DateTime(2014, 10, 9, 13, 23, 30)
        checkIsomorphism <| DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        checkIsomorphism <| DateTime(2014, 10, 9, 13, 23, 30, 500)
        checkIsomorphism <| DateTime(2014, 10, 9, 13, 23, 30, 500, DateTimeKind.Utc)

    testCase "DateTime.IsLeapYear works" <| fun () ->
        DateTime.IsLeapYear(2014) |> equal false
        DateTime.IsLeapYear(2016) |> equal true

    // TODO: Re-enable this test when we can fix it in the CI servers
    // testCase "DateTime.IsDaylightSavingTime works" <| fun () ->
    //     let d1 = DateTime(2017, 7, 18, 2, 0, 0)
    //     let d2 = DateTime(2017, 12, 18, 2, 0, 0)
    //     d1.IsDaylightSavingTime() |> equal true
    //     d2.IsDaylightSavingTime() |> equal false

    testCase "DateTime.DaysInMonth works" <| fun () ->
        DateTime.DaysInMonth(2014, 1) |> equal 31
        DateTime.DaysInMonth(2014, 2) |> equal 28
        DateTime.DaysInMonth(2014, 4) |> equal 30
        DateTime.DaysInMonth(2016, 2) |> equal 29

    testCase "DateTime.Now works" <| fun () ->
        let d = DateTime.Now
        d > DateTime.MinValue |> equal true
        d.Kind |> equal DateTimeKind.Local

    testCase "DateTime.UtcNow works" <| fun () ->
        let d = DateTime.UtcNow
        d > DateTime.MinValue |> equal true
        d.Kind |> equal DateTimeKind.Utc

    testCase "DateTime.Parse works" <| fun () ->
        let d =
            DateTime.Parse(
                "2014-09-10T13:50:34.0000000",
                CultureInfo.InvariantCulture
            )

        d.Year + d.Month + d.Day + d.Hour + d.Minute + d.Second |> equal 2130

        let d = DateTime.Parse("9/10/2014 1:50:34 PM", CultureInfo.InvariantCulture)
        d.Year + d.Month + d.Day + d.Hour + d.Minute + d.Second
        |> equal 2130

        let d = DateTime.Parse("9/10/2014 1:50:34 AM", CultureInfo.InvariantCulture)
        d.Year + d.Month + d.Day + d.Hour + d.Minute + d.Second
        |> equal 2118

        let d = DateTime.Parse("9/10/2014 13:50:34", CultureInfo.InvariantCulture)
        d.Year + d.Month + d.Day + d.Hour + d.Minute + d.Second
        |> equal 2130

        let d = DateTime.Parse("9/10/2014 1:50:34", CultureInfo.InvariantCulture)
        d.Year + d.Month + d.Day + d.Hour + d.Minute + d.Second
        |> equal 2118

        // Disabled because it is timezone dependent
        // I left it here in case, we need to test it in the future
        // Currently, it is setup for Europe/Paris timezone
        // let d = DateTime.Parse("2016-07-07T01:00:00.000Z", CultureInfo.InvariantCulture)
        // d.Year + d.Month + d.Day + d.Hour + d.Minute + d.Second
        // |> equal 2033

    testCase "DateTime.Parse with time-only string works" <| fun () -> // See #1045
        // Time-only should use now as the reference date
        let now = DateTime.Now

        let d = DateTime.Parse("13:50:34", CultureInfo.InvariantCulture)
        d.Year |> equal now.Year
        d.Month |> equal now.Month
        d.Day |> equal now.Day
        d.Hour + d.Minute + d.Second |> equal 97

        let d = DateTime.Parse("1:5:34 AM", CultureInfo.InvariantCulture)
        d.Year |> equal now.Year
        d.Month |> equal now.Month
        d.Day |> equal now.Day
        d.Hour + d.Minute + d.Second |> equal 40

        let d = DateTime.Parse("1:5:34 PM", CultureInfo.InvariantCulture)
        d.Year |> equal now.Year
        d.Month |> equal now.Month
        d.Day |> equal now.Day
        d.Hour + d.Minute + d.Second |> equal 52

        let d = DateTime.Parse("0:5:34 PM")
        d.Hour + d.Minute + d.Second |> equal 51

        let d1 = DateTime.Parse("12:5:34 PM")
        d1.Hour + d1.Minute + d1.Second |> equal 51

        let d2 = DateTime.Parse("3:5:34 PM")
        d2.Hour + d2.Minute + d2.Second |> equal 54

        let d3 = DateTime.Parse("15:5:34 PM")
        d3.Hour + d3.Minute + d3.Second |> equal 54


    testCase "DateTime.Parse handles AM/PM designator correctly" <| fun () ->
        // Time-only strings parse to clock fields that are timezone-independent
        let d = DateTime.Parse("1:05:34 PM", CultureInfo.InvariantCulture)
        d.Hour |> equal 13
        d.Minute |> equal 5
        d.Second |> equal 34
        let d = DateTime.Parse("12:05 AM", CultureInfo.InvariantCulture)
        d.Hour |> equal 0
        d.Minute |> equal 5
        let d = DateTime.Parse("12:05 PM", CultureInfo.InvariantCulture)
        d.Hour |> equal 12
        d.Minute |> equal 5

    testCase "DateTime.TryParse works" <| fun () ->
        let (isSuccess, _) = DateTime.TryParse("foo", CultureInfo.InvariantCulture, DateTimeStyles.None)
        isSuccess |> equal false

        let (isSuccess, dateTime) = DateTime.TryParse("9/10/2014 1:50:34 PM", CultureInfo.InvariantCulture, DateTimeStyles.None)
        isSuccess |> equal true
        dateTime.Year + dateTime.Month + dateTime.Day + dateTime.Hour + dateTime.Minute + dateTime.Second |> equal 2130

        let (isSuccess, _) = DateTime.TryParse("foo", CultureInfo.InvariantCulture)
        isSuccess |> equal false

        let (isSuccess, dateTime) = DateTime.TryParse("9/10/2014 1:50:34 PM", CultureInfo.InvariantCulture)
        isSuccess |> equal true
        dateTime.Year + dateTime.Month + dateTime.Day + dateTime.Hour + dateTime.Minute + dateTime.Second |> equal 2130

        let (isSuccess, _) = DateTime.TryParse("foo")
        isSuccess |> equal false

        let (isSuccess, dateTime) = DateTime.TryParse("9/10/2014 1:50:34 PM")
        isSuccess |> equal true
        dateTime.Year + dateTime.Month + dateTime.Day + dateTime.Hour + dateTime.Minute + dateTime.Second |> equal 2130


    testCase "Parsing doesn't succeed for invalid dates" <| fun () ->
        let invalidAmericanDate = "13/1/2020"
        let r, _date = DateTime.TryParse(invalidAmericanDate, CultureInfo.InvariantCulture, DateTimeStyles.None)
        r |> equal false

    testCase "DateTime.TryParse rejects JS-permissive strings that .NET rejects" <| fun () ->
        // JS's Date constructor treats unrecognised words as timezone abbreviations, so it
        // accepts strings .NET rejects: "ABC 6" (ABC), "XYZ 2024" (XYZ), and words that merely
        // start with a month name like "Maybe 6" (May) or "Junk 2024" (Jun).
        [ "ABC 6"; "XYZ 2024"; "Maybe 6"; "Junk 2024" ]
        |> List.map (fun s -> fst (DateTime.TryParse s))
        |> equal [ false; false; false; false ]

        // Recognised date words (weekday / month names, GMT) must still parse, matching .NET.
        let r1, d1 = DateTime.TryParse("Sun, 06 Nov 1994 08:49:37 GMT")
        r1 |> equal true
        d1.Year |> equal 1994

        let r2, d2 = DateTime.TryParse("Mon, 15 Jan 2024")
        r2 |> equal true
        d2.Year |> equal 2024

        let r3, d3 = DateTime.TryParse("January 15, 2024")
        r3 |> equal true
        d3.Year |> equal 2024

        let r4, d4 = DateTime.TryParse("9/10/2014 1:50:34 PM")
        r4 |> equal true
        d4.Year |> equal 2014

    testCase "DateTime.ParseExact works with custom formats" <| fun () ->
        let parse (input: string) (format: string) = DateTime.ParseExact(input, format, CultureInfo.InvariantCulture)
        let d = parse "2009-06-15 13:45:30.123" "yyyy-MM-dd HH:mm:ss.fff"
        (d.Year, d.Month, d.Day, d.Hour, d.Minute, d.Second, d.Millisecond, d.Kind)
        |> equal (2009, 6, 15, 13, 45, 30, 123, DateTimeKind.Unspecified)
        parse "15/06/2009 01:45 PM" "dd/MM/yyyy hh:mm tt" |> equal (DateTime(2009, 6, 15, 13, 45, 0))
        parse "15/06/2009 12:05 AM" "dd/MM/yyyy hh:mm tt" |> equal (DateTime(2009, 6, 15, 0, 5, 0))
        parse "Monday, 15 june 2009" "dddd, dd MMMM yyyy" |> equal (DateTime(2009, 6, 15))
        parse "15 Jun 09" "dd MMM yy" |> equal (DateTime(2009, 6, 15))
        parse "5/6/75" "d/M/yy" |> equal (DateTime(1975, 6, 5))
        parse "20090615134530" "yyyyMMddHHmmss" |> equal (DateTime(2009, 6, 15, 13, 45, 30))
        parse "2009-06-15T13:45:30" "yyyy'-'MM'-'dd'T'HH':'mm':'ss" |> equal (DateTime(2009, 6, 15, 13, 45, 30))
        parse "2009-06-15 13:45:30" "yyyy-MM-dd HH:mm:ss.FFF" |> equal (DateTime(2009, 6, 15, 13, 45, 30))
        parse "2009" "yyyy" |> equal (DateTime(2009, 1, 1))

    testCase "DateTime.ParseExact works with standard formats" <| fun () ->
        let parse (input: string) (format: string) = DateTime.ParseExact(input, format, CultureInfo.InvariantCulture)
        parse "2009-06-15T13:45:30" "s" |> equal (DateTime(2009, 6, 15, 13, 45, 30))
        parse "2009-06-15 13:45:30Z" "u" |> equal (DateTime(2009, 6, 15, 13, 45, 30))
        parse "Mon, 15 Jun 2009 20:45:30 GMT" "R" |> equal (DateTime(2009, 6, 15, 20, 45, 30))
        parse "06/15/2009" "d" |> equal (DateTime(2009, 6, 15))
        parse "Monday, 15 June 2009 13:45:30" "F" |> equal (DateTime(2009, 6, 15, 13, 45, 30))
        parse "2009 June" "Y" |> equal (DateTime(2009, 6, 1))
        let o = parse "2009-06-15T13:45:30.1230000Z" "o"
        (o.Kind, o.ToUniversalTime()) |> equal (DateTimeKind.Local, DateTime(2009, 6, 15, 13, 45, 30, 123, DateTimeKind.Utc))

    testCase "DateTime.ParseExact reads offsets and DateTimeStyles like .NET" <| fun () ->
        let parse (input: string) (format: string) styles =
            DateTime.ParseExact(input, format, CultureInfo.InvariantCulture, styles)

        let adjusted = parse "2009-06-15 13:45:30 +02:00" "yyyy-MM-dd HH:mm:ss zzz" DateTimeStyles.AdjustToUniversal
        (adjusted, adjusted.Kind) |> equal (DateTime(2009, 6, 15, 11, 45, 30, DateTimeKind.Utc), DateTimeKind.Utc)
        let local = parse "2009-06-15 13:45:30Z" "yyyy-MM-dd HH:mm:ssK" DateTimeStyles.None
        (local.Kind, local.ToUniversalTime()) |> equal (DateTimeKind.Local, DateTime(2009, 6, 15, 13, 45, 30, DateTimeKind.Utc))
        let roundtrip = parse "2009-06-15 13:45:30Z" "yyyy-MM-dd HH:mm:ssK" DateTimeStyles.RoundtripKind
        (roundtrip, roundtrip.Kind) |> equal (DateTime(2009, 6, 15, 13, 45, 30, DateTimeKind.Utc), DateTimeKind.Utc)
        let unspecified = parse "2009-06-15 13:45:30" "yyyy-MM-dd HH:mm:ssK" DateTimeStyles.RoundtripKind
        unspecified.Kind |> equal DateTimeKind.Unspecified
        let universal =
            parse "2009-06-15 13:45:30" "yyyy-MM-dd HH:mm:ss" (DateTimeStyles.AssumeUniversal ||| DateTimeStyles.AdjustToUniversal)
        (universal, universal.Kind) |> equal (DateTime(2009, 6, 15, 13, 45, 30, DateTimeKind.Utc), DateTimeKind.Utc)
        let assumedLocal = parse "2009-06-15 13:45:30" "yyyy-MM-dd HH:mm:ss" DateTimeStyles.AssumeLocal
        (assumedLocal, assumedLocal.Kind) |> equal (DateTime(2009, 6, 15, 13, 45, 30), DateTimeKind.Local)
        parse "13:45" "HH:mm" DateTimeStyles.NoCurrentDateDefault |> equal (DateTime(1, 1, 1, 13, 45, 0))
        parse "  2009 - 06 - 15  " "yyyy-MM-dd" DateTimeStyles.AllowWhiteSpaces |> equal (DateTime(2009, 6, 15))
        throwsAnyError (fun () ->
            parse "2009-06-15" "yyyy-MM-dd" (DateTimeStyles.AssumeLocal ||| DateTimeStyles.AssumeUniversal))

    testCase "DateTime.ParseExact rejects what .NET rejects" <| fun () ->
        let parse (input: string) (format: string) () = DateTime.ParseExact(input, format, CultureInfo.InvariantCulture)
        throwsError "String '2009-06-15x' was not recognized as a valid DateTime." (parse "2009-06-15x" "yyyy-MM-dd")
        throwsError "String '2009-06-15 13:45:30.12' was not recognized as a valid DateTime." (parse "2009-06-15 13:45:30.12" "yyyy-MM-dd HH:mm:ss.fff")
        throwsError "String '15/06/2009 13:05 PM' was not recognized as a valid DateTime." (parse "15/06/2009 13:05 PM" "dd/MM/yyyy hh:mm tt")
        throwsError "The DateTime represented by the string '29/02/2023' is not supported in calendar 'System.Globalization.GregorianCalendar'." (parse "29/02/2023" "dd/MM/yyyy")
        throwsError "String 'Tuesday, 15 June 2009' was not recognized as a valid DateTime because the day of week was incorrect." (parse "Tuesday, 15 June 2009" "D")
        throwsError "Input string was not in a correct format." (parse "2009" "x")

    testCase "DateTime.TryParseExact works" <| fun () ->
        let tryParse (input: string) (format: string) =
            DateTime.TryParseExact(input, format, CultureInfo.InvariantCulture, DateTimeStyles.None)
        tryParse "2026-11-28T16-38-54" "yyyy-MM-ddTHH-mm-ss" |> equal (true, DateTime(2026, 11, 28, 16, 38, 54))
        tryParse "29/02/2024" "dd/MM/yyyy" |> equal (true, DateTime(2024, 2, 29))
        tryParse "29/02/2023" "dd/MM/yyyy" |> fst |> equal false
        tryParse "2009-06-15" "yyyy-MM-dd'" |> fst |> equal false
        DateTime.TryParseExact("2009-06-15", [| "yyyy/MM/dd"; "yyyy-MM-dd" |], CultureInfo.InvariantCulture, DateTimeStyles.None)
        |> equal (true, DateTime(2009, 6, 15))
        DateTime.TryParseExact("2009-06-15", [| "yyyy/MM/dd"; "MM-dd" |], CultureInfo.InvariantCulture, DateTimeStyles.None)
        |> fst
        |> equal false

    testCase "DateTime.Today works" <| fun () ->
        let d = DateTime.Today
        equal 0 d.Hour

    testCase "DateTime.ToUniversalTime works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Local)
        d.ToUniversalTime().Kind <> d.Kind
        |> equal true

    testCase "DateTime.SpecifyKind works" <| fun () -> // See #1844
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Local)
        let d2 = DateTime.SpecifyKind(d, DateTimeKind.Utc)
        d2.Kind |> equal DateTimeKind.Utc
        d.Ticks = d2.Ticks |> equal true
        // let d3 = d.ToUniversalTime()
        // d.Ticks = d3.Ticks |> equal false

    testCase "DateTime.Date works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30)
        d.Date.Hour |> equal 0
        d.Date.Day |> equal 9

    testCase "DateTime.Day works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Local)
        let d' = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        d.Day + d'.Day |> equal 18

    testCase "DateTime.DayOfWeek works" <| fun () ->
        DateTime(2014, 10, 5).DayOfWeek |> equal DayOfWeek.Sunday
        DateTime(2014, 10, 6).DayOfWeek |> equal DayOfWeek.Monday
        DateTime(2014, 10, 7).DayOfWeek |> equal DayOfWeek.Tuesday
        DateTime(2014, 10, 8).DayOfWeek |> equal DayOfWeek.Wednesday
        DateTime(2014, 10, 9).DayOfWeek |> equal DayOfWeek.Thursday
        DateTime(2014, 10, 10).DayOfWeek |> equal DayOfWeek.Friday
        DateTime(2014, 10, 11).DayOfWeek |> equal DayOfWeek.Saturday

    testCase "DateTime.DayOfYear works" <| fun () ->
        // Standard year
        DateTime(2014, 10, 9).DayOfYear |> equal 282
        // Leap year
        DateTime(2020, 10, 9).DayOfYear |> equal 283

    testCase "DateTime.Millisecond works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, 999)
        d.Millisecond |> equal 999

    testCase "DateTime.Ticks works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, 999, DateTimeKind.Utc)
        d.Ticks |> equal 635484578109990000L
        let d = DateTime(2014, 10, 9, 13, 23, 30, 999, DateTimeKind.Local)
        d.Ticks |> equal 635484578109990000L
        let d = DateTime(2014, 10, 9, 13, 23, 30, 999)
        d.Ticks |> equal 635484578109990000L

    testCase "DateTime.Minute works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Local)
        let d' = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        d.Minute + d'.Minute
        |> equal 46

    testCase "DateTime.Month works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Local)
        let d' = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        d.Month + d'.Month
        |> equal 20

    testCase "DateTime.Second works" <| fun () ->
        let d = DateTime(2014,9,12,0,0,30)
        let d' = DateTime(2014,9,12,0,0,59)
        d.Second + d'.Second
        |> equal 89

    testCase "DateTime.Year works" <| fun () ->
        let d = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Local)
        let d' = DateTime(2014, 10, 9, 13, 23, 30, DateTimeKind.Utc)
        d.Year + d'.Year
        |> equal 4028

    testCase "DateTime.AddYears works" <| fun () ->
        let test v expected =
            let dt = DateTime(2016,2,29,0,0,0,DateTimeKind.Utc).AddYears(v)
            equal expected (dt.Month + dt.Day)
        test 100 31
        test 1 30
        test -1 30
        test -100 31
        test 0 31

    testCase "DateTime.AddMonths works" <| fun () ->
        let test v expected =
            let dt = DateTime(2016,1,31,0,0,0,DateTimeKind.Utc).AddMonths(v)
            dt.Year + dt.Month + dt.Day
            |> equal expected
        test 100 2060
        test 20 2056
        test 6 2054
        test 5 2052
        test 1 2047
        test 0 2048
        test -1 2058
        test -5 2054
        test -20 2050
        test -100 2046

    testCase "DateTime.AddMonths keeps last day when delta is a multiple of 12" <| fun () ->
        let dt = DateTime(2020, 12, 31, 0, 0, 0, DateTimeKind.Utc).AddMonths(12)
        dt.Year |> equal 2021
        dt.Month |> equal 12
        dt.Day |> equal 31

    testCase "DateTime.AddDays works" <| fun () ->
        let test v expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc).AddDays(v)
            thatYearSeconds dt
            |> equal expected
        test 100. 30585600.0
        test -100. 13305600.0
        test 0. 21945600.0

    testCase "DateTime.AddHours works" <| fun () ->
        let test v expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc).AddHours(v)
            thatYearSeconds dt
            |> equal expected
        test 100. 22305600.0
        test -100. 21585600.0
        test 0. 21945600.0

    testCase "DateTime.AddMinutes works" <| fun () ->
        let test v expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc).AddMinutes(v)
            thatYearSeconds dt
            |> equal expected
        test 100. 21951600.0
        test -100. 21939600.0
        test 0. 21945600.0

    testCase "DateTime.AddSeconds works" <| fun () ->
        let test v expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc).AddSeconds(v)
            thatYearSeconds dt
            |> equal expected
        test 100. 21945700.0
        test -100. 21945500.0
        test 0. 21945600.0

    testCase "DateTime.AddMilliseconds works" <| fun () ->
        let test v expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc).AddMilliseconds(v)
            thatYearMilliseconds dt
            |> equal expected
        test 100. 2.19456001e+10
        test -100. 2.19455999e+10
        test 0. 2.19456e+10

    // NOTE: Doesn't work for values between 10000L (TimeSpan.TicksPerMillisecond) and -10000L, except 0L
    testCase "DateTime.AddTicks works" <| fun () ->
        let test v expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc).AddTicks(v)
            dt.Ticks
            |> equal expected
        let ticks = 635460768000000000L
        test 100000L (ticks + 100000L)
        test -100000L (ticks - 100000L)
        test 0L ticks

    testCase "DateTime Addition works" <| fun () ->
        let test (ms: float) expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc)
            let ts = TimeSpan.FromMilliseconds(ms)
            let res1 = dt.Add(ts) |> thatYearSeconds
            let res2 = (dt + ts) |> thatYearSeconds
            equal true (res1 = res2)
            equal expected res1
        test 1000. 21945601.0
        test -1000. 21945599.0
        test 0. 21945600.0

    testCase "DateTime Subtraction with TimeSpan works" <| fun () ->
        let test (ms: float) expected =
            let dt = DateTime(2014,9,12,0,0,0,DateTimeKind.Utc)
            let ts = TimeSpan.FromMilliseconds(ms)
            let res1 = dt.Subtract(ts) |> thatYearSeconds
            let res2 = (dt - ts) |> thatYearSeconds
            equal true (res1 = res2)
            equal expected res1
        test 1000. 21945599.0
        test -1000. 21945601.0
        test 0. 21945600.0

    testCase "DateTime Subtraction with DateTime works" <| fun () ->
        let test (ms: float) expected =
            let dt1 = DateTime(2014, 10, 9, 13, 23, 30, 234, DateTimeKind.Utc)
            let dt2 = dt1.AddMilliseconds(ms)
            let res1 = dt1.Subtract(dt2).TotalSeconds
            let res2 = (dt1 - dt2).TotalSeconds
            equal true (res1 = res2)
            equal expected res1
        test 1000. -1.0
        test -1000. 1.0
        test 0. 0.0

    testCase "DateTime Comparison works" <| fun () ->
        let test (ms: float) expected =
            let dt1 = DateTime(2014, 10, 9, 13, 23, 30, 234, DateTimeKind.Utc)
            let dt2 = dt1.AddMilliseconds(ms)
            let res1 = compare dt1 dt2
            let res2 = dt1.CompareTo(dt2)
            let res3 = DateTime.Compare(dt1, dt2)
            equal true (res1 = res2 && res2 = res3)
            equal expected res1
        test 1000. -1
        test -1000. 1
        test 0. 0

    testCase "DateTime GreaterThan works" <| fun () ->
        let test (ms: float) expected =
            let dt1 = DateTime(2014, 10, 9, 13, 23, 30, 234, DateTimeKind.Utc)
            let dt2 = dt1.AddMilliseconds(ms)
            dt1 > dt2 |> equal expected
        test 1000. false
        test -1000. true
        test 0. false

    testCase "DateTime LessThan works" <| fun () ->
        let test (ms: float) expected =
            let dt1 = DateTime(2014, 10, 9, 13, 23, 30, 234, DateTimeKind.Utc)
            let dt2 = dt1.AddMilliseconds(ms)
            dt1 < dt2 |> equal expected
        test 1000. true
        test -1000. false
        test 0. false

    testCase "DateTime Equality works" <| fun () ->
        let test (ms: float) expected =
            let dt1 = DateTime(2014, 10, 9, 13, 23, 30, 234, DateTimeKind.Utc)
            let dt2 = dt1.AddMilliseconds(ms)
            dt1 = dt2 |> equal expected
        test 1000. false
        test -1000. false
        test 0. true

    testCase "DateTime Inequality works" <| fun () ->
        let test (ms: float) expected =
            let dt1 = DateTime(2014, 10, 9, 13, 23, 30, 234, DateTimeKind.Utc)
            let dt2 = dt1.AddMilliseconds(ms)
            dt1 <> dt2 |> equal expected
        test 1000. true
        test -1000. true
        test 0. false

    testCase "DateTime TimeOfDay works" <| fun () ->
        let d = System.DateTime(2014, 10, 9, 13, 23, 30, 1, System.DateTimeKind.Utc)
        let t = d.TimeOfDay

        t |> equal (TimeSpan(0, 13, 23, 30, 1))

    testCaseAsync "Timer with AutoReset = false works" <| fun () ->
        async {
            let res = ref 0
            let t = new Timers.Timer()
            t.Elapsed.Add(fun ev -> res := !res + 5)
            t.AutoReset <- false
            t.Interval <- 25.
            t.Enabled <- true
            do! waitUntil 5000 (fun () -> !res > 0)
            equal 5 !res
            do! Async.Sleep 100
            equal 5 !res
        }

    testCaseAsync "Timer with AutoReset = true works" <| fun () ->
        async {
            let res = ref 0
            let t = new Timers.Timer(50.)
            t.Elapsed.Add(fun ev -> res := !res + 5)
            t.Start()
            do! waitUntil 5000 (fun () -> !res > 5)
            t.Stop()
            // On .NET a handler that is already running on the thread pool can finish after Stop returns.
            do! Async.Sleep 50
            // Snapshot after Stop: a tick landing between the read and the stop is a legal
            // interleaving, and would be indistinguishable from Stop failing to halt the timer.
            let afterStop = !res
            do! Async.Sleep 150
            // AutoReset keeps the timer firing, so more than one tick lands.
            afterStop > 5 |> equal true
            // Stop halts it: no further ticks after the snapshot.
            equal afterStop !res
        }

    testCaseAsync "Timer.Elapsed.Subscribe works" <| fun () ->
        async {
            let res = ref 0
            let t = new Timers.Timer(50.)
            let disp = t.Elapsed.Subscribe(fun ev -> res := !res + 5)
            t.Start()
            do! waitUntil 5000 (fun () -> !res > 5)
            disp.Dispose()
            // On .NET a handler that is already running on the thread pool can finish after Dispose returns.
            do! Async.Sleep 50
            // Snapshot after Dispose: a tick landing between the read and the unsubscribe is a
            // legal interleaving, and would be indistinguishable from Dispose failing to detach.
            let afterDispose = !res
            do! Async.Sleep 150
            // The subscriber receives Elapsed events.
            afterDispose > 5 |> equal true
            // Dispose detaches it: no further ticks after the snapshot.
            equal afterDispose !res
            t.Stop()
        }

    testCaseAsync "Assigning an event to a variable works" <| fun () -> // See #1863
        let createTimerAndObservable timerInterval =
            // setup a timer
            let timer = new System.Timers.Timer(float timerInterval)
            timer.AutoReset <- true
            // events are automatically IObservable
            let observable = timer.Elapsed
            // return an async task
            let task = async {
                let ticks = ref 0
                use _ = observable.Subscribe(fun _ -> ticks := !ticks + 1)
                timer.Start()
                do! waitUntil 5000 (fun () -> !ticks >= 2)
                timer.Stop()
            }
            // return a async task and the observable
            (task,observable)
        // create the timer and the corresponding observable
        let basicTimer2 , timerEventStream = createTimerAndObservable 50

        let mutable acc = 1
        // register that everytime something happens on the
        // event stream, print the time.
        timerEventStream |> Observable.subscribe (fun _ ->
            acc <- acc + 1) |>ignore

        async {
            do! basicTimer2
            // printfn "%i" acc
            acc > 2 |> equal true
        }

    // In regions with daylight saving time, 20/10/2019 will have different timezone
    // offset than 29/10/2019
    testCase "Adding days to a local date works even if daylight saving time changes" <| fun () ->
        let dt = DateTime(2019, 10, 20, 0, 0, 0, DateTimeKind.Local)
        dt.AddDays(9.).Day |> equal 29

    testCase "Using format strings should respect local time" <| fun () ->
        let dt = DateTime.Parse("2025-01-01T00:00:00+0100")
        let utc = dt.ToUniversalTime()
        let str = utc.ToString("yyyy-MM-dd HH:mm")

        str |> equal "2024-12-31 23:00"

    testCase "DateTime.ToString without format is consistent across kinds" <| fun () ->
        let local = DateTime(2020, 2, 20, 20, 20, 20, DateTimeKind.Local)
        let utc = DateTime(2020, 2, 20, 20, 20, 20, DateTimeKind.Utc)
        local.ToString() |> equal (utc.ToString())

    testCase "DateTime %A format is consistent across kinds" <| fun () ->
        let local = DateTime(2020, 2, 20, 20, 20, 20, DateTimeKind.Local)
        let utc = DateTime(2020, 2, 20, 20, 20, 20, DateTimeKind.Utc)
        sprintf "%A" local |> equal (sprintf "%A" utc)

    testCase "printf formats a DateTime like ToString" <| fun () ->
        let check (expected: string) (d: DateTime) =
            sprintf "%O" d |> equal expected
            sprintf "%A" d |> equal expected
            sprintf "%s" (string d) |> equal expected
            sprintf "%O" (box d) |> equal expected
            sprintf "[%21O][%-21O]" d d |> equal ("[  " + expected + "][" + expected + "  ]")
            $"{d}|%O{d}|%A{d}" |> equal (expected + "|" + expected + "|" + expected)
            Printf.ksprintf id "%O %d" d 3 |> equal (expected + " 3")
            d.ToString() |> equal expected
            String.Format("{0}", d) |> equal expected

        DateTime(2024, 3, 15, 10, 30, 5, DateTimeKind.Utc) |> check "03/15/2024 10:30:05"
        DateTime(2024, 3, 15, 10, 30, 5, DateTimeKind.Local) |> check "03/15/2024 10:30:05"
        DateTime(2024, 3, 15, 10, 30, 5) |> check "03/15/2024 10:30:05"
        DateTime(2024, 7, 4, 15, 4, 5, 123, DateTimeKind.Utc) |> check "07/04/2024 15:04:05"
        DateTime(2024, 12, 31, 23, 59, 59, 999, DateTimeKind.Local) |> check "12/31/2024 23:59:59"
        DateTime(2024, 1, 2) |> check "01/02/2024 00:00:00"
        DateTime(2024, 2, 29, 0, 0, 1, DateTimeKind.Local) |> check "02/29/2024 00:00:01"
        DateTime.MinValue |> check "01/01/0001 00:00:00"
        DateTime.MaxValue |> check "12/31/9999 23:59:59"
        DateTime(99, 12, 31, 23, 59, 59, DateTimeKind.Utc) |> check "12/31/0099 23:59:59"
        DateTime(99, 12, 31, 23, 59, 59, DateTimeKind.Local) |> check "12/31/0099 23:59:59"
        DateTime(1583, 6, 7, 8, 9, 10) |> check "06/07/1583 08:09:10"
        DateTime(1899, 12, 31, 23, 59, 59, DateTimeKind.Utc) |> check "12/31/1899 23:59:59"
        DateTime(1899, 12, 31, 23, 59, 59, DateTimeKind.Local) |> check "12/31/1899 23:59:59"
        DateTime(9999, 12, 31, 23, 59, 59, DateTimeKind.Utc) |> check "12/31/9999 23:59:59"
        DateTime(9999, 12, 31, 0, 0, 0, DateTimeKind.Local) |> check "12/31/9999 00:00:00"

    testCase "printf and custom formats of a DateTime work together" <| fun () ->
        let d = DateTime(2024, 3, 15, 10, 30, 5, 123, DateTimeKind.Utc)
        sprintf "%O" d |> equal "03/15/2024 10:30:05"
        String.Format("{0:yyyy}|{0:yyyy-MM-dd HH:mm:ss.fff}|{0:d}|{0:s}", d)
        |> equal "2024|2024-03-15 10:30:05.123|03/15/2024|2024-03-15T10:30:05"
        d.ToString("dddd, dd MMMM yyyy") |> equal "Friday, 15 March 2024"
        d.ToString("s") |> equal "2024-03-15T10:30:05"

        try
            failwithf "bad %O and %A" d d
        with e ->
            e.Message |> equal "bad 03/15/2024 10:30:05 and 03/15/2024 10:30:05"

// A .NET tick is 100ns, four digits finer than a JS Date can represent, so these
// only hold where the runtime keeps ticks: on .NET, and on the Temporal
// representation. The default JS-Date representation truncates to milliseconds.
#if !FABLE_COMPILER || FABLE_COMPILER_JAVASCRIPT_TEMPORAL
    testCase "DateTime keeps sub-millisecond ticks through SpecifyKind" <| fun () ->
        let d = DateTime(638397614451234567L, DateTimeKind.Utc)
        DateTime.SpecifyKind(d, DateTimeKind.Local).Ticks |> equal d.Ticks
        // SpecifyKind must not mutate the value it was handed
        d.Kind |> equal DateTimeKind.Utc

    testCase "DateTime keeps sub-millisecond ticks through time zone conversion" <| fun () ->
        let utc = DateTime(638397614451234567L, DateTimeKind.Utc)
        let local = DateTime(638397614451234567L, DateTimeKind.Local)
        // The offset is a whole number of minutes, so the sub-second remainder survives
        utc.ToLocalTime().Ticks % 10_000L |> equal 4567L
        local.ToUniversalTime().Ticks % 10_000L |> equal 4567L

    testCase "DateTime round-trip format prints all seven tick digits" <| fun () ->
        let d = DateTime(638397614451234567L, DateTimeKind.Utc)
        d.ToString("O", CultureInfo.InvariantCulture) |> equal "2024-01-02T03:04:05.1234567Z"
        d.ToString("fffffff", CultureInfo.InvariantCulture) |> equal "1234567"
        d.ToString("FFFFFFF", CultureInfo.InvariantCulture) |> equal "1234567"
        // "F" drops trailing zeros, "f" pads them
        DateTime(2024, 1, 2, 3, 4, 5, 60).ToString("fffff", CultureInfo.InvariantCulture) |> equal "06000"
        DateTime(2024, 1, 2, 3, 4, 5, 60).ToString("FFFFF", CultureInfo.InvariantCulture) |> equal "06"

    testCase "DateTime.Parse recovers sub-millisecond ticks" <| fun () ->
        DateTime.Parse("2009-06-15T13:45:30.6175425", CultureInfo.InvariantCulture).Ticks % 10_000_000L
        |> equal 6175425L

    testCase "DateTime.Add* accept fractional values and are tick-precise" <| fun () ->
        let d = DateTime(2024, 1, 2, 3, 4, 5, 6, DateTimeKind.Utc)
        let delta (x: DateTime) = x.Ticks - d.Ticks
        d.AddDays(1.5) |> delta |> equal 1_296_000_000_000L
        d.AddHours(0.5) |> delta |> equal 18_000_000_000L
        d.AddMinutes(1.0 / 3.0) |> delta |> equal 200_000_000L
        d.AddSeconds(0.0000001) |> delta |> equal 1L
        d.AddMilliseconds(0.5) |> delta |> equal 5_000L
        d.AddMilliseconds(0.4) |> delta |> equal 4_000L
        d.AddMilliseconds(1.5) |> delta |> equal 15_000L

    testCase "DateTime boundary values have the exact .NET tick counts" <| fun () ->
        DateTime.MinValue.Ticks |> equal 0L
        DateTime.MaxValue.Ticks |> equal 3155378975999999999L

    testCase "DateTime.Now is representable as a whole number of ticks" <| fun () ->
        // Temporal clocks are nanosecond-precise; a value carrying sub-tick
        // precision would no longer equal its own tick count round-tripped.
        let n = DateTime.Now
        DateTime(n.Ticks, n.Kind) |> equal n
        let u = DateTime.UtcNow
        DateTime(u.Ticks, u.Kind) |> equal u
#endif
  ]
