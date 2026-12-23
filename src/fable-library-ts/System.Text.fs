namespace System.Text

open Fable.Core.JsInterop

type StringBuilder(value: string | null, capacity: int) =
    let mutable text =
        match value with
        | null -> ""
        | value -> value

    new(capacity: int) = StringBuilder("", capacity)
    new(value: string | null) = StringBuilder(value, 16)
    new() = StringBuilder("", 16)

    member x.Append(s: string | null) =
        match s with
        | null -> text <- text + string<string | null> s
        | str when jsTypeof str = "string" -> text <- text + str
        | _ -> text <- text + string<string | null> s

        x

    member x.Append(s: string | null, startIndex: int, count: int) =
        text <- text + (string<string | null> s).Substring(startIndex, count)
        x

    member x.Append(c: char) =
        text <- text + string<char> c
        x

    member x.Append(c: char, repeatCount: int) =
        let s = String.replicate repeatCount (string<char> c)
        text <- text + s
        x

    member x.Append(o: int8) =
        text <- text + string<int8> o
        x

    member x.Append(o: byte) =
        text <- text + string<byte> o
        x

    member x.Append(o: int16) =
        text <- text + string<int16> o
        x

    member x.Append(o: uint16) =
        text <- text + string<uint16> o
        x

    member x.Append(o: int) =
        text <- text + string<int> o
        x

    member x.Append(o: uint32) =
        text <- text + string<uint32> o
        x

    member x.Append(o: int64) =
        text <- text + string<int64> o
        x

    member x.Append(o: uint64) =
        text <- text + string<uint64> o
        x

    member x.Append(o: float32) =
        text <- text + string<float32> o
        x

    member x.Append(o: float) =
        text <- text + string<float> o
        x

    member x.Append(o: decimal) =
        text <- text + string<decimal> o
        x

    member x.Append(o: bool) =
        text <- text + string<bool> o
        x

    member x.Append(o: obj) =
        text <- text + string<obj> o
        x

    member x.Append(cs: char[]) =
        text <- text + System.String(cs)
        x

    member x.Append(cs: char[], startIndex: int, charCount: int) =
        text <- text + System.String(cs, startIndex, charCount)
        x

    member x.Append(s: StringBuilder) =
        text <- text + s.ToString()
        x

    member x.Append(s: StringBuilder, startIndex: int, count: int) =
        text <- text + s.ToString(startIndex, count)
        x

    member x.AppendFormat(fmt: string, o: obj) =
        text <- text + System.String.Format(fmt, o)
        x

    member x.AppendFormat(fmt: string, o1: obj, o2: obj) =
        text <- text + System.String.Format(fmt, o1, o2)
        x

    member x.AppendFormat(fmt: string, o1: obj, o2: obj, o3: obj) =
        text <- text + System.String.Format(fmt, o1, o2, o3)
        x

    member x.AppendFormat(fmt: string, arr: obj[]) =
        text <- text + System.String.Format(fmt, arr)
        x

    member x.AppendFormat(provider: System.IFormatProvider, fmt: string, o: obj) =
        text <- text + System.String.Format(provider, fmt, o)
        x

    member x.AppendFormat(provider: System.IFormatProvider, fmt: string, o1: obj, o2: obj) =
        text <- text + System.String.Format(provider, fmt, o1, o2)
        x

    member x.AppendFormat(provider: System.IFormatProvider, fmt: string, o1: obj, o2: obj, o3: obj) =
        text <- text + System.String.Format(provider, fmt, o1, o2, o3)
        x

    member x.AppendFormat(provider: System.IFormatProvider, fmt: string, arr: obj[]) =
        text <- text + System.String.Format(provider, fmt, arr)
        x

    member x.AppendLine() =
        text <- text + System.Environment.NewLine
        x

    member x.AppendLine(s: string) =
        text <- text + s + System.Environment.NewLine
        x

    member x.Clear() =
        text <- ""
        x

    member x.Chars

        with get (index: int) =
            if index < 0 || index >= text.Length then
                failwith "Index was outside the bounds of the array"
            else
                text[index]

        and set (index: int) (value: char) =
            if index < 0 || index >= text.Length then
                failwith "Index was outside the bounds of the array"
            else
                text <- text.Substring(0, index) + (string<char> value) + text.Substring(index + 1)

    member x.Length = text.Length

    member x.Replace(oldValue: char, newValue: char) =
        text <- text.Replace(oldValue, newValue)
        x

    member x.Replace(oldValue: string, newValue: string) =
        text <- text.Replace(oldValue, newValue)
        x

    override _.ToString() = text

    member x.ToString(startIndex: int, length: int) = text.Substring(startIndex, length)
