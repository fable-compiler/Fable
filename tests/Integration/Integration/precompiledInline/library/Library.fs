module Library

let inline parse (text: string) =
    match System.Int32.TryParse text with
    | true, value -> value
    | _ -> 0

let next (value: int) = value + 1
