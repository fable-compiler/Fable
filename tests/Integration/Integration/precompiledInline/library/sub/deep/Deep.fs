module Deep

let own (value: int) = Library.next value + 2

let inline viaBoth (value: int) =
    Library.next value + Nested.own value + own value

let inline viaNested (value: int) = Nested.viaLibrary value
