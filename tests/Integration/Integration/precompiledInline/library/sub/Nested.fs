module Nested

let own (value: int) = Library.next value + 1

let inline viaLibrary (value: int) = Library.next value
