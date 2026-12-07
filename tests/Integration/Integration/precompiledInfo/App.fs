module App

open Library.Types

let shape: IShape = Library.Inline.square 2.0
let twice = Library.Inline.twice 21
let plain = Library.Main.plain 1
let later = promise { return shape.Area }
