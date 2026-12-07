module Library.Inline

open Library.Types

let inline twice (value: int) = value * 2

let inline square (side: float) =
    { new IShape with
        member _.Area = side * side
    }
