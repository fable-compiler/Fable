module ListModule

open Fable.Core
open Native

[<CompiledName("FSharpList")>]
type LinkedList<'T> =
    val head: 'T
    val mutable tail: LinkedList<'T> option

    new(head: 'T, tail: LinkedList<'T> option)
        =
        {
            head = head
            tail = tail
        }

    // The macros name the class without an import, so they only work inside this file
    [<Emit("new FSharpList($0, $1)")>]
    static member Cons(x: 'T, xs: 'T list) : 'T list = nativeOnly

    [<Emit("new FSharpList($0, undefined)")>]
    static member internal ConsNoTail(x: 'T) : 'T list = nativeOnly

    member inline internal xs.SetConsTail(t: 'T list) = xs.tail <- Some t

    member inline internal xs.AppendConsNoTail(x: 'T) =
        let t = List.ConsNoTail x
        xs.SetConsTail t
        t

    member xs.IsEmpty = xs.tail.IsNone

    member xs.Length =
        let rec loop i (xs: 'T list) =
            match xs.tail with
            | None -> i
            | Some t -> loop (i + 1) t

        loop 0 xs

    member xs.Head =
        match xs.tail with
        | None -> invalidOp SR.inputWasEmpty
        | Some _ -> xs.head

    member xs.Tail =
        match xs.tail with
        | None -> invalidOp SR.inputWasEmpty
        | Some t -> t

    member xs.Item
        with get (index) =
            let rec loop i (xs: 'T list) =
                match xs.tail with
                | None -> invalidArg "index" SR.indexOutOfBounds
                | Some t ->
                    if i = index then
                        xs.head
                    else
                        loop (i + 1) t

            loop 0 xs

    override xs.ToString() = structuredCollectionToString "[" xs "]"

    override xs.Equals(other: obj) =
        if obj.ReferenceEquals(xs, other) then
            true
        else
            match other with
            | :? LinkedList<'T> as ys ->

                let rec loop (xs: 'T list) (ys: 'T list) =
                    match xs.tail, ys.tail with
                    | None, None -> true
                    | None, Some _ -> false
                    | Some _, None -> false
                    | Some xt, Some yt ->
                        if Unchecked.equals xs.head ys.head then
                            loop xt yt
                        else
                            false

                loop xs ys

            | _ -> false

    override xs.GetHashCode() =
        let inline combineHash i x y = (x <<< 1) + y + 631 * i
        let iMax = 18 // limit the hash

        let rec loop i h (xs: 'T list) =
            match xs.tail with
            | None -> h
            | Some t ->
                if i > iMax then
                    h
                else
                    loop (i + 1) (combineHash i h (Unchecked.hash xs.head)) t

        loop 0 0 xs

    interface IJsonSerializable with
        member this.toJSON() = Helpers.arrayFrom (this)

    interface System.IComparable with
        member xs.CompareTo(other: obj) =
            match other with
            | :? LinkedList<'T> as ys ->

                let rec loop (xs: 'T list) (ys: 'T list) =
                    match xs.tail, ys.tail with
                    | None, None -> 0
                    | None, Some _ -> -1
                    | Some _, None -> 1
                    | Some xt, Some yt ->
                        let c = Unchecked.compare xs.head ys.head

                        if c = 0 then
                            loop xt yt
                        else
                            c

                loop xs ys

            | _ -> 1

    interface System.Collections.Generic.IEnumerable<'T> with
        member xs.GetEnumerator() : System.Collections.Generic.IEnumerator<'T> =
            new ListEnumerator<'T>(xs) :> System.Collections.Generic.IEnumerator<'T>

    interface System.Collections.IEnumerable with
        member xs.GetEnumerator() : System.Collections.IEnumerator =
            ((xs :> System.Collections.Generic.IEnumerable<'T>).GetEnumerator() :> System.Collections.IEnumerator)

and ListEnumerator<'T>(xs: 'T list) =
    let mutable it = xs
    let mutable current = Unchecked.defaultof<'T>

    interface System.Collections.Generic.IEnumerator<'T> with
        member _.Current = current

    interface System.Collections.IEnumerator with
        member _.Current = box (current)

        member _.MoveNext() =
            match it.tail with
            | None -> false
            | Some t ->
                current <- it.head
                it <- t
                true

        member _.Reset() =
            it <- xs
            current <- Unchecked.defaultof<'T>

    interface System.IDisposable with
        member _.Dispose() = ()

and 'T list = LinkedList<'T>
and List<'T> = LinkedList<'T>

// F# has no generic values, so the shared node is typed obj and cast per use
let private emptyNode: LinkedList<obj> = List.ConsNoTail(Unchecked.defaultof<obj>)

let empty<'T> () : 'T list = unbox<'T list> emptyNode

// Builders mutate the tail of their root node, so it must not be the shared empty node
let inline private newRoot<'T> () : 'T list =
    List.ConsNoTail(Unchecked.defaultof<'T>)

// Valid on a non-empty list: a reference-type option is erased, so tail holds the node; the cast is for tsc.
[<Emit("($0.tail as any)")>]
let inline private uncheckedTail (xs: 'T list) : 'T list = nativeOnly

// [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
// [<RequireQualifiedAccess>]
// module List =

let indexNotFound () =
    raise (System.Collections.Generic.KeyNotFoundException(SR.keyNotFoundAlt))

let private differentLengths (paramName: string) =
    invalidArg paramName "The lists had different lengths."

let cons (x: 'T) (xs: 'T list) = List.Cons(x, xs)

let singleton x = List.Cons(x, empty ())

let isEmpty (xs: 'T list) = xs.IsEmpty

let length (xs: 'T list) = xs.Length

let head (xs: 'T list) =
    match xs.tail with
    | None -> invalidArg "list" SR.inputWasEmpty
    | Some _ -> xs.head

let tryHead (xs: 'T list) =
    if xs.IsEmpty then
        None
    else
        Some xs.Head

let tail (xs: 'T list) =
    match xs.tail with
    | None -> invalidArg "list" SR.inputWasEmpty
    | Some t -> t

let rec tryLast (xs: 'T list) =
    if xs.IsEmpty then
        None
    else
        let t = xs.Tail

        if t.IsEmpty then
            Some xs.Head
        else
            tryLast t

let last (xs: 'T list) =
    match tryLast xs with
    | Some x -> x
    | None -> invalidArg "list" SR.inputWasEmpty

let compareWith (comparer: 'T -> 'T -> int) (xs: 'T list) (ys: 'T list) : int =
    let rec loop (xs: 'T list) (ys: 'T list) =
        match xs.IsEmpty, ys.IsEmpty with
        | true, true -> 0
        | true, false -> -1
        | false, true -> 1
        | false, false ->
            let c = comparer xs.Head ys.Head

            if c = 0 then
                loop xs.Tail ys.Tail
            else
                c

    loop xs ys

let toArray (xs: 'T list) : 'T[] =
    let res = ResizeArray<'T>()
    let mutable xs = xs

    while not xs.IsEmpty do
        res.Add(xs.head)
        xs <- xs.Tail

    Helpers.asArray res

// let rec fold (folder: 'State -> 'T -> 'State) (state: 'State) (xs: 'T list) =
//     if xs.IsEmpty then state
//     else fold folder (folder state xs.Head) xs.Tail

let fold<'T, 'State> (folder: 'State -> 'T -> 'State) (state: 'State) (xs: 'T list) =
    let mutable acc = state
    let mutable xs = xs

    while xs.tail.IsSome do
        acc <- folder acc xs.head
        xs <- uncheckedTail xs

    acc

let reverse (xs: 'T list) =
    let mutable acc = empty ()
    let mutable xs = xs

    while xs.tail.IsSome do
        acc <- List.Cons(xs.head, acc)
        xs <- uncheckedTail xs

    acc

let foldBack<'T, 'State> (folder: 'T -> 'State -> 'State) (xs: 'T list) (state: 'State) =
    // fold (fun acc x -> folder x acc) state (reverse xs)
    Array.foldBack folder (toArray xs) state

let foldIndexed (folder: int -> 'State -> 'T -> 'State) (state: 'State) (xs: 'T list) =
    let mutable i = 0
    let mutable acc = state
    let mutable xs = xs

    while xs.tail.IsSome do
        acc <- folder i acc xs.head
        i <- i + 1
        xs <- uncheckedTail xs

    acc

// let rec fold2 (folder: 'State -> 'T1 -> 'T2 -> 'State) (state: 'State) (xs: 'T1 list) (ys: 'T2 list) =
//     if xs.IsEmpty || ys.IsEmpty then state
//     else fold2 folder (folder state xs.Head ys.Head) xs.Tail ys.Tail

let fold2<'T1, 'T2, 'State> (folder: 'State -> 'T1 -> 'T2 -> 'State) (state: 'State) (xs: 'T1 list) (ys: 'T2 list) =
    let mutable acc = state
    let mutable xs = xs
    let mutable ys = ys

    while xs.tail.IsSome && ys.tail.IsSome do
        acc <- folder acc xs.head ys.head
        xs <- uncheckedTail xs
        ys <- uncheckedTail ys

    if xs.tail.IsSome then
        differentLengths "list2"
    elif not ys.IsEmpty then
        differentLengths "list1"

    acc

let foldBack2<'T1, 'T2, 'State> (folder: 'T1 -> 'T2 -> 'State -> 'State) (xs: 'T1 list) (ys: 'T2 list) (state: 'State) =
    // fold2 (fun acc x y -> folder x y acc) state (reverse xs) (reverse ys)
    let xs = toArray xs
    let ys = toArray ys

    if xs.Length <> ys.Length then
        differentLengths (
            if xs.Length = 0 then
                "list1"
            elif ys.Length = 0 then
                "list2"
            else
                "list1, list2"
        )

    Array.foldBack2 folder xs ys state

let unfold (generator: 'State -> ('T * 'State) option) (state: 'State) =
    let rec loop acc (node: 'T list) =
        match generator acc with
        | None -> node
        | Some(x, acc) -> loop acc (node.AppendConsNoTail x)

    let root = newRoot ()
    let node = loop state root
    node.SetConsTail(empty ())
    root.Tail

let iterate action (xs: 'T list) =
    let mutable xs = xs

    while xs.tail.IsSome do
        action xs.head
        xs <- uncheckedTail xs

let iterate2 action xs ys =
    fold2 (fun () x y -> action x y) () xs ys

let iterateIndexed action (xs: 'T list) =
    let mutable i = 0
    let mutable xs = xs

    while xs.tail.IsSome do
        action i xs.head
        i <- i + 1
        xs <- uncheckedTail xs

let iterateIndexed2 action xs ys =
    fold2
        (fun i x y ->
            action i x y
            i + 1
        )
        0
        xs
        ys
    |> ignore

let toSeq (xs: 'T list) : 'T seq =
    xs :> System.Collections.Generic.IEnumerable<'T>

let ofArrayWithTail (xs: 'T[]) (tail: 'T list) =
    let mutable res = tail

    for i = xs.Length - 1 downto 0 do
        res <- List.Cons(xs.[i], res)

    res

let ofArray (xs: 'T[]) = ofArrayWithTail xs (empty ())

let ofSeq (xs: seq<'T>) : 'T list =
    match xs with
    | :? array<'T> as xs -> ofArray xs
    | :? list<'T> as xs -> xs
    | _ ->
        let root = newRoot ()
        let mutable node = root

        for x in xs do
            node <- node.AppendConsNoTail x

        node.SetConsTail(empty ())
        root.Tail

let concat (lists: seq<'T list>) =
    let root = newRoot ()
    let mutable node = root

    let action (xs: 'T list) =
        let mutable xs = xs

        while xs.tail.IsSome do
            node <- node.AppendConsNoTail xs.head
            xs <- uncheckedTail xs

    match lists with
    | :? array<'T list> as xs -> Array.iter action xs
    | :? list<'T list> as xs -> iterate action xs
    | _ ->
        for xs in lists do
            action xs

    node.SetConsTail(empty ())
    root.Tail

let scan (folder: 'State -> 'T -> 'State) (state: 'State) (xs: 'T list) =
    let root = newRoot ()
    let mutable node = root.AppendConsNoTail state
    let mutable acc = state
    let mutable xs = xs

    while xs.tail.IsSome do
        acc <- folder acc xs.head
        node <- node.AppendConsNoTail acc
        xs <- uncheckedTail xs

    node.SetConsTail(empty ())
    uncheckedTail root

let scanBack (folder: 'T -> 'State -> 'State) (xs: 'T list) (state: 'State) =
    Array.scanBack folder (toArray xs) state |> ofArray

let append (xs: 'T list) (ys: 'T list) =
    let root = newRoot ()
    let mutable node = root
    let mutable rest = xs

    while rest.tail.IsSome do
        node <- node.AppendConsNoTail rest.head
        rest <- uncheckedTail rest

    node.SetConsTail ys
    root.Tail

let collect (mapping: 'T -> 'U list) (xs: 'T list) =
    let root = newRoot ()
    let mutable node = root
    let mutable ys = xs

    while ys.tail.IsSome do
        let mutable zs = mapping ys.head

        while zs.tail.IsSome do
            node <- node.AppendConsNoTail zs.head
            zs <- uncheckedTail zs

        ys <- uncheckedTail ys

    node.SetConsTail(empty ())
    uncheckedTail root

let inline private mapIndexedWith ([<InlineIfLambda>] mapping: int -> 'T -> 'U) (xs: 'T list) =
    let root = newRoot ()
    let mutable node = root
    let mutable i = 0
    let mutable xs = xs

    while xs.tail.IsSome do
        node <- node.AppendConsNoTail(mapping i xs.head)
        i <- i + 1
        xs <- uncheckedTail xs

    node.SetConsTail(empty ())
    uncheckedTail root

let mapIndexed (mapping: int -> 'T -> 'U) (xs: 'T list) = mapIndexedWith mapping xs

let map (mapping: 'T -> 'U) (xs: 'T list) =
    let root = newRoot ()
    let mutable node = root
    let mutable xs = xs

    while xs.tail.IsSome do
        node <- node.AppendConsNoTail(mapping xs.head)
        xs <- uncheckedTail xs

    node.SetConsTail(empty ())
    uncheckedTail root

let indexed xs = mapIndexedWith (fun i x -> (i, x)) xs

let inline private map2With ([<InlineIfLambda>] mapping: 'T1 -> 'T2 -> 'U) (xs: 'T1 list) (ys: 'T2 list) =
    let root = newRoot ()
    let mutable node = root
    let mutable xs = xs
    let mutable ys = ys

    while xs.tail.IsSome && ys.tail.IsSome do
        node <- node.AppendConsNoTail(mapping xs.head ys.head)
        xs <- uncheckedTail xs
        ys <- uncheckedTail ys

    if xs.tail.IsSome then
        differentLengths "list2"
    elif ys.tail.IsSome then
        differentLengths "list1"

    node.SetConsTail(empty ())
    uncheckedTail root

let map2 (mapping: 'T1 -> 'T2 -> 'U) (xs: 'T1 list) (ys: 'T2 list) = map2With mapping xs ys

let mapIndexed2 (mapping: int -> 'T1 -> 'T2 -> 'U) (xs: 'T1 list) (ys: 'T2 list) =
    let rec loop i (acc: 'U list) (xs: 'T1 list) (ys: 'T2 list) =
        if xs.IsEmpty || ys.IsEmpty then
            if not xs.IsEmpty then
                differentLengths "list2"
            elif not ys.IsEmpty then
                differentLengths "list1"

            acc
        else
            let node = acc.AppendConsNoTail(mapping i xs.Head ys.Head)
            loop (i + 1) node xs.Tail ys.Tail

    let root = newRoot ()
    let node = loop 0 root xs ys
    node.SetConsTail(empty ())
    root.Tail

let map3 (mapping: 'T1 -> 'T2 -> 'T3 -> 'U) (xs: 'T1 list) (ys: 'T2 list) (zs: 'T3 list) =
    let rec loop (acc: 'U list) (xs: 'T1 list) (ys: 'T2 list) (zs: 'T3 list) =
        if xs.IsEmpty || ys.IsEmpty || zs.IsEmpty then
            if not (xs.IsEmpty && ys.IsEmpty && zs.IsEmpty) then
                differentLengths "list1, list2, list3"

            acc
        else
            let node = acc.AppendConsNoTail(mapping xs.Head ys.Head zs.Head)
            loop node xs.Tail ys.Tail zs.Tail

    let root = newRoot ()
    let node = loop root xs ys zs
    node.SetConsTail(empty ())
    root.Tail

let mapFold (mapping: 'State -> 'T -> 'Result * 'State) (state: 'State) (xs: 'T list) =
    let root = newRoot ()
    let mutable node = root
    let mutable acc = state
    let mutable xs = xs

    while xs.tail.IsSome do
        let r, st = mapping acc xs.head
        node <- node.AppendConsNoTail r
        acc <- st
        xs <- uncheckedTail xs

    node.SetConsTail(empty ())
    uncheckedTail root, acc

let mapFoldBack (mapping: 'T -> 'State -> 'Result * 'State) (xs: 'T list) (state: 'State) =
    let results, state = mapFold (fun acc x -> mapping x acc) state (reverse xs)
    reverse results, state

let tryPick (f: 'T -> 'U option) (xs: 'T list) =
    let mutable xs = xs
    let mutable res = None

    while res.IsNone && xs.tail.IsSome do
        res <- f xs.head
        xs <- uncheckedTail xs

    res

let pick f xs =
    match tryPick f xs with
    | Some x -> x
    | None -> indexNotFound ()

let tryFind f (xs: 'T list) =
    let mutable xs = xs

    while xs.tail.IsSome && not (f xs.head) do
        xs <- uncheckedTail xs

    if xs.tail.IsSome then
        Some xs.head
    else
        None

let find f (xs: 'T list) =
    let mutable xs = xs

    while xs.tail.IsSome && not (f xs.head) do
        xs <- uncheckedTail xs

    if xs.tail.IsSome then
        xs.head
    else
        indexNotFound ()

let tryFindBack f xs = xs |> toArray |> Array.tryFindBack f

let findBack f xs =
    match tryFindBack f xs with
    | Some x -> x
    | None -> indexNotFound ()

let tryFindIndex f (xs: 'T list) : int option =
    let mutable i = 0
    let mutable xs = xs

    while xs.tail.IsSome && not (f xs.head) do
        i <- i + 1
        xs <- uncheckedTail xs

    if xs.tail.IsSome then
        Some i
    else
        None

let findIndex f xs : int =
    match tryFindIndex f xs with
    | Some x -> x
    | None ->
        indexNotFound ()
        -1

let tryFindIndexBack f xs : int option =
    xs |> toArray |> Array.tryFindIndexBack f

let findIndexBack f xs : int =
    match tryFindIndexBack f xs with
    | Some x -> x
    | None ->
        indexNotFound ()
        -1

let tryItem n (xs: 'T list) =
    let rec loop i (xs: 'T list) =
        if xs.IsEmpty then
            None
        else if i = n then
            Some xs.Head
        else
            loop (i + 1) xs.Tail

    loop 0 xs

let item n (xs: 'T list) = xs.Item(n)

let filter f (xs: 'T list) =
    let root = newRoot ()
    let mutable node = root
    let mutable xs = xs

    while xs.tail.IsSome do
        let x = xs.head

        if f x then
            node <- node.AppendConsNoTail x

        xs <- uncheckedTail xs

    node.SetConsTail(empty ())
    uncheckedTail root

let partition f (xs: 'T list) =
    let root1, root2 = newRoot (), newRoot ()
    let mutable node1 = root1
    let mutable node2 = root2
    let mutable xs = xs

    while xs.tail.IsSome do
        let x = xs.head

        if f x then
            node1 <- node1.AppendConsNoTail x
        else
            node2 <- node2.AppendConsNoTail x

        xs <- uncheckedTail xs

    node1.SetConsTail(empty ())
    node2.SetConsTail(empty ())
    uncheckedTail root1, uncheckedTail root2

let partitionWith (partitioner: 'T -> Choice<'T1, 'T2>) (xs: 'T list) : 'T1 list * 'T2 list =
    let root1, root2 = newRoot (), newRoot ()
    let mutable node1 = root1
    let mutable node2 = root2

    for x in xs do
        match partitioner x with
        | Choice1Of2 x -> node1 <- node1.AppendConsNoTail x
        | Choice2Of2 x -> node2 <- node2.AppendConsNoTail x

    node1.SetConsTail(empty ())
    node2.SetConsTail(empty ())
    root1.Tail, root2.Tail

let choose<'T, 'U> (f: 'T -> 'U option) (xs: 'T list) =
    let root = newRoot ()
    let mutable node = root
    let mutable xs = xs

    while xs.tail.IsSome do
        match f xs.head with
        | Some y -> node <- node.AppendConsNoTail y
        | None -> ()

        xs <- uncheckedTail xs

    node.SetConsTail(empty ())
    uncheckedTail root

let contains (value: 'T) (xs: 'T list) ([<Inject>] eq: System.Collections.Generic.IEqualityComparer<'T>) =
    tryFindIndex (fun v -> eq.Equals(value, v)) xs |> Option.isSome

let initialize n (f: int -> 'T) =
    if n < 0 then
        invalidArg "count" SR.inputMustBeNonNegative

    let root = newRoot ()
    let mutable node = root

    for i = 0 to n - 1 do
        node <- node.AppendConsNoTail(f i)

    node.SetConsTail(empty ())
    root.Tail

let replicate n x = initialize n (fun _ -> x)

let reduce f (xs: 'T list) =
    if xs.IsEmpty then
        invalidArg "list" SR.inputWasEmpty
    else
        fold f (head xs) (tail xs)

let reduceBack f (xs: 'T list) =
    if xs.IsEmpty then
        invalidArg "list" SR.inputWasEmpty
    else
        let arr = toArray xs
        let mutable acc = arr.[arr.Length - 1]

        for i = arr.Length - 2 downto 0 do
            acc <- f arr.[i] acc

        acc

let forAll f (xs: 'T list) =
    let mutable xs = xs

    while xs.tail.IsSome && f xs.head do
        xs <- uncheckedTail xs

    xs.tail.IsNone

let rec forAll2 (f: 'T1 -> 'T2 -> bool) (xs: 'T1 list) (ys: 'T2 list) =
    match xs.IsEmpty, ys.IsEmpty with
    | true, true -> true
    | false, false -> f xs.Head ys.Head && forAll2 f xs.Tail ys.Tail
    | true, false -> differentLengths "list1"
    | false, true -> differentLengths "list2"

let exists f (xs: 'T list) =
    let mutable xs = xs

    while xs.tail.IsSome && not (f xs.head) do
        xs <- uncheckedTail xs

    xs.tail.IsSome

let rec exists2 (f: 'T1 -> 'T2 -> bool) (xs: 'T1 list) (ys: 'T2 list) =
    match xs.IsEmpty, ys.IsEmpty with
    | true, true -> false
    | false, false -> f xs.Head ys.Head || exists2 f xs.Tail ys.Tail
    | _ -> differentLengths "list2"

let unzip (xs: ('T1 * 'T2) list) =
    let root1, root2 = newRoot (), newRoot ()
    let mutable node1 = root1
    let mutable node2 = root2
    let mutable xs = xs

    while xs.tail.IsSome do
        let x, y = xs.head
        node1 <- node1.AppendConsNoTail x
        node2 <- node2.AppendConsNoTail y
        xs <- uncheckedTail xs

    node1.SetConsTail(empty ())
    node2.SetConsTail(empty ())
    uncheckedTail root1, uncheckedTail root2

let unzip3 (xs: ('T1 * 'T2 * 'T3) list) =
    let root1, root2, root3 = newRoot (), newRoot (), newRoot ()
    let mutable node1 = root1
    let mutable node2 = root2
    let mutable node3 = root3
    let mutable xs = xs

    while xs.tail.IsSome do
        let x, y, z = xs.head
        node1 <- node1.AppendConsNoTail x
        node2 <- node2.AppendConsNoTail y
        node3 <- node3.AppendConsNoTail z
        xs <- uncheckedTail xs

    node1.SetConsTail(empty ())
    node2.SetConsTail(empty ())
    node3.SetConsTail(empty ())
    uncheckedTail root1, uncheckedTail root2, uncheckedTail root3

let zip xs ys = map2With (fun x y -> x, y) xs ys

let zip3 xs ys zs = map3 (fun x y z -> x, y, z) xs ys zs

let sortWith (comparer: 'T -> 'T -> int) (xs: 'T list) =
    let arr = toArray xs
    Array.sortInPlaceWith comparer arr // Note: In JS this sort is stable
    arr |> ofArray

let sort (xs: 'T list) ([<Inject>] comparer: System.Collections.Generic.IComparer<'T>) =
    sortWith (fun (x: 'T) (y: 'T) -> comparer.Compare(x, y)) xs

let sortBy (projection: 'T -> 'U) (xs: 'T list) ([<Inject>] comparer: System.Collections.Generic.IComparer<'U>) =
    let arr = toArray xs
    ArrayModule.sortInPlaceBy projection arr comparer
    arr |> ofArray

let sortDescending (xs: 'T list) ([<Inject>] comparer: System.Collections.Generic.IComparer<'T>) =
    sortWith (fun (x: 'T) (y: 'T) -> comparer.Compare(x, y) * -1) xs

let sortByDescending
    (projection: 'T -> 'U)
    (xs: 'T list)
    ([<Inject>] comparer: System.Collections.Generic.IComparer<'U>)
    =
    sortWith (fun x y -> comparer.Compare(projection x, projection y) * -1) xs

let sum (xs: 'T list) ([<Inject>] adder: IGenericAdder<'T>) : 'T =
    fold (fun acc x -> adder.Add(acc, x)) (adder.GetZero()) xs

let sumBy (f: 'T -> 'U) (xs: 'T list) ([<Inject>] adder: IGenericAdder<'U>) : 'U =
    fold (fun acc x -> adder.Add(acc, f x)) (adder.GetZero()) xs

let maxBy (projection: 'T -> 'U) (xs: 'T list) ([<Inject>] comparer: System.Collections.Generic.IComparer<'U>) : 'T =
    let mutable acc = head xs
    let mutable accv = projection acc
    let mutable xs = tail xs

    while not xs.IsEmpty do
        let x = head xs
        let v = projection x

        if comparer.Compare(v, accv) > 0 then
            acc <- x
            accv <- v

        xs <- xs.Tail

    acc

let max xs ([<Inject>] comparer: System.Collections.Generic.IComparer<'T>) : 'T =
    reduce
        (fun x y ->
            if comparer.Compare(y, x) > 0 then
                y
            else
                x
        )
        xs

let minBy (projection: 'T -> 'U) (xs: 'T list) ([<Inject>] comparer: System.Collections.Generic.IComparer<'U>) : 'T =
    let mutable acc = head xs
    let mutable accv = projection acc
    let mutable xs = tail xs

    while not xs.IsEmpty do
        let x = head xs
        let v = projection x

        if comparer.Compare(v, accv) < 0 then
            acc <- x
            accv <- v

        xs <- xs.Tail

    acc

let min (xs: 'T list) ([<Inject>] comparer: System.Collections.Generic.IComparer<'T>) : 'T =
    reduce
        (fun x y ->
            if comparer.Compare(y, x) < 0 then
                y
            else
                x
        )
        xs

let average (xs: 'T list) ([<Inject>] averager: IGenericAverager<'T>) : 'T =
    if xs.IsEmpty then
        invalidArg "source" SR.inputSequenceEmpty

    let mutable count = 0

    let folder acc x =
        count <- count + 1
        averager.Add(acc, x)

    let total = fold folder (averager.GetZero()) xs
    averager.DivideByInt(total, count)

let averageBy (f: 'T -> 'U) (xs: 'T list) ([<Inject>] averager: IGenericAverager<'U>) : 'U =
    if xs.IsEmpty then
        invalidArg "source" SR.inputSequenceEmpty

    let mutable count = 0

    let inline folder acc x =
        count <- count + 1
        averager.Add(acc, f x)

    let total = fold folder (averager.GetZero()) xs
    averager.DivideByInt(total, count)

let permute f (xs: 'T list) =
    toArray xs |> Array.permute f |> ofArray

let chunkBySize (chunkSize: int) (xs: 'T list) : 'T list list =
    toArray xs |> Array.chunkBySize chunkSize |> Array.map ofArray |> ofArray

let allPairs (xs: 'T1 list) (ys: 'T2 list) : ('T1 * 'T2) list =
    let root = newRoot ()
    let mutable node = root

    iterate (fun x -> iterate (fun y -> node <- node.AppendConsNoTail(x, y)) ys) xs

    node.SetConsTail(empty ())
    root.Tail

let rec skip count (xs: 'T list) =
    if count <= 0 then
        xs
    elif xs.IsEmpty then
        raise (System.ArgumentOutOfRangeException("count", "The index is outside the legal range."))
    else
        skip (count - 1) xs.Tail

let rec skipWhile predicate (xs: 'T list) =
    if xs.IsEmpty then
        xs
    elif not (predicate xs.Head) then
        xs
    else
        skipWhile predicate xs.Tail

let take count (xs: 'T list) =
    if count < 0 then
        invalidArg "count" SR.inputMustBeNonNegative

    let rec loop i (acc: 'T list) (xs: 'T list) =
        if i <= 0 then
            acc
        elif xs.IsEmpty then
            invalidOp SR.notEnoughElements
        else
            loop (i - 1) (acc.AppendConsNoTail xs.Head) xs.Tail

    let root = newRoot ()
    let node = loop count root xs
    node.SetConsTail(empty ())
    root.Tail

let takeWhile predicate (xs: 'T list) =
    let rec loop (acc: 'T list) (xs: 'T list) =
        if xs.IsEmpty then
            acc
        elif not (predicate xs.Head) then
            acc
        else
            loop (acc.AppendConsNoTail xs.Head) xs.Tail

    let root = newRoot ()
    let node = loop root xs
    node.SetConsTail(empty ())
    root.Tail

let truncate count (xs: 'T list) =
    let rec loop i (acc: 'T list) (xs: 'T list) =
        if i <= 0 then
            acc
        elif xs.IsEmpty then
            acc
        else
            loop (i - 1) (acc.AppendConsNoTail xs.Head) xs.Tail

    let root = newRoot ()
    let node = loop count root xs
    node.SetConsTail(empty ())
    root.Tail

let getSlice (startIndex: int option) (endIndex: int option) (xs: 'T list) =
    let len = length xs

    let startIndex =
        let index = defaultArg startIndex 0

        if index < 0 then
            0
        else
            index

    let endIndex =
        let index = defaultArg endIndex (len - 1)

        if index >= len then
            len - 1
        else
            index

    if endIndex < startIndex then
        (empty ())
    else
        xs |> skip startIndex |> take (endIndex - startIndex + 1)

let splitAt index (xs: 'T list) =
    if index < 0 then
        invalidArg "index" SR.inputMustBeNonNegative

    if index > xs.Length then
        invalidOp SR.notEnoughElements

    take index xs, skip index xs

let exactlyOne (xs: 'T list) =
    if xs.IsEmpty then
        invalidArg "list" SR.inputSequenceEmpty
    else if xs.Tail.IsEmpty then
        xs.Head
    else
        invalidArg "list" SR.inputSequenceTooLong

let tryExactlyOne (xs: 'T list) =
    if not (xs.IsEmpty) && xs.Tail.IsEmpty then
        Some(xs.Head)
    else
        None

let where predicate (xs: 'T list) = filter predicate xs

let pairwise (xs: 'T list) = toArray xs |> Array.pairwise |> ofArray

let windowed (windowSize: int) (xs: 'T list) : 'T list list =
    toArray xs |> Array.windowed windowSize |> Array.map ofArray |> ofArray

let splitInto (chunks: int) (xs: 'T list) : 'T list list =
    toArray xs |> Array.splitInto chunks |> Array.map ofArray |> ofArray

let transpose (lists: seq<'T list>) : 'T list list =
    lists
    |> Array.ofSeq
    |> Array.map toArray
    |> Array.transpose
    |> Array.map ofArray
    |> ofArray

// let init = initialize
// let iter = iterate
// let iter2 = iterate2
// let iteri = iterateIndexed
// let iteri2 = iterateIndexed2
// let forall = forAll
// let forall2 = forAll2
// let mapi = mapIndexed
// let mapi2 = mapIndexed2
// let rev = reverse

let insertAt (index: int) (y: 'T) (xs: 'T list) : 'T list =
    let mutable i = -1
    let mutable isDone = false

    let result =
        (empty (), xs)
        ||> fold (fun acc x ->
            i <- i + 1

            if i = index then
                isDone <- true
                List.Cons(x, List.Cons(y, acc))
            else
                List.Cons(x, acc)
        )

    let result =
        if isDone then
            result
        elif i + 1 = index then
            List.Cons(y, result)
        else
            invalidArg "index" SR.indexOutOfBounds

    reverse result

let insertManyAt (index: int) (ys: seq<'T>) (xs: 'T list) : 'T list =
    let mutable i = -1
    let mutable isDone = false
    let ys = reverse (ofSeq ys)

    let result =
        (empty (), xs)
        ||> fold (fun acc x ->
            i <- i + 1

            if i = index then
                isDone <- true
                List.Cons(x, append ys acc)
            else
                List.Cons(x, acc)
        )

    let result =
        if isDone then
            result
        elif i + 1 = index then
            append ys result
        else
            invalidArg "index" SR.indexOutOfBounds

    reverse result

let removeAt (index: int) (xs: 'T list) : 'T list =
    let mutable i = -1
    let mutable isDone = false

    let ys =
        xs
        |> filter (fun _ ->
            i <- i + 1

            if i = index then
                isDone <- true
                false
            else
                true
        )

    if not isDone then
        invalidArg "index" SR.indexOutOfBounds

    ys

let removeManyAt (index: int) (count: int) (xs: 'T list) : 'T list =
    if index < 0 then
        invalidArg "index" "index must be within bounds of the list"

    let endIndex = index + count
    let mutable i = -1

    let ys =
        xs
        |> filter (fun _ ->
            i <- i + 1
            i < index || i >= endIndex
        )

    if endIndex > i + 1 then
        invalidArg "index" "index must be within bounds of the list"

    ys

let updateAt (index: int) (y: 'T) (xs: 'T list) : 'T list =
    let mutable isDone = false

    let ys =
        xs
        |> mapIndexed (fun i x ->
            if i = index then
                isDone <- true
                y
            else
                x
        )

    if not isDone then
        invalidArg "index" SR.indexOutOfBounds

    ys

let randomShuffleBy (randomizer: unit -> float) (xs: 'T list) : 'T list =
    let arr = toArray xs
    Array.randomShuffleInPlaceBy randomizer arr
    ofArray arr

let randomShuffleWith (random: System.Random) (xs: 'T list) : 'T list =
    randomShuffleBy (fun () -> random.NextDouble()) xs

let randomShuffle (xs: 'T list) : 'T list = randomShuffleWith (System.Random()) xs

let randomChoiceBy (randomizer: unit -> float) (xs: 'T list) : 'T =
    if isEmpty xs then
        invalidArg "source" SR.inputSequenceEmpty

    toArray xs |> Array.randomChoiceBy randomizer

let randomChoiceWith (random: System.Random) (xs: 'T list) : 'T =
    randomChoiceBy (fun () -> random.NextDouble()) xs

let randomChoice (xs: 'T list) : 'T = randomChoiceWith (System.Random()) xs

let randomChoicesBy (randomizer: unit -> float) (count: int) (xs: 'T list) : 'T list =
    toArray xs |> Array.randomChoicesBy randomizer count |> ofArray

let randomChoicesWith (random: System.Random) (count: int) (xs: 'T list) : 'T list =
    randomChoicesBy (fun () -> random.NextDouble()) count xs

let randomChoices (count: int) (xs: 'T list) : 'T list =
    randomChoicesWith (System.Random()) count xs

let randomSampleBy (randomizer: unit -> float) (count: int) (xs: 'T list) : 'T list =
    toArray xs |> Array.randomSampleBy randomizer count |> ofArray

let randomSampleWith (random: System.Random) (count: int) (xs: 'T list) : 'T list =
    randomSampleBy (fun () -> random.NextDouble()) count xs

let randomSample (count: int) (xs: 'T list) : 'T list =
    randomSampleWith (System.Random()) count xs
