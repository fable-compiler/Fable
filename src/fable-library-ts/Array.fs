module ArrayModule

// Disables warn:1204 raised by use of LanguagePrimitives.ErrorStrings.*
#nowarn "1204"

open System.Collections.Generic
open Fable.Core
open Fable.Core.JsInterop

open Native
open Native.Helpers

let private indexNotFound () =
    raise (KeyNotFoundException(SR.keyNotFoundAlt))

let private differentLengths (paramName: string) =
    invalidArg paramName "The arrays have different lengths."

let private checkNonNull (paramName: string) (array: 'T[]) =
    if isNull (box array) then
        nullArg paramName

// Pay attention when benchmarking to append and filter functions below
// if implementing via native JS array .concat() and .filter() do not fall behind due to js-native transitions.

// Don't use native JS Array.prototype.concat as it doesn't work with typed arrays
let append (array1: 'T[]) (array2: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) : 'T[] =
    let len1 = array1.Length
    let len2 = array2.Length
    let newArray = allocateArrayFromCons cons (len1 + len2)

    for i = 0 to len1 - 1 do
        arraySetItemImpl newArray i array1.[i]

    for i = 0 to len2 - 1 do
        arraySetItemImpl newArray (i + len1) array2.[i]

    newArray

let private filterTypedArray (predicate: 'T -> bool) (array: 'T[]) : 'T[] =
    let matches = ResizeArray<'T>()

    for i = 0 to array.Length - 1 do
        let x = arrayAccessImpl i array

        if predicate x then
            pushImpl matches x |> ignore

    let matches = asArray matches
    let res = allocateArrayFrom array matches.Length

    for i = 0 to matches.Length - 1 do
        arraySetItemImpl res i (arrayAccessImpl i matches)

    res

let filter (predicate: 'T -> bool) (array: 'T[]) =
    if isTypedArrayImpl array then
        filterTypedArray predicate array
    else
        filterImpl predicate array

// intentionally returns target instead of unit
let fill (target: 'T[]) (targetIndex: int) (count: int) (value: 'T) : 'T[] =
    checkNonNull "target" target

    if targetIndex < 0 then
        invalidArg "targetIndex" SR.inputMustBeNonNegative

    if count < 0 then
        invalidArg "count" SR.inputMustBeNonNegative

    // .NET fills up to the end of the array before raising, this checks first
    if count > 0 && targetIndex + count > target.Length then
        raise (System.IndexOutOfRangeException())

    fillImpl target value targetIndex count

let getSubArray (array: 'T[]) (start: int) (count: int) : 'T[] =
    checkNonNull "array" array

    if start < 0 then
        invalidArg "startIndex" SR.inputMustBeNonNegative

    if count < 0 then
        invalidArg "count" SR.inputMustBeNonNegative

    if start + count > array.Length then
        raise (System.ArgumentOutOfRangeException("count", "The index is outside the legal range."))

    subArrayImpl array start count

let last (array: 'T[]) =
    if array.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString

    array.[array.Length - 1]

let tryLast (array: 'T[]) =
    if array.Length = 0 then
        None
    else
        Some array.[array.Length - 1]

let mapIndexed (f: int -> 'T -> 'U) (source: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'U>) : 'U[] =
    let len = source.Length
    let target = allocateArrayFromCons cons len

    for i = 0 to (len - 1) do
        arraySetItemImpl target i (f i source.[i])

    target

let map (f: 'T -> 'U) (source: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'U>) : 'U[] =
    let len = source.Length
    let target = allocateArrayFromCons cons len

    for i = 0 to (len - 1) do
        arraySetItemImpl target i (f source.[i])

    target

let mapIndexed2
    (f: int -> 'T1 -> 'T2 -> 'U)
    (source1: 'T1[])
    (source2: 'T2[])
    ([<OptionalArgument; Inject>] cons: Cons<'U>)
    : 'U[]
    =
    if source1.Length <> source2.Length then
        differentLengths "array1"

    let result = allocateArrayFromCons cons source1.Length

    for i = 0 to source1.Length - 1 do
        arraySetItemImpl result i (f i source1.[i] source2.[i])

    result

let map2 (f: 'T1 -> 'T2 -> 'U) (source1: 'T1[]) (source2: 'T2[]) ([<OptionalArgument; Inject>] cons: Cons<'U>) : 'U[] =
    if source1.Length <> source2.Length then
        differentLengths "array1"

    let result = allocateArrayFromCons cons source1.Length

    for i = 0 to source1.Length - 1 do
        arraySetItemImpl result i (f source1.[i] source2.[i])

    result

let mapIndexed3
    (f: int -> 'T1 -> 'T2 -> 'T3 -> 'U)
    (source1: 'T1[])
    (source2: 'T2[])
    (source3: 'T3[])
    ([<OptionalArgument; Inject>] cons: Cons<'U>)
    : 'U[]
    =
    if source1.Length <> source2.Length || source2.Length <> source3.Length then
        differentLengths "array1, array2, array3"

    let result = allocateArrayFromCons cons source1.Length

    for i = 0 to source1.Length - 1 do
        arraySetItemImpl result i (f i source1.[i] source2.[i] source3.[i])

    result

let map3
    (f: 'T1 -> 'T2 -> 'T3 -> 'U)
    (source1: 'T1[])
    (source2: 'T2[])
    (source3: 'T3[])
    ([<OptionalArgument; Inject>] cons: Cons<'U>)
    : 'U[]
    =
    if source1.Length <> source2.Length || source2.Length <> source3.Length then
        differentLengths "array1, array2, array3"

    let result = allocateArrayFromCons cons source1.Length

    for i = 0 to source1.Length - 1 do
        arraySetItemImpl result i (f source1.[i] source2.[i] source3.[i])

    result

let mapFold<'T, 'State, 'Result>
    (mapping: 'State -> 'T -> 'Result * 'State)
    state
    (array: 'T[])
    ([<OptionalArgument; Inject>] cons: Cons<'Result>)
    =
    match array.Length with
    | 0 -> [||], state
    | len ->
        let mutable acc = state
        let res = allocateArrayFromCons cons len

        for i = 0 to array.Length - 1 do
            let h, s = mapping acc array.[i]
            arraySetItemImpl res i h
            acc <- s

        res, acc

let mapFoldBack<'T, 'State, 'Result>
    (mapping: 'T -> 'State -> 'Result * 'State)
    (array: 'T[])
    state
    ([<OptionalArgument; Inject>] cons: Cons<'Result>)
    =
    match array.Length with
    | 0 -> [||], state
    | len ->
        let mutable acc = state
        let res = allocateArrayFromCons cons len

        for i = array.Length - 1 downto 0 do
            let h, s = mapping array.[i] acc
            arraySetItemImpl res i h
            acc <- s

        res, acc

let indexed (source: 'T[]) =
    let len = source.Length
    let target = allocateArray len

    for i = 0 to (len - 1) do
        arraySetItemImpl target i (i, source.[i])

    target

let truncate (count: int) (array: 'T[]) : 'T[] =
    let count = max 0 count
    subArrayImpl array 0 count

let concat (arrays: 'T[] seq) ([<OptionalArgument; Inject>] cons: Cons<'T>) : 'T[] =
    let arrays =
        if isDynamicArrayImpl arrays then
            arrays :?> 'T[][] // avoid extra copy
        else
            arrayFrom arrays

    match arrays.Length with
    | 0 -> allocateArrayFromCons cons 0
    | 1 -> arrays.[0]
    | _ ->
        let mutable totalIdx = 0
        let mutable totalLength = 0

        for arr in arrays do
            totalLength <- totalLength + arr.Length

        let result = allocateArrayFromCons cons totalLength

        for arr in arrays do
            for j = 0 to (arr.Length - 1) do
                arraySetItemImpl result totalIdx arr.[j]
                totalIdx <- totalIdx + 1

        result

let collect (mapping: 'T -> 'U[]) (array: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'U>) : 'U[] =
    let mapped = map mapping array Unchecked.defaultof<_>
    concat mapped cons
// collectImpl mapping array // flatMap not widely available yet

let where predicate (array: _[]) = filter predicate array

let indexOf<'T>
    (array: 'T[])
    (item: 'T)
    (start: int option)
    (count: int option)
    ([<Inject>] eq: IEqualityComparer<'T>)
    =
    let start = defaultArg start 0

    let end' =
        count |> Option.map (fun c -> start + c) |> Option.defaultValue array.Length

    let rec loop i =
        if i >= end' then
            -1
        else if eq.Equals(item, array.[i]) then
            i
        else
            loop (i + 1)

    loop start

let contains<'T> (value: 'T) (array: 'T[]) ([<Inject>] eq: IEqualityComparer<'T>) =
    indexOf array value None None eq >= 0

// Follows .NET's probe order, so duplicates and comparers with side effects give the same results
let private binarySearchFrom (array: 'T[]) (index: int) (length: int) (value: 'T) (comparer: IComparer<'T>) =
    let rec loop lo hi =
        if lo > hi then
            ~~~lo
        else
            let i = lo + ((hi - lo) >>> 1)
            let c = comparer.Compare(array.[i], value)

            if c = 0 then
                i
            elif c < 0 then
                loop (i + 1) hi
            else
                loop lo (i - 1)

    loop index (index + length - 1)

let private checkBinarySearchRange (lengthName: string) (array: 'T[]) (index: int) (length: int) =
    if index < 0 then
        raise (System.ArgumentOutOfRangeException("index", "Non-negative number required."))

    if length < 0 then
        raise (System.ArgumentOutOfRangeException(lengthName, "Non-negative number required."))

    if array.Length - index < length then
        raise (
            System.ArgumentException(
                "Offset and length were out of bounds for the array or count is greater than the number of elements from index to the end of the source collection."
            )
        )

let binarySearch (array: 'T[]) (value: 'T) (comparer: IComparer<'T>) : int =
    binarySearchFrom array 0 array.Length value comparer

let binarySearchRange (array: 'T[]) (index: int) (length: int) (value: 'T) (comparer: IComparer<'T>) : int =
    checkBinarySearchRange "length" array index length
    binarySearchFrom array index length value comparer

// ResizeArray's range overload, which names its length "count"
let binarySearchRangeCount (array: 'T[]) (index: int) (count: int) (value: 'T) (comparer: IComparer<'T>) : int =
    checkBinarySearchRange "count" array index count
    binarySearchFrom array index count value comparer

let empty cons = allocateArrayFromCons cons 0

let singleton value ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    let ar = allocateArrayFromCons cons 1
    arraySetItemImpl ar 0 value
    ar

let initialize count initializer ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    if count < 0 then
        invalidArg "count" LanguagePrimitives.ErrorStrings.InputMustBeNonNegativeString

    let result = allocateArrayFromCons cons count

    for i = 0 to count - 1 do
        arraySetItemImpl result i (initializer i)

    result

let pairwise (array: 'T[]) =
    if array.Length < 2 then
        [||]
    else
        let count = array.Length - 1
        let result = allocateArray count

        for i = 0 to count - 1 do
            arraySetItemImpl result i (array.[i], array.[i + 1])

        result

let replicate count initial ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    // Shorthand version: = initialize count (fun _ -> initial)
    if count < 0 then
        invalidArg "count" LanguagePrimitives.ErrorStrings.InputMustBeNonNegativeString

    let result: 'T array = allocateArrayFromCons cons count

    for i = 0 to result.Length - 1 do
        arraySetItemImpl result i initial

    result

let checkNonNegativeCount (count: int) : int =
    if count < 0 then
        invalidArg "count" (SR.inputMustBeNonNegative + "\ncount = " + string count)

    count

let copy (array: 'T[]) =
    // if isTypedArrayImpl array then
    //     let res = allocateArrayFrom array array.Length
    //     for i = 0 to array.Length-1 do
    //         res.[i] <- array.[i]
    //     res
    // else
    copyImpl array

// Not inline: TypeScript accepts the typed array methods only on the obj (any) parameters
let private copyTypedArray (source: obj) (sourceIndex: int) (target: obj) (targetIndex: int) (count: int) : unit =
    target?set (source?subarray (sourceIndex, sourceIndex + count), targetIndex)

let private argumentOutOfRange (paramName: string) (value: int) (requirement: string) =
    raise (
        System.ArgumentOutOfRangeException(paramName, paramName + " ('" + string value + "') must be " + requirement)
    )

// System.Array.Copy compiles to this function, so it cannot call System.Array.Copy itself
let copyTo (source: 'T[]) (sourceIndex: int) (target: 'T[]) (targetIndex: int) (count: int) =
    checkNonNull "sourceArray" source
    checkNonNull "destinationArray" target

    if count < 0 then
        argumentOutOfRange "length" count "a non-negative value."

    if sourceIndex < 0 then
        argumentOutOfRange "sourceIndex" sourceIndex "greater than or equal to '0'."

    if sourceIndex + count > source.Length then
        invalidArg
            "sourceArray"
            "Source array was not long enough. Check the source index, length, and the array's lower bounds."

    if targetIndex < 0 then
        argumentOutOfRange "destinationIndex" targetIndex "greater than or equal to '0'."

    if targetIndex + count > target.Length then
        invalidArg
            "destinationArray"
            "Destination array was not long enough. Check the destination index, length, and the array's lower bounds."

    if isTypedArrayImpl source && isTypedArrayImpl target then
        copyTypedArray (source :> obj) sourceIndex (target :> obj) targetIndex count
    elif sourceIndex < targetIndex then
        for i = count - 1 downto 0 do
            arraySetItemImpl target (targetIndex + i) (arrayAccessImpl (sourceIndex + i) source)
    else
        for i = 0 to count - 1 do
            arraySetItemImpl target (targetIndex + i) (arrayAccessImpl (sourceIndex + i) source)

let reverse (array: 'T[]) =
    // if isTypedArrayImpl array then
    //     let res = allocateArrayFrom array array.Length
    //     let mutable j = array.Length-1
    //     for i = 0 to array.Length-1 do
    //         res.[j] <- array.[i]
    //         j <- j - 1
    //     res
    // else
    copyImpl array |> reverseImpl

let scan<'T, 'State> folder (state: 'State) (array: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'State>) =
    let res = allocateArrayFromCons cons (array.Length + 1)
    arraySetItemImpl res 0 state

    for i = 0 to array.Length - 1 do
        arraySetItemImpl res (i + 1) (folder res.[i] array.[i])

    res

let scanBack<'T, 'State> folder (array: 'T[]) (state: 'State) ([<OptionalArgument; Inject>] cons: Cons<'State>) =
    let res = allocateArrayFromCons cons (array.Length + 1)
    arraySetItemImpl res array.Length state

    for i = array.Length - 1 downto 0 do
        arraySetItemImpl res i (folder array.[i] res.[i + 1])

    res

let skip count (array: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    if count > array.Length then
        raise (System.ArgumentOutOfRangeException("count", "The index is outside the legal range."))

    if count = array.Length then
        allocateArrayFromCons cons 0
    else
        let count =
            if count < 0 then
                0
            else
                count

        skipImpl array count

let skipWhile predicate (array: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    let mutable count = 0

    while count < array.Length && predicate array.[count] do
        count <- count + 1

    if count = array.Length then
        allocateArrayFromCons cons 0
    else
        skipImpl array count

let take count (array: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    if count < 0 then
        invalidArg "count" LanguagePrimitives.ErrorStrings.InputMustBeNonNegativeString

    if count > array.Length then
        invalidOp SR.notEnoughElements

    if count = 0 then
        allocateArrayFromCons cons 0
    else
        subArrayImpl array 0 count

let takeWhile predicate (array: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    let mutable count = 0

    while count < array.Length && predicate array.[count] do
        count <- count + 1

    if count = 0 then
        allocateArrayFromCons cons 0
    else
        subArrayImpl array 0 count

let findAll (predicate: 'T -> bool) (array: ResizeArray<'T>) = findAllImpl predicate array

let getRange (array: ResizeArray<'T>) (start: int) (count: int) = sliceImpl array start count

let addInPlace (x: 'T) (array: ResizeArray<'T>) =
    // if isTypedArrayImpl array then invalidArg "array" "Typed arrays not supported"
    pushImpl array x |> ignore

let addRangeInPlace (range: seq<'T>) (array: ResizeArray<'T>) =
    // if isTypedArrayImpl array then invalidArg "array" "Typed arrays not supported"
    for x in range do
        addInPlace x array

let insertRangeInPlace index (range: seq<'T>) (array: ResizeArray<'T>) =
    // if isTypedArrayImpl array then invalidArg "array" "Typed arrays not supported"
    let mutable i = index

    for x in range do
        insertImpl array i x |> ignore
        i <- i + 1

let removeInPlace (item: 'T) (array: ResizeArray<'T>) ([<Inject>] eq: IEqualityComparer<'T>) =
    let i = indexOf (array |> asArray) item None None eq

    if i > -1 then
        spliceImpl array i 1 |> ignore
        true
    else
        false

let removeAllInPlace predicate (array: ResizeArray<'T>) =
    let rec countRemoveAll count =
        let i = findIndexImpl predicate (array |> asArray)

        if i > -1 then
            spliceImpl array i 1 |> ignore
            countRemoveAll count + 1
        else
            count

    countRemoveAll 0

let partition (f: 'T -> bool) (source: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) =
    let len = source.Length
    let res1 = allocateArrayFromCons cons len
    let res2 = allocateArrayFromCons cons len
    let mutable iTrue = 0
    let mutable iFalse = 0

    for i = 0 to len - 1 do
        if f source.[i] then
            arraySetItemImpl res1 iTrue source.[i]
            iTrue <- iTrue + 1
        else
            arraySetItemImpl res2 iFalse source.[i]
            iFalse <- iFalse + 1

    res1 |> truncate iTrue, res2 |> truncate iFalse

let private findIndexOrNegative (predicate: 'T -> bool) (array: 'T[]) : int =
    if isTypedArrayImpl array then
        let mutable index = -1
        let mutable i = 0

        while index < 0 && i < array.Length do
            if predicate array.[i] then
                index <- i

            i <- i + 1

        index
    else
        findIndexImpl predicate array

let tryFind (predicate: 'T -> bool) (array: 'T[]) : 'T option =
    if isTypedArrayImpl array then
        match findIndexOrNegative predicate array with
        | index when index > -1 -> typedArrayAccessAsOptionImpl index array
        | _ -> None
    else
        findImpl predicate array

let find (predicate: 'T -> bool) (array: 'T[]) : 'T =
    match tryFind predicate array with
    | Some res -> res
    | None -> indexNotFound ()

let findIndex (predicate: 'T -> bool) (array: 'T[]) : int =
    match findIndexOrNegative predicate array with
    | index when index > -1 -> index
    | _ ->
        indexNotFound ()
        -1

let tryFindIndex (predicate: 'T -> bool) (array: 'T[]) : int option =
    match findIndexOrNegative predicate array with
    | index when index > -1 -> Some index
    | _ -> None

let pick chooser (array: _[]) =
    let rec loop i =
        if i >= array.Length then
            indexNotFound ()
        else
            match chooser array.[i] with
            | None -> loop (i + 1)
            | Some res -> res

    loop 0

let tryPick chooser (array: _[]) =
    let rec loop i =
        if i >= array.Length then
            None
        else
            match chooser array.[i] with
            | None -> loop (i + 1)
            | res -> res

    loop 0

let findBack predicate (array: _[]) =
    let rec loop i =
        if i < 0 then
            indexNotFound ()
        elif predicate array.[i] then
            array.[i]
        else
            loop (i - 1)

    loop (array.Length - 1)

let tryFindBack predicate (array: _[]) =
    let rec loop i =
        if i < 0 then
            None
        elif predicate array.[i] then
            Some array.[i]
        else
            loop (i - 1)

    loop (array.Length - 1)

let findLastIndex predicate (array: _[]) =
    let rec loop i =
        if i < 0 then
            -1
        elif predicate array.[i] then
            i
        else
            loop (i - 1)

    loop (array.Length - 1)

let findIndexBack predicate (array: _[]) =
    let rec loop i =
        if i < 0 then
            indexNotFound ()
            -1
        elif predicate array.[i] then
            i
        else
            loop (i - 1)

    loop (array.Length - 1)

let tryFindIndexBack predicate (array: _[]) =
    let rec loop i =
        if i < 0 then
            None
        elif predicate array.[i] then
            Some i
        else
            loop (i - 1)

    loop (array.Length - 1)

let choose (chooser: 'T -> 'U option) (array: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'U>) =
    let res = ResizeArray<'U>()

    for i = 0 to array.Length - 1 do
        match chooser array.[i] with
        | None -> ()
        | Some y -> pushImpl res y |> ignore

    match box cons with
    | null -> res |> asArray // avoid extra copy
    | _ -> map id (res |> asArray) cons

let partitionWith
    (partitioner: 'T -> Choice<'T1, 'T2>)
    (array: 'T[])
    ([<OptionalArgument>] cons1: Cons<'T1>)
    ([<OptionalArgument>] cons2: Cons<'T2>)
    =
    let res1 = ResizeArray<'T1>()
    let res2 = ResizeArray<'T2>()

    for i = 0 to array.Length - 1 do
        match partitioner array.[i] with
        | Choice1Of2 x -> pushImpl res1 x |> ignore
        | Choice2Of2 x -> pushImpl res2 x |> ignore

    let convert (res: ResizeArray<'U>) (cons: Cons<'U>) : 'U[] =
        match box cons with
        | null -> res |> asArray
        | _ -> map id (res |> asArray) cons

    convert res1 cons1, convert res2 cons2

let foldIndexed<'T, 'State> folder (state: 'State) (array: 'T[]) =
    if isTypedArrayImpl array then
        let mutable acc = state

        for i = 0 to array.Length - 1 do
            acc <- folder i acc (arrayAccessImpl i array)

        acc
    else
        foldIndexedImpl (fun acc x i -> folder i acc x) state array

let fold<'T, 'State> folder (state: 'State) (array: 'T[]) =
    if isTypedArrayImpl array then
        let mutable acc = state

        for i = 0 to array.Length - 1 do
            acc <- folder acc (arrayAccessImpl i array)

        acc
    else
        foldImpl folder state array

let iterate action (array: 'T[]) =
    for i = 0 to array.Length - 1 do
        action array.[i]

let iterateIndexed action (array: 'T[]) =
    for i = 0 to array.Length - 1 do
        action i array.[i]

let iterate2 action (array1: 'T1[]) (array2: 'T2[]) =
    if array1.Length <> array2.Length then
        differentLengths "array1"

    for i = 0 to array1.Length - 1 do
        action array1.[i] array2.[i]

let iterateIndexed2 action (array1: 'T1[]) (array2: 'T2[]) =
    if array1.Length <> array2.Length then
        differentLengths "array1"

    for i = 0 to array1.Length - 1 do
        action i array1.[i] array2.[i]

let isEmpty (array: 'T[]) = array.Length = 0

let forAll predicate (array: 'T[]) =
    if isTypedArrayImpl array then
        let mutable i = 0
        let mutable result = true

        while result && i < array.Length do
            result <- predicate array.[i]
            i <- i + 1

        result
    else
        forAllImpl predicate array

let permute f (array: 'T[]) =
    let size = array.Length
    let res = copyImpl array
    // Native `every` skips the empty slots of `new Array(size)`
    let checkFlags = fillImpl (allocateArray size) 0 0 size

    iterateIndexed
        (fun i x ->
            let j = f i

            if j < 0 || j >= size then
                invalidArg "indexMap" "The function did not compute a permutation."

            arraySetItemImpl res j x
            arraySetItemImpl checkFlags j 1
        )
        array

    let isValid = checkFlags |> forAllImpl ((=) 1)

    if not isValid then
        invalidArg "indexMap" "The function did not compute a permutation."

    res

let setSlice (target: 'T[]) (lower: int option) (upper: int option) (source: 'T[]) =
    let lower = defaultArg lower 0

    let upper =
        match upper with
        | Some upper -> upper
        | None -> target.Length - 1

    let count = upper - lower + 1

    if count > 0 then
        copyTo source 0 target lower count

// Sorts xs by the keys that projection returns, like Array.sortInPlaceBy in FSharp.Core:
// - projection is called once for each element, in order, before any comparison, and not at all when
//   there are fewer than two elements. A projection with side effects therefore behaves as on .NET.
// - The sort is stable: elements with equal keys keep their input order.
//
// Algorithm: natural merge sort (Knuth, TAOCP vol. 3, 5.2.4). It is a simplified TimSort without
// galloping, so it is fast on random input and on input that is already (partly) sorted.
// 1. Compute the keys into `keys` and the indexes 0..len-1 into `order`. The two arrays always move
//    together: order[i] is the index in xs of the element whose key is keys[i].
// 2. Cut the keys into runs: parts that are ascending, or strictly descending (reversed in place).
//    A run shorter than 8 is extended with insertion sort.
// 3. Merge neighbouring runs two by two into a second pair of arrays, swap the pairs, and repeat until
//    one run is left. Two runs that are already in order are copied without comparing each element.
// 4. Rearrange xs in the order given by `order`.
//
// Every comparison has the form Compare(later, earlier) < 0, that is "is the later key strictly
// smaller?". Do not rewrite one as Compare(earlier, later) > 0: the two differ for a comparer that
// never returns 0, and this form gives the same order as .NET and V8 (see the NeverEqualKey tests).
let sortInPlaceBy (projection: 'a -> 'b) (xs: 'a[]) ([<Inject>] comparer: IComparer<'b>) : unit =
    checkNonNull "array" xs
    let len = xs.Length

    if len > 1 then
        // Step 1. Call projection once for each element, in order, before any comparison. order[i] = i:
        // each key starts next to the index of its element, and the two arrays move together from here on.
        let mutable keys: 'b[] = allocateArray len
        let mutable order: int[] = Array.zeroCreate len

        for i = 0 to len - 1 do
            arraySetItemImpl keys i (projection (arrayGetItemImpl xs i))
            arraySetItemImpl order i i

        // Step 2. runs[r] is the end (exclusive) of run r. Run r starts where run r - 1 ends, or at 0.
        // Every run except the last has at least 8 elements, so len / 8 + 1 entries are enough.
        let runs: int[] = Array.zeroCreate (len / 8 + 1)
        let mutable runCount = 0
        let mutable lo = 0

        while lo < len do
            // A run is descending only if each key is strictly smaller than the one before it. An equal
            // key ends a descending run, so reversing the run below never swaps equal keys.
            let descending =
                lo + 1 < len
                && comparer.Compare(arrayGetItemImpl keys (lo + 1), arrayGetItemImpl keys lo) < 0

            let mutable hi =
                if lo + 1 < len then
                    lo + 2
                else
                    len

            // Extend the run while the keys keep the same direction. [lo, hi) is the run.
            while hi < len
                  && (comparer.Compare(arrayGetItemImpl keys hi, arrayGetItemImpl keys (hi - 1)) < 0) = descending do
                hi <- hi + 1

            // Reverse a descending run, so that from here on every run is ascending.
            if descending then
                let mutable i = lo
                let mutable j = hi - 1

                while i < j do
                    let key = arrayGetItemImpl keys i
                    let index = arrayGetItemImpl order i
                    arraySetItemImpl keys i (arrayGetItemImpl keys j)
                    arraySetItemImpl order i (arrayGetItemImpl order j)
                    arraySetItemImpl keys j key
                    arraySetItemImpl order j index
                    i <- i + 1
                    j <- j - 1

            // Extend a short run to 8 elements (or to the end of the array) with insertion sort. Many short
            // runs would make the merge passes slow.
            let minHi =
                if 8 < len - lo then
                    lo + 8
                else
                    len

            while hi < minHi do
                let key = arrayGetItemImpl keys hi
                let index = arrayGetItemImpl order hi
                let mutable j = hi

                // Move the new key left past every strictly greater key. Stopping at an equal key keeps
                // the sort stable.
                while j > lo && comparer.Compare(key, arrayGetItemImpl keys (j - 1)) < 0 do
                    arraySetItemImpl keys j (arrayGetItemImpl keys (j - 1))
                    arraySetItemImpl order j (arrayGetItemImpl order (j - 1))
                    j <- j - 1

                arraySetItemImpl keys j key
                arraySetItemImpl order j index
                hi <- hi + 1

            arraySetItemImpl runs runCount hi
            runCount <- runCount + 1
            lo <- hi

        // Step 3. Each pass merges runs 0 and 1, 2 and 3, and so on, from keys/order into
        // keysBuffer/orderBuffer, then the two pairs of arrays swap roles. A last run without a partner
        // is only copied. Each pass halves the number of runs.
        if runCount > 1 then
            let mutable keysBuffer: 'b[] = allocateArray len
            let mutable orderBuffer: int[] = Array.zeroCreate len

            while runCount > 1 do
                let mutable run = 0
                let mutable merged = 0
                lo <- 0

                while run < runCount do
                    let mid = arrayGetItemImpl runs run

                    let hi =
                        if run + 1 < runCount then
                            arrayGetItemImpl runs (run + 1)
                        else
                            mid

                    // Merge [lo, mid) and [mid, hi) into the buffers from index lo. Without a partner,
                    // hi = mid and the run is only copied. i reads the left run, j the right run, k writes.
                    let mutable i = lo
                    let mutable j = mid
                    let mutable k = lo

                    // If the first key of the right run is not smaller than the last key of the left run,
                    // the two runs are already in order: skip the comparisons and only copy them below.
                    if
                        mid < hi
                        && comparer.Compare(arrayGetItemImpl keys mid, arrayGetItemImpl keys (mid - 1)) < 0
                    then
                        // Take from the right run only when its key is strictly smaller. On equal keys the
                        // element from the left run, which came first in xs, goes first: the sort is stable.
                        while i < mid && j < hi do
                            if comparer.Compare(arrayGetItemImpl keys j, arrayGetItemImpl keys i) < 0 then
                                arraySetItemImpl keysBuffer k (arrayGetItemImpl keys j)
                                arraySetItemImpl orderBuffer k (arrayGetItemImpl order j)
                                j <- j + 1
                            else
                                arraySetItemImpl keysBuffer k (arrayGetItemImpl keys i)
                                arraySetItemImpl orderBuffer k (arrayGetItemImpl order i)
                                i <- i + 1

                            k <- k + 1

                    // Copy what is left of either run.
                    while i < mid do
                        arraySetItemImpl keysBuffer k (arrayGetItemImpl keys i)
                        arraySetItemImpl orderBuffer k (arrayGetItemImpl order i)
                        i <- i + 1
                        k <- k + 1

                    while j < hi do
                        arraySetItemImpl keysBuffer k (arrayGetItemImpl keys j)
                        arraySetItemImpl orderBuffer k (arrayGetItemImpl order j)
                        j <- j + 1
                        k <- k + 1

                    arraySetItemImpl runs merged hi
                    merged <- merged + 1
                    run <- run + 2
                    lo <- hi

                // The merged runs are now in the buffers: swap so that keys/order hold them for the next pass.
                runCount <- merged
                let sortedKeys = keysBuffer
                keysBuffer <- keys
                keys <- sortedKeys
                let sortedOrder = orderBuffer
                orderBuffer <- order
                order <- sortedOrder

        // Step 4. Read the elements only after every projection has run, because a projection can change
        // xs. .NET also sorts the elements as they are at that point.
        let items = copyImpl xs

        for i = 0 to len - 1 do
            arraySetItemImpl xs i (arrayGetItemImpl items (arrayGetItemImpl order i))

let sortInPlace (xs: 'T[]) ([<Inject>] comparer: IComparer<'T>) =
    checkNonNull "array" xs
    sortInPlaceWithImpl (fun x y -> comparer.Compare(x, y)) xs

let inline internal sortInPlaceWith (comparer: 'T -> 'T -> int) (xs: 'T[]) =
    sortInPlaceWithImpl comparer xs
    xs

let sort (xs: 'T[]) ([<Inject>] comparer: IComparer<'T>) : 'T[] =
    sortInPlaceWith (fun x y -> comparer.Compare(x, y)) (copyImpl xs)

let sortBy (projection: 'a -> 'b) (xs: 'a[]) ([<Inject>] comparer: IComparer<'b>) : 'a[] =
    let res = copyImpl xs
    sortInPlaceBy projection res comparer
    res

let sortDescending (xs: 'T[]) ([<Inject>] comparer: IComparer<'T>) : 'T[] =
    sortInPlaceWith (fun x y -> comparer.Compare(x, y) * -1) (copyImpl xs)

let sortByDescending (projection: 'a -> 'b) (xs: 'a[]) ([<Inject>] comparer: IComparer<'b>) : 'a[] =
    sortInPlaceWith (fun x y -> comparer.Compare(projection x, projection y) * -1) (copyImpl xs)

let sortWith (comparer: 'T -> 'T -> int) (xs: 'T[]) : 'T[] = sortInPlaceWith comparer (copyImpl xs)

// `comparer` must be the default comparer of an integer type, a typed array then sorts the same way without it
let sortIntegersInPlace (xs: 'T[]) (comparer: IComparer<'T>) : unit =
    checkNonNull "array" xs

    if isTypedArrayImpl xs then
        sortInPlaceNumericImpl xs
    else
        sortInPlace xs comparer

let sortIntegers (xs: 'T[]) (comparer: IComparer<'T>) : 'T[] =
    let res = copyImpl xs
    sortIntegersInPlace res comparer
    res

let sortIntegersDescending (xs: 'T[]) (comparer: IComparer<'T>) : 'T[] =
    if isTypedArrayImpl xs then
        let res = copyImpl xs
        sortInPlaceNumericImpl res
        reverseImpl res
    else
        sortDescending xs comparer

let allPairs (xs: 'T1[]) (ys: 'T2[]) : ('T1 * 'T2)[] =
    let len1 = xs.Length
    let len2 = ys.Length
    let res = allocateArray (len1 * len2)

    for i = 0 to xs.Length - 1 do
        for j = 0 to ys.Length - 1 do
            arraySetItemImpl res (i * len2 + j) (xs.[i], ys.[j])

    res

let unfold<'T, 'State> (generator: 'State -> ('T * 'State) option) (state: 'State) : 'T[] =
    let res = ResizeArray<'T>()

    let rec loop state =
        match generator state with
        | None -> ()
        | Some(x, s) ->
            pushImpl res x |> ignore
            loop s

    loop state
    res |> asArray

// TODO: We should pass Cons<'T> here (and unzip3) but 'a and 'b may differ
let unzip (array: _[]) =
    let len = array.Length
    let res1 = allocateArray len
    let res2 = allocateArray len

    iterateIndexed
        (fun i (item1, item2) ->
            arraySetItemImpl res1 i item1
            arraySetItemImpl res2 i item2
        )
        array

    res1, res2

let unzip3 (array: _[]) =
    let len = array.Length
    let res1 = allocateArray len
    let res2 = allocateArray len
    let res3 = allocateArray len

    iterateIndexed
        (fun i (item1, item2, item3) ->
            arraySetItemImpl res1 i item1
            arraySetItemImpl res2 i item2
            arraySetItemImpl res3 i item3
        )
        array

    res1, res2, res3

let zip (array1: 'T[]) (array2: 'U[]) =
    // Shorthand version: map2 (fun x y -> x, y) array1 array2
    if array1.Length <> array2.Length then
        differentLengths "array1"

    let result = allocateArray array1.Length

    for i = 0 to array1.Length - 1 do
        arraySetItemImpl result i (array1.[i], array2.[i])

    result

let zip3 (array1: 'T[]) (array2: 'U[]) (array3: 'V[]) =
    // Shorthand version: map3 (fun x y z -> x, y, z) array1 array2 array3
    if array1.Length <> array2.Length || array2.Length <> array3.Length then
        differentLengths "array1, array2, array3"

    let result = allocateArray array1.Length

    for i = 0 to array1.Length - 1 do
        arraySetItemImpl result i (array1.[i], array2.[i], array3.[i])

    result

let chunkBySize (chunkSize: int) (array: 'T[]) : 'T[][] =
    if chunkSize < 1 then
        invalidArg "chunkSize" "The input must be positive."

    let result = ResizeArray<'T[]>()

    if array.Length > 0 then
        let chunks = int (System.Math.Ceiling(float (array.Length) / float (chunkSize)))

        // add each chunk to the result
        for x = 0 to chunks - 1 do
            let start = x * chunkSize
            let slice = subArrayImpl array start chunkSize
            pushImpl result slice |> ignore

    result |> asArray

let splitAt (index: int) (array: 'T[]) : 'T[] * 'T[] =
    if index < 0 then
        invalidArg "index" SR.indexOutOfBounds

    if index > array.Length then
        invalidOp SR.notEnoughElements

    subArrayImpl array 0 index, skipImpl array index

// Note that, though it's not consistent with `compare` operator,
// Array.compareWith doesn't compare first the length, see #2961
let compareWith (comparer: 'T -> 'T -> int) (source1: 'T[]) (source2: 'T[]) =
    if isNull (box source1) then
        if isNull (box source2) then
            0
        else
            -1
    elif isNull (box source2) then
        1
    else
        let len1 = source1.Length
        let len2 = source2.Length

        let len =
            if len1 < len2 then
                len1
            else
                len2

        let mutable i = 0
        let mutable res = 0

        while res = 0 && i < len do
            res <- comparer source1.[i] source2.[i]
            i <- i + 1

        if res <> 0 then
            res
        elif len1 > len2 then
            1
        elif len1 < len2 then
            -1
        else
            0

let compareTo (comparer: 'T -> 'T -> int) (source1: 'T[]) (source2: 'T[]) =
    if isNull (box source1) then
        if isNull (box source2) then
            0
        else
            -1
    elif isNull (box source2) then
        1
    else
        let len1 = source1.Length
        let len2 = source2.Length

        if len1 > len2 then
            1
        elif len1 < len2 then
            -1
        else
            let mutable i = 0
            let mutable res = 0

            while res = 0 && i < len1 do
                res <- comparer source1.[i] source2.[i]
                i <- i + 1

            res

let equalsWith (equals: 'T -> 'T -> bool) (source1: 'T[]) (source2: 'T[]) =
    if isNull (box source1) then
        if isNull (box source2) then
            true
        else
            false
    elif isNull (box source2) then
        false
    else
        let mutable i = 0
        let mutable result = true
        let length1 = source1.Length
        let length2 = source2.Length

        if length1 > length2 then
            false
        elif length1 < length2 then
            false
        else
            while i < length1 && result do
                result <- equals source1.[i] source2.[i]
                i <- i + 1

            result

let exactlyOne (array: 'T[]) =
    if array.Length = 1 then
        array.[0]
    elif array.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputSequenceEmptyString
    else
        invalidArg "array" "Input array too long"

let tryExactlyOne (array: 'T[]) =
    if array.Length = 1 then
        Some(array.[0])
    else
        None

let head (array: 'T[]) =
    if array.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString
    else
        array.[0]

let tryHead (array: 'T[]) =
    if array.Length = 0 then
        None
    else
        Some array.[0]

let tail (array: 'T[]) =
    if array.Length = 0 then
        invalidArg "array" "Not enough elements"

    skipImpl array 1

let private resizeArrayIndexOutOfRange () =
    raise (
        System.ArgumentOutOfRangeException(
            "index",
            "Index was out of range. Must be non-negative and less than the size of the collection."
        )
    )

let item (index: int) (array: 'T[]) : 'T =
    let value = arrayAccessImpl index array

    // Only an out-of-range index reads undefined, so the bounds are checked on that path alone
    if emitJsExpr value "$0 === undefined" && (index < 0 || index >= array.Length) then
        resizeArrayIndexOutOfRange ()
    else
        value

// Using `set` seems to cause issues with the TS
let setItem (array: 'T[]) (index: int) (value: 'T) =
    if index < 0 || index >= array.Length then
        resizeArrayIndexOutOfRange ()
    else
        arraySetItemImpl array index value

let arrayItem (index: int) (array: 'T[]) : 'T =
    let value = arrayAccessImpl index array

    // Only an out-of-range index reads undefined, so the bounds are checked on that path alone
    if emitJsExpr value "$0 === undefined" && (index < 0 || index >= array.Length) then
        raise (System.IndexOutOfRangeException())
    else
        value

let arraySetItem (array: 'T[]) (index: int) (value: 'T) =
    if index < 0 || index >= array.Length then
        raise (System.IndexOutOfRangeException())
    else
        arraySetItemImpl array index value

let tryItem (index: int) (array: 'T[]) : 'T option =
    if index < 0 || index >= array.Length then
        None
    else
        Some(arrayAccessImpl index array)

let foldBackIndexed<'T, 'State> folder (array: 'T[]) (state: 'State) =
    if isTypedArrayImpl array then
        let mutable acc = state

        for i = array.Length - 1 downto 0 do
            acc <- folder i (arrayAccessImpl i array) acc

        acc
    else
        foldBackIndexedImpl (fun acc x i -> folder i x acc) state array

let foldBack<'T, 'State> folder (array: 'T[]) (state: 'State) =
    if isTypedArrayImpl array then
        let mutable acc = state

        for i = array.Length - 1 downto 0 do
            acc <- folder (arrayAccessImpl i array) acc

        acc
    else
        foldBackImpl (fun acc x -> folder x acc) state array

let foldIndexed2 folder state (array1: _[]) (array2: _[]) =
    let mutable acc = state

    if array1.Length <> array2.Length then
        differentLengths "array1"

    for i = 0 to array1.Length - 1 do
        acc <- folder i acc array1.[i] array2.[i]

    acc

let fold2<'T1, 'T2, 'State> folder (state: 'State) (array1: 'T1[]) (array2: 'T2[]) =
    foldIndexed2 (fun _ acc x y -> folder acc x y) state array1 array2

let foldBackIndexed2<'T1, 'T2, 'State> folder (array1: 'T1[]) (array2: 'T2[]) (state: 'State) =
    let mutable acc = state

    if array1.Length <> array2.Length then
        differentLengths "array1"

    let size = array1.Length

    for i = 1 to size do
        acc <- folder (i - 1) array1.[size - i] array2.[size - i] acc

    acc

let foldBack2<'T1, 'T2, 'State> f (array1: 'T1[]) (array2: 'T2[]) (state: 'State) =
    foldBackIndexed2 (fun _ x y acc -> f x y acc) array1 array2 state

let reduce reduction (array: 'T[]) =
    if array.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString

    if isTypedArrayImpl array then
        let mutable acc = arrayAccessImpl 0 array

        for i = 1 to array.Length - 1 do
            acc <- reduction acc (arrayAccessImpl i array)

        acc
    else
        reduceImpl reduction array

let reduceBack reduction (array: 'T[]) =
    if array.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString
    // if isTypedArrayImpl array then
    //     foldBackIndexed (fun i x acc -> if i = 0 then x else reduction acc x) array Unchecked.defaultof<_>
    // else
    reduceBackImpl (fun acc x -> reduction x acc) array

let forAll2 predicate array1 array2 =
    fold2 (fun acc x y -> acc && predicate x y) true array1 array2

let rec existsOffset predicate (array: 'T[]) index =
    if index = array.Length then
        false
    else
        predicate array.[index] || existsOffset predicate array (index + 1)

let exists predicate (array: 'T[]) =
    let mutable i = 0
    let mutable result = false

    while not result && i < array.Length do
        result <- predicate array.[i]
        i <- i + 1

    result

let rec existsOffset2 predicate (array1: _[]) (array2: _[]) index =
    if index = array1.Length then
        false
    else
        predicate array1.[index] array2.[index]
        || existsOffset2 predicate array1 array2 (index + 1)

let rec exists2 predicate (array1: _[]) (array2: _[]) =
    if array1.Length <> array2.Length then
        differentLengths "array1"

    existsOffset2 predicate array1 array2 0

let sum (array: 'T[]) ([<Inject>] adder: IGenericAdder<'T>) : 'T =
    let mutable acc = adder.GetZero()

    for i = 0 to array.Length - 1 do
        acc <- adder.Add(acc, array.[i])

    acc

let sumBy (projection: 'T -> 'T2) (array: 'T[]) ([<Inject>] adder: IGenericAdder<'T2>) : 'T2 =
    let mutable acc = adder.GetZero()

    for i = 0 to array.Length - 1 do
        acc <- adder.Add(acc, projection array.[i])

    acc

let maxBy (projection: 'a -> 'b) (xs: 'a[]) ([<Inject>] comparer: IComparer<'b>) : 'a =
    if xs.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString

    let mutable acc = xs.[0]
    let mutable accv = projection acc

    for i = 1 to xs.Length - 1 do
        let x = xs.[i]
        let v = projection x

        if comparer.Compare(v, accv) > 0 then
            acc <- x
            accv <- v

    acc

let max (xs: 'a[]) ([<Inject>] comparer: IComparer<'a>) : 'a =
    reduce
        (fun x y ->
            if comparer.Compare(y, x) > 0 then
                y
            else
                x
        )
        xs

let minBy (projection: 'a -> 'b) (xs: 'a[]) ([<Inject>] comparer: IComparer<'b>) : 'a =
    if xs.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString

    let mutable acc = xs.[0]
    let mutable accv = projection acc

    for i = 1 to xs.Length - 1 do
        let x = xs.[i]
        let v = projection x

        if comparer.Compare(v, accv) < 0 then
            acc <- x
            accv <- v

    acc

let min (xs: 'a[]) ([<Inject>] comparer: IComparer<'a>) : 'a =
    reduce
        (fun x y ->
            if comparer.Compare(y, x) < 0 then
                y
            else
                x
        )
        xs

let average (array: 'T[]) ([<Inject>] averager: IGenericAverager<'T>) : 'T =
    if array.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString

    let mutable total = averager.GetZero()

    for i = 0 to array.Length - 1 do
        total <- averager.Add(total, array.[i])

    averager.DivideByInt(total, array.Length)

let averageBy (projection: 'T -> 'T2) (array: 'T[]) ([<Inject>] averager: IGenericAverager<'T2>) : 'T2 =
    if array.Length = 0 then
        invalidArg "array" LanguagePrimitives.ErrorStrings.InputArrayEmptyString

    let mutable total = averager.GetZero()

    for i = 0 to array.Length - 1 do
        total <- averager.Add(total, projection array.[i])

    averager.DivideByInt(total, array.Length)

// let toList (source: 'T[]) = List.ofArray (see Replacements)

let windowed (windowSize: int) (source: 'T[]) : 'T[][] =
    if windowSize <= 0 then
        invalidArg "windowSize" "The input must be positive."

    let res =
        FSharp.Core.Operators.max 0 (source.Length - windowSize + 1) |> allocateArray

    for i = windowSize to source.Length do
        arraySetItemImpl res (i - windowSize) (source.[i - windowSize .. i - 1])

    res

let splitInto (chunks: int) (array: 'T[]) : 'T[][] =
    if chunks < 1 then
        invalidArg "count" "The input must be positive."

    let result = ResizeArray<'T[]>()

    if array.Length > 0 then
        let chunks = FSharp.Core.Operators.min chunks array.Length
        let minChunkSize = array.Length / chunks
        let chunksWithExtraItem = array.Length % chunks

        for i = 0 to chunks - 1 do
            let chunkSize =
                if i < chunksWithExtraItem then
                    minChunkSize + 1
                else
                    minChunkSize

            let start = i * minChunkSize + (FSharp.Core.Operators.min chunksWithExtraItem i)

            let slice = subArrayImpl array start chunkSize
            pushImpl result slice |> ignore

    result |> asArray

let transpose (arrays: 'T[] seq) ([<OptionalArgument; Inject>] cons: Cons<'T>) : 'T[][] =
    let arrays =
        if isDynamicArrayImpl arrays then
            arrays :?> 'T[][] // avoid extra copy
        else
            arrayFrom arrays

    let len = arrays.Length

    match len with
    | 0 -> allocateArray 0
    | _ ->
        let firstArray = arrays.[0]
        let lenInner = firstArray.Length

        if arrays |> forAll (fun a -> a.Length = lenInner) |> not then
            differentLengths "array.[0]"

        let result: 'T[][] = allocateArray lenInner

        for i in 0 .. lenInner - 1 do
            arraySetItemImpl result i (allocateArrayFromCons cons len)

            for j in 0 .. len - 1 do
                result.[i].[j] <- arrays.[j].[i]

        result

let insertAt (index: int) (y: 'T) (xs: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) : 'T[] =
    checkNonNull "source" xs
    let len = xs.Length

    if index < 0 || index > len then
        invalidArg "index" SR.indexOutOfBounds

    let target = allocateArrayFromCons cons (len + 1)

    for i = 0 to (index - 1) do
        arraySetItemImpl target i xs.[i]

    arraySetItemImpl target index y

    for i = index to (len - 1) do
        arraySetItemImpl target (i + 1) xs.[i]

    target

let insertManyAt (index: int) (ys: seq<'T>) (xs: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) : 'T[] =
    checkNonNull "source" xs
    let len = xs.Length

    if index < 0 || index > len then
        invalidArg "index" SR.indexOutOfBounds

    let ys = arrayFrom ys
    let len2 = ys.Length
    let target = allocateArrayFromCons cons (len + len2)

    for i = 0 to (index - 1) do
        arraySetItemImpl target i xs.[i]

    for i = 0 to (len2 - 1) do
        arraySetItemImpl target (index + i) ys.[i]

    for i = index to (len - 1) do
        arraySetItemImpl target (i + len2) xs.[i]

    target

// Ports FSharp.Core's Random helpers so results and draw counts match .NET for the same seed
let private randomNext (randomizer: unit -> float) (minValue: int) (maxValue: int) : int =
    let r = randomizer ()

    if not (r >= 0.0 && r < 1.0) then
        let msg =
            "The index is outside the legal range.\nrandomizer returned "
            + string r
            + ", should be in range [0.0, 1.0)."

        raise (System.ArgumentOutOfRangeException("randomizer", msg))

    int (r * float (maxValue - minValue)) + minValue

let private checkRandomCount (count: int) =
    if count < 0 then
        invalidArg "count" (SR.inputMustBeNonNegative + "\ncount = " + string count)

let private shuffleInPlace (next: int -> int -> int) (xs: 'T[]) : unit =
    let len = xs.Length

    for i = 0 to len - 2 do
        let j = next i len

        if j <> i then
            let tmp = xs[i]
            xs[i] <- xs[j]
            xs[j] <- tmp

let randomShuffleInPlaceBy (randomizer: unit -> float) (xs: 'T[]) : unit =
    shuffleInPlace (randomNext randomizer) xs

let randomShuffleInPlaceWith (random: System.Random) (xs: 'T[]) : unit =
    shuffleInPlace (fun i n -> random.Next(i, n)) xs

let randomShuffleInPlace (xs: 'T[]) : unit =
    randomShuffleInPlaceWith (System.Random()) xs

let randomShuffleBy (randomizer: unit -> float) (xs: 'T[]) : 'T[] =
    let arr = copy xs
    randomShuffleInPlaceBy randomizer arr
    arr

let randomShuffleWith (random: System.Random) (xs: 'T[]) : 'T[] =
    let arr = copy xs
    randomShuffleInPlaceWith random arr
    arr

let randomShuffle (xs: 'T[]) : 'T[] = randomShuffleWith (System.Random()) xs

let randomChoiceBy (randomizer: unit -> float) (xs: 'T[]) : 'T =
    if isEmpty xs then
        invalidArg "source" "The input array was empty."

    xs[randomNext randomizer 0 xs.Length]

let randomChoiceWith (random: System.Random) (xs: 'T[]) : 'T =
    randomChoiceBy (fun () -> random.NextDouble()) xs

let randomChoice (xs: 'T[]) : 'T = randomChoiceWith (System.Random()) xs

let randomChoicesBy
    (randomizer: unit -> float)
    (count: int)
    (xs: 'T[])
    ([<OptionalArgument; Inject>] cons: Cons<'T>)
    : 'T[]
    =
    checkRandomCount count

    if count > 0 && isEmpty xs then
        invalidArg "source" SR.inputSequenceEmpty

    let len = xs.Length
    initialize count (fun _ -> xs[randomNext randomizer 0 len]) cons

let randomChoicesWith
    (random: System.Random)
    (count: int)
    (xs: 'T[])
    ([<OptionalArgument; Inject>] cons: Cons<'T>)
    : 'T[]
    =
    randomChoicesBy (fun () -> random.NextDouble()) count xs cons

let randomChoices (count: int) (xs: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) : 'T[] =
    randomChoicesWith (System.Random()) count xs cons

let private getMaxSetSizeForSampling (count: int) =
    if count > 5 then
        21 + int (4.0 ** ceil (System.Math.Log(float (count * 3), 4.0)))
    else
        21

// Picks from a shrinking pool for small inputs, otherwise draws indices until unseen (FSharp.Core, after CPython)
let private randomSampleWithNext (next: int -> int -> int) (count: int) (xs: 'T[]) : 'T[] =
    checkRandomCount count
    let len = xs.Length

    if len = 0 && count > 0 then
        invalidArg "source" SR.inputSequenceEmpty

    if count > len then
        invalidArg "count" SR.notEnoughElements

    let result = getSubArray xs 0 count

    if len <= getMaxSetSizeForSampling count then
        let pool = copy xs

        for i = 0 to count - 1 do
            let j = next 0 (len - i)
            result[i] <- pool[j]
            pool[j] <- pool[len - i - 1]
    else
        let selected = HashSet<int>()

        for i = 0 to count - 1 do
            let mutable j = next 0 len

            while not (selected.Add j) do
                j <- next 0 len

            result[i] <- xs[j]

    result

let randomSampleBy (randomizer: unit -> float) (count: int) (xs: 'T[]) : 'T[] =
    randomSampleWithNext (randomNext randomizer) count xs

let randomSampleWith (random: System.Random) (count: int) (xs: 'T[]) : 'T[] =
    randomSampleWithNext (fun a b -> random.Next(a, b)) count xs

let randomSample (count: int) (xs: 'T[]) : 'T[] =
    randomSampleWith (System.Random()) count xs

let removeAt (index: int) (xs: 'T[]) : 'T[] =
    checkNonNull "source" xs

    if index < 0 || index >= xs.Length then
        invalidArg "index" SR.indexOutOfBounds

    let mutable i = -1

    xs
    |> filter (fun _ ->
        i <- i + 1
        i <> index
    )

let removeManyAt (index: int) (count: int) (xs: 'T[]) : 'T[] =
    checkNonNull "source" xs

    if index < 0 || index > xs.Length - count then
        invalidArg "index" "index must be within bounds of the array"

    let length = xs.Length - count
    let result = allocateArrayFrom xs length

    if index > 0 then
        copyTo xs 0 result 0 index

    let remaining = length - index

    if remaining > 0 then
        copyTo xs (index + count) result index remaining

    result

let updateAt (index: int) (y: 'T) (xs: 'T[]) ([<OptionalArgument; Inject>] cons: Cons<'T>) : 'T[] =
    checkNonNull "source" xs
    let len = xs.Length

    if index < 0 || index >= len then
        invalidArg "index" SR.indexOutOfBounds

    let target = allocateArrayFromCons cons len

    for i = 0 to (len - 1) do
        arraySetItemImpl
            target
            i
            (if i = index then
                 y
             else
                 xs.[i])

    target

let resize
    (xs: byref<'T[]>)
    (newSize: int)
    ([<OptionalArgument>] zero: 'T option)
    ([<OptionalArgument; Inject>] cons: Cons<'T>)
    : unit
    =
    if newSize < 0 then
        raise (System.ArgumentOutOfRangeException("newSize", "Non-negative number required."))

    let zero = defaultArg zero Unchecked.defaultof<_>

    if isNull (box xs) then
        xs <- fillImpl (allocateArrayFromCons cons newSize) zero 0 newSize

    else
        let len = xs.Length

        if newSize < len then
            xs <- subArrayImpl xs 0 newSize

        elif newSize > len then
            let target = allocateArrayFromCons cons newSize

            if len > 0 then
                copyTo xs 0 target 0 len

            xs <- fillImpl target zero len (newSize - len)
