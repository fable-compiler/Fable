module Native

// Disables warn:1204 raised by use of LanguagePrimitives.ErrorStrings.*
#nowarn "1204"

open System.Collections.Generic
open Fable.Core
open Fable.Core.JsInterop

[<Erase>]
type Cons<'T> =
    [<Emit("new $0($1)")>]
    abstract Allocate: len: int -> 'T[]

/// Renders a collection the way F#'s structured formatting (%A) does, quoting
/// string elements: e.g. `structuredCollectionToString "[" xs "]"` -> `["a"; "b"]`
///
/// Notes:
/// `inline` and the manual `for` loop (rather than `Seq.map`) are deliberate:
/// they keep the generated code free of extra module imports, which otherwise
/// caused a circular import (`list` <-> `seq_native`).
let inline structuredCollectionToString (opening: string) (xs: 'T seq) (closing: string) : string =
    let mutable result = opening
    let mutable first = true

    let toStringQuoted (x: 'T) : string =
        match box x with
        | :? string as s -> "\"" + s + "\""
        | _ -> string x

    for x in xs do
        result <-
            (if first then
                 result
             else
                 result + "; ")
            + toStringQuoted x

        first <- false

    result + closing

type IStructuralDictionary<'Key, 'Value> =
    abstract findPair: key: 'Key -> KeyValuePair<'Key, 'Value> option
    abstract tryAdd: key: 'Key * value: 'Value -> bool

type IStructuralHashSet<'T> =
    abstract tryAdd: item: 'T -> bool

[<Import("primitiveComparer", "${outPath}/Util.ts")>]
let primitiveComparer: objnull = nativeOnly

// A NaN key is not equal to itself and needs the comparer
[<Emit("($0 === $1 && $2 === $2)")>]
let canUsePrimitiveSearch (comparer: IComparer<'T>) (primitiveComparer: objnull) (key: 'T) : bool = nativeOnly

[<Emit("$0 === $1")>]
let strictEquals (x: 'T) (y: 'T) : bool = nativeOnly

[<Emit("$0 < $1")>]
let isLess (x: 'T) (y: 'T) : bool = nativeOnly

[<Emit("$0[$1]")>]
let getField (x: objnull) (name: string) : 'Field = nativeOnly

module Helpers =
    [<Emit("$0.get($1)")>]
    let tryGetBucket (hashMap: Dictionary<int, ResizeArray<'T>>) (hash: int) : ResizeArray<'T> option = nativeOnly

    [<Emit("$0")>]
    let inline internal asArray (a: ResizeArray<'T>) : 'T[] = nativeOnly

    [<Emit("Array.from($0)")>]
    let arrayFrom (xs: 'T seq) : 'T[] = nativeOnly

    [<Emit("new Array($0)")>]
    let allocateArray (len: int) : 'T[] = nativeOnly

    [<Emit("new ($0.constructor as any)($1)")>]
    let allocateArrayFrom (xs: 'T[]) (len: int) : 'T[] = nativeOnly

    let allocateArrayFromCons (cons: Cons<'T> | null) (len: int) : 'T[] =
        match cons with
        | null -> JS.Constructors.Array.Create(len)
        | cons ->
            if jsTypeof cons = "function" then
                cons.Allocate(len)
            else
                JS.Constructors.Array.Create(len)

    let inline isDynamicArrayImpl arr = JS.Constructors.Array.isArray arr

    let inline isTypedArrayImpl arr = JS.Constructors.ArrayBuffer.isView arr

    // let inline typedArraySetImpl (target: obj) (source: obj) (offset: int): unit =
    //     !!target?set(source, offset)

    [<Emit("$0.concat(...$1)")>]
    let inline concatImpl (array1: ResizeArray<'T>) (arrays: 'T[] seq) : ResizeArray<'T> = nativeOnly

    let inline fillImpl (array: 'T[]) (value: 'T) (start: int) (count: int) : 'T[] =
        !!array?fill(value, start, start + count)

    let inline foldImpl (folder: 'State -> 'T -> 'State) (state: 'State) (array: 'T[]) : 'State =
        !!array?reduce(System.Func<'State, 'T, 'State>(folder), state)

    let inline foldIndexedImpl (folder: 'State -> 'T -> int -> 'State) (state: 'State) (array: 'T[]) : 'State =
        !!array?reduce(System.Func<'State, 'T, int, 'State>(folder), state)

    let inline foldBackImpl (folder: 'State -> 'T -> 'State) (state: 'State) (array: 'T[]) : 'State =
        !!array?reduceRight(System.Func<'State, 'T, 'State>(folder), state)

    let inline foldBackIndexedImpl (folder: 'State -> 'T -> int -> 'State) (state: 'State) (array: 'T[]) : 'State =
        !!array?reduceRight(System.Func<'State, 'T, int, 'State>(folder), state)

    // Typed arrays not supported, only dynamic ones do
    let inline pushImpl (array: ResizeArray<'T>) (item: 'T) : int = !!array?push(item)

    // Typed arrays not supported, only dynamic ones do
    let inline insertImpl (array: ResizeArray<'T>) (index: int) (item: 'T) : ResizeArray<'T> =
        !!array?splice(index, 0, item)

    // Typed arrays not supported, only dynamic ones do
    let inline spliceImpl (array: ResizeArray<'T>) (start: int) (deleteCount: int) : ResizeArray<'T> =
        !!array?splice(start, deleteCount)

    let inline sliceImpl (array: ResizeArray<'T>) (start: int) (count: int) : ResizeArray<'T> =
        !!array?slice(start, start + count)

    let inline findAllImpl (predicate: 'T -> bool) (array: ResizeArray<'T>) : ResizeArray<'T> =
        !!array?filter(predicate)

    let inline reverseImpl (array: 'T[]) : 'T[] = !!array?reverse()

    let inline copyImpl (array: 'T[]) : 'T[] = !!array?slice()

    let inline skipImpl (array: 'T[]) (count: int) : 'T[] = !!array?slice(count)

    let inline subArrayImpl (array: 'T[]) (start: int) (count: int) : 'T[] = !!array?slice(start, start + count)

    let inline indexOfImpl (array: 'T[]) (item: 'T) (start: int) : int = !!array?indexOf(item, start)

    let inline findImpl (predicate: 'T -> bool) (array: 'T[]) : 'T option = !!array?find(predicate)

    let inline findIndexImpl (predicate: 'T -> bool) (array: 'T[]) : int = !!array?findIndex(predicate)

    let inline collectImpl (mapping: 'T -> 'U[]) (array: 'T[]) : 'U[] = !!array?flatMap(mapping)

    let inline containsImpl (predicate: 'T -> bool) (array: 'T[]) : bool = !!array?filter(predicate)

    let inline existsImpl (predicate: 'T -> bool) (array: 'T[]) : bool = !!array?some(predicate)

    let inline forAllImpl (predicate: 'T -> bool) (array: 'T[]) : bool = !!array?every(predicate)

    let inline filterImpl (predicate: 'T -> bool) (array: 'T[]) : 'T[] = !!array?filter(predicate)

    let inline reduceImpl (reduction: 'T -> 'T -> 'T) (array: 'T[]) : 'T = !!array?reduce(reduction)

    let inline reduceBackImpl (reduction: 'T -> 'T -> 'T) (array: 'T[]) : 'T = !!array?reduceRight(reduction)

    // Inlining in combination with dynamic application may cause problems with uncurrying
    // Using Emit keeps the argument signature
    [<Emit("$1.sort($0)")>]
    let sortInPlaceWithImpl (comparer: 'T -> 'T -> int) (array: 'T[]) : unit = nativeOnly

    [<Emit("$0.sort()")>]
    let sortInPlaceNumericImpl (array: 'T[]) : unit = nativeOnly

    let inline arrayAccessImpl (index: int) (array: 'T[]) : 'T = emitJsExpr (index, array) "$1[$0]"

    // A typed array element is never null or an option, so it is its own `Some`
    [<Emit("$1[$0]")>]
    let typedArrayAccessAsOptionImpl (index: int) (array: 'T[]) : 'T option = nativeOnly

    [<Emit("$0[$1]")>]
    let arrayGetItemImpl (array: 'T[]) (index: int) : 'T = nativeOnly

    [<Emit("$0[$1] = $2")>]
    let arraySetItemImpl (array: 'T[]) (index: int) (item: 'T) : unit = nativeOnly
