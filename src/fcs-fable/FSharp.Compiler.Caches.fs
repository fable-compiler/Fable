//------------------------------------------------------------------------
// shims for things not yet implemented in Fable
//------------------------------------------------------------------------

namespace FSharp.Compiler.Caches

open System.Collections.Generic

[<RequireQualifiedAccess>]
type EvictionMode =
    | NoEviction
    | Immediate
    | MailboxProcessor

[<RequireQualifiedAccess>]
type CacheOptions<'Key> =
    {
        TotalCapacity: int
        HeadroomPercentage: int
        EvictionMode: EvictionMode
        Comparer: IEqualityComparer<'Key>
    }

module CacheOptions =
    let getDefault (comparer: IEqualityComparer<'Key>): CacheOptions<'Key> =
        {
            TotalCapacity = 1024
            HeadroomPercentage = 20
            EvictionMode = EvictionMode.NoEviction
            Comparer = comparer
        }

    let withNoEviction (options: CacheOptions<'Key>): CacheOptions<'Key> =
        { options with EvictionMode = EvictionMode.NoEviction }

// no eviction, just a Dictionary
type Cache<'Key, 'Value>(options: CacheOptions<'Key>, ?name: string) =
    let xs = Dictionary<'Key, 'Value>(options.Comparer)

    member _.Name = defaultArg name ""

    member _.TryGetValue (key: 'Key): bool * 'Value =
        match xs.TryGetValue(key) with
        | true, v -> (true, v)
        | false, v -> (false, v)

    member _.TryAdd (key: 'Key, value: 'Value): bool =
        if xs.ContainsKey(key)
        then false
        else xs.Add(key, value); true

    member _.GetOrAdd (key: 'Key, valueFactory: 'Key -> 'Value): 'Value =
        match xs.TryGetValue(key) with
        | true, v -> v
        | _ -> let v = valueFactory key in xs.Add(key, v); v

    member _.AddOrUpdate (key: 'Key, value: 'Value): unit =
        xs[key] <- value
