module Fable.Tests.TaskTests

open Fable.Tests.Util
open Util.Testing

[<Fact>]
let ``test task return works`` () =
    let tsk = task { return 42 }
    tsk.Result |> equal 42

[<Fact>]
let ``test task let bang works`` () =
    let tsk = task {
        let! x = task { return 10 }
        let! y = task { return 20 }
        return x + y
    }
    tsk.Result |> equal 30

[<Fact>]
let ``test task do bang works`` () =
    let mutable x = 0
    let tsk = task {
        do! task { x <- 42; return () }
        return x
    }
    tsk.Result |> equal 42

[<Fact>]
let ``test task return from works`` () =
    let inner = task { return "hello" }
    let outer = task { return! inner }
    outer.Result |> equal "hello"

[<Fact>]
let ``test task can bind an Async`` () =
    let work = async {
        do! Async.Sleep 10
        return 41
    }
    let tsk = task {
        let! x = work
        return x + 1
    }
    tsk.Result |> equal 42

[<Fact>]
let ``test task can return! an Async`` () =
    let work = async {
        do! Async.Sleep 10
        return 42
    }
    let tsk = task { return! work }
    tsk.Result |> equal 42

[<Fact>]
let ``test Task.GetAwaiter().GetResult() works`` () =
    let tsk = task { return 42 }
    tsk.GetAwaiter().GetResult() |> equal 42

[<Fact>]
let ``test Task.Delay works`` () =
    let mutable steps = []
    let tsk = task {
        steps <- "before" :: steps
        do! System.Threading.Tasks.Task.Delay 20
        do! System.Threading.Tasks.Task.Delay(System.TimeSpan.FromMilliseconds 10.)
        steps <- "after" :: steps
    }
    tsk.Result
    equal [ "after"; "before" ] steps

[<Fact>]
let ``test Task.Delay starts when created`` () =
    let watch = System.Diagnostics.Stopwatch.StartNew()
    let delay = System.Threading.Tasks.Task.Delay 300
    Async.RunSynchronously(Async.Sleep 300)
    let tsk = task { do! delay }
    tsk.Result
    (watch.ElapsedMilliseconds < 550L) |> equal true

[<Fact>]
let ``test Task.Delay can be cancelled`` () =
    let cts = new System.Threading.CancellationTokenSource()
    let delay = System.Threading.Tasks.Task.Delay(1000, cts.Token)
    cts.Cancel()
    let tsk = task {
        try
            do! delay
            return false
        with _ -> return true
    }
    tsk.Result |> equal true

[<Fact>]
let ``test Task.Delay rejects a delay below -1`` () =
    let mutable raised = false
    try
        System.Threading.Tasks.Task.Delay(-2) |> ignore
    with :? System.ArgumentOutOfRangeException -> raised <- true
    equal true raised

[<Fact>]
let ``test Task.Delay rejects a TimeSpan out of range`` () =
    let message (delay: System.TimeSpan) =
        try
            System.Threading.Tasks.Task.Delay delay |> ignore
            "ok"
        with :? System.ArgumentOutOfRangeException as error -> error.Message
    let expected =
        "The value needs to translate in milliseconds to -1 (signifying an infinite timeout), 0, or a positive integer less than or equal to the maximum allowed timer duration. (Parameter 'delay')"
    message (System.TimeSpan.FromMilliseconds -2.) |> equal expected
    message (System.TimeSpan.FromMilliseconds 4294967295.) |> equal expected
    message (System.TimeSpan.FromDays 60.) |> equal expected
    message (System.TimeSpan.FromMilliseconds -1.5) |> equal "ok"
    message (System.TimeSpan.FromMilliseconds 4294967294.) |> equal "ok"

[<Fact>]
let ``test Task.Delay that has elapsed isn't cancelled by a later cancellation`` () =
    let cts = new System.Threading.CancellationTokenSource()
    let delay = System.Threading.Tasks.Task.Delay(10, cts.Token)
    Async.RunSynchronously(Async.Sleep 100)
    cts.Cancel()
    let tsk = task {
        do! delay
        return "ok"
    }
    tsk.Result |> equal "ok"

[<Fact>]
let ``test Task.Delay of 0 isn't cancelled by a cancellation right after it`` () =
    let cts = new System.Threading.CancellationTokenSource()
    let delay = System.Threading.Tasks.Task.Delay(0, cts.Token)
    cts.Cancel()
    let tsk = task {
        do! delay
        return "ok"
    }
    tsk.Result |> equal "ok"

[<Fact>]
let ``test Task.Delay cancelled before it elapses stays cancelled`` () =
    let cts = new System.Threading.CancellationTokenSource()
    let delay = System.Threading.Tasks.Task.Delay(100, cts.Token)
    Async.RunSynchronously(Async.Sleep 20)
    cts.Cancel()
    Async.RunSynchronously(Async.Sleep 200)
    let tsk = task {
        try
            do! delay
            return "ok"
        with error -> return error.Message
    }
    tsk.Result |> equal "A task was canceled."

[<Fact>]
let ``test Task.Delay(...).GetAwaiter().GetResult() works`` () =
    System.Threading.Tasks.Task.Delay(10).GetAwaiter().GetResult() |> equal ()

[<Fact>]
let ``test task turns a cancelled Async into a TaskCanceledException`` () =
    let cancelled: Async<int> =
        Async.FromContinuations(fun (_, _, ccont) -> ccont (System.OperationCanceledException "inner"))
    let caught = task {
        try
            let! x = cancelled
            return string x
        with error -> return "caught " + error.Message
    }
    caught.Result |> equal "caught A task was canceled."
    let message =
        try
            (task { return! cancelled }).GetAwaiter().GetResult() |> string
        with error -> error.Message
    equal "A task was canceled." message

[<Fact>]
let ``test task try-with works`` () =
    let mutable result = 0
    let tsk = task {
        try
            failwith "boom"
        with _e ->
            result <- 42
    }
    tsk.Result
    equal 42 result

[<Fact>]
let ``test task while works`` () =
    let mutable result = 0
    let tsk = task {
        while result < 10 do
            result <- result + 1
    }
    tsk.Result
    equal 10 result

[<Fact>]
let ``test task for works`` () =
    let inputs = [| 1; 2; 3 |]
    let mutable result = 0
    let tsk = task {
        for inp in inputs do
            result <- result + inp
    }
    tsk.Result
    equal 6 result

[<Fact>]
let ``test task sequential composition works`` () =
    let mutable count = 0
    let tsk = task {
        let! a = task { count <- count + 1; return count }
        let! b = task { count <- count + 1; return count }
        return a + b
    }
    tsk.Result |> equal 3

[<Fact>]
let ``test Async.AwaitTask works`` () =
    let t = task { return 1 }
    t |> Async.AwaitTask |> Async.RunSynchronously |> equal 1

[<Fact>]
let ``test Async.AwaitTask works inside async CE`` () =
    let comp = async {
        let! x = task { return 10 } |> Async.AwaitTask
        let! y = task { return 20 } |> Async.AwaitTask
        return x + y
    }
    comp |> Async.RunSynchronously |> equal 30
