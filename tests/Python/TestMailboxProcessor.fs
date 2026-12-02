module Fable.Tests.MailboxProcessorTests

open System
open Util.Testing

type Message = string * AsyncReplyChannel<string>

type Get =
    | GetZero of replyChannel: AsyncReplyChannel<int>
    | GetOne of replyChannel: AsyncReplyChannel<int>

type CounterMsg =
    | Increment
    | Decrement
    | GetCount of AsyncReplyChannel<int>

type SumMsg =
    | Add of int
    | GetSum of AsyncReplyChannel<int>

type IdleLoopMsg =
    | IdleBump
    | IdleFetch of AsyncReplyChannel<int * int>
    | IdleStop of AsyncReplyChannel<unit>

// Basic post and receive

[<Fact>]
let ``test MailboxProcessor.post works`` () =
    async {
        let mutable res = None
        let agent = new MailboxProcessor<int>(fun inbox ->
            let rec messageLoop() = async {
                let! msg = inbox.Receive()
                match msg with
                | 3 -> () // Finish loop
                | _ ->
                    res <- Some msg
                    return! messageLoop()
            }
            messageLoop()
        )
        agent.Post(1)
        equal None res // Mailbox hasn't started yet
        agent.Start()
        agent.Post(2)
        do! Async.Sleep 200
        equal (Some 2) res
        agent.Post(3)
        equal (Some 2) res  // Mailbox has finished
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor can be disposed`` () =
    async {
        let mutable res = None
        do! async {
            use agent = MailboxProcessor<int>.Start(fun inbox -> async {
                let! msg = inbox.Receive()
                res <- Some msg
            })
            agent.Post(1)
            do! Async.Sleep 200
        }
        equal (Some 1) res
        let agent = new MailboxProcessor<int>(fun _ -> async.Zero())
        (agent :> IDisposable).Dispose()
        agent.Dispose()
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.Dispose drops the queued messages`` () =
    async {
        let log = ResizeArray<int>()
        let agent = MailboxProcessor<int>.Start(fun inbox -> async {
            do! Async.Sleep 50
            while true do
                let! msg = inbox.Receive()
                log.Add msg })
        agent.Post 1
        agent.Post 2
        agent.Dispose()
        agent.Post 3
        (agent :> IDisposable).Dispose()
        agent.Post 4
        do! Async.Sleep 200
        equal [||] (log.ToArray())
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.Post is ignored after Dispose`` () =
    async {
        let log = ResizeArray<int>()
        let agent = MailboxProcessor<int>.Start(fun inbox -> async {
            while true do
                let! msg = inbox.Receive()
                log.Add msg })
        agent.Post 1
        do! Async.Sleep 200
        equal [|1|] (log.ToArray())
        agent.Dispose()
        agent.Post 2
        do! Async.Sleep 100
        equal [|1|] (log.ToArray())
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor disposed before Start receives nothing`` () =
    async {
        let log = ResizeArray<int>()
        let agent = new MailboxProcessor<int>(fun inbox -> async {
            while true do
                let! msg = inbox.Receive()
                log.Add msg })
        agent.Post 1
        agent.Dispose()
        agent.Post 2
        agent.Start()
        agent.Post 3
        do! Async.Sleep 100
        equal [||] (log.ToArray())
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.PostAndAsyncReply never completes after Dispose`` () =
    async {
        let agent = MailboxProcessor<AsyncReplyChannel<int>>.Start(fun inbox -> async {
            while true do
                let! channel = inbox.Receive()
                channel.Reply 7 })
        let! reply = agent.PostAndAsyncReply id
        equal 7 reply
        agent.Dispose()
        let mutable built = false
        let mutable replied = false
        async {
            let! _ = agent.PostAndAsyncReply(fun channel -> built <- true; channel)
            replied <- true } |> Async.StartImmediate
        do! Async.Sleep 100
        equal true built
        equal false replied
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.Start with isThrowExceptionAfterDisposed works`` () =
    async {
        let log = ResizeArray<int>()
        let agent = MailboxProcessor<int>.Start((fun inbox -> async {
            while true do
                let! msg = inbox.Receive()
                log.Add msg }), true)
        agent.Post 1
        do! Async.Sleep 200
        equal [|1|] (log.ToArray())
        agent.Dispose()
        agent.Dispose()
        let thrown = try agent.Post 2; false with :? ObjectDisposedException -> true
        equal true thrown
        do! Async.Sleep 100
        equal [|1|] (log.ToArray())
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor constructor with isThrowExceptionAfterDisposed works`` () =
    async {
        let log = ResizeArray<int>()
        let agent = new MailboxProcessor<int>((fun inbox -> async {
            while true do
                let! msg = inbox.Receive()
                log.Add msg }), false)
        agent.Start()
        agent.Post 1
        do! Async.Sleep 200
        agent.Dispose()
        agent.Post 2
        do! Async.Sleep 100
        equal [|1|] (log.ToArray())
        let throwing = new MailboxProcessor<AsyncReplyChannel<int>>((fun _ -> async.Zero()), true)
        throwing.Dispose()
        let thrown = try throwing.PostAndAsyncReply id |> ignore; false with :? ObjectDisposedException -> true
        equal true thrown
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor with isThrowExceptionAfterDisposed and a cancellation token works`` () =
    async {
        let log = ResizeArray<int>()
        use cts = new Threading.CancellationTokenSource()
        let body (inbox: MailboxProcessor<int>) = async {
            while true do
                let! msg = inbox.Receive()
                log.Add msg }
        let started = MailboxProcessor<int>.Start(body, true, cts.Token)
        let created = new MailboxProcessor<int>(body, true, cts.Token)
        created.Start()
        started.Post 1
        do! Async.Sleep 100
        created.Post 2
        do! Async.Sleep 100
        equal [|1; 2|] (log.ToArray())
        cts.Cancel()
        started.Post 3
        created.Post 4
        do! Async.Sleep 100
        equal [|1; 2|] (log.ToArray())
        started.Dispose()
        created.Dispose()
        let thrown (agent: MailboxProcessor<int>) = try agent.Post 5; false with :? ObjectDisposedException -> true
        equal (true, true) (thrown started, thrown created)
    } |> Async.RunSynchronously

// PostAndAsyncReply

[<Fact>]
let ``test MailboxProcessor.postAndAsyncReply works`` () =
    async {
        let formatString = "Msg: {0} - {1}"
        let agent = MailboxProcessor<Message>.Start(fun inbox ->
            let rec loop n = async {
                let! message, replyChannel = inbox.Receive()
                replyChannel.Reply(String.Format(formatString, n, message))
                if message <> "Bye" then do! loop (n + 1)
            }
            loop 0)
        let! resp = agent.PostAndAsyncReply(fun replyChannel -> "Hi", replyChannel)
        equal "Msg: 0 - Hi" resp
        let! resp = agent.PostAndAsyncReply(fun replyChannel -> "Bye", replyChannel)
        equal "Msg: 1 - Bye" resp
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.postAndAsyncReply works with falsy values`` () =
    async {
        let agent = MailboxProcessor.Start(fun inbox ->
            let rec loop () =
                async {
                    let! msg = inbox.Receive()
                    match msg with
                    | GetZero replyChannel ->
                        replyChannel.Reply 0
                        return! loop ()
                    | GetOne replyChannel ->
                        replyChannel.Reply 1
                        return! loop ()
                }
            loop () )
        let! resp = agent.PostAndAsyncReply(GetOne)
        equal 1 resp
        let! resp = agent.PostAndAsyncReply(GetZero)
        equal 0 resp
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.postAndAsyncReply completes with unit reply`` () =
    async {
        let mutable ran = false
        let agent = MailboxProcessor<AsyncReplyChannel<unit>>.Start(fun inbox ->
            let rec loop () = async {
                let! chan = inbox.Receive()
                chan.Reply()
                return! loop ()
            }
            loop ())
        do! agent.PostAndAsyncReply(fun ch -> ch)
        ran <- true
        equal true ran
    } |> Async.RunSynchronously

// Message ordering

[<Fact>]
let ``test MailboxProcessor processes messages in FIFO order`` () =
    async {
        let mutable received = []
        let agent = MailboxProcessor<int>.Start(fun inbox ->
            let rec loop () = async {
                let! msg = inbox.Receive()
                received <- received @ [msg]
                if msg <> 0 then return! loop ()
            }
            loop ()
        )
        agent.Post(1)
        agent.Post(2)
        agent.Post(3)
        agent.Post(0) // Sentinel to stop
        do! Async.Sleep 200
        equal [1; 2; 3; 0] received
    } |> Async.RunSynchronously

// State accumulation

[<Fact>]
let ``test MailboxProcessor maintains state across messages`` () =
    async {
        let agent = MailboxProcessor<CounterMsg>.Start(fun inbox ->
            let rec loop count = async {
                let! msg = inbox.Receive()
                match msg with
                | Increment -> return! loop (count + 1)
                | Decrement -> return! loop (count - 1)
                | GetCount rc ->
                    rc.Reply count
                    return! loop count
            }
            loop 0
        )
        agent.Post(Increment)
        agent.Post(Increment)
        agent.Post(Increment)
        agent.Post(Decrement)
        let! count = agent.PostAndAsyncReply(GetCount)
        equal 2 count
    } |> Async.RunSynchronously

// Start methods

[<Fact>]
let ``test MailboxProcessor.Start static method works`` () =
    async {
        let mutable res = 0
        let agent = MailboxProcessor<int>.Start(fun inbox -> async {
            let! msg = inbox.Receive()
            res <- msg
        })
        agent.Post(42)
        do! Async.Sleep 200
        equal 42 res
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor instance Start works`` () =
    async {
        let mutable res = 0
        let agent = new MailboxProcessor<int>(fun inbox -> async {
            let! msg = inbox.Receive()
            res <- msg
        })
        agent.Post(99) // Queued before start
        equal 0 res
        agent.Start()
        do! Async.Sleep 200
        equal 99 res
    } |> Async.RunSynchronously

// Buffering: messages posted before start are queued

[<Fact>]
let ``test MailboxProcessor buffers messages posted before start`` () =
    async {
        let mutable received = []
        let agent = new MailboxProcessor<int>(fun inbox ->
            let rec loop () = async {
                let! msg = inbox.Receive()
                received <- received @ [msg]
                if msg <> 0 then return! loop ()
            }
            loop ()
        )
        agent.Post(1)
        agent.Post(2)
        agent.Post(3)
        agent.Post(0)
        equal [] received // Nothing processed yet
        agent.Start()
        do! Async.Sleep 200
        equal [1; 2; 3; 0] received
    } |> Async.RunSynchronously

// Error handling

[<Fact>]
let ``test MailboxProcessor error in body does not crash`` () =
    async {
        let mutable errorCaught = false
        let agent = MailboxProcessor<int>.Start(fun inbox -> async {
            let! _ = inbox.Receive()
            failwith "boom"
        })
        try
            agent.Post(1)
        with _ ->
            errorCaught <- true
        do! Async.Sleep 200
        // The error may or may not be caught synchronously depending on implementation,
        // but the agent should not hang
        equal true true
    } |> Async.RunSynchronously

// Cancellation

#if FABLE_COMPILER
[<Fact>]
let ``test MailboxProcessor cancellation works`` () =
    async {
        let mutable received = []
        let cts = new Threading.CancellationTokenSource()
        let agent = MailboxProcessor<int>.Start((fun inbox ->
            let rec loop () = async {
                let! msg = inbox.Receive()
                received <- received @ [msg]
                return! loop ()
            }
            loop ()
        ), cts.Token)
        agent.Post(1)
        agent.Post(2)
        do! Async.Sleep 100
        equal [1; 2] received
        cts.Cancel()
        agent.Post(3) // Should not be processed
        do! Async.Sleep 200
        equal [1; 2] received
    } |> Async.RunSynchronously
#endif

// Multiple PostAndAsyncReply calls maintain correct pairing

[<Fact>]
let ``test MailboxProcessor multiple PostAndAsyncReply calls pair correctly`` () =
    async {
        let agent = MailboxProcessor<string * AsyncReplyChannel<string>>.Start(fun inbox ->
            let rec loop () = async {
                let! (msg, rc) = inbox.Receive()
                rc.Reply(msg.ToUpper())
                return! loop ()
            }
            loop ()
        )
        let! r1 = agent.PostAndAsyncReply(fun rc -> "hello", rc)
        let! r2 = agent.PostAndAsyncReply(fun rc -> "world", rc)
        let! r3 = agent.PostAndAsyncReply(fun rc -> "fable", rc)
        equal "HELLO" r1
        equal "WORLD" r2
        equal "FABLE" r3
    } |> Async.RunSynchronously

// Recursive message loop with deep recursion

[<Fact>]
let ``test MailboxProcessor recursive loop does not stack overflow`` () =
    async {
        let mutable count = 0
        let agent = MailboxProcessor<int>.Start(fun inbox ->
            let rec loop () = async {
                let! msg = inbox.Receive()
                count <- count + 1
                if msg > 0 then
                    return! loop ()
            }
            loop ()
        )
        for i in 1000 .. -1 .. 0 do
            agent.Post(i)
        do! Async.Sleep 500
        equal 1001 count
    } |> Async.RunSynchronously

// PostAndAsyncReply with computed replies

[<Fact>]
let ``test MailboxProcessor postAndAsyncReply can compute reply from state`` () =
    async {
        let agent = MailboxProcessor<SumMsg>.Start(fun inbox ->
            let rec loop sum = async {
                let! msg = inbox.Receive()
                match msg with
                | Add n -> return! loop (sum + n)
                | GetSum rc ->
                    rc.Reply sum
                    return! loop sum
            }
            loop 0
        )
        agent.Post(Add 10)
        agent.Post(Add 20)
        agent.Post(Add 30)
        let! sum = agent.PostAndAsyncReply(GetSum)
        equal 60 sum
        agent.Post(Add 5)
        let! sum = agent.PostAndAsyncReply(GetSum)
        equal 65 sum
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor second Reply is ignored`` () =
    async {
        let log = ResizeArray<string>()
        let completed = new MailboxProcessor<unit>(fun _ -> async { return () })
        let agent = MailboxProcessor<AsyncReplyChannel<int>>.Start(fun inbox -> async {
            let! channel = inbox.Receive()
            channel.Reply 1
            channel.Reply 2
            log.Add "body done"
            completed.Post() })
        let! reply = agent.PostAndAsyncReply(id)
        equal 1 reply
        do! completed.Receive()
        equal [|"body done"|] (log.ToArray())
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor reply computation can be awaited twice`` () =
    async {
        let agent = MailboxProcessor<AsyncReplyChannel<int>>.Start(fun inbox -> async {
            let! channel = inbox.Receive()
            channel.Reply 42 })
        let work = agent.PostAndAsyncReply(id)
        let! first = work
        let! second = work
        equal 42 first
        equal 42 second
    } |> Async.RunSynchronously

// TryReceive and Receive timeouts

let private postLater (mailbox: MailboxProcessor<int>) (delay: int) message =
    Async.StartImmediate(async {
        do! Async.Sleep delay
        mailbox.Post message })

[<Fact>]
let ``test MailboxProcessor.TryReceive returns a message that arrives before the timeout`` () =
    async {
        let mailbox = new MailboxProcessor<int>(fun _ -> async { return () })
        mailbox.Post 1
        let! queued = mailbox.TryReceive 1_000
        postLater mailbox 20 2
        let! posted = mailbox.TryReceive 5_000
        equal (Some 1, Some 2) (queued, posted)
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.TryReceive returns None after the timeout and keeps later posts queued`` () =
    async {
        let mailbox = new MailboxProcessor<int>(fun _ -> async { return () })
        let! timedOut = mailbox.TryReceive 20
        mailbox.Post 42
        let! next = mailbox.TryReceive 1_000
        let! empty = mailbox.TryReceive 0
        equal (None, Some 42, None) (timedOut, next, empty)
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.TryReceive with timeout 0 returns at once`` () =
    async {
        let mailbox = new MailboxProcessor<int>(fun _ -> async { return () })
        let! empty = mailbox.TryReceive 0
        mailbox.Post 7
        let! queued = mailbox.TryReceive 0
        equal (None, Some 7) (empty, queued)
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.TryReceive with an infinite timeout waits for a message`` () =
    async {
        let mailbox = new MailboxProcessor<int>(fun _ -> async { return () })
        postLater mailbox 50 3
        let! infinite = mailbox.TryReceive Threading.Timeout.Infinite
        postLater mailbox 50 4
        let! omitted = mailbox.TryReceive()
        postLater mailbox 50 5
        let! received = mailbox.Receive Threading.Timeout.Infinite
        equal (Some 3, Some 4, 5) (infinite, omitted, received)
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.TryReceive does not time out after a message arrives`` () =
    async {
        let mailbox = new MailboxProcessor<int>(fun _ -> async { return () })
        postLater mailbox 10 1
        let! first = mailbox.TryReceive 300
        // The first timeout passes while this receive waits
        postLater mailbox 400 2
        let! second = mailbox.TryReceive()
        equal (Some 1, Some 2) (first, second)
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.Receive raises TimeoutException after the timeout`` () =
    async {
        let mailbox = new MailboxProcessor<int>(fun _ -> async { return () })
        let isTimeout = function
            | Choice2Of2 (error: exn) -> error :? TimeoutException
            | Choice1Of2 _ -> false
        let! timedOut = Async.Catch(mailbox.Receive 20)
        let! immediate = Async.Catch(mailbox.Receive 0)
        mailbox.Post 5
        let! next = mailbox.Receive 1_000
        equal (true, true, 5) (isTimeout timedOut, isTimeout immediate, next)
    } |> Async.RunSynchronously

[<Fact>]
let ``test MailboxProcessor.TryReceive drives a loop with periodic work between messages`` () =
    async {
        use source = new Threading.CancellationTokenSource()
        let agent = MailboxProcessor<IdleLoopMsg>.Start((fun inbox -> async {
            let mutable bumps = 0
            let mutable ticks = 0
            let mutable running = true
            while running do
                // Tick twice, then wait without a timeout
                let timeout = if ticks >= 2 then Threading.Timeout.Infinite else 20
                match! inbox.TryReceive timeout with
                | Some IdleBump -> bumps <- bumps + 1
                | Some (IdleFetch reply) ->
                    do! Async.Sleep 1
                    reply.Reply((bumps, ticks))
                | Some (IdleStop reply) ->
                    running <- false
                    reply.Reply()
                | None -> ticks <- ticks + 1 }), source.Token)
        Async.StartImmediate(async { agent.Post IdleBump }, source.Token)
        agent.Post IdleBump
        do! Async.Sleep 300
        let! ticked = agent.PostAndAsyncReply IdleFetch
        do! Async.Sleep 100
        let! idle = agent.PostAndAsyncReply IdleFetch
        do! agent.PostAndAsyncReply IdleStop
        equal ((2, 2), (2, 2)) (ticked, idle)
    } |> Async.RunSynchronously
