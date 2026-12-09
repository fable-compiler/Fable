-module(fable_async).
-export([
    start_immediate/1, start_immediate/2,
    start_child/1, start_child/2,
    run_synchronously/1, run_synchronously/2, run_synchronously/3,
    start_with_continuations/4, start_with_continuations/5,
    sleep/1,
    await_event/1, await_event/2,
    parallel/1, parallel/2,
    choice/1,
    sequential/1,
    catch_async/1,
    try_cancelled/2,
    ignore/1,
    from_continuations/1,
    start_as_task/1, start_as_task/2, start_as_task/3,
    start_immediate_as_task/1, start_immediate_as_task/2,
    async_as_task/1,
    task_delay/1, task_delay/2,
    task_delay_timespan/1, task_delay_timespan/2,
    on_cancel/1,
    await_task/1,
    cancellation_token/0,
    create_cancellation_token/0, create_cancellation_token/1,
    wrap_error/1,
    record_stacktrace/2,
    clear_stacktrace/0
]).

-type async_ctx() :: #{
    on_success := fun(),
    on_error := fun(),
    on_cancel := fun(),
    cancel_token := reference() | undefined,
    wait_for_async := boolean()
}.
-type async(T) :: fun((async_ctx()) -> T).

-spec start_immediate(async(term())) -> term().
-spec start_immediate(async(term()), reference() | undefined) -> term().
-spec start_child(async(term())) -> async(async(term())).
-spec start_child(async(term()), non_neg_integer() | undefined) -> async(async(term())).
-spec run_synchronously(async(term())) -> term().
-spec run_synchronously(async(term()), integer() | reference() | undefined) -> term().
-spec run_synchronously(async(term()), integer() | undefined, reference() | undefined) -> term().
-spec start_with_continuations(async(term()), fun(), fun(), fun()) -> term().
-spec start_with_continuations(async(term()), fun(), fun(), fun(), reference() | undefined) ->
    term().
-spec sleep(non_neg_integer()) -> async(ok).
-spec parallel(list() | reference()) -> async(reference()).
-spec parallel(list() | reference(), pos_integer() | undefined) -> async(reference()).
-spec choice(list() | reference()) -> async(term()).
-spec sequential(list()) -> async(list()).
-spec catch_async(async(term())) -> async(term()).
-spec try_cancelled(async(term()), fun((term()) -> term())) -> async(term()).
-spec ignore(async(term())) -> async(ok).
-spec from_continuations(fun()) -> async(term()).
-spec start_as_task(async(term())) -> async(term()).
-spec start_as_task(async(term()), term()) -> async(term()).
-spec start_as_task(async(term()), term(), reference() | undefined) -> async(term()).
-spec start_immediate_as_task(async(term())) -> async(term()).
-spec start_immediate_as_task(async(term()), reference() | undefined) -> async(term()).
-spec task_delay(integer()) -> async(ok).
-spec task_delay(integer(), reference() | undefined) -> async(ok).
-spec task_delay_timespan(integer()) -> async(ok).
-spec task_delay_timespan(integer(), reference() | undefined) -> async(ok).
-spec async_as_task(async(term())) -> async(term()).
-spec on_cancel(fun((ok) -> term())) -> async(map()).
-spec await_task(async(term())) -> async(term()).
-spec cancellation_token() -> async(reference() | undefined).
-spec create_cancellation_token() -> reference().
-spec create_cancellation_token(term()) -> reference().
-spec record_stacktrace(term(), erlang:stacktrace()) -> ok.
-spec clear_stacktrace() -> ok.

%% An error inside an async computation does not propagate as an exception: it is caught where it
%% happens and handed to the context's `on_error` as a bare term, so by the time
%% `run_synchronously` re-raises it the original stacktrace is long gone and the failure is
%% reported at the re-raise instead of where it happened. Every catch site in the async runtime
%% (here and in `fable_async_builder`) that hands an error onward therefore parks the stacktrace
%% it caught, so the re-raise can restore it.
%%
%% A parked entry is tagged with the enclosing `run_synchronously` call's token and only that call
%% can consume it. Untagged, a stacktrace parked for an error that was later *handled* (a
%% `try_with` whose handler succeeded) would linger in the process dictionary and could be
%% restored onto an unrelated later error that happened to be an equal term — attaching a
%% plausible but wrong stacktrace, which is the very failure this mechanism exists to remove.
-define(STACKTRACE_KEY, '$fable_async_stacktrace').
-define(RUN_KEY, '$fable_async_run').
-define(MAX_TIMER_MS, 4294967294).
-define(DELAY_PENDING, 0).
-define(DELAY_ELAPSED, 1).
-define(DELAY_CANCELLED, 2).

%% @private Park the stacktrace of an error being handed to an `on_error` continuation.
record_stacktrace(Err, Stacktrace) ->
    case get(?RUN_KEY) of
        %% Outside any run_synchronously nothing can restore it, and parking it would only leave
        %% a stale entry behind in a long-lived process.
        undefined ->
            ok;
        Run ->
            put(?STACKTRACE_KEY, {Run, Err, Stacktrace}),
            ok
    end.

%% @private Drop the parked stacktrace, if any. Called where an error is handled rather than
%% propagated, so it cannot outlive the failure it belongs to.
clear_stacktrace() ->
    erase(?STACKTRACE_KEY),
    ok.

%% Re-raise with the stacktrace captured where the error was raised, when the parked one belongs
%% to this error and to this run — `erlang:error/1` would build a fresh one pointing at this line.
%% Errors that crossed a process boundary, or that were rewritten on the way up (`wrap_error`), do
%% not match and fall back to a fresh stacktrace.
reraise(Run, {Run, Err, Stacktrace}, Err) -> erlang:raise(error, Err, Stacktrace);
reraise(_Run, _Parked, Err) -> erlang:error(Err).

%% Default context: run inline in current process
default_ctx(CancelToken) ->
    #{
        on_success => fun(_) -> ok end,
        on_error => fun(E) -> erlang:error(E) end,
        on_cancel => fun(_) -> ok end,
        cancel_token => CancelToken,
        wait_for_async => false
    }.

%% StartImmediate: run with default context (fire-and-forget)
start_immediate(Computation) -> start_immediate(Computation, undefined).
start_immediate(Computation, CancelToken) ->
    Computation(default_ctx(CancelToken)).

%% StartChild: run the computation concurrently and return an inner async that
%% waits for (and yields) its result. Mirrors .NET Async.StartChild: the child
%% starts immediately with the parent's cancellation token, and awaiting the
%% returned inner async blocks until it finishes. The optional timeout only runs
%% while the result is awaited; when it expires, the child's linked token is
%% cancelled (except for a timeout of 0) and the awaiter gets a TimeoutException.
%% A timeout below -1 raises ArgumentOutOfRangeException when an unfinished child is awaited.
start_child(Computation) -> start_child(Computation, undefined).
start_child(Computation, Timeout) ->
    fun(Ctx) ->
        ParentToken = maps:get(cancel_token, Ctx),
        TimeoutMs = child_timeout(Timeout),
        {Token, Registration} =
            case TimeoutMs of
                infinity -> {ParentToken, undefined};
                {invalid, _} -> {ParentToken, undefined};
                _ -> linked_token(ParentToken)
            end,
        Child = spawn_child(Computation, Token, Registration),
        Inner = fun(InnerCtx) ->
            case await_child(Child, wait_timeout(TimeoutMs)) of
                {ok, Value} -> (maps:get(on_success, InnerCtx))(Value);
                {error, Err} -> (maps:get(on_error, InnerCtx))(wrap_error(Err));
                {cancelled, Err} ->
                    case fable_cancellation:is_cancellation_requested(maps:get(cancel_token, InnerCtx)) of
                        true -> (maps:get(on_cancel, InnerCtx))(Err);
                        false -> (maps:get(on_error, InnerCtx))(Err)
                    end;
                timeout ->
                    case TimeoutMs of
                        {invalid, Invalid} ->
                            (maps:get(on_error, InnerCtx))(invalid_child_timeout(Invalid));
                        0 ->
                            (maps:get(on_error, InnerCtx))(child_timeout_exception());
                        _ ->
                            fable_cancellation:cancel(Token),
                            (maps:get(on_error, InnerCtx))(child_timeout_exception())
                    end
            end
        end,
        (maps:get(on_success, Ctx))(Inner)
    end.

child_timeout(undefined) -> infinity;
child_timeout(-1) -> infinity;
child_timeout(Timeout) when Timeout < -1 -> {invalid, Timeout};
child_timeout(Timeout) -> Timeout.

wait_timeout({invalid, _}) -> 0;
wait_timeout(Timeout) -> Timeout.

child_timeout_exception() ->
    #{exn_type => timeout_exception, message => <<"The operation has timed out."/utf8>>}.

invalid_child_timeout(Timeout) ->
    Value = integer_to_binary(Timeout),
    #{
        exn_type => argument_out_of_range_exception,
        message => <<"millisecondsTimeOutInterval ('", Value/binary,
                     "') must be greater than or equal to '-1'. (Parameter 'millisecondsTimeOutInterval')\nActual value was ",
                     Value/binary, ".">>,
        param_name => <<"millisecondsTimeOutInterval">>,
        actual_value => Timeout
    }.

linked_token(ParentToken) ->
    Token = fable_cancellation:create(),
    Registration = fable_cancellation:register(ParentToken, fun(_) -> fable_cancellation:cancel(Token) end),
    {Token, Registration}.

%% The child runs the computation to completion in its own process, then becomes
%% a small result holder that serves the outcome to any awaiter, from any process
%% and any number of times. Like a .NET task, the result stays available after the
%% process that started the child exits, so the holder lives until the VM stops.
spawn_child(Computation, Token, Registration) ->
    spawn_holder(fun() ->
        Outcome = run_outcome(Computation, Token),
        fable_utils:safe_dispose(Registration),
        Outcome
    end).

spawn_holder(Run) ->
    Done = atomics:new(1, []),
    Pid = spawn(fun() ->
        Outcome = Run(),
        atomics:put(Done, 1, 1),
        hold_outcome(Outcome)
    end),
    {Pid, Done}.

hold_outcome(Outcome) ->
    receive
        {get_child_outcome, ReplyTo} ->
            ReplyTo ! {ReplyTo, Outcome},
            hold_outcome(Outcome)
    end.

%% invariant: replies go to a monitor alias, so a reply that arrives after a timeout is dropped
%% instead of staying in the awaiter's mailbox.
await_child({Pid, Done}, Timeout) ->
    Monitor = erlang:monitor(process, Pid, [{alias, demonitor}]),
    Pid ! {get_child_outcome, Monitor},
    receive
        {Monitor, Outcome} -> child_reply(Monitor, Outcome);
        {'DOWN', Monitor, process, Pid, _} -> child_gone()
    after Timeout ->
        case atomics:get(Done, 1) of
            1 ->
                receive
                    {Monitor, Outcome} -> child_reply(Monitor, Outcome);
                    {'DOWN', Monitor, process, Pid, _} -> child_gone()
                end;
            _ ->
                erlang:demonitor(Monitor, [flush]),
                receive
                    {Monitor, Outcome} -> Outcome
                after 0 -> timeout
                end
        end
    end.

child_reply(Monitor, Outcome) ->
    erlang:demonitor(Monitor, [flush]),
    Outcome.

child_gone() ->
    {error, #{exn_type => invalid_operation_exception,
              message => <<"The result is no longer available because the process holding it has exited."/utf8>>}}.

%% RunSynchronously: unlimited waits run inline; finite deadlines use a worker.
run_synchronously(Computation) -> run_synchronously(Computation, undefined, undefined).
%% decision: retain native /2 token callers while compiled F# uses the unambiguous /3 ABI.
run_synchronously(Computation, Timeout) when is_integer(Timeout) ->
    run_synchronously(Computation, Timeout, undefined);
run_synchronously(Computation, CancelToken) ->
    run_synchronously(Computation, undefined, CancelToken).

run_synchronously(Computation, Timeout, CancelToken) when Timeout =:= undefined; Timeout =:= -1 ->
    run_inline(Computation, CancelToken);
run_synchronously(Computation, Timeout, CancelToken) when is_integer(Timeout), Timeout >= 0 ->
    run_with_timeout(Computation, Timeout, CancelToken);
run_synchronously(_Computation, _Timeout, _CancelToken) ->
    erlang:error(#{exn_type => argument_exception, message => <<"The timeout must be non-negative or -1.">>}).

%% decision: finite timeouts use a monitored worker so blocking BEAM operations cannot block the deadline.
%% invariant: timeout requests cooperative cancellation rather than killing work and skipping finalizers.
%% tradeoff: timed work runs in another process and cannot share process-dictionary-backed mutable values.
run_with_timeout(Computation, Timeout, CancelToken) ->
    {Token, Registration} = linked_token(CancelToken),
    {Pid, Monitor} = spawn_monitor(fun() ->
        Result = try run_inline(Computation, CancelToken, Token) of
            Value -> {ok, Value}
        catch Class:Reason:Stacktrace -> {error, Class, Reason, Stacktrace}
        end,
        exit({fable_async_result, Result})
    end),
    try
        receive
            {'DOWN', Monitor, process, Pid, {fable_async_result, {ok, Value}}} -> Value;
            {'DOWN', Monitor, process, Pid, {fable_async_result, {error, Class, Reason, Stacktrace}}} ->
                erlang:raise(Class, Reason, Stacktrace);
            {'DOWN', Monitor, process, Pid, Reason} -> erlang:error(Reason)
        after Timeout ->
            fable_cancellation:cancel(Token),
            erlang:error(#{exn_type => timeout_exception, message => <<"The operation has timed out.">>})
        end
    after
        erlang:demonitor(Monitor, [flush]),
        fable_utils:safe_dispose(Registration)
    end.

run_inline(Computation, CancelToken) ->
    run_inline(Computation, CancelToken, CancelToken).

run_inline(Computation, UserToken, CancelToken) ->
    {Ref, Parked, Result} = run_capture(Computation, UserToken, CancelToken),
    case Result of
        {ok, Value} -> Value;
        {error, Error} -> reraise(Ref, Parked, Error);
        {cancelled, Error} -> erlang:error(cancellation_exception(Error));
        undefined -> erlang:error(async_no_result)
    end.

%% Run in the current process and report how the computation ended, keeping a cancellation
%% apart from an OperationCanceledException raised as an ordinary error.
run_outcome(Computation, Token) ->
    case run_capture(Computation, Token, Token) of
        {_Ref, _Parked, {cancelled, Error}} -> {cancelled, cancellation_exception(Error)};
        {_Ref, _Parked, undefined} -> {error, async_no_result};
        {_Ref, _Parked, Outcome} -> Outcome
    end.

run_capture(Computation, UserToken, CancelToken) ->
    %% Use a unique ref as key to store result in process dict
    Ref = make_ref(),
    %% Take over stacktrace parking for the duration of this run, handing it back afterwards so a
    %% nested run (sequential/1, or one inside a child process) can neither consume nor clobber
    %% the entry of the run it is nested in.
    PrevRun = put(?RUN_KEY, Ref),
    PrevParked = erase(?STACKTRACE_KEY),
    Ctx = #{
        on_success => fun(V) -> put(Ref, {ok, V}) end,
        on_error => fun(E) -> put(Ref, {error, E}) end,
        on_cancel => fun(E) -> put(Ref, {cancelled, E}) end,
        cancel_token => CancelToken,
        %% invariant: Async.CancellationToken returns the supplied token even when a timeout
        %% needs a linked token internally to cancel waits without cancelling the user's source.
        user_cancel_token => UserToken,
        %% invariant: runtime-owned callbacks are handled by the process that created their
        %% process-dictionary-backed continuations.
        wait_for_async => true
    },
    try
        Computation(Ctx)
    catch
        _:Err:Stacktrace ->
            record_stacktrace(Err, Stacktrace),
            put(Ref, {error, Err})
    end,
    Result = erase(Ref),
    Parked = erase(?STACKTRACE_KEY),
    put(?RUN_KEY, PrevRun),
    case PrevParked of
        undefined -> ok;
        _ -> put(?STACKTRACE_KEY, PrevParked)
    end,
    {Ref, Parked, Result}.

%% invariant: RunSynchronously rethrows the cancellation exception supplied by the
%% continuation; legacy native callbacks that pass unit still receive a typed exception.
cancellation_exception(Error) ->
    Exception = wrap_error(Error),
    case fable_utils:is_exception_type(Exception, operation_canceled_exception) of
        true -> Exception;
        false -> fable_cancellation:exception()
    end.

%% StartWithContinuations
start_with_continuations(Comp, OnSuccess, OnError, OnCancel) ->
    start_with_continuations(Comp, OnSuccess, OnError, OnCancel, undefined).
start_with_continuations(Comp, OnSuccess, OnError, OnCancel, Token) ->
    Ctx = #{
        on_success => OnSuccess,
        on_error => fun(Err) -> OnError(wrap_error(Err)) end,
        on_cancel => OnCancel,
        cancel_token => Token,
        wait_for_async => false
    },
    try
        Comp(Ctx)
    catch
        %% No stacktrace parking here: the caller supplies OnError and receives the error term
        %% directly, so there is no re-raise for a parked stacktrace to be restored onto.
        _:Err -> OnError(wrap_error(Err))
    end.

%% Sleep: pause current process, with cancellation support
sleep(Milliseconds) ->
    fun(Ctx) ->
        Token = maps:get(cancel_token, Ctx),
        case wait(Milliseconds, Token) of
            ok -> (maps:get(on_success, Ctx))(ok);
            cancelled -> (maps:get(on_cancel, Ctx))(fable_cancellation:exception())
        end
    end.

%% Block the current process until the timeout expires or the token is cancelled.
wait(Timeout, Token) ->
    case fable_cancellation:is_cancellation_requested(Token) of
        true ->
            cancelled;
        false ->
            Self = self(),
            WaitRef = make_ref(),
            Registration = fable_cancellation:register(Token, fun(_) -> Self ! {WaitRef, cancelled} end),
            Result =
                receive
                    {WaitRef, cancelled} -> cancelled
                after Timeout -> ok
                end,
            %% invariant: Dispose waits for a running callback, so no wake-up can arrive after this drain.
            fable_utils:safe_dispose(Registration),
            receive
                {WaitRef, cancelled} -> ok
            after 0 -> ok
            end,
            Result
    end.

%% AwaitEvent: subscribe once; complete async when event fires.
await_event(Event) -> await_event(Event, undefined).
await_event(Event, CancelAction) ->
    fun(Ctx) ->
        OnSuccess = maps:get(on_success, Ctx),
        OnCancel = maps:get(on_cancel, Ctx),
        Token = maps:get(cancel_token, Ctx),
        Owner = self(),
        AwaitRef = make_ref(),
        RegistrationRef = make_ref(),
        put(AwaitRef, pending),
        put(RegistrationRef, undefined),

        Handler = fun F(_Sender, Value) ->
            case self() =:= Owner of
                true ->
                    finish_await_event(
                        {success, Value}, Event, F, Token, CancelAction,
                        OnSuccess, OnCancel, AwaitRef, RegistrationRef
                    );
                false ->
                    Owner ! {fable_async_await_event, AwaitRef, {success, Value}}
            end
        end,

        %% Subscribe before registering cancellation so an already-cancelled token can remove the
        %% handler synchronously instead of leaving a handler that can never complete successfully.
        (maps:get(add_handler, Event))(Handler),
        Registration = case Token of
            undefined -> undefined;
            _ ->
                fable_cancellation:register(Token, fun(_) ->
                    case self() =:= Owner of
                        true ->
                            finish_await_event(
                                cancelled, Event, Handler, Token, CancelAction,
                                OnSuccess, OnCancel, AwaitRef, RegistrationRef
                            );
                        false ->
                            Owner ! {fable_async_await_event, AwaitRef, cancelled}
                    end
                end)
        end,
        case get(AwaitRef) of
            pending -> put(RegistrationRef, Registration);
            _ -> fable_utils:safe_dispose(Registration)
        end,

        case maps:get(wait_for_async, Ctx, false) andalso get(AwaitRef) =:= pending of
            true ->
                receive
                    {fable_async_await_event, AwaitRef, Result} ->
                        finish_await_event(
                            Result, Event, Handler, Token, CancelAction,
                            OnSuccess, OnCancel, AwaitRef, RegistrationRef
                        )
                end;
            false -> ok
        end
    end.

finish_await_event(
    Result, Event, Handler, Token, CancelAction,
    OnSuccess, OnCancel, AwaitRef, RegistrationRef
) ->
    case get(AwaitRef) of
        pending ->
            put(AwaitRef, completed),
            (maps:get(remove_handler, Event))(Handler),
            fable_utils:safe_dispose(get(RegistrationRef)),
            erase(AwaitRef),
            erase(RegistrationRef),
            case Result of
                {success, Value} ->
                    %% Cancellation that has already won the broker race must also win an event
                    %% delivery racing with its owner-process message.
                    case fable_cancellation:is_cancellation_requested(Token) of
                        true -> invoke_await_event_cancel(CancelAction, OnCancel);
                        false -> OnSuccess(Value)
                    end;
                cancelled ->
                    invoke_await_event_cancel(CancelAction, OnCancel)
            end;
        _ -> ok
    end.

invoke_await_event_cancel(CancelAction, OnCancel) ->
    case CancelAction of
        undefined -> ok;
        _ -> CancelAction(ok)
    end,
    OnCancel(fable_cancellation:exception()).

%% Parallel: run each computation in its own process with a linked token, at most MaxDegree at
%% a time. The first failure or cancellation cancels the others and is reported once every
%% started worker has finished; results keep the input order.
parallel(Computations) -> parallel(Computations, undefined).
parallel(_Computations, MaxDegree) when is_integer(MaxDegree), MaxDegree < 1 ->
    erlang:error(#{
        exn_type => argument_exception,
        message => fable_utils:argument_exception_message(
            <<"maxDegreeOfParallelism must be positive, was "/utf8, (integer_to_binary(MaxDegree))/binary>>,
            <<"maxDegreeOfParallelism">>),
        param_name => <<"maxDegreeOfParallelism">>
    });
parallel(Computations, MaxDegree) ->
    fun(Ctx) ->
        List = fable_utils:to_list(Computations),
        Count = length(List),
        Limit =
            case MaxDegree of
                undefined -> Count;
                _ -> MaxDegree
            end,
        {Token, Registration} = linked_token(maps:get(cancel_token, Ctx)),
        {Waiting, Running} = start_parallel(lists:enumerate(List), Limit, Token, #{}),
        Outcome = collect_parallel(Waiting, Running, Token, #{}, undefined),
        fable_utils:safe_dispose(Registration),
        case Outcome of
            {ok, Results} ->
                Ordered = [maps:get(Index, Results) || Index <- lists:seq(1, Count)],
                (maps:get(on_success, Ctx))(fable_utils:new_ref(Ordered));
            {error, Err} ->
                (maps:get(on_error, Ctx))(Err);
            {cancelled, Err} ->
                (maps:get(on_cancel, Ctx))(Err)
        end
    end.

start_parallel([{Index, Computation} | Waiting], Slots, Token, Running) when Slots > 0 ->
    Monitor = spawn_worker(Computation, Token),
    start_parallel(Waiting, Slots - 1, Token, Running#{Monitor => Index});
start_parallel(Waiting, _Slots, _Token, Running) ->
    {Waiting, Running}.

collect_parallel(_Waiting, Running, _Token, Results, Failure) when map_size(Running) =:= 0 ->
    case Failure of
        undefined -> {ok, Results};
        _ -> Failure
    end;
collect_parallel(Waiting, Running, Token, Results, Failure) ->
    receive
        {'DOWN', Monitor, process, _, Reason} when is_map_key(Monitor, Running) ->
            {Index, Rest} = maps:take(Monitor, Running),
            case {worker_outcome(Reason), Failure} of
                {{ok, Value}, undefined} ->
                    {NextWaiting, NextRunning} = start_parallel(Waiting, 1, Token, Rest),
                    collect_parallel(NextWaiting, NextRunning, Token, Results#{Index => Value}, undefined);
                {{ok, _}, _} ->
                    collect_parallel(Waiting, Rest, Token, Results, Failure);
                {Outcome, undefined} ->
                    fable_cancellation:cancel(Token),
                    collect_parallel(Waiting, Rest, Token, Results, Outcome);
                {_, _} ->
                    collect_parallel(Waiting, Rest, Token, Results, Failure)
            end
    end.

%% Sequential: run computations one by one, collect results
sequential(Computations) ->
    fun(Ctx) ->
        Results = lists:map(fun(Comp) -> run_synchronously(Comp) end, Computations),
        (maps:get(on_success, Ctx))(Results)
    end.

%% Catch: wrap result in Choice (ok/error tuple)
%% Uses atom tags matching Beam union representation: choice1_of2 = Choice1Of2, choice2_of2 = Choice2Of2
catch_async(Computation) ->
    fun(Ctx) ->
        Ctx2 = Ctx#{
            on_success => fun(V) -> (maps:get(on_success, Ctx))({choice1_of2, V}) end,
            on_error => fun(E) -> (maps:get(on_success, Ctx))({choice2_of2, wrap_error(E)}) end,
            on_cancel => maps:get(on_cancel, Ctx),
            cancel_token => maps:get(cancel_token, Ctx)
        },
        try
            Computation(Ctx2)
        catch
            _:Err -> (maps:get(on_success, Ctx))({choice2_of2, wrap_error(Err)})
        end
    end.

%% TryCancelled: observe cancellation without changing its terminal outcome.
try_cancelled(Computation, Compensation) ->
    fun(Ctx) ->
        OnCancel = maps:get(on_cancel, Ctx),
        Ctx2 = Ctx#{
            on_cancel => fun(Error) ->
                %% decision: preserve the original cancellation even when compensation throws, matching .NET.
                try Compensation(Error) catch _:_ -> ok end,
                OnCancel(Error)
            end
        },
        %% invariant: install the handler without adding a cancellation checkpoint, including for nested handlers.
        Computation(Ctx2)
    end.

%% Ignore: discard result
ignore(Computation) ->
    fable_async_builder:bind(Computation, fun(_) -> fable_async_builder:return(ok) end).

%% FromContinuations: lower-level primitive
from_continuations(F) ->
    fun(Ctx) ->
        (F({maps:get(on_success, Ctx), maps:get(on_error, Ctx), maps:get(on_cancel, Ctx)}))
    end.

%% StartAsTask and StartImmediateAsTask run the computation to completion in the caller's process,
%% so it shares the caller's process dictionary. The task holds the outcome.
start_as_task(Computation) -> start_as_task(Computation, undefined, undefined).
start_as_task(Computation, _TaskCreationOptions) -> start_as_task(Computation, undefined, undefined).
start_as_task(Computation, _TaskCreationOptions, Token) ->
    completed_task(run_outcome(Computation, Token)).

start_immediate_as_task(Computation) -> start_immediate_as_task(Computation, undefined).
start_immediate_as_task(Computation, Token) ->
    completed_task(run_outcome(Computation, Token)).

completed_task(Outcome) ->
    fun(Ctx) -> complete_task(Outcome, Ctx) end.

%% Awaiting a cancelled task raises TaskCanceledException as an error, like .NET.
complete_task({ok, Value}, Ctx) -> (maps:get(on_success, Ctx))(Value);
complete_task({error, Err}, Ctx) -> (maps:get(on_error, Ctx))(wrap_error(Err));
complete_task({cancelled, _}, Ctx) -> (maps:get(on_error, Ctx))(task_canceled_exception()).

task_canceled_exception() ->
    #{exn_type => operation_canceled_exception, message => <<"A task was canceled."/utf8>>}.

%% An Async bound in a task { } runs like a task: its cancellation becomes a TaskCanceledException.
async_as_task(Computation) ->
    fun(Ctx) ->
        OnError = maps:get(on_error, Ctx),
        Computation(Ctx#{on_cancel => fun(_) -> OnError(task_canceled_exception()) end})
    end.

%% Task.Delay: the delay starts when the task is created, so awaiting it waits only for the rest.
%% A cancellation after the delay has elapsed does not cancel the task.
task_delay(Milliseconds) -> task_delay(Milliseconds, undefined).
task_delay(Milliseconds, Token) when is_integer(Milliseconds), Milliseconds >= -1 ->
    delay_task(Milliseconds, Token);
task_delay(_Milliseconds, _Token) ->
    erlang:error(#{
        exn_type => argument_out_of_range_exception,
        message => fable_utils:argument_exception_message(
            <<"The value needs to be either -1 (signifying an infinite timeout), 0 or a positive integer."/utf8>>,
            <<"millisecondsDelay">>),
        param_name => <<"millisecondsDelay">>
    }).

%% Task.Delay(TimeSpan): the TimeSpan is in ticks and is truncated to whole milliseconds.
task_delay_timespan(Ticks) -> task_delay_timespan(Ticks, undefined).
task_delay_timespan(Ticks, Token) ->
    case Ticks div 10000 of
        Milliseconds when Milliseconds >= -1, Milliseconds =< ?MAX_TIMER_MS ->
            delay_task(Milliseconds, Token);
        _ ->
            erlang:error(#{
                exn_type => argument_out_of_range_exception,
                message => fable_utils:argument_exception_message(
                    <<"The value needs to translate in milliseconds to -1 (signifying an infinite timeout), 0, "
                      "or a positive integer less than or equal to the maximum allowed timer duration."/utf8>>,
                    <<"delay">>),
                param_name => <<"delay">>
            })
    end.

delay_task(-1, Token) ->
    delay_task_until(infinity, Token);
delay_task(Milliseconds, Token) ->
    delay_task_until(erlang:monotonic_time(millisecond) + Milliseconds, Token).

delay_task_until(Deadline, undefined) ->
    fun(Ctx) ->
        case remaining(Deadline) of
            0 -> ok;
            Remaining -> wait(Remaining, undefined)
        end,
        (maps:get(on_success, Ctx))(ok)
    end;
delay_task_until(Deadline, Token) ->
    State = atomics:new(1, []),
    Watcher =
        case {fable_cancellation:is_cancellation_requested(Token), remaining(Deadline)} of
            {true, _} ->
                atomics:put(State, 1, ?DELAY_CANCELLED),
                undefined;
            {false, 0} ->
                atomics:put(State, 1, ?DELAY_ELAPSED),
                undefined;
            {false, _} ->
                spawn(fun() -> atomics:put(State, 1, watch_delay(Deadline, Token)) end)
        end,
    fun(Ctx) ->
        case atomics:get(State, 1) of
            ?DELAY_PENDING ->
                Monitor = erlang:monitor(process, Watcher),
                receive
                    {'DOWN', Monitor, process, Watcher, _} -> ok
                end;
            _ ->
                ok
        end,
        case atomics:get(State, 1) of
            ?DELAY_CANCELLED -> (maps:get(on_error, Ctx))(task_canceled_exception());
            _ -> (maps:get(on_success, Ctx))(ok)
        end
    end.

watch_delay(Deadline, Token) ->
    case remaining(Deadline) of
        0 ->
            ?DELAY_ELAPSED;
        Remaining ->
            case wait(Remaining, Token) of
                ok -> ?DELAY_ELAPSED;
                cancelled -> ?DELAY_CANCELLED
            end
    end.

remaining(infinity) -> infinity;
remaining(Deadline) -> max(0, Deadline - erlang:monotonic_time(millisecond)).

%% OnCancel: the interruption runs in the cancelling process, or in the async's process when
%% use! disposes the registration during cancellation; the atomic claim makes it run at most once.
on_cancel(Interruption) ->
    fun(Ctx) ->
        Token = maps:get(cancel_token, Ctx),
        Claim = atomics:new(1, []),
        Interrupt = fun() ->
            case atomics:compare_exchange(Claim, 1, 0, 1) of
                ok -> try Interruption(ok) catch _:_ -> ok end;
                _ -> ok
            end
        end,
        Registration = fable_cancellation:register(Token, fun(_) -> Interrupt() end),
        Dispose = fun(_) ->
            fable_utils:safe_dispose(Registration),
            case fable_cancellation:is_cancellation_requested(Token) of
                true -> Interrupt();
                false -> atomics:put(Claim, 1, 1)
            end
        end,
        (maps:get(on_success, Ctx))(#{dispose => Dispose})
    end.

%% Choice: run every computation in its own process with a linked token; the first Some, error,
%% or cancellation wins and cancels the others, which are not awaited.
choice(Computations) ->
    fun(Ctx) ->
        List = fable_utils:to_list(Computations),
        {Token, Registration} = linked_token(maps:get(cancel_token, Ctx)),
        Workers = maps:from_keys([spawn_worker(Computation, Token) || Computation <- List], true),
        Outcome = collect_choice(Workers),
        fable_cancellation:cancel(Token),
        fable_utils:safe_dispose(Registration),
        case Outcome of
            {ok, Value} -> (maps:get(on_success, Ctx))(Value);
            {error, Err} -> (maps:get(on_error, Ctx))(Err);
            {cancelled, Err} -> (maps:get(on_cancel, Ctx))(Err)
        end
    end.

collect_choice(Workers) when map_size(Workers) =:= 0 ->
    {ok, undefined};
collect_choice(Workers) ->
    receive
        {'DOWN', Monitor, process, _, Reason} when is_map_key(Monitor, Workers) ->
            Rest = maps:remove(Monitor, Workers),
            case worker_outcome(Reason) of
                {ok, undefined} ->
                    collect_choice(Rest);
                Outcome ->
                    [erlang:demonitor(Pending, [flush]) || Pending <- maps:keys(Rest)],
                    Outcome
            end
    end.

%% A worker hands its outcome back through its exit reason, so a killed worker is still reported.
spawn_worker(Computation, Token) ->
    {_Pid, Monitor} = spawn_monitor(fun() -> exit({fable_async_outcome, run_outcome(Computation, Token)}) end),
    Monitor.

worker_outcome({fable_async_outcome, Outcome}) -> Outcome;
worker_outcome(Reason) -> {error, Reason}.

%% AwaitTask: identity. On the Beam a Task and an Async share one representation
%% (the `task` CE is compiled onto the async builder), so there is nothing to
%% convert — the task *is* the async computation.
await_task(Task) -> Task.

%% CancellationToken: expose the supplied token independently of timeout wake-ups.
cancellation_token() ->
    fun(Ctx) ->
        Token = maps:get(user_cancel_token, Ctx, maps:get(cancel_token, Ctx)),
        (maps:get(on_success, Ctx))(Token)
    end.

%% Create cancellation token (delegates to fable_cancellation)
create_cancellation_token() -> fable_cancellation:create().
create_cancellation_token(Arg) -> fable_cancellation:create(Arg).

%% Wrap raw error values as exception maps so .Message accessor works.
%% Errors from failwith are raw binaries; errors from raise(exn ...) are already maps.
%% decision: recognize the legacy runtime atom by identity, never by a formatted message or token state.
wrap_error(operation_cancelled) -> fable_cancellation:exception();
wrap_error(Err) when is_binary(Err) -> #{message => Err};
wrap_error(Err) when is_map(Err) -> Err;
wrap_error(Err) when is_reference(Err) -> Err;
wrap_error(Err) -> #{message => erlang:iolist_to_binary(io_lib:format("~p", [Err]))}.
