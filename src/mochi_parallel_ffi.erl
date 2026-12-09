%% Parallel map used by mochi/batch.gleam to run batch requests concurrently.
-module(mochi_parallel_ffi).
-export([parallel_map/2]).

%% Run zero-argument functions in parallel and return, in input order,
%% {ok, Result} or {error, Reason}. Workers are monitored so a crash becomes
%% an error instead of a silent hang, and all of them share one deadline so
%% N stuck requests do not wait N times the timeout.
parallel_map(Fns, TimeoutMs) ->
    Deadline = erlang:monotonic_time(millisecond) + TimeoutMs,
    Workers = [spawn_monitor(fun() -> exit({mochi_result, Fn()}) end)
               || Fn <- Fns],
    [collect(Worker, Deadline) || Worker <- Workers].

collect({Pid, Monitor}, Deadline) ->
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {'DOWN', Monitor, process, Pid, {mochi_result, Result}} ->
            {ok, Result};
        {'DOWN', Monitor, process, Pid, _Reason} ->
            {error, <<"request crashed">>}
    after Remaining ->
        erlang:demonitor(Monitor, [flush]),
        exit(Pid, kill),
        {error, <<"request timed out">>}
    end.
