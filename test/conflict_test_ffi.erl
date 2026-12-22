%% Test helpers for `conflict_test`. Drive `conflict_ffi:safe_invoke/5`
%% with a tightened timeout so timeout/crash behaviour can be exercised
%% without waiting for the production deadline.
-module(conflict_test_ffi).
-export([invoke_wrapped_resolver/4,
         invoke_wrapped_resolver_kill_both/4,
         node_name_for_self/0,
         bogus_term_as_pid/0]).

%% Tightened timeout for the timeout/panic tests: 200 ms is well
%% above scheduler noise but short enough that a sleeping resolver
%% trips it quickly.
-define(TEST_TIMEOUT_MS, 200).

%% Returns the surviving Pid (or `none`) so the test can compare
%% against expected fallback behaviour.
invoke_wrapped_resolver(Name, Pid1, Pid2, Resolver) ->
    conflict_ffi:safe_invoke(Resolver, Name, Pid1, Pid2, ?TEST_TIMEOUT_MS).

%% Variant for the KillBoth path: returns `true` when the wrapped
%% resolver returned `none` (the value :global expects to delete
%% both conflicting registrations).
invoke_wrapped_resolver_kill_both(Name, Pid1, Pid2, Resolver) ->
    Result = conflict_ffi:safe_invoke(Resolver, Name, Pid1, Pid2, ?TEST_TIMEOUT_MS),
    Result =:= none.

%% Local node name as a binary, matched against the same value
%% `distribute/conflict:pid_node_name/1` returns. Used by the
%% `node_priority` test that lists the local node explicitly.
node_name_for_self() ->
    atom_to_binary(node(), utf8).

%% A non-Pid term coerced through the Pid type for the negative
%% test on `register_with_resolver_ffi`. Erlang accepts the dialyzer
%% complaint at compile time; the call site verifies the FFI
%% returns `{error, invalid_process}` instead of crashing.
bogus_term_as_pid() ->
    not_a_pid.
