%% Telemetry sink storage. Single `persistent_term` slot, lock-free read
%% on the hot path, last-wins replacement on `install`. Default = absent
%% slot -> `emit/1` is a constant-time no-op.
%%
%% The slot has no owner process, so the sink stays installed whatever
%% happens to its installer. The price is a global GC pass whenever an
%% installed sink is replaced or removed: install once at boot.
-module(telemetry_ffi).
-export([install/1, reset/0, emit/1]).

-define(KEY, distribute_telemetry_sink).

install(Sink) when is_function(Sink, 1) ->
    persistent_term:put(?KEY, Sink),
    nil.

reset() ->
    persistent_term:erase(?KEY),
    nil.

%% Hot path: slot lookup -> sink invocation. The sink is run inline
%% in the caller's process so a slow sink directly slows the emit
%% point. Library callers that want async fan-out should make the
%% sink itself send to a background process.
%%
%% Sink panics are caught and logged via `logger:warning/2` rather
%% than propagated. Rationale: `emit` is called from inside actor
%% mailbox handlers, the call selector, and the `call_isolated`
%% proxy. A buggy sink that raises would otherwise kill those
%% library-internal processes, taking down operationally critical
%% paths (registered actors, in-flight RPCs) for what is by
%% definition an observability bug. Catching keeps the library
%% resilient; logging keeps the bug visible to operators. We log
%% the event tag (not the full event payload) to avoid leaking
%% potentially sensitive `attempted_input` strings into shared logs.
emit(Event) ->
    case persistent_term:get(?KEY, undefined) of
        undefined ->
            nil;
        Sink ->
            safe_invoke(Sink, Event),
            nil
    end.

safe_invoke(Sink, Event) ->
    try
        Sink(Event)
    catch
        Class:Reason:Stack ->
            EventTag = event_tag(Event),
            logger:warning(
                "distribute: telemetry sink raised on event ~p: ~p:~p~n~p",
                [EventTag, Class, Reason, Stack]
            ),
            nil
    end.

%% Project an event onto its tag (the leading atom in the tuple form
%% Gleam constructors compile to). For unit constructors the value
%% is itself an atom, so we return it as-is.
event_tag(Event) when is_tuple(Event), tuple_size(Event) >= 1 ->
    element(1, Event);
event_tag(Event) when is_atom(Event) ->
    Event;
event_tag(_) ->
    unknown_event_shape.
