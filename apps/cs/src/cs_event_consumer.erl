-module(cs_event_consumer).

%% Settles operations from the events of their machines. A message is committed once its
%% outcomes are applied: a database failure is retried in place, holding the partition,
%% so no outcome is lost and the events of a machine stay in order. A message that cannot
%% be decoded will never be, and is skipped.

-behaviour(brod_group_subscriber_v2).

-include_lib("kafka_protocol/include/kpro_public.hrl").

-export([init/2]).
-export([handle_message/2]).
-export([handle_event/1]).

-export_type([state/0]).

-type state() :: #{
    topic := brod:topic(),
    partition := brod:partition()
}.

-define(FIRST_RETRY_DELAY, 100).
-define(MAX_RETRY_DELAY, 30000).

%% The behaviour leaves the state to its implementation: a type variable eqWAlizer
%% matches only with dynamic()
-spec init(brod_group_subscriber_v2:init_info(), _) -> {ok, dynamic()}.
init(#{topic := Topic, partition := Partition}, _Config) ->
    {ok, #{topic => Topic, partition => Partition}}.

-spec handle_message(brod:message(), state()) -> {ok, commit, dynamic()}.
handle_message(#kafka_message{offset = Offset, value = Value}, #{topic := Topic, partition := Partition} = State) ->
    case handle_event(Value) of
        {ok, _Results} ->
            ok;
        {error, Reason} ->
            ok = logger:warning(
                "event skipped, cannot decode: ~p",
                [Reason],
                #{topic => Topic, partition => Partition, offset => Offset}
            )
    end,
    {ok, commit, State}.

%% Applies the outcomes the event tells, each in order, retrying until it is applied
-spec handle_event(binary()) -> {ok, [finished | ignored]} | {error, term()}.
handle_event(Value) ->
    case cs_invoice_event:decode(Value) of
        {ok, Outcomes} -> {ok, [finish(Outcome, ?FIRST_RETRY_DELAY) || Outcome <- Outcomes]};
        {error, _} = Error -> Error
    end.

finish(#{operation := Operation, status := Status, at := At} = Outcome, Delay) ->
    try cs_terminal_affinity_database:finish_operation(Operation, Status, At) of
        {ok, Result} ->
            Result;
        {error, Reason} ->
            retry(Outcome, Delay, {error, Reason})
    catch
        Class:Reason ->
            retry(Outcome, Delay, {Class, Reason})
    end.

retry(#{operation := Operation, status := Status} = Outcome, Delay, Failure) ->
    ok = logger:error("cannot finish ~p as ~s, retrying in ~b ms: ~p", [Operation, Status, Delay, Failure]),
    ok = timer:sleep(Delay),
    finish(Outcome, min(Delay * 2, ?MAX_RETRY_DELAY)).
