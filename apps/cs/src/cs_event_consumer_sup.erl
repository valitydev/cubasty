-module(cs_event_consumer_sup).

%% Consumes the events of machines from Kafka. Kafka may be away, at start or any time
%% later: the consumer then goes down and is started again after a pause, for as long as it
%% takes, while the service goes on serving without it. Restarted right away it would most
%% likely fail again, and a supervisor of OTP would soon give up and take the service down.

-behaviour(brod_supervisor3).

-export([start_link/1]).
-export([init/1]).

-export_type([config/0]).

-type config() :: #{
    endpoints := [brod:endpoint()],
    %% brod client options: ssl, sasl and the like
    client_config => brod:client_config(),
    group_id => brod:group_id(),
    topics => [brod:topic()],
    %% where a group without committed offsets starts
    begin_offset => earliest | latest,
    %% seconds before the consumer is started again
    restart_delay => non_neg_integer()
}.

-define(RESTART_DELAY, 10).

-spec start_link(config()) -> {ok, pid()} | ignore | {error, term()}.
start_link(Config) ->
    brod_supervisor3:start_link({local, ?MODULE}, ?MODULE, Config).

-spec init(config()) -> {ok, {{one_for_one, 0, 1}, [brod_supervisor3:child_spec()]}}.
init(Config) ->
    Consumer = {
        consumer,
        {cs_event_consumer_group_sup, start_link, [Config]},
        {permanent, maps:get(restart_delay, Config, ?RESTART_DELAY)},
        infinity,
        supervisor,
        [cs_event_consumer_group_sup]
    },
    %% No restart is immediate: each waits for the delay
    {ok, {{one_for_one, 0, 1}, [Consumer]}}.
