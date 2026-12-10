-module(cs_event_consumer_group_sup).

%% The Kafka client and the group subscriber that feeds cs_event_consumer. Neither works
%% without the other, so when one fails both go down, and cs_event_consumer_sup starts
%% them again after a pause.

-behaviour(supervisor).

-export([start_link/1]).
-export([init/1]).

-define(CLIENT, cs_event_consumer_client).

-spec start_link(cs_event_consumer_sup:config()) -> {ok, pid()} | ignore | {error, term()}.
start_link(Config) ->
    supervisor:start_link(?MODULE, Config).

-spec init(cs_event_consumer_sup:config()) -> {ok, {supervisor:sup_flags(), [supervisor:child_spec()]}}.
init(#{endpoints := Endpoints} = Config) ->
    SubscriberConfig = #{
        client => ?CLIENT,
        group_id => maps:get(group_id, Config, <<"cubasty">>),
        topics => maps:get(topics, Config, [<<"mg-events-invoice">>]),
        cb_module => cs_event_consumer,
        message_type => message,
        consumer_config => [{begin_offset, maps:get(begin_offset, Config, latest)}],
        group_config => [
            {offset_commit_policy, commit_to_kafka_v2},
            {offset_commit_interval_seconds, 5}
        ]
    },
    %% as brod itself starts its clients: a sasl file option is read here
    ClientConfig = brod_utils:init_sasl_opt(maps:get(client_config, Config, [])),
    Client = #{
        id => client,
        start => {brod_client, start_link, [Endpoints, ?CLIENT, ClientConfig]}
    },
    Subscriber = #{
        id => subscriber,
        start => {brod_group_subscriber_v2, start_link, [SubscriberConfig]}
    },
    SupFlags = #{strategy => one_for_all, intensity => 0, period => 1},
    {ok, {SupFlags, [Client, Subscriber]}}.
