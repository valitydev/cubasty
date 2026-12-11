-module(cs_ct_invoice_event).

%% Invoice machine events, encoded as hellgate writes them and cdc_notifier publishes them
%% to Kafka: a thrift SinkEvent whose MachineEvent carries, in format 1, msgpack {bin, _}
%% holding a thrift payproc EventPayload with the invoice changes.

-include_lib("damsel/include/dmsl_payproc_thrift.hrl").
-include_lib("mg_proto/include/mg_proto_event_sink_thrift.hrl").

-export([invoice_event/2]).
-export([invoice_event/3]).
-export([sink_event/1]).
-export([payment_status_changed/2]).
-export([payment_status_changed/3]).
-export([invoice_status_changed/1]).
-export([encode/2]).

-type invoice_id() :: dmsl_domain_thrift:'InvoiceID'().
-type payment_id() :: dmsl_domain_thrift:'InvoicePaymentID'().
-type timestamp() :: dmsl_base_thrift:'Timestamp'().
-type change() :: dmsl_payproc_thrift:'InvoiceChange'().

%% Fields of the MachineEvent; any not given takes the value of a regular invoice event
-type event() :: #{
    source_ns => binary(),
    source_id => binary(),
    event_id => integer(),
    created_at => timestamp(),
    format_version => integer(),
    data => mg_proto_msgpack_thrift:'Value'()
}.

-export_type([event/0]).

%% An event of the invoice machine with the changes, written now
-spec invoice_event(invoice_id(), [change()]) -> binary().
invoice_event(InvoiceID, Changes) ->
    invoice_event(InvoiceID, Changes, #{}).

-spec invoice_event(invoice_id(), [change()], event()) -> binary().
invoice_event(InvoiceID, Changes, Event) ->
    Payload = encode({struct, union, {dmsl_payproc_thrift, 'EventPayload'}}, {invoice_changes, Changes}),
    sink_event(maps:merge(#{source_id => InvoiceID, data => {bin, Payload}}, Event)).

-spec sink_event(event()) -> binary().
sink_event(Event) ->
    #{
        source_ns := NS,
        source_id := ID,
        event_id := EventID,
        created_at := CreatedAt,
        format_version := FormatVersion,
        data := Data
    } = maps:merge(
        #{
            source_ns => <<"invoice">>,
            source_id => <<"invoice">>,
            event_id => 1,
            created_at => now_rfc3339(),
            format_version => 1,
            data => {bin, <<>>}
        },
        Event
    ),
    MachineEvent = #mg_evsink_MachineEvent{
        source_ns = NS,
        source_id = ID,
        event_id = EventID,
        created_at = CreatedAt,
        format_version = FormatVersion,
        data = Data
    },
    encode({struct, union, {mg_proto_event_sink_thrift, 'SinkEvent'}}, {event, MachineEvent}).

-spec payment_status_changed(payment_id(), dmsl_domain_thrift:'InvoicePaymentStatus'()) -> change().
payment_status_changed(PaymentID, Status) ->
    payment_status_changed(PaymentID, Status, undefined).

%% As hellgate writes it, with the time the change occurred
-spec payment_status_changed(payment_id(), dmsl_domain_thrift:'InvoicePaymentStatus'(), timestamp() | undefined) ->
    change().
payment_status_changed(PaymentID, Status, OccurredAt) ->
    {invoice_payment_change, #payproc_InvoicePaymentChange{
        id = PaymentID,
        payload = {invoice_payment_status_changed, #payproc_InvoicePaymentStatusChanged{status = Status}},
        occurred_at = OccurredAt
    }}.

-spec invoice_status_changed(dmsl_domain_thrift:'InvoiceStatus'()) -> change().
invoice_status_changed(Status) ->
    {invoice_status_changed, #payproc_InvoiceStatusChanged{status = Status}}.

-spec encode(Type :: term(), Data :: term()) -> binary().
encode(Type, Data) ->
    {ok, Codec} = thrift_strict_binary_codec:write(thrift_strict_binary_codec:new(), Type, Data),
    thrift_strict_binary_codec:close(Codec).

now_rfc3339() ->
    genlib_rfc3339:format(erlang:system_time(microsecond), microsecond).
