-module(cs_invoice_event).

%% Final statuses of payments, read from the events of invoice machines as cdc_notifier
%% publishes them to Kafka: a thrift SinkEvent whose MachineEvent carries, in format 1,
%% msgpack {bin, _} holding a thrift payproc EventPayload.

-include_lib("mg_proto/include/mg_proto_event_sink_thrift.hrl").
-include_lib("damsel/include/dmsl_payproc_thrift.hrl").

-export([decode/1]).

-export_type([outcome/0]).

-type outcome() :: #{
    operation := cs_terminal_affinity_database:operation(),
    status := succeeded | failed,
    %% when the machine wrote the event, RFC 3339
    at := binary()
}.

-define(NS, <<"invoice">>).
-define(FORMAT_VERSION, 1).

-define(T_STRUCT, 12).
-define(T_LIST, 15).

%% Outcomes the event tells, none when it is of another machine or tells none
-spec decode(binary()) -> {ok, [outcome()]} | {error, term()}.
decode(Value) ->
    case read(Value, {struct, union, {mg_proto_event_sink_thrift, 'SinkEvent'}}) of
        {ok, {event, #mg_evsink_MachineEvent{source_ns = ?NS} = Event}, _} ->
            decode_event(Event);
        {ok, {event, #mg_evsink_MachineEvent{}}, _} ->
            {ok, []};
        {error, Reason} ->
            {error, {sink_event, Reason}}
    end.

decode_event(#mg_evsink_MachineEvent{
    source_id = InvoiceID,
    created_at = At,
    format_version = ?FORMAT_VERSION,
    data = {bin, Payload}
}) ->
    case split_invoice_changes(Payload) of
        {ok, Changes} ->
            {ok, lists:filtermap(fun(Change) -> outcome(InvoiceID, At, Change) end, Changes)};
        {error, _} = Error ->
            Error
    end;
decode_event(#mg_evsink_MachineEvent{format_version = Version, data = {bin, _}}) ->
    {error, {format_version, Version}};
decode_event(#mg_evsink_MachineEvent{}) ->
    {error, not_binary_data}.

%% The changes, each still encoded. Decoded one by one, a change of a kind this damsel
%% does not know yet loses only itself, not the status change written along with it.
split_invoice_changes(Payload) ->
    {struct, union, Fields} = dmsl_payproc_thrift:struct_info('EventPayload'),
    {FieldID, _, _, invoice_changes, _} = lists:keyfind(invoice_changes, 4, Fields),
    case Payload of
        <<?T_LIST:8/signed, FieldID:16/signed, ?T_STRUCT:8/signed, Size:32/signed, Rest/binary>> ->
            try
                {ok, split_structs(Rest, Size, [])}
            catch
                _:Reason -> {error, {event_payload, Reason}}
            end;
        _ ->
            {error, {event_payload, not_invoice_changes}}
    end.

split_structs(_Buffer, 0, Acc) ->
    lists:reverse(Acc);
split_structs(Buffer, Left, Acc) ->
    Rest = thrift_strict_binary_codec:close(
        thrift_strict_binary_codec:skip(thrift_strict_binary_codec:new(Buffer), struct)
    ),
    Struct = binary:part(Buffer, 0, byte_size(Buffer) - byte_size(Rest)),
    split_structs(Rest, Left - 1, [Struct | Acc]).

outcome(InvoiceID, At, Encoded) ->
    case read(Encoded, {struct, union, {dmsl_payproc_thrift, 'InvoiceChange'}}) of
        {ok, Change, <<>>} ->
            change_outcome(InvoiceID, At, Change);
        {ok, _Change, _Trailing} ->
            ok = logger:warning("invoice ~s: change with trailing bytes skipped", [InvoiceID]),
            false;
        {error, Reason} ->
            ok = logger:warning("invoice ~s: change skipped, cannot decode: ~p", [InvoiceID, Reason]),
            false
    end.

change_outcome(
    InvoiceID,
    At,
    {invoice_payment_change, #payproc_InvoicePaymentChange{
        id = PaymentID,
        payload = {invoice_payment_status_changed, #payproc_InvoicePaymentStatusChanged{status = Status}}
    }}
) ->
    case final_status(Status) of
        undefined ->
            false;
        Final ->
            Operation = {payment, #{invoice_id => InvoiceID, payment_id => PaymentID}},
            {true, #{operation => Operation, status => Final, at => At}}
    end;
change_outcome(_InvoiceID, _At, _Change) ->
    false.

read(Binary, Type) ->
    case thrift_strict_binary_codec:read(thrift_strict_binary_codec:new(Binary), Type) of
        {ok, Data, Rest} -> {ok, Data, thrift_strict_binary_codec:close(Rest)};
        {error, _} = Error -> Error
    end.

%% A payment is finished once captured, failed or cancelled; refunds and chargebacks
%% come after capture and do not change how its attempts went
final_status({captured, _}) -> succeeded;
final_status({failed, _}) -> failed;
final_status({cancelled, _}) -> failed;
final_status(_) -> undefined.
