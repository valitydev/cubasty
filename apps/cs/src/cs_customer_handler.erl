-module(cs_customer_handler).

-include_lib("damsel/include/dmsl_customer_thrift.hrl").
-include_lib("damsel/include/dmsl_base_thrift.hrl").

-export([handle_function/4]).

-spec handle_function(atom(), tuple(), woody:context(), map()) ->
    {ok, term()} | no_return().
handle_function(Function, Args, WoodyContext0, Options) ->
    DefaultDeadline = woody_deadline:from_timeout(default_handling_timeout(Options)),
    WoodyContext = ensure_woody_deadline_set(WoodyContext0, DefaultDeadline),
    do_handle_function(Function, Args, WoodyContext, Options).

%% CustomerManagement API

do_handle_function('Create', {Params}, _Context, _Options) ->
    #customer_CustomerParams{
        party_ref = PartyRef,
        contact_info = ContactInfo,
        metadata = Metadata,
        external_id = ExternalID,
        email = Email
    } = Params,
    case cs_customer:create(PartyRef, ContactInfo, Metadata, ExternalID, Email) of
        {ok, CustomerID} ->
            {ok, Customer} = cs_customer:get(CustomerID, PartyRef),
            {ok, cs_mapper:customer_to_thrift(Customer)};
        {error, external_id_conflict} ->
            woody_error:raise(business, #customer_CustomerAlreadyExists{
                id = get_existing_customer_id(ExternalID, PartyRef)
            });
        {error, email_conflict} ->
            woody_error:raise(business, #customer_CustomerEmailConflict{
                id = get_existing_customer_id_by_email(PartyRef, Email)
            });
        {error, invalid_email} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid email">>]});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('Get', {CustomerID, PartyRef}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        {ok, State} ?= cs_customer:get_state(CustomerID, PartyRef),
        {ok, cs_mapper:customer_state_to_thrift(State)}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetByExternalID', {ExternalID, PartyRef}, _Context, _Options) ->
    case cs_customer:get_by_external_id(ExternalID, PartyRef) of
        {ok, State} ->
            {ok, cs_mapper:customer_state_to_thrift(State)};
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('FindOrCreateByExternalID', {PartyRef, ExternalID}, _Context, _Options) ->
    case cs_customer:find_or_create_by_external_id(PartyRef, ExternalID) of
        {ok, Customer} ->
            {ok, cs_mapper:customer_to_thrift(Customer)};
        {error, invalid_external_id} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid external_id">>]});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('AddExternalID', {CustomerID, PartyRef, ExternalID}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_customer:add_external_id(CustomerID, PartyRef, ExternalID),
        {ok, ok}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, invalid_external_id} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid external_id">>]});
        {error, {external_id_conflict, HolderID, HeldExternalID}} when
            is_binary(HolderID), is_binary(HeldExternalID)
        ->
            woody_error:raise(business, #customer_CustomerExternalIDConflict{
                id = HolderID,
                external_id = HeldExternalID
            });
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetByParentPayment', {InvoiceId, PaymentId, PartyRef}, _Context, _Options) ->
    case cs_customer:get_by_payment(InvoiceId, PaymentId, PartyRef) of
        {ok, State} ->
            {ok, cs_mapper:customer_state_to_thrift(State)};
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, invalid_recurrent_parent} ->
            woody_error:raise(business, #customer_InvalidRecurrentParent{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetByWithdrawal', {WithdrawalID, PartyRef}, _Context, _Options) ->
    case cs_customer:get_by_withdrawal(WithdrawalID, PartyRef) of
        {ok, State} ->
            {ok, cs_mapper:customer_state_to_thrift(State)};
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('Delete', {CustomerID}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_customer:delete(CustomerID),
        {ok, ok}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('AddBankCard', {CustomerID, Params}, _Context, _Options) ->
    #customer_BankCardParams{
        bank_card_token = BankCardToken,
        card_mask = CardMask
    } = Params,
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_customer:exists(CustomerID),
        {ok, BankCardId} ?= cs_bank_card:find_or_create(BankCardToken, CardMask),
        %% Not found when deleted in between
        ok ?= cs_customer:add_bank_card(CustomerID, BankCardId),
        {ok, BankCard} = cs_bank_card:get_with_tokens(BankCardId),
        {ok, cs_mapper:bank_card_with_tokens_to_thrift(BankCard)}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('RemoveBankCard', {CustomerID, BankCardId}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_customer:exists(CustomerID),
        case cs_customer:remove_bank_card(CustomerID, BankCardId) of
            ok ->
                {ok, ok};
            {error, not_found} ->
                woody_error:raise(business, #customer_BankCardNotFound{});
            {error, RemoveError} ->
                woody_error:raise(system, {internal, RemoveError})
        end
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('AddPayment', {CustomerID, InvoiceId, PaymentId, PartyRef}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_customer:add_payment(CustomerID, PartyRef, InvoiceId, PaymentId),
        {ok, ok}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetPayments', {CustomerID, PartyRef, Limit, ContinuationToken}, _Context, _Options) ->
    Offset = cs_pagination:decode(ContinuationToken),
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        {ok, Payments, NextToken} ?= cs_customer:get_payments(CustomerID, PartyRef, Limit, Offset),
        PaymentsThrift = [cs_mapper:payment_to_thrift(P) || P <- Payments],
        {ok, #customer_CustomerPaymentsResponse{
            payments = PaymentsThrift,
            continuation_token = NextToken
        }}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('AddWithdrawal', {CustomerID, WithdrawalID, PartyRef}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_customer:add_withdrawal(CustomerID, PartyRef, WithdrawalID),
        {ok, ok}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, withdrawal_of_other_customer} ->
            woody_error:raise(business, #base_InvalidRequest{
                errors = [<<"withdrawal belongs to another customer">>]
            });
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetWithdrawals', {CustomerID, PartyRef, Limit, ContinuationToken}, _Context, _Options) ->
    Offset = cs_pagination:decode(ContinuationToken),
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        {ok, Withdrawals, NextToken} ?= cs_customer:get_withdrawals(CustomerID, PartyRef, Limit, Offset),
        WithdrawalsThrift = [cs_mapper:withdrawal_to_thrift(W) || W <- Withdrawals],
        {ok, #customer_CustomerWithdrawalsResponse{
            withdrawals = WithdrawalsThrift,
            continuation_token = NextToken
        }}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetBankCards', {CustomerID, Limit, ContinuationToken}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_customer:exists(CustomerID),
        Offset = cs_pagination:decode(ContinuationToken),
        {ok, BankCardIds, NextToken} ?= cs_customer:get_bank_cards(CustomerID, Limit, Offset),
        BankCardsInfo = lists:filtermap(fun get_bank_card_info/1, BankCardIds),
        {ok, #customer_CustomerBankCardsResponse{
            bank_cards = BankCardsInfo,
            continuation_token = NextToken
        }}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('FindOrCreateByEmail', {PartyRef, Email}, _Context, _Options) ->
    case cs_customer:find_or_create_by_email(PartyRef, Email) of
        {ok, Customer} ->
            {ok, cs_mapper:customer_to_thrift(Customer)};
        {error, invalid_email} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid email">>]});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetByEmail', {PartyRef, Email}, _Context, _Options) ->
    case cs_customer:get_by_email(PartyRef, Email) of
        {ok, State} ->
            {ok, cs_mapper:customer_state_to_thrift(State)};
        {error, Reason} when Reason =:= not_found; Reason =:= invalid_email ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('GetTerminalAffinities', {CustomerID}, _Context, _Options) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        {ok, Affinities} ?= cs_terminal_affinity:list(CustomerID),
        {ok, [cs_mapper:terminal_affinity_to_thrift(A) || A <- Affinities]}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('BindTerminalAffinity', {Params}, _Context, _Options) ->
    #customer_TerminalAffinityParams{
        customer_id = CustomerID,
        provider_ref = ProviderRef,
        terminal_ref = TerminalRef,
        ttl = Ttl,
        payment = Payment,
        party_ref = PartyRef
    } = Params,
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        {ok, Affinity} ?= cs_terminal_affinity:bind(CustomerID, PartyRef, ProviderRef, TerminalRef, Ttl, Payment),
        {ok, cs_mapper:terminal_affinity_to_thrift(Affinity)}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, invalid_request} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid ttl">>]});
        {error, invalid_payment} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid payment">>]});
        %% Permanent: the payment is already recorded for another Customer
        {error, payment_of_other_customer} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"payment belongs to another customer">>]});
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function(
    'RecordAttempt', {#customer_RecordAttemptParams{customer_id = CustomerID} = Params}, _Context, _Options
) ->
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        {ok, Affinity} ?= cs_terminal_affinity:record_attempt(Params),
        {ok, #customer_RecordedAttempt{affinity = cs_mapper:maybe_terminal_affinity_to_thrift(Affinity)}}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, invalid_request} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid ttl">>]});
        {error, invalid_max_failures} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid max_failures">>]});
        {error, invalid_operation} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid operation">>]});
        {error, invalid_attempt} ->
            woody_error:raise(business, #base_InvalidRequest{errors = [<<"invalid attempt">>]});
        %% Permanent: the operation is already recorded for another Customer
        {error, operation_of_other_customer} ->
            woody_error:raise(business, #base_InvalidRequest{
                errors = [<<"operation belongs to another customer">>]
            });
        {error, attempt_conflict} ->
            woody_error:raise(business, #base_InvalidRequest{
                errors = [<<"attempt is already recorded with another terminal">>]
            });
        {error, Reason} ->
            woody_error:raise(system, {internal, Reason})
    end;
do_handle_function('ReleaseTerminalAffinity', {Params}, _Context, _Options) ->
    #customer_ReleaseTerminalAffinityParams{
        customer_id = CustomerID,
        key = Key,
        reason = Reason
    } = Params,
    maybe
        ok ?= cs_customer:validate_id(CustomerID),
        ok ?= cs_terminal_affinity:release(CustomerID, Key, Reason),
        {ok, ok}
    else
        {error, not_found} ->
            woody_error:raise(business, #customer_CustomerNotFound{});
        {error, Error} ->
            woody_error:raise(system, {internal, Error})
    end;
do_handle_function('ReleaseTerminalAffinitiesByTerminal', {Key, Reason}, _Context, _Options) ->
    case cs_terminal_affinity:release_by_terminal(Key, Reason) of
        ok ->
            {ok, ok};
        {error, Error} ->
            woody_error:raise(system, {internal, Error})
    end.

%% Internal functions

-spec default_handling_timeout(map()) -> non_neg_integer().
default_handling_timeout(#{default_handling_timeout := Timeout}) ->
    Timeout.

get_existing_customer_id(ExternalID, PartyRef) ->
    case cs_customer:get_by_external_id(ExternalID, PartyRef) of
        {ok, #{customer := Customer}} -> maps:get(id, Customer);
        {error, not_found} -> undefined
    end.

get_existing_customer_id_by_email(PartyRef, Email) ->
    case cs_customer:get_by_email(PartyRef, Email) of
        {ok, #{customer := Customer}} -> maps:get(id, Customer);
        {error, _} -> undefined
    end.

get_bank_card_info(BankCardId) ->
    case cs_bank_card:get_info(BankCardId) of
        {ok, BankCardInfo} -> {true, cs_mapper:bank_card_info_to_thrift(BankCardInfo)};
        _ -> false
    end.

-spec ensure_woody_deadline_set(woody:context(), woody:deadline()) -> woody:context().
ensure_woody_deadline_set(WoodyContext, DefaultDeadline) ->
    case woody_context:get_deadline(WoodyContext) of
        undefined ->
            woody_context:set_deadline(DefaultDeadline, WoodyContext);
        _ ->
            WoodyContext
    end.
