-module(cs_integration_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").
-include_lib("damsel/include/dmsl_base_thrift.hrl").
-include_lib("damsel/include/dmsl_customer_thrift.hrl").
-include_lib("damsel/include/dmsl_domain_thrift.hrl").

%% Age, in seconds, an affinity is backdated to before a one day TTL is applied to it
-define(TEN_DAYS, 10 * 24 * 60 * 60).

-define(CAPTURED, {captured, #domain_InvoicePaymentCaptured{}}).
-define(FAILED, {failed, #domain_InvoicePaymentFailed{failure = {failure, #domain_Failure{code = <<"declined">>}}}}).

-export([
    all/0,
    groups/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).

-export([
    create_customer_test/1,
    malformed_customer_id_test/1,
    get_customer_test/1,
    delete_customer_test/1,
    customer_not_found_test/1,
    add_bank_card_test/1,
    add_bank_card_idempotent_test/1,
    add_bank_card_idempotent_different_customers_test/1,
    remove_bank_card_test/1,
    add_payment_test/1,
    get_payments_test/1,
    get_payments_pagination_test/1,
    get_bank_cards_test/1,
    get_bank_cards_pagination_test/1,
    get_by_parent_payment_test/1,
    add_withdrawal_test/1,
    add_withdrawal_other_customer_test/1,
    add_withdrawal_not_found_test/1,
    get_withdrawals_test/1,
    get_withdrawals_pagination_test/1,
    get_by_withdrawal_test/1,
    payments_and_withdrawals_by_party_test/1,
    get_by_external_id_test/1,
    get_by_external_id_not_found_test/1,
    create_customer_external_id_conflict_test/1,
    find_or_create_by_external_id_test/1,
    find_or_create_by_external_id_concurrent_test/1,
    find_or_create_by_external_id_other_party_test/1,
    find_or_create_by_external_id_invalid_test/1,
    add_external_id_test/1,
    add_external_id_conflict_test/1,
    add_external_id_not_found_test/1,
    delete_customer_frees_external_ids_test/1,
    get_customer_other_party_test/1,
    add_external_id_existing_member_test/1,
    add_external_id_shares_bank_cards_test/1,
    find_or_create_by_email_test/1,
    find_or_create_by_email_concurrent_test/1,
    find_or_create_by_email_normalization_test/1,
    find_or_create_by_email_invalid_test/1,
    create_customer_email_conflict_test/1,
    create_customer_email_other_party_test/1,
    get_by_email_test/1,
    get_by_email_not_found_test/1,
    create_bank_card_test/1,
    find_bank_card_test/1,
    add_recurrent_token_test/1,
    invalidate_recurrent_token_test/1
]).

-export([
    terminal_affinities_empty_test/1,
    terminal_affinities_customer_not_found_test/1,
    bind_terminal_affinity_test/1,
    bind_terminal_affinity_idempotent_test/1,
    bind_terminal_affinity_same_payment_test/1,
    bind_terminal_affinity_expired_same_payment_test/1,
    bind_terminal_affinity_expired_new_payment_test/1,
    bind_terminal_affinity_records_payment_test/1,
    bind_terminal_affinity_stale_payment_test/1,
    bind_terminal_affinity_released_payment_test/1,
    bind_terminal_affinity_after_add_payment_test/1,
    bind_terminal_affinity_foreign_payment_test/1,
    bind_terminal_affinity_other_party_test/1,
    bind_terminal_affinity_ttl_since_bound_test/1,
    bind_terminal_affinity_ttl_since_last_use_test/1,
    bind_terminal_affinity_ttl_since_last_use_expires_test/1,
    bind_terminal_affinity_ttl_deadline_test/1,
    bind_terminal_affinity_invalid_ttl_test/1,
    release_terminal_affinity_test/1,
    release_terminal_affinities_by_terminal_test/1,
    delete_customer_releases_affinities_test/1
]).

-export([
    record_attempt_test/1,
    record_attempt_idempotent_test/1,
    record_attempt_without_affinity_test/1,
    record_attempt_keeps_last_used_at_test/1,
    record_attempt_expired_test/1,
    record_attempt_withdrawal_test/1,
    record_attempt_foreign_operation_test/1,
    record_attempt_invalid_test/1,
    add_payment_status_test/1,
    finish_operation_succeeded_test/1,
    finish_operation_max_failures_test/1,
    finish_operation_once_test/1,
    finish_operation_withdrawal_test/1
]).

-export([
    invoice_event_captured_test/1,
    invoice_event_statuses_test/1,
    invoice_event_several_changes_test/1,
    invoice_event_redelivery_test/1,
    invoice_event_unknown_change_test/1,
    invoice_event_undecodable_test/1,
    invoice_event_time_test/1,
    event_consumer_retry_test/1,
    event_consumer_configured_test/1,
    event_consumer_unreachable_test/1,
    event_consumer_kafka_test/1,
    event_consumer_recovery_test/1
]).

all() ->
    [
        {group, customer_management},
        {group, terminal_affinity},
        {group, operation_attempt},
        {group, invoice_events},
        {group, event_consumer},
        {group, bank_card_storage}
    ].

groups() ->
    [
        {customer_management, [parallel], [
            create_customer_test,
            get_customer_test,
            add_bank_card_test,
            add_bank_card_idempotent_test,
            add_bank_card_idempotent_different_customers_test,
            add_payment_test,
            get_payments_test,
            get_payments_pagination_test,
            get_bank_cards_test,
            get_bank_cards_pagination_test,
            get_by_parent_payment_test,
            add_withdrawal_test,
            add_withdrawal_other_customer_test,
            add_withdrawal_not_found_test,
            malformed_customer_id_test,
            get_withdrawals_test,
            get_withdrawals_pagination_test,
            get_by_withdrawal_test,
            payments_and_withdrawals_by_party_test,
            get_by_external_id_test,
            get_by_external_id_not_found_test,
            create_customer_external_id_conflict_test,
            find_or_create_by_external_id_test,
            find_or_create_by_external_id_concurrent_test,
            find_or_create_by_external_id_other_party_test,
            find_or_create_by_external_id_invalid_test,
            add_external_id_test,
            add_external_id_conflict_test,
            add_external_id_not_found_test,
            delete_customer_frees_external_ids_test,
            get_customer_other_party_test,
            add_external_id_existing_member_test,
            add_external_id_shares_bank_cards_test,
            find_or_create_by_email_test,
            find_or_create_by_email_concurrent_test,
            find_or_create_by_email_normalization_test,
            find_or_create_by_email_invalid_test,
            create_customer_email_conflict_test,
            create_customer_email_other_party_test,
            get_by_email_test,
            get_by_email_not_found_test,
            remove_bank_card_test,
            delete_customer_test,
            customer_not_found_test
        ]},
        {terminal_affinity, [parallel], [
            terminal_affinities_empty_test,
            terminal_affinities_customer_not_found_test,
            bind_terminal_affinity_test,
            bind_terminal_affinity_idempotent_test,
            bind_terminal_affinity_same_payment_test,
            bind_terminal_affinity_expired_same_payment_test,
            bind_terminal_affinity_expired_new_payment_test,
            bind_terminal_affinity_records_payment_test,
            bind_terminal_affinity_stale_payment_test,
            bind_terminal_affinity_released_payment_test,
            bind_terminal_affinity_after_add_payment_test,
            bind_terminal_affinity_foreign_payment_test,
            bind_terminal_affinity_other_party_test,
            bind_terminal_affinity_ttl_since_bound_test,
            bind_terminal_affinity_ttl_since_last_use_test,
            bind_terminal_affinity_ttl_since_last_use_expires_test,
            bind_terminal_affinity_ttl_deadline_test,
            bind_terminal_affinity_invalid_ttl_test,
            release_terminal_affinity_test,
            release_terminal_affinities_by_terminal_test,
            delete_customer_releases_affinities_test
        ]},
        {operation_attempt, [parallel], [
            record_attempt_test,
            record_attempt_idempotent_test,
            record_attempt_without_affinity_test,
            record_attempt_keeps_last_used_at_test,
            record_attempt_expired_test,
            record_attempt_withdrawal_test,
            record_attempt_foreign_operation_test,
            record_attempt_invalid_test,
            add_payment_status_test,
            finish_operation_succeeded_test,
            finish_operation_max_failures_test,
            finish_operation_once_test,
            finish_operation_withdrawal_test
        ]},
        {invoice_events, [parallel], [
            invoice_event_captured_test,
            invoice_event_statuses_test,
            invoice_event_several_changes_test,
            invoice_event_redelivery_test,
            invoice_event_unknown_change_test,
            invoice_event_undecodable_test,
            invoice_event_time_test
        ]},
        %% mocks modules and starts consumers: one at a time
        {event_consumer, [], [
            event_consumer_retry_test,
            event_consumer_configured_test,
            event_consumer_unreachable_test,
            event_consumer_kafka_test,
            event_consumer_recovery_test
        ]},
        {bank_card_storage, [parallel], [
            create_bank_card_test,
            find_bank_card_test,
            add_recurrent_token_test,
            invalidate_recurrent_token_test
        ]}
    ].

init_per_suite(Config) ->
    {Apps, _} = cs_ct_helper:start_apps([scoper, epg_connector, woody, cs]),
    Client = cs_ct_helper:create_client(),
    [{apps, Apps}, {client, Client} | Config].

end_per_suite(Config) ->
    cs_ct_helper:cleanup_db(),
    Apps = ?config(apps, Config),
    lists:foreach(fun application:stop/1, lists:reverse(Apps)),
    ok.

init_per_testcase(_TestCase, Config) ->
    Config.

end_per_testcase(_TestCase, _Config) ->
    ok.

%% Customer Management Tests

create_customer_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-1">>},
    Metadata = {obj, #{<<"key">> => {str, <<"value">>}, <<"nested">> => {obj, #{<<"inner">> => {i, 42}}}}},
    ContactInfo = #domain_ContactInfo{phone_number = <<"+1234567890">>, email = <<"test@example.com">>},
    ExternalID = <<"ext-customer-1">>,
    Params = #customer_CustomerParams{
        party_ref = PartyRef,
        contact_info = ContactInfo,
        metadata = Metadata,
        external_id = ExternalID
    },
    {ok, Customer} = cs_client:create_customer(Params, Client),
    ?assert(is_binary(Customer#customer_Customer.id)),
    ?assertEqual(PartyRef, Customer#customer_Customer.party_ref),
    %% Validate metadata was saved correctly
    ?assertEqual(Metadata, Customer#customer_Customer.metadata),
    %% Validate contact_info was saved correctly
    ?assertEqual(ContactInfo, Customer#customer_Customer.contact_info),
    %% Validate external_id was saved correctly
    ?assertEqual(ExternalID, Customer#customer_Customer.external_id),
    %% Fetch and verify persisted data
    {ok, State} = cs_client:get_customer(Customer#customer_Customer.id, PartyRef, Client),
    StoredCustomer = State#customer_CustomerState.customer,
    ?assertEqual(Metadata, StoredCustomer#customer_Customer.metadata),
    ?assertEqual(ContactInfo, StoredCustomer#customer_Customer.contact_info),
    ?assertEqual(ExternalID, StoredCustomer#customer_Customer.external_id),
    ok.

get_customer_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-2">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    {ok, State} = cs_client:get_customer(CustomerID, Customer#customer_Customer.party_ref, Client),
    ?assertEqual(CustomerID, State#customer_CustomerState.customer#customer_Customer.id),
    ok.

delete_customer_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-3">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    {ok, ok} = cs_client:delete_customer(CustomerID, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer(CustomerID, Customer#customer_Customer.party_ref, Client),
    ok.

customer_not_found_test(Config) ->
    Client = ?config(client, Config),
    FakeId = <<"00000000-0000-0000-0000-000000000000">>,
    PartyRef = #domain_PartyConfigRef{id = <<"party-not-found">>},
    {exception, #customer_CustomerNotFound{}} = cs_client:get_customer(FakeId, PartyRef, Client),
    ok.

add_bank_card_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-4">>}
        },
        Client
    ),
    {ok, BankCard} = cs_client:add_bank_card(
        Customer#customer_Customer.id,
        #customer_BankCardParams{
            bank_card_token = <<"token-1">>,
            card_mask = <<"424242******4242">>
        },
        Client
    ),
    ?assert(is_binary(BankCard#customer_BankCard.id)),
    ?assertEqual(<<"token-1">>, BankCard#customer_BankCard.bank_card_token),
    ok.

%% Adding the same bank card token to the same customer twice should succeed (idempotent)
add_bank_card_idempotent_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-idempotent">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    Params = #customer_BankCardParams{bank_card_token = <<"token-idempotent">>},
    {ok, BankCard1} = cs_client:add_bank_card(CustomerID, Params, Client),
    {ok, BankCard2} = cs_client:add_bank_card(CustomerID, Params, Client),
    ?assertEqual(BankCard1#customer_BankCard.id, BankCard2#customer_BankCard.id),
    ok.

%% Same bank card token added to two different customers of the same party should reuse the card
add_bank_card_idempotent_different_customers_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-shared-card">>},
    {ok, Customer1} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    {ok, Customer2} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    Params = #customer_BankCardParams{bank_card_token = <<"token-shared">>},
    {ok, BankCard1} = cs_client:add_bank_card(Customer1#customer_Customer.id, Params, Client),
    {ok, BankCard2} = cs_client:add_bank_card(Customer2#customer_Customer.id, Params, Client),
    ?assertEqual(BankCard1#customer_BankCard.id, BankCard2#customer_BankCard.id),
    ok.

remove_bank_card_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-5">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    {ok, BankCard} = cs_client:add_bank_card(
        CustomerID,
        #customer_BankCardParams{
            bank_card_token = <<"token-2">>
        },
        Client
    ),
    {ok, ok} = cs_client:remove_bank_card(CustomerID, BankCard#customer_BankCard.id, Client),
    {ok, State} = cs_client:get_customer(CustomerID, Customer#customer_Customer.party_ref, Client),
    ?assertEqual([], State#customer_CustomerState.bank_card_refs),
    ok.

add_payment_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-6">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    PartyRef = Customer#customer_Customer.party_ref,
    {ok, ok} = cs_client:add_payment(CustomerID, <<"invoice-1">>, <<"payment-1">>, PartyRef, Client),
    {ok, State} = cs_client:get_customer(CustomerID, PartyRef, Client),
    ?assertEqual(1, length(State#customer_CustomerState.payment_refs)),
    ok.

get_payments_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-7">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    PartyRef = Customer#customer_Customer.party_ref,
    {ok, ok} = cs_client:add_payment(CustomerID, <<"inv-1">>, <<"pay-1">>, PartyRef, Client),
    {ok, ok} = cs_client:add_payment(CustomerID, <<"inv-2">>, <<"pay-2">>, PartyRef, Client),
    {ok, Response} = cs_client:get_payments(CustomerID, PartyRef, 10, undefined, Client),
    ?assertEqual(2, length(Response#customer_CustomerPaymentsResponse.payments)),
    ok.

get_payments_pagination_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-pagination-payments">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    PartyRef = Customer#customer_Customer.party_ref,
    %% Add 5 payments
    lists:foreach(
        fun(N) ->
            InvId = <<"inv-pag-", (integer_to_binary(N))/binary>>,
            PayId = <<"pay-pag-", (integer_to_binary(N))/binary>>,
            {ok, ok} = cs_client:add_payment(CustomerID, InvId, PayId, PartyRef, Client)
        end,
        lists:seq(1, 5)
    ),
    %% Get first page (limit 2)
    {ok, Response1} = cs_client:get_payments(CustomerID, PartyRef, 2, undefined, Client),
    Payments1 = Response1#customer_CustomerPaymentsResponse.payments,
    Token1 = Response1#customer_CustomerPaymentsResponse.continuation_token,
    ?assertEqual(2, length(Payments1)),
    ?assertNotEqual(undefined, Token1),
    %% Get second page
    {ok, Response2} = cs_client:get_payments(CustomerID, PartyRef, 2, Token1, Client),
    Payments2 = Response2#customer_CustomerPaymentsResponse.payments,
    Token2 = Response2#customer_CustomerPaymentsResponse.continuation_token,
    ?assertEqual(2, length(Payments2)),
    ?assertNotEqual(undefined, Token2),
    %% Get third page (only 1 remaining)
    {ok, Response3} = cs_client:get_payments(CustomerID, PartyRef, 2, Token2, Client),
    Payments3 = Response3#customer_CustomerPaymentsResponse.payments,
    Token3 = Response3#customer_CustomerPaymentsResponse.continuation_token,
    ?assertEqual(1, length(Payments3)),
    ?assertEqual(undefined, Token3),
    ok.

get_bank_cards_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-8">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    {ok, _} = cs_client:add_bank_card(CustomerID, #customer_BankCardParams{bank_card_token = <<"token-a">>}, Client),
    {ok, _} = cs_client:add_bank_card(CustomerID, #customer_BankCardParams{bank_card_token = <<"token-b">>}, Client),
    {ok, Response} = cs_client:get_bank_cards(CustomerID, 10, undefined, Client),
    ?assertEqual(2, length(Response#customer_CustomerBankCardsResponse.bank_cards)),
    ok.

get_bank_cards_pagination_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-pagination-cards">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    %% Add 5 bank cards
    lists:foreach(
        fun(N) ->
            Token = <<"token-pag-", (integer_to_binary(N))/binary>>,
            {ok, _} = cs_client:add_bank_card(CustomerID, #customer_BankCardParams{bank_card_token = Token}, Client)
        end,
        lists:seq(1, 5)
    ),
    %% Get first page (limit 2)
    {ok, Response1} = cs_client:get_bank_cards(CustomerID, 2, undefined, Client),
    Cards1 = Response1#customer_CustomerBankCardsResponse.bank_cards,
    Token1 = Response1#customer_CustomerBankCardsResponse.continuation_token,
    ?assertEqual(2, length(Cards1)),
    ?assertNotEqual(undefined, Token1),
    %% Get second page
    {ok, Response2} = cs_client:get_bank_cards(CustomerID, 2, Token1, Client),
    Cards2 = Response2#customer_CustomerBankCardsResponse.bank_cards,
    Token2 = Response2#customer_CustomerBankCardsResponse.continuation_token,
    ?assertEqual(2, length(Cards2)),
    ?assertNotEqual(undefined, Token2),
    %% Get third page (only 1 remaining)
    {ok, Response3} = cs_client:get_bank_cards(CustomerID, 2, Token2, Client),
    Cards3 = Response3#customer_CustomerBankCardsResponse.bank_cards,
    Token3 = Response3#customer_CustomerBankCardsResponse.continuation_token,
    ?assertEqual(1, length(Cards3)),
    ?assertEqual(undefined, Token3),
    ok.

get_by_parent_payment_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = #domain_PartyConfigRef{id = <<"party-9">>}
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    PartyRef = Customer#customer_Customer.party_ref,
    {ok, ok} = cs_client:add_payment(CustomerID, <<"invoice-parent">>, <<"payment-parent">>, PartyRef, Client),
    {ok, State} = cs_client:get_customer_by_parent_payment(
        <<"invoice-parent">>, <<"payment-parent">>, PartyRef, Client
    ),
    ?assertEqual(CustomerID, State#customer_CustomerState.customer#customer_Customer.id),
    %% The customer of the payment is not in the party
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-9-other">>},
    {exception, #customer_CustomerNotFound{}} = cs_client:get_customer_by_parent_payment(
        <<"invoice-parent">>, <<"payment-parent">>, OtherPartyRef, Client
    ),
    {exception, #customer_InvalidRecurrentParent{}} = cs_client:get_customer_by_parent_payment(
        <<"invoice-parent">>, <<"payment-missing">>, PartyRef, Client
    ),
    ok.

add_withdrawal_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-wd-add">>},
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    CustomerID = Customer#customer_Customer.id,
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-add-1">>, PartyRef, Client),
    %% Repeating is a no-op
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-add-1">>, PartyRef, Client),
    {ok, State} = cs_client:get_customer(CustomerID, PartyRef, Client),
    ?assertEqual(
        [#customer_WithdrawalRef{withdrawal_id = <<"wd-add-1">>}],
        State#customer_CustomerState.withdrawal_refs
    ),
    ok.

add_withdrawal_other_customer_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-wd-other">>},
    {ok, Customer1} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    {ok, Customer2} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    CustomerID1 = Customer1#customer_Customer.id,
    CustomerID2 = Customer2#customer_Customer.id,
    {ok, ok} = cs_client:add_withdrawal(CustomerID1, <<"wd-other-1">>, PartyRef, Client),
    {exception, #base_InvalidRequest{}} = cs_client:add_withdrawal(CustomerID2, <<"wd-other-1">>, PartyRef, Client),
    {ok, State2} = cs_client:get_customer(CustomerID2, PartyRef, Client),
    ?assertEqual([], State2#customer_CustomerState.withdrawal_refs),
    ok.

add_withdrawal_not_found_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-wd-not-found">>},
    {exception, #customer_CustomerNotFound{}} = cs_client:add_withdrawal(
        <<"00000000-0000-0000-0000-000000000000">>, <<"wd-not-found">>, PartyRef, Client
    ),
    {exception, #customer_CustomerNotFound{}} = cs_client:get_withdrawals(
        <<"00000000-0000-0000-0000-000000000000">>, PartyRef, 10, undefined, Client
    ),
    %% A customer outside the party is not found in it either
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    CustomerID = Customer#customer_Customer.id,
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-wd-not-found-other">>},
    {exception, #customer_CustomerNotFound{}} =
        cs_client:add_withdrawal(CustomerID, <<"wd-not-found">>, OtherPartyRef, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_withdrawals(CustomerID, OtherPartyRef, 10, undefined, Client),
    ok.

%% A malformed ID names no Customer, rather than failing the call
malformed_customer_id_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-malformed-id">>},
    lists:foreach(
        fun(CustomerID) ->
            {exception, #customer_CustomerNotFound{}} = cs_client:get_customer(CustomerID, PartyRef, Client),
            {exception, #customer_CustomerNotFound{}} =
                cs_client:add_payment(CustomerID, <<"inv-malformed">>, <<"1">>, PartyRef, Client),
            {exception, #customer_CustomerNotFound{}} =
                cs_client:add_withdrawal(CustomerID, <<"wd-malformed">>, PartyRef, Client),
            {exception, #customer_CustomerNotFound{}} =
                cs_client:get_withdrawals(CustomerID, PartyRef, 10, undefined, Client),
            {exception, #customer_CustomerNotFound{}} =
                cs_client:get_bank_cards(CustomerID, 10, undefined, Client),
            {exception, #customer_CustomerNotFound{}} = cs_client:delete_customer(CustomerID, Client),
            {exception, #customer_CustomerNotFound{}} = cs_client:get_terminal_affinities(CustomerID, Client)
        end,
        [<<"cust-123">>, <<>>, <<"00000000-0000-0000-0000-00000000000g">>, <<"00000000000000000000000000000000">>]
    ).

get_withdrawals_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = #domain_PartyConfigRef{id = <<"party-wd-list">>}},
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    PartyRef = Customer#customer_Customer.party_ref,
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-list-1">>, PartyRef, Client),
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-list-2">>, PartyRef, Client),
    {ok, Response} = cs_client:get_withdrawals(CustomerID, PartyRef, 10, undefined, Client),
    Withdrawals = Response#customer_CustomerWithdrawalsResponse.withdrawals,
    ?assertEqual(
        [<<"wd-list-1">>, <<"wd-list-2">>],
        lists:sort([W#customer_CustomerWithdrawal.withdrawal_id || W <- Withdrawals])
    ),
    ?assertEqual(undefined, Response#customer_CustomerWithdrawalsResponse.continuation_token),
    ok.

get_withdrawals_pagination_test(Config) ->
    Client = ?config(client, Config),
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = #domain_PartyConfigRef{id = <<"party-pagination-withdrawals">>}},
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    PartyRef = Customer#customer_Customer.party_ref,
    lists:foreach(
        fun(N) ->
            {ok, ok} = cs_client:add_withdrawal(
                CustomerID, <<"wd-pag-", (integer_to_binary(N))/binary>>, PartyRef, Client
            )
        end,
        lists:seq(1, 5)
    ),
    {ok, Response1} = cs_client:get_withdrawals(CustomerID, PartyRef, 2, undefined, Client),
    Token1 = Response1#customer_CustomerWithdrawalsResponse.continuation_token,
    ?assertEqual(2, length(Response1#customer_CustomerWithdrawalsResponse.withdrawals)),
    ?assertNotEqual(undefined, Token1),
    {ok, Response2} = cs_client:get_withdrawals(CustomerID, PartyRef, 2, Token1, Client),
    Token2 = Response2#customer_CustomerWithdrawalsResponse.continuation_token,
    ?assertEqual(2, length(Response2#customer_CustomerWithdrawalsResponse.withdrawals)),
    ?assertNotEqual(undefined, Token2),
    {ok, Response3} = cs_client:get_withdrawals(CustomerID, PartyRef, 2, Token2, Client),
    ?assertEqual(1, length(Response3#customer_CustomerWithdrawalsResponse.withdrawals)),
    ?assertEqual(undefined, Response3#customer_CustomerWithdrawalsResponse.continuation_token),
    ok.

get_by_withdrawal_test(Config) ->
    Client = ?config(client, Config),
    OwnerPartyRef = #domain_PartyConfigRef{id = <<"party-wd-get-owner">>},
    LinkedPartyRef = #domain_PartyConfigRef{id = <<"party-wd-get-linked">>},
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-wd-get-other">>},
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = OwnerPartyRef}, Client),
    CustomerID = Customer#customer_Customer.id,
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-get-1">>, OwnerPartyRef, Client),
    {ok, State} = cs_client:get_customer_by_withdrawal(<<"wd-get-1">>, OwnerPartyRef, Client),
    ?assertEqual(CustomerID, State#customer_CustomerState.customer#customer_Customer.id),
    ?assertEqual(
        [#customer_WithdrawalRef{withdrawal_id = <<"wd-get-1">>}],
        State#customer_CustomerState.withdrawal_refs
    ),
    %% A withdrawal made in a party the customer was added to is seen from there, with the
    %% external id the customer has there
    {ok, ok} = cs_client:add_external_id(CustomerID, LinkedPartyRef, <<"user-wd-get">>, Client),
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-get-2">>, LinkedPartyRef, Client),
    {ok, LinkedState} = cs_client:get_customer_by_withdrawal(<<"wd-get-2">>, LinkedPartyRef, Client),
    Linked = LinkedState#customer_CustomerState.customer,
    ?assertEqual(CustomerID, Linked#customer_Customer.id),
    ?assertEqual(LinkedPartyRef, Linked#customer_Customer.party_ref),
    ?assertEqual(<<"user-wd-get">>, Linked#customer_Customer.external_id),
    %% A withdrawal is seen only from the party it was made in
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_withdrawal(<<"wd-get-1">>, LinkedPartyRef, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_withdrawal(<<"wd-get-2">>, OwnerPartyRef, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_withdrawal(<<"wd-get-1">>, OtherPartyRef, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_withdrawal(<<"wd-get-missing">>, OwnerPartyRef, Client),
    ok.

%% A customer in two parties has its payments and withdrawals seen only from the party
%% each was made in
payments_and_withdrawals_by_party_test(Config) ->
    Client = ?config(client, Config),
    OwnerPartyRef = #domain_PartyConfigRef{id = <<"party-ops-owner">>},
    LinkedPartyRef = #domain_PartyConfigRef{id = <<"party-ops-linked">>},
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-ops-other">>},
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = OwnerPartyRef}, Client),
    CustomerID = Customer#customer_Customer.id,
    {ok, ok} = cs_client:add_external_id(CustomerID, LinkedPartyRef, <<"user-ops">>, Client),
    {ok, ok} = cs_client:add_payment(CustomerID, <<"inv-ops-owner">>, <<"pay-ops-owner">>, OwnerPartyRef, Client),
    {ok, ok} = cs_client:add_payment(CustomerID, <<"inv-ops-linked">>, <<"pay-ops-linked">>, LinkedPartyRef, Client),
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-ops-owner">>, OwnerPartyRef, Client),
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-ops-linked">>, LinkedPartyRef, Client),
    %% A repeat from another party leaves the party of the payment as it was
    {ok, ok} = cs_client:add_payment(CustomerID, <<"inv-ops-owner">>, <<"pay-ops-owner">>, LinkedPartyRef, Client),
    {ok, ok} = cs_client:add_withdrawal(CustomerID, <<"wd-ops-owner">>, LinkedPartyRef, Client),
    lists:foreach(
        fun({PartyRef, Suffix}) ->
            InvoiceID = <<"inv-ops-", Suffix/binary>>,
            PaymentID = <<"pay-ops-", Suffix/binary>>,
            WithdrawalID = <<"wd-ops-", Suffix/binary>>,
            {ok, State} = cs_client:get_customer(CustomerID, PartyRef, Client),
            ?assertEqual(
                [#customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID}],
                State#customer_CustomerState.payment_refs
            ),
            ?assertEqual(
                [#customer_WithdrawalRef{withdrawal_id = WithdrawalID}],
                State#customer_CustomerState.withdrawal_refs
            ),
            ?assertEqual({ok, [{InvoiceID, PaymentID}]}, payments_of(CustomerID, PartyRef, Client)),
            {ok, #customer_CustomerWithdrawalsResponse{withdrawals = [Withdrawal]}} =
                cs_client:get_withdrawals(CustomerID, PartyRef, 10, undefined, Client),
            ?assertEqual(WithdrawalID, Withdrawal#customer_CustomerWithdrawal.withdrawal_id)
        end,
        [{OwnerPartyRef, <<"owner">>}, {LinkedPartyRef, <<"linked">>}]
    ),
    %% A payment of the customer made in another party is no parent here
    {exception, #customer_InvalidRecurrentParent{}} =
        cs_client:get_customer_by_parent_payment(<<"inv-ops-owner">>, <<"pay-ops-owner">>, LinkedPartyRef, Client),
    {ok, _} = cs_client:get_customer_by_parent_payment(
        <<"inv-ops-linked">>, <<"pay-ops-linked">>, LinkedPartyRef, Client
    ),
    %% Nothing is added or listed from a party the customer is not in
    {exception, #customer_CustomerNotFound{}} =
        cs_client:add_payment(CustomerID, <<"inv-ops-other">>, <<"pay-ops-other">>, OtherPartyRef, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_payments(CustomerID, OtherPartyRef, 10, undefined, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_parent_payment(<<"inv-ops-owner">>, <<"pay-ops-owner">>, OtherPartyRef, Client),
    ok.

get_by_external_id_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-id">>},
    ExternalID = <<"ext-lookup-1">>,
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{
            party_ref = PartyRef,
            external_id = ExternalID
        },
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    {ok, State} = cs_client:get_customer_by_external_id(ExternalID, PartyRef, Client),
    ?assertEqual(CustomerID, State#customer_CustomerState.customer#customer_Customer.id),
    ?assertEqual(ExternalID, State#customer_CustomerState.customer#customer_Customer.external_id),
    ok.

get_by_external_id_not_found_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-id-missing">>},
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_external_id(<<"nonexistent">>, PartyRef, Client),
    ok.

create_customer_external_id_conflict_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-conflict">>},
    ExternalID = <<"ext-conflict-1">>,
    Params = #customer_CustomerParams{
        party_ref = PartyRef,
        external_id = ExternalID
    },
    {ok, Customer} = cs_client:create_customer(Params, Client),
    CustomerID = Customer#customer_Customer.id,
    %% Creating another customer with the same external_id and party should conflict
    {exception, #customer_CustomerAlreadyExists{id = ConflictID}} =
        cs_client:create_customer(Params, Client),
    ?assertEqual(CustomerID, ConflictID),
    ok.

%% Repeated find-or-create by the same external id resolves to a single customer
find_or_create_by_external_id_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-find-or-create">>},
    ExternalID = <<"user-find-or-create">>,
    {ok, Customer1} = cs_client:find_or_create_customer_by_external_id(PartyRef, ExternalID, Client),
    {ok, Customer2} = cs_client:find_or_create_customer_by_external_id(PartyRef, ExternalID, Client),
    ?assertEqual(Customer1#customer_Customer.id, Customer2#customer_Customer.id),
    ?assertEqual(PartyRef, Customer1#customer_Customer.party_ref),
    ?assertEqual(ExternalID, Customer1#customer_Customer.external_id),
    ?assertEqual(Customer2, Customer1),
    {ok, State} = cs_client:get_customer_by_external_id(ExternalID, PartyRef, Client),
    ?assertEqual(Customer1, State#customer_CustomerState.customer),
    ok.

%% Concurrent find-or-create is arbitrated by the unique index, and the losers leave no
%% customer behind
find_or_create_by_external_id_concurrent_test(_Config) ->
    PartyID = <<"party-ext-concurrent">>,
    PartyRef = #domain_PartyConfigRef{id = PartyID},
    ExternalID = <<"user-concurrent">>,
    Self = self(),
    Pids = [
        erlang:spawn_link(fun() ->
            Client = cs_ct_helper:create_client(),
            Self ! {self(), cs_client:find_or_create_customer_by_external_id(PartyRef, ExternalID, Client)}
        end)
     || _ <- lists:seq(1, 5)
    ],
    Ids = [
        receive
            {Pid, {ok, Customer}} -> Customer#customer_Customer.id
        after 30000 -> error({timeout, Pid})
        end
     || Pid <- Pids
    ],
    ?assertEqual(1, length(lists:usort(Ids))),
    ?assertEqual(1, count_customers_by_party(PartyID)),
    ok.

%% External id uniqueness is scoped to the party
find_or_create_by_external_id_other_party_test(Config) ->
    Client = ?config(client, Config),
    ExternalID = <<"user-shared">>,
    PartyRef1 = #domain_PartyConfigRef{id = <<"party-ext-shared-1">>},
    PartyRef2 = #domain_PartyConfigRef{id = <<"party-ext-shared-2">>},
    {ok, Customer1} = cs_client:find_or_create_customer_by_external_id(PartyRef1, ExternalID, Client),
    {ok, Customer2} = cs_client:find_or_create_customer_by_external_id(PartyRef2, ExternalID, Client),
    ?assertNotEqual(Customer1#customer_Customer.id, Customer2#customer_Customer.id),
    ?assertEqual(PartyRef2, Customer2#customer_Customer.party_ref),
    ok.

find_or_create_by_external_id_invalid_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-invalid">>},
    lists:foreach(
        fun(ExternalID) ->
            {exception, #base_InvalidRequest{}} =
                cs_client:find_or_create_customer_by_external_id(PartyRef, ExternalID, Client)
        end,
        [
            <<"">>,
            %% A NUL byte cannot be stored in a text column at all
            <<"nul", 0, "byte">>,
            %% Nor can malformed UTF-8
            <<"bad", 16#ff, "utf8">>,
            binary:copy(<<"x">>, 1025)
        ]
    ),
    ?assertEqual(0, count_customers_by_party(<<"party-ext-invalid">>)),
    ok.

%% An external id in another party links the customer to that party
add_external_id_test(Config) ->
    Client = ?config(client, Config),
    OwnerPartyRef = #domain_PartyConfigRef{id = <<"party-ext-add-owner">>},
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-ext-add-other">>},
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = OwnerPartyRef, external_id = <<"user-owner">>},
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    {ok, ok} = cs_client:add_external_id(CustomerID, OtherPartyRef, <<"user-other">>, Client),
    %% Repeating is a no-op
    {ok, ok} = cs_client:add_external_id(CustomerID, OtherPartyRef, <<"user-other">>, Client),
    %% Seen from each party with the external id it has there
    {ok, OwnerState} = cs_client:get_customer(CustomerID, OwnerPartyRef, Client),
    OwnerStored = OwnerState#customer_CustomerState.customer,
    ?assertEqual(OwnerPartyRef, OwnerStored#customer_Customer.party_ref),
    ?assertEqual(<<"user-owner">>, OwnerStored#customer_Customer.external_id),
    {ok, State} = cs_client:get_customer(CustomerID, OtherPartyRef, Client),
    Stored = State#customer_CustomerState.customer,
    ?assertEqual(OtherPartyRef, Stored#customer_Customer.party_ref),
    ?assertEqual(<<"user-other">>, Stored#customer_Customer.external_id),
    {ok, Found} = cs_client:get_customer_by_external_id(<<"user-other">>, OtherPartyRef, Client),
    ?assertEqual(Stored, Found#customer_CustomerState.customer),
    {ok, FoundOrCreated} = cs_client:find_or_create_customer_by_external_id(OtherPartyRef, <<"user-other">>, Client),
    ?assertEqual(Stored, FoundOrCreated),
    {exception, #customer_CustomerAlreadyExists{id = CustomerID}} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = OtherPartyRef, external_id = <<"user-other">>},
        Client
    ),
    ok.

add_external_id_conflict_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-add-conflict">>},
    {ok, Holder} = cs_client:find_or_create_customer_by_external_id(PartyRef, <<"user-taken">>, Client),
    HolderID = Holder#customer_Customer.id,
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = #domain_PartyConfigRef{id = <<"party-ext-add-conflict-owner">>}},
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    %% The external id is taken by another customer in the party
    {exception, #customer_CustomerExternalIDConflict{id = HolderID, external_id = <<"user-taken">>}} =
        cs_client:add_external_id(CustomerID, PartyRef, <<"user-taken">>, Client),
    %% The customer already has another external id in the party
    {ok, ok} = cs_client:add_external_id(CustomerID, PartyRef, <<"user-mine">>, Client),
    {exception, #customer_CustomerExternalIDConflict{id = CustomerID, external_id = <<"user-mine">>}} =
        cs_client:add_external_id(CustomerID, PartyRef, <<"user-another">>, Client),
    {exception, #base_InvalidRequest{}} = cs_client:add_external_id(CustomerID, PartyRef, <<"">>, Client),
    ok.

add_external_id_not_found_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-add-not-found">>},
    FakeId = <<"00000000-0000-0000-0000-000000000000">>,
    {exception, #customer_CustomerNotFound{}} = cs_client:add_external_id(FakeId, PartyRef, <<"user-1">>, Client),
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    CustomerID = Customer#customer_Customer.id,
    {ok, ok} = cs_client:delete_customer(CustomerID, Client),
    {exception, #customer_CustomerNotFound{}} = cs_client:add_external_id(CustomerID, PartyRef, <<"user-1">>, Client),
    ok.

%% A deleted customer frees its external ids in every party
delete_customer_frees_external_ids_test(Config) ->
    Client = ?config(client, Config),
    OwnerPartyRef = #domain_PartyConfigRef{id = <<"party-ext-delete-owner">>},
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-ext-delete-other">>},
    {ok, Customer} = cs_client:find_or_create_customer_by_external_id(OwnerPartyRef, <<"user-owner">>, Client),
    CustomerID = Customer#customer_Customer.id,
    {ok, ok} = cs_client:add_external_id(CustomerID, OtherPartyRef, <<"user-other">>, Client),
    {ok, ok} = cs_client:delete_customer(CustomerID, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_external_id(<<"user-owner">>, OwnerPartyRef, Client),
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_external_id(<<"user-other">>, OtherPartyRef, Client),
    {ok, Recreated} = cs_client:find_or_create_customer_by_external_id(OtherPartyRef, <<"user-other">>, Client),
    ?assertNotEqual(CustomerID, Recreated#customer_Customer.id),
    ?assertEqual(OtherPartyRef, Recreated#customer_Customer.party_ref),
    ok.

%% A customer is not found in a party it does not belong to
get_customer_other_party_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-get-other">>},
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-get-other-2">>},
    {ok, Customer} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = PartyRef, external_id = <<"user-get-other">>},
        Client
    ),
    CustomerID = Customer#customer_Customer.id,
    {exception, #customer_CustomerNotFound{}} = cs_client:get_customer(CustomerID, OtherPartyRef, Client),
    {ok, ok} = cs_client:add_external_id(CustomerID, OtherPartyRef, <<"user-get-other-2">>, Client),
    {ok, State} = cs_client:get_customer(CustomerID, OtherPartyRef, Client),
    ?assertEqual(<<"user-get-other-2">>, State#customer_CustomerState.customer#customer_Customer.external_id),
    ok.

%% A customer already in the party gets the external id on its existing link
add_external_id_existing_member_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-add-member">>},
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    CustomerID = Customer#customer_Customer.id,
    ?assertEqual(undefined, Customer#customer_Customer.external_id),
    {ok, ok} = cs_client:add_external_id(CustomerID, PartyRef, <<"user-member">>, Client),
    {ok, State} = cs_client:get_customer(CustomerID, PartyRef, Client),
    ?assertEqual(<<"user-member">>, State#customer_CustomerState.customer#customer_Customer.external_id),
    {ok, Found} = cs_client:find_or_create_customer_by_external_id(PartyRef, <<"user-member">>, Client),
    ?assertEqual(CustomerID, Found#customer_Customer.id),
    ?assertEqual(1, count_party_links(CustomerID)),
    ok.

%% Cards of a customer are available to every party it belongs to, whichever came first
add_external_id_shares_bank_cards_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-ext-cards">>},
    OtherPartyRef = #domain_PartyConfigRef{id = <<"party-ext-cards-other">>},
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    CustomerID = Customer#customer_Customer.id,
    Find = fun(Token) ->
        cs_client:find_bank_card(
            #customer_BankCardSearchParams{bank_card_token = Token, party_ref = OtherPartyRef},
            Client
        )
    end,
    {ok, Before} = cs_client:add_bank_card(
        CustomerID, #customer_BankCardParams{bank_card_token = <<"token-ext-cards-before">>}, Client
    ),
    {exception, #customer_BankCardNotFound{}} = Find(<<"token-ext-cards-before">>),
    {ok, ok} = cs_client:add_external_id(CustomerID, OtherPartyRef, <<"user-cards">>, Client),
    {ok, FoundBefore} = Find(<<"token-ext-cards-before">>),
    ?assertEqual(Before#customer_BankCard.id, FoundBefore#customer_BankCard.id),
    {ok, After} = cs_client:add_bank_card(
        CustomerID, #customer_BankCardParams{bank_card_token = <<"token-ext-cards-after">>}, Client
    ),
    ?assertEqual(
        lists:sort([PartyRef, OtherPartyRef]),
        lists:sort(After#customer_BankCard.party_refs)
    ),
    {ok, FoundAfter} = Find(<<"token-ext-cards-after">>),
    ?assertEqual(After#customer_BankCard.id, FoundAfter#customer_BankCard.id),
    ok.

%% Repeated find-or-create by the same email resolves to a single customer
find_or_create_by_email_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-email-find-or-create">>},
    Email = <<"find-or-create@affinity.test">>,
    {ok, Customer1} = cs_client:find_or_create_customer_by_email(PartyRef, Email, Client),
    {ok, Customer2} = cs_client:find_or_create_customer_by_email(PartyRef, Email, Client),
    ?assertEqual(Customer1#customer_Customer.id, Customer2#customer_Customer.id),
    ?assertEqual(Email, Customer1#customer_Customer.email),
    ?assertEqual(PartyRef, Customer1#customer_Customer.party_ref),
    ?assertEqual(1, count_customers_by_email(Email)),
    ok.

%% Concurrent find-or-create is arbitrated by the unique index, not by the caller
find_or_create_by_email_concurrent_test(_Config) ->
    PartyRef = #domain_PartyConfigRef{id = <<"party-email-concurrent">>},
    Email = <<"concurrent@affinity.test">>,
    Self = self(),
    Pids = [
        erlang:spawn_link(fun() ->
            Client = cs_ct_helper:create_client(),
            Self ! {self(), cs_client:find_or_create_customer_by_email(PartyRef, Email, Client)}
        end)
     || _ <- lists:seq(1, 5)
    ],
    Ids = [
        receive
            {Pid, {ok, Customer}} -> Customer#customer_Customer.id
        after 30000 -> error({timeout, Pid})
        end
     || Pid <- Pids
    ],
    ?assertEqual(1, length(lists:usort(Ids))),
    ?assertEqual(1, count_customers_by_email(Email)),
    ok.

%% Email is normalized (trimmed and lowercased) both on write and on lookup
find_or_create_by_email_normalization_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-email-normalization">>},
    Normalized = <<"user@norm.test">>,
    {ok, Customer1} = cs_client:find_or_create_customer_by_email(PartyRef, <<" User@Norm.Test ">>, Client),
    {ok, Customer2} = cs_client:find_or_create_customer_by_email(PartyRef, Normalized, Client),
    ?assertEqual(Customer1#customer_Customer.id, Customer2#customer_Customer.id),
    ?assertEqual(Normalized, Customer1#customer_Customer.email),
    ?assertEqual(1, count_customers_by_email(Normalized)),
    ok.

find_or_create_by_email_invalid_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-email-invalid">>},
    lists:foreach(
        fun(Email) ->
            {exception, #base_InvalidRequest{}} =
                cs_client:find_or_create_customer_by_email(PartyRef, Email, Client)
        end,
        [
            <<"">>,
            <<"   ">>,
            <<"no-at-sign">>,
            %% A NUL byte cannot be stored in a text column at all
            <<"nul@byte.test", 0>>,
            %% Past the envelope limit the value no longer fits into the unique index
            <<(binary:copy(<<"x">>, 400))/binary, "@long.test">>
        ]
    ),
    ok.

create_customer_email_conflict_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-email-conflict">>},
    Email = <<"conflict@affinity.test">>,
    Params = #customer_CustomerParams{party_ref = PartyRef, email = Email},
    {ok, Customer} = cs_client:create_customer(Params, Client),
    {exception, #customer_CustomerEmailConflict{id = ConflictID}} = cs_client:create_customer(Params, Client),
    ?assertEqual(Customer#customer_Customer.id, ConflictID),
    ok.

%% Email uniqueness is scoped to the party
create_customer_email_other_party_test(Config) ->
    Client = ?config(client, Config),
    Email = <<"shared@affinity.test">>,
    {ok, Customer1} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = #domain_PartyConfigRef{id = <<"party-email-shared-1">>}, email = Email},
        Client
    ),
    {ok, Customer2} = cs_client:create_customer(
        #customer_CustomerParams{party_ref = #domain_PartyConfigRef{id = <<"party-email-shared-2">>}, email = Email},
        Client
    ),
    ?assertNotEqual(Customer1#customer_Customer.id, Customer2#customer_Customer.id),
    ?assertEqual(2, count_customers_by_email(Email)),
    ok.

get_by_email_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-email-get">>},
    Email = <<"get@affinity.test">>,
    {ok, Customer} = cs_client:find_or_create_customer_by_email(PartyRef, Email, Client),
    {ok, State} = cs_client:get_customer_by_email(PartyRef, Email, Client),
    StoredCustomer = State#customer_CustomerState.customer,
    ?assertEqual(Customer#customer_Customer.id, StoredCustomer#customer_Customer.id),
    ?assertEqual(Email, StoredCustomer#customer_Customer.email),
    ok.

get_by_email_not_found_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-email-get-missing">>},
    {exception, #customer_CustomerNotFound{}} =
        cs_client:get_customer_by_email(PartyRef, <<"missing@affinity.test">>, Client),
    ok.

%% Terminal Affinity Tests

terminal_affinities_empty_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, _Party} = create_affinity_customer(<<"party-affinity-empty">>, Client),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(CustomerID, Client)),
    ok.

terminal_affinities_customer_not_found_test(Config) ->
    Client = ?config(client, Config),
    FakeId = <<"00000000-0000-0000-0000-000000000000">>,
    {exception, #customer_CustomerNotFound{}} = cs_client:get_terminal_affinities(FakeId, Client),
    ok.

%% Affinities are listed in bind order, earliest first
bind_terminal_affinity_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-bind">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 1, 10, undefined, Client),
    {ok, Second} = bind_affinity(CustomerID, Party, 1, 11, undefined, Client),
    ?assert(First#customer_TerminalAffinity.bind_seq < Second#customer_TerminalAffinity.bind_seq),
    {ok, Affinities} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual([{1, 10}, {1, 11}], [affinity_key(A) || A <- Affinities]),
    ok.

%% Rebinding the same terminal keeps bind_seq and only moves last_used_at forward
bind_terminal_affinity_idempotent_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-idempotent">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 1, 12, undefined, Client),
    ok = timer:sleep(50),
    {ok, Second} = bind_affinity(CustomerID, Party, 1, 12, undefined, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Second#customer_TerminalAffinity.bind_seq),
    %% Two binds are two transactions, so NOW() strictly advances between them
    ?assert(last_used_at(Second) > last_used_at(First)),
    ?assertEqual(First#customer_TerminalAffinity.bound_at, Second#customer_TerminalAffinity.bound_at),
    {ok, Affinities} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(1, length(Affinities)),
    ?assertEqual([], released_affinities(CustomerID)),
    ok.

%% The payment is the idempotency key. Rebinding by the same payment changes nothing at
%% all; rebinding by a new one is a new successful payment and moves last_used_at.
bind_terminal_affinity_same_payment_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-same-payment">>, Client),
    Payment = payment_ref(CustomerID),
    {ok, First} = bind_affinity(CustomerID, Party, 6, 60, undefined, Payment, Client),
    ok = timer:sleep(50),
    {ok, Repeat} = bind_affinity(CustomerID, Party, 6, 60, undefined, Payment, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Repeat#customer_TerminalAffinity.bind_seq),
    ?assertEqual(First#customer_TerminalAffinity.bound_at, Repeat#customer_TerminalAffinity.bound_at),
    %% Not merely "did not go backwards": the retry left the row untouched
    ?assertEqual(last_used_at(First), last_used_at(Repeat)),
    ?assertEqual([], released_affinities(CustomerID)),
    ok = timer:sleep(50),
    %% A different payment on the same terminal: same binding, refreshed
    {ok, Next} = bind_affinity(CustomerID, Party, 6, 60, undefined, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Next#customer_TerminalAffinity.bind_seq),
    ?assert(last_used_at(Next) > last_used_at(First)),
    ?assertEqual([], released_affinities(CustomerID)),
    ok.

%% The case the payment field exists for: a binding that expired between two attempts of
%% the same machine step must not be released and rebound at the tail on the retry —
%% that would move the payer to the end of their own history because of a retry alone
bind_terminal_affinity_expired_same_payment_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-expired-same-payment">>, Client),
    Payment = payment_ref(CustomerID),
    {ok, First} = bind_affinity(CustomerID, Party, 6, 61, {since_bound, 86400}, Payment, Client),
    1 = backdate_affinities(CustomerID, ?TEN_DAYS, ?TEN_DAYS),
    LastUsedAt = affinity_last_used_at(CustomerID),
    {ok, Repeat} = bind_affinity(CustomerID, Party, 6, 61, {since_bound, 86400}, Payment, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Repeat#customer_TerminalAffinity.bind_seq),
    ?assertEqual([], released_affinities(CustomerID)),
    %% The backdated row is still the live one, still backdated
    {ok, [Live]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Live#customer_TerminalAffinity.bind_seq),
    ?assertEqual(LastUsedAt, affinity_last_used_at(CustomerID)),
    ok.

%% Same expired binding, but a genuinely new payment: this is the rebind the TTL is for
bind_terminal_affinity_expired_new_payment_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-expired-new-payment">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 6, 62, undefined, Client),
    1 = backdate_affinities(CustomerID, ?TEN_DAYS, ?TEN_DAYS),
    {ok, Second} = bind_affinity(CustomerID, Party, 6, 62, {since_bound, 86400}, Client),
    ?assert(Second#customer_TerminalAffinity.bind_seq > First#customer_TerminalAffinity.bind_seq),
    ?assertEqual([{First#customer_TerminalAffinity.bind_seq, <<"expired">>}], released_affinities(CustomerID)),
    {ok, [Live]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(Second#customer_TerminalAffinity.bind_seq, Live#customer_TerminalAffinity.bind_seq),
    ok.

%% Binding remembers the payment for the Customer, so hellgate needs no separate
%% AddPayment call for it — none is made here
bind_terminal_affinity_records_payment_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-records-payment">>, Client),
    Payment = payment_ref(CustomerID),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = Payment,
    ?assertEqual({ok, []}, payments_of(CustomerID, Party, Client)),
    {ok, _} = bind_affinity(CustomerID, Party, 6, 63, undefined, Payment, Client),
    ?assertEqual({ok, [{InvoiceID, PaymentID}]}, payments_of(CustomerID, Party, Client)),
    %% A retry of the same bind does not duplicate it
    {ok, _} = bind_affinity(CustomerID, Party, 6, 63, undefined, Payment, Client),
    ?assertEqual({ok, [{InvoiceID, PaymentID}]}, payments_of(CustomerID, Party, Client)),
    ok.

%% The payment ledger remembers every payment, not just the last one: an intervening
%% payment leaves the first one's trace intact, and a repeat of the first is still
%% recognised as a repeat across it
bind_terminal_affinity_stale_payment_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-stale-payment">>, Client),
    First = payment_ref(CustomerID),
    {ok, Bound} = bind_affinity(CustomerID, Party, 6, 64, undefined, First, Client),
    %% An intervening payment on the same binding
    {ok, _} = bind_affinity(CustomerID, Party, 6, 64, undefined, Client),
    1 = backdate_affinities(CustomerID, ?TEN_DAYS, ?TEN_DAYS),
    LastUsedAt = affinity_last_used_at(CustomerID),
    %% A repeat of the first payment on an expired binding: had we not recognised the
    %% repeat, the TTL would have released it and rebound it at the tail of the history
    {ok, Repeat} = bind_affinity(CustomerID, Party, 6, 64, {since_bound, 86400}, First, Client),
    ?assertEqual(Bound#customer_TerminalAffinity.bind_seq, Repeat#customer_TerminalAffinity.bind_seq),
    ?assertEqual([], released_affinities(CustomerID)),
    ?assertEqual(LastUsedAt, affinity_last_used_at(CustomerID)),
    ok.

%% A repeat of its payment does not resurrect a released binding: the payment has done
%% its work, and that is recorded in the ledger rather than in the binding itself, which
%% by then may be gone
bind_terminal_affinity_released_payment_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-released-payment">>, Client),
    Payment = payment_ref(CustomerID),
    {ok, Bound} = bind_affinity(CustomerID, Party, 6, 65, undefined, Payment, Client),
    ReleaseParams = #customer_ReleaseTerminalAffinityParams{
        customer_id = CustomerID,
        key = terminal_key(6, 65),
        reason = <<"manual">>
    },
    {ok, ok} = cs_client:release_terminal_affinity(ReleaseParams, Client),
    {ok, Repeat} = bind_affinity(CustomerID, Party, 6, 65, undefined, Payment, Client),
    %% The same row comes back, but that does not make it live again
    ?assertEqual(Bound#customer_TerminalAffinity.bind_seq, Repeat#customer_TerminalAffinity.bind_seq),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(CustomerID, Client)),
    ?assertEqual([{Bound#customer_TerminalAffinity.bind_seq, <<"manual">>}], released_affinities(CustomerID)),
    ok.

%% A payment written by a separate AddPayment has no binding credited to it: a bind by
%% it is the first one, not a repeat. Payments that entered the ledger before this
%% migration look the same
bind_terminal_affinity_after_add_payment_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-after-add-payment">>, Client),
    Payment = payment_ref(CustomerID),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = Payment,
    {ok, ok} = cs_client:add_payment(CustomerID, InvoiceID, PaymentID, Party, Client),
    {ok, Bound} = bind_affinity(CustomerID, Party, 6, 66, undefined, Payment, Client),
    %% The ledger still holds exactly one payment
    ?assertEqual({ok, [{InvoiceID, PaymentID}]}, payments_of(CustomerID, Party, Client)),
    ok = timer:sleep(50),
    %% And the next call by it is a repeat
    {ok, Repeat} = bind_affinity(CustomerID, Party, 6, 66, undefined, Payment, Client),
    ?assertEqual(Bound#customer_TerminalAffinity.bind_seq, Repeat#customer_TerminalAffinity.bind_seq),
    ?assertEqual(last_used_at(Bound), last_used_at(Repeat)),
    ok.

%% The payment is made in the party, so a customer outside it cannot bind by it
bind_terminal_affinity_other_party_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, _Party} = create_affinity_customer(<<"party-affinity-other-party">>, Client),
    OtherParty = #domain_PartyConfigRef{id = <<"party-affinity-other-party-2">>},
    ?assertMatch(
        {exception, #customer_CustomerNotFound{}},
        bind_affinity(CustomerID, OtherParty, 6, 68, undefined, Client)
    ),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(CustomerID, Client)),
    ok.

%% A payment already recorded for one Customer cannot bind another: a permanent condition,
%% reported as a rejected request rather than as a failure worth retrying
bind_terminal_affinity_foreign_payment_test(Config) ->
    Client = ?config(client, Config),
    {Owner, OwnerParty} = create_affinity_customer(<<"party-affinity-foreign-owner">>, Client),
    {Other, OtherParty} = create_affinity_customer(<<"party-affinity-foreign-other">>, Client),
    Payment = payment_ref(Owner),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = Payment,
    {ok, ok} = cs_client:add_payment(Owner, InvoiceID, PaymentID, OwnerParty, Client),
    ?assertMatch(
        {exception, #base_InvalidRequest{}},
        bind_affinity(Other, OtherParty, 6, 67, undefined, Payment, Client)
    ),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(Other, Client)),
    ok.

%% Hard TTL: an affinity bound long ago expires and is rebound at the tail
bind_terminal_affinity_ttl_since_bound_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-ttl-bound">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 2, 20, undefined, Client),
    1 = backdate_affinities(CustomerID, ?TEN_DAYS, ?TEN_DAYS),
    {ok, Second} = bind_affinity(CustomerID, Party, 2, 20, {since_bound, 86400}, Client),
    ?assert(Second#customer_TerminalAffinity.bind_seq > First#customer_TerminalAffinity.bind_seq),
    ?assertEqual([{First#customer_TerminalAffinity.bind_seq, <<"expired">>}], released_affinities(CustomerID)),
    {ok, [Live]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(Second#customer_TerminalAffinity.bind_seq, Live#customer_TerminalAffinity.bind_seq),
    ok.

%% Sliding TTL looks at last_used_at, hard TTL at bound_at — same row, different verdicts
bind_terminal_affinity_ttl_since_last_use_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-ttl-last-use">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 2, 21, undefined, Client),
    1 = backdate_affinities(CustomerID, ?TEN_DAYS, 0),
    {ok, Second} = bind_affinity(CustomerID, Party, 2, 21, {since_last_use, 86400}, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Second#customer_TerminalAffinity.bind_seq),
    ?assertEqual([], released_affinities(CustomerID)),
    %% bound_at is still stale, so the hard TTL does expire the very same row
    {ok, Third} = bind_affinity(CustomerID, Party, 2, 21, {since_bound, 86400}, Client),
    ?assert(Third#customer_TerminalAffinity.bind_seq > First#customer_TerminalAffinity.bind_seq),
    ?assertEqual([{First#customer_TerminalAffinity.bind_seq, <<"expired">>}], released_affinities(CustomerID)),
    ok.

%% The sliding TTL in its expiring position: idle for longer than the term, rebound at the tail
bind_terminal_affinity_ttl_since_last_use_expires_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-ttl-last-use-exp">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 2, 23, undefined, Client),
    %% bound_at stays fresh, so only the sliding base is stale
    1 = backdate_affinities(CustomerID, 0, ?TEN_DAYS),
    {ok, Second} = bind_affinity(CustomerID, Party, 2, 23, {since_last_use, 86400}, Client),
    ?assert(Second#customer_TerminalAffinity.bind_seq > First#customer_TerminalAffinity.bind_seq),
    ?assertEqual([{First#customer_TerminalAffinity.bind_seq, <<"expired">>}], released_affinities(CustomerID)),
    ok.

%% A deadline is parsed before it reaches the database: neither garbage nor the special
%% values PostgreSQL would accept ('now', 'infinity', ...) may reach the cutoff
bind_terminal_affinity_invalid_ttl_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-invalid-ttl">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 2, 25, undefined, Client),
    lists:foreach(
        fun(Deadline) ->
            {exception, #base_InvalidRequest{}} =
                bind_affinity(CustomerID, Party, 2, 25, {deadline, Deadline}, Client)
        end,
        %% The last one is a timestamp without an offset: its meaning would depend on
        %% the session TimeZone rather than on what the caller sent
        [<<"not-a-timestamp">>, <<"now">>, <<"infinity">>, <<"yesterday">>, <<"2026-01-01T00:00:00">>]
    ),
    {exception, #base_InvalidRequest{}} = bind_affinity(CustomerID, Party, 2, 25, {since_bound, -5}, Client),
    {exception, #base_InvalidRequest{}} = bind_affinity(CustomerID, Party, 2, 25, {since_last_use, -5}, Client),
    %% Nothing was released and nothing was rebound
    ?assertEqual([], released_affinities(CustomerID)),
    {ok, [Live]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Live#customer_TerminalAffinity.bind_seq),
    ok.

%% An absolute deadline expires the affinity once passed, however fresh its bases are;
%% until then it is inert
bind_terminal_affinity_ttl_deadline_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-ttl-deadline">>, Client),
    {ok, First} = bind_affinity(CustomerID, Party, 2, 22, undefined, Client),
    Future = {deadline, <<"2100-01-01T00:00:00Z">>},
    {ok, Second} = bind_affinity(CustomerID, Party, 2, 22, Future, Client),
    ?assertEqual(First#customer_TerminalAffinity.bind_seq, Second#customer_TerminalAffinity.bind_seq),
    ?assertEqual([], released_affinities(CustomerID)),
    %% Nothing is backdated: the row is seconds old and still gets expired
    Past = {deadline, <<"2000-01-01T00:00:00Z">>},
    {ok, Third} = bind_affinity(CustomerID, Party, 2, 22, Past, Client),
    ?assert(Third#customer_TerminalAffinity.bind_seq > First#customer_TerminalAffinity.bind_seq),
    ?assertEqual([{First#customer_TerminalAffinity.bind_seq, <<"expired">>}], released_affinities(CustomerID)),
    ok.

release_terminal_affinity_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-affinity-release">>, Client),
    {ok, _} = bind_affinity(CustomerID, Party, 3, 30, undefined, Client),
    {ok, _} = bind_affinity(CustomerID, Party, 3, 31, undefined, Client),
    Params = #customer_ReleaseTerminalAffinityParams{
        customer_id = CustomerID,
        key = terminal_key(3, 30),
        reason = <<"manual">>
    },
    {ok, ok} = cs_client:release_terminal_affinity(Params, Client),
    {ok, Affinities} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual([{3, 31}], [affinity_key(A) || A <- Affinities]),
    %% Releasing an affinity that is already gone is a no-op, not an error
    {ok, ok} = cs_client:release_terminal_affinity(Params, Client),
    %% A missing customer is still reported as such
    {exception, #customer_CustomerNotFound{}} = cs_client:release_terminal_affinity(
        Params#customer_ReleaseTerminalAffinityParams{customer_id = <<"00000000-0000-0000-0000-000000000000">>},
        Client
    ),
    ok.

%% Bulk release covers every customer bound to the terminal and nothing else
release_terminal_affinities_by_terminal_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID1, Party1} = create_affinity_customer(<<"party-affinity-release-terminal-1">>, Client),
    {CustomerID2, Party2} = create_affinity_customer(<<"party-affinity-release-terminal-2">>, Client),
    lists:foreach(
        fun({CustomerID, Party}) ->
            {ok, _} = bind_affinity(CustomerID, Party, 4, 40, undefined, Client),
            {ok, _} = bind_affinity(CustomerID, Party, 4, 41, undefined, Client)
        end,
        [{CustomerID1, Party1}, {CustomerID2, Party2}]
    ),
    {ok, ok} = cs_client:release_terminal_affinities_by_terminal(
        terminal_key(4, 40), <<"terminal_disabled">>, Client
    ),
    lists:foreach(
        fun(CustomerID) ->
            {ok, Affinities} = cs_client:get_terminal_affinities(CustomerID, Client),
            ?assertEqual([{4, 41}], [affinity_key(A) || A <- Affinities])
        end,
        [CustomerID1, CustomerID2]
    ),
    ok.

%% Soft-deleting a customer releases its affinities and frees the email
delete_customer_releases_affinities_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-affinity-delete">>},
    Email = <<"delete@affinity.test">>,
    {ok, Customer} = cs_client:find_or_create_customer_by_email(PartyRef, Email, Client),
    CustomerID = Customer#customer_Customer.id,
    {ok, Affinity} = bind_affinity(CustomerID, PartyRef, 5, 50, undefined, Client),
    {ok, ok} = cs_client:delete_customer(CustomerID, Client),
    ?assertEqual(
        [{Affinity#customer_TerminalAffinity.bind_seq, <<"customer_deleted">>}],
        released_affinities(CustomerID)
    ),
    {ok, Recreated} = cs_client:find_or_create_customer_by_email(PartyRef, Email, Client),
    RecreatedID = Recreated#customer_Customer.id,
    ?assertNotEqual(CustomerID, RecreatedID),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(RecreatedID, Client)),
    ok.

%% Bank Card Storage Tests

create_bank_card_test(Config) ->
    Client = ?config(client, Config),
    {ok, BankCard} = cs_client:create_bank_card(
        #domain_PartyConfigRef{id = <<"party-bc-1">>},
        #customer_BankCardParams{bank_card_token = <<"token-bc-1">>, card_mask = <<"555555******4444">>},
        Client
    ),
    ?assert(is_binary(BankCard#customer_BankCard.id)),
    ok.

find_bank_card_test(Config) ->
    Client = ?config(client, Config),
    PartyRef = #domain_PartyConfigRef{id = <<"party-bc-2">>},
    {ok, Created} = cs_client:create_bank_card(
        PartyRef,
        #customer_BankCardParams{
            bank_card_token = <<"token-bc-2">>
        },
        Client
    ),
    {ok, Found} = cs_client:find_bank_card(
        #customer_BankCardSearchParams{
            bank_card_token = <<"token-bc-2">>,
            party_ref = PartyRef
        },
        Client
    ),
    ?assertEqual(Created#customer_BankCard.id, Found#customer_BankCard.id),
    ok.

add_recurrent_token_test(Config) ->
    Client = ?config(client, Config),
    {ok, BankCard} = cs_client:create_bank_card(
        #domain_PartyConfigRef{id = <<"party-bc-3">>},
        #customer_BankCardParams{bank_card_token = <<"token-bc-3">>},
        Client
    ),
    BankCardId = BankCard#customer_BankCard.id,
    {ok, Token} = cs_client:add_recurrent_token(
        #customer_RecurrentTokenParams{
            bank_card_id = BankCardId,
            provider_ref = #domain_ProviderRef{id = 1},
            terminal_ref = #domain_TerminalRef{id = 1},
            token = <<"recurrent-token-value">>
        },
        Client
    ),
    ?assert(is_binary(Token#customer_RecurrentToken.id)),
    {ok, Tokens} = cs_client:get_recurrent_tokens(BankCardId, Client),
    ?assertEqual(1, length(Tokens)),
    ok.

invalidate_recurrent_token_test(Config) ->
    Client = ?config(client, Config),
    {ok, BankCard} = cs_client:create_bank_card(
        #domain_PartyConfigRef{id = <<"party-bc-4">>},
        #customer_BankCardParams{bank_card_token = <<"token-bc-4">>},
        Client
    ),
    BankCardId = BankCard#customer_BankCard.id,
    ProviderRef = #domain_ProviderRef{id = 2},
    TerminalRef = #domain_TerminalRef{id = 2},
    {ok, _} = cs_client:add_recurrent_token(
        #customer_RecurrentTokenParams{
            bank_card_id = BankCardId,
            provider_ref = ProviderRef,
            terminal_ref = TerminalRef,
            token = <<"recurrent-token-to-invalidate">>
        },
        Client
    ),
    {ok, ok} = cs_client:invalidate_recurrent_token(
        #customer_InvalidateRecurrentTokenParams{
            bank_card_id = BankCardId,
            key = #customer_ProviderTerminalKey{provider_ref = ProviderRef, terminal_ref = TerminalRef},
            reason = <<"test reason">>
        },
        Client
    ),
    {ok, Tokens} = cs_client:get_recurrent_tokens(BankCardId, Client),
    ?assertEqual(0, length(Tokens)),
    ok.

%% Operation Attempt Tests

%% Every attempt with an affinity setting binds, whatever its outcome turns out to be:
%% the bindings are in the order of first attempts. The operation is added to the Customer
%% in the same call.
record_attempt_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-attempt">>, Client),
    Payment = payment_ref(CustomerID),
    Affinity = #domain_RoutingAffinity{max_failures = 3},
    {ok, #customer_RecordedAttempt{affinity = First}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 31}, Affinity, Client),
    {ok, #customer_RecordedAttempt{affinity = Second}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 2, {3, 30}, Affinity, Client),
    ?assert(First#customer_TerminalAffinity.bind_seq < Second#customer_TerminalAffinity.bind_seq),
    ?assertEqual(0, First#customer_TerminalAffinity.consecutive_failures),
    %% Not used successfully yet
    ?assertEqual(First#customer_TerminalAffinity.bound_at, First#customer_TerminalAffinity.last_used_at),
    {ok, Affinities} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual([{3, 31}, {3, 30}], [affinity_key(A) || A <- Affinities]),
    ?assertEqual([{3, 31, 3}, {3, 30, 3}], affinity_max_failures(CustomerID)),
    ?assertEqual(
        {ok, [{Payment#customer_PaymentRef.invoice_id, Payment#customer_PaymentRef.payment_id}]},
        payments_of(CustomerID, Party, Client)
    ),
    ?assertEqual([1, 2], attempts_of(Payment)),
    ok.

%% (operation, attempt) is the key: a repeat changes nothing, the same key with another
%% terminal is a caller error
record_attempt_idempotent_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-attempt-idempotent">>, Client),
    Payment = payment_ref(CustomerID),
    Affinity = #domain_RoutingAffinity{},
    {ok, #customer_RecordedAttempt{affinity = First}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 32}, Affinity, Client),
    ok = timer:sleep(50),
    {ok, #customer_RecordedAttempt{affinity = Repeat}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 32}, Affinity, Client),
    ?assertEqual(First, Repeat),
    {exception, #base_InvalidRequest{}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 33}, Affinity, Client),
    ?assertEqual([1], attempts_of(Payment)),
    {ok, [Live]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(First, Live),
    ok.

%% A candidate without an affinity setting: the attempt is recorded, nothing is bound
record_attempt_without_affinity_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-attempt-no-affinity">>, Client),
    Payment = payment_ref(CustomerID),
    {ok, #customer_RecordedAttempt{affinity = undefined}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 34}, undefined, Client),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(CustomerID, Client)),
    ?assertEqual([1], attempts_of(Payment)),
    %% The repeat answers the same
    {ok, #customer_RecordedAttempt{affinity = undefined}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 34}, undefined, Client),
    ok.

%% An attempt through a live binding keeps its place and its last_used_at: only a
%% successful attempt moves it. max_failures follows the latest attempt.
record_attempt_keeps_last_used_at_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-attempt-last-use">>, Client),
    {ok, Bound} = bind_affinity(CustomerID, Party, 3, 35, undefined, Client),
    LastUsedAt = affinity_last_used_at(CustomerID),
    ok = timer:sleep(50),
    {ok, #customer_RecordedAttempt{affinity = Attempted}} =
        record_attempt(
            CustomerID,
            Party,
            {payment, payment_ref(CustomerID)},
            1,
            {3, 35},
            #domain_RoutingAffinity{max_failures = 5},
            Client
        ),
    ?assertEqual(Bound#customer_TerminalAffinity.bind_seq, Attempted#customer_TerminalAffinity.bind_seq),
    ?assertEqual(LastUsedAt, affinity_last_used_at(CustomerID)),
    ?assertEqual([{3, 35, 5}], affinity_max_failures(CustomerID)),
    {ok, _} = record_attempt(
        CustomerID, Party, {payment, payment_ref(CustomerID)}, 1, {3, 35}, #domain_RoutingAffinity{}, Client
    ),
    ?assertEqual([{3, 35, null}], affinity_max_failures(CustomerID)),
    ok.

%% A binding expired by its ttl is released and bound again at the tail
record_attempt_expired_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-attempt-expired">>, Client),
    Payment = payment_ref(CustomerID),
    Affinity = #domain_RoutingAffinity{ttl = {since_bound, 86400}},
    {ok, #customer_RecordedAttempt{affinity = First}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 36}, Affinity, Client),
    1 = backdate_affinities(CustomerID, ?TEN_DAYS, ?TEN_DAYS),
    %% The repeat of the recorded attempt does not expire anything
    {ok, _} = record_attempt(CustomerID, Party, {payment, Payment}, 1, {3, 36}, Affinity, Client),
    ?assertEqual([], released_affinities(CustomerID)),
    {ok, #customer_RecordedAttempt{affinity = Second}} =
        record_attempt(CustomerID, Party, {payment, Payment}, 2, {3, 36}, Affinity, Client),
    ?assert(Second#customer_TerminalAffinity.bind_seq > First#customer_TerminalAffinity.bind_seq),
    ?assertEqual([{First#customer_TerminalAffinity.bind_seq, <<"expired">>}], released_affinities(CustomerID)),
    ok.

record_attempt_withdrawal_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-attempt-withdrawal">>, Client),
    WithdrawalID = <<"wd-attempt-", CustomerID/binary>>,
    Withdrawal = {withdrawal, #customer_WithdrawalRef{withdrawal_id = WithdrawalID}},
    {ok, #customer_RecordedAttempt{affinity = #customer_TerminalAffinity{}}} =
        record_attempt(CustomerID, Party, Withdrawal, 1, {3, 37}, #domain_RoutingAffinity{}, Client),
    {ok, #customer_CustomerWithdrawalsResponse{withdrawals = [Added]}} =
        cs_client:get_withdrawals(CustomerID, Party, 10, undefined, Client),
    ?assertEqual(WithdrawalID, Added#customer_CustomerWithdrawal.withdrawal_id),
    ?assertEqual(pending, Added#customer_CustomerWithdrawal.status),
    ok.

%% An operation of another Customer stays theirs
record_attempt_foreign_operation_test(Config) ->
    Client = ?config(client, Config),
    {Owner, Party} = create_affinity_customer(<<"party-attempt-foreign">>, Client),
    {Other, Party} = create_affinity_customer(<<"party-attempt-foreign">>, Client),
    Payment = {payment, payment_ref(Owner)},
    {ok, _} = record_attempt(Owner, Party, Payment, 1, {3, 38}, #domain_RoutingAffinity{}, Client),
    {exception, #base_InvalidRequest{}} =
        record_attempt(Other, Party, Payment, 2, {3, 38}, #domain_RoutingAffinity{}, Client),
    WithdrawalID = <<"wd-attempt-", Owner/binary>>,
    {ok, ok} = cs_client:add_withdrawal(Owner, WithdrawalID, Party, Client),
    {exception, #base_InvalidRequest{}} = record_attempt(
        Other,
        Party,
        {withdrawal, #customer_WithdrawalRef{withdrawal_id = WithdrawalID}},
        1,
        {3, 38},
        #domain_RoutingAffinity{},
        Client
    ),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(Other, Client)),
    ok.

record_attempt_invalid_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-attempt-invalid">>, Client),
    Payment = {payment, payment_ref(CustomerID)},
    Affinity = #domain_RoutingAffinity{},
    {exception, #base_InvalidRequest{}} =
        record_attempt(CustomerID, Party, Payment, 0, {3, 39}, Affinity, Client),
    {exception, #base_InvalidRequest{}} = record_attempt(
        CustomerID, Party, Payment, 1, {3, 39}, #domain_RoutingAffinity{max_failures = 0}, Client
    ),
    {exception, #base_InvalidRequest{}} = record_attempt(
        CustomerID, Party, Payment, 1, {3, 39}, #domain_RoutingAffinity{ttl = {since_bound, -1}}, Client
    ),
    {exception, #base_InvalidRequest{}} = record_attempt(
        CustomerID,
        Party,
        {payment, #customer_PaymentRef{invoice_id = <<>>, payment_id = <<"1">>}},
        1,
        {3, 39},
        Affinity,
        Client
    ),
    {exception, #customer_CustomerNotFound{}} = record_attempt(
        CustomerID,
        #domain_PartyConfigRef{id = <<"party-attempt-invalid-other">>},
        Payment,
        1,
        {3, 39},
        Affinity,
        Client
    ),
    %% Nothing was written
    ?assertEqual({ok, []}, payments_of(CustomerID, Party, Client)),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(CustomerID, Client)),
    ok.

%% An operation is added pending; its final status comes later from its events
add_payment_status_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-payment-status">>, Client),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = payment_ref(CustomerID),
    {ok, ok} = cs_client:add_payment(CustomerID, InvoiceID, PaymentID, Party, Client),
    {ok, #customer_CustomerPaymentsResponse{payments = [Added]}} =
        cs_client:get_payments(CustomerID, Party, 10, undefined, Client),
    ?assertEqual(pending, Added#customer_CustomerPayment.status),
    ok.

%% Only the last attempt of a succeeded payment succeeded: its binding is used, the earlier
%% one counts a failure
finish_operation_succeeded_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-finish-succeeded">>, Client),
    Payment = {payment, payment_ref(CustomerID)},
    Affinity = #domain_RoutingAffinity{max_failures = 3},
    {ok, _} = record_attempt(CustomerID, Party, Payment, 1, {4, 41}, Affinity, Client),
    {ok, _} = record_attempt(CustomerID, Party, Payment, 2, {4, 40}, Affinity, Client),
    ok = timer:sleep(50),
    ?assertEqual({ok, finished}, finish(Payment, succeeded)),
    {ok, [Failed, Succeeded]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual({{4, 41}, 1}, {affinity_key(Failed), Failed#customer_TerminalAffinity.consecutive_failures}),
    ?assertEqual({{4, 40}, 0}, {affinity_key(Succeeded), Succeeded#customer_TerminalAffinity.consecutive_failures}),
    ?assertEqual(Failed#customer_TerminalAffinity.bound_at, Failed#customer_TerminalAffinity.last_used_at),
    ?assert(last_used_at(Succeeded) > last_used_at(Failed)),
    {ok, #customer_CustomerPaymentsResponse{payments = [Finished]}} =
        cs_client:get_payments(CustomerID, Party, 10, undefined, Client),
    ?assertEqual(succeeded, Finished#customer_CustomerPayment.status),
    %% A success through the failed one resets its count
    Next = {payment, payment_ref(CustomerID)},
    {ok, _} = record_attempt(CustomerID, Party, Next, 1, {4, 41}, Affinity, Client),
    {ok, finished} = finish(Next, succeeded),
    {ok, [Reset, _]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(0, Reset#customer_TerminalAffinity.consecutive_failures),
    ok.

%% Failures in a row release the binding once they reach max_failures; without it they
%% never do
finish_operation_max_failures_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-finish-max-failures">>, Client),
    Fail = fun(Terminal, Affinity) ->
        Payment = {payment, payment_ref(CustomerID)},
        {ok, _} = record_attempt(CustomerID, Party, Payment, 1, {4, Terminal}, Affinity, Client),
        {ok, finished} = finish(Payment, failed)
    end,
    {ok, finished} = Fail(42, #domain_RoutingAffinity{max_failures = 2}),
    {ok, [Bound]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(1, Bound#customer_TerminalAffinity.consecutive_failures),
    {ok, finished} = Fail(42, #domain_RoutingAffinity{max_failures = 2}),
    ?assertEqual({ok, []}, cs_client:get_terminal_affinities(CustomerID, Client)),
    ?assertEqual([{Bound#customer_TerminalAffinity.bind_seq, <<"max_failures">>}], released_affinities(CustomerID)),
    %% The next attempt binds again, at the tail, with a fresh count
    {ok, finished} = Fail(42, #domain_RoutingAffinity{}),
    {ok, finished} = Fail(42, #domain_RoutingAffinity{}),
    {ok, finished} = Fail(42, #domain_RoutingAffinity{}),
    {ok, [Rebound]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assert(Rebound#customer_TerminalAffinity.bind_seq > Bound#customer_TerminalAffinity.bind_seq),
    ?assertEqual(3, Rebound#customer_TerminalAffinity.consecutive_failures),
    ok.

%% The final status is applied once; an operation nobody recorded is ignored
finish_operation_once_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-finish-once">>, Client),
    Payment = {payment, payment_ref(CustomerID)},
    {ok, _} = record_attempt(CustomerID, Party, Payment, 1, {4, 43}, #domain_RoutingAffinity{}, Client),
    {ok, finished} = finish(Payment, failed),
    ?assertEqual({ok, ignored}, finish(Payment, failed)),
    ?assertEqual({ok, ignored}, finish(Payment, succeeded)),
    {ok, [Bound]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(1, Bound#customer_TerminalAffinity.consecutive_failures),
    ?assertEqual({ok, ignored}, finish({payment, payment_ref(CustomerID)}, failed)),
    ok.

finish_operation_withdrawal_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-finish-withdrawal">>, Client),
    WithdrawalID = <<"wd-finish-", CustomerID/binary>>,
    Withdrawal = {withdrawal, #customer_WithdrawalRef{withdrawal_id = WithdrawalID}},
    {ok, _} = record_attempt(CustomerID, Party, Withdrawal, 1, {4, 44}, #domain_RoutingAffinity{}, Client),
    {ok, finished} = cs_terminal_affinity_database:finish_operation(
        {withdrawal, WithdrawalID}, succeeded, now_rfc3339()
    ),
    {ok, #customer_CustomerWithdrawalsResponse{withdrawals = [Finished]}} =
        cs_client:get_withdrawals(CustomerID, Party, 10, undefined, Client),
    ?assertEqual(succeeded, Finished#customer_CustomerWithdrawal.status),
    ok.

%% Invoice events

%% A capture as hellgate writes it: the payment change with the time it occurred and the
%% invoice paid in the same event
invoice_event_captured_test(Config) ->
    Client = ?config(client, Config),
    InvoiceID = <<"cdc-fixture-invoice">>,
    ok = forget_payment(InvoiceID, <<"1">>),
    {CustomerID, Party} = create_affinity_customer(<<"party-event-fixture">>, Client),
    Payment = {payment, #customer_PaymentRef{invoice_id = InvoiceID, payment_id = <<"1">>}},
    {ok, _} = record_attempt(CustomerID, Party, Payment, 1, {5, 50}, #domain_RoutingAffinity{}, Client),
    At = <<"2026-12-04T10:00:00Z">>,
    Event = cs_ct_invoice_event:invoice_event(
        InvoiceID,
        [
            cs_ct_invoice_event:payment_status_changed(<<"1">>, ?CAPTURED, At),
            cs_ct_invoice_event:invoice_status_changed({paid, #domain_InvoicePaid{}})
        ],
        #{event_id => 7, created_at => At}
    ),
    ?assertEqual({ok, [finished]}, cs_event_consumer:handle_event(Event)),
    ?assertEqual([{<<"1">>, succeeded}], payment_statuses(CustomerID, Party, Client)),
    ok.

%% Captured succeeds, failed and cancelled fail, any other status finishes nothing
invoice_event_statuses_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-event-statuses">>, Client),
    Cases = [
        {?CAPTURED, succeeded},
        {?FAILED, failed},
        {{cancelled, #domain_InvoicePaymentCancelled{}}, failed},
        {{pending, #domain_InvoicePaymentPending{}}, pending},
        {{processed, #domain_InvoicePaymentProcessed{}}, pending},
        {{refunded, #domain_InvoicePaymentRefunded{}}, pending},
        {{charged_back, #domain_InvoicePaymentChargedBack{}}, pending}
    ],
    Expected = lists:map(
        fun({Status, Final}) ->
            #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = payment_ref(CustomerID),
            {ok, ok} = cs_client:add_payment(CustomerID, InvoiceID, PaymentID, Party, Client),
            {ok, _} = cs_event_consumer:handle_event(
                cs_ct_invoice_event:invoice_event(InvoiceID, [
                    cs_ct_invoice_event:payment_status_changed(PaymentID, Status)
                ])
            ),
            {PaymentID, Final}
        end,
        Cases
    ),
    ?assertEqual(lists:sort(Expected), lists:sort(payment_statuses(CustomerID, Party, Client))),
    ok.

%% Payments finished in one event are settled in the order of their changes
invoice_event_several_changes_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-event-several">>, Client),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = Failed} = Ref = payment_ref(CustomerID),
    Captured = <<Failed/binary, "-2">>,
    Affinity = #domain_RoutingAffinity{max_failures = 3},
    {ok, _} = record_attempt(CustomerID, Party, {payment, Ref}, 1, {5, 51}, Affinity, Client),
    Next = {payment, Ref#customer_PaymentRef{payment_id = Captured}},
    {ok, _} = record_attempt(CustomerID, Party, Next, 1, {5, 51}, Affinity, Client),
    Event = cs_ct_invoice_event:invoice_event(InvoiceID, [
        cs_ct_invoice_event:invoice_status_changed({unpaid, #domain_InvoiceUnpaid{}}),
        cs_ct_invoice_event:payment_status_changed(Failed, ?FAILED),
        cs_ct_invoice_event:payment_status_changed(Captured, ?CAPTURED)
    ]),
    ?assertEqual({ok, [finished, finished]}, cs_event_consumer:handle_event(Event)),
    ?assertEqual(
        lists:sort([{Failed, failed}, {Captured, succeeded}]),
        lists:sort(payment_statuses(CustomerID, Party, Client))
    ),
    %% the failure counted first, the success reset it
    {ok, [Bound]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(0, Bound#customer_TerminalAffinity.consecutive_failures),
    ok.

%% Kafka delivers at least once: a redelivered event changes nothing
invoice_event_redelivery_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-event-redelivery">>, Client),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = Ref = payment_ref(CustomerID),
    {ok, _} = record_attempt(CustomerID, Party, {payment, Ref}, 1, {5, 52}, #domain_RoutingAffinity{}, Client),
    Event = cs_ct_invoice_event:invoice_event(InvoiceID, [
        cs_ct_invoice_event:payment_status_changed(PaymentID, ?FAILED)
    ]),
    ?assertEqual({ok, [finished]}, cs_event_consumer:handle_event(Event)),
    ?assertEqual({ok, [ignored]}, cs_event_consumer:handle_event(Event)),
    {ok, [Bound]} = cs_client:get_terminal_affinities(CustomerID, Client),
    ?assertEqual(1, Bound#customer_TerminalAffinity.consecutive_failures),
    ok.

%% A change of a kind this damsel does not know yet loses only itself
invoice_event_unknown_change_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-event-unknown">>, Client),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = payment_ref(CustomerID),
    {ok, ok} = cs_client:add_payment(CustomerID, InvoiceID, PaymentID, Party, Client),
    %% an InvoiceChange union set to field 999, an i32
    Unknown = <<8:8, 999:16, 42:32, 0:8>>,
    Known = cs_ct_invoice_event:encode(
        {struct, union, {dmsl_payproc_thrift, 'InvoiceChange'}},
        cs_ct_invoice_event:payment_status_changed(PaymentID, ?CAPTURED)
    ),
    %% EventPayload.invoice_changes, a list of two structs
    Payload = <<15:8, 1:16, 12:8, 2:32, Unknown/binary, Known/binary, 0:8>>,
    Event = cs_ct_invoice_event:sink_event(#{
        source_ns => <<"invoice">>,
        source_id => InvoiceID,
        created_at => now_rfc3339(),
        format_version => 1,
        data => {bin, Payload}
    }),
    ?assertEqual({ok, [finished]}, cs_event_consumer:handle_event(Event)),
    ?assertEqual([{PaymentID, succeeded}], payment_statuses(CustomerID, Party, Client)),
    ok.

invoice_event_undecodable_test(_Config) ->
    Empty = cs_ct_invoice_event:encode({struct, union, {dmsl_payproc_thrift, 'EventPayload'}}, {invoice_changes, []}),
    Truncated = <<15:8, 1:16, 12:8, 1:32>>,
    ?assertMatch({error, _}, cs_event_consumer:handle_event(<<"garbage">>)),
    ?assertMatch(
        {error, _},
        cs_event_consumer:handle_event(
            cs_ct_invoice_event:sink_event(#{
                source_ns => <<"invoice">>,
                source_id => <<"i">>,
                created_at => now_rfc3339(),
                format_version => 2,
                data => {bin, Empty}
            })
        )
    ),
    ?assertMatch(
        {error, _},
        cs_event_consumer:handle_event(
            cs_ct_invoice_event:sink_event(#{
                source_ns => <<"invoice">>,
                source_id => <<"i">>,
                created_at => now_rfc3339(),
                format_version => 1,
                data => {str, <<>>}
            })
        )
    ),
    ?assertMatch(
        {error, _},
        cs_event_consumer:handle_event(
            cs_ct_invoice_event:sink_event(#{
                source_ns => <<"invoice">>,
                source_id => <<"i">>,
                created_at => now_rfc3339(),
                format_version => 1,
                data => {bin, Truncated}
            })
        )
    ),
    %% events of other machines are none of its business
    ?assertEqual(
        {ok, []},
        cs_event_consumer:handle_event(
            cs_ct_invoice_event:sink_event(#{
                source_ns => <<"party">>,
                source_id => <<"i">>,
                created_at => now_rfc3339(),
                format_version => 1,
                data => {bin, <<>>}
            })
        )
    ),
    ?assertEqual({ok, []}, cs_event_consumer:handle_event(cs_ct_invoice_event:invoice_event(<<"i">>, []))),
    ok.

%% A success moves last_used_at to when it happened: one applied late does not refresh the
%% binding, one from a clock ahead does not move it past now
invoice_event_time_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-event-time">>, Client),
    Capture = fun(At) ->
        #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = Ref = payment_ref(CustomerID),
        {ok, _} = record_attempt(CustomerID, Party, {payment, Ref}, 1, {5, 53}, #domain_RoutingAffinity{}, Client),
        BoundUsedAt = affinity_last_used_at(CustomerID),
        {ok, [finished]} = cs_event_consumer:handle_event(
            cs_ct_invoice_event:invoice_event(
                InvoiceID, [cs_ct_invoice_event:payment_status_changed(PaymentID, ?CAPTURED)], #{
                    created_at => rfc3339(At)
                }
            )
        ),
        {BoundUsedAt, affinity_last_used_at(CustomerID)}
    end,
    Now = erlang:system_time(microsecond),
    {UsedAt, Late} = Capture(Now - 3600000000),
    ?assertEqual(UsedAt, Late),
    {UsedAt1, Ahead} = Capture(Now + 3600000000),
    ?assert(Ahead > UsedAt1),
    ?assertEqual(
        [{true}],
        select(
            "SELECT last_used_at <= clock_timestamp() FROM terminal_affinity "
            "WHERE customer_id = $1::uuid AND released_at IS NULL",
            [CustomerID]
        )
    ),
    ok.

%% Event consumer

%% A failure to apply an outcome is retried until it is applied
event_consumer_retry_test(Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(<<"party-consumer-retry">>, Client),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = payment_ref(CustomerID),
    {ok, ok} = cs_client:add_payment(CustomerID, InvoiceID, PaymentID, Party, Client),
    ok = meck:new(cs_terminal_affinity_database, [passthrough]),
    try
        ok = meck:expect(
            cs_terminal_affinity_database,
            finish_operation,
            3,
            meck:seq([{error, unavailable}, meck:exec(fun pool_timeout/3), meck:passthrough()])
        ),
        Event = cs_ct_invoice_event:invoice_event(InvoiceID, [
            cs_ct_invoice_event:payment_status_changed(PaymentID, ?CAPTURED)
        ]),
        ?assertEqual({ok, [finished]}, cs_event_consumer:handle_event(Event)),
        ?assertEqual(3, meck:num_calls(cs_terminal_affinity_database, finish_operation, 3))
    after
        meck:unload(cs_terminal_affinity_database)
    end,
    ?assertEqual([{PaymentID, succeeded}], payment_statuses(CustomerID, Party, Client)),
    ok.

-spec pool_timeout(_, _, _) -> no_return().
pool_timeout(_Operation, _Status, _At) ->
    exit(pool_timeout).

%% The consumer runs only where configured
event_consumer_configured_test(_Config) ->
    {ok, {_, Unconfigured}} = cs_sup:init([]),
    ?assertEqual([], [ID || #{id := event_consumer = ID} <- Unconfigured]),
    ok = application:set_env(cs, event_consumer, #{endpoints => [{"localhost", 1}]}),
    try
        {ok, {_, Configured}} = cs_sup:init([]),
        ?assertMatch(
            [#{start := {cs_event_consumer_sup, start_link, [#{endpoints := [{"localhost", 1}]}]}}],
            [Spec || #{id := event_consumer} = Spec <- Configured]
        )
    after
        application:unset_env(cs, event_consumer)
    end.

%% Without Kafka the consumer keeps failing to start and is started again after each pause,
%% for as long as it takes, and the service goes on serving
event_consumer_unreachable_test(Config) ->
    Client = ?config(client, Config),
    {ok, Sup} = cs_event_consumer_sup:start_link(#{
        endpoints => [{"localhost", 1}],
        topics => [<<"cs-test-unreachable">>],
        group_id => <<"cs-test-unreachable">>,
        restart_delay => 1
    }),
    try
        %% well past the restarts an OTP supervisor allows
        ok = timer:sleep(15000),
        ?assert(is_process_alive(Sup)),
        ?assertMatch([{consumer, _, supervisor, _}], brod_supervisor3:which_children(Sup)),
        {_CustomerID, _Party} = create_affinity_customer(<<"party-consumer-unreachable">>, Client),
        ok
    after
        stop_supervisor(Sup)
    end,
    ok.

%% An event published to Kafka finishes the payment
event_consumer_kafka_test(Config) ->
    consume_test(<<"party-consumer-kafka">>, fun(_Sup) -> ok end, Config).

%% Started again after failures, the consumer goes on with the events
event_consumer_recovery_test(Config) ->
    consume_test(
        <<"party-consumer-recovery">>,
        fun(_Sup) -> lists:foreach(fun(_) -> kill_consumer_client() end, lists:seq(1, 3)) end,
        Config
    ).

consume_test(PartyID, BeforeEvent, Config) ->
    Client = ?config(client, Config),
    {CustomerID, Party} = create_affinity_customer(PartyID, Client),
    #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID} = Ref = payment_ref(CustomerID),
    {ok, _} = record_attempt(CustomerID, Party, {payment, Ref}, 1, {5, 54}, #domain_RoutingAffinity{}, Client),
    Endpoints = [{os:getenv("KAFKA_HOST", "kafka"), 9092}],
    Topic = <<"cs-test-invoice-", CustomerID/binary>>,
    TopicConfig = #{
        name => Topic,
        num_partitions => 1,
        replication_factor => 1,
        assignments => [],
        configs => []
    },
    ok = brod:create_topics(Endpoints, [TopicConfig], #{timeout => 10000}),
    {ok, Sup} = cs_event_consumer_sup:start_link(#{
        endpoints => Endpoints,
        topics => [Topic],
        group_id => Topic,
        begin_offset => earliest,
        restart_delay => 1
    }),
    ok = brod:start_client(Endpoints, cs_test_producer, [{auto_start_producers, true}]),
    try
        ok = BeforeEvent(Sup),
        Event = cs_ct_invoice_event:invoice_event(InvoiceID, [
            cs_ct_invoice_event:payment_status_changed(PaymentID, ?CAPTURED)
        ]),
        ok = brod:produce_sync(cs_test_producer, Topic, 0, <<"invoice ", InvoiceID/binary>>, Event),
        ?assertEqual(
            [{PaymentID, succeeded}],
            await(fun() -> payment_statuses(CustomerID, Party, Client) end, [{PaymentID, pending}], 90000)
        )
    after
        ok = brod:stop_client(cs_test_producer),
        stop_supervisor(Sup)
    end,
    ok.

%% Kills the running client of the consumer, once there is one
kill_consumer_client() ->
    Pid = await(fun() -> whereis(cs_event_consumer_client) end, undefined, 30000),
    true = is_pid(Pid),
    MRef = erlang:monitor(process, Pid),
    true = exit(Pid, kill),
    receive
        {'DOWN', MRef, process, Pid, _} -> ok
    end.

%% Internal functions

%% The payment finished as its event would tell
finish({payment, #customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID}}, Status) ->
    PaymentStatus =
        case Status of
            succeeded -> ?CAPTURED;
            failed -> ?FAILED
        end,
    Event = cs_ct_invoice_event:invoice_event(InvoiceID, [
        cs_ct_invoice_event:payment_status_changed(PaymentID, PaymentStatus)
    ]),
    {ok, [Result]} = cs_event_consumer:handle_event(Event),
    {ok, Result}.

now_rfc3339() ->
    rfc3339(erlang:system_time(microsecond)).

rfc3339(Microseconds) ->
    genlib_rfc3339:format(Microseconds, microsecond).

payment_statuses(CustomerID, PartyRef, Client) ->
    {ok, #customer_CustomerPaymentsResponse{payments = Payments}} =
        cs_client:get_payments(CustomerID, PartyRef, 100, undefined, Client),
    [{PaymentID, Status} || #customer_CustomerPayment{payment_id = PaymentID, status = Status} <- Payments].

await(Fun, Pending, Timeout) when Timeout > 0 ->
    case Fun() of
        Pending ->
            ok = timer:sleep(200),
            await(Fun, Pending, Timeout - 200);
        Result ->
            Result
    end;
await(Fun, _Pending, _Timeout) ->
    Fun().

stop_supervisor(Pid) ->
    MRef = erlang:monitor(process, Pid),
    true = unlink(Pid),
    true = exit(Pid, shutdown),
    receive
        {'DOWN', MRef, process, Pid, _} -> ok
    end.

%% The fixture's payment, left by an earlier run against the same database
forget_payment(InvoiceID, PaymentID) ->
    Ref = "SELECT id FROM payment_ref WHERE invoice_id = $1 AND payment_id = $2",
    {ok, _} = epg_pool:query(
        default_pool, "DELETE FROM operation_attempt WHERE payment_ref_id IN (" ++ Ref ++ ")", [InvoiceID, PaymentID]
    ),
    {ok, _} = epg_pool:query(
        default_pool, "DELETE FROM payment_ref WHERE invoice_id = $1 AND payment_id = $2", [InvoiceID, PaymentID]
    ),
    ok.

create_affinity_customer(PartyID, Client) ->
    PartyRef = #domain_PartyConfigRef{id = PartyID},
    {ok, Customer} = cs_client:create_customer(#customer_CustomerParams{party_ref = PartyRef}, Client),
    {Customer#customer_Customer.id, PartyRef}.

%% Unless a test deliberately reuses one, every bind carries its own payment: that is
%% what a second successful payment looks like to the service
bind_affinity(CustomerID, PartyRef, ProviderID, TerminalID, Ttl, Client) ->
    bind_affinity(CustomerID, PartyRef, ProviderID, TerminalID, Ttl, payment_ref(CustomerID), Client).

bind_affinity(CustomerID, PartyRef, ProviderID, TerminalID, Ttl, Payment, Client) ->
    cs_client:bind_terminal_affinity(
        #customer_TerminalAffinityParams{
            customer_id = CustomerID,
            provider_ref = #domain_ProviderRef{id = ProviderID},
            terminal_ref = #domain_TerminalRef{id = TerminalID},
            ttl = Ttl,
            payment = Payment,
            party_ref = PartyRef
        },
        Client
    ).

record_attempt(CustomerID, PartyRef, Operation, Attempt, {ProviderID, TerminalID}, Affinity, Client) ->
    cs_client:record_attempt(
        #customer_RecordAttemptParams{
            customer_id = CustomerID,
            party_ref = PartyRef,
            operation = Operation,
            attempt = Attempt,
            provider_ref = #domain_ProviderRef{id = ProviderID},
            terminal_ref = #domain_TerminalRef{id = TerminalID},
            affinity = Affinity
        },
        Client
    ).

%% payment_ref(invoice_id, payment_id) is unique database-wide, and the suite runs
%% repeatedly against the same database; the customer's fresh UUID keeps runs apart
payment_ref(CustomerID) ->
    Nth = integer_to_binary(erlang:unique_integer([positive, monotonic])),
    #customer_PaymentRef{
        invoice_id = <<"inv-", CustomerID/binary, "-", Nth/binary>>,
        payment_id = <<"pay-", CustomerID/binary, "-", Nth/binary>>
    }.

terminal_key(ProviderID, TerminalID) ->
    #customer_ProviderTerminalKey{
        provider_ref = #domain_ProviderRef{id = ProviderID},
        terminal_ref = #domain_TerminalRef{id = TerminalID}
    }.

affinity_key(#customer_TerminalAffinity{provider_ref = ProviderRef, terminal_ref = TerminalRef}) ->
    {ProviderRef#domain_ProviderRef.id, TerminalRef#domain_TerminalRef.id}.

last_used_at(#customer_TerminalAffinity{last_used_at = Timestamp}) ->
    calendar:rfc3339_to_system_time(binary_to_list(Timestamp), [{unit, microsecond}]).

payments_of(CustomerID, PartyRef, Client) ->
    case cs_client:get_payments(CustomerID, PartyRef, 100, undefined, Client) of
        {ok, #customer_CustomerPaymentsResponse{payments = Payments}} ->
            {ok, [
                {InvoiceID, PaymentID}
             || #customer_CustomerPayment{invoice_id = InvoiceID, payment_id = PaymentID} <- Payments
            ]};
        Other ->
            Other
    end.

%% Direct database access, to observe what the API deliberately does not expose

count_customers_by_email(Email) ->
    Query =
        """
        SELECT count(*)
        FROM customer
        WHERE email = $1
          AND deleted_at IS NULL
        """,
    [{Count}] = select(Query, [Email]),
    Count.

%% party_ref is stored JSON-encoded, matching on the id inside it is enough for a test
count_party_links(CustomerID) ->
    Query =
        """
        SELECT count(*)
        FROM customer_party
        WHERE customer_id = $1::uuid
          AND deleted_at IS NULL
        """,
    [{Count}] = select(Query, [CustomerID]),
    Count.

count_customers_by_party(PartyID) ->
    Query =
        """
        SELECT count(*)
        FROM customer
        WHERE strpos(party_ref, $1) > 0
          AND deleted_at IS NULL
        """,
    [{Count}] = select(Query, [<<"\"", PartyID/binary, "\"">>]),
    Count.

released_affinities(CustomerID) ->
    Query =
        """
        SELECT bind_seq, released_reason
        FROM terminal_affinity
        WHERE customer_id = $1::uuid
          AND released_at IS NOT NULL
        ORDER BY bind_seq
        """,
    select(Query, [CustomerID]).

%% The live binding's base, read straight from the table: an untouched retry must not
%% move it, and equality is the whole assertion
affinity_last_used_at(CustomerID) ->
    Query =
        """
        SELECT last_used_at
        FROM terminal_affinity
        WHERE customer_id = $1::uuid
          AND released_at IS NULL
        """,
    [{LastUsedAt}] = select(Query, [CustomerID]),
    LastUsedAt.

%% Attempt numbers recorded for the payment
attempts_of(#customer_PaymentRef{invoice_id = InvoiceID, payment_id = PaymentID}) ->
    Query =
        """
        SELECT a.attempt
        FROM operation_attempt a
        JOIN payment_ref pr ON pr.id = a.payment_ref_id
        WHERE pr.invoice_id = $1
          AND pr.payment_id = $2
        ORDER BY a.attempt
        """,
    [Attempt || {Attempt} <- select(Query, [InvoiceID, PaymentID])].

%% Live bindings with their max_failures, in bind order; refs are stored JSON-encoded
affinity_max_failures(CustomerID) ->
    Query =
        """
        SELECT provider_ref, terminal_ref, max_failures
        FROM terminal_affinity
        WHERE customer_id = $1::uuid
          AND released_at IS NULL
        ORDER BY bind_seq
        """,
    [
        {ref_id(ProviderRef), ref_id(TerminalRef), MaxFailures}
     || {ProviderRef, TerminalRef, MaxFailures} <- select(Query, [CustomerID])
    ].

ref_id(Json) ->
    #{<<"id">> := ID} = jsone:decode(Json),
    ID.

backdate_affinities(CustomerID, BoundAge, LastUsedAge) ->
    Query =
        """
        UPDATE terminal_affinity
        SET bound_at = NOW() - ($2::int * interval '1 second'),
            last_used_at = NOW() - ($3::int * interval '1 second')
        WHERE customer_id = $1::uuid
          AND released_at IS NULL
        """,
    {ok, Count} = epg_pool:query(default_pool, Query, [CustomerID, BoundAge, LastUsedAge]),
    Count.

select(Query, Params) ->
    case epg_pool:query(default_pool, Query, Params) of
        {ok, _Columns, Rows} -> Rows;
        {ok, _Count, _Columns, Rows} -> Rows
    end.
