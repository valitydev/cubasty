-module(cs_client).

-include_lib("damsel/include/dmsl_customer_thrift.hrl").
-include_lib("damsel/include/dmsl_domain_thrift.hrl").

%% CustomerManagement API
-export([
    create_customer/2,
    get_customer/3,
    get_customer_by_external_id/3,
    get_customer_by_parent_payment/4,
    delete_customer/2,
    add_bank_card/3,
    remove_bank_card/3,
    add_payment/5,
    get_payments/5,
    add_withdrawal/4,
    get_withdrawals/5,
    get_customer_by_withdrawal/3,
    get_bank_cards/4,
    find_or_create_customer_by_email/3,
    get_customer_by_email/3,
    find_or_create_customer_by_external_id/3,
    add_external_id/4,
    get_terminal_affinities/2,
    bind_terminal_affinity/2,
    record_attempt/2,
    release_terminal_affinity/2,
    release_terminal_affinities_by_terminal/3
]).

%% BankCardStorage API
-export([
    get_bank_card/2,
    find_bank_card/2,
    create_bank_card/3,
    get_recurrent_tokens/2,
    add_recurrent_token/2,
    invalidate_recurrent_token/2
]).

%% CustomerManagement

-spec create_customer(dmsl_customer_thrift:'CustomerParams'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'Customer'()} | {exception, term()} | {error, term()}.
create_customer(Params, Client) ->
    cs_client_api:call(customer_management, 'Create', [Params], Client).

-spec get_customer(binary(), dmsl_domain_thrift:'PartyConfigRef'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'CustomerState'()} | {exception, term()} | {error, term()}.
get_customer(CustomerID, PartyRef, Client) ->
    cs_client_api:call(customer_management, 'Get', [CustomerID, PartyRef], Client).

-spec get_customer_by_external_id(binary(), dmsl_domain_thrift:'PartyConfigRef'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'CustomerState'()} | {exception, term()} | {error, term()}.
get_customer_by_external_id(ExternalID, PartyRef, Client) ->
    cs_client_api:call(customer_management, 'GetByExternalID', [ExternalID, PartyRef], Client).

-spec get_customer_by_parent_payment(binary(), binary(), dmsl_domain_thrift:'PartyConfigRef'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'CustomerState'()} | {exception, term()} | {error, term()}.
get_customer_by_parent_payment(InvoiceId, PaymentId, PartyRef, Client) ->
    cs_client_api:call(customer_management, 'GetByParentPayment', [InvoiceId, PaymentId, PartyRef], Client).

-spec delete_customer(binary(), cs_client_api:t()) ->
    {ok, ok} | {exception, term()} | {error, term()}.
delete_customer(CustomerID, Client) ->
    cs_client_api:call(customer_management, 'Delete', [CustomerID], Client).

-spec add_bank_card(binary(), dmsl_customer_thrift:'BankCardParams'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'BankCard'()} | {exception, term()} | {error, term()}.
add_bank_card(CustomerID, Params, Client) ->
    cs_client_api:call(customer_management, 'AddBankCard', [CustomerID, Params], Client).

-spec remove_bank_card(binary(), binary(), cs_client_api:t()) ->
    {ok, ok} | {exception, term()} | {error, term()}.
remove_bank_card(CustomerID, BankCardId, Client) ->
    cs_client_api:call(customer_management, 'RemoveBankCard', [CustomerID, BankCardId], Client).

-spec add_payment(binary(), binary(), binary(), dmsl_domain_thrift:'PartyConfigRef'(), cs_client_api:t()) ->
    {ok, ok} | {exception, term()} | {error, term()}.
add_payment(CustomerID, InvoiceId, PaymentId, PartyRef, Client) ->
    cs_client_api:call(customer_management, 'AddPayment', [CustomerID, InvoiceId, PaymentId, PartyRef], Client).

-spec get_payments(
    binary(), dmsl_domain_thrift:'PartyConfigRef'(), integer(), binary() | undefined, cs_client_api:t()
) ->
    {ok, dmsl_customer_thrift:'CustomerPaymentsResponse'()} | {exception, term()} | {error, term()}.
get_payments(CustomerID, PartyRef, Limit, ContinuationToken, Client) ->
    cs_client_api:call(customer_management, 'GetPayments', [CustomerID, PartyRef, Limit, ContinuationToken], Client).

-spec add_withdrawal(binary(), binary(), dmsl_domain_thrift:'PartyConfigRef'(), cs_client_api:t()) ->
    {ok, ok} | {exception, term()} | {error, term()}.
add_withdrawal(CustomerID, WithdrawalID, PartyRef, Client) ->
    cs_client_api:call(customer_management, 'AddWithdrawal', [CustomerID, WithdrawalID, PartyRef], Client).

-spec get_withdrawals(
    binary(), dmsl_domain_thrift:'PartyConfigRef'(), integer(), binary() | undefined, cs_client_api:t()
) ->
    {ok, dmsl_customer_thrift:'CustomerWithdrawalsResponse'()} | {exception, term()} | {error, term()}.
get_withdrawals(CustomerID, PartyRef, Limit, ContinuationToken, Client) ->
    cs_client_api:call(
        customer_management, 'GetWithdrawals', [CustomerID, PartyRef, Limit, ContinuationToken], Client
    ).

-spec get_customer_by_withdrawal(binary(), dmsl_domain_thrift:'PartyConfigRef'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'CustomerState'()} | {exception, term()} | {error, term()}.
get_customer_by_withdrawal(WithdrawalID, PartyRef, Client) ->
    cs_client_api:call(customer_management, 'GetByWithdrawal', [WithdrawalID, PartyRef], Client).

-spec get_bank_cards(binary(), integer(), binary() | undefined, cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'CustomerBankCardsResponse'()} | {exception, term()} | {error, term()}.
get_bank_cards(CustomerID, Limit, ContinuationToken, Client) ->
    cs_client_api:call(customer_management, 'GetBankCards', [CustomerID, Limit, ContinuationToken], Client).

-spec find_or_create_customer_by_email(dmsl_domain_thrift:'PartyConfigRef'(), binary(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'Customer'()} | {exception, term()} | {error, term()}.
find_or_create_customer_by_email(PartyRef, Email, Client) ->
    cs_client_api:call(customer_management, 'FindOrCreateByEmail', [PartyRef, Email], Client).

-spec get_customer_by_email(dmsl_domain_thrift:'PartyConfigRef'(), binary(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'CustomerState'()} | {exception, term()} | {error, term()}.
get_customer_by_email(PartyRef, Email, Client) ->
    cs_client_api:call(customer_management, 'GetByEmail', [PartyRef, Email], Client).

-spec find_or_create_customer_by_external_id(dmsl_domain_thrift:'PartyConfigRef'(), binary(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'Customer'()} | {exception, term()} | {error, term()}.
find_or_create_customer_by_external_id(PartyRef, ExternalID, Client) ->
    cs_client_api:call(customer_management, 'FindOrCreateByExternalID', [PartyRef, ExternalID], Client).

-spec add_external_id(binary(), dmsl_domain_thrift:'PartyConfigRef'(), binary(), cs_client_api:t()) ->
    {ok, ok} | {exception, term()} | {error, term()}.
add_external_id(CustomerID, PartyRef, ExternalID, Client) ->
    cs_client_api:call(customer_management, 'AddExternalID', [CustomerID, PartyRef, ExternalID], Client).

-spec get_terminal_affinities(binary(), cs_client_api:t()) ->
    {ok, [dmsl_customer_thrift:'TerminalAffinity'()]} | {exception, term()} | {error, term()}.
get_terminal_affinities(CustomerID, Client) ->
    cs_client_api:call(customer_management, 'GetTerminalAffinities', [CustomerID], Client).

-spec bind_terminal_affinity(dmsl_customer_thrift:'TerminalAffinityParams'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'TerminalAffinity'()} | {exception, term()} | {error, term()}.
bind_terminal_affinity(Params, Client) ->
    cs_client_api:call(customer_management, 'BindTerminalAffinity', [Params], Client).

-spec record_attempt(dmsl_customer_thrift:'RecordAttemptParams'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'RecordedAttempt'()} | {exception, term()} | {error, term()}.
record_attempt(Params, Client) ->
    cs_client_api:call(customer_management, 'RecordAttempt', [Params], Client).

-spec release_terminal_affinity(dmsl_customer_thrift:'ReleaseTerminalAffinityParams'(), cs_client_api:t()) ->
    {ok, ok} | {exception, term()} | {error, term()}.
release_terminal_affinity(Params, Client) ->
    cs_client_api:call(customer_management, 'ReleaseTerminalAffinity', [Params], Client).

-spec release_terminal_affinities_by_terminal(
    dmsl_customer_thrift:'ProviderTerminalKey'(), binary() | undefined, cs_client_api:t()
) ->
    {ok, ok} | {exception, term()} | {error, term()}.
release_terminal_affinities_by_terminal(Key, Reason, Client) ->
    cs_client_api:call(customer_management, 'ReleaseTerminalAffinitiesByTerminal', [Key, Reason], Client).

%% BankCardStorage

-spec get_bank_card(binary(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'BankCard'()} | {exception, term()} | {error, term()}.
get_bank_card(BankCardId, Client) ->
    cs_client_api:call(bank_card_storage, 'Get', [BankCardId], Client).

-spec find_bank_card(dmsl_customer_thrift:'BankCardSearchParams'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'BankCard'()} | {exception, term()} | {error, term()}.
find_bank_card(Params, Client) ->
    cs_client_api:call(bank_card_storage, 'Find', [Params], Client).

-spec create_bank_card(
    dmsl_domain_thrift:'PartyConfigRef'(), dmsl_customer_thrift:'BankCardParams'(), cs_client_api:t()
) ->
    {ok, dmsl_customer_thrift:'BankCard'()} | {exception, term()} | {error, term()}.
create_bank_card(PartyRef, Params, Client) ->
    cs_client_api:call(bank_card_storage, 'Create', [PartyRef, Params], Client).

-spec get_recurrent_tokens(binary(), cs_client_api:t()) ->
    {ok, [dmsl_customer_thrift:'RecurrentToken'()]} | {exception, term()} | {error, term()}.
get_recurrent_tokens(BankCardId, Client) ->
    cs_client_api:call(bank_card_storage, 'GetRecurrentTokens', [BankCardId], Client).

-spec add_recurrent_token(dmsl_customer_thrift:'RecurrentTokenParams'(), cs_client_api:t()) ->
    {ok, dmsl_customer_thrift:'RecurrentToken'()} | {exception, term()} | {error, term()}.
add_recurrent_token(Params, Client) ->
    cs_client_api:call(bank_card_storage, 'AddRecurrentToken', [Params], Client).

-spec invalidate_recurrent_token(dmsl_customer_thrift:'InvalidateRecurrentTokenParams'(), cs_client_api:t()) ->
    {ok, ok} | {exception, term()} | {error, term()}.
invalidate_recurrent_token(Params, Client) ->
    cs_client_api:call(bank_card_storage, 'InvalidateRecurrentToken', [Params], Client).
