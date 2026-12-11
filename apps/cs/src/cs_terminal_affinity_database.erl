-module(cs_terminal_affinity_database).

-export([
    list/1,
    bind/6,
    record_attempt/7,
    finish_operation/3,
    release/4,
    release_by_customer/2,
    release_by_customer/3,
    release_by_terminal/3
]).

-define(POOL, default_pool).

%% Types
-type customer_id() :: cs_customer_database:customer_id().
-type affinity() :: #{
    provider_ref := binary(),
    terminal_ref := binary(),
    bind_seq := integer(),
    bound_at := term(),
    last_used_at := term(),
    consecutive_failures := non_neg_integer()
}.
%% What bind/5 releases before writing: nothing, the active affinity once an absolute
%% deadline has passed, or the one whose base column is older than the timeout in seconds.
%% Both are judged by the database clock, the one that stamps bound_at and last_used_at.
-type cutoff() :: undefined | {deadline, binary()} | {since_bound | since_last_use, non_neg_integer()}.
%% The payment a bind is made on behalf of: the idempotency key of bind/5 and, at the
%% same time, the payment remembered for the Customer.
-type payment_ref() :: #{
    invoice_id := binary(),
    payment_id := binary()
}.

%% The operation an attempt is made for
-type operation() :: {payment, payment_ref()} | {withdrawal, binary()}.
%% The affinity setting of the candidate an attempt goes through
-type binding() :: #{
    cutoff := cutoff(),
    max_failures := pos_integer() | undefined
}.

-export_type([customer_id/0, affinity/0, cutoff/0, payment_ref/0, operation/0, binding/0]).

%% API

-spec list(customer_id()) -> {ok, [affinity()]} | {error, term()}.
list(CustomerID) ->
    Query = """
    SELECT provider_ref, terminal_ref, bind_seq, bound_at, last_used_at, consecutive_failures
    FROM terminal_affinity
    WHERE customer_id = $1::uuid
      AND released_at IS NULL
    ORDER BY bind_seq ASC
    """,
    case query_rows(?POOL, Query, [CustomerID]) of
        {ok, Rows} -> {ok, [row_to_affinity(Row) || Row <- Rows]};
        {error, Reason} -> {error, Reason}
    end.

-spec bind(customer_id(), binary(), binary(), binary(), cutoff(), payment_ref()) ->
    {ok, affinity()} | {error, term()}.
bind(CustomerID, PartyRef, ProviderRef, TerminalRef, Cutoff, Payment) ->
    %% Several statements in a single transaction rather than a data-modifying CTE: CTE
    %% branches share one snapshot and would not see each other's effects.
    Fun = fun(Conn) ->
        ok = lock_customer(Conn, CustomerID),
        %% The payment is made in the party, so the customer has to be in it
        PartyID =
            case cs_customer_database:member(Conn, CustomerID, PartyRef) of
                {ok, ID} -> ID;
                {error, Reason} -> rollback(Reason)
            end,
        %% Idempotency by payment: the payment ledger remembers which binding each
        %% payment made, and a repeat call by the same payment returns it untouched.
        %% Otherwise a retried machine step would read as another successful payment:
        %% a binding expired in between would be released and rebound at the tail.
        case remember_payment(Conn, CustomerID, PartyID, Payment) of
            {bound, AffinityID} ->
                get_affinity(Conn, AffinityID);
            {fresh, PaymentRefID} ->
                ok = release_expired(Conn, CustomerID, ProviderRef, TerminalRef, Cutoff),
                {Affinity, AffinityID} = upsert(Conn, CustomerID, ProviderRef, TerminalRef),
                ok = link_payment(Conn, PaymentRefID, AffinityID),
                {ok, Affinity}
        end
    end,
    case epg_pool:transaction(?POOL, Fun) of
        {ok, _Affinity} = Result -> Result;
        {error, Reason} -> {error, Reason};
        {rollback, {?MODULE, Reason}} -> {error, Reason};
        {rollback, Reason} -> {error, Reason}
    end.

%% Records an attempt to carry out the operation through the terminal, and, when the
%% candidate has an affinity setting, binds the Customer to the terminal. Idempotent by
%% (operation, attempt). Unlike bind/6 it does not move last_used_at: only a successful
%% attempt does, once the operation is known to have succeeded.
-spec record_attempt(
    customer_id(), binary(), operation(), pos_integer(), binary(), binary(), binding() | undefined
) ->
    {ok, affinity() | undefined} | {error, term()}.
record_attempt(CustomerID, PartyRef, Operation, Attempt, ProviderRef, TerminalRef, Binding) ->
    Fun = fun(Conn) ->
        ok = lock_customer(Conn, CustomerID),
        PartyID =
            case cs_customer_database:member(Conn, CustomerID, PartyRef) of
                {ok, ID} -> ID;
                {error, Reason} -> rollback(Reason)
            end,
        OperationRef = remember_operation(Conn, CustomerID, PartyID, Operation),
        case find_attempt(Conn, OperationRef, Attempt) of
            {ok, {ProviderRef, TerminalRef, AffinityID}} ->
                attempt_affinity(Conn, AffinityID);
            {ok, {_ProviderRef, _TerminalRef, _AffinityID}} ->
                rollback(attempt_conflict);
            not_found ->
                {Affinity, AffinityID} = bind_attempt(Conn, CustomerID, ProviderRef, TerminalRef, Binding),
                ok = insert_attempt(Conn, OperationRef, Attempt, ProviderRef, TerminalRef, AffinityID),
                {ok, Affinity}
        end
    end,
    case epg_pool:transaction(?POOL, Fun) of
        {ok, _Affinity} = Result -> Result;
        {error, Reason} -> {error, Reason};
        {rollback, {?MODULE, Reason}} -> {error, Reason};
        {rollback, Reason} -> {error, Reason}
    end.

%% Sets the final status of the operation and settles its attempts with the affinities
%% they went through. Only the last attempt of a succeeded operation succeeded: it resets the
%% failure count of its affinity and moves last_used_at. Every other attempt failed: it adds
%% to the count, and an affinity whose count reaches its max_failures is released.
%% Applied once: an operation that already has its final status, or is unknown, is ignored.
%% At is when the operation finished, RFC 3339: last_used_at never moves past it, so an
%% outcome applied late, or replayed, does not refresh a binding.
-spec finish_operation(operation(), succeeded | failed, binary()) -> {ok, finished | ignored} | {error, term()}.
finish_operation(Operation, Status, At) ->
    Fun = fun(Conn) ->
        case settle_status(Conn, Operation, Status) of
            {ok, OperationRef} ->
                Attempts = list_attempts(Conn, OperationRef),
                ok = settle_attempts(Conn, Attempts, Status, At),
                {ok, finished};
            ignored ->
                {ok, ignored}
        end
    end,
    case epg_pool:transaction(?POOL, Fun) of
        {ok, finished} -> {ok, finished};
        {ok, ignored} -> {ok, ignored};
        {error, Reason} -> {error, Reason};
        {rollback, {?MODULE, Reason}} -> {error, Reason};
        {rollback, Reason} -> {error, Reason}
    end.

-spec release(customer_id(), binary(), binary(), binary() | undefined) ->
    ok | {error, not_found | term()}.
release(CustomerID, ProviderRef, TerminalRef, Reason) ->
    Query = """
    UPDATE terminal_affinity
    SET released_at = NOW(), released_reason = $4
    WHERE customer_id = $1::uuid
      AND provider_ref = $2
      AND terminal_ref = $3
      AND released_at IS NULL
    """,
    case epg_pool:query(?POOL, Query, [CustomerID, ProviderRef, TerminalRef, Reason]) of
        {ok, N} when N > 0 -> ok;
        {ok, 0} -> {error, not_found};
        {error, Error} -> {error, Error}
    end.

-spec release_by_customer(customer_id(), binary() | undefined) ->
    {ok, non_neg_integer()} | {error, term()}.
release_by_customer(CustomerID, Reason) ->
    release_by_customer(?POOL, CustomerID, Reason).

%% Same statement on a caller-supplied connection, so that the release can join a
%% transaction that is already open (see cs_customer_database:delete/2)
-spec release_by_customer(epgsql:connection() | atom(), customer_id(), binary() | undefined) ->
    {ok, non_neg_integer()} | {error, term()}.
release_by_customer(PoolOrConn, CustomerID, Reason) ->
    Query = """
    UPDATE terminal_affinity
    SET released_at = NOW(), released_reason = $2
    WHERE customer_id = $1::uuid
      AND released_at IS NULL
    """,
    case epg_pool:query(PoolOrConn, Query, [CustomerID, Reason]) of
        {ok, N} -> {ok, N};
        {error, Error} -> {error, Error}
    end.

-spec release_by_terminal(binary(), binary(), binary() | undefined) ->
    {ok, non_neg_integer()} | {error, term()}.
release_by_terminal(ProviderRef, TerminalRef, Reason) ->
    Query = """
    UPDATE terminal_affinity
    SET released_at = NOW(), released_reason = $3
    WHERE provider_ref = $1
      AND terminal_ref = $2
      AND released_at IS NULL
    """,
    case epg_pool:query(?POOL, Query, [ProviderRef, TerminalRef, Reason]) of
        {ok, N} -> {ok, N};
        {error, Error} -> {error, Error}
    end.

%% Internal functions

%% The deletion check lives inside the transaction and takes a shared row lock: done
%% outside it, before the transaction, a concurrent Delete fits between the check and
%% the write, and the binding would end up on a deleted Customer.
lock_customer(Conn, CustomerID) ->
    Query = """
    SELECT 1
    FROM customer
    WHERE id = $1::uuid
      AND deleted_at IS NULL
    FOR SHARE
    """,
    case query_rows(Conn, Query, [CustomerID]) of
        {ok, [_]} -> ok;
        {ok, []} -> rollback(not_found);
        {error, Reason} -> rollback(Reason)
    end.

%% Puts the payment in the ledger and answers whether it has already made a binding.
%% Writing to the ledger is exactly what AddPayment does, so hellgate no longer calls
%% AddPayment separately.
remember_payment(Conn, CustomerID, PartyID, #{invoice_id := InvoiceID, payment_id := PaymentID}) ->
    Query = """
    INSERT INTO payment_ref (customer_id, party_id, invoice_id, payment_id)
    VALUES ($1::uuid, $2, $3, $4)
    ON CONFLICT (invoice_id, payment_id) DO NOTHING
    RETURNING id
    """,
    case query_rows(Conn, Query, [CustomerID, PartyID, InvoiceID, PaymentID]) of
        {ok, [{PaymentRefID}]} -> {fresh, PaymentRefID};
        {ok, []} -> lookup_payment(Conn, CustomerID, InvoiceID, PaymentID);
        {error, Reason} -> rollback(Reason)
    end.

lookup_payment(Conn, CustomerID, InvoiceID, PaymentID) ->
    %% Locked, so two binds by a payment that is in the ledger without a binding cannot both
    %% take it as fresh; the lock order stays customer, payment, affinity
    Query = """
    SELECT id, customer_id, terminal_affinity_id
    FROM payment_ref
    WHERE invoice_id = $1
      AND payment_id = $2
    FOR UPDATE
    """,
    case query_rows(Conn, Query, [InvoiceID, PaymentID]) of
        %% The ledger is unique by payment database-wide, so the row found may belong to
        %% someone else. It does not become ours: linking it to our binding would credit
        %% one payer's payment to another payer's binding.
        {ok, [{_PaymentRefID, Owner, _AffinityID}]} when Owner =/= CustomerID ->
            rollback(payment_of_other_customer);
        %% The payment is in the ledger but no binding is credited to it: either AddPayment
        %% wrote it, or it predates this migration. It has made no binding yet, so we do.
        {ok, [{PaymentRefID, _Owner, null}]} ->
            {fresh, PaymentRefID};
        {ok, [{_PaymentRefID, _Owner, AffinityID}]} ->
            {bound, AffinityID};
        %% The insert lost to a conflict, yet the row is nowhere to be seen: a neighbouring
        %% transaction is writing it and has not committed. It will finish its own binding,
        %% so there is nothing to redo — we fail, and the caller retries the step later.
        {ok, []} ->
            rollback(concurrent_bind);
        {error, Reason} ->
            rollback(Reason)
    end.

%% The binding this payment made last time. Released ones are not filtered out: the
%% payment has already done its work, and what became of the binding afterwards — an
%% operator released it, or it expired — is no reason for a retry alone to make a second.
get_affinity(Conn, AffinityID) ->
    Query = """
    SELECT provider_ref, terminal_ref, bind_seq, bound_at, last_used_at, consecutive_failures
    FROM terminal_affinity
    WHERE id = $1::uuid
    """,
    case query_rows(Conn, Query, [AffinityID]) of
        {ok, [Row]} -> {ok, row_to_affinity(Row)};
        {ok, []} -> rollback(affinity_not_found);
        {error, Reason} -> rollback(Reason)
    end.

%% Adds the operation to the Customer unless it is there already, and returns the column
%% and the id attempts of the operation refer to it by. An operation of another Customer
%% stays theirs.
remember_operation(Conn, CustomerID, PartyID, {payment, #{invoice_id := InvoiceID, payment_id := PaymentID}}) ->
    Insert = """
    INSERT INTO payment_ref (customer_id, party_id, invoice_id, payment_id)
    VALUES ($1::uuid, $2, $3, $4)
    ON CONFLICT (invoice_id, payment_id) DO NOTHING
    RETURNING id
    """,
    %% A statement of its own, so it sees the row the conflict waited for
    Select = """
    SELECT id, customer_id
    FROM payment_ref
    WHERE invoice_id = $1
      AND payment_id = $2
    """,
    OperationID = insert_or_select(
        Conn, Insert, [CustomerID, PartyID, InvoiceID, PaymentID], Select, [InvoiceID, PaymentID], CustomerID
    ),
    {payment_ref_id, OperationID};
remember_operation(Conn, CustomerID, PartyID, {withdrawal, WithdrawalID}) ->
    Insert = """
    INSERT INTO withdrawal_ref (customer_id, party_id, withdrawal_id)
    VALUES ($1::uuid, $2, $3)
    ON CONFLICT (withdrawal_id) DO NOTHING
    RETURNING id
    """,
    Select = """
    SELECT id, customer_id
    FROM withdrawal_ref
    WHERE withdrawal_id = $1
    """,
    OperationID = insert_or_select(
        Conn, Insert, [CustomerID, PartyID, WithdrawalID], Select, [WithdrawalID], CustomerID
    ),
    {withdrawal_ref_id, OperationID}.

insert_or_select(Conn, Insert, InsertParams, Select, SelectParams, CustomerID) ->
    case query_rows(Conn, Insert, InsertParams) of
        {ok, [{OperationID}]} ->
            OperationID;
        {ok, []} ->
            case query_rows(Conn, Select, SelectParams) of
                {ok, [{OperationID, CustomerID}]} -> OperationID;
                {ok, [{_OperationID, _Owner}]} -> rollback(operation_of_other_customer);
                {ok, []} -> rollback(concurrent_attempt);
                {error, Reason} -> rollback(Reason)
            end;
        {error, Reason} ->
            rollback(Reason)
    end.

find_attempt(Conn, {Column, OperationID}, Attempt) ->
    Query = <<
        "SELECT provider_ref, terminal_ref, terminal_affinity_id FROM operation_attempt WHERE ",
        (operation_column(Column))/binary,
        " = $1::uuid AND attempt = $2"
    >>,
    case query_rows(Conn, Query, [OperationID, Attempt]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> not_found;
        {error, Reason} -> rollback(Reason)
    end.

insert_attempt(Conn, {Column, OperationID}, Attempt, ProviderRef, TerminalRef, AffinityID) ->
    Query = <<
        "INSERT INTO operation_attempt (",
        (operation_column(Column))/binary,
        ", attempt, provider_ref, terminal_ref, terminal_affinity_id) VALUES ($1::uuid, $2, $3, $4, $5::uuid)"
    >>,
    case epg_pool:query(Conn, Query, [OperationID, Attempt, ProviderRef, TerminalRef, AffinityID]) of
        {ok, _} -> ok;
        {error, Reason} -> rollback(Reason)
    end.

%% The column name is spliced into the statement, so only these two may get there
operation_column(payment_ref_id) -> <<"payment_ref_id">>;
operation_column(withdrawal_ref_id) -> <<"withdrawal_ref_id">>.

%% The affinity a repeated attempt went through, as it is now
attempt_affinity(_Conn, null) ->
    {ok, undefined};
attempt_affinity(Conn, AffinityID) ->
    get_affinity(Conn, AffinityID).

%% Without an affinity setting the attempt binds nothing
bind_attempt(_Conn, _CustomerID, _ProviderRef, _TerminalRef, undefined) ->
    {undefined, null};
bind_attempt(Conn, CustomerID, ProviderRef, TerminalRef, #{cutoff := Cutoff, max_failures := MaxFailures}) ->
    ok = release_expired(Conn, CustomerID, ProviderRef, TerminalRef, Cutoff),
    %% A live affinity keeps its place and its last_used_at; it takes max_failures of the
    %% latest attempt. ON CONFLICT predicate is literally the predicate of
    %% idx_terminal_affinity_unique
    Query = """
    INSERT INTO terminal_affinity (customer_id, provider_ref, terminal_ref, max_failures)
    VALUES ($1::uuid, $2, $3, $4)
    ON CONFLICT (customer_id, provider_ref, terminal_ref) WHERE released_at IS NULL
    DO UPDATE SET max_failures = EXCLUDED.max_failures
    RETURNING id, provider_ref, terminal_ref, bind_seq, bound_at, last_used_at, consecutive_failures
    """,
    case query_rows(Conn, Query, [CustomerID, ProviderRef, TerminalRef, MaxFailures]) of
        {ok, [{AffinityID, ProviderRefOut, TerminalRefOut, BindSeq, BoundAt, LastUsedAt, Failures}]} ->
            Row = {ProviderRefOut, TerminalRefOut, BindSeq, BoundAt, LastUsedAt, Failures},
            {row_to_affinity(Row), AffinityID};
        {ok, []} ->
            rollback(failed_to_bind);
        {error, Reason} ->
            rollback(Reason)
    end.

%% Moves the operation from pending, or from an unknown status of a row added before
%% statuses were kept, to its final status
settle_status(Conn, {payment, #{invoice_id := InvoiceID, payment_id := PaymentID}}, Status) ->
    Query = """
    UPDATE payment_ref
    SET status = $3
    WHERE invoice_id = $1
      AND payment_id = $2
      AND (status IS NULL OR status = 'pending')
    RETURNING id
    """,
    settled(query_rows(Conn, Query, [InvoiceID, PaymentID, atom_to_binary(Status)]), payment_ref_id);
settle_status(Conn, {withdrawal, WithdrawalID}, Status) ->
    Query = """
    UPDATE withdrawal_ref
    SET status = $2
    WHERE withdrawal_id = $1
      AND (status IS NULL OR status = 'pending')
    RETURNING id
    """,
    settled(query_rows(Conn, Query, [WithdrawalID, atom_to_binary(Status)]), withdrawal_ref_id).

settled({ok, [{OperationID}]}, Column) -> {ok, {Column, OperationID}};
settled({ok, []}, _Column) -> ignored;
settled({error, Reason}, _Column) -> rollback(Reason).

list_attempts(Conn, {Column, OperationID}) ->
    Query = <<
        "SELECT attempt, terminal_affinity_id FROM operation_attempt WHERE ",
        (operation_column(Column))/binary,
        " = $1::uuid ORDER BY attempt"
    >>,
    case query_rows(Conn, Query, [OperationID]) of
        {ok, Rows} -> Rows;
        {error, Reason} -> rollback(Reason)
    end.

settle_attempts(_Conn, [], _Status, _At) ->
    ok;
settle_attempts(Conn, [{_Attempt, AffinityID}], succeeded, At) ->
    settle_affinity(Conn, AffinityID, {succeeded, At});
settle_attempts(Conn, [{_Attempt, AffinityID} | Rest], Status, At) ->
    ok = settle_affinity(Conn, AffinityID, failed),
    settle_attempts(Conn, Rest, Status, At).

%% An affinity released since the attempt, by an operator, by expiry or by failures, is
%% left alone: a new binding to the terminal starts its own count
settle_affinity(_Conn, null, _Outcome) ->
    ok;
settle_affinity(Conn, AffinityID, {succeeded, At}) ->
    Query = """
    UPDATE terminal_affinity
    SET consecutive_failures = 0,
        last_used_at = GREATEST(last_used_at, LEAST($2::text::timestamptz, NOW()))
    WHERE id = $1::uuid
      AND released_at IS NULL
    """,
    run_release(Conn, Query, [AffinityID, At]);
settle_affinity(Conn, AffinityID, failed) ->
    Query = """
    UPDATE terminal_affinity
    SET consecutive_failures = consecutive_failures + 1,
        released_at = CASE WHEN consecutive_failures + 1 >= max_failures THEN NOW() END,
        released_reason = CASE WHEN consecutive_failures + 1 >= max_failures THEN 'max_failures' END
    WHERE id = $1::uuid
      AND released_at IS NULL
    """,
    run_release(Conn, Query, [AffinityID]).

link_payment(Conn, PaymentRefID, AffinityID) ->
    Query = """
    UPDATE payment_ref
    SET terminal_affinity_id = $2::uuid
    WHERE id = $1::uuid
    """,
    case epg_pool:query(Conn, Query, [PaymentRefID, AffinityID]) of
        {ok, _} -> ok;
        {error, Reason} -> rollback(Reason)
    end.

release_expired(_Conn, _CustomerID, _ProviderRef, _TerminalRef, undefined) ->
    ok;
release_expired(Conn, CustomerID, ProviderRef, TerminalRef, {deadline, Deadline}) ->
    Query = """
    UPDATE terminal_affinity
    SET released_at = NOW(), released_reason = 'expired'
    WHERE customer_id = $1::uuid
      AND provider_ref = $2
      AND terminal_ref = $3
      AND released_at IS NULL
      AND $4::text::timestamptz <= NOW()
    """,
    run_release(Conn, Query, [CustomerID, ProviderRef, TerminalRef, Deadline]);
release_expired(Conn, CustomerID, ProviderRef, TerminalRef, {Base, Timeout}) ->
    Query = """
    UPDATE terminal_affinity
    SET released_at = NOW(), released_reason = 'expired'
    WHERE customer_id = $1::uuid
      AND provider_ref = $2
      AND terminal_ref = $3
      AND released_at IS NULL
      AND (CASE $5::text WHEN 'since_bound' THEN bound_at ELSE last_used_at END)
          <= NOW() - $4::int * interval '1 second'
    """,
    run_release(Conn, Query, [CustomerID, ProviderRef, TerminalRef, Timeout, atom_to_binary(Base, utf8)]).

run_release(Conn, Query, Params) ->
    case epg_pool:query(Conn, Query, Params) of
        {ok, _} -> ok;
        {error, Reason} -> rollback(Reason)
    end.

upsert(Conn, CustomerID, ProviderRef, TerminalRef) ->
    %% ON CONFLICT predicate is literally the predicate of idx_terminal_affinity_unique.
    %% NOW() is the transaction start, so GREATEST keeps a slower concurrent bind from moving
    %% last_used_at backwards
    Query = """
    INSERT INTO terminal_affinity (customer_id, provider_ref, terminal_ref)
    VALUES ($1::uuid, $2, $3)
    ON CONFLICT (customer_id, provider_ref, terminal_ref) WHERE released_at IS NULL
    DO UPDATE SET last_used_at = GREATEST(terminal_affinity.last_used_at, NOW())
    RETURNING id, provider_ref, terminal_ref, bind_seq, bound_at, last_used_at, consecutive_failures
    """,
    case query_rows(Conn, Query, [CustomerID, ProviderRef, TerminalRef]) of
        {ok, [{AffinityID, ProviderRefOut, TerminalRefOut, BindSeq, BoundAt, LastUsedAt, Failures}]} ->
            Row = {ProviderRefOut, TerminalRefOut, BindSeq, BoundAt, LastUsedAt, Failures},
            {row_to_affinity(Row), AffinityID};
        {ok, []} ->
            rollback(failed_to_bind);
        {error, Reason} ->
            rollback(Reason)
    end.

%% Only a raised exception rolls the transaction back; a plain {error, _} return
%% would be committed by epgsql:with_transaction/3.
-spec rollback(term()) -> no_return().
rollback(Reason) ->
    erlang:error({?MODULE, Reason}).

row_to_affinity({ProviderRef, TerminalRef, BindSeq, BoundAt, LastUsedAt, Failures}) ->
    #{
        provider_ref => ProviderRef,
        terminal_ref => TerminalRef,
        bind_seq => BindSeq,
        bound_at => BoundAt,
        last_used_at => LastUsedAt,
        consecutive_failures => Failures
    }.

query_rows(PoolOrConn, Query, Params) ->
    case epg_pool:query(PoolOrConn, Query, Params) of
        {ok, _, _, Rows} -> {ok, Rows};
        {ok, _, Rows} -> {ok, Rows};
        {error, Reason} -> {error, Reason}
    end.
