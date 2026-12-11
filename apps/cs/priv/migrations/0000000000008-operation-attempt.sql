-- Final status of an operation: pending when it is added, succeeded or failed once its
-- events in Kafka say so. The default applies to new rows only, so rows added before
-- this column keep NULL: their status is unknown.
ALTER TABLE payment_ref ADD COLUMN IF NOT EXISTS status TEXT;
ALTER TABLE payment_ref ALTER COLUMN status SET DEFAULT 'pending';
ALTER TABLE withdrawal_ref ADD COLUMN IF NOT EXISTS status TEXT;
ALTER TABLE withdrawal_ref ALTER COLUMN status SET DEFAULT 'pending';

-- Failed attempts in a row through the terminal; a successful one resets the count.
-- max_failures comes with the latest attempt recorded through the affinity: once the count
-- reaches it, the affinity is released. NULL means failures never release it.
ALTER TABLE terminal_affinity ADD COLUMN IF NOT EXISTS consecutive_failures INT NOT NULL DEFAULT 0;
ALTER TABLE terminal_affinity ADD COLUMN IF NOT EXISTS max_failures INT;

-- Routing attempts of an operation, one row per attempt whose session was started.
-- An attempt routed but never started is not recorded, so the numbers may have gaps.
CREATE TABLE IF NOT EXISTS operation_attempt (
    id UUID PRIMARY KEY DEFAULT gen_random_uuid(),
    payment_ref_id UUID REFERENCES payment_ref(id),
    withdrawal_ref_id UUID REFERENCES withdrawal_ref(id),
    attempt INT NOT NULL,
    provider_ref TEXT NOT NULL,
    terminal_ref TEXT NOT NULL,
    -- the affinity the attempt went through; NULL when the candidate had no affinity setting
    terminal_affinity_id UUID REFERENCES terminal_affinity(id),
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    CHECK ((payment_ref_id IS NULL) <> (withdrawal_ref_id IS NULL))
);

-- (operation, attempt) is the idempotency key of RecordAttempt
CREATE UNIQUE INDEX IF NOT EXISTS idx_operation_attempt_payment
    ON operation_attempt(payment_ref_id, attempt)
    WHERE payment_ref_id IS NOT NULL;

CREATE UNIQUE INDEX IF NOT EXISTS idx_operation_attempt_withdrawal
    ON operation_attempt(withdrawal_ref_id, attempt)
    WHERE withdrawal_ref_id IS NOT NULL;
