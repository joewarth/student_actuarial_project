-- Reported claim counts and incurred losses as of the selected valuation date.
-- Sum signed transaction changes, not reserve balances from later valuations.
WITH selected_terms AS (
    SELECT policy_id
    FROM policy_terms
    WHERE policy_year BETWEEN :first_policy_year AND :last_policy_year
      AND expiration_date <= :loss_evaluation_date
),
reported_claims AS (
    SELECT c.claim_id, c.policy_id, c.vehicle_id
    FROM claims c
    JOIN selected_terms p
        ON p.policy_id = c.policy_id
    WHERE c.report_date <= :loss_evaluation_date
      AND c.accident_date <= :loss_evaluation_date
),
claim_balances AS (
    SELECT
        c.claim_id,
        c.policy_id,
        c.vehicle_id,
        SUM(ROUND(t.paid_loss_change * 100)) AS paid_cents,
        SUM(ROUND(t.case_reserve_change * 100)) AS reserve_cents
    FROM reported_claims c
    JOIN claim_transactions t
        ON t.claim_id = c.claim_id
       AND t.transaction_date <= :loss_evaluation_date
    GROUP BY c.claim_id, c.policy_id, c.vehicle_id
)
SELECT
    policy_id,
    vehicle_id,
    COUNT(*) AS reported_claim_count,
    SUM(paid_cents) / 100.0 AS paid_loss,
    SUM(reserve_cents) / 100.0 AS outstanding_case_reserve,
    SUM(paid_cents + reserve_cents) / 100.0 AS reported_incurred_loss
FROM claim_balances
GROUP BY policy_id, vehicle_id;
