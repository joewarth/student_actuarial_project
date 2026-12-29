-- Only earlier COMPLETED terms and reported claim transactions known at the
-- new term's inception. This query is always run against history.sqlite.
WITH prior_vehicle_terms AS (
    SELECT p.account_id, v.policy_id, v.vehicle_id, v.earned_exposure
    FROM policy_terms p
    JOIN vehicles v ON v.policy_id = p.policy_id
    WHERE p.expiration_date < :inception_date
),
prior_claims AS (
    SELECT c.claim_id, c.policy_id, c.vehicle_id
    FROM claims c
    JOIN prior_vehicle_terms v
      ON c.policy_id = v.policy_id AND c.vehicle_id = v.vehicle_id
    WHERE c.accident_date < :inception_date
      AND c.report_date < :inception_date
),
claim_balances AS (
    SELECT c.claim_id, c.policy_id, c.vehicle_id,
           SUM(CAST(ROUND(t.paid_loss_change * 100) AS INTEGER) +
               CAST(ROUND(t.case_reserve_change * 100) AS INTEGER)) AS incurred_cents
    FROM prior_claims c
    JOIN claim_transactions t
      ON c.claim_id = t.claim_id
     AND t.transaction_date < :inception_date
    GROUP BY c.claim_id, c.policy_id, c.vehicle_id
),
vehicle_losses AS (
    SELECT policy_id, vehicle_id, COUNT(*) AS prior_claims,
           SUM(incurred_cents) / 100.0 AS prior_incurred
    FROM claim_balances
    GROUP BY policy_id, vehicle_id
)
SELECT v.account_id, v.policy_id, v.vehicle_id, v.earned_exposure,
       COALESCE(l.prior_claims, 0) AS prior_claims,
       COALESCE(l.prior_incurred, 0.0) AS prior_incurred
FROM prior_vehicle_terms v
LEFT JOIN vehicle_losses l
  ON v.policy_id = l.policy_id AND v.vehicle_id = l.vehicle_id;
