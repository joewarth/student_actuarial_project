-- Accident-quarter paid loss and outstanding case reserves at the requested valuation.
-- Only claims reported and transactions recorded by the valuation are included.
WITH RECURSIVE
settings AS (
    SELECT :first_policy_year AS first_policy_year,
           :last_policy_year AS last_policy_year,
           :loss_evaluation_date AS loss_evaluation_date
),
selected_terms AS (
    SELECT p.policy_id, p.effective_date
    FROM policy_terms p
    CROSS JOIN settings s
    WHERE p.policy_year BETWEEN s.first_policy_year AND s.last_policy_year
),
scope AS (
    SELECT MIN(effective_date) AS first_effective_date FROM selected_terms
),
quarters (quarter_index, quarter_start) AS (
    SELECT 1, first_effective_date FROM scope WHERE first_effective_date IS NOT NULL
    UNION ALL
    SELECT quarter_index + 1, DATE(quarter_start, '+3 months')
    FROM quarters WHERE quarter_index < 12
),
reported_claims AS (
    SELECT c.claim_id,
           DATE(c.accident_date, 'start of year',
                printf('+%d months', 3 * ((CAST(strftime('%m', c.accident_date) AS INTEGER) - 1) / 3)))
               AS quarter_start
    FROM claims c
    JOIN selected_terms p ON c.policy_id = p.policy_id
    CROSS JOIN settings s
    WHERE c.accident_date <= s.loss_evaluation_date
      AND c.report_date <= s.loss_evaluation_date
),
quarter_amounts AS (
    SELECT c.quarter_start,
           SUM(CAST(ROUND(t.paid_loss_change * 100) AS INTEGER)) AS paid_cents,
           SUM(CAST(ROUND(t.case_reserve_change * 100) AS INTEGER)) AS outstanding_cents
    FROM reported_claims c
    JOIN claim_transactions t ON t.claim_id = c.claim_id
    CROSS JOIN settings s
    WHERE t.transaction_date <= s.loss_evaluation_date
    GROUP BY c.quarter_start
)
SELECT q.quarter_index,
       strftime('%Y', q.quarter_start) || ' Q' ||
          (1 + (CAST(strftime('%m', q.quarter_start) AS INTEGER) - 1) / 3)
              AS accident_quarter,
       s.loss_evaluation_date,
       COALESCE(a.paid_cents, 0) / 100.0 AS paid_loss,
       COALESCE(a.outstanding_cents, 0) / 100.0 AS outstanding_loss
FROM quarters q
CROSS JOIN settings s
LEFT JOIN quarter_amounts a ON a.quarter_start = q.quarter_start
ORDER BY q.quarter_index;
