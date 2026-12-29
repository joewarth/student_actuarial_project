-- Quarterly accident-period incurred loss development triangle.
-- Incurred = cumulative paid loss + outstanding case reserve.
-- All transactions must have occurred at or before the applicable valuation.
WITH RECURSIVE
settings AS (
    SELECT :first_policy_year AS first_policy_year,
           :last_policy_year AS last_policy_year,
           :loss_evaluation_date AS loss_evaluation_date
),
selected_terms AS (
    SELECT p.policy_id, p.policy_year, p.effective_date, p.expiration_date
    FROM policy_terms p
    CROSS JOIN settings s
    WHERE p.policy_year BETWEEN s.first_policy_year AND s.last_policy_year
),
scope AS (
    SELECT COUNT(DISTINCT policy_year) AS selected_year_count,
           MIN(policy_year) AS first_selected_year,
           MAX(policy_year) AS last_selected_year,
           MIN(effective_date) AS first_effective_date,
           MAX(expiration_date) AS last_expiration_date
    FROM selected_terms
),
database_scope AS (
    SELECT MAX(expiration_date) AS database_valuation_date
    FROM policy_terms
),
accident_quarters (quarter_index, quarter_start) AS (
    SELECT 1, first_effective_date
    FROM scope
    WHERE selected_year_count > 0

    UNION ALL

    SELECT quarter_index + 1, DATE(quarter_start, '+3 months')
    FROM accident_quarters
    WHERE quarter_index < 12
),
development_ages (development_months) AS (
    SELECT 3

    UNION ALL

    SELECT development_months + 3
    FROM development_ages
    WHERE development_months < 36
),
valuation_grid AS (
    SELECT
        q.quarter_index,
        q.quarter_start,
        a.development_months,
        DATE(q.quarter_start, printf('+%d months', a.development_months), '-1 day')
            AS maturity_valuation_date
    FROM accident_quarters q
    CROSS JOIN development_ages a
),
reported_claims AS (
    SELECT
        c.claim_id,
        DATE(c.accident_date, 'start of year',
             printf('+%d months', 3 * ((CAST(strftime('%m', c.accident_date) AS INTEGER) - 1) / 3)))
            AS quarter_start
    FROM claims c
    JOIN selected_terms p
        ON p.policy_id = c.policy_id
    CROSS JOIN settings s
    WHERE c.accident_date <= s.loss_evaluation_date
      AND c.report_date <= s.loss_evaluation_date
),
daily_incurred_changes AS (
    -- Aggregate signed changes before building the development grid.
    -- Integer cents avoid unnecessary floating-point summation error.
    SELECT
        c.quarter_start,
        t.transaction_date,
        SUM(CAST(ROUND(t.paid_loss_change * 100) AS INTEGER)
            + CAST(ROUND(t.case_reserve_change * 100) AS INTEGER)) AS incurred_change_cents
    FROM reported_claims c
    JOIN claim_transactions t
        ON t.claim_id = c.claim_id
    CROSS JOIN settings s
    WHERE t.transaction_date <= s.loss_evaluation_date
    GROUP BY c.quarter_start, t.transaction_date
),
triangle_values AS (
    SELECT
        g.quarter_index,
        g.quarter_start,
        g.development_months,
        g.maturity_valuation_date,
        CASE
            WHEN g.maturity_valuation_date <= s.loss_evaluation_date
            THEN COALESCE(SUM(d.incurred_change_cents), 0) / 100.0
            ELSE NULL
        END AS cumulative_incurred_loss
    FROM valuation_grid g
    CROSS JOIN settings s
    LEFT JOIN daily_incurred_changes d
        ON d.quarter_start = g.quarter_start
       AND d.transaction_date <= g.maturity_valuation_date
       AND g.maturity_valuation_date <= s.loss_evaluation_date
    GROUP BY g.quarter_index, g.quarter_start, g.development_months,
             g.maturity_valuation_date, s.loss_evaluation_date
),
valuation_total AS (
    -- Independent control: sum all observed transaction changes for the
    -- selected experience period up to the chosen loss evaluation date.
    SELECT COALESCE(SUM(incurred_change_cents), 0) / 100.0 AS valuation_incurred_loss
    FROM daily_incurred_changes
)
SELECT
    t.quarter_index,
    t.quarter_start,
    strftime('%Y', t.quarter_start) || ' Q' ||
        (1 + (CAST(strftime('%m', t.quarter_start) AS INTEGER) - 1) / 3) AS accident_quarter,
    t.development_months,
    t.maturity_valuation_date,
    t.cumulative_incurred_loss,
    s.loss_evaluation_date,
    sc.selected_year_count,
    sc.first_selected_year,
    sc.last_selected_year,
    sc.first_effective_date,
    sc.last_expiration_date,
    ds.database_valuation_date,
    v.valuation_incurred_loss
FROM triangle_values t
CROSS JOIN settings s
CROSS JOIN scope sc
CROSS JOIN database_scope ds
CROSS JOIN valuation_total v
ORDER BY t.quarter_index, t.development_months;
