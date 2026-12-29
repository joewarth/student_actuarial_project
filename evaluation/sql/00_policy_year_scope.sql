-- Confirm the selected historical years and available valuation dates.
WITH settings AS (
    SELECT
        :first_policy_year AS first_policy_year,
        :last_policy_year AS last_policy_year,
        :loss_evaluation_date AS loss_evaluation_date
),
database_scope AS (
    SELECT MAX(expiration_date) AS database_valuation_date
    FROM policy_terms
),
selected_years AS (
    SELECT
        p.policy_year,
        MIN(p.effective_date) AS first_effective_date,
        MAX(p.expiration_date) AS last_expiration_date,
        COUNT(*) AS policy_count
    FROM policy_terms p
    CROSS JOIN settings s
    WHERE p.policy_year BETWEEN s.first_policy_year AND s.last_policy_year
    GROUP BY p.policy_year
)
SELECT
    y.*,
    d.database_valuation_date,
    s.loss_evaluation_date
FROM selected_years y
CROSS JOIN database_scope d
CROSS JOIN settings s
ORDER BY y.policy_year;
