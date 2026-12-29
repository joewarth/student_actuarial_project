-- Quarterly earned exposure and cumulative reported claim counts.
-- Only reporting dates known at the requested valuation are included.
WITH RECURSIVE
settings AS (
    SELECT :first_policy_year AS first_policy_year,
           :last_policy_year AS last_policy_year,
           :loss_evaluation_date AS loss_evaluation_date
),
selected_terms AS (
    SELECT p.policy_id, p.effective_date, p.expiration_date
    FROM policy_terms p
    CROSS JOIN settings s
    WHERE p.policy_year BETWEEN s.first_policy_year AND s.last_policy_year
),
scope AS (
    SELECT MIN(effective_date) AS first_effective_date
    FROM selected_terms
),
accident_quarters (quarter_index, quarter_start) AS (
    SELECT 1, first_effective_date FROM scope
    UNION ALL
    SELECT quarter_index + 1, DATE(quarter_start, '+3 months')
    FROM accident_quarters WHERE quarter_index < 12
),
quarters AS (
    SELECT quarter_index, quarter_start,
           DATE(quarter_start, '+3 months', '-1 day') AS quarter_end
    FROM accident_quarters
),
development_ages (development_months) AS (
    SELECT 3
    UNION ALL
    SELECT development_months + 3 FROM development_ages
    WHERE development_months < 36
),
valuation_grid AS (
    SELECT q.quarter_index, q.quarter_start, a.development_months,
           DATE(q.quarter_start, printf('+%d months', a.development_months), '-1 day')
               AS maturity_valuation_date
    FROM quarters q CROSS JOIN development_ages a
),
selected_vehicles AS (
    SELECT v.policy_id, v.vehicle_id, v.coverage_effective_date,
           v.coverage_expiration_date, v.earned_exposure,
           JULIANDAY(p.expiration_date) - JULIANDAY(p.effective_date) + 1
               AS annual_term_days
    FROM selected_terms p
    JOIN vehicles v ON p.policy_id = v.policy_id
),
quarter_exposures AS (
    SELECT q.quarter_index,
           COALESCE(SUM(
              (JULIANDAY(MIN(v.coverage_expiration_date, q.quarter_end)) -
               JULIANDAY(MAX(v.coverage_effective_date, q.quarter_start)) + 1)
              / v.annual_term_days
           ), 0) AS earned_car_years
    FROM quarters q
    LEFT JOIN selected_vehicles v
      ON v.coverage_effective_date <= q.quarter_end
     AND v.coverage_expiration_date >= q.quarter_start
    GROUP BY q.quarter_index
),
reported_claims AS (
    SELECT c.claim_id, c.accident_date, c.report_date
    FROM claims c
    JOIN selected_terms p ON c.policy_id = p.policy_id
    CROSS JOIN settings s
    WHERE c.accident_date <= s.loss_evaluation_date
      AND c.report_date <= s.loss_evaluation_date
),
daily_reports AS (
    SELECT q.quarter_index, c.report_date, COUNT(*) AS claims_reported
    FROM quarters q
    JOIN reported_claims c ON c.accident_date BETWEEN q.quarter_start AND q.quarter_end
    GROUP BY q.quarter_index, c.report_date
),
count_triangle AS (
    SELECT g.quarter_index, g.quarter_start, g.development_months,
           CASE WHEN g.maturity_valuation_date <= s.loss_evaluation_date
                THEN COALESCE(SUM(r.claims_reported), 0)
                ELSE NULL END AS cumulative_reported_claims
    FROM valuation_grid g CROSS JOIN settings s
    LEFT JOIN daily_reports r
      ON r.quarter_index = g.quarter_index
     AND r.report_date <= g.maturity_valuation_date
     AND g.maturity_valuation_date <= s.loss_evaluation_date
    GROUP BY g.quarter_index, g.quarter_start, g.development_months,
             g.maturity_valuation_date, s.loss_evaluation_date
),
exposure_control AS (
    SELECT SUM(earned_exposure) AS total_earned_exposure FROM selected_vehicles
),
claim_control AS (
    SELECT COUNT(*) AS total_reported_claims FROM reported_claims
)
SELECT t.quarter_index,
       strftime('%Y', t.quarter_start) || ' Q' ||
          (1 + (CAST(strftime('%m', t.quarter_start) AS INTEGER) - 1) / 3)
              AS accident_quarter,
       s.loss_evaluation_date,
       e.earned_car_years,
       t.development_months,
       t.cumulative_reported_claims,
       ec.total_earned_exposure,
       cc.total_reported_claims
FROM count_triangle t
JOIN quarter_exposures e ON e.quarter_index = t.quarter_index
CROSS JOIN settings s CROSS JOIN exposure_control ec CROSS JOIN claim_control cc
ORDER BY t.quarter_index, t.development_months;
