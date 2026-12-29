-- One row per vehicle on a prospective annual policy term.
-- Identical rating characteristics to 01_vehicle_policy.sql, but without
-- realized coverage dates, earned exposure, or any loss information.
-- The date parameter is a scheduled term-end bound, not a loss valuation.
WITH selected_terms AS (
    SELECT *
    FROM policy_terms
    WHERE policy_year BETWEEN :first_policy_year AND :last_policy_year
      AND expiration_date <= :loss_evaluation_date
)
SELECT
    p.account_id,
    p.policy_id,
    v.vehicle_id,
    p.policy_year,
    p.effective_date,
    p.expiration_date,
    p.credit_score,
    p.payment_plan,
    p.autopay_ind,
    p.multi_policy_ind,
    p.bi_limit_per_person,
    p.bi_limit_per_accident,
    p.pd_limit,
    v.vehicle_age,
    v.vehicle_value,
    v.body_type,
    v.annual_mileage,
    v.vehicle_use,
    v.performance_class,
    v.safety_class,
    v.zip_code,
    v.full_coverage_ind
FROM selected_terms p
JOIN vehicles v
    ON p.policy_id = v.policy_id;
