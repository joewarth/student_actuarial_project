-- One row per policy term; driver history is measured at policy inception.
-- Aggregate history before summarizing drivers to avoid counting drivers
-- more than once when they have multiple historical events.
WITH selected_terms AS (
    SELECT policy_id, effective_date
    FROM policy_terms
    WHERE policy_year BETWEEN :first_policy_year AND :last_policy_year
      AND expiration_date <= :loss_evaluation_date
),
driver_events AS (
    SELECT
        h.policy_id,
        h.driver_id,
        SUM(CASE WHEN h.event_type = 'at_fault_accident' THEN 1 ELSE 0 END)
            AS at_fault_accidents_3yr,
        SUM(CASE WHEN h.event_type = 'minor_violation' THEN 1 ELSE 0 END)
            AS minor_violations_3yr,
        SUM(CASE WHEN h.event_type = 'major_violation' THEN 1 ELSE 0 END)
            AS major_violations_3yr
    FROM driver_history h
    JOIN selected_terms p
        ON p.policy_id = h.policy_id
    WHERE h.event_date >= DATE(p.effective_date, '-3 years')
      AND h.event_date < p.effective_date
    GROUP BY h.policy_id, h.driver_id
),
driver_detail AS (
    SELECT
        d.policy_id,
        d.driver_id,
        d.driver_age,
        d.marital_status,
        COALESCE(h.at_fault_accidents_3yr, 0) AS at_fault_accidents_3yr,
        COALESCE(h.minor_violations_3yr, 0) AS minor_violations_3yr,
        COALESCE(h.major_violations_3yr, 0) AS major_violations_3yr
    FROM drivers d
    JOIN selected_terms p
        ON p.policy_id = d.policy_id
    LEFT JOIN driver_events h
        ON h.policy_id = d.policy_id
       AND h.driver_id = d.driver_id
)
SELECT
    policy_id,
    COUNT(*) AS driver_count,
    AVG(driver_age) AS avg_driver_age,
    SUM(at_fault_accidents_3yr) AS at_fault_accidents_3yr,
    SUM(minor_violations_3yr) AS minor_violations_3yr,
    SUM(major_violations_3yr) AS major_violations_3yr,
    CASE
        WHEN MAX(CASE WHEN LOWER(TRIM(marital_status)) = 'married'
                      THEN 1 ELSE 0 END) = 1 THEN 1
        WHEN COUNT(marital_status) < COUNT(*) THEN NULL
        ELSE 0
    END AS any_married_ind
FROM driver_detail
GROUP BY policy_id;
