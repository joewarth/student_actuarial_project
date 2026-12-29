-- Additional policy-level driver characteristics derived from student data.
WITH selected_terms AS (
    SELECT policy_id, effective_date
    FROM policy_terms
    WHERE policy_year BETWEEN :first_policy_year AND :last_policy_year
      AND expiration_date <= :loss_evaluation_date
),
driver_events AS (
    SELECT h.policy_id, h.driver_id,
           SUM(h.event_type = 'at_fault_accident') AS accidents,
           SUM(h.event_type = 'minor_violation') AS minor,
           SUM(h.event_type = 'major_violation') AS major
    FROM driver_history h
    JOIN selected_terms p ON h.policy_id = p.policy_id
    WHERE h.event_date >= DATE(p.effective_date, '-3 years')
      AND h.event_date < p.effective_date
    GROUP BY h.policy_id, h.driver_id
),
driver_detail AS (
    SELECT d.policy_id, d.driver_id, d.driver_age, d.marital_status,
           COALESCE(h.accidents, 0) AS accidents,
           COALESCE(h.minor, 0) AS minor,
           COALESCE(h.major, 0) AS major
    FROM drivers d
    JOIN selected_terms p ON d.policy_id = p.policy_id
    LEFT JOIN driver_events h
      ON d.policy_id = h.policy_id AND d.driver_id = h.driver_id
)
SELECT policy_id,
       MIN(driver_age) AS min_driver_age,
       MAX(driver_age) AS max_driver_age,
       AVG(1.0 * driver_age * driver_age) AS mean_squared_driver_age,
       AVG(driver_age < 25) AS share_drivers_under25,
       AVG(driver_age >= 70) AS share_drivers_70plus,
       AVG(LOWER(TRIM(marital_status)) = 'married') AS share_known_married,
       AVG(marital_status IS NULL) AS share_marital_missing,
       MAX(accidents) AS max_driver_accidents,
       MAX(minor) AS max_driver_minor_violations,
       MAX(major) AS max_driver_major_violations,
       SUM(accidents > 0) AS drivers_with_accidents,
       SUM(minor > 0) AS drivers_with_minor_violations,
       SUM(major > 0) AS drivers_with_major_violations
FROM driver_detail
GROUP BY policy_id;
