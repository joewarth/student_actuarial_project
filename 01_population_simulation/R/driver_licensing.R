# Shared licensing assumptions for driver eligibility and historical violations.
# Approximate probabilities informed by FHWA 2024 licensed-driver statistics:
# https://www.fhwa.dot.gov/policyinformation/statistics/2024/dl20.cfm

licensing_schedule <- data.frame(
  minimum_age = c(16:25, 75L, 80L, 85L),
  probability = c(0.25, 0.44, 0.60, 0.69, 0.75, 0.79, 0.81,
                  0.84, 0.87, 0.92, 0.91, 0.88, 0.71)
)

licensing_probability <- function(age) {
  c(0, licensing_schedule$probability)[findInterval(age, licensing_schedule$minimum_age) + 1L]
}
