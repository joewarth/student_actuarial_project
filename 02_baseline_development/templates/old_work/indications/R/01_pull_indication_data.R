# Export the three historical loss exhibits. Run from old_work or new_work.
library(DBI)
library(RSQLite)

# Update these three settings for the next annual indication.
first_policy_year <- 1L
last_policy_year <- 3L
loss_evaluation_date <- "2024-12-31"
database_path <- getOption("course.history_database", "../data/history.sqlite")
output_dir <- "indications/output"

params <- list(first_policy_year = first_policy_year,
               last_policy_year = last_policy_year,
               loss_evaluation_date = loss_evaluation_date)
stopifnot(last_policy_year - first_policy_year == 2L, file.exists(database_path))

# Pull loss development, count development/exposure and paid/outstanding.
con <- dbConnect(SQLite(), database_path, flags = SQLITE_RO)
query <- function(filename) {
  sql <- paste(readLines(file.path("indications/sql", filename)), collapse = "\n")
  dbGetQuery(con, sql, params = params)
}
loss <- query("01_incurred_loss_triangle.sql")
count <- query("02_claim_count_triangle.sql")
valuation <- query("03_loss_valuation_summary.sql")
dbDisconnect(con)

# Convert the quarterly SQL results to the workbook's triangle layout.
ages <- seq(3, 36, 3)
quarters <- loss$accident_quarter[match(1:12, loss$quarter_index)]
observed <- outer(1:12, 1:12, "+") <= 13
triangle <- function(data, field) {
  result <- matrix(NA_real_, 12, 12)
  result[cbind(data$quarter_index, match(data$development_months, ages))] <- data[[field]]
  stopifnot(nrow(data) == 144, all(is.finite(result[observed])),
            all(is.na(result[!observed])))
  result
}
loss_triangle <- triangle(loss, "cumulative_incurred_loss")
count_triangle <- triangle(count, "cumulative_reported_claims")
exposure <- count$earned_car_years[match(1:12, count$quarter_index)]
diagonal <- loss_triangle[cbind(1:12, 12:1)]
stopifnot(length(quarters) == 12, !anyNA(quarters),
          all(loss$last_expiration_date == loss_evaluation_date),
          all(loss$database_valuation_date >= loss_evaluation_date),
          all(valuation$accident_quarter == quarters),
          all(abs(valuation$paid_loss + valuation$outstanding_loss - diagonal) < .005))

labels <- data.frame("Accident quarter" = quarters,
                     "Valuation date" = loss_evaluation_date, check.names = FALSE)
colnames(loss_triangle) <- colnames(count_triangle) <- paste(ages, "mo")
loss_exhibit <- cbind(labels, loss_triangle)
count_exhibit <- cbind(labels, "Earned car-years" = exposure, count_triangle)
valuation_exhibit <- cbind(labels, "Paid loss" = valuation$paid_loss,
                          "Outstanding loss" = valuation$outstanding_loss)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(loss_exhibit, file.path(output_dir, "incurred_loss_triangle.csv"), row.names = FALSE, na = "")
write.csv(count_exhibit, file.path(output_dir, "claim_count_triangle.csv"), row.names = FALSE, na = "")
write.csv(valuation_exhibit, file.path(output_dir, "loss_valuation_summary.csv"), row.names = FALSE, na = "")

message("Paste values into the Data tab (including CSV headers):")
message("  incurred_loss_triangle.csv -> A5:N17")
message("  claim_count_triangle.csv -> A23:O35")
message("  loss_valuation_summary.csv -> A40:D52")
message("Review the loss development and trend selections, recalculate and save.")
