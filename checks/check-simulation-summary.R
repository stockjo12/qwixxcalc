#Run this script from the qwixxcalc package folder with:
#Rscript check-simulation-summary.R

source(file.path("R", "simulation_summary.R"))

results <- character()
log_lines <- character()

record_result <- function(line) {
  cat(line, "\n")
  log_lines <<- c(log_lines, line)
}

run_check <- function(label, test_function) {
  result <- tryCatch(
    {
      test_function()
      NULL
    },
    error = function(error) error
  )

  if (is.null(result)) {
    record_result(paste("PASS:", label))
    results[label] <<- "PASS"
  } else {
    record_result(paste("FAIL:", label, "-", conditionMessage(result)))
    results[label] <<- "FAIL"
  }
}

expect_true <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
}

run_check("The summary reports paired mean, MCSE, and a t interval", function() {
  differences <- c(-2, 0, 2, 4)
  summary <- summarize_comparison(differences)
  expected_mean <- 1
  expected_sd <- sqrt(20 / 3)
  expected_mcse <- expected_sd / 2
  critical_value <- stats::qt(0.975, df = 3)

  expect_true(
    nrow(summary) == 1L &&
      summary$n_games == 4L &&
      abs(summary$mean_score_difference - expected_mean) < 1e-12 &&
      abs(summary$sd_score_difference - expected_sd) < 1e-12 &&
      abs(summary$mcse - expected_mcse) < 1e-12 &&
      abs(summary$interval_lower_95 - (expected_mean - critical_value * expected_mcse)) < 1e-12 &&
      abs(summary$interval_upper_95 - (expected_mean + critical_value * expected_mcse)) < 1e-12,
    "The summary should use the sample standard deviation and t-based 95% interval."
  )
})

run_check("A constant score difference has zero MCSE", function() {
  summary <- summarize_comparison(rep(3, 5L))

  expect_true(
    summary$mean_score_difference == 3 &&
      summary$sd_score_difference == 0 &&
      summary$mcse == 0 &&
      summary$interval_lower_95 == 3 &&
      summary$interval_upper_95 == 3,
    "Identical paired differences should produce zero estimated uncertainty."
  )
})

run_check("Invalid score differences are rejected", function() {
  invalid_inputs <- list(3, c(1, NA_real_), c(1, Inf), c("1", "2"))
  rejected <- vapply(invalid_inputs, function(input) {
    inherits(tryCatch(
      summarize_comparison(input),
      error = function(error) error
    ), "error")
  }, logical(1))

  expect_true(
    all(rejected),
    "The summary should reject fewer than two values, missing values, non-finite values, and non-numeric inputs."
  )
})

summary_line <- paste(
  sum(results == "PASS"),
  "of",
  length(results),
  "checks passed."
)
record_result("")
record_result(summary_line)
# writeLines(log_lines, "check-simulation-summary-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
