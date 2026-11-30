#Run this script from the qwixxcalc package folder with:
#Rscript check-future-penalty-probability.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))

run_checks <- function() {
  old_warn <- getOption("warn")
  options(warn = 2)
  on.exit(options(warn = old_warn), add = TRUE)

  all_locked_scorecard <- list(
    marks = list(
      red = integer(),
      yellow = integer(),
      green = integer(),
      blue = integer()
    ),
    penalties = 0L,
    locked_rows = c("red", "yellow", "green", "blue")
  )

  active_summary <- .qwixx_future_turn_summary(all_locked_scorecard, TRUE)
  inactive_summary <- .qwixx_future_turn_summary(all_locked_scorecard, FALSE)
  stopifnot(
    identical(active_summary$no_mark_probability, 1),
    identical(inactive_summary$no_mark_probability, 1)
  )
  cat("PASS: No-mark probabilities stay within [0, 1] when no move is possible\n")

  near_one <- .qwixx_expected_capped_penalties(
    1 + 2 * .Machine$double.eps,
    n_active_turns = 6L,
    remaining_boxes = 4L
  )
  at_zero <- .qwixx_expected_capped_penalties(
    0,
    n_active_turns = 6L,
    remaining_boxes = 4L
  )
  at_half <- .qwixx_expected_capped_penalties(
    0.5,
    n_active_turns = 1L,
    remaining_boxes = 4L
  )
  stopifnot(near_one == 4, at_zero == 0, at_half == 0.5)
  cat("PASS: Boundary probabilities produce finite expected penalty costs\n")

  invalid_probability_rejected <- tryCatch({
    .qwixx_expected_capped_penalties(
      1.01,
      n_active_turns = 6L,
      remaining_boxes = 4L
    )
    FALSE
  }, error = function(error) TRUE)
  stopifnot(invalid_probability_rejected)
  cat("PASS: Materially invalid probabilities are rejected\n")
  cat("\n3 of 3 checks passed.\n")
}

run_checks()

