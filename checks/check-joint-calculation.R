#Run this script from the qwixxcalc package folder with:
#Rscript check-joint-calculation.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "rank_moves.R"))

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

empty_scorecard <- function(locked_rows = character()) {
  list(
    marks = list(
      red = integer(),
      yellow = integer(),
      green = integer(),
      blue = integer()
    ),
    penalties = 0L,
    locked_rows = locked_rows
  )
}

run_check("Two-white-die sum probabilities are exact and sum to one", function() {
  probabilities <- two_dice_sum_probabilities()
  expected <- c(1:6, 5:1) / 36

  expect_true(
    all(probabilities$sum == 2:12) &&
      isTRUE(all.equal(probabilities$probability, expected)) &&
      abs(sum(probabilities$probability) - 1) < 1e-12,
    "The sums 2 through 12 should have the exact two-die probabilities."
  )
})

run_check("All six dice produce the complete equally weighted outcome set", function() {
  outcomes <- .qwixx_joint_dice_outcomes()
  expected_dice <- c("white1", "white2", "red", "yellow", "green", "blue")

  expect_true(
    nrow(outcomes) == 6^6 &&
      setequal(names(outcomes), c(expected_dice, "probability")) &&
      all(abs(outcomes$probability - 1 / 6^6) < 1e-15) &&
      abs(sum(outcomes$probability) - 1) < 1e-12,
    "There should be 6^6 equally likely outcomes when all dice are in play."
  )
})

run_check("Locked dice are absent from the outcome set", function() {
  outcomes <- .qwixx_joint_dice_outcomes(c("red", "yellow"))

  expect_true(
    nrow(outcomes) == 6^4 &&
      all(is.na(outcomes$red)) &&
      all(is.na(outcomes$yellow)) &&
      all(!is.na(outcomes$white1)) &&
      all(!is.na(outcomes$white2)) &&
      abs(sum(outcomes$probability) - 1) < 1e-12,
    "Two locked colored dice should be NA, leaving 6^4 equally likely outcomes."
  )
})

run_check("A non-active player chooses one best row for the white sum", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- c(2L, 3L, 4L)
  scorecard$marks$yellow <- c(2L, 3L, 4L, 5L)
  scorecard$marks$green <- c(12L, 11L, 10L, 9L, 8L)
  dice <- c(white1 = 3L, white2 = 3L, red = 1L, yellow = 2L, green = 3L, blue = 4L)

  gain <- .qwixx_best_future_turn_gain(scorecard, dice, active_player = FALSE)

  expect_true(
    identical(gain, 6),
    "For a white sum of 6, the helper should take the best single-row gain, not add gains across rows."
  )
})

run_check("An active turn evaluates its second action after the white mark", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- c(2L, 3L, 4L)
  scorecard$marks$yellow <- 2L
  scorecard$marks$green <- c(12L, 11L, 10L, 9L, 8L)
  scorecard$marks$blue <- c(12L, 11L, 10L, 9L, 8L, 7L, 6L)
  dice <- c(white1 = 1L, white2 = 2L, red = 3L, yellow = 4L, green = 5L, blue = 6L)

  gain <- .qwixx_best_future_turn_gain(scorecard, dice, active_player = TRUE)

  expect_true(
    identical(gain, 14),
    "The best pair is blue 3 for 8 points, followed by a green mark for 6."
  )
})

run_check("An active white-sum lock is followed by the best remaining-row action", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- c(2L, 4L, 6L, 8L, 10L)
  scorecard$marks$yellow <- c(2L, 4L, 6L, 8L, 10L)
  dice <- c(white1 = 6L, white2 = 6L, red = 6L, yellow = 6L, green = 1L, blue = 1L)

  gain <- .qwixx_best_future_turn_gain(scorecard, dice, active_player = TRUE)

  expect_true(
    identical(gain, 26),
    "The white sum can lock one row for 13 points, then the second action can lock the other for 13."
  )
})

run_check("Expected white-only turn gain matches the locked-row dice model", function() {
  scorecard <- empty_scorecard(c("red", "yellow"))
  gain <- .qwixx_expected_future_turn_gain(scorecard, active_player = FALSE)

  expect_true(
    abs(gain - 35 / 36) < 1e-12,
    "Only a white sum of 2 has no legal mark when the red and yellow rows are locked."
  )
})

run_check("Expected active-turn gain averages the joint dice outcomes", function() {
  locked_rows <- c("red", "yellow", "blue")
  scorecard <- empty_scorecard(locked_rows)
  outcomes <- .qwixx_joint_dice_outcomes(locked_rows)
  manual_expected_gain <- 0

  for (i in seq_len(nrow(outcomes))) {
    dice <- c(
      white1 = as.integer(outcomes$white1[[i]]),
      white2 = as.integer(outcomes$white2[[i]]),
      red = NA_integer_,
      yellow = NA_integer_,
      green = as.integer(outcomes$green[[i]]),
      blue = NA_integer_
    )
    manual_expected_gain <- manual_expected_gain +
      outcomes$probability[[i]] *
      .qwixx_best_future_turn_gain(scorecard, dice, active_player = TRUE)
  }

  expected_gain <- .qwixx_expected_future_turn_gain(
    scorecard,
    active_player = TRUE
  )

  expect_true(
    abs(expected_gain - manual_expected_gain) < 1e-12,
    "The active-turn expectation should average each joint dice outcome with its probability."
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
# writeLines(log_lines, "check-joint-calculation-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
