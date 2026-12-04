#Run this script from the qwixxcalc package folder with:
#Rscript check-scoring.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "scoring.R"))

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

empty_scorecard <- function() {
  list(
    marks = list(
      red = integer(),
      yellow = integer(),
      green = integer(),
      blue = integer()
    ),
    penalties = 0L,
    locked_rows = character()
  )
}

run_check("An empty scorecard scores zero", function() {
  expect_true(
    score_scorecard(empty_scorecard()) == 0,
    "A scorecard with no marks or penalties should score zero."
  )
})

run_check("Row marks use triangular scoring", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- c(2L, 4L, 6L)
  scorecard$marks$yellow <- c(2L, 4L, 6L, 8L)
  scorecard$marks$green <- c(12L, 10L)

  #Red: 3 marks = 6 points; yellow: 4 = 10; green: 2 = 3.
  expect_true(
    score_scorecard(scorecard) == 19,
    "Three, four, and two marks should score 6 + 10 + 3 = 19 points."
  )
})

run_check("The lock bonus applies only to a player's own final mark", function() {
  player_who_locked <- empty_scorecard()
  player_who_locked$marks$red <- c(2L, 4L, 6L, 8L, 10L, 12L)
  player_who_locked$locked_rows <- "red"

  player_without_final_mark <- empty_scorecard()
  player_without_final_mark$marks$red <- c(2L, 4L)
  player_without_final_mark$locked_rows <- "red"

  expect_true(
    score_scorecard(player_who_locked) == 28,
    "Six red marks plus the lock cross should score 7 * 8 / 2 = 28."
  )
  expect_true(
    score_scorecard(player_without_final_mark) == 3,
    "A globally locked red row should not give this player a lock bonus."
  )
})

run_check("The lock bonus works for a descending row", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$green <- c(12L, 10L, 8L, 6L, 4L, 2L)
  scorecard$locked_rows <- "green"

  expect_true(
    score_scorecard(scorecard) == 28,
    "Six green marks plus the green lock cross should score 28 points."
  )
})

run_check("Penalties subtract five points each", function() {
  one_penalty <- empty_scorecard()
  one_penalty$marks$red <- c(2L, 4L, 6L)
  one_penalty$penalties <- 1L

  four_penalties <- empty_scorecard()
  four_penalties$penalties <- 4L

  expect_true(
    score_scorecard(one_penalty) == 1,
    "Three red marks score 6, and one penalty reduces the score to 1."
  )
  expect_true(
    score_scorecard(four_penalties) == -20,
    "Four penalties with no marks should score -20."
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
# writeLines(log_lines, "check-scoring-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
