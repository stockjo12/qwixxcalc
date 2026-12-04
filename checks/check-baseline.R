#Run this script from the qwixxcalc package folder with:
#Rscript check-baseline.R
#The dice vector includes every die name; a locked row's die is NA_integer_.

source(file.path("R", "legal_moves.R"))
source(file.path("R", "strategy_baseline.R"))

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

open_red_yellow_scorecard <- function() {
  scorecard <- empty_scorecard()
  scorecard$locked_rows <- c("green", "blue")
  scorecard
}

red_yellow_dice <- function() {
  c(
    white1 = 2L,
    white2 = 3L,
    red = 1L,
    yellow = 2L,
    green = NA_integer_,
    blue = NA_integer_
  )
}

run_check("Fewer skipped spaces take priority over row mark count", function() {
  scorecard <- open_red_yellow_scorecard()
  scorecard$marks$red <- 4L
  scorecard$marks$yellow <- c(2L, 3L)

  move <- baseline_move(scorecard, red_yellow_dice(), FALSE)

  expect_true(
    is.data.frame(move) && nrow(move) == 1L &&
      move$color[[1L]] == "red" && move$number[[1L]] == 5L,
    "Red 5 should win: it skips zero spaces, while yellow 5 skips one."
  )
})

run_check("More existing row marks break a skip-count tie", function() {
  scorecard <- open_red_yellow_scorecard()
  scorecard$marks$red <- c(2L, 4L)
  scorecard$marks$yellow <- c(2L, 3L, 4L)

  move <- baseline_move(scorecard, red_yellow_dice(), FALSE)

  expect_true(
    is.data.frame(move) && nrow(move) == 1L &&
      move$color[[1L]] == "yellow" && move$number[[1L]] == 5L,
    "Both rows skip zero spaces, so yellow should win with more existing marks."
  )
})

run_check("Fixed color order breaks a remaining tie", function() {
  scorecard <- open_red_yellow_scorecard()
  scorecard$marks$red <- c(2L, 4L)
  scorecard$marks$yellow <- c(2L, 4L)

  move <- baseline_move(scorecard, red_yellow_dice(), FALSE)

  expect_true(
    is.data.frame(move) && nrow(move) == 1L &&
      move$color[[1L]] == "red" && move$number[[1L]] == 5L,
    "The tied moves should go to red because red comes before yellow."
  )
})

run_check("Skip counts work in decreasing rows", function() {
  scorecard <- empty_scorecard()
  scorecard$locked_rows <- c("red", "yellow")
  scorecard$marks$green <- c(12L, 8L)
  scorecard$marks$blue <- c(12L, 7L)
  dice <- c(
    white1 = 2L,
    white2 = 3L,
    red = NA_integer_,
    yellow = NA_integer_,
    green = 3L,
    blue = 4L
  )

  move <- baseline_move(scorecard, dice, FALSE)

  expect_true(
    is.data.frame(move) && nrow(move) == 1L &&
      move$color[[1L]] == "blue" && move$number[[1L]] == 5L,
    "Blue 5 should win because it skips one space; green 5 skips two."
  )
})

run_check("White and colored-die actions are chosen in turn order", function() {
  scorecard <- empty_scorecard()
  dice <- c(
    white1 = 2L,
    white2 = 3L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )

  first_move <- baseline_move(
    scorecard,
    dice,
    active_player = TRUE,
    action = "white_sum"
  )
  expect_true(
    first_move$action[[1L]] == "white_sum" &&
      first_move$color[[1L]] == "red" &&
      first_move$number[[1L]] == 5L,
    "The first action should select the white-dice sum and choose red 5."
  )

  updated_scorecard <- scorecard
  updated_scorecard$marks$red <- first_move$number[[1L]]
  second_move <- baseline_move(
    updated_scorecard,
    dice,
    active_player = TRUE,
    action = "white_plus_color"
  )

  expect_true(
    second_move$action[[1L]] == "white_plus_color" &&
      second_move$color[[1L]] == "yellow" &&
      second_move$number[[1L]] == 4L &&
      second_move$white_dice[[1L]] == "white1" &&
      second_move$colored_die[[1L]] == "yellow",
    "After red 5 is marked, the second action should choose yellow 4."
  )
})

run_check("No legal move returns an explicit pass for that action", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- 7L
  scorecard$marks$yellow <- 7L
  scorecard$marks$green <- 5L
  scorecard$marks$blue <- 5L
  dice <- c(
    white1 = 2L,
    white2 = 4L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )

  first_pass <- baseline_move(
    scorecard,
    dice,
    active_player = TRUE,
    action = "white_sum"
  )
  second_pass <- baseline_move(
    scorecard,
    dice,
    active_player = TRUE,
    action = "white_plus_color"
  )

  expect_true(
    first_pass$action[[1L]] == "pass" &&
      second_pass$action[[1L]] == "pass",
    "Both action stages should return pass when neither has a legal move."
  )
  expect_true(
    is.na(first_pass$color[[1L]]) &&
      is.na(first_pass$number[[1L]]) &&
      is.na(second_pass$color[[1L]]) &&
      is.na(second_pass$number[[1L]]),
    "A pass result should not name a row or number."
  )

  nonactive_personal_move <- baseline_move(
    empty_scorecard(),
    dice,
    active_player = FALSE,
    action = "white_plus_color"
  )
  expect_true(
    nonactive_personal_move$action[[1L]] == "pass",
    "A non-active player should pass the white-plus-color action."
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
# writeLines(log_lines, "check-baseline-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
