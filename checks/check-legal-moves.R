#Run this script from the qwixxcalc package folder with:
#source("check-legal-moves.R")
#The dice vector includes every die name; a locked row's die is NA_integer_.

source(file.path("R", "legal_moves.R"))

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

run_check("Active and inactive player actions", function() {
  scorecard <- empty_scorecard()
  dice <- c(
    white1 = 2L,
    white2 = 3L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )

  inactive_moves <- enumerate_legal_moves(scorecard, dice, FALSE)
  active_moves <- enumerate_legal_moves(scorecard, dice, TRUE)

  expect_true(
    nrow(inactive_moves) == 4L && all(inactive_moves$action == "white_sum"),
    "An inactive player should have four white-sum moves only."
  )
  expect_true(
    sum(active_moves$action == "white_sum") == 4L &&
      sum(active_moves$action == "white_plus_color") == 8L,
    "An active player should have four white-sum and eight white-plus-color moves."
  )

  personal_moves <- active_moves[
    active_moves$action == "white_plus_color",
    ,
    drop = FALSE
  ]
  moves_use_matching_die <- vapply(seq_len(nrow(personal_moves)), function(i) {
    color <- personal_moves$color[[i]]
    white_die <- personal_moves$white_dice[[i]]
    colored_die <- personal_moves$colored_die[[i]]
    color == colored_die &&
      personal_moves$number[[i]] == dice[[white_die]] + dice[[colored_die]]
  }, logical(1))

  expect_true(
    all(moves_use_matching_die),
    "Each white-plus-color move should use the matching row and the correct sum."
  )
})

run_check("Skipped numbers and increasing/decreasing row order", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- c(2L, 4L, 7L)
  scorecard$marks$green <- c(12L, 10L, 7L)
  dice <- c(
    white1 = 2L,
    white2 = 4L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )

  moves <- enumerate_legal_moves(scorecard, dice, FALSE)

  expect_true(
    !any(moves$color == "red" & moves$number == 6L),
    "Red 6 should be unavailable because red 7 has already been marked."
  )
  expect_true(
    any(moves$color == "green" & moves$number == 6L),
    "Green 6 should be available because it is to the right of green 7."
  )
})

run_check("Final number requires five earlier marks and locks the row", function() {
  scorecard_four <- empty_scorecard()
  scorecard_four$marks$red <- c(2L, 4L, 6L, 8L)

  scorecard_five <- empty_scorecard()
  scorecard_five$marks$red <- c(2L, 4L, 6L, 8L, 10L)

  dice <- c(
    white1 = 6L,
    white2 = 6L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )

  moves_four <- enumerate_legal_moves(scorecard_four, dice, FALSE)
  moves_five <- enumerate_legal_moves(scorecard_five, dice, FALSE)
  red_twelve <- moves_five[
    moves_five$color == "red" & moves_five$number == 12L,
    ,
    drop = FALSE
  ]

  expect_true(
    !any(moves_four$color == "red" & moves_four$number == 12L),
    "Red 12 should be unavailable with only four earlier marks."
  )
  expect_true(
    nrow(red_twelve) == 1L && isTRUE(red_twelve$locks_row),
    "Red 12 should be available after five earlier marks and should lock the row."
  )

  scorecard_green_four <- empty_scorecard()
  scorecard_green_four$marks$green <- c(12L, 10L, 8L, 6L)
  scorecard_green_five <- empty_scorecard()
  scorecard_green_five$marks$green <- c(12L, 10L, 8L, 6L, 4L)
  green_dice <- c(
    white1 = 1L,
    white2 = 1L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )
  green_moves_four <- enumerate_legal_moves(
    scorecard_green_four,
    green_dice,
    FALSE
  )
  green_moves_five <- enumerate_legal_moves(
    scorecard_green_five,
    green_dice,
    FALSE
  )
  green_two <- green_moves_five[
    green_moves_five$color == "green" & green_moves_five$number == 2L,
    ,
    drop = FALSE
  ]

  expect_true(
    !any(green_moves_four$color == "green" & green_moves_four$number == 2L),
    "Green 2 should be unavailable with only four earlier marks."
  )
  expect_true(
    nrow(green_two) == 1L && isTRUE(green_two$locks_row),
    "Green 2 should be available after five earlier marks and should lock the row."
  )
})

run_check("Locked rows are excluded from all moves", function() {
  scorecard <- empty_scorecard()
  scorecard$locked_rows <- "red"
  dice <- c(
    white1 = 2L,
    white2 = 4L,
    red = NA_integer_,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )

  moves <- enumerate_legal_moves(scorecard, dice, TRUE)

  expect_true(!any(moves$color == "red"), "A locked red row must have no moves.")
  expect_true(any(moves$color != "red"), "Other open rows should still have moves.")
})

run_check("Duplicate white-plus-color moves are removed", function() {
  scorecard <- empty_scorecard()
  dice <- c(
    white1 = 3L,
    white2 = 3L,
    red = 1L,
    yellow = 2L,
    green = 4L,
    blue = 5L
  )

  moves <- enumerate_legal_moves(scorecard, dice, TRUE)
  color_moves <- moves[moves$action == "white_plus_color", , drop = FALSE]

  expect_true(
    nrow(color_moves) == 4L && !anyDuplicated(
      paste(color_moves$color, color_moves$number, sep = "-")
    ),
    "Matching white dice should produce one white-plus-color move per open row."
  )
})

run_check("No legal white-sum move returns an empty result with the right columns", function() {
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

  moves <- enumerate_legal_moves(scorecard, dice, FALSE)
  expected_columns <- c(
    "action", "color", "number", "white_dice", "colored_die", "locks_row"
  )

  expect_true(nrow(moves) == 0L, "There should be no legal white-sum moves.")
  expect_true(
    identical(names(moves), expected_columns),
    "An empty result should retain the standard move columns."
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
# writeLines(log_lines, "check-legal-moves-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
