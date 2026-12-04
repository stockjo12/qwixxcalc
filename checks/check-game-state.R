#Run this script from the qwixxcalc package folder with:
#Rscript check-game-state.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "game_simulator.R"))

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

make_move <- function(action, color, number, colored_die = NA_character_) {
  is_end_number <- number == tail(.qwixx_row_values[[color]], 1L)
  data.frame(
    action = action,
    color = color,
    number = as.integer(number),
    white_dice = if (action == "white_sum") "white1+white2" else "white1",
    colored_die = colored_die,
    locks_row = is_end_number,
    stringsAsFactors = FALSE
  )
}

pass_move <- data.frame(
  action = "pass",
  color = NA_character_,
  number = NA_integer_,
  white_dice = NA_character_,
  colored_die = NA_character_,
  locks_row = FALSE,
  stringsAsFactors = FALSE
)

run_check("An ordinary mark updates only the choosing player's scorecard", function() {
  scorecards <- list(empty_scorecard(), empty_scorecard())
  result <- .apply_qwixx_action(
    scorecards,
    list(make_move("white_sum", "red", 5L), pass_move),
    action = "white_sum",
    active_player_index = 1L
  )

  expect_true(
    identical(result$scorecards[[1L]]$marks$red, 5L) &&
      length(result$scorecards[[2L]]$marks$red) == 0L &&
      identical(result$marked, c(TRUE, FALSE)) &&
      length(result$locked_rows) == 0L,
    "The mark should update only player 1 and should not lock a row."
  )
})

run_check("Simultaneous first-action locks are all recorded before game end", function() {
  scorecards <- list(empty_scorecard(), empty_scorecard(), empty_scorecard())
  scorecards[[1L]]$marks$red <- c(2L, 4L, 6L, 8L, 10L)
  scorecards[[2L]]$marks$red <- c(2L, 4L, 6L, 8L, 10L)
  scorecards[[3L]]$marks$yellow <- c(2L, 4L, 6L, 8L, 10L)

  red_twelve <- make_move("white_sum", "red", 12L)
  yellow_twelve <- make_move("white_sum", "yellow", 12L)
  result <- .apply_qwixx_action(
    scorecards,
    list(red_twelve, red_twelve, yellow_twelve),
    action = "white_sum",
    active_player_index = 1L
  )

  expect_true(
    setequal(result$locked_rows, c("red", "yellow")) &&
      12L %in% result$scorecards[[1L]]$marks$red &&
      12L %in% result$scorecards[[2L]]$marks$red &&
      12L %in% result$scorecards[[3L]]$marks$yellow &&
      all(vapply(
        result$scorecards,
        function(scorecard) setequal(scorecard$locked_rows, c("red", "yellow")),
        logical(1)
      )) &&
      .game_is_over(result$scorecards, result$locked_rows),
    "All legal first-action locks should be recorded and shared across players."
  )
})

run_check("Only the active player can make the second action", function() {
  scorecards <- list(empty_scorecard(), empty_scorecard())
  scorecards[[1L]]$marks$red <- c(2L, 4L, 6L, 8L, 10L)
  scorecards[[2L]]$marks$red <- c(2L, 4L, 6L, 8L, 10L)
  red_twelve <- make_move("white_plus_color", "red", 12L, "red")

  result <- .apply_qwixx_action(
    scorecards,
    list(red_twelve, pass_move),
    action = "white_plus_color",
    active_player_index = 1L
  )
  expect_true(
    12L %in% result$scorecards[[1L]]$marks$red &&
      setequal(result$locked_rows, "red"),
    "The active player's legal red 12 should mark and lock the red row."
  )

  nonactive_move <- tryCatch(
    .apply_qwixx_action(
      scorecards,
      list(pass_move, red_twelve),
      action = "white_plus_color",
      active_player_index = 1L
    ),
    error = function(error) error
  )
  expect_true(
    inherits(nonactive_move, "error"),
    "A non-active player's white-plus-color move should be rejected."
  )
})

run_check("Passes and penalties follow the active player's full turn", function() {
  scorecards <- list(empty_scorecard(), empty_scorecard())
  first_action <- .apply_qwixx_action(
    scorecards,
    list(pass_move, pass_move),
    action = "white_sum",
    active_player_index = 1L
  )
  second_action <- .apply_qwixx_action(
    first_action$scorecards,
    list(pass_move, pass_move),
    action = "white_plus_color",
    active_player_index = 1L
  )

  active_penalty <- .apply_turn_penalty(
    second_action$scorecards[[1L]],
    active_player = TRUE,
    marked_any = any(c(first_action$marked[[1L]], second_action$marked[[1L]]))
  )
  nonactive_pass <- .apply_turn_penalty(
    second_action$scorecards[[2L]],
    active_player = FALSE,
    marked_any = FALSE
  )
  marked_turn <- .apply_turn_penalty(
    scorecards[[1L]],
    active_player = TRUE,
    marked_any = TRUE
  )
  max_penalties <- scorecards[[1L]]
  max_penalties$penalties <- 4L
  capped_penalty <- .apply_turn_penalty(
    max_penalties,
    active_player = TRUE,
    marked_any = FALSE
  )

  expect_true(
    active_penalty$penalties == 1L &&
      nonactive_pass$penalties == 0L &&
      marked_turn$penalties == 0L &&
      capped_penalty$penalties == 4L,
    "Only an active player who marks nothing in either action gets a penalty, capped at four."
  )
})

run_check("The game ends at four penalties or two locked rows", function() {
  scorecards <- list(empty_scorecard(), empty_scorecard())

  expect_true(
    !.game_is_over(scorecards, "red"),
    "One locked row alone should not end the game."
  )

  scorecards[[2L]]$penalties <- 4L
  expect_true(
    .game_is_over(scorecards, "red"),
    "A player's fourth penalty should end the game."
  )

  scorecards[[2L]]$penalties <- 0L
  expect_true(
    .game_is_over(scorecards, c("red", "green")),
    "A second locked row should end the game."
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
# writeLines(log_lines, "check-game-state-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
