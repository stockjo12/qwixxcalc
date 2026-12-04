#Run this script from the qwixxcalc package folder with:
#Rscript check-rank-simulator.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "scoring.R"))
source(file.path("R", "strategy_baseline.R"))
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

ranker_calls <- 0L
ranked_strategy <- function(
    scorecard,
    dice,
    active_player,
    n_players = 2L,
    action = NULL,
    marked_this_turn = FALSE) {
  ranker_calls <<- ranker_calls + 1L
  best_personal_move(
    scorecard = scorecard,
    dice = dice,
    active_player = active_player,
    n_players = n_players,
    action = action,
    marked_this_turn = marked_this_turn
  )
}

run_check("A seeded game runs the actual ranker against the baseline", function() {
  elapsed <- system.time({
    game <- simulate_game(
      ranked_strategy,
      baseline_move,
      seed = 624L,
      starting_player = 1L
    )
  })[["elapsed"]]

  expected_scores <- vapply(game$scorecards, score_scorecard, numeric(1))
  valid_rounds <- vapply(game$history, function(round_record) {
    valid_first_action <- length(round_record$white_sum_moves) == 2L &&
      all(vapply(round_record$white_sum_moves, function(move) {
        is.data.frame(move) && nrow(move) == 1L &&
          move$action[[1L]] %in% c("pass", "white_sum")
      }, logical(1)))
    valid_second_action <- is.data.frame(round_record$white_plus_color_move) &&
      nrow(round_record$white_plus_color_move) == 1L &&
      round_record$white_plus_color_move$action[[1L]] %in%
        c("pass", "white_plus_color")

    round_record$active_player %in% 1:2 &&
      valid_first_action && valid_second_action
  }, logical(1))

  expect_true(
    ranker_calls > 0L &&
      game$rounds == length(game$history) &&
      game$rounds >= 1L &&
      all(valid_rounds) &&
      length(game$scores) == 2L &&
      all(is.finite(game$scores)) &&
      identical(unname(game$scores), unname(expected_scores)) &&
      game$termination %in% c("four_penalties", "two_locked_rows"),
    "The ranker should make simulator-compatible choices and produce a complete, correctly scored game."
  )

  record_result(paste("Elapsed game time:", round(elapsed, 2L), "seconds"))
})

summary_line <- paste(
  sum(results == "PASS"),
  "of",
  length(results),
  "checks passed."
)
record_result("")
record_result(summary_line)
# writeLines(log_lines, "check-rank-simulator-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
