#Run this script from the qwixxcalc package folder with:
#Rscript check-simulate-game.R

source(file.path("R", "legal_moves.R"))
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

always_pass <- function(scorecard, dice, active_player, ...) {
  NULL
}

run_check("A fixed seed reproduces the same complete game", function() {
  first_game <- simulate_game(baseline_move, baseline_move, seed = 624L)
  second_game <- simulate_game(baseline_move, baseline_move, seed = 624L)

  expect_true(
    identical(first_game, second_game),
    "Running the same strategies with the same seed should reproduce the game."
  )
})

run_check("A completed game returns valid scores and scorecards", function() {
  game <- simulate_game(baseline_move, baseline_move, seed = 624L)
  expected_scores <- vapply(game$scorecards, score_scorecard, numeric(1))

  expect_true(
    length(game$scores) == 2L &&
      all(is.finite(game$scores)) &&
      identical(unname(game$scores), unname(expected_scores)) &&
      length(game$scorecards) == 2L &&
      (is.na(game$winner) || game$winner %in% 1:2) &&
      game$termination %in% c("four_penalties", "two_locked_rows"),
    "The result should include two finite, correctly scored players and a valid ending."
  )
})

run_check("Game history records valid dice and action choices", function() {
  game <- simulate_game(baseline_move, baseline_move, seed = 624L)
  valid_rounds <- vapply(game$history, function(round_record) {
    valid_dice <- is.numeric(round_record$dice) &&
      setequal(names(round_record$dice), c(
        "white1", "white2", "red", "yellow", "green", "blue"
      )) &&
      all(round_record$dice[!is.na(round_record$dice)] %in% 1:6)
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
      valid_dice && valid_first_action && valid_second_action
  }, logical(1))

  expect_true(
    game$rounds == length(game$history) &&
      game$rounds >= 1L &&
      all(valid_rounds),
    "Every recorded round should contain the active player, dice, and valid actions."
  )
})

run_check("Two locked rows end the full game and remove their dice", function() {
  had_global_sample_int <- exists("sample.int", envir = .GlobalEnv, inherits = FALSE)
  if (had_global_sample_int) {
    original_sample_int <- get("sample.int", envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit({
    if (had_global_sample_int) {
      assign("sample.int", original_sample_int, envir = .GlobalEnv)
    } else if (exists("sample.int", envir = .GlobalEnv, inherits = FALSE)) {
      rm("sample.int", envir = .GlobalEnv)
    }
  }, add = TRUE)

  dice_sums <- c(2L, 3L, 4L, 5L, 6L, 12L, 2L, 3L, 4L, 5L, 6L, 12L)
  roll_index <- 0L
  second_action_saw_locked_die_removed <- FALSE
  controlled_sample_int <- function(n, size = n, replace = FALSE, prob = NULL, ...) {
    if (size == 1L && !replace) {
      return(6L)
    }
    if (size == 6L && replace) {
      roll_index <<- roll_index + 1L
      if (roll_index > length(dice_sums)) {
        stop("the game requested more dice rolls than expected", call. = FALSE)
      }
      total <- dice_sums[[roll_index]]
      white_dice <- if (total == 12L) c(6L, 6L) else c(1L, total - 1L)
      return(c(white_dice, 1L, 1L, 1L, 1L))
    }
    stop("unexpected sample.int call", call. = FALSE)
  }
  assign("sample.int", controlled_sample_int, envir = .GlobalEnv)

  lock_rows_strategy <- function(scorecard, dice, active_player, action, ...) {
    if (action == "white_plus_color") {
      if (length(scorecard$locked_rows) > 0L) {
        expect_true(
          all(is.na(dice[scorecard$locked_rows])),
          "A row locked in the first action should have its die removed before the second action."
        )
        second_action_saw_locked_die_removed <<- TRUE
      }
      return(NULL)
    }
    target_color <- if ("red" %in% scorecard$locked_rows) "yellow" else "red"
    moves <- enumerate_legal_moves(scorecard, dice, active_player)
    moves <- moves[
      moves$action == "white_sum" & moves$color == target_color,
      ,
      drop = FALSE
    ]
    if (nrow(moves) == 0L) {
      return(NULL)
    }
    moves[1L, , drop = FALSE]
  }

  game <- simulate_game(lock_rows_strategy, lock_rows_strategy, seed = 624L)
  expect_true(
    game$termination == "two_locked_rows" &&
      second_action_saw_locked_die_removed &&
      setequal(game$locked_rows, c("red", "yellow")) &&
      game$rounds == 12L &&
      all(vapply(game$scorecards, function(scorecard) scorecard$penalties == 0L, logical(1))) &&
      "red" %in% game$history[[6L]]$locked_rows &&
      is.na(game$history[[7L]]$dice[["red"]]) &&
      setequal(game$history[[12L]]$locked_rows, c("red", "yellow")),
    "The full game should stop when the second row locks, after removing the first locked row's die."
  )
})

run_check("An all-pass game ends on the active player's fourth penalty", function() {
  game <- simulate_game(always_pass, always_pass, seed = 624L)
  penalties <- vapply(game$scorecards, function(scorecard) scorecard$penalties, integer(1))

  expect_true(
    game$termination == "four_penalties" &&
      max(penalties) == 4L &&
      min(penalties) == 3L &&
      game$rounds == 7L &&
      length(game$locked_rows) == 0L,
    "With two players always passing, play should end after the starting player receives a fourth penalty."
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
# writeLines(log_lines, "check-simulate-game-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
