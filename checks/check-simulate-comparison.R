#Run this script from the qwixxcalc package folder with:
#Rscript check-simulate-comparison.R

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

run_check("A fixed seed reproduces the same comparison", function() {
  first_run <- simulate_comparison(
    n_games = 4L,
    seed = 624L,
    package_strategy = baseline_move,
    baseline_strategy = baseline_move
  )
  second_run <- simulate_comparison(
    n_games = 4L,
    seed = 624L,
    package_strategy = baseline_move,
    baseline_strategy = baseline_move
  )

  expect_true(
    identical(first_run, second_run),
    "The same seed and strategies should reproduce all game results."
  )
})

run_check("Comparison alternates the starting strategy and records paired scores", function() {
  comparison <- simulate_comparison(
    n_games = 4L,
    seed = 624L,
    package_strategy = baseline_move,
    baseline_strategy = baseline_move
  )

  expect_true(
    nrow(comparison) == 4L &&
      identical(comparison$game, 1:4) &&
      identical(comparison$package_starts, c(TRUE, FALSE, TRUE, FALSE)) &&
      all(is.finite(comparison$package_score)) &&
      all(is.finite(comparison$baseline_score)) &&
      all(comparison$score_difference ==
        comparison$package_score - comparison$baseline_score) &&
      all(comparison$rounds >= 1L) &&
      all(comparison$termination %in% c("four_penalties", "two_locked_rows")),
    "Each game should record alternating starters and the package-minus-baseline score difference."
  )
})

run_check("A requested starting player is used in a single game", function() {
  game <- simulate_game(
    baseline_move,
    baseline_move,
    seed = 624L,
    starting_player = 2L
  )

  expect_true(
    identical(game$starting_player, 2L),
    "The simulator should honor an explicit starting player for balanced comparisons."
  )
})

run_check("Scores stay assigned to the right strategy when seats switch", function() {
  seed <- 731L
  comparison <- simulate_comparison(
    n_games = 2L,
    seed = seed,
    package_strategy = always_pass,
    baseline_strategy = baseline_move
  )

  set.seed(seed)
  package_starts_first <- simulate_game(
    always_pass,
    baseline_move,
    starting_player = 1L
  )
  baseline_starts_second <- simulate_game(
    baseline_move,
    always_pass,
    starting_player = 1L
  )

  expect_true(
    isTRUE(all.equal(
      comparison$package_score,
      c(package_starts_first$scores[[1L]], baseline_starts_second$scores[[2L]])
    )) &&
      isTRUE(all.equal(
        comparison$baseline_score,
        c(package_starts_first$scores[[2L]], baseline_starts_second$scores[[1L]])
      )),
    "The comparison should report each strategy's score after their player positions switch."
  )
})

run_check("Invalid game counts and strategy inputs are rejected", function() {
  invalid_game_count <- tryCatch(
    simulate_comparison(
      n_games = 0L,
      package_strategy = baseline_move,
      baseline_strategy = baseline_move
    ),
    error = function(error) error
  )
  invalid_strategy <- tryCatch(
    simulate_comparison(
      n_games = 1L,
      package_strategy = "not a function",
      baseline_strategy = baseline_move
    ),
    error = function(error) error
  )

  expect_true(
    inherits(invalid_game_count, "error") &&
      inherits(invalid_strategy, "error"),
    "The comparison should reject non-positive game counts and non-function strategies."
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
# writeLines(log_lines, "check-simulate-comparison-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
