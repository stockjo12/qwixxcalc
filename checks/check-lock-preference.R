#Run this script from the qwixxcalc package folder with:
#Rscript check-lock-preference.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "strategy_lock_preference.R"))

run_check <- function(label, test_function) {
  result <- tryCatch({
    test_function()
    NULL
  }, error = function(error) error)

  if (is.null(result)) {
    cat("PASS:", label, "\n")
  } else {
    cat("FAIL:", label, "-", conditionMessage(result), "\n")
    stop("A lock-preference check failed.", call. = FALSE)
  }
}

expect_true <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
}

make_test_ranking <- function(lock_score, other_score = 10) {
  data.frame(
    rank = 1:3,
    move_score = c(other_score, lock_score, other_score - 2),
    action = c("pass", "white(6)+red(6)", "white(2)+yellow(4)"),
    row = c(NA_character_, "red", "yellow"),
    number = c(NA_integer_, 12L, 6L),
    stringsAsFactors = FALSE
  )
}

run_with_test_ranking <- function(test_ranking, lock_tolerance = 1) {
  original_strategy <- best_personal_move
  on.exit(assign("best_personal_move", original_strategy, envir = .GlobalEnv))
  assign(
    "best_personal_move",
    function(...) test_ranking,
    envir = .GlobalEnv
  )

  best_personal_move_lock_preference(
    scorecard = list(),
    dice = c(),
    active_player = TRUE,
    lock_tolerance = lock_tolerance
  )
}

run_check("A legal lock within one point is promoted to the top", function() {
  result <- run_with_test_ranking(make_test_ranking(lock_score = 9.4))
  expect_true(
    result$row[[1L]] == "red" && result$number[[1L]] == 12L &&
      result$rank[[1L]] == 1L,
    "The close row-lock move should become the first-ranked choice."
  )
})

run_check("A lock more than one point below the best move stays lower", function() {
  original <- make_test_ranking(lock_score = 8.9)
  result <- run_with_test_ranking(original)
  expect_true(
    identical(result$action, original$action) &&
      identical(result$rank, original$rank),
    "A lock outside the preference margin should not change the original ranking."
  )
})

run_check("A zero-point margin only promotes an exactly tied lock", function() {
  result <- run_with_test_ranking(make_test_ranking(lock_score = 10), lock_tolerance = 0)
  expect_true(
    result$row[[1L]] == "red" && result$move_score[[1L]] == 10,
    "With zero tolerance, only an exactly top-scoring lock may be promoted."
  )
})

run_check("Invalid lock tolerances are rejected", function() {
  result <- tryCatch(
    run_with_test_ranking(make_test_ranking(lock_score = 10), lock_tolerance = -1),
    error = function(error) error
  )
  expect_true(
    inherits(result, "error") && grepl("lock_tolerance", conditionMessage(result)),
    "Negative lock tolerances should produce a clear input error."
  )
})

cat("\n4 of 4 checks passed.\n")
