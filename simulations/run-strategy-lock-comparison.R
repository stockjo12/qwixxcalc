#Run this script from the qwixxcalc project root with:
#time Rscript simulations/run-strategy-lock-comparison.R
#This compares the current ranker with the experimental lock-preference ranker.

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "strategy_lock_preference.R"))
source(file.path("R", "scoring.R"))
source(file.path("R", "game_simulator.R"))
source(file.path("R", "simulation_summary.R"))

current_weight_move <- function(
    scorecard,
    dice,
    active_player,
    n_players = 2L,
    action = NULL,
    marked_this_turn = FALSE) {
  best_personal_move(
    scorecard = scorecard,
    dice = dice,
    active_player = active_player,
    n_players = n_players,
    action = action,
    marked_this_turn = marked_this_turn,
    future_points_weight = 1.0
  )
}

n_games <- 200L
seed <- 624L
lock_tolerance <- 1
set.seed(seed)

count_lock_crosses <- function(scorecard) {
  sum(vapply(.qwixx_colors, function(color) {
    as.integer(tail(.qwixx_row_values[[color]], 1L) %in% scorecard$marks[[color]])
  }, integer(1)))
}

game_results <- vector("list", n_games)
elapsed <- system.time({
  for (game_number in seq_len(n_games)) {
    current_starts <- game_number %% 2L == 1L

    if (current_starts) {
      game <- simulate_game(
        current_weight_move,
        best_personal_move_lock_preference,
        starting_player = 1L
      )
      current_player <- 1L
      lock_preference_player <- 2L
    } else {
      game <- simulate_game(
        best_personal_move_lock_preference,
        current_weight_move,
        starting_player = 1L
      )
      current_player <- 2L
      lock_preference_player <- 1L
    }

    current_card <- game$scorecards[[current_player]]
    lock_preference_card <- game$scorecards[[lock_preference_player]]
    game_results[[game_number]] <- data.frame(
      game = game_number,
      current_starts = current_starts,
      current_score = game$scores[[current_player]],
      lock_preference_score = game$scores[[lock_preference_player]],
      score_difference = game$scores[[lock_preference_player]] -
        game$scores[[current_player]],
      current_penalties = current_card$penalties,
      lock_preference_penalties = lock_preference_card$penalties,
      current_lock_crosses = count_lock_crosses(current_card),
      lock_preference_lock_crosses = count_lock_crosses(lock_preference_card),
      current_received_fourth_penalty =
        game$termination == "four_penalties" && current_card$penalties == 4L,
      lock_preference_received_fourth_penalty =
        game$termination == "four_penalties" && lock_preference_card$penalties == 4L,
      rounds = game$rounds,
      termination = game$termination,
      stringsAsFactors = FALSE
    )
  }
})[["elapsed"]]

game_results <- do.call(rbind, game_results)

summarize_group <- function(data, group_name) {
  score_summary <- summarize_comparison(data$score_difference)
  score_difference <- data$score_difference
  data.frame(
    group = group_name,
    n_games = nrow(data),
    current_mean_score = mean(data$current_score),
    lock_preference_mean_score = mean(data$lock_preference_score),
    mean_score_difference = score_summary$mean_score_difference,
    mcse = score_summary$mcse,
    interval_lower_95 = score_summary$interval_lower_95,
    interval_upper_95 = score_summary$interval_upper_95,
    current_mean_penalties = mean(data$current_penalties),
    lock_preference_mean_penalties = mean(data$lock_preference_penalties),
    current_mean_lock_crosses = mean(data$current_lock_crosses),
    lock_preference_mean_lock_crosses = mean(data$lock_preference_lock_crosses),
    current_fourth_penalty_games = sum(data$current_received_fourth_penalty),
    lock_preference_fourth_penalty_games =
      sum(data$lock_preference_received_fourth_penalty),
    lock_preference_wins = sum(score_difference > 0),
    ties = sum(score_difference == 0),
    lock_preference_losses = sum(score_difference < 0),
    stringsAsFactors = FALSE
  )
}

summary <- rbind(
  summarize_group(game_results, "all_games"),
  summarize_group(game_results[game_results$current_starts, , drop = FALSE], "current_starts"),
  summarize_group(game_results[!game_results$current_starts, , drop = FALSE], "lock_preference_starts")
)

if (nrow(game_results) != n_games ||
    !identical(game_results$current_starts, rep(c(TRUE, FALSE), n_games / 2L)) ||
    any(!is.finite(game_results$score_difference))) {
  stop("The lock-preference comparison did not return valid balanced results.", call. = FALSE)
}

results_dir <- "results"
dir.create(results_dir, showWarnings = FALSE)
games_file <- file.path(results_dir, "strategy-lock-comparison-200-seed-624.csv")
summary_file <- file.path(results_dir, "strategy-lock-summary-200-seed-624.csv")
utils::write.csv(game_results, games_file, row.names = FALSE)
utils::write.csv(summary, summary_file, row.names = FALSE)

cat("PASS: The seeded comparison of current and lock-preference rankers completed\n")
cat("Seed:", seed, "\n")
cat("Lock preference margin:", lock_tolerance, "point\n")
cat("Elapsed game time:", round(elapsed, 2L), "seconds\n\n")
cat("Comparison summary (positive score differences favor the lock-preference ranker):\n")
print(summary, row.names = FALSE)
cat("\nGame-level results saved to:", games_file, "\n")
cat("Summary saved to:", summary_file, "\n")
