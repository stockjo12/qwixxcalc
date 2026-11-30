#Run this script from the qwixxcalc project root with:
#Rscript simulations/run-strategy-weight-screen.R
#
#This is a 100-game development screen for the current ranker (weight 1.0)
#and a more aggressive candidate (weight 0.5). It uses the same seed and
#alternating starting seats for both comparisons. This screen is exploratory;
#use a new independent seed for any final comparison.

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "scoring.R"))
source(file.path("R", "strategy_baseline.R"))
source(file.path("R", "game_simulator.R"))
source(file.path("R", "simulation_summary.R"))

n_games <- 100L
seed <- 626L

current_move <- function(scorecard, dice, active_player, n_players = 2L) {
  best_personal_move(
    scorecard = scorecard,
    dice = dice,
    active_player = active_player,
    n_players = n_players,
    future_points_weight = 1.0
  )
}

aggressive_move <- function(scorecard, dice, active_player, n_players = 2L) {
  best_personal_move(
    scorecard = scorecard,
    dice = dice,
    active_player = active_player,
    n_players = n_players,
    future_points_weight = 0.5
  )
}

run_comparison <- function(strategy) {
  elapsed <- system.time({
    games <- simulate_comparison(
      n_games = n_games,
      seed = seed,
      package_strategy = strategy,
      baseline_strategy = baseline_move
    )
  })[["elapsed"]]

  if (nrow(games) != n_games ||
      any(!is.finite(games$package_score)) ||
      any(!is.finite(games$baseline_score)) ||
      any(!is.finite(games$score_difference)) ||
      !identical(games$package_starts, rep(c(TRUE, FALSE), n_games / 2L))) {
    stop("A strategy comparison did not return valid balanced results.", call. = FALSE)
  }

  list(games = games, elapsed = elapsed)
}

current_result <- run_comparison(current_move)
aggressive_result <- run_comparison(aggressive_move)

summarize_variant <- function(label, result) {
  games <- result$games
  summary <- summarize_comparison(games$score_difference)
  data.frame(
    variant = label,
    n_games = nrow(games),
    elapsed_seconds = result$elapsed,
    mean_score_difference = summary$mean_score_difference,
    mcse = summary$mcse,
    interval_lower_95 = summary$interval_lower_95,
    interval_upper_95 = summary$interval_upper_95,
    package_higher_scores = sum(games$score_difference > 0),
    ties = sum(games$score_difference == 0),
    baseline_higher_scores = sum(games$score_difference < 0),
    stringsAsFactors = FALSE
  )
}

summary <- rbind(
  summarize_variant("current_weight_1.0", current_result),
  summarize_variant("aggressive_weight_0.5", aggressive_result)
)

game_results <- rbind(
  data.frame(
    variant = "current_weight_1.0",
    current_result$games,
    row.names = NULL,
    check.names = FALSE
  ),
  data.frame(
    variant = "aggressive_weight_0.5",
    aggressive_result$games,
    row.names = NULL,
    check.names = FALSE
  )
)

results_dir <- "results"
dir.create(results_dir, showWarnings = FALSE)
games_file <- file.path(results_dir, "strategy-weight-screen-100-seed-626.csv")
summary_file <- file.path(results_dir, "strategy-weight-summary-100-seed-626.csv")
utils::write.csv(game_results, games_file, row.names = FALSE)
utils::write.csv(summary, summary_file, row.names = FALSE)

cat("PASS: The seeded strategy-weight screen completed\n")
cat("Seed:", seed, "\n")
cat("Elapsed time for current ranker:", round(current_result$elapsed, 2L), "seconds\n")
cat("Elapsed time for aggressive candidate:", round(aggressive_result$elapsed, 2L), "seconds\n\n")
cat("Paired score comparisons against the baseline (positive favors the package ranker):\n")
print(summary)
cat("\nGame-level results saved to:", games_file, "\n")
cat("Summary saved to:", summary_file, "\n")

