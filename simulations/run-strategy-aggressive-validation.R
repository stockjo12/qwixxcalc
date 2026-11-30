#Run this script from the qwixxcalc project root with:
#Rscript simulations/run-strategy-aggressive-validation.R
#
#This is a fresh 600-game validation of the aggressive future-points setting
#(weight 0.5) against the baseline. Starts alternate to balance first-player
#advantage. The development screen used seed 626; this validation uses seed 627.

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "scoring.R"))
source(file.path("R", "strategy_baseline.R"))
source(file.path("R", "game_simulator.R"))
source(file.path("R", "simulation_summary.R"))

n_games <- 600L
seed <- 627L

aggressive_move <- function(scorecard, dice, active_player, n_players = 2L) {
  best_personal_move(
    scorecard = scorecard,
    dice = dice,
    active_player = active_player,
    n_players = n_players,
    future_points_weight = 0.5
  )
}

elapsed <- system.time({
  comparison <- simulate_comparison(
    n_games = n_games,
    seed = seed,
    package_strategy = aggressive_move,
    baseline_strategy = baseline_move
  )
})[["elapsed"]]

if (nrow(comparison) != n_games ||
    any(!is.finite(comparison$package_score)) ||
    any(!is.finite(comparison$baseline_score)) ||
    any(!is.finite(comparison$score_difference)) ||
    !identical(comparison$package_starts, rep(c(TRUE, FALSE), n_games / 2L))) {
  stop("The aggressive validation did not return valid balanced results.", call. = FALSE)
}

summary <- summarize_comparison(comparison$score_difference)
summary$package_higher_scores <- sum(comparison$score_difference > 0)
summary$ties <- sum(comparison$score_difference == 0)
summary$baseline_higher_scores <- sum(comparison$score_difference < 0)

results_dir <- "results"
dir.create(results_dir, showWarnings = FALSE)
games_file <- file.path(
  results_dir,
  "strategy-aggressive-validation-600-seed-627.csv"
)
summary_file <- file.path(
  results_dir,
  "strategy-aggressive-validation-summary-600-seed-627.csv"
)
utils::write.csv(comparison, games_file, row.names = FALSE)
utils::write.csv(summary, summary_file, row.names = FALSE)

cat("PASS: The seeded 600-game aggressive-strategy validation completed\n")
cat("Seed:", seed, "\n")
cat("Elapsed time:", round(elapsed, 2L), "seconds\n\n")
cat("Paired score-difference summary (positive favors qwixxcalc):\n")
print(summary)
cat("\nGame-level results saved to:", games_file, "\n")
cat("Summary saved to:", summary_file, "\n")

