#Run this script from the qwixxcalc project root with:
#time Rscript simulations/run-strategy-final-comparison.R
#This is the 600-game final comparison. It uses a new seed so the final sample
#is separate from the 200-game pilot, and it alternates which strategy starts.

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "scoring.R"))
source(file.path("R", "strategy_baseline.R"))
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

n_games <- 600L
seed <- 625L

elapsed <- system.time({
  comparison <- simulate_comparison(
    n_games = n_games,
    seed = seed,
    package_strategy = current_weight_move,
    baseline_strategy = baseline_move
  )
})[["elapsed"]]

if (nrow(comparison) != n_games ||
    any(!is.finite(comparison$package_score)) ||
    any(!is.finite(comparison$baseline_score)) ||
    any(!is.finite(comparison$score_difference)) ||
    !identical(comparison$package_starts, rep(c(TRUE, FALSE), n_games / 2L))) {
  stop("The comparison did not return valid, balanced paired game results.", call. = FALSE)
}

summary <- summarize_comparison(comparison$score_difference)
results_dir <- "results"
dir.create(results_dir, showWarnings = FALSE)

results_file <- file.path(results_dir, "strategy-comparison-600-seed-625.csv")
summary_file <- file.path(results_dir, "strategy-summary-600-seed-625.csv")
utils::write.csv(comparison, results_file, row.names = FALSE)
utils::write.csv(summary, summary_file, row.names = FALSE)

cat("PASS: The seeded 600-game final strategy comparison completed\n")
cat("Seed:", seed, "\n")
cat("Elapsed time:", round(elapsed, 2L), "seconds\n\n")
cat("Paired score-difference summary (positive favors qwixxcalc):\n")
print(summary)
cat("\nGame-level results saved to:", results_file, "\n")
cat("Summary saved to:", summary_file, "\n")
