#Run this script from the qwixxcalc project root with:
#Rscript simulations/run-strategy-pilot.R
#This 10-game pilot estimates runtime and checks the comparison workflow. It is
#not large enough to support a final claim about which strategy performs better.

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

n_games <- 10L
seed <- 624L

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
    any(!is.finite(comparison$score_difference))) {
  stop("The pilot did not return valid paired game scores.", call. = FALSE)
}

summary <- summarize_comparison(comparison$score_difference)

cat("PASS: The seeded strategy pilot completed\n")
cat("Seed:", seed, "\n")
cat("Elapsed time:", round(elapsed, 2L), "seconds\n\n")
cat("Game-by-game results (positive differences favor qwixxcalc):\n")
print(comparison)
cat("\nPaired score-difference summary:\n")
print(summary)
