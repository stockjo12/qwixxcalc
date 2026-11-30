#Run this script from the qwixxcalc project root with:
#Rscript simulations/run-penalty-analysis.R
#The script replays the seeded comparison to recover player-specific penalty
#counts, which are not included in the original comparison CSV.

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "scoring.R"))
source(file.path("R", "strategy_baseline.R"))
source(file.path("R", "game_simulator.R"))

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

comparison_file <- file.path(
  "results",
  "strategy-comparison-200-seed-624.csv"
)
if (!file.exists(comparison_file)) {
  stop(
    paste("Could not find the original comparison file:", comparison_file),
    call. = FALSE
  )
}
original_results <- utils::read.csv(comparison_file)
n_games <- nrow(original_results)
seed <- 624L

set.seed(seed)
replayed_games <- vector("list", n_games)
elapsed <- system.time({
  for (game_number in seq_len(n_games)) {
    package_starts <- game_number %% 2L == 1L

    if (package_starts) {
      game <- simulate_game(
        current_weight_move,
        baseline_move,
        starting_player = 1L
      )
      package_player <- 1L
      baseline_player <- 2L
    } else {
      game <- simulate_game(
        baseline_move,
        current_weight_move,
        starting_player = 1L
      )
      package_player <- 2L
      baseline_player <- 1L
    }

    package_penalties <- as.integer(game$scorecards[[package_player]]$penalties)
    baseline_penalties <- as.integer(game$scorecards[[baseline_player]]$penalties)
    replayed_games[[game_number]] <- data.frame(
      game = game_number,
      package_starts = package_starts,
      package_score = game$scores[[package_player]],
      baseline_score = game$scores[[baseline_player]],
      score_difference = game$scores[[package_player]] -
        game$scores[[baseline_player]],
      package_penalties = package_penalties,
      baseline_penalties = baseline_penalties,
      package_received_fourth_penalty =
        game$termination == "four_penalties" && package_penalties == 4L,
      baseline_received_fourth_penalty =
        game$termination == "four_penalties" && baseline_penalties == 4L,
      termination = game$termination,
      stringsAsFactors = FALSE
    )
  }
})[["elapsed"]]

penalty_results <- do.call(rbind, replayed_games)
same_original_results <- identical(penalty_results$game, original_results$game) &&
  identical(penalty_results$package_starts, original_results$package_starts) &&
  isTRUE(all.equal(penalty_results$package_score, original_results$package_score)) &&
  isTRUE(all.equal(penalty_results$baseline_score, original_results$baseline_score)) &&
  isTRUE(all.equal(penalty_results$score_difference, original_results$score_difference)) &&
  identical(penalty_results$termination, original_results$termination)

if (!same_original_results) {
  stop(
    "The seeded replay did not reproduce the original game results; do not use the penalty counts.",
    call. = FALSE
  )
}

summary <- data.frame(
  strategy = c("qwixxcalc", "baseline"),
  total_penalties = c(
    sum(penalty_results$package_penalties),
    sum(penalty_results$baseline_penalties)
  ),
  mean_penalties_per_game = c(
    mean(penalty_results$package_penalties),
    mean(penalty_results$baseline_penalties)
  ),
  games_with_a_fourth_penalty = c(
    sum(penalty_results$package_received_fourth_penalty),
    sum(penalty_results$baseline_received_fourth_penalty)
  ),
  stringsAsFactors = FALSE
)

by_start <- do.call(rbind, lapply(c(TRUE, FALSE), function(package_starts) {
  subset <- penalty_results[
    penalty_results$package_starts == package_starts,
    ,
    drop = FALSE
  ]
  data.frame(
    package_starts = package_starts,
    n_games = nrow(subset),
    package_total_penalties = sum(subset$package_penalties),
    package_mean_penalties = mean(subset$package_penalties),
    baseline_total_penalties = sum(subset$baseline_penalties),
    baseline_mean_penalties = mean(subset$baseline_penalties),
    package_fourth_penalty_games = sum(subset$package_received_fourth_penalty),
    baseline_fourth_penalty_games = sum(subset$baseline_received_fourth_penalty)
  )
}))

results_dir <- "results"
dir.create(results_dir, showWarnings = FALSE)
games_file <- file.path(results_dir, "strategy-penalty-games-200-seed-624.csv")
summary_file <- file.path(results_dir, "strategy-penalty-summary-200-seed-624.csv")
starts_file <- file.path(results_dir, "strategy-penalty-by-start-200-seed-624.csv")
utils::write.csv(penalty_results, games_file, row.names = FALSE)
utils::write.csv(summary, summary_file, row.names = FALSE)
utils::write.csv(by_start, starts_file, row.names = FALSE)

cat("PASS: Seeded replay matches the original comparison scores\n")
cat("Elapsed replay time:", round(elapsed, 2L), "seconds\n\n")
cat("Penalty counts by strategy:\n")
print(summary)
cat("\nPenalty counts by starting assignment:\n")
print(by_start)
cat("\nPer-game penalty counts saved to:", games_file, "\n")
cat("Overall penalty summary saved to:", summary_file, "\n")
cat("Starting-assignment summary saved to:", starts_file, "\n")
