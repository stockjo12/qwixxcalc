#Run this script from the qwixxcalc project root with:
#time Rscript simulations/run-strategy-row-analysis.R
#This replays the seeded two-player comparison and breaks points from marks
#down by color row. It checks that the replay matches the saved game results.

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
penalty_file <- file.path(
  "results",
  "strategy-penalty-games-200-seed-624.csv"
)

if (!file.exists(comparison_file)) {
  stop(paste("Could not find the comparison file:", comparison_file), call. = FALSE)
}
if (!file.exists(penalty_file)) {
  stop(paste("Could not find the penalty file:", penalty_file), call. = FALSE)
}

original_results <- utils::read.csv(comparison_file)
penalty_results <- utils::read.csv(penalty_file)
required_comparison_columns <- c(
  "game", "package_starts", "package_score", "baseline_score", "termination"
)
required_penalty_columns <- c(
  "game", "package_penalties", "baseline_penalties"
)
if (!all(required_comparison_columns %in% names(original_results)) ||
    !all(required_penalty_columns %in% names(penalty_results))) {
  stop("An input CSV is missing required columns.", call. = FALSE)
}
if (anyDuplicated(original_results$game) || anyDuplicated(penalty_results$game) ||
    !setequal(original_results$game, penalty_results$game)) {
  stop("The comparison and penalty files must contain the same unique games.", call. = FALSE)
}
penalty_results <- penalty_results[
  match(original_results$game, penalty_results$game),
  ,
  drop = FALSE
]

seed <- 624L
set.seed(seed)
n_games <- nrow(original_results)
row_records <- vector("list", n_games * 2L * length(.qwixx_colors))
game_records <- vector("list", n_games)
record_index <- 0L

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

    package_card <- game$scorecards[[package_player]]
    baseline_card <- game$scorecards[[baseline_player]]
    game_records[[game_number]] <- data.frame(
      game = game_number,
      package_starts = package_starts,
      package_score = game$scores[[package_player]],
      baseline_score = game$scores[[baseline_player]],
      package_penalties = package_card$penalties,
      baseline_penalties = baseline_card$penalties,
      termination = game$termination,
      stringsAsFactors = FALSE
    )

    for (strategy in c("qwixxcalc", "baseline")) {
      scorecard <- if (strategy == "qwixxcalc") package_card else baseline_card
      for (color in .qwixx_colors) {
        row_values <- .qwixx_row_values[[color]]
        row_marks <- scorecard$marks[[color]]
        lock_cross <- as.integer(tail(row_values, 1L) %in% row_marks)
        n_crosses <- length(row_marks) + lock_cross
        row_points <- n_crosses * (n_crosses + 1L) / 2
        record_index <- record_index + 1L
        row_records[[record_index]] <- data.frame(
          game = game_number,
          package_starts = package_starts,
          strategy = strategy,
          row = color,
          marks = length(row_marks),
          lock_cross = lock_cross,
          row_points = row_points,
          stringsAsFactors = FALSE
        )
      }
    }
  }
})[["elapsed"]]

game_results <- do.call(rbind, game_records)
row_results <- do.call(rbind, row_records)

same_original_results <-
  identical(game_results$game, original_results$game) &&
  identical(game_results$package_starts, original_results$package_starts) &&
  isTRUE(all.equal(game_results$package_score, original_results$package_score)) &&
  isTRUE(all.equal(game_results$baseline_score, original_results$baseline_score)) &&
  identical(game_results$termination, original_results$termination)
same_penalty_results <-
  identical(game_results$package_penalties, as.integer(penalty_results$package_penalties)) &&
  identical(game_results$baseline_penalties, as.integer(penalty_results$baseline_penalties))

if (!same_original_results || !same_penalty_results) {
  stop(
    "The seeded replay did not match the saved comparison and penalty results; do not use this analysis.",
    call. = FALSE
  )
}

summarize_rows <- function(package_data, baseline_data, group_name) {
  package_data <- package_data[order(package_data$game, package_data$row), , drop = FALSE]
  baseline_data <- baseline_data[order(baseline_data$game, baseline_data$row), , drop = FALSE]
  joined <- merge(
    package_data,
    baseline_data,
    by = c("game", "row"),
    suffixes = c("_package", "_baseline"),
    sort = TRUE
  )

  color_rows <- lapply(.qwixx_colors, function(color) {
    subset <- joined[joined$row == color, , drop = FALSE]
    point_difference <- subset$row_points_package - subset$row_points_baseline
    n_games <- nrow(subset)
    sd_difference <- stats::sd(point_difference)
    mcse <- sd_difference / sqrt(n_games)
    critical_value <- stats::qt(0.975, df = n_games - 1L)

    data.frame(
      group = group_name,
      row = color,
      n_games = n_games,
      package_mean_marks = mean(subset$marks_package),
      baseline_mean_marks = mean(subset$marks_baseline),
      mean_mark_difference = mean(subset$marks_package - subset$marks_baseline),
      package_lock_rate = mean(subset$lock_cross_package),
      baseline_lock_rate = mean(subset$lock_cross_baseline),
      mean_points_from_row_package = mean(subset$row_points_package),
      mean_points_from_row_baseline = mean(subset$row_points_baseline),
      mean_row_point_difference = mean(point_difference),
      mcse_row_point_difference = mcse,
      interval_lower_95 = mean(point_difference) - critical_value * mcse,
      interval_upper_95 = mean(point_difference) + critical_value * mcse,
      stringsAsFactors = FALSE
    )
  })

  total_package <- stats::aggregate(
    cbind(marks, lock_cross, row_points) ~ game,
    data = package_data,
    FUN = sum
  )
  total_baseline <- stats::aggregate(
    cbind(marks, lock_cross, row_points) ~ game,
    data = baseline_data,
    FUN = sum
  )
  total_joined <- merge(
    total_package,
    total_baseline,
    by = "game",
    suffixes = c("_package", "_baseline"),
    sort = TRUE
  )
  total_point_difference <- total_joined$row_points_package -
    total_joined$row_points_baseline
  n_games <- nrow(total_joined)
  sd_difference <- stats::sd(total_point_difference)
  mcse <- sd_difference / sqrt(n_games)
  critical_value <- stats::qt(0.975, df = n_games - 1L)
  total_row <- data.frame(
    group = group_name,
    row = "all_rows",
    n_games = n_games,
    package_mean_marks = mean(total_joined$marks_package),
    baseline_mean_marks = mean(total_joined$marks_baseline),
    mean_mark_difference = mean(
      total_joined$marks_package - total_joined$marks_baseline
    ),
    package_lock_rate = mean(total_joined$lock_cross_package > 0L),
    baseline_lock_rate = mean(total_joined$lock_cross_baseline > 0L),
    mean_points_from_row_package = mean(total_joined$row_points_package),
    mean_points_from_row_baseline = mean(total_joined$row_points_baseline),
    mean_row_point_difference = mean(total_point_difference),
    mcse_row_point_difference = mcse,
    interval_lower_95 = mean(total_point_difference) - critical_value * mcse,
    interval_upper_95 = mean(total_point_difference) + critical_value * mcse,
    stringsAsFactors = FALSE
  )

  do.call(rbind, c(color_rows, list(total_row)))
}

row_summary <- rbind(
  summarize_rows(
    row_results[row_results$strategy == "qwixxcalc", , drop = FALSE],
    row_results[row_results$strategy == "baseline", , drop = FALSE],
    "all_games"
  ),
  summarize_rows(
    row_results[row_results$strategy == "qwixxcalc" & row_results$package_starts, , drop = FALSE],
    row_results[row_results$strategy == "baseline" & row_results$package_starts, , drop = FALSE],
    "package_starts"
  ),
  summarize_rows(
    row_results[row_results$strategy == "qwixxcalc" & !row_results$package_starts, , drop = FALSE],
    row_results[row_results$strategy == "baseline" & !row_results$package_starts, , drop = FALSE],
    "baseline_starts"
  )
)

results_dir <- "results"
dir.create(results_dir, showWarnings = FALSE)
row_file <- file.path(results_dir, "strategy-row-results-200-seed-624.csv")
summary_file <- file.path(results_dir, "strategy-row-summary-200-seed-624.csv")
utils::write.csv(row_results, row_file, row.names = FALSE)
utils::write.csv(row_summary, summary_file, row.names = FALSE)

cat("PASS: Seeded replay matches the saved scores, penalties, and termination results\n")
cat("Elapsed replay time:", round(elapsed, 2L), "seconds\n\n")
cat("Points and crosses by color row (positive point differences favor qwixxcalc):\n")
print(row_summary, row.names = FALSE)
cat("\nPer-game row results saved to:", row_file, "\n")
cat("Row summary saved to:", summary_file, "\n")
