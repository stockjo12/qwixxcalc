#Run this script from the qwixxcalc package folder with:
#Rscript analyze-strategy-score-components.R
#This analysis uses the existing comparison and penalty CSV files. It does not
#rerun the 200 simulated games.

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

comparison <- utils::read.csv(comparison_file)
penalties <- utils::read.csv(penalty_file)

comparison_columns <- c(
  "game", "package_starts", "package_score", "baseline_score",
  "score_difference", "termination"
)
penalty_columns <- c(
  "game", "package_starts", "package_score", "baseline_score",
  "package_penalties", "baseline_penalties", "termination"
)

if (!all(comparison_columns %in% names(comparison))) {
  stop("The comparison file is missing required columns.", call. = FALSE)
}
if (!all(penalty_columns %in% names(penalties))) {
  stop("The penalty file is missing required columns.", call. = FALSE)
}
if (anyDuplicated(comparison$game) || anyDuplicated(penalties$game)) {
  stop("Each input file must contain one row per game.", call. = FALSE)
}
if (!setequal(comparison$game, penalties$game)) {
  stop("The comparison and penalty files do not contain the same games.", call. = FALSE)
}

penalties <- penalties[match(comparison$game, penalties$game), , drop = FALSE]
same_replayed_values <-
  identical(comparison$game, penalties$game) &&
  identical(comparison$package_starts, penalties$package_starts) &&
  isTRUE(all.equal(comparison$package_score, penalties$package_score)) &&
  isTRUE(all.equal(comparison$baseline_score, penalties$baseline_score)) &&
  identical(comparison$termination, penalties$termination)

if (!same_replayed_values) {
  stop("The penalty file does not match the original comparison results.", call. = FALSE)
}
if (any(!is.finite(penalties$package_penalties)) ||
    any(!is.finite(penalties$baseline_penalties)) ||
    any(penalties$package_penalties < 0L) ||
    any(penalties$baseline_penalties < 0L) ||
    any(penalties$package_penalties > 4L) ||
    any(penalties$baseline_penalties > 4L)) {
  stop("Penalty counts must be integers from zero through four.", call. = FALSE)
}

score_components <- data.frame(
  game = comparison$game,
  package_starts = comparison$package_starts,
  termination = comparison$termination,
  package_score = comparison$package_score,
  baseline_score = comparison$baseline_score,
  package_penalties = as.integer(penalties$package_penalties),
  baseline_penalties = as.integer(penalties$baseline_penalties),
  package_penalty_points = -5 * as.integer(penalties$package_penalties),
  baseline_penalty_points = -5 * as.integer(penalties$baseline_penalties),
  package_mark_points = comparison$package_score +
    5 * as.integer(penalties$package_penalties),
  baseline_mark_points = comparison$baseline_score +
    5 * as.integer(penalties$baseline_penalties),
  stringsAsFactors = FALSE
)

score_components$mark_points_difference <-
  score_components$package_mark_points - score_components$baseline_mark_points
score_components$penalty_points_difference <-
  score_components$package_penalty_points - score_components$baseline_penalty_points
score_components$final_score_difference <-
  score_components$package_score - score_components$baseline_score

if (!isTRUE(all.equal(
  score_components$final_score_difference,
  score_components$mark_points_difference +
    score_components$penalty_points_difference
))) {
  stop("Score components do not add up to the recorded final scores.", call. = FALSE)
}

summarize_group <- function(data, group_name) {
  metrics <- list(
    points_from_marks = c("package_mark_points", "baseline_mark_points"),
    penalty_points = c("package_penalty_points", "baseline_penalty_points"),
    final_score = c("package_score", "baseline_score")
  )

  do.call(rbind, lapply(names(metrics), function(metric_name) {
    columns <- metrics[[metric_name]]
    package_values <- data[[columns[[1L]]]]
    baseline_values <- data[[columns[[2L]]]]
    differences <- package_values - baseline_values
    n_games <- length(differences)
    sd_difference <- if (n_games > 1L) stats::sd(differences) else NA_real_
    mcse <- if (n_games > 1L) sd_difference / sqrt(n_games) else NA_real_
    critical_value <- if (n_games > 1L) {
      stats::qt(0.975, df = n_games - 1L)
    } else {
      NA_real_
    }

    data.frame(
      group = group_name,
      n_games = n_games,
      component = metric_name,
      package_mean = mean(package_values),
      baseline_mean = mean(baseline_values),
      mean_difference = mean(differences),
      sd_difference = sd_difference,
      mcse = mcse,
      interval_lower_95 = mean(differences) - critical_value * mcse,
      interval_upper_95 = mean(differences) + critical_value * mcse,
      stringsAsFactors = FALSE
    )
  }))
}

summary <- rbind(
  summarize_group(score_components, "all_games"),
  summarize_group(
    score_components[score_components$package_starts, , drop = FALSE],
    "package_starts"
  ),
  summarize_group(
    score_components[!score_components$package_starts, , drop = FALSE],
    "baseline_starts"
  )
)

results_dir <- "results"
dir.create(results_dir, showWarnings = FALSE)
components_file <- file.path(
  results_dir,
  "strategy-score-components-200-seed-624.csv"
)
summary_file <- file.path(
  results_dir,
  "strategy-score-components-summary-200-seed-624.csv"
)
utils::write.csv(score_components, components_file, row.names = FALSE)
utils::write.csv(summary, summary_file, row.names = FALSE)

cat("PASS: Penalty replay matches the original paired game results\n")
cat("PASS: Points from marks plus penalty points reproduce final scores\n\n")
cat("Mean score components by strategy and starting assignment:\n")
print(summary, row.names = FALSE)
cat("\nPer-game components saved to:", components_file, "\n")
cat("Component summary saved to:", summary_file, "\n")
