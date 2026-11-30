summarize_comparison <- function(score_differences) {
  if (!is.numeric(score_differences) ||
      length(score_differences) < 2L ||
      anyNA(score_differences) ||
      any(!is.finite(score_differences))) {
    stop(
      "score_differences must contain at least two finite numeric values",
      call. = FALSE
    )
  }

  n_games <- length(score_differences)
  mean_difference <- mean(score_differences)
  sd_difference <- stats::sd(score_differences)
  mcse <- sd_difference / sqrt(n_games)
  critical_value <- stats::qt(0.975, df = n_games - 1L)

  data.frame(
    n_games = as.integer(n_games),
    mean_score_difference = mean_difference,
    sd_score_difference = sd_difference,
    mcse = mcse,
    interval_lower_95 = mean_difference - critical_value * mcse,
    interval_upper_95 = mean_difference + critical_value * mcse
  )
}
