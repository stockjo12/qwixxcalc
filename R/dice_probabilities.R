#Exact Probability for Every Two-Dice Sum
two_dice_sum_probabilities <- function() {
  dice_pairs <- expand.grid(
    white1 = 1:6,
    white2 = 1:6,
    KEEP.OUT.ATTRS = FALSE
  )
  sums <- rowSums(dice_pairs)
  counts <- tabulate(as.integer(sums) - 1L, nbins = 11L)

  data.frame(
    sum = 2:12,
    probability = counts / 36,
    stringsAsFactors = FALSE
  )
}

#Joint Outcomes for All Dice Still in Play
.qwixx_joint_dice_outcomes <- function(locked_rows = character()) {
  if (!is.character(locked_rows) ||
      anyNA(locked_rows) ||
      any(!locked_rows %in% .qwixx_colors) ||
      anyDuplicated(locked_rows)) {
    stop("locked_rows must contain distinct QWIXX row names", call. = FALSE)
  }

  expected_dice <- c("white1", "white2", .qwixx_colors)
  dice_in_play <- c("white1", "white2", setdiff(.qwixx_colors, locked_rows))
  dice_values <- expand.grid(
    rep(list(1:6), length(dice_in_play)),
    KEEP.OUT.ATTRS = FALSE
  )
  names(dice_values) <- dice_in_play
  dice_values[] <- lapply(dice_values, as.integer)

  for (color in locked_rows) {
    dice_values[[color]] <- rep(NA_integer_, nrow(dice_values))
  }

  dice_values <- dice_values[expected_dice]
  dice_values$probability <- rep(
    1 / 6^length(dice_in_play),
    nrow(dice_values)
  )
  dice_values
}
