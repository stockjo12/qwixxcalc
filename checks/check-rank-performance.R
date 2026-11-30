#Run this script from the qwixxcalc package folder with:
#Rscript check-rank-performance.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))

scorecard <- list(
  marks = list(
    red = integer(),
    yellow = integer(),
    green = integer(),
    blue = integer()
  ),
  penalties = 0L,
  locked_rows = character()
)

dice <- c(
  white1 = 2L,
  white2 = 4L,
  red = 1L,
  yellow = 3L,
  green = 5L,
  blue = 6L
)

elapsed <- system.time({
  ranked <- best_personal_move(
    scorecard = scorecard,
    dice = dice,
    active_player = TRUE,
    n_players = 2L,
    action = "white_sum",
    marked_this_turn = FALSE
  )
})[["elapsed"]]

if (!is.data.frame(ranked) ||
    !identical(names(ranked), c("rank", "move_score", "action", "row", "number")) ||
    nrow(ranked) == 0L ||
    any(!is.finite(ranked$move_score))) {
  stop("The ranker did not return a valid ranked move table.", call. = FALSE)
}

cat("PASS: A full-dice active decision returns ranked moves\n")
cat("Elapsed time:", round(elapsed, 2L), "seconds\n")
print(utils::head(ranked, 5L))
