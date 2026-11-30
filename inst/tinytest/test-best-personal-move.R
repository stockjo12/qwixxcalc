empty_scorecard <- function(locked_rows = character()) {
  list(
    marks = list(
      red = integer(),
      yellow = integer(),
      green = integer(),
      blue = integer()
    ),
    penalties = 0L,
    locked_rows = locked_rows
  )
}

test_dice <- c(
  white1 = 2L,
  white2 = 4L,
  red = 3L,
  yellow = 1L,
  green = 6L,
  blue = 5L
)

default_moves <- best_personal_move(
  empty_scorecard(),
  test_dice,
  active_player = TRUE,
  action = "white_sum"
)
explicit_moves <- best_personal_move(
  empty_scorecard(),
  test_dice,
  active_player = TRUE,
  action = "white_sum",
  future_points_weight = 0.5
)

expect_true(
  isTRUE(all.equal(default_moves, explicit_moves)),
  info = "The default future-points weight should be 0.5."
)
expect_true(
  identical(names(default_moves), c("rank", "move_score", "action", "row", "number")),
  info = "The ranked result should have the documented columns."
)
expect_true(
  nrow(default_moves) > 0L && all(is.finite(default_moves$move_score)),
  info = "Legal moves should receive finite heuristic scores."
)

all_locked_dice <- c(
  white1 = 1L,
  white2 = 1L,
  red = NA_integer_,
  yellow = NA_integer_,
  green = NA_integer_,
  blue = NA_integer_
)
no_moves <- best_personal_move(
  empty_scorecard(c("red", "yellow", "green", "blue")),
  all_locked_dice,
  active_player = FALSE
)
expect_true(
  nrow(no_moves) == 0L && identical(names(no_moves), names(default_moves)),
  info = "No legal marks should return an empty result with the documented columns."
)

invalid_weight <- tryCatch(
  {
    best_personal_move(
      empty_scorecard(),
      test_dice,
      active_player = TRUE,
      future_points_weight = 1.1
    )
    FALSE
  },
  error = function(error) TRUE
)
expect_true(
  invalid_weight,
  info = "Weights outside [0, 1] should be rejected."
)
