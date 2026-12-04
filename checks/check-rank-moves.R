#Run this script from the qwixxcalc package folder with:
#Rscript check-rank-moves.R

source(file.path("R", "legal_moves.R"))
source(file.path("R", "dice_probabilities.R"))
source(file.path("R", "validate_inputs.R"))
source(file.path("R", "rank_moves.R"))
source(file.path("R", "best_personal_move.R"))
source(file.path("R", "scoring.R"))
source(file.path("R", "strategy_baseline.R"))
source(file.path("R", "game_simulator.R"))

results <- character()
log_lines <- character()

record_result <- function(line) {
  cat(line, "\n")
  log_lines <<- c(log_lines, line)
}

run_check <- function(label, test_function) {
  result <- tryCatch(
    {
      test_function()
      NULL
    },
    error = function(error) error
  )

  if (is.null(result)) {
    record_result(paste("PASS:", label))
    results[label] <<- "PASS"
  } else {
    record_result(paste("FAIL:", label, "-", conditionMessage(result)))
    results[label] <<- "FAIL"
  }
}

expect_true <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
}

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

test_dice <- function() {
  c(
    white1 = 2L,
    white2 = 3L,
    red = 1L,
    yellow = 1L,
    green = NA_integer_,
    blue = 4L
  )
}

reference_future_turn_summary <- function(scorecard, active_player) {
  if (active_player) {
    outcomes <- .qwixx_joint_turn_outcomes(scorecard$locked_rows)
  } else {
    outcomes <- expand.grid(
      white1 = 1:6,
      white2 = 1:6,
      KEEP.OUT.ATTRS = FALSE
    )
    outcomes$probability <- rep(1 / 36, nrow(outcomes))
  }

  expected_gain <- 0
  no_mark_probability <- 0
  for (i in seq_len(nrow(outcomes))) {
    dice <- stats::setNames(
      rep(NA_integer_, length(c("white1", "white2", .qwixx_colors))),
      c("white1", "white2", .qwixx_colors)
    )
    dice[["white1"]] <- as.integer(outcomes$white1[[i]])
    dice[["white2"]] <- as.integer(outcomes$white2[[i]])
    for (color in setdiff(.qwixx_colors, scorecard$locked_rows)) {
      if (active_player) {
        dice[[color]] <- as.integer(outcomes[[color]][[i]])
      }
    }

    gain <- .qwixx_best_future_turn_gain(scorecard, dice, active_player)
    expected_gain <- expected_gain + outcomes$probability[[i]] * gain
    if (gain == 0) {
      no_mark_probability <- no_mark_probability + outcomes$probability[[i]]
    }
  }

  list(
    expected_gain = expected_gain,
    no_mark_probability = no_mark_probability
  )
}

run_check("The public ranker defaults to future-points weight 0.5", function() {
  scorecard <- empty_scorecard("green")
  dice <- test_dice()
  default_result <- best_personal_move(
    scorecard,
    dice,
    active_player = TRUE,
    action = "white_sum"
  )
  explicit_result <- best_personal_move(
    scorecard,
    dice,
    active_player = TRUE,
    action = "white_sum",
    future_points_weight = 0.5
  )

  expect_true(
    isTRUE(all.equal(default_result, explicit_result)),
    "The public default should use the validated 0.5 future-points weight."
  )
})

run_check("The ranked result has the agreed columns and dice descriptions", function() {
  scorecard <- empty_scorecard("green")
  scorecard$marks$blue <- 5L
  moves <- enumerate_legal_moves(scorecard, test_dice(), active_player = FALSE)
  ranked <- rank_moves(moves, scorecard, 2L, test_dice(), FALSE)

  expect_true(
    identical(names(ranked), c("rank", "move_score", "action", "row", "number")) &&
      all(ranked$action %in% c("white(2)+white(3)")) &&
      all(ranked$row %in% c("red", "yellow")) &&
      all(ranked$number == 5L),
    "The ranking should use the agreed five columns and describe the dice used."
  )
})

run_check("Future joint outcomes combine symmetric white-die rolls exactly", function() {
  outcomes <- .qwixx_joint_turn_outcomes(character())
  expected_probabilities <- ifelse(
    outcomes$white1 == outcomes$white2,
    1 / 36,
    2 / 36
  ) / 6^4

  expect_true(
    nrow(outcomes) == 21L * 6^4 &&
      abs(sum(outcomes$probability) - 1) < 1e-12 &&
      isTRUE(all.equal(outcomes$probability, expected_probabilities)),
    "Collapsing white-die order should preserve the exact joint distribution."
  )
})

run_check("Vectorized future-turn summaries match exhaustive calculations", function() {
  scorecards <- list(empty_scorecard(c("red", "blue")), empty_scorecard("red"))
  scorecards[[1L]]$marks$yellow <- c(2L, 4L, 6L, 8L, 10L)
  scorecards[[1L]]$marks$green <- c(12L, 10L, 8L)
  scorecards[[2L]]$marks$yellow <- c(2L, 4L, 6L, 8L, 10L)
  scorecards[[2L]]$marks$green <- c(12L, 10L, 8L)
  scorecards[[2L]]$marks$blue <- c(12L, 10L)

  for (scorecard in scorecards) {
    for (active_player in c(FALSE, TRUE)) {
      optimized <- .qwixx_future_turn_summary(scorecard, active_player)
      exhaustive <- reference_future_turn_summary(scorecard, active_player)
      expect_true(
        isTRUE(all.equal(optimized, exhaustive, tolerance = 1e-12)),
        paste(
          "The vectorized summary should match the exhaustive result for",
          if (active_player) "an active player." else "a non-active player."
        )
      )
    }
  }
})

run_check("The expected horizon changes with player count", function() {
  scorecard <- empty_scorecard("red")
  active_gain <- .qwixx_future_turn_summary(scorecard, TRUE)$expected_gain
  inactive_gain <- .qwixx_future_turn_summary(scorecard, FALSE)$expected_gain
  future_points <- vapply(2:5, function(n_players) {
    .qwixx_future_value(
      scorecard,
      n_players,
      active_player = FALSE
    )$expected_points
  }, numeric(1))
  expected_points <- c(
    12 * active_gain + 11 * inactive_gain,
    10 * active_gain + 19 * inactive_gain,
    9 * active_gain + 26 * inactive_gain,
    0.6 * (8 * active_gain + 33 * inactive_gain) +
      0.4 * (9 * active_gain + 32 * inactive_gain)
  )

  expect_true(
    isTRUE(all.equal(future_points, expected_points)) &&
      all(diff(future_points) > 0),
    "The 24, 30, 36, and 42 total-turn horizons should yield the expected active and non-active turn counts."
  )
})

run_check("A second row lock ends the future turn before another mark", function() {
  scorecard <- empty_scorecard("red")
  scorecard$marks$yellow <- c(2L, 4L, 6L, 8L, 10L)
  scorecard$marks$green <- 12L
  scorecard$marks$blue <- 12L
  dice <- c(
    white1 = 6L,
    white2 = 6L,
    red = NA_integer_,
    yellow = 6L,
    green = 1L,
    blue = 2L
  )

  gain <- .qwixx_best_future_turn_gain(scorecard, dice, active_player = TRUE)

  expect_true(
    isTRUE(all.equal(gain, 13)),
    "The only white-sum lock should end the turn immediately after its 13-point gain."
  )
})

run_check("Symmetric row choices receive equal scores and tied ranks", function() {
  scorecard <- empty_scorecard("green")
  scorecard$marks$blue <- 5L
  moves <- enumerate_legal_moves(scorecard, test_dice(), active_player = FALSE)
  ranked <- rank_moves(moves, scorecard, 2L, test_dice(), FALSE)

  expect_true(
    nrow(ranked) == 2L &&
      length(unique(ranked$rank)) == 1L &&
      isTRUE(all.equal(ranked$move_score[[1L]], ranked$move_score[[2L]])),
    "Equivalent red and yellow opportunities should tie."
  )
})

run_check("A non-active pass is available but does not create a penalty", function() {
  scorecard <- empty_scorecard("green")
  scorecard$marks$blue <- 5L
  ranked <- best_personal_move(
    scorecard,
    test_dice(),
    active_player = FALSE,
    action = "white_sum"
  )
  pass_choice <- ranked[ranked$action == "pass", , drop = FALSE]

  expect_true(
    nrow(pass_choice) == 1L &&
      nrow(ranked) == 3L &&
      pass_choice$move_score[[1L]] == 0 &&
      is.na(pass_choice$row[[1L]]) &&
      is.na(pass_choice$number[[1L]]),
    "A non-active player may pass, but the pass has no penalty cost."
  )
})

run_check("Expected future penalties use the correct probability and cap", function() {
  capped_penalties <- .qwixx_expected_capped_penalties(
    no_mark_probability = 0.5,
    n_active_turns = 3L,
    remaining_boxes = 2L
  )
  uncapped_penalties <- .qwixx_expected_capped_penalties(
    no_mark_probability = 0.5,
    n_active_turns = 3L,
    remaining_boxes = 4L
  )

  expect_true(
    abs(capped_penalties - 1.375) < 1e-12 &&
      abs(uncapped_penalties - 1.5) < 1e-12,
    "Three Bernoulli penalty opportunities with probability 0.5 have mean 1.5, capped at two boxes to 1.375."
  )
})

run_check("A row-closing mark uses the final mark and lock value", function() {
  scorecard <- empty_scorecard("yellow")
  scorecard$marks$red <- c(2L, 4L, 6L, 8L, 10L)
  dice <- c(
    white1 = 6L,
    white2 = 6L,
    red = 1L,
    yellow = NA_integer_,
    green = 3L,
    blue = 4L
  )
  moves <- enumerate_legal_moves(scorecard, dice, active_player = FALSE)
  ranked <- rank_moves(moves, scorecard, 2L, dice, FALSE)
  red_close <- ranked[ranked$row == "red" & ranked$number == 12L, , drop = FALSE]

  expect_true(
    nrow(red_close) == 1L && is.finite(red_close$move_score[[1L]]),
    "The legal final mark should receive a finite move score."
  )
})

run_check("The active first action includes its best available second action", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- c(2L, 4L, 6L, 8L, 10L)
  scorecard$marks$yellow <- c(2L, 3L, 4L, 5L, 6L)
  dice <- c(
    white1 = 6L,
    white2 = 6L,
    red = 6L,
    yellow = 2L,
    green = 3L,
    blue = 1L
  )
  moves <- enumerate_legal_moves(scorecard, dice, active_player = TRUE)
  ranked <- rank_moves(moves, scorecard, 2L, dice, TRUE)
  close_move <- ranked[
    ranked$row == "red" & ranked$number == 12L &
      ranked$action == "white(6)+white(6)",
    ,
    drop = FALSE
  ]
  baseline_future <- .qwixx_future_value(scorecard, 2L, TRUE)
  after_first <- .qwixx_scorecard_after_mark(scorecard, "red", 12L)$scorecard
  after_first_dice <- dice
  after_first_dice[["red"]] <- NA_integer_
  after_first_future <- .qwixx_future_value(after_first, 2L, TRUE)
  expected_second_delta <- .qwixx_best_second_action_delta(
    after_first,
    after_first_dice,
    2L,
    after_first_future,
    marked_this_turn = TRUE
  )

  expect_true(
    nrow(close_move) == 1L &&
      is.finite(close_move$move_score[[1L]]) &&
      abs(close_move$move_score[[1L]] - (
        13 + after_first_future$expected_points - baseline_future$expected_points -
          5 * (after_first_future$expected_penalties -
            baseline_future$expected_penalties)
          + expected_second_delta
      )) < 1e-10,
    "The first-action score should include the best legal second action after the lock."
  )
})

run_check("No legal marks return an empty result with the agreed columns", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- 7L
  scorecard$marks$yellow <- 7L
  scorecard$marks$green <- 5L
  scorecard$marks$blue <- 5L
  dice <- c(
    white1 = 2L,
    white2 = 3L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )
  moves <- enumerate_legal_moves(scorecard, dice, active_player = FALSE)
  ranked <- rank_moves(moves, scorecard, 2L, dice, FALSE)

  expect_true(
    nrow(ranked) == 0L &&
      identical(names(ranked), c("rank", "move_score", "action", "row", "number")),
    "No legal moves should produce a zero-row result with the agreed columns."
  )
})

run_check("The active player can compare taking a penalty with legal marks", function() {
  scorecard <- empty_scorecard()
  scorecard$marks$red <- 7L
  scorecard$marks$yellow <- 7L
  scorecard$marks$green <- 5L
  scorecard$marks$blue <- 5L
  dice <- c(
    white1 = 2L,
    white2 = 3L,
    red = 1L,
    yellow = 2L,
    green = 3L,
    blue = 4L
  )
  ranked <- best_personal_move(
    scorecard,
    dice,
    active_player = TRUE,
    action = "white_plus_color",
    marked_this_turn = FALSE
  )

  expect_true(
    nrow(ranked) == 1L &&
      ranked$action[[1L]] == "pass" &&
      is.na(ranked$row[[1L]]) &&
      is.na(ranked$number[[1L]]) &&
      is.finite(ranked$move_score[[1L]]),
    "When no second-action mark is legal, the active player should receive a scored penalty choice."
  )
})

run_check("The active second-action ranking includes pass beside a legal mark", function() {
  scorecard <- empty_scorecard("red")
  scorecard$marks$yellow <- 8L
  scorecard$marks$green <- 7L
  scorecard$marks$blue <- 8L
  dice <- c(
    white1 = 6L,
    white2 = 6L,
    red = NA_integer_,
    yellow = 1L,
    green = 1L,
    blue = 1L
  )
  ranked <- best_personal_move(
    scorecard,
    dice,
    active_player = TRUE,
    action = "white_plus_color",
    marked_this_turn = FALSE
  )

  expect_true(
    nrow(ranked) == 2L &&
      setequal(ranked$action, c("pass", "white(6)+blue(1)")) &&
      all(is.finite(ranked$move_score)),
    "The active player should compare taking a penalty with the legal blue 7 mark."
  )
})

run_check("The simulator honors a ranked pass when legal moves are listed too", function() {
  ranked_pass_strategy <- function(
      scorecard,
      dice,
      active_player,
      action,
      marked_this_turn = FALSE,
      ...) {
    move_description <- if (action == "white_sum") {
      "white(2)+white(3)"
    } else {
      "white(2)+red(1)"
    }
    data.frame(
      rank = c(1L, 2L),
      move_score = c(0, -1),
      action = c("pass", move_description),
      row = c(NA_character_, "red"),
      number = c(NA_integer_, 3L),
      stringsAsFactors = FALSE
    )
  }

  game <- simulate_game(
    ranked_pass_strategy,
    ranked_pass_strategy,
    seed = 624L,
    starting_player = 1L
  )
  all_actions_passed <- all(vapply(game$history, function(round_record) {
    all(vapply(round_record$white_sum_moves, function(move) {
      move$action[[1L]] == "pass"
    }, logical(1))) &&
      round_record$white_plus_color_move$action[[1L]] == "pass"
  }, logical(1)))

  expect_true(
    game$termination == "four_penalties" && all_actions_passed,
    "The simulator should recognize a top-ranked pass alongside marked-move choices."
  )
})

run_check("Scorecard validation accepts valid states and rejects out-of-order marks", function() {
  valid_scorecard <- empty_scorecard()
  validate_scorecard(valid_scorecard)

  invalid_scorecard <- empty_scorecard()
  invalid_scorecard$marks$red <- c(4L, 2L)
  validation_error <- tryCatch(
    validate_scorecard(invalid_scorecard),
    error = function(error) error
  )

  expect_true(
    inherits(validation_error, "error"),
    "Marks must appear in legal left-to-right row order."
  )
})

summary_line <- paste(
  sum(results == "PASS"),
  "of",
  length(results),
  "checks passed."
)
record_result("")
record_result(summary_line)
# writeLines(log_lines, "check-rank-moves-results.txt")

failed_checks <- names(results)[results == "FAIL"]
if (length(failed_checks) > 0L) {
  stop(
    paste("Checks failed:", paste(failed_checks, collapse = "; ")),
    call. = FALSE
  )
}
