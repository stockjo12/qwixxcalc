#Immediate Points from Marking One Number
.qwixx_immediate_mark_gain <- function(scorecard, color, number) {
  row_marks <- scorecard$marks[[color]]
  row_values <- .qwixx_row_values[[color]]
  n_marks <- length(row_marks)

  if (number == tail(row_values, 1L)) {
    #The final number and the lock each count as one cross.
    return(as.numeric(2L * n_marks + 3L))
  }

  as.numeric(n_marks + 1L)
}

#Applying One Mark to a Temporary Future-Turn Scorecard
.qwixx_scorecard_after_mark <- function(scorecard, color, number) {
  updated_scorecard <- scorecard
  updated_scorecard$marks[[color]] <- c(
    updated_scorecard$marks[[color]],
    as.integer(number)
  )

  row_values <- .qwixx_row_values[[color]]
  locks_row <- number == tail(row_values, 1L)
  if (locks_row) {
    updated_scorecard$locked_rows <- unique(c(
      updated_scorecard$locked_rows,
      color
    ))
  }

  list(scorecard = updated_scorecard, locks_row = locks_row)
}

#Best Immediate Points from One Future Turn Outcome
.qwixx_best_future_turn_gain <- function(scorecard, dice, active_player) {
  white_sum <- dice[["white1"]] + dice[["white2"]]
  white_colors <- .qwixx_colors[vapply(.qwixx_colors, function(color) {
    .is_legal_qwixx_mark(
      color,
      white_sum,
      scorecard$marks,
      scorecard$locked_rows
    )
  }, logical(1))]

  if (!active_player) {
    if (length(white_colors) == 0L) {
      return(0)
    }
    return(max(vapply(white_colors, function(color) {
      .qwixx_immediate_mark_gain(scorecard, color, white_sum)
    }, numeric(1))))
  }

  #The active player may pass the first action if that leaves a better second
  #action available. Include passing as one of the first-action choices.
  first_colors <- c(NA_character_, white_colors)
  combined_gains <- vapply(first_colors, function(first_color) {
    updated_scorecard <- scorecard
    dice_after_first <- dice
    first_gain <- 0

    if (!is.na(first_color)) {
      first_gain <- .qwixx_immediate_mark_gain(
        scorecard,
        first_color,
        white_sum
      )
      mark_result <- .qwixx_scorecard_after_mark(
        scorecard,
        first_color,
        white_sum
      )
      updated_scorecard <- mark_result$scorecard
      if (mark_result$locks_row) {
        dice_after_first[[first_color]] <- NA_integer_
      }
    }

    if (length(updated_scorecard$locked_rows) >= 2L) {
      return(first_gain)
    }

    second_gains <- unlist(lapply(
      setdiff(.qwixx_colors, updated_scorecard$locked_rows),
      function(color) {
        if (is.na(dice_after_first[[color]])) {
          return(numeric())
        }

        second_numbers <- c(
          dice_after_first[["white1"]] + dice_after_first[[color]],
          dice_after_first[["white2"]] + dice_after_first[[color]]
        )
        second_numbers <- second_numbers[vapply(second_numbers, function(number) {
          .is_legal_qwixx_mark(
            color,
            number,
            updated_scorecard$marks,
            updated_scorecard$locked_rows
          )
        }, logical(1))]

        if (length(second_numbers) == 0L) {
          return(numeric())
        }
        vapply(second_numbers, function(number) {
          .qwixx_immediate_mark_gain(updated_scorecard, color, number)
        }, numeric(1))
      }
    ), use.names = FALSE)

    first_gain + if (length(second_gains) == 0L) 0 else max(second_gains)
  }, numeric(1))

  max(combined_gains)
}

#Joint Future Outcomes with Symmetric White-Dice Pairs Combined
.qwixx_joint_turn_outcomes <- function(locked_rows) {
  white_pairs <- expand.grid(
    white1 = 1:6,
    white2 = 1:6,
    KEEP.OUT.ATTRS = FALSE
  )
  white_pairs <- white_pairs[white_pairs$white1 <= white_pairs$white2, , drop = FALSE]
  white_pairs$probability <- ifelse(
    white_pairs$white1 == white_pairs$white2,
    1 / 36,
    2 / 36
  )

  colored_dice <- setdiff(.qwixx_colors, locked_rows)
  if (length(colored_dice) > 0L) {
    colored_outcomes <- expand.grid(
      rep(list(1:6), length(colored_dice)),
      KEEP.OUT.ATTRS = FALSE
    )
    names(colored_outcomes) <- colored_dice
  } else {
    colored_outcomes <- data.frame(.placeholder = 1L)
  }

  white_index <- rep(seq_len(nrow(white_pairs)), each = nrow(colored_outcomes))
  colored_index <- rep(seq_len(nrow(colored_outcomes)), times = nrow(white_pairs))
  outcomes <- cbind(
    white_pairs[white_index, c("white1", "white2"), drop = FALSE],
    colored_outcomes[colored_index, , drop = FALSE]
  )
  for (color in locked_rows) {
    outcomes[[color]] <- NA_integer_
  }
  outcomes$.placeholder <- NULL
  outcomes <- outcomes[c("white1", "white2", .qwixx_colors)]
  outcomes$probability <- rep(white_pairs$probability, each = nrow(colored_outcomes)) /
    nrow(colored_outcomes)
  outcomes
}

#Expected Immediate Points over One Future Turn
.qwixx_future_turn_summary <- function(scorecard, active_player) {
  if (!is.logical(active_player) ||
      length(active_player) != 1L ||
      is.na(active_player)) {
    stop("active_player must be one non-missing logical value", call. = FALSE)
  }

  white_pairs <- expand.grid(
    white1 = 1:6,
    white2 = 1:6,
    KEEP.OUT.ATTRS = FALSE
  )
  white_pairs <- white_pairs[
    white_pairs$white1 <= white_pairs$white2,
    ,
    drop = FALSE
  ]
  white_pairs$probability <- ifelse(
    white_pairs$white1 == white_pairs$white2,
    1 / 36,
    2 / 36
  )

  unlocked_colors <- setdiff(.qwixx_colors, scorecard$locked_rows)
  if (!active_player) {
    color_outcomes <- NULL
  } else if (length(unlocked_colors) == 0L) {
    color_outcomes <- data.frame(.placeholder = 1L)
  } else {
    color_outcomes <- expand.grid(
      rep(list(1:6), length(unlocked_colors)),
      KEEP.OUT.ATTRS = FALSE
    )
    names(color_outcomes) <- unlocked_colors
  }

  n_color_outcomes <- if (active_player) nrow(color_outcomes) else 1L
  expected_gain <- 0
  no_mark_probability <- 0

  for (i in seq_len(nrow(white_pairs))) {
    white1 <- as.integer(white_pairs$white1[[i]])
    white2 <- as.integer(white_pairs$white2[[i]])
    white_sum <- white1 + white2

    if (!active_player) {
      legal_colors <- unlocked_colors[vapply(unlocked_colors, function(color) {
        .is_legal_qwixx_mark(
          color,
          white_sum,
          scorecard$marks,
          scorecard$locked_rows
        )
      }, logical(1))]
      gain <- if (length(legal_colors) == 0L) {
        0
      } else {
        max(vapply(legal_colors, function(color) {
          .qwixx_immediate_mark_gain(scorecard, color, white_sum)
        }, numeric(1)))
      }
      expected_gain <- expected_gain + white_pairs$probability[[i]] * gain
      if (gain == 0) {
        no_mark_probability <- no_mark_probability + white_pairs$probability[[i]]
      }
      next
    }

    best_gains <- numeric(n_color_outcomes)
    first_colors <- unlocked_colors[vapply(unlocked_colors, function(color) {
      .is_legal_qwixx_mark(
        color,
        white_sum,
        scorecard$marks,
        scorecard$locked_rows
      )
    }, logical(1))]
    first_choices <- c(NA_character_, first_colors)

    for (first_color in first_choices) {
      updated_scorecard <- scorecard
      first_gain <- 0
      if (!is.na(first_color)) {
        first_gain <- .qwixx_immediate_mark_gain(
          scorecard,
          first_color,
          white_sum
        )
        updated_scorecard <- .qwixx_scorecard_after_mark(
          scorecard,
          first_color,
          white_sum
        )$scorecard
      }

      if (length(updated_scorecard$locked_rows) >= 2L) {
        turn_gains <- rep(first_gain, n_color_outcomes)
      } else {
        second_best <- numeric(n_color_outcomes)
        second_colors <- setdiff(
          unlocked_colors,
          updated_scorecard$locked_rows
        )

        for (color in second_colors) {
          die_faces <- as.integer(color_outcomes[[color]])
          first_second_gain <- .qwixx_legal_gain_vector(
            color,
            white1 + die_faces,
            updated_scorecard$marks
          )
          second_second_gain <- .qwixx_legal_gain_vector(
            color,
            white2 + die_faces,
            updated_scorecard$marks
          )
          second_best <- pmax(
            second_best,
            first_second_gain,
            second_second_gain
          )
        }
        turn_gains <- first_gain + second_best
      }

      best_gains <- pmax(best_gains, turn_gains)
    }

    expected_gain <- expected_gain + white_pairs$probability[[i]] *
      mean(best_gains)
    no_mark_probability <- no_mark_probability + white_pairs$probability[[i]] *
      mean(best_gains == 0)
  }

  #The outcome weights can sum a few machine-precision units above one.
  #Clamp only that rounding error; larger violations indicate a calculation bug.
  probability_tolerance <- 1e-12
  if (!is.finite(no_mark_probability) ||
      no_mark_probability < -probability_tolerance ||
      no_mark_probability > 1 + probability_tolerance) {
    stop("calculated no-mark probability is outside [0, 1]", call. = FALSE)
  }
  no_mark_probability <- min(1, max(0, no_mark_probability))

  list(expected_gain = expected_gain, no_mark_probability = no_mark_probability)
}

#Vectorized Legal-Move Scores for a Set of Candidate Numbers
.qwixx_legal_gain_vector <- function(color, numbers, marks) {
  row_values <- .qwixx_row_values[[color]]
  positions <- match(numbers, row_values)
  last_position <- if (length(marks[[color]]) == 0L) {
    0L
  } else {
    max(match(marks[[color]], row_values))
  }
  is_final_number <- numbers == tail(row_values, 1L)
  legal <- !is.na(positions) & positions > last_position &
    (!is_final_number | length(marks[[color]]) >= 5L)
  gains <- numeric(length(numbers))
  gains[legal & !is_final_number] <- length(marks[[color]]) + 1L
  gains[legal & is_final_number] <- 2L * length(marks[[color]]) + 3L
  gains
}

.qwixx_expected_future_turn_gain <- function(scorecard, active_player) {
  .qwixx_future_turn_summary(scorecard, active_player)$expected_gain
}

#Expected Capped Penalties over Future Active Turns
.qwixx_expected_capped_penalties <- function(
    no_mark_probability,
    n_active_turns,
    remaining_boxes) {
  if (n_active_turns <= 0L || remaining_boxes <= 0L) {
    return(0)
  }

  probability_tolerance <- 1e-12
  if (!is.numeric(no_mark_probability) ||
      length(no_mark_probability) != 1L ||
      !is.finite(no_mark_probability) ||
      no_mark_probability < -probability_tolerance ||
      no_mark_probability > 1 + probability_tolerance) {
    stop("no_mark_probability must be a valid probability", call. = FALSE)
  }
  no_mark_probability <- min(1, max(0, no_mark_probability))

  penalty_counts <- 0:n_active_turns
  probabilities <- stats::dbinom(
    penalty_counts,
    size = n_active_turns,
    prob = no_mark_probability
  )
  sum(pmin(penalty_counts, remaining_boxes) * probabilities)
}

#Expected Future Value over the Remaining Game Horizon
.qwixx_future_value <- function(scorecard, n_players, active_player) {
  if (length(scorecard$locked_rows) >= 2L || scorecard$penalties >= 4L) {
    return(list(expected_points = 0, expected_penalties = 0))
  }

  total_turns <- c(`2` = 24L, `3` = 30L, `4` = 36L, `5` = 42L)[[as.character(n_players)]]
  expected_active_turns <- total_turns / n_players
  lower_active_turns <- floor(expected_active_turns)
  upper_active_turns <- ceiling(expected_active_turns)
  upper_weight <- expected_active_turns - lower_active_turns
  if (upper_active_turns == lower_active_turns) {
    horizon <- data.frame(
      active_turns = lower_active_turns,
      weight = 1
    )
  } else {
    horizon <- data.frame(
      active_turns = c(lower_active_turns, upper_active_turns),
      weight = c(1 - upper_weight, upper_weight)
    )
  }

  active_summary <- .qwixx_future_turn_summary(scorecard, TRUE)
  inactive_summary <- .qwixx_future_turn_summary(scorecard, FALSE)
  remaining_boxes <- 4L - as.integer(scorecard$penalties)

  expected_points <- 0
  expected_penalties <- 0
  for (i in seq_len(nrow(horizon))) {
    active_turns <- as.integer(horizon$active_turns[[i]]) -
      as.integer(active_player)
    inactive_turns <- total_turns - as.integer(horizon$active_turns[[i]]) -
      as.integer(!active_player)

    expected_points <- expected_points + horizon$weight[[i]] * (
      active_turns * active_summary$expected_gain +
        inactive_turns * inactive_summary$expected_gain
    )
    expected_penalties <- expected_penalties + horizon$weight[[i]] *
      .qwixx_expected_capped_penalties(
        active_summary$no_mark_probability,
        active_turns,
        remaining_boxes
      )
  }

  list(
    expected_points = expected_points,
    expected_penalties = expected_penalties
  )
}

#Best Score Change from the Active Player's Second Action
.qwixx_best_second_action_delta <- function(
    scorecard,
    dice,
    n_players,
    baseline_future,
    marked_this_turn = TRUE,
    future_points_weight = 1.0) {
  if (length(scorecard$locked_rows) >= 2L || scorecard$penalties >= 4L) {
    return(0)
  }

  moves <- enumerate_legal_moves(scorecard, dice, active_player = TRUE)
  moves <- moves[moves$action == "white_plus_color", , drop = FALSE]
  move_deltas <- if (nrow(moves) == 0L) numeric() else vapply(seq_len(nrow(moves)), function(i) {
    mark_result <- .qwixx_scorecard_after_mark(
      scorecard,
      moves$color[[i]],
      moves$number[[i]]
    )
    candidate_future <- .qwixx_future_value(
      mark_result$scorecard,
      n_players,
      active_player = TRUE
    )
    .qwixx_immediate_mark_gain(
      scorecard,
      moves$color[[i]],
      moves$number[[i]]
    ) +
      future_points_weight * (
        candidate_future$expected_points - baseline_future$expected_points
      ) -
      5 * (candidate_future$expected_penalties - baseline_future$expected_penalties)
  }, numeric(1))

  pass_delta <- if (marked_this_turn) {
    0
  } else {
    .qwixx_penalty_choice_value(
      scorecard, n_players, baseline_future, future_points_weight
    )
  }
  max(c(pass_delta, move_deltas))
}

#Expected Value of Taking a Penalty on the Current Active Turn
.qwixx_penalty_choice_value <- function(
    scorecard, n_players, baseline_future, future_points_weight = 1.0) {
  penalized_scorecard <- scorecard
  penalized_scorecard$penalties <- as.integer(scorecard$penalties + 1L)
  penalized_future <- .qwixx_future_value(
    penalized_scorecard,
    n_players,
    active_player = TRUE
  )

  -5 + future_points_weight * (
    penalized_future$expected_points - baseline_future$expected_points
  ) - 5 * (
    penalized_future$expected_penalties - baseline_future$expected_penalties
  )
}

#Creating the Dice Description for the Returned Move Table
.qwixx_describe_action <- function(move, dice) {
  if (move$action[[1L]] == "white_sum") {
    return(paste0(
      "white(", dice[["white1"]], ")+white(", dice[["white2"]], ")"
    ))
  }

  white_die <- move$white_dice[[1L]]
  color <- move$colored_die[[1L]]
  paste0(
    "white(", dice[[white_die]], ")+", color, "(", dice[[color]], ")"
  )
}

rank_moves <- function(
    moves,
    scorecard,
    n_players,
    dice,
    active_player,
    action = NULL,
    marked_this_turn = FALSE,
    future_points_weight = 1.0) {
  if (!is.data.frame(moves) ||
      !all(c("action", "color", "number", "white_dice", "colored_die") %in% names(moves))) {
    stop("moves must contain the legal-move columns", call. = FALSE)
  }
  validate_n_players(n_players)
  validate_active_player(active_player)
  .validate_legal_move_inputs(scorecard, dice, active_player)
  if (!is.null(action) &&
      (!is.character(action) ||
       length(action) != 1L ||
       is.na(action) ||
       !action %in% c("white_sum", "white_plus_color"))) {
    stop("action must be NULL, 'white_sum', or 'white_plus_color'", call. = FALSE)
  }
  if (!is.logical(marked_this_turn) ||
      length(marked_this_turn) != 1L ||
      is.na(marked_this_turn)) {
    stop("marked_this_turn must be one non-missing logical value", call. = FALSE)
  }
  if (!is.numeric(future_points_weight) ||
      length(future_points_weight) != 1L ||
      is.na(future_points_weight) ||
      !is.finite(future_points_weight) ||
      future_points_weight < 0 ||
      future_points_weight > 1) {
    stop("future_points_weight must be one finite number from 0 to 1", call. = FALSE)
  }

  if (!is.null(action)) {
    moves <- moves[moves$action == action, , drop = FALSE]
  }

  output_columns <- c("rank", "move_score", "action", "row", "number")
  if (nrow(moves) == 0L && is.null(action)) {
    return(data.frame(
      rank = integer(),
      move_score = numeric(),
      action = character(),
      row = character(),
      number = integer(),
      stringsAsFactors = FALSE
    )[output_columns])
  }

  #A candidate's future-value change jointly reflects its skipped spaces and
  #the other rows that can still use the same future dice outcomes. The weight
  #lets experiments reduce reliance on the approximate future-points estimate.
  baseline_future <- .qwixx_future_value(scorecard, n_players, active_player)
  move_scores <- numeric(nrow(moves))
  for (i in seq_len(nrow(moves))) {
    color <- moves$color[[i]]
    number <- moves$number[[i]]
    current_gain <- .qwixx_immediate_mark_gain(scorecard, color, number)
    mark_result <- .qwixx_scorecard_after_mark(scorecard, color, number)
    updated_scorecard <- mark_result$scorecard
    updated_dice <- dice
    if (mark_result$locks_row) {
      updated_dice[[color]] <- NA_integer_
    }

    candidate_future <- .qwixx_future_value(
      updated_scorecard,
      n_players,
      active_player
    )
    move_score <- current_gain +
      future_points_weight * (
        candidate_future$expected_points - baseline_future$expected_points
      ) - 5 * (
        candidate_future$expected_penalties - baseline_future$expected_penalties
      )

    if (isTRUE(active_player) && moves$action[[i]] == "white_sum") {
      move_score <- move_score + .qwixx_best_second_action_delta(
        updated_scorecard,
        updated_dice,
        n_players,
        candidate_future,
        marked_this_turn = TRUE,
        future_points_weight = future_points_weight
      )
    }
    move_scores[[i]] <- move_score
  }

  pass_score <- NULL
  if (!is.null(action)) {
    if (isTRUE(active_player) && action == "white_sum") {
      pass_score <- max(
        .qwixx_best_second_action_delta(
          scorecard,
          dice,
          n_players,
          baseline_future,
          marked_this_turn = FALSE,
          future_points_weight = future_points_weight
        )
      )
    } else if (isTRUE(active_player) &&
               action == "white_plus_color" &&
               !marked_this_turn) {
      pass_score <- .qwixx_penalty_choice_value(
        scorecard,
        n_players,
        baseline_future,
        future_points_weight
      )
    } else {
      pass_score <- 0
    }
    move_scores <- c(move_scores, pass_score)
  }

  action_descriptions <- if (nrow(moves) == 0L) {
    character()
  } else {
    vapply(seq_len(nrow(moves)), function(i) {
      .qwixx_describe_action(moves[i, , drop = FALSE], dice)
    }, character(1))
  }
  result <- data.frame(
    rank = rank(-round(move_scores, 10L), ties.method = "min"),
    move_score = move_scores,
    action = c(action_descriptions, if (!is.null(action)) "pass"),
    row = c(as.character(moves$color), if (!is.null(action)) NA_character_),
    number = c(as.integer(moves$number), if (!is.null(action)) NA_integer_),
    stringsAsFactors = FALSE
  )
  result <- result[order(result$rank, seq_len(nrow(result))), , drop = FALSE]
  rownames(result) <- NULL
  result
}
