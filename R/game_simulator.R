#Rules Notes for the Game Simulator
#Rules source: QWIXX 01_rules.pdf.
#
#At the start of the game, the first player to roll a 6 becomes the active
#player. After each round, the active role passes to the player on the left.
#The active player rolls all dice that remain in play.
#
#In the first action, the active player announces the sum of the two white
#dice. Every player may mark that sum in one unlocked color row if it is legal
#for that player's scorecard. Each player makes this choice independently.
#
#In the second action, only the active player may choose one white die and one
#colored die. The sum can be marked only in the row matching the colored die,
#and only if the mark is legal.
#
#After both actions, the active player takes a penalty if they marked no number
#during either action. A non-active player does not take a penalty for passing.
#
#The game ends immediately when a player marks their fourth penalty or when
#two color rows are locked and their dice are removed.
#
#If the first action locks a row, another player with at least five prior marks
#in that row may lock the same row during that action.
#Resolve every player's first-action mark before checking whether two rows
#have become locked. More than two rows can lock in the same action.

#Recognizing a Pass or No-Move Result
.is_pass_result <- function(move) {
  if (is.null(move)) {
    return(TRUE)
  }

  if (!is.data.frame(move)) {
    stop("each move must be a one-row data frame, an empty data frame, or NULL", call. = FALSE)
  }

  if (nrow(move) == 0L) {
    return(TRUE)
  }

  if (nrow(move) != 1L || !"action" %in% names(move)) {
    stop("each selected move must have one row and an action column", call. = FALSE)
  }

  identical(as.character(move$action[[1L]]), "pass")
}

#Applying All Players' Choices for One Action
.apply_qwixx_action <- function(
    scorecards,
    moves,
    action,
    active_player_index) {
  if (!is.list(scorecards) ||
      length(scorecards) < 2L ||
      length(scorecards) > 5L) {
    stop("scorecards must be a list for 2 to 5 players", call. = FALSE)
  }

  if (!is.list(moves) || length(moves) != length(scorecards)) {
    stop("moves must contain one move result per player", call. = FALSE)
  }

  if (!is.character(action) ||
      length(action) != 1L ||
      is.na(action) ||
      !action %in% c("white_sum", "white_plus_color")) {
    stop("action must be 'white_sum' or 'white_plus_color'", call. = FALSE)
  }

  if (!is.numeric(active_player_index) ||
      length(active_player_index) != 1L ||
      is.na(active_player_index) ||
      !is.finite(active_player_index) ||
      active_player_index != as.integer(active_player_index) ||
      active_player_index < 1L ||
      active_player_index > length(scorecards)) {
    stop("active_player_index must identify one player in scorecards", call. = FALSE)
  }

  active_player_index <- as.integer(active_player_index)
  shared_locked_rows <- scorecards[[1L]]$locked_rows
  if (!is.character(shared_locked_rows)) {
    stop("each scorecard must contain the shared locked_rows vector", call. = FALSE)
  }

  for (i in seq_along(scorecards)) {
    if (!is.list(scorecards[[i]]) ||
        !all(c("marks", "penalties", "locked_rows") %in% names(scorecards[[i]])) ||
        !setequal(scorecards[[i]]$locked_rows, shared_locked_rows)) {
      stop("all scorecards must have marks, penalties, and the same locked_rows", call. = FALSE)
    }
  }

  pass_results <- vapply(moves, .is_pass_result, logical(1))
  if (action == "white_plus_color" && any(!pass_results[-active_player_index])) {
    stop("only the active player may make a white-plus-color move", call. = FALSE)
  }

  updated_scorecards <- scorecards
  marked <- rep(FALSE, length(scorecards))
  newly_locked_rows <- character()

  #Validate and apply every selected move against the same pre-action state.
  #This lets multiple players lock the same row during the first action.
  for (i in seq_along(moves)) {
    if (pass_results[[i]]) {
      next
    }

    move <- moves[[i]]
    move_action <- as.character(move$action[[1L]])
    if (!identical(move_action, action)) {
      stop("a selected move does not match the action being resolved", call. = FALSE)
    }

    row_column <- if ("color" %in% names(move)) "color" else if ("row" %in% names(move)) "row" else NA_character_
    if (is.na(row_column) || !"number" %in% names(move)) {
      stop("a selected move must contain a row/color and number", call. = FALSE)
    }

    color <- as.character(move[[row_column]][[1L]])
    number <- move$number[[1L]]
    if (length(color) != 1L ||
        is.na(color) ||
        length(number) != 1L ||
        is.na(number) ||
        !is.finite(number) ||
        number != as.integer(number) ||
        !.is_legal_qwixx_mark(
          color,
          number,
          scorecards[[i]]$marks,
          shared_locked_rows
        )) {
      stop("a selected move is not legal for that player's pre-action scorecard", call. = FALSE)
    }

    if (action == "white_plus_color") {
      if (!"colored_die" %in% names(move) ||
          !identical(as.character(move$colored_die[[1L]]), color)) {
        stop("a white-plus-color move must match its colored die to its row", call. = FALSE)
      }
    }

    row_values <- .qwixx_row_values[[color]]
    locks_row <- number == tail(row_values, 1L)
    if ("locks_row" %in% names(move) &&
        !is.na(move$locks_row[[1L]]) &&
        !identical(move$locks_row[[1L]], locks_row)) {
      stop("the move's locks_row value does not match its number", call. = FALSE)
    }

    updated_scorecards[[i]]$marks[[color]] <- c(
      scorecards[[i]]$marks[[color]],
      as.integer(number)
    )
    marked[[i]] <- TRUE

    if (locks_row) {
      newly_locked_rows <- c(newly_locked_rows, color)
    }
  }

  locked_rows <- unique(c(shared_locked_rows, newly_locked_rows))
  for (i in seq_along(updated_scorecards)) {
    updated_scorecards[[i]]$locked_rows <- locked_rows
  }

  list(
    scorecards = updated_scorecards,
    locked_rows = locked_rows,
    marked = marked,
    newly_locked_rows = setdiff(locked_rows, shared_locked_rows)
  )
}

#Adding a Penalty Only When the Active Player Made No Mark
.apply_turn_penalty <- function(scorecard, active_player, marked_any) {
  if (!is.logical(active_player) ||
      length(active_player) != 1L ||
      is.na(active_player) ||
      !is.logical(marked_any) ||
      length(marked_any) != 1L ||
      is.na(marked_any)) {
    stop("active_player and marked_any must be single non-missing logical values", call. = FALSE)
  }

  if (!active_player || marked_any || scorecard$penalties >= 4L) {
    return(scorecard)
  }

  scorecard$penalties <- as.integer(scorecard$penalties + 1L)
  scorecard
}

#Checking Whether the Game Has Ended
.game_is_over <- function(scorecards, locked_rows) {
  any_four_penalties <- any(vapply(
    scorecards,
    function(scorecard) scorecard$penalties >= 4L,
    logical(1)
  ))

  any_four_penalties || length(unique(locked_rows)) >= 2L
}

simulate_game <- function(
    strategy_first,
    strategy_second,
    seed = NULL,
    starting_player = NULL) {
  #The simulator compares two strategies in a two-player game.
  strategies <- list(strategy_first, strategy_second)
  if (!all(vapply(strategies, is.function, logical(1)))) {
    stop("strategy_first and strategy_second must be functions", call. = FALSE)
  }

  if (!is.null(seed) &&
      (!is.numeric(seed) || length(seed) != 1L || is.na(seed) ||
       !is.finite(seed) || seed != as.integer(seed))) {
    stop("seed must be NULL or one finite integer", call. = FALSE)
  }
  if (!is.null(seed)) {
    set.seed(as.integer(seed))
  }

  if (!is.null(starting_player) &&
      (!is.numeric(starting_player) || length(starting_player) != 1L ||
       is.na(starting_player) || !is.finite(starting_player) ||
       starting_player != as.integer(starting_player) ||
       !starting_player %in% 1:2)) {
    stop("starting_player must be NULL, 1, or 2", call. = FALSE)
  }

  empty_scorecard <- function() {
    list(
      marks = stats::setNames(rep(list(integer()), length(.qwixx_colors)), .qwixx_colors),
      penalties = 0L,
      locked_rows = character()
    )
  }

  pass_move <- function() {
    data.frame(
      action = "pass",
      color = NA_character_,
      number = NA_integer_,
      white_dice = NA_character_,
      colored_die = NA_character_,
      locks_row = FALSE,
      stringsAsFactors = FALSE
    )
  }

  choose_move <- function(
      strategy,
      scorecard,
      dice,
      active_player,
      action,
      marked_this_turn = FALSE) {
    strategy_args <- list(
      scorecard = scorecard,
      dice = dice,
      active_player = active_player,
      n_players = 2L,
      action = action,
      marked_this_turn = marked_this_turn
    )
    strategy_formals <- names(formals(strategy))
    if (!"..." %in% strategy_formals) {
      strategy_args <- strategy_args[names(strategy_args) %in% strategy_formals]
    }
    choice <- do.call(strategy, strategy_args)

    if (is.null(choice)) {
      return(pass_move())
    }
    if (!is.data.frame(choice)) {
      stop("each strategy must return a data frame, an empty data frame, or NULL", call. = FALSE)
    }
    if (nrow(choice) == 0L) {
      return(pass_move())
    }
    if (!"action" %in% names(choice)) {
      stop("strategy results must contain an action column", call. = FALSE)
    }

    action_values <- as.character(choice$action)
    if (anyNA(action_values)) {
      stop("strategy action values cannot be missing", call. = FALSE)
    }
    if (all(action_values == "pass")) {
      return(pass_move())
    }

    #The baseline uses action type labels; the package ranker presents dice
    #combinations such as white(4)+red(2) in its action column.
    if (any(action_values %in% c("white_sum", "white_plus_color"))) {
      matches_action <- action_values == action
    } else {
      has_colored_die <- grepl("red|yellow|green|blue", action_values)
      stage_matches <- if (action == "white_sum") {
        !has_colored_die
      } else {
        has_colored_die
      }
      matches_action <- action_values == "pass" | stage_matches
    }
    candidates <- choice[matches_action, , drop = FALSE]
    if (nrow(candidates) == 0L) {
      return(pass_move())
    }

    if ("rank" %in% names(candidates)) {
      candidates <- candidates[order(candidates$rank), , drop = FALSE]
    }
    selected <- candidates[1L, , drop = FALSE]
    if (identical(as.character(selected$action[[1L]]), "pass")) {
      return(pass_move())
    }
    row_column <- if ("color" %in% names(selected)) {
      "color"
    } else if ("row" %in% names(selected)) {
      "row"
    } else {
      NA_character_
    }
    if (is.na(row_column) || !"number" %in% names(selected)) {
      stop("strategy results must contain a row/color and number", call. = FALSE)
    }

    color <- as.character(selected[[row_column]][[1L]])
    number <- as.integer(selected$number[[1L]])
    if (action == "white_sum") {
      white_dice <- "white1+white2"
      colored_die <- NA_character_
    } else {
      colored_die <- if ("colored_die" %in% names(selected) &&
                         !is.na(selected$colored_die[[1L]])) {
        as.character(selected$colored_die[[1L]])
      } else {
        color
      }
      white_dice <- if ("white_dice" %in% names(selected) &&
                        !is.na(selected$white_dice[[1L]])) {
        as.character(selected$white_dice[[1L]])
      } else {
        NA_character_
      }
    }

    row_values <- .qwixx_row_values[[color]]
    data.frame(
      action = action,
      color = color,
      number = number,
      white_dice = white_dice,
      colored_die = colored_die,
      locks_row = number == tail(row_values, 1L),
      stringsAsFactors = FALSE
    )
  }

  #By default, the first player to roll a six starts the game. The optional
  #starting_player input lets comparisons balance which strategy starts.
  if (is.null(starting_player)) {
    starting_player <- 1L
    while (sample.int(6L, 1L) != 6L) {
      starting_player <- if (starting_player == 2L) 1L else 2L
    }
  } else {
    starting_player <- as.integer(starting_player)
  }
  active_player_index <- starting_player

  scorecards <- list(empty_scorecard(), empty_scorecard())
  locked_rows <- character()
  round_number <- 0L
  history <- list()
  game_over <- FALSE

  while (!game_over) {
    round_number <- round_number + 1L

    #Dice in locked rows are removed from play and are represented by NA.
    dice <- stats::setNames(sample.int(6L, 6L, replace = TRUE),
                            c("white1", "white2", .qwixx_colors))
    dice[locked_rows] <- NA_integer_

    #Action one: every player independently chooses from the white-dice sum.
    white_sum_moves <- lapply(seq_along(scorecards), function(i) {
      choose_move(
        strategies[[i]], scorecards[[i]], dice,
        active_player = i == active_player_index,
        action = "white_sum"
      )
    })
    first_action <- .apply_qwixx_action(
      scorecards,
      white_sum_moves,
      action = "white_sum",
      active_player_index = active_player_index
    )
    scorecards <- first_action$scorecards
    locked_rows <- first_action$locked_rows

    round_record <- list(
      round = round_number,
      active_player = active_player_index,
      dice = dice,
      white_sum_moves = white_sum_moves,
      white_plus_color_move = pass_move(),
      locked_rows = locked_rows
    )

    #The game can end immediately if the first action locks two rows.
    if (.game_is_over(scorecards, locked_rows)) {
      history[[round_number]] <- round_record
      game_over <- TRUE
      break
    }

    #Action two: only the active player may use one white and one colored die.
    dice_after_first <- dice
    dice_after_first[locked_rows] <- NA_integer_
    second_action_moves <- list(pass_move(), pass_move())
    second_action_moves[[active_player_index]] <- choose_move(
      strategies[[active_player_index]],
      scorecards[[active_player_index]],
      dice_after_first,
      active_player = TRUE,
      action = "white_plus_color",
      marked_this_turn = first_action$marked[[active_player_index]]
    )
    second_action <- .apply_qwixx_action(
      scorecards,
      second_action_moves,
      action = "white_plus_color",
      active_player_index = active_player_index
    )
    scorecards <- second_action$scorecards
    locked_rows <- second_action$locked_rows

    #An active player gets a penalty only after passing both actions.
    scorecards[[active_player_index]] <- .apply_turn_penalty(
      scorecards[[active_player_index]],
      active_player = TRUE,
      marked_any = first_action$marked[[active_player_index]] ||
        second_action$marked[[active_player_index]]
    )

    round_record$white_plus_color_move <- second_action_moves[[active_player_index]]
    round_record$locked_rows <- locked_rows
    history[[round_number]] <- round_record
    game_over <- .game_is_over(scorecards, locked_rows)

    if (!game_over) {
      active_player_index <- if (active_player_index == 2L) 1L else 2L
    }
  }

  scores <- vapply(scorecards, score_scorecard, numeric(1))
  names(scores) <- paste0("player", seq_along(scores))
  termination <- if (any(vapply(
    scorecards,
    function(scorecard) scorecard$penalties >= 4L,
    logical(1)
  ))) "four_penalties" else "two_locked_rows"

  list(
    scores = scores,
    scorecards = scorecards,
    winner = if (all(scores == scores[[1L]])) NA_integer_ else which.max(scores),
    starting_player = starting_player,
    rounds = round_number,
    termination = termination,
    locked_rows = locked_rows,
    history = history
  )
}

simulate_comparison <- function(
    n_games,
    seed = NULL,
    package_strategy = best_personal_move,
    baseline_strategy = baseline_move) {
  if (!is.numeric(n_games) || length(n_games) != 1L ||
      is.na(n_games) || !is.finite(n_games) ||
      n_games != as.integer(n_games) || n_games < 1L) {
    stop("n_games must be one positive integer", call. = FALSE)
  }
  if (!is.null(seed) &&
      (!is.numeric(seed) || length(seed) != 1L || is.na(seed) ||
       !is.finite(seed) || seed != as.integer(seed))) {
    stop("seed must be NULL or one finite integer", call. = FALSE)
  }
  if (!is.function(package_strategy) || !is.function(baseline_strategy)) {
    stop("package_strategy and baseline_strategy must be functions", call. = FALSE)
  }
  if (!is.null(seed)) {
    set.seed(as.integer(seed))
  }

  n_games <- as.integer(n_games)
  game_results <- vector("list", n_games)

  for (game_number in seq_len(n_games)) {
    package_starts <- game_number %% 2L == 1L

    #Player 1 starts each comparison game; alternating strategy assignments
    #balances which strategy receives the first turn.
    if (package_starts) {
      game <- simulate_game(
        package_strategy,
        baseline_strategy,
        starting_player = 1L
      )
      package_score <- game$scores[[1L]]
      baseline_score <- game$scores[[2L]]
    } else {
      game <- simulate_game(
        baseline_strategy,
        package_strategy,
        starting_player = 1L
      )
      package_score <- game$scores[[2L]]
      baseline_score <- game$scores[[1L]]
    }

    game_results[[game_number]] <- data.frame(
      game = game_number,
      package_starts = package_starts,
      package_score = package_score,
      baseline_score = baseline_score,
      score_difference = package_score - baseline_score,
      rounds = game$rounds,
      termination = game$termination,
      stringsAsFactors = FALSE
    )
  }

  do.call(rbind, game_results)
}
