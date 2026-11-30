# A provisional scorecard has this structure:
# list(
#   marks = list(
#     red = integer(), yellow = integer(),
#     green = integer(), blue = integer()
#   ),
#   penalties = 0L,
#   locked_rows = character()
# )
#
# marks contains the numbers this player has crossed out. locked_rows is the
# game-wide set of rows already locked by any player. The dice vector always
# has the names white1, white2, red, yellow, green, and blue. A colored die
# removed from play because its row is locked is represented by NA_integer_.

#Making a List of Possible Values for Each Color
.qwixx_row_values <- list(
  red = 2:12,
  yellow = 2:12,
  green = 12:2,
  blue = 12:2
)

#Getting the Names for Each Row
.qwixx_colors <- names(.qwixx_row_values)

#Making a Legal Moves Data Frame
.empty_legal_moves <- function() {
  data.frame(
    action = character(),
    color = character(),
    number = integer(),
    white_dice = character(),
    colored_die = character(),
    locks_row = logical(),
    stringsAsFactors = FALSE
  )
}

#Checking for Legal Moves
.validate_legal_move_inputs <- function(scorecard, dice, active_player) {
  #Ensuring the Right Input for Active Player
  if (!is.logical(active_player) ||
      length(active_player) != 1L ||
      is.na(active_player)) {
    stop("active_player must be one non-missing logical value", call. = FALSE)
  }

  #Making Sure the Scorecard is Filled Out
  if (!is.list(scorecard) ||
      !all(c("marks", "penalties", "locked_rows") %in% names(scorecard))) {
    stop(
      "scorecard must contain marks, penalties, and locked_rows",
      call. = FALSE
    )
  }

  marks <- scorecard$marks
  #Making Sure the Marks are Correctly Given
  if (!is.list(marks) ||
      anyDuplicated(names(marks)) ||
      !setequal(names(marks), .qwixx_colors)) {
    stop(
      "scorecard$marks must be a named list for red, yellow, green, and blue",
      call. = FALSE
    )
  }

  #Making Sure the Scorecard Values are Integers
  for (color in .qwixx_colors) {
    row_marks <- marks[[color]]
    row_values <- .qwixx_row_values[[color]]
    if (!is.numeric(row_marks) ||
        anyNA(row_marks) ||
        any(!is.finite(row_marks)) ||
        any(row_marks != as.integer(row_marks)) ||
        any(!row_marks %in% row_values) ||
        anyDuplicated(row_marks)) {
      stop(
        paste0("scorecard$marks$", color, " must contain distinct legal row numbers"),
        call. = FALSE
      )
    }
  }

  #Making Sure the Penalties are Valid Integers
  penalties <- scorecard$penalties
  if (!is.numeric(penalties) ||
      length(penalties) != 1L ||
      is.na(penalties) ||
      !is.finite(penalties) ||
      penalties != as.integer(penalties) ||
      penalties < 0L ||
      penalties > 4L) {
    stop("scorecard$penalties must be one integer from 0 to 4", call. = FALSE)
  }

  #Making Sure the Locked Rows are Unique
  locked_rows <- scorecard$locked_rows
  if (!is.character(locked_rows) ||
      anyNA(locked_rows) ||
      any(!locked_rows %in% .qwixx_colors) ||
      anyDuplicated(locked_rows)) {
    stop(
      "scorecard$locked_rows must contain distinct QWIXX row names",
      call. = FALSE
    )
  }

  #Saving the Different Dice
  white_dice <- c("white1", "white2")
  expected_dice <- c(white_dice, .qwixx_colors)

  #Making Sure the Dice Inputs are Valid
  if (!is.numeric(dice) ||
      is.null(names(dice)) ||
      anyNA(names(dice)) ||
      any(names(dice) == "") ||
      anyDuplicated(names(dice)) ||
      length(dice) != length(expected_dice) ||
      !setequal(names(dice), expected_dice)) {
    stop(
      paste0(
        "dice must be a named vector with white1, white2, red, yellow, ",
        "green, and blue"
      ),
      call. = FALSE
    )
  }

  #Making Sure the Dice Values Match Which Dice are Still in Play
  if (anyNA(dice[white_dice]) ||
      anyNA(dice[setdiff(.qwixx_colors, locked_rows)]) ||
      any(!is.na(dice[locked_rows]))) {
    stop(
      "white dice and unlocked colored dice need faces; locked colored dice must be NA",
      call. = FALSE
    )
  }

  dice_in_play <- dice[!is.na(dice)]
  if (any(!is.finite(dice_in_play)) ||
      any(dice_in_play != as.integer(dice_in_play)) ||
      any(!dice_in_play %in% 1:6)) {
    stop("dice in play must have integer faces from 1 to 6", call. = FALSE)
  }

  invisible(NULL)
}

#Rules Used to Decide Whether a Mark is Legal
#The mark must be in an unlocked row and farther to the right than the last
#number already marked. Numbers skipped earlier are no longer available.
#
#Example: If red 5 and 7 are marked, red 7 cannot be marked again, and red 6
#cannot be marked because it was skipped. Red 8 may be legal if the dice show it.
#
#The final number in a row can be marked only after at least five earlier
#numbers in that row have been marked. Marking the final number also locks the
#row, and the lock counts as an additional cross for scoring.
#
#Example: Red 12 can be marked after five earlier red marks, but not after four.
#
#Make Sure the Mark is Legal
.is_legal_qwixx_mark <- function(color, number, marks, locked_rows) {
  if (color %in% locked_rows) {
    return(FALSE)
  }

  #Making Sure the Row Values are Valid
  row_values <- .qwixx_row_values[[color]]
  if (is.null(row_values) || !number %in% row_values) {
    return(FALSE)
  }

  #Ensuring the Numbers Marked are Only Increasing
  row_marks <- marks[[color]]
  if (length(row_marks) > 0L) {
    # Row positions increase from left to right, including for descending rows.
    # Anything at or before the rightmost existing mark is unavailable.
    rightmost_position <- max(match(row_marks, row_values))
    candidate_position <- match(number, row_values)
    if (candidate_position <= rightmost_position) {
      return(FALSE)
    }
  }

  # The end number can be crossed only after at least five earlier marks.
  # Crossing it also records the lock as an additional mark.
  is_end_number <- number == tail(row_values, 1L)
  if (is_end_number && length(row_marks) < 5L) {
    return(FALSE)
  }

  TRUE
}

enumerate_legal_moves <- function(scorecard, dice, active_player) {
  # Enumerate legal marks available from the supplied current state.
  # The first action uses both white dice and is available to every player.
  # The second action uses one white die plus its matching colored die and is
  # available only to the active player. These action candidates are listed
  # separately; after applying the first action, update the scorecard and call
  # this function again to determine the active player's second-action options.
  .validate_legal_move_inputs(scorecard, dice, active_player)

  marks <- scorecard$marks
  locked_rows <- scorecard$locked_rows
  candidates <- list()

  add_if_legal <- function(action, color, number, white_dice, colored_die) {
    if (.is_legal_qwixx_mark(color, number, marks, locked_rows)) {
      row_values <- .qwixx_row_values[[color]]
      is_end_number <- number == tail(row_values, 1L)
      candidates[[length(candidates) + 1L]] <<- data.frame(
        action = action,
        color = color,
        number = as.integer(number),
        white_dice = white_dice,
        colored_die = colored_die,
        locks_row = is_end_number,
        stringsAsFactors = FALSE
      )
    }
  }

  # Action 1: anyone may use the sum of both white dice in any unlocked row.
  white_sum <- dice[["white1"]] + dice[["white2"]]
  for (color in .qwixx_colors) {
    add_if_legal(
      action = "white_sum",
      color = color,
      number = white_sum,
      white_dice = "white1+white2",
      colored_die = NA_character_
    )
  }

  # Action 2: only the active player may pair either white die with a colored
  # die. The result must be marked in the row matching that colored die.
  if (active_player) {
    available_colors <- setdiff(.qwixx_colors, locked_rows)
    for (color in available_colors) {
      for (white_die in c("white1", "white2")) {
        add_if_legal(
          action = "white_plus_color",
          color = color,
          number = dice[[white_die]] + dice[[color]],
          white_dice = white_die,
          colored_die = color
        )
      }
    }
  }

  if (length(candidates) == 0L) {
    return(.empty_legal_moves())
  }

  moves <- do.call(rbind, candidates)

  # If the white dice show the same face, using white1 or white2 with the same
  # colored die creates the same action; retain one copy of that move.
  move_key <- paste(moves$action, moves$color, moves$number, sep = "\r")
  moves <- moves[!duplicated(move_key), , drop = FALSE]
  rownames(moves) <- NULL
  moves
}
