validate_active_player <- function(x) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop("active_player must be one non-missing logical value", call. = FALSE)
  }
  invisible(NULL)
}

validate_n_players <- function(x) {
  if (!is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !is.finite(x) ||
      x != as.integer(x) ||
      x < 2L ||
      x > 5L) {
    stop("n_players must be one integer from 2 to 5", call. = FALSE)
  }
  invisible(NULL)
}

validate_scorecard <- function(scorecard) {
  if (!is.list(scorecard) ||
      !all(c("marks", "penalties", "locked_rows") %in% names(scorecard))) {
    stop(
      "scorecard must contain marks, penalties, and locked_rows",
      call. = FALSE
    )
  }

  marks <- scorecard$marks
  colors <- c("red", "yellow", "green", "blue")
  row_values <- list(
    red = 2:12,
    yellow = 2:12,
    green = 12:2,
    blue = 12:2
  )
  if (!is.list(marks) ||
      is.null(names(marks)) ||
      anyDuplicated(names(marks)) ||
      !setequal(names(marks), colors)) {
    stop(
      "scorecard$marks must be a named list for red, yellow, green, and blue",
      call. = FALSE
    )
  }

  for (color in colors) {
    row_marks <- marks[[color]]
    legal_values <- row_values[[color]]
    if (!is.numeric(row_marks) ||
        anyNA(row_marks) ||
        any(!is.finite(row_marks)) ||
        any(row_marks != as.integer(row_marks)) ||
        any(!row_marks %in% legal_values) ||
        anyDuplicated(row_marks)) {
      stop(
        paste0("scorecard$marks$", color, " must contain distinct legal row numbers"),
        call. = FALSE
      )
    }

    positions <- match(row_marks, legal_values)
    if (is.unsorted(positions, strictly = TRUE)) {
      stop(
        paste0("scorecard$marks$", color, " must follow the row's left-to-right order"),
        call. = FALSE
      )
    }

    if (length(row_marks) > 0L &&
        tail(row_marks, 1L) == tail(legal_values, 1L) &&
        length(row_marks) < 6L) {
      stop(
        paste0("scorecard$marks$", color, " cannot close the row before five earlier marks"),
        call. = FALSE
      )
    }
  }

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

  locked_rows <- scorecard$locked_rows
  if (!is.character(locked_rows) ||
      anyNA(locked_rows) ||
      any(!locked_rows %in% colors) ||
      anyDuplicated(locked_rows)) {
    stop(
      "scorecard$locked_rows must contain distinct QWIXX row names",
      call. = FALSE
    )
  }

  for (color in colors) {
    if (tail(row_values[[color]], 1L) %in% marks[[color]] &&
        !color %in% locked_rows) {
      stop(
        paste0("scorecard$locked_rows must include ", color, " when its final number is marked"),
        call. = FALSE
      )
    }
  }

  invisible(NULL)
}

validate_dice <- function(dice) {
  #Getting the Names for the Dice
  white_dice <- c("white1", "white2")
  colors <- c("red", "yellow", "green", "blue")
  expected_dice <- c(white_dice, colors)

  #Making Sure the Dice Vector has Every Name Once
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

  #Making Sure the White Dice are in Play
  if (anyNA(dice[white_dice])) {
    stop("the white dice must have faces from 1 to 6", call. = FALSE)
  }

  #Checking the Faces of Dice in Play
  dice_in_play <- dice[!is.na(dice)]
  if (any(!is.finite(dice_in_play)) ||
      any(dice_in_play != as.integer(dice_in_play)) ||
      any(!dice_in_play %in% 1:6)) {
    stop("dice in play must have integer faces from 1 to 6", call. = FALSE)
  }

  invisible(NULL)
}
