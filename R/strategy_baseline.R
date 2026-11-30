baseline_move <- function(
    scorecard,
    dice,
    active_player,
    action = "white_sum") {
  #Choosing Which Action to Consider
  if (!is.character(action) ||
      length(action) != 1L ||
      is.na(action) ||
      !action %in% c("white_sum", "white_plus_color")) {
    stop(
      "action must be 'white_sum' or 'white_plus_color'",
      call. = FALSE
    )
  }

  #Getting the Legal Moves for the Current Action
  moves <- enumerate_legal_moves(scorecard, dice, active_player)
  moves <- moves[moves$action == action, , drop = FALSE]

  #Passing if No Move is Available
  if (nrow(moves) == 0L) {
    return(data.frame(
      action = "pass",
      color = NA_character_,
      number = NA_integer_,
      white_dice = NA_character_,
      colored_die = NA_character_,
      locks_row = FALSE,
      stringsAsFactors = FALSE
    ))
  }

  #Counting the Spaces Skipped in Each Row
  skipped_spaces <- vapply(seq_len(nrow(moves)), function(i) {
    color <- moves$color[[i]]
    row_values <- .qwixx_row_values[[color]]
    candidate_position <- match(moves$number[[i]], row_values)
    row_marks <- scorecard$marks[[color]]

    if (length(row_marks) == 0L) {
      last_mark_position <- 0L
    } else {
      last_mark_position <- max(match(row_marks, row_values))
    }

    candidate_position - last_mark_position - 1L
  }, integer(1))

  #Counting Existing Marks in Each Row
  row_mark_counts <- vapply(
    moves$color,
    function(color) length(scorecard$marks[[color]]),
    integer(1)
  )

  #Choosing Fewest Skips, Then Most Marks, Then Fixed Color Order
  color_order <- match(moves$color, .qwixx_colors)
  move_order <- order(skipped_spaces, -row_mark_counts, color_order)
  selected_move <- moves[move_order[[1L]], , drop = FALSE]
  rownames(selected_move) <- NULL
  selected_move
}
