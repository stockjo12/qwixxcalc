#An Experimental Ranker that Prefers Close Row-Locking Moves
best_personal_move_lock_preference <- function(
    scorecard,
    dice,
    active_player,
    n_players = 2L,
    action = NULL,
    marked_this_turn = FALSE,
    lock_tolerance = 1) {
  if (!is.numeric(lock_tolerance) ||
      length(lock_tolerance) != 1L ||
      is.na(lock_tolerance) ||
      !is.finite(lock_tolerance) ||
      lock_tolerance < 0) {
    stop("lock_tolerance must be one finite non-negative number", call. = FALSE)
  }

  moves <- best_personal_move(
    scorecard = scorecard,
    dice = dice,
    active_player = active_player,
    n_players = n_players,
    action = action,
    marked_this_turn = marked_this_turn,
    future_points_weight = 1.0
  )

  if (nrow(moves) < 2L) {
    return(moves)
  }

  is_lock_move <- !is.na(moves$row) & vapply(seq_len(nrow(moves)), function(i) {
    color <- moves$row[[i]]
    !is.na(color) && moves$number[[i]] == tail(.qwixx_row_values[[color]], 1L)
  }, logical(1))

  if (!any(is_lock_move)) {
    return(moves)
  }

  best_score <- max(moves$move_score)
  eligible_locks <- which(
    is_lock_move & moves$move_score >= best_score - lock_tolerance - 1e-10
  )
  if (length(eligible_locks) == 0L) {
    return(moves)
  }

  #Choosing the highest-scoring lock that is within the allowed margin
  selected_lock <- eligible_locks[
    which.max(moves$move_score[eligible_locks])
  ]
  move_order <- c(selected_lock, setdiff(seq_len(nrow(moves)), selected_lock))
  original_ranks <- moves$rank[move_order]
  moves <- moves[move_order, , drop = FALSE]
  moves$rank <- original_ranks + 1L
  moves$rank[[1L]] <- 1L
  rownames(moves) <- NULL
  moves
}
