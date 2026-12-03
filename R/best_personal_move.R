#' Rank legal QWIXX moves for the current player
#'
#' The function ranks legal moves using a fast heuristic intended to favor
#' higher personal scores.
#'
#' @param scorecard A list with `marks` (named number vectors for red, yellow,
#'   green, and blue), `penalties` (an integer from 0 to 4), and `locked_rows`
#'   (the colors whose dice have been removed from play).
#' @param dice A named vector with `white1`, `white2`, `red`, `yellow`, `green`,
#'   and `blue`. Values for dice in play are integers from 1 to 6; a colored
#'   die for a locked row is represented by `NA_integer_`.
#' @param active_player A single TRUE/FALSE value indicating whether this is
#'   the active player's turn.
#' @param n_players Number of players in the game, from 2 to 5. Defaults to 2.
#' @param action Optional stage to rank: `"white_sum"` or
#'   `"white_plus_color"`. When supplied, the result also includes a `pass`
#'   choice, which can represent preserving the first action or taking a
#'   penalty on the active player's turn.
#' @param marked_this_turn Whether the active player has already marked a
#'   number during this turn. Used when ranking the second action.
#' @param future_points_weight Weight applied to estimated future point changes
#'   (from 0 to 1). Defaults to 0.5, the setting validated in the two-player
#'   simulation. Use 1.0 to reproduce the previous ranker. Future penalty
#'   costs remain unchanged.
#' @param display How to print a complete active-player ranking when `action`
#'   is `NULL`. The default, `"grouped"`, prints white-dice and white-plus-color
#'   moves in separate sections with ranks within each section. Use
#'   `"combined"` to print one table ranked across all legal moves. This only
#'   affects printing; the returned data frame and move scores are unchanged.
#' @importFrom utils tail
#' @return A data frame with one row per legal move and these columns:
#'   `rank` (1 is the highest-ranked move; tied moves share a rank),
#'   `move_score` (the heuristic value), `action` (the dice used, with their
#'   current faces), `row` (where to mark), and `number` (the total to mark).
#'   Rows are ordered from highest to lowest rank. For a complete active-player
#'   result, printing is grouped by action type by default; `display =
#'   "combined"` restores a single-table display. With `action` supplied, a
#'   pass option may be included; its `row` and `number` are missing.
#'   Otherwise, no legal marks return a zero-row data frame with these columns.
#' @export
best_personal_move <- function(
    scorecard,
    dice,
    active_player,
    n_players = 2L,
    action = NULL,
    marked_this_turn = FALSE,
    future_points_weight = 0.5,
    display = c("grouped", "combined")) {
  validate_active_player(active_player)
  validate_scorecard(scorecard)
  validate_dice(dice)
  validate_n_players(n_players)
  display <- match.arg(display)

  moves <- enumerate_legal_moves(scorecard, dice, active_player)
  result <- rank_moves(
    moves,
    scorecard,
    n_players,
    dice,
    active_player,
    action,
    marked_this_turn,
    future_points_weight
  )

  attr(result, "qwixx_active_player") <- active_player
  attr(result, "qwixx_action") <- action
  attr(result, "qwixx_display") <- display
  class(result) <- c("qwixx_moves", class(result))
  result
}
