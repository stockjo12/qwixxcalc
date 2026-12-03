\name{best_personal_move}
\alias{best_personal_move}
\title{Rank legal QWIXX moves for the current player}
\description{
Ranks legal moves from a player's scorecard, the current dice, and whether the
player is active. The heuristic is intended to favor higher personal scores;
it is not an optimal-play solver.
}
\usage{
best_personal_move(
  scorecard,
  dice,
  active_player,
  n_players = 2L,
  action = NULL,
  marked_this_turn = FALSE,
  future_points_weight = 0.5,
  display = c("grouped", "combined")
)
}
\arguments{
  \item{scorecard}{A list containing \code{marks}, \code{penalties}, and
  \code{locked_rows}. \code{marks} is a named list of integer or numeric
  vectors for the red, yellow, green, and blue rows. Marks must be distinct and
  in left-to-right row order. \code{penalties} is an integer from 0 to 4.
  \code{locked_rows} contains the colors whose dice have been removed.}
  \item{dice}{A named vector containing \code{white1}, \code{white2},
  \code{red}, \code{yellow}, \code{green}, and \code{blue}. Dice in play have
  integer faces from 1 to 6. A colored die for a locked row is represented by
  \code{NA_integer_}.}
  \item{active_player}{One non-missing logical value indicating whether this
  is the active player's turn.}
  \item{n_players}{The number of players, from 2 to 5. Defaults to 2.}
  \item{action}{Optional action to rank: \code{"white_sum"} or
  \code{"white_plus_color"}. If supplied, a \code{"pass"} choice is included.
  For the active player's second action before any mark, passing represents
  taking a penalty; in other cases it represents not taking that action.}
  \item{marked_this_turn}{Whether the active player has already marked a
  number during this turn. Used when ranking the second action.}
  \item{future_points_weight}{A number from 0 to 1 that scales estimated
  changes in future points. Defaults to 0.5, the setting selected after a
  separate 600-game, two-player validation against the baseline. Set to 1 to
  reproduce the earlier ranker. Immediate points and the five-point cost of a
  penalty are not scaled.}
  \item{display}{How to print a complete active-player ranking when
  \code{action} is \code{NULL}. The default, \code{"grouped"}, prints
  white-dice and white-plus-color moves in separate sections with ranks within
  each section. Use \code{"combined"} to print one table ranked across all
  legal moves. This only affects printing; the returned data frame and move
  scores are unchanged.}
}
\value{
A data frame with columns \code{rank}, \code{move_score}, \code{action},
\code{row}, and \code{number}, ordered from highest to lowest rank. Tied moves
share a rank. For a complete active-player result, printing is grouped by
action type by default; \code{display = "combined"} restores a single-table
display. If \code{action} is supplied, the result includes a \code{pass}
choice whose \code{row} and \code{number} values are missing. If no legal marks
are available and \code{action} is \code{NULL}, the function returns a
zero-row data frame with the same columns.
}
\details{
The move score combines immediate mark points, a short-horizon estimate of
future points and penalties, and the active player's possible second action.
The future-points weight was screened and then evaluated in a separate
600-game two-player simulation. In that validation, the mean paired score
difference was 8.175 points in favor of this ranker, with a t-based 95 percent
interval from 6.14 to 10.21. The result applies to the specified simulator and
does not guarantee better scores against human players or with other player
counts. The observed Monte Carlo standard error was 1.038 points, slightly
above the one-point planning target.
}
\examples{
scorecard <- list(
  marks = list(
    red = c(2L, 4L),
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
  red = 3L,
  yellow = 1L,
  green = 6L,
  blue = 5L
)
best_personal_move(scorecard, dice, active_player = TRUE, n_players = 2L)
}
