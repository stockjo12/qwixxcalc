# qwixxcalc

`qwixxcalc` is an R package that lists and ranks legal moves in QWIXX from a
player's scorecard, the current dice, and whether that player is active. It is
designed as a quick decision aid; its heuristic is not an optimal-play solver.

## Install

Install the public package from GitHub with `remotes`:

```r
install.packages("remotes")
remotes::install_github("stockjo12/qwixxcalc")
```

Alternatively, from the root of a local copy of the package repository, run:

```sh
R CMD INSTALL .
```

## Example

The scorecard stores marked numbers in the order they appear in each row.
Locked row names are recorded in `locked_rows`; a locked row's colored die is
shown as `NA_integer_`.

```r
library(qwixxcalc)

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

best_personal_move(
  scorecard,
  dice,
  active_player = TRUE,
  n_players = 2L
)
```

The returned data frame is ordered from highest to lowest rank and contains
`rank`, `move_score`, `action`, `row`, and `number`. The `action` column says
which dice to use; `row` and `number` show what to mark. Tied moves share a
rank. For the active player, the default console display separates white-dice
moves from white-plus-colored moves and ranks each section separately. Set
`display = "combined"` to print all legal moves in one table.

To examine the two action stages one at a time, use `action = "white_sum"` for
the first action. After choosing or passing on that action, update the
scorecard and use `action = "white_plus_color"` for the active player's second
action. These stage-specific rankings include a `pass` option and account for
whether a mark has already been made this turn.

For a locked row, set its name in `locked_rows` and set that die's face to
`NA_integer_`. The two white dice must always have integer faces from 1 to 6.
`active_player` must be one non-missing logical value, and `n_players` must be
an integer from 2 to 5.

## Ranking heuristic

The ranking combines immediate points with a short-horizon estimate of future
points, opportunities in the remaining rows, and possible future penalties.
The default `future_points_weight = 0.5` was selected after a screening
comparison and a separate 600-game, two-player validation against the baseline
strategy. In that validation, the mean paired score difference was 8.175
points in favor of `qwixxcalc` (95% interval 6.14 to 10.21). This result is
specific to the implemented two-player simulator and does not guarantee better
scores against human players or with other player counts. The observed Monte
Carlo standard error was 1.038 points, slightly above the one-point planning
target.

Set `future_points_weight = 1` to reproduce the earlier ranker. Weights must
be between 0 and 1; immediate mark points and the five-point cost of a
penalty are not scaled.

## Package checks

Install the suggested test package once:

```r
install.packages("tinytest")
```

From the package root, run the focused ranker check and build/check the source
package with:

```sh
Rscript checks/check-rank-moves.R
bash checks/check-package.sh
```

The package check runs the tests in `inst/tinytest/` when `tinytest` is
installed.

The full project also includes separate scripts for game simulations and
strategy comparisons. These can take several minutes to run and are not part
of the package's quick check.
