# STAT 624 Final Project: QWIXX Move Ranking

This project develops **`qwixxcalc`**, an R package that enumerates legal QWIXX moves and ranks them from a player's scorecard, the current dice, and whether the player is active. It also implements a simple baseline strategy and compares the package strategy with that baseline in simulated two-player games.

The package is a quick decision aid. Its ranking is a heuristic, not an optimal-play solver. The project uses no external dataset: the simulator generates the dice, and the future-dice calculations use exact enumeration.

## Project contents

- `scope.md` — approved project question, planned methods, and scope.
- `QWIXX_Project_Checklist.md` — project milestones and completion status.
- `notes.md` — design choices, heuristic details, and source notes.
- `qwixxcalc/` — the R package, checks, simulation and analysis scripts, and saved CSV results.

The package's own `README.md` describes the package interface and provides a runnable example of `best_personal_move()`.

## Software and dependencies

The package checks and final strategy validation were run with **R 4.6.1** on macOS ARM64. The package uses R's base and recommended packages. The package check also uses the suggested package `tinytest` to run its installed tests. No external data download is required.

Install `tinytest` once before running the package check:

```r
install.packages("tinytest")
```

To install the public package from GitHub:

```r
install.packages("remotes")
remotes::install_github("stockjo12/qwixxcalc")
```

## Checks

From the course project directory, run the package checks from the package folder:

```sh
cd qwixxcalc
set -e
for f in checks/check-*.R; do
  echo "=== $f"
  Rscript "$f"
done
bash checks/check-package.sh
```

All 13 standalone check scripts passed on the development computer. The source-package build and `R CMD check` also completed with **Status: OK**, including the `tinytest` tests. The standalone checks cover legal moves, scoring, row locks, penalties, ranking calculations, simulation behavior, and summary calculations.

## Final strategy comparison

The selected ranker uses `future_points_weight = 0.5`. It was compared with the baseline in **600 two-player games**, using seed **627** and alternating which strategy started. The baseline marks when possible, preferring fewer skipped spaces, then more marks in that row, then the fixed color order red, yellow, green, blue.

The paired mean score difference (`qwixxcalc` minus baseline) was **8.175 points**. The Monte Carlo standard error was **1.038 points**, and the approximate 95% interval was **[6.136, 10.214]**. `qwixxcalc` scored higher in 374 games, the strategies tied in 8, and the baseline scored higher in 218. The scope targeted an MCSE of at most 1 point; the observed value is slightly above that target. This result describes this simulator, strategy definition, and two-player setting. It does not establish that the heuristic is optimal or will perform better against human players or with other player counts.

The saved game-level results and summary are:

- `qwixxcalc/simulations/results/strategy-aggressive-validation-600-seed-627.csv`
- `qwixxcalc/simulations/results/strategy-aggressive-validation-summary-600-seed-627.csv`

Use these committed files to build the report and slides; they avoid rerunning the long simulation. To reproduce the comparison, run from `qwixxcalc/`:

```sh
Rscript simulations/run-strategy-aggressive-validation.R
```

The run took about **37 minutes** on the development computer. Runtime varies by computer. Unattended simulation time is excluded from the active-work total in `time.md`.

## Other simulation and analysis scripts

The package folder also contains pilot and exploratory runs, including alternative-weight and lock-preference comparisons, penalty and row analyses, and an earlier weight-1.0 comparison. These are retained as project history; the weight-0.5, seed-627 validation above is the selected strategy result. Approximate observed runtimes on the development computer were:

| Script | Purpose | Approximate runtime |
| --- | --- | ---: |
| `simulations/run-strategy-pilot.R` | 10-game workflow pilot | 40 seconds |
| `simulations/run-strategy-weight-screen.R` | 100-game weight screen for two variants | 13 minutes |
| `simulations/run-strategy-comparison.R` | 200-game exploratory comparison | 13 minutes |
| `simulations/run-penalty-analysis.R` | Replay games and summarize penalties | 13 minutes |
| `simulations/run-strategy-row-analysis.R` | Replay games and summarize row outcomes | 13 minutes |
| `simulations/run-strategy-lock-comparison.R` | 200-game lock-preference comparison | 31 minutes |
| `simulations/run-strategy-final-comparison.R` | Earlier 600-game comparison using weight 1.0 | 39 minutes |
| `simulations/run-strategy-aggressive-validation.R` | Selected 600-game validation using weight 0.5 | 37 minutes |

These are approximate wall-clock times from one computer.

## Report, slides, and submission record

The course submission includes `report.pdf`, `slides.pdf`, their source files, and `time.md`. The report and slides build from the saved simulation results; rendering them does not rerun the long strategy comparison.

From the `project/` directory, render the report and presentation with:

```sh
quarto render final_report.qmd --to pdf
mv final_report.pdf report.pdf
pdflatex final_presentation.tex
pdflatex final_presentation.tex
mv final_presentation.pdf slides.pdf
```

The two LaTeX runs update the presentation's slide numbering. The Quarto and LaTeX sources use the image files in `figures/`.

- Public `qwixxcalc` repository: <https://github.com/stockjo12/qwixxcalc>
- Package commit submitted: `a0fee9a7acf00908511a46d72b74b99d0fc0d160`
