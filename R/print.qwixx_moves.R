#Print a ranked move table, separating the active player's two action stages
print.qwixx_moves <- function(x, ..., row.names = FALSE) {
  active_player <- attr(x, "qwixx_active_player", exact = TRUE)
  action <- attr(x, "qwixx_action", exact = TRUE)
  display <- attr(x, "qwixx_display", exact = TRUE)

  print_table <- function(table) {
    class(table) <- "data.frame"
    print.data.frame(table, ..., row.names = row.names)
  }

  if (!isTRUE(active_player) ||
      !is.null(action) ||
      !identical(display, "grouped") ||
      nrow(x) == 0L) {
    print_table(x)
    return(invisible(x))
  }

  white_sum_moves <- grepl("\\+white\\(", x$action)
  columns <- c("rank", "move_score", "action", "row", "number")

  print_section <- function(title, rows) {
    cat(title, "\n", sep = "")
    section <- x[rows, columns, drop = FALSE]
    if (nrow(section) > 0L) {
      section$rank <- rank(-round(section$move_score, 10L), ties.method = "min")
    }
    print_table(section)
    cat("\n")
  }

  print_section("First Action: White-Dice Sum", white_sum_moves)
  print_section("Second Action: White + Colored Die", !white_sum_moves)
  invisible(x)
}
