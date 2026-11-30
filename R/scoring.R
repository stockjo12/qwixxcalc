#Rules Notes for Scoring
#Rules source: QWIXX 01_rules.pdf.
#
#For each color row, count all crosses. A lock contributes one cross to that
#row's count. The score for n crosses is n * (n + 1) / 2, which matches the
#score table in the rules.
#
#Each penalty subtracts five points. The total score is the sum of the four
#row scores minus five times the number of penalties.

#Scoring One Player's Scorecard
score_scorecard <- function(scorecard) {
  marks <- scorecard$marks

  #Finding the Score for Each Row
  row_scores <- vapply(.qwixx_colors, function(color) {
    row_values <- .qwixx_row_values[[color]]
    final_number <- tail(row_values, 1L)
    row_marks <- marks[[color]]

    #The lock cross belongs to a player who marked the row's final number.
    n_crosses <- length(row_marks) + as.integer(final_number %in% row_marks)
    n_crosses * (n_crosses + 1L) / 2
  }, numeric(1))

  #Subtracting Five Points for Each Penalty
  total_score <- sum(row_scores) - 5 * scorecard$penalties
  unname(total_score)
}
