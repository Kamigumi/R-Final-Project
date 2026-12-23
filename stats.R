# =============================================================================
#  stats.R  -  Statistical Summary Module
#  Overall and per-program: Mean, Median, Standard Deviation (sd()),
#  Highest / Lowest FinalAverage and Passing Rate (%).
# =============================================================================

# Overall summary of every record -> a one-row data.frame
compute_overall_stats <- function(records) {
  data.frame(
    Students    = nrow(records),
    Mean        = round(mean(records$FinalAverage), 2),
    Median      = round(median(records$FinalAverage), 2),
    SD          = round(sd(records$FinalAverage), 2),   # NA when only 1 record
    Highest     = max(records$FinalAverage),
    Lowest      = min(records$FinalAverage),
    Passed      = sum(records$Remarks == "Passed"),
    Failed      = sum(records$Remarks == "Failed"),
    PassingRate = round(mean(records$Remarks == "Passed") * 100, 2)
  )
}

# Same summary, one row per Program (dplyr group_by + summarise)
compute_program_stats <- function(records) {
  records %>%
    group_by(Program) %>%
    summarise(
      Students    = n(),
      Mean        = round(mean(FinalAverage), 2),
      Median      = round(median(FinalAverage), 2),
      SD          = round(sd(FinalAverage), 2),
      Highest     = max(FinalAverage),
      Lowest      = min(FinalAverage),
      Passed      = sum(Remarks == "Passed"),
      Failed      = sum(Remarks == "Failed"),
      PassingRate = round(mean(Remarks == "Passed") * 100, 2),
      .groups = "drop"
    ) %>%
    arrange(desc(Mean))
}

# Menu option 6
show_statistics <- function(records) {
  cat("\n--- Summary Statistics (FinalAverage) ---\n")
  if (nrow(records) == 0) {
    cat("  There are no records yet. Add or load records first.\n")
    return(invisible())
  }

  overall <- compute_overall_stats(records)
  cat("\n  OVERALL\n")
  print(overall, row.names = FALSE)

  cat("\n  PER PROGRAM (highest mean first)\n")
  print(as.data.frame(compute_program_stats(records)), row.names = FALSE)

  top    <- records[which.max(records$FinalAverage), ]
  bottom <- records[which.min(records$FinalAverage), ]
  cat(sprintf("\n  Highest FinalAverage: %.2f - %s (%s)\n",
              top$FinalAverage, top$FullName, top$Program))
  cat(sprintf("  Lowest  FinalAverage: %.2f - %s (%s)\n",
              bottom$FinalAverage, bottom$FullName, bottom$Program))
  cat(sprintf("  Passing rate: %.2f%% (%d of %d students)\n",
              overall$PassingRate, overall$Passed, overall$Students))
  cat(sprintf("  Gap between highest and lowest: %.2f points\n",
              overall$Highest - overall$Lowest))
  best <- compute_program_stats(records)[1, ]
  cat(sprintf("  Best program by mean: %s (%.2f)\n", best$Program, best$Mean))
  if (nrow(records) < 2) {
    cat("  Note: standard deviation needs at least 2 records (shown as NA).\n")
  }
  invisible(overall)
}
