# =============================================================================
#  plots.R  -  Data Visualization Module (ggplot2)
#  (1) Bar chart: Passed vs. Failed counts grouped by Program
#  (2) Scatter plot + regression trend line: AttendanceRate vs. FinalAverage
#  Both are shown in the Plots pane and saved as PNG files in plots/
# =============================================================================

PLOT_DIR <- "plots"

# Blue / orange instead of green / red so the chart also works for
# colour-blind viewers. Labels and the legend carry the meaning too.
REMARK_COLORS <- c(Passed = "#257de0", Failed = "#f47230")
INK           <- "#191919"
MUTED_INK     <- "#666666"

chart_theme <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.title         = element_text(face = "bold", color = INK),
      plot.subtitle      = element_text(color = MUTED_INK),
      axis.title         = element_text(color = MUTED_INK),
      axis.text          = element_text(color = MUTED_INK),
      legend.position    = "top",
      legend.justification = "left",
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = "#e7e7e7", linewidth = 0.4),
      plot.background    = element_rect(fill = "white", color = NA)
    )
}

# Pearson r, or NA when every student has the same attendance or average
attendance_correlation <- function(records) {
  suppressWarnings(cor(records$AttendanceRate, records$FinalAverage))
}

# Keep both legend entries even if, say, nobody failed
with_remark_levels <- function(records) {
  records$Remarks <- factor(records$Remarks, levels = c("Passed", "Failed"))
  records
}

# -----------------------------------------------------------------------------
#  Chart 1: Passed vs. Failed by Program (bar chart)
# -----------------------------------------------------------------------------
plot_pass_fail_by_program <- function(records) {
  records <- with_remark_levels(records)
  dodge   <- position_dodge(width = 0.8, preserve = "single")

  ggplot(records, aes(x = Program, fill = Remarks)) +
    geom_bar(position = dodge, width = 0.7, color = "white", linewidth = 0.6) +
    geom_text(stat = "count", aes(label = after_stat(count)),
              position = dodge, vjust = -0.5, color = INK, size = 4) +
    scale_fill_manual(values = REMARK_COLORS, drop = FALSE) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)),
                       breaks = function(lims) seq(0, ceiling(lims[2]), by = 1)) +
    labs(title    = "Passed vs. Failed Students by Program",
         subtitle = sprintf("Passing mark: FinalAverage >= %d  |  n = %d students",
                            PASSING_GRADE, nrow(records)),
         x = "Program", y = "Number of students", fill = NULL) +
    chart_theme()
}

# -----------------------------------------------------------------------------
#  Chart 2: AttendanceRate vs. FinalAverage (scatter + linear trend line)
# -----------------------------------------------------------------------------
plot_attendance_vs_average <- function(records) {
  records <- with_remark_levels(records)
  model   <- lm(FinalAverage ~ AttendanceRate, data = records)
  r       <- attendance_correlation(records)
  subtitle <- if (is.na(r)) {
    "No trend: attendance or final average is the same for every student"
  } else {
    sprintf("Trend: FinalAverage = %.2f + %.2f x Attendance   |   r = %.2f",
            coef(model)[1], coef(model)[2], r)
  }

  ggplot(records, aes(x = AttendanceRate, y = FinalAverage)) +
    geom_hline(yintercept = PASSING_GRADE, linetype = "dashed",
               color = MUTED_INK, linewidth = 0.5) +
    annotate("text", x = min(records$AttendanceRate), y = PASSING_GRADE,
             label = "Passing mark (75)", hjust = 0, vjust = -0.6,
             color = MUTED_INK, size = 3.5) +
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                color = INK, fill = "#c2c2c2", linewidth = 0.8) +
    geom_point(aes(fill = Remarks), shape = 21, size = 3.2,
               color = "white", stroke = 0.8) +
    scale_fill_manual(values = REMARK_COLORS, drop = FALSE) +
    labs(title    = "Attendance Rate vs. Final Average",
         subtitle = subtitle,
         x = "Attendance rate (%)", y = "Final average", fill = NULL) +
    chart_theme() +
    theme(panel.grid.major.x = element_line(color = "#e7e7e7", linewidth = 0.4))
}

# Describe how strong a correlation is
trend_strength <- function(r) {
  if (abs(r) >= 0.7) "strong" else if (abs(r) >= 0.4) "moderate" else
    if (abs(r) >= 0.2) "weak" else "very weak"
}

# Plain-language reading of the trend, for the console (and the video)
describe_trend <- function(records) {
  model <- lm(FinalAverage ~ AttendanceRate, data = records)
  r     <- attendance_correlation(records)
  if (is.na(r)) {
    cat("  No trend to describe: attendance or final average is the same for every student.\n")
    return(invisible())
  }
  strength <- trend_strength(r)
  direction <- if (r >= 0) "positive" else "negative"
  cat(sprintf("  Correlation r = %.2f (%s %s relationship).\n", r, strength, direction))
  cat(sprintf("  Each extra 10%% of attendance goes with about %.2f points %s FinalAverage.\n",
              abs(coef(model)[2]) * 10, if (coef(model)[2] >= 0) "more" else "less"))
}

# -----------------------------------------------------------------------------
#  Menu option 7
# -----------------------------------------------------------------------------
generate_charts <- function(records) {
  cat("\n--- Generate Charts (ggplot2) ---\n")
  if (nrow(records) < 3) {
    cat("  Add or load at least 3 records first (a trend line needs several points).\n")
    return(invisible())
  }
  dir.create(PLOT_DIR, showWarnings = FALSE)

  bar_chart <- plot_pass_fail_by_program(records)
  bar_file  <- file.path(PLOT_DIR, "pass_fail_by_program.png")
  ggsave(bar_file, bar_chart, width = 8, height = 5, dpi = 150)
  if (interactive()) print(bar_chart)
  cat(sprintf("  Saved %s\n", bar_file))

  scatter_chart <- plot_attendance_vs_average(records)
  scatter_file  <- file.path(PLOT_DIR, "attendance_vs_final_average.png")
  ggsave(scatter_file, scatter_chart, width = 8, height = 5, dpi = 150)
  if (interactive()) print(scatter_chart)
  cat(sprintf("  Saved %s\n", scatter_file))

  cat("\n  Key insight:\n")
  describe_trend(records)
  invisible(list(bar_chart, scatter_chart))
}
