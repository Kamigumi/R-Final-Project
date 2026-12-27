# =============================================================================
#  Student Performance & Academic Analytics System
#  main.R  -  Menu, CRUD (Create / Read / Search / Update / Delete) and CSV
#
#  How to run: open StudentAnalytics.Rproj in RStudio, open main.R,
#  then click "Source" (or press Ctrl+Shift+S).
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)    # filter(), group_by(), summarise(), arrange()
  library(ggplot2)  # charts
})

# The other modules live next to this file.
if (!file.exists("plots.R")) {
  stop("Can't find plots.R. Open StudentAnalytics.Rproj first, ",
       "or setwd() to the project folder, then source main.R again.")
}
source("plots.R")   # Data Visualization Module

options(width = 160)  # keep all 10 columns on one line in the Console

# -----------------------------------------------------------------------------
#  Constants
# -----------------------------------------------------------------------------
FIRST_STUDENT_ID <- 2026001L
PASSING_GRADE    <- 75
MIDTERM_WEIGHT   <- 0.40
FINAL_WEIGHT     <- 0.60
DATA_FILE        <- "student_records.csv"

# Global state of the app (starts with 0 records, as required)
student_records <- data.frame()
unsaved_changes <- FALSE

# -----------------------------------------------------------------------------
#  Input helpers (with validation)
# -----------------------------------------------------------------------------
# readline() only waits for input in an interactive session (RStudio).
# When the script is run with Rscript (e.g. for automated testing), read
# the answers from standard input instead.
stdin_connection <- NULL

ask <- function(prompt) {
  if (interactive()) {
    answer <- readline(prompt)
  } else {
    if (is.null(stdin_connection)) {
      stdin_connection <<- file("stdin")
      open(stdin_connection)
    }
    cat(prompt)
    answer <- readLines(stdin_connection, n = 1)
    if (length(answer) == 0) {            # no more input: stop cleanly
      cat("\n[End of input] Goodbye!\n")
      quit(save = "no")
    }
    cat(answer, "\n")
  }
  trimws(answer)
}

# Ask for text that must not be empty. A blank answer keeps `current`
# when one is given (used when editing).
ask_text <- function(prompt, current = NULL) {
  repeat {
    answer <- ask(prompt)
    if (answer != "") return(answer)
    if (!is.null(current)) return(current)
    cat("  ! This field cannot be empty. Please try again.\n")
  }
}

# Ask for a number between `min` and `max`. A blank answer keeps `current`
# when one is given (used when updating grades).
ask_number <- function(prompt, min, max, whole_number = FALSE, current = NULL) {
  repeat {
    answer <- ask(prompt)
    if (answer == "" && !is.null(current)) return(current)

    value <- suppressWarnings(as.numeric(answer))
    if (is.na(value)) {
      cat("  ! Please enter a number.\n")
    } else if (value < min || value > max) {
      cat(sprintf("  ! Value must be between %s and %s.\n", min, max))
    } else if (whole_number && value != round(value)) {
      cat("  ! Please enter a whole number.\n")
    } else {
      return(if (whole_number) as.integer(value) else round(value, 2))
    }
  }
}

ask_yes_no <- function(prompt) {
  repeat {
    answer <- tolower(ask(paste0(prompt, " (y/n): ")))
    if (answer %in% c("y", "yes")) return(TRUE)
    if (answer %in% c("n", "no"))  return(FALSE)
    cat("  ! Please answer y or n.\n")
  }
}

print_records <- function(records) {
  if (nrow(records) == 0) {
    cat("  (no records to show)\n")
  } else {
    print(records, row.names = FALSE)
    cat(sprintf("  %d record(s)\n", nrow(records)))
  }
}

find_row_by_id <- function(student_id) {
  which(student_records$StudentId == student_id)
}

# Ask for a Student ID and return its row number, or NA if not found.
ask_existing_id <- function() {
  if (nrow(student_records) == 0) {
    cat("  There are no records yet. Add a record first.\n")
    return(NA)
  }
  id  <- ask_number("Enter Student ID: ", 0, 9999999, whole_number = TRUE)
  row <- find_row_by_id(id)
  if (length(row) == 0) {
    cat(sprintf("  ! No student with ID %d.\n", id))
    return(NA)
  }
  row
}

# -----------------------------------------------------------------------------
#  Main menu
# -----------------------------------------------------------------------------
show_menu <- function() {
  cat("\n=========================================================\n")
  cat("   STUDENT ANALYTICS SYSTEM v2.0 (R Final Project)\n")
  cat("=========================================================\n")
  cat(sprintf("   Records in memory: %d%s\n", nrow(student_records),
              if (unsaved_changes) "  (unsaved changes)" else ""))
  cat("---------------------------------------------------------\n")
  cat("   7. Generate Charts (ggplot2)\n")
  cat("   0. Exit\n")
  cat("---------------------------------------------------------\n")
}

run_app <- function() {
  repeat {
    show_menu()
    choice <- ask("Enter your choice: ")
    switch(choice,
      "7" = generate_charts(student_records),
      "0" = {
        if (unsaved_changes && ask_yes_no("You have unsaved changes. Save before exiting?") &&
            !save_records_csv()) {
          next   # the save failed: back to the menu so no work is lost
        }
        cat("\nGoodbye!\n")
        return(invisible())
      },
      cat("  ! Invalid choice. Enter a number from 0 to 9.\n")
    )
  }
}

run_app()
