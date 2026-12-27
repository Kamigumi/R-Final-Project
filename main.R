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

options(width = 160)  # keep all 10 columns on one line in the Console

# -----------------------------------------------------------------------------
#  Constants
# -----------------------------------------------------------------------------
FIRST_STUDENT_ID <- 2026001L
PASSING_GRADE    <- 75
MIDTERM_WEIGHT   <- 0.40
FINAL_WEIGHT     <- 0.60
DATA_FILE        <- "student_records.csv"

# -----------------------------------------------------------------------------
#  Data model: an empty data.frame with the 10 required columns
# -----------------------------------------------------------------------------
create_empty_records <- function() {
  data.frame(
    StudentId      = integer(),     # 1  auto-increment from 2026001
    FullName       = character(),   # 2  non-empty
    Program        = character(),   # 3  e.g. BSIT, BSCS, BSIS
    YearLevel      = integer(),     # 4  1 to 4
    MidtermGrade   = numeric(),     # 5  0.00 to 100.00
    FinalExamGrade = numeric(),     # 6  0.00 to 100.00
    AttendanceRate = numeric(),     # 7  0.0 to 100.0
    FinalAverage   = numeric(),     # 8  computed (40% midterm + 60% final)
    Remarks        = character(),   # 9  computed ("Passed" / "Failed")
    DateRecorded   = as.Date(character()),  # 10 Sys.Date()
    stringsAsFactors = FALSE
  )
}

# Global state of the app (starts with 0 records, as required)
student_records <- create_empty_records()
next_student_id <- FIRST_STUDENT_ID
unsaved_changes <- FALSE

# -----------------------------------------------------------------------------
#  Computed columns
# -----------------------------------------------------------------------------
compute_final_average <- function(midterm, final_exam) {
  round(midterm * MIDTERM_WEIGHT + final_exam * FINAL_WEIGHT, 2)
}

compute_remarks <- function(final_average) {
  ifelse(final_average >= PASSING_GRADE, "Passed", "Failed")
}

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
#  1. CREATE - Add Record
# -----------------------------------------------------------------------------
add_record <- function() {
  cat("\n--- Add Student Record ---\n")
  full_name  <- ask_text("Full name: ")
  program    <- toupper(ask_text("Program (e.g. BSIT, BSCS, BSIS): "))
  year_level <- ask_number("Year level (1-4): ", 1, 4, whole_number = TRUE)
  midterm    <- ask_number("Midterm grade (0-100): ", 0, 100)
  final_exam <- ask_number("Final exam grade (0-100): ", 0, 100)
  attendance <- ask_number("Attendance rate % (0-100): ", 0, 100)

  final_average <- compute_final_average(midterm, final_exam)

  new_record <- data.frame(
    StudentId      = next_student_id,
    FullName       = full_name,
    Program        = program,
    YearLevel      = year_level,
    MidtermGrade   = midterm,
    FinalExamGrade = final_exam,
    AttendanceRate = attendance,
    FinalAverage   = final_average,
    Remarks        = compute_remarks(final_average),
    DateRecorded   = Sys.Date(),
    stringsAsFactors = FALSE
  )

  student_records <<- rbind(student_records, new_record)
  next_student_id <<- next_student_id + 1L
  unsaved_changes <<- TRUE

  cat("\n  Record added:\n")
  print_records(new_record)
}

# -----------------------------------------------------------------------------
#  2. READ - View All Records
# -----------------------------------------------------------------------------
view_all_records <- function() {
  cat("\n--- All Student Records ---\n")
  print_records(student_records)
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
  cat("   1. Add Record\n")
  cat("   2. View All Records\n")
  cat("   0. Exit\n")
  cat("---------------------------------------------------------\n")
}

run_app <- function() {
  repeat {
    show_menu()
    choice <- ask("Enter your choice: ")
    switch(choice,
      "1" = add_record(),
      "2" = view_all_records(),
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
