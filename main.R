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
if (!file.exists("stats.R") || !file.exists("plots.R")) {
  stop("Can't find stats.R / plots.R. Open StudentAnalytics.Rproj first, ",
       "or setwd() to the project folder, then source main.R again.")
}
source("stats.R")   # Statistical Summary Module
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
#  3. SEARCH / FILTER - by Program or Remarks (dplyr::filter)
# -----------------------------------------------------------------------------
search_filter_records <- function() {
  cat("\n--- Search / Filter Records ---\n")
  if (nrow(student_records) == 0) {
    cat("  There are no records yet.\n")
    return(invisible())
  }
  cat("  1. Filter by Program\n")
  cat("  2. Filter by Remarks (Passed / Failed)\n")
  cat("  3. Search by Name\n")
  cat("  4. Filter by Year Level\n")
  choice <- ask("Choose 1 to 4: ")

  if (choice == "1") {
    programs <- sort(unique(student_records$Program))
    cat("  Programs on file:", paste(programs, collapse = ", "), "\n")
    wanted  <- toupper(ask_text("Program to show: "))
    results <- student_records %>% filter(Program == wanted)
    cat(sprintf("\n  Students in %s:\n", wanted))
  } else if (choice == "2") {
    remark_choice <- ask("Show 1 = Passed, 2 = Failed: ")
    wanted <- switch(remark_choice, "1" = "Passed", "2" = "Failed", NA)
    if (is.na(wanted)) {
      cat("  ! Invalid choice.\n")
      return(invisible())
    }
    results <- student_records %>% filter(Remarks == wanted)
    cat(sprintf("\n  Students who %s:\n", tolower(wanted)))
  } else if (choice == "3") {
    wanted  <- ask_text("Name to find: ")
    results <- student_records %>%
      filter(grepl(tolower(wanted), tolower(FullName), fixed = TRUE))
    cat(sprintf("\n  Students matching \"%s\":\n", wanted))
  } else if (choice == "4") {
    wanted  <- ask_number("Year level to show (1-4): ", 1, 4, whole_number = TRUE)
    results <- student_records %>% filter(YearLevel == wanted)
    cat(sprintf("\n  Students in year %d:\n", wanted))
  } else {
    cat("  ! Invalid choice.\n")
    return(invisible())
  }
  print_records(results)
}

# -----------------------------------------------------------------------------
#  4. UPDATE - Update Grades (FinalAverage & Remarks are recalculated)
# -----------------------------------------------------------------------------
update_grades <- function() {
  cat("\n--- Update Grades ---\n")
  row <- ask_existing_id()
  if (is.na(row)) return(invisible())

  cat("\n  Current record:\n")
  print_records(student_records[row, ])
  cat("  Press Enter to keep the current value.\n")

  current <- student_records[row, ]
  midterm <- ask_number(sprintf("Midterm grade [%.2f]: ", current$MidtermGrade),
                        0, 100, current = current$MidtermGrade)
  final_exam <- ask_number(sprintf("Final exam grade [%.2f]: ", current$FinalExamGrade),
                           0, 100, current = current$FinalExamGrade)
  attendance <- ask_number(sprintf("Attendance rate %% [%.2f]: ", current$AttendanceRate),
                           0, 100, current = current$AttendanceRate)

  final_average <- compute_final_average(midterm, final_exam)

  student_records$MidtermGrade[row]   <<- midterm
  student_records$FinalExamGrade[row] <<- final_exam
  student_records$AttendanceRate[row] <<- attendance
  student_records$FinalAverage[row]   <<- final_average
  student_records$Remarks[row]        <<- compute_remarks(final_average)
  unsaved_changes <<- TRUE

  cat(sprintf("\n  Updated. FinalAverage: %.2f -> %.2f | Remarks: %s -> %s\n",
              current$FinalAverage, final_average,
              current$Remarks, student_records$Remarks[row]))
  print_records(student_records[row, ])
}

# -----------------------------------------------------------------------------
#  5. DELETE - Delete Record
# -----------------------------------------------------------------------------
delete_record <- function() {
  cat("\n--- Delete Record ---\n")
  row <- ask_existing_id()
  if (is.na(row)) return(invisible())

  print_records(student_records[row, ])
  if (ask_yes_no("Delete this record?")) {
    deleted_name    <- student_records$FullName[row]
    student_records <<- student_records[-row, ]
    unsaved_changes <<- TRUE
    cat(sprintf("  Deleted the record of %s.\n", deleted_name))
  } else {
    cat("  Nothing was deleted.\n")
  }
}

# -----------------------------------------------------------------------------
#  8. SAVE to CSV (write.csv)
# -----------------------------------------------------------------------------
# Returns TRUE if the file was written, FALSE if not (e.g. it is open in Excel).
save_records_csv <- function(file = DATA_FILE) {
  saved <- tryCatch({
    suppressWarnings(write.csv(student_records, file, row.names = FALSE))
    TRUE
  }, error = function(e) FALSE)
  if (!saved) {
    cat(sprintf("  ! Could not write %s. If it is open in Excel, close it and save again.\n", file))
    return(invisible(FALSE))
  }
  unsaved_changes <<- FALSE
  cat(sprintf("  Saved %d record(s) to %s\n", nrow(student_records),
              normalizePath(file, winslash = "/")))
  invisible(TRUE)
}

# -----------------------------------------------------------------------------
#  9. LOAD from CSV (read.csv)
# -----------------------------------------------------------------------------
# Row numbers of loaded records that break the data rules.
find_invalid_rows <- function(records) {
  outside <- function(x, min, max) is.na(x) | x < min | x > max
  which(is.na(records$StudentId) | duplicated(records$StudentId) |
        is.na(records$FullName)  | trimws(records$FullName) == "" |
        is.na(records$Program)   | trimws(records$Program) == "" |
        outside(records$YearLevel, 1, 4) |
        outside(records$MidtermGrade, 0, 100) |
        outside(records$FinalExamGrade, 0, 100) |
        outside(records$AttendanceRate, 0, 100) |
        is.na(records$DateRecorded))
}

load_records_csv <- function() {
  cat("\n--- Load Records from CSV ---\n")
  file <- ask(sprintf("CSV file to load [%s]: ", DATA_FILE))
  if (file == "") file <- DATA_FILE

  if (!file.exists(file)) {
    cat(sprintf("  ! File not found: %s\n", file))
    return(invisible())
  }

  loaded <- tryCatch(read.csv(file, stringsAsFactors = FALSE),
                     error = function(e) NULL)
  if (is.null(loaded)) {
    cat("  ! This file is empty or is not a valid CSV.\n")
    return(invisible())
  }
  required_columns <- names(create_empty_records())
  missing_columns  <- setdiff(required_columns, names(loaded))
  if (length(missing_columns) > 0) {
    cat("  ! This file is missing column(s):",
        paste(missing_columns, collapse = ", "), "\n")
    return(invisible())
  }

  # Restore the correct R data types after reading the CSV
  loaded <- loaded[, required_columns]
  loaded$StudentId      <- suppressWarnings(as.integer(loaded$StudentId))
  loaded$FullName       <- as.character(loaded$FullName)
  loaded$Program        <- toupper(as.character(loaded$Program))
  loaded$YearLevel      <- suppressWarnings(as.integer(loaded$YearLevel))
  loaded$MidtermGrade   <- suppressWarnings(as.numeric(loaded$MidtermGrade))
  loaded$FinalExamGrade <- suppressWarnings(as.numeric(loaded$FinalExamGrade))
  loaded$AttendanceRate <- suppressWarnings(as.numeric(loaded$AttendanceRate))
  # Always recompute, so the file can't hold a wrong average or remark
  loaded$FinalAverage   <- compute_final_average(loaded$MidtermGrade,
                                                 loaded$FinalExamGrade)
  loaded$Remarks        <- compute_remarks(loaded$FinalAverage)
  loaded$DateRecorded   <- as.Date(as.character(loaded$DateRecorded), format = "%Y-%m-%d")

  invalid_rows <- find_invalid_rows(loaded)
  if (length(invalid_rows) > 0) {
    cat("  ! Nothing was loaded. Fix these record(s) in the file (1 = first student):",
        paste(invalid_rows, collapse = ", "), "\n")
    cat("    Look for blank or out-of-range values, repeated IDs, or dates not written as YYYY-MM-DD.\n")
    return(invisible())
  }

  if (nrow(student_records) > 0 &&
      !ask_yes_no("This replaces the records currently in memory. Continue?")) {
    cat("  Load cancelled.\n")
    return(invisible())
  }

  student_records <<- loaded
  next_student_id <<- if (nrow(loaded) == 0) FIRST_STUDENT_ID else
    max(FIRST_STUDENT_ID, max(loaded$StudentId) + 1L)
  unsaved_changes <<- FALSE

  cat(sprintf("  Loaded %d record(s) from %s. Next Student ID: %d\n",
              nrow(loaded), file, next_student_id))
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
  cat("   3. Search / Filter Records\n")
  cat("   4. Update Grades\n")
  cat("   5. Delete Record\n")
  cat("   6. Summary Statistics\n")
  cat("   7. Generate Charts (ggplot2)\n")
  cat("   8. Save Records to CSV\n")
  cat("   9. Load Records from CSV\n")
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
      "3" = search_filter_records(),
      "4" = update_grades(),
      "5" = delete_record(),
      "6" = show_statistics(student_records),
      "7" = generate_charts(student_records),
      "8" = save_records_csv(),
      "9" = load_records_csv(),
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
