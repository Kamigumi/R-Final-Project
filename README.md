# Student Performance & Academic Analytics System (R)

A menu-driven console app in R that manages student records in an in-memory
`data.frame`, saves them to and loads them from CSV, computes summary statistics,
and draws two ggplot2 charts.

## Files

| File | What it holds |
|---|---|
| `main.R` | Menu loop (`readline()`), the 10-column data.frame, Add / View / Search-Filter / Update / Delete, Save & Load CSV |
| `stats.R` | Statistical Summary Module: overall and per-program mean, median, `sd()`, highest/lowest, passing rate |
| `plots.R` | Data Visualization Module: bar chart (Passed vs. Failed by Program) and scatter plot with regression line (Attendance vs. FinalAverage) |
| `data/sample_students.csv` | 15 sample records for the demo (load with menu option 9) |
| `StudentAnalytics.Rproj` | RStudio project: opening it sets the working folder correctly |

Created when you use the app:

- `student_records.csv`, from menu option 8
- `plots/pass_fail_by_program.png` and `plots/attendance_vs_final_average.png`, from menu option 7

## Setup (once)

In the RStudio Console:

```r
install.packages(c("dplyr", "ggplot2"))
```

## How to run

1. Double-click **StudentAnalytics.Rproj**. It opens in RStudio.
2. Open **main.R** and click **Source** (Ctrl+Shift+S).
3. The menu appears in the Console. Type a number and press Enter.

The app starts with **0 records**, as the spec requires. To demo stats and charts
quickly, choose **9** and type `data/sample_students.csv`.

## Business rules

- **StudentId**: auto-increments from `2026001`. After a CSV load, it continues
  from the highest ID in the file.
- **FinalAverage** = `MidtermGrade * 0.40 + FinalExamGrade * 0.60`, rounded to 2 decimals.
- **Remarks**: `"Passed"` if FinalAverage >= 75.00, otherwise `"Failed"`.
- **DateRecorded**: `Sys.Date()` when the record is added.
- **Validation**:
  - Name and Program can't be empty. Program is stored in capitals.
  - YearLevel must be a whole number from 1 to 4.
  - Grades and Attendance must be between 0 and 100.
  - A bad entry is asked again.
- **Update Grades**: changes Midterm, Final and Attendance, then recalculates
  FinalAverage and Remarks. Press Enter to keep a value.
- **Delete**: asks y/n before removing anything.
- **Load CSV**: always recalculates FinalAverage and Remarks, so an edited file
  can't hold wrong values.
  Files with blank or out-of-range values, repeated IDs, or dates not written as
  YYYY-MM-DD are refused, with the row numbers to fix.
- **Save CSV**: close `student_records.csv` in Excel before saving again.

## Suggested video flow (5–8 min)

| Part | Time | What to show |
|---|---|---|
| (a) Intro | 1 min | Group, project goal, the 10 columns |
| (b) Code walkthrough | 2 min | `create_empty_records()` (10 columns and their types), `compute_final_average()` / `compute_remarks()`, `dplyr::filter()` in `search_filter_records()`, `group_by()` + `summarise()` in `stats.R`, ggplot2 layers in `plots.R` |
| (c) Live demo | 2–3 min | 1 Add (try an invalid grade to show validation) → 2 View → 9 Load sample → 3 Filter by Program and by Remarks → 4 Update a failing student so they pass → 5 Delete → 8 Save, then open `student_records.csv` → 6 Stats |
| (d) Charts & insights | 1–2 min | 7 Generate Charts. The console prints the correlation; with the sample data r ≈ 0.92, so higher attendance goes with higher final averages |

If you're a group, one way to split the modules:

- **Member 1:** data model + Add/View
- **Member 2:** Search/Update/Delete + CSV
- **Member 3:** `stats.R`
- **Member 4:** `plots.R`

## Branches

Each member's part is added on their own branch, then merged into `main`.
Everyone adds lines to the same menu in `main.R`, so the merges have conflicts
to resolve.

| Branch | Part |
|---|---|
| `main` | Shared menu and input helpers, then everything after the merges |
| `SanchezMariella` | Data model, Add Record, View All Records |
| `ManiegoAimee` | Search/Filter, Update, Delete, Save and Load CSV |
| `DivinagraciaJulius` | Overall and per-program statistics |
| `JaysonKrystal` | Bar chart, scatter plot and correlation |
