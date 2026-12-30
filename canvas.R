# Functions for running a course from the Canvas API with rcanvas.
# Course settings live in course.R; workflow.R shows the order to run things.

library(dplyr)

# ---- Connect ----------------------------------------------------------------

# Reads your token from the CANVAS_API_KEY environment variable (see README).
connect_canvas <- function(domain = "https://canvas.uh.edu") {
  token <- Sys.getenv("CANVAS_API_KEY")
  if (token == "") stop("Set CANVAS_API_KEY in ~/.Renviron, then restart R.")
  # Keep the token in this R session only, not in the system keychain.
  Sys.setenv(R_KEYRING_BACKEND = "env")
  rcanvas::set_canvas_domain(domain)
  rcanvas::set_canvas_token(token)
}

# One row per student. user_id is Canvas's ID; student_id is the PeopleSoft ID.
get_students <- function(course_id) {
  rcanvas::get_course_items(course_id, "students") |>
    filter(!is.na(sis_user_id)) |>   # drops the Test Student
    distinct(user_id = id, student = sortable_name, student_id = sis_user_id)
}

# ---- Grade ------------------------------------------------------------------

# Square-root curve on proportions (0 to 1). It helps low scores most, never
# lowers a score, never exceeds 1, and leaves a zero at zero.
curve_score <- function(raw, curve = 0, plus = 0) {
  if_else(raw == 0, 0, pmin(raw + curve * sqrt(pmax(1 - raw, 0)) + plus, 1))
}

letter_grade <- function(score, scale) {
  scale <- sort(scale)
  c("F", names(scale))[findInterval(score, scale) + 1]
}

# One row per student per exam. `raw` is NA if the exam was not taken; `grade`
# (0-100) is then 0. An exam taken after `last_day` is a makeup, which is curved
# only if the student is listed in `excused`.
grade_exams <- function(students, gradebook, course) {
  submissions <- select(gradebook, user_id, assignment_id, score, submitted_at)
  excused <- mutate(course$excused, excused = TRUE)

  cross_join(students, course$exams) |>
    left_join(submissions, by = c("user_id", "assignment_id")) |>
    left_join(excused, by = c("student_id", "exam")) |>
    mutate(
      raw = score / max,
      taken_on = as.Date(as.POSIXct(submitted_at, "UTC", "%Y-%m-%dT%H:%M:%SZ"),
                         tz = course$timezone),
      makeup = coalesce(taken_on > as.Date(last_day), FALSE),
      excused = coalesce(excused, FALSE),
      curved = if_else(makeup & !excused, raw, curve_score(raw, curve, plus)),
      grade = round(100 * coalesce(curved, 0), 1),
      letter = letter_grade(grade, course$scale)
    ) |>
    select(user_id, student, student_id, exam, raw, grade, letter,
           taken_on, makeup, excused)
}

# One row per student. Exams are weighted from each student's best to worst.
# `extra_credit` is an optional table with columns student_id and points.
grade_course <- function(students, gradebook, exams, course, extra_credit = NULL) {
  if (nrow(course$exams) != length(course$exam_weights))
    stop("exam_weights needs one weight per exam.")
  if (!isTRUE(all.equal(sum(course$exam_weights), 1)))
    stop("exam_weights must add up to 1.")
  if (!isTRUE(all.equal(course$exam_share + sum(course$other_work$share), 1)))
    stop("exam_share and the other_work shares must add up to 1.")

  exam_average <- exams |>
    summarize(
      exams = sum(sort(grade, decreasing = TRUE) * course$exam_weights),
      missed = sum(is.na(raw)), .by = user_id
    )
  other <- gradebook |>
    inner_join(course$other_work, by = "assignment_id") |>
    summarize(other = sum(100 * coalesce(score, 0) / max * share), .by = user_id)
  if (is.null(extra_credit))
    extra_credit <- tibble(student_id = character(), points = numeric())
  if (anyDuplicated(extra_credit$student_id))
    stop("extra_credit lists a student more than once.")

  students |>
    left_join(exam_average, by = "user_id") |>
    left_join(other, by = "user_id") |>
    left_join(select(extra_credit, student_id, extra = points), by = "student_id") |>
    mutate(
      across(c(other, extra), \(x) coalesce(x, 0)),
      final = round(exams * course$exam_share + other + extra, 2),
      letter = letter_grade(final, course$scale)
    )
}

# ---- Look -------------------------------------------------------------------

letter_table <- function(letters, scale) {
  tibble(letter = factor(letters, c(names(sort(scale, decreasing = TRUE)), "F"))) |>
    count(letter, .drop = FALSE) |>
    mutate(percent = round(100 * n / sum(n), 1))
}

# What each combination of curve settings would do to one exam. Makeups are
# ignored, so treat the result as a guide to choosing settings.
compare_curves <- function(exams, which_exam, curve, plus, scale) {
  raw <- exams |> filter(exam == which_exam, !is.na(raw)) |> pull(raw)
  expand.grid(curve = curve, plus = plus) |>
    rowwise() |>
    mutate(
      median = 100 * median(curve_score(raw, curve, plus)),
      A = mean(curve_score(raw, curve, plus) * 100 >= scale[["A-"]]),
      DF = mean(curve_score(raw, curve, plus) * 100 < scale[["C-"]])
    ) |>
    ungroup() |>
    mutate(median = round(median, 1), across(c(A, DF), \(x) round(100 * x, 1)))
}

# ---- Send -------------------------------------------------------------------

# Sends grades to one Canvas column. By default it only shows the plan; add
# dry_run = FALSE to send. Unchanged grades are skipped, so re-running is safe.
upload_grades <- function(course_id, assignment_id, user_id, grade, dry_run = TRUE) {
  column <- rcanvas::get_assignment_list(course_id) |> filter(id == assignment_id)
  if (nrow(column) != 1) stop("No assignment ", assignment_id, " in this course.")
  if (coalesce(column$is_quiz_assignment, FALSE))
    stop(column$name, " is a quiz. Upload to a separate column instead.")
  if (!column$published) stop("Publish ", column$name, " in Canvas first.")
  if (!column$post_manually)
    stop("Students would see these grades at once. In the Canvas Gradebook, set ",
         column$name, "'s Grade Posting Policy to Manually first.")

  current <- rcanvas::get_course_submissions(course_id, assignment_ids = assignment_id) |>
    select(user_id, current = score)
  plan <- tibble(user_id, new = grade) |>
    left_join(current, by = "user_id") |>
    filter(is.na(current) | abs(new - current) > 0.001)
  message(column$name, ": ", sum(is.na(plan$current)), " new, ",
          sum(!is.na(plan$current)), " changed, ",
          length(user_id) - nrow(plan), " unchanged.")

  if (dry_run) {
    message("Nothing sent. Add dry_run = FALSE to send.")
  } else if (nrow(plan) > 0) {
    rcanvas::update_grades(course_id, assignment_id, plan$user_id, plan$new)
    message("Sent and verified. Students can't see new grades until you post them.")
  }
  invisible(plan)
}

# Letter grades as "PeopleSoft ID, letter", with no header row.
write_letters <- function(final, file) {
  readr::write_csv(select(final, student_id, letter), file, col_names = FALSE)
}
