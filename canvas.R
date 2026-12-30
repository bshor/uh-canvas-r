# Functions for running a course from the Canvas API with rcanvas.
# Course settings live in course.R; workflow.R shows the order to run things.

library(dplyr)

# Stops with `problem` unless `ok` is TRUE.
need <- function(ok, problem) if (!isTRUE(ok)) stop(problem, call. = FALSE)
no_blanks <- function(x) !anyNA(x) && all(trimws(x) != "")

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

# One row per student. user_id is Canvas's own ID, student_id is the PeopleSoft ID,
# and cougarnet is the CougarNet login. The guide explains which to use when.
get_students <- function(course_id) {
  everyone <- rcanvas::get_course_items(course_id, "students")
  if (!"integration_id" %in% names(everyone)) everyone$integration_id <- NA_character_
  everyone <- everyone |>
    distinct(user_id = id, student = sortable_name, student_id = trimws(sis_user_id),
             cougarnet = integration_id)
  no_id <- is.na(everyone$student_id) | everyone$student_id == ""
  if (any(no_id))
    message("Skipped, no PeopleSoft ID: ", paste(everyone$student[no_id], collapse = "; "))
  students <- everyone[!no_id, ]
  check_students(students)
  students
}

# ---- Check ------------------------------------------------------------------

# A repeated student would get a wrong grade, so there must be one row for each.
check_students <- function(students) {
  need(nrow(students) > 0, "There are no students.")
  for (id in c("user_id", "student_id"))
    need(no_blanks(students[[id]]) && !anyDuplicated(students[[id]]),
         paste0("Two students share an ID, or one is blank, in ", id, ". ",
                "If you joined another table to students, it may have repeated rows."))
}

has_exams <- function(course) !is.null(course$exams) && nrow(course$exams) > 0
has_work <- function(course) !is.null(course$other_work) && nrow(course$other_work) > 0

# A mistyped ID in on_hold would release a grade you meant to hold, so it's an error.
check_hold <- function(students, course) {
  unknown <- setdiff(course$on_hold, students$student_id)
  need(length(unknown) == 0,
       paste0("on_hold lists IDs that aren't in this class: ", toString(unknown),
              ". Use PeopleSoft IDs, and remove anyone who has left the class."))
}

# Canvas's own ID for each student, as in the user_id column.
check_user_id <- function(user_id) {
  need(length(user_id) > 0, "There are no students in this list.")
  need(is.numeric(user_id), "Use the user_id column here, not PeopleSoft or CougarNet IDs.")
  need(!anyNA(user_id) && !anyDuplicated(user_id), "user_id has a missing or repeated ID.")
}

# Stops with an explanation if a setting in course.R can't be right.
check_course <- function(course) {
  scale <- course$scale
  shares <- course$exam_share
  need(has_exams(course) || has_work(course), "course.R has no exams or other work.")
  if (has_exams(course)) {
    check_exams(course)
  } else {
    need(isTRUE(shares == 0), "Without exams, exam_share must be 0.")
  }
  if (has_work(course)) {
    check_work(course)
    shares <- c(shares, course$work_shares$share)
  }
  need(all(shares >= 0) && isTRUE(all.equal(sum(shares), 1)),
       "exam_share and the shares in work_shares must be 0 or more and add up to 1.")
  names <- c(course$exams$exam, course$other_work$assignment)
  need(no_blanks(names) && !anyDuplicated(trimws(names)),
       "An assignment name is blank, or listed twice in course.R.")
  need(is.null(course$on_hold) || is.character(course$on_hold) && no_blanks(course$on_hold),
       "on_hold must be PeopleSoft IDs in quotes.")
  need(is.numeric(scale) && all(is.finite(scale)) && !anyDuplicated(scale) &&
         !is.null(names(scale)) && no_blanks(names(scale)) && !anyDuplicated(names(scale)),
       "scale needs a different letter and a different number for each cutoff.")
  need(!"F" %in% names(scale), "Leave F out of scale. It's anything below the last cutoff.")
}

check_items <- function(items, table) {
  need(is.numeric(items$max) && all(is.finite(items$max) & items$max > 0),
       "Every max must be a number above 0.")
  need(is.logical(items[["closed"]]) && !anyNA(items[["closed"]]),
       paste(table, "needs a closed column of TRUE or FALSE."))
}

check_exams <- function(course) {
  exams <- course$exams
  excused <- course$excused
  weights <- course$exam_weights
  check_items(exams, "exams")
  need(all(is.finite(c(exams$curve, exams$plus)) & c(exams$curve, exams$plus) >= 0),
       "curve and plus must be numbers, 0 or higher.")
  need(!anyNA(as.Date(exams$last_day, format = "%Y-%m-%d")),
       "Write each last_day like \"2027-02-18\".")
  need(course$timezone %in% OlsonNames(), "timezone isn't one R knows.")
  need(length(weights) == nrow(exams), "exam_weights needs one weight per exam.")
  need(all(weights >= 0) && isTRUE(all.equal(sum(weights), 1)),
       "exam_weights must be 0 or more and add up to 1.")
  need(is.null(course$weight_by) || isTRUE(course$weight_by %in% c("rank", "exam")),
       "weight_by must be \"rank\" or \"exam\".")
  need(is.null(course$curve_unexcused_makeups) || isTRUE(course$curve_unexcused_makeups) ||
         isFALSE(course$curve_unexcused_makeups),
       "curve_unexcused_makeups must be TRUE or FALSE.")
  need(is.null(course$curve_rule) || is.function(course$curve_rule),
       "curve_rule must be a function.")
  need(is.character(excused$student_id), "Put the PeopleSoft IDs in excused in quotes.")
  need(no_blanks(excused$student_id) && !anyDuplicated(excused[c("student_id", "exam")]),
       "excused has a blank ID, or lists a student twice for the same exam.")
  need(all(excused$exam %in% exams$exam),
       "excused names an exam that isn't in the exams table.")
}

check_work <- function(course) {
  work <- course$other_work
  groups <- course$work_shares
  check_items(work, "other_work")
  need(no_blanks(work$work) && !anyDuplicated(groups$work) &&
         setequal(work$work, groups$work),
       "other_work and work_shares must use the same work names, once each in work_shares.")
  items <- vapply(groups$work, function(name) sum(work$work == name), 1L)
  need(all(groups$drop %in% 0:100) && all(groups$drop < items),
       "drop must be a whole number, smaller than the number of assignments in that work.")
}

# Compares course.R with Canvas, one row per assignment. It only reads. The `problem`
# column should be blank for everything that's been published.
check_canvas <- function(course) {
  check_course(course)
  message("Course ", course$id, ": ", rcanvas::get_course_items(course$id)$name[1])
  items <- bind_rows(
    if (has_exams(course)) select(course$exams, assignment = exam, max),
    if (has_work(course)) select(course$other_work, assignment, max)
  )
  in_canvas <- rcanvas::get_assignment_list(course$id) |>
    transmute(assignment = trimws(name), points_possible, published) |>
    mutate(copies = n(), .by = assignment) |>
    distinct(assignment, .keep_all = TRUE)
  mutate(items, assignment = trimws(assignment)) |>
    left_join(in_canvas, by = "assignment") |>
    mutate(problem = case_when(
      is.na(copies) ~ "no assignment with this name",
      copies > 1 ~ "more than one assignment has this name",
      !(abs(max - points_possible) < 0.001) %in% TRUE ~ "max differs from Canvas",
      !published ~ "not published yet",
      .default = ""
    )) |>
    select(assignment, max, points_possible, problem)
}

# Stops if a max in course.R differs from the points possible in Canvas.
check_max <- function(rows, gradebook) {
  in_canvas <- attr(gradebook, "canvas_assignments")
  if (is.null(in_canvas)) return(invisible())
  wrong <- distinct(rows, assignment, max) |>
    inner_join(transmute(in_canvas, assignment = trimws(name), points_possible),
               by = "assignment") |>
    filter(abs(max - points_possible) > 0.001)
  need(nrow(wrong) == 0,
       paste0("max in course.R doesn't match the points possible in Canvas: ",
              paste0(wrong$assignment, " is ", wrong$points_possible, " in Canvas",
                     collapse = "; ")))
}

# Canvas's records for some assignments, found by name.
records_for <- function(names, gradebook) {
  need(is.data.frame(gradebook) && nrow(gradebook) > 0 && "score" %in% names(gradebook),
       paste("The gradebook is empty. If the course's end date has passed, Canvas may no",
             "longer return scores this way. Otherwise, check the course ID and download",
             "again."))
  records <- mutate(gradebook, assignment = trimws(assignment_name)) |>
    filter(assignment %in% trimws(names))
  shared <- distinct(records, assignment, assignment_id) |> count(assignment) |> filter(n > 1)
  need(nrow(shared) == 0,
       paste0("More than one assignment in Canvas is named: ", toString(shared$assignment),
              ". Rename one in Canvas, and download again."))
  if (anyDuplicated(records[c("user_id", "assignment_id")]))
    stop("The gradebook repeats a submission. Download it again.")
  absent <- setdiff(trimws(names), records$assignment)
  if (length(absent) > 0)
    message("Not in the gradebook yet: ", toString(absent), ". If that's wrong, check the ",
            "name in course.R.")
  if (!"missing" %in% names(records)) records$missing <- NA
  select(records, user_id, assignment, score, submitted_at, workflow_state,
         canvas_excused = excused, canvas_missing = missing,
         current = grade_matches_current_submission)
}

# Adds Canvas's record of each assignment. `points` is the score, or NA if it's
# unresolved: excused in Canvas, waiting to be graded, resubmitted since grading,
# or not assigned. `absent` marks work never turned in, including work Canvas gave
# an automatic zero for being missing. It's NA until you set `closed` to TRUE in
# course.R, and 0 after that.
add_points <- function(rows, gradebook) {
  rows$assignment <- trimws(rows$assignment)
  check_max(rows, gradebook)
  records <- records_for(unique(rows$assignment), gradebook)

  rows <- rows |>
    left_join(records, by = c("user_id", "assignment")) |>
    mutate(given = any(!is.na(score)), .by = assignment) |>
    mutate(
      absent = is.na(submitted_at) &
        ((is.na(score) & workflow_state %in% "unsubmitted") |
           (score %in% 0 & canvas_missing %in% TRUE)),
      points = case_when(
        !given | is.na(workflow_state) | coalesce(canvas_excused, FALSE) ~ NA,
        workflow_state == "pending_review" | !coalesce(current, TRUE) ~ NA,
        absent ~ if_else(closed, 0, NA),
        .default = score
      )
    )
  if (any(rows$points < 0 | rows$points > rows$max, na.rm = TRUE))
    warning("Some scores are below 0 or above max. Check max in course.R.")
  rows
}

# Lists students who appear in a table but not on the roster.
note_unknown <- function(student_id, students, what) {
  unknown <- setdiff(student_id, students$student_id)
  if (length(unknown) > 0)
    message("Not on the roster, so ignored in ", what, ": ", toString(unknown))
}

# ---- Grade ------------------------------------------------------------------

# The standard curve, on proportions (0 to 1). `plus` alone is a flat curve, and
# `curve` helps low scores most. It never exceeds 1 and leaves a zero at zero.
# To use a different curve, set curve_rule in course.R.
curve_score <- function(raw, curve = 0, plus = 0) {
  if_else(raw == 0, 0, pmin(raw + curve * sqrt(pmax(1 - raw, 0)) + plus, 1))
}

letter_grade <- function(score, scale) {
  scale <- sort(scale)
  c("F", names(scale))[findInterval(score, scale) + 1]
}

# Rounds a tie up, so 63.995 becomes 64.00. R's own round() can go either way.
round_up <- function(x, digits) floor(x * 10^digits + 0.5 + 1e-7) / 10^digits

# Grade out of 100, to one decimal. The curve applies only where `use_curve` is TRUE. With any
# curve, a zero stays a zero and nothing goes above 100.
exam_grade <- function(raw, use_curve, curve, plus, rule = NULL) {
  if (is.null(rule)) rule <- curve_score
  curved <- rule(raw, curve, plus)
  on <- use_curve & !is.na(raw) & raw > 0
  need(is.numeric(curved) && length(curved) == length(raw) &&
         all(is.finite(curved[on])) && all(curved[on] >= 0),
       paste("curve_rule must return one number, 0 or higher, for each score.",
             "If it divides by curve or plus, set that above 0 for every exam."))
  round_up(100 * pmin(if_else(on, curved, raw), 1), 1)
}

# One row per student per exam. Once an exam is closed, a student who never took it
# has grade 0 and `missed` TRUE. Unresolved work has grade NA (see add_points). An
# exam taken after `last_day` is a makeup. It's curved like any other exam, unless
# curve_unexcused_makeups is FALSE and the student isn't listed in `excused`.
grade_exams <- function(students, gradebook, course) {
  check_students(students)
  check_course(course)
  check_hold(students, course)
  need(has_exams(course), "course.R has no exams.")
  note_unknown(course$excused$student_id, students, "excused")

  exams <- cross_join(students, mutate(course$exams, assignment = exam)) |>
    add_points(gradebook) |>
    left_join(transmute(course$excused, student_id, exam, excused = TRUE),
              by = c("student_id", "exam")) |>
    mutate(
      raw = points / max,
      missed = absent & !is.na(points),
      taken_on = as.Date(as.POSIXct(submitted_at, "UTC", "%Y-%m-%dT%H:%M:%SZ"),
                         tz = course$timezone),
      makeup = coalesce(taken_on > as.Date(last_day), FALSE),
      excused = coalesce(excused, FALSE),
      curved = !makeup | excused | !isFALSE(course$curve_unexcused_makeups),
      grade = exam_grade(raw, curved, curve, plus, course$curve_rule),
      letter = letter_grade(grade, course$scale),
      on_hold = student_id %in% course$on_hold
    )
  if (any(!is.na(exams$submitted_at) & is.na(exams$taken_on)))
    stop("Canvas sent a submission time this code can't read.")
  undated <- sum(!is.na(exams$points) & !exams$missed & is.na(exams$taken_on))
  if (undated > 0)
    message(undated, " scores have no submission date (paper exams, for example), ",
            "so they count as regular exams, not makeups.")
  select(exams, user_id, student, student_id, exam, raw, grade, letter,
         missed, taken_on, makeup, excused, curved, on_hold)
}

# One row per student for each quiz, homework, or other work. `raw` is the share of
# points earned, and NA if it's unresolved (see add_points).
grade_work <- function(students, gradebook, course) {
  check_students(students)
  check_course(course)
  cross_join(students, course$other_work) |>
    add_points(gradebook) |>
    mutate(raw = points / max, missed = absent & !is.na(points),
           excused = coalesce(canvas_excused, FALSE)) |>
    select(user_id, student, student_id, work, assignment, raw, missed, excused)
}

# The average after leaving out the `drop` lowest. It always keeps at least one.
average_best <- function(raw, drop) {
  if (length(raw) == 0 || anyNA(raw)) return(NA_real_)
  mean(sort(raw, decreasing = TRUE)[seq_len(max(length(raw) - drop, 1))])
}

# One row per student for each kind of work, with its average out of 100. Work
# excused in Canvas is left out, unless that leaves nothing.
average_work <- function(work, course) {
  work |>
    left_join(course$work_shares, by = "work") |>
    summarize(average = 100 * average_best(raw[!excused], drop[1]), share = share[1],
              .by = c(user_id, work))
}

# One student's exam average. With `so_far`, it uses only the exams graded by now.
average_exams <- function(grade, course, so_far = FALSE) {
  weights <- course$exam_weights
  if (!identical(course$weight_by, "exam"))
    grade <- sort(grade, decreasing = TRUE, na.last = TRUE)
  if (so_far) {
    weights <- weights[!is.na(grade)]
    grade <- grade[!is.na(grade)]
    if (sum(weights) == 0) return(NA_real_)
    weights <- weights / sum(weights)
  }
  sum(grade * weights)
}

# One row per student, with exams weighted as course.R says.
# `extra_credit` is an optional table with columns student_id and points.
# `final` is NA for anyone with unresolved work.
grade_course <- function(students, gradebook, course, extra_credit = NULL) {
  if (is.null(extra_credit))
    extra_credit <- tibble(student_id = character(), points = numeric())
  need(is.character(extra_credit$student_id),
       "extra_credit needs a student_id column of PeopleSoft IDs, read as text.")
  need(no_blanks(extra_credit$student_id) && !anyDuplicated(extra_credit$student_id),
       "extra_credit has a blank ID, or lists a student more than once.")
  need(is.numeric(extra_credit$points) && all(is.finite(extra_credit$points)) &&
         all(extra_credit$points >= 0),
       "Every extra_credit entry needs points, 0 or higher.")
  note_unknown(extra_credit$student_id, students, "extra_credit")

  check_students(students)
  check_course(course)
  check_hold(students, course)
  none <- select(students, user_id)
  exams <- if (!has_exams(course)) mutate(none, exams = 0, missed = 0L) else
    grade_exams(students, gradebook, course) |>
      summarize(exams = average_exams(grade, course), missed = sum(missed), .by = user_id)
  other <- if (!has_work(course)) mutate(none, other = 0) else
    grade_work(students, gradebook, course) |>
      average_work(course) |>
      summarize(other = sum(average * share), .by = user_id)

  final <- students |>
    left_join(exams, by = "user_id") |>
    left_join(other, by = "user_id") |>
    left_join(select(extra_credit, student_id, extra = points), by = "student_id") |>
    mutate(
      extra = coalesce(extra, 0),
      final = round_up(exams * course$exam_share + other + extra, 2),
      letter = letter_grade(final, course$scale),
      on_hold = student_id %in% course$on_hold
    )
  unresolved <- sum(is.na(final$final))
  if (unresolved > 0)
    message(unresolved, " students have no final grade yet, because some work is ",
            "ungraded, excused in Canvas, or not closed in course.R. ",
            "See filter(final, is.na(final)).")
  final
}

# Leaves out students listed under on_hold in course.R.
not_held <- function(grades) {
  if (any(grades$on_hold)) message("Held back: ", toString(grades$student[grades$on_hold]))
  filter(grades, !on_hold)
}

# ---- Look -------------------------------------------------------------------

letter_table <- function(letters, scale) {
  tibble(letter = factor(letters, c(names(sort(scale, decreasing = TRUE)), "F"))) |>
    count(letter, .drop = FALSE) |>
    mutate(percent = round(100 * n / sum(n), 1))
}

# What each combination of curve settings would do to one exam, using the same
# rules as grade_exams(). Students who missed it are left out. `rule` is a different
# curve to try, as in curve_rule in course.R.
compare_curves <- function(exams, which_exam, curve, plus, scale, rule = NULL) {
  need(which_exam %in% exams$exam, paste0("No exam named \"", which_exam, "\". Yours are: ",
                                          toString(unique(exams$exam))))
  taken <- filter(exams, exam == which_exam, !is.na(raw), !missed)
  if (nrow(taken) == 0) stop("No scores yet for ", which_exam, ".")
  share <- function(letters, first) round(100 * mean(substr(letters, 1, 1) %in% first), 1)
  expand.grid(curve = curve, plus = plus) |>
    rowwise() |>
    mutate(
      grades = list(exam_grade(taken$raw, taken$curved, curve, plus, rule)),
      median = median(grades),
      A = share(letter_grade(grades, scale), "A"),
      DF = share(letter_grade(grades, scale), c("D", "F"))
    ) |>
    ungroup() |>
    select(-grades)
}

# Students who may need help, with the reasons. It uses only what's been graded or
# closed so far, so you can run it any time. Set any of the four cutoffs to NULL to
# leave it out. `exams` and `work` are each student's averages so far.
at_risk <- function(students, gradebook, course, exam_below = 64, missed_exams = 2,
                    work_below = 64, missed_work = 2) {
  cutoffs <- list(exam_below, missed_exams, work_below, missed_work)
  need(all(vapply(cutoffs, function(x) is.null(x) || is.numeric(x) && length(x) == 1 &&
                    is.finite(x), TRUE)), "Each cutoff must be one number, or NULL.")
  none <- select(students, user_id)
  exams <- if (!has_exams(course)) mutate(none, exams = NA_real_, missed_exams = 0L) else
    grade_exams(students, gradebook, course) |>
      summarize(exams = average_exams(grade, course, so_far = TRUE),
                missed_exams = sum(missed), .by = user_id)
  work <- if (!has_work(course)) mutate(none, work = NA_real_, missed_work = 0L) else {
    all_work <- grade_work(students, gradebook, course)
    averages <- filter(all_work, !is.na(raw)) |>
      average_work(course) |>
      summarize(work = sum(average * share) / sum(share), .by = user_id)
    summarize(all_work, missed_work = sum(missed), .by = user_id) |>
      left_join(averages, by = "user_id")
  }

  flag <- function(value, cutoff, below, text) {
    if (is.null(cutoff)) return(NA_character_)
    if_else((if (below) value < cutoff else value >= cutoff) %in% TRUE, text, NA)
  }
  found <- students |>
    select(user_id, student, student_id) |>
    left_join(exams, by = "user_id") |>
    left_join(work, by = "user_id")
  reasons <- cbind(
    flag(found$exams, exam_below, TRUE, "low exam average"),
    flag(found$missed_exams, missed_exams, FALSE,
         paste("missed exams:", found$missed_exams)),
    flag(found$work, work_below, TRUE, "low quizzes and other work"),
    flag(found$missed_work, missed_work, FALSE,
         paste("missed quizzes and other work:", found$missed_work))
  )
  found |>
    mutate(
      reason = apply(reasons, 1, function(x) paste(x[!is.na(x)], collapse = "; ")),
      exams = round(exams, 1), work = round(work, 1)
    ) |>
    filter(reason != "") |>
    arrange(desc(missed_exams + missed_work), exams)
}

# Everyone without a score on one assignment, and why. Handy for reminders.
not_scored <- function(students, gradebook, assignment) {
  records <- records_for(assignment, gradebook)
  need(nrow(records) > 0, paste0("The gradebook has nothing for \"", assignment, "\"."))
  students |>
    left_join(records, by = "user_id") |>
    mutate(status = case_when(
      canvas_excused %in% TRUE ~ "excused",
      is.na(workflow_state) ~ "not assigned",
      is.na(submitted_at) & (workflow_state == "unsubmitted" |
                               (score %in% 0 & canvas_missing %in% TRUE)) ~ "not turned in",
      is.na(score) ~ "waiting to be graded"
    )) |>
    filter(!is.na(status)) |>
    select(user_id, student, student_id, status) |>
    arrange(status, student)
}

# How one student's final grade adds up. `counts` is each score's share of the final
# grade, and `points` is what it adds.
explain_grade <- function(id, students, gradebook, course, extra_credit = NULL) {
  need(length(id) == 1 && id %in% students$student_id,
       "Give one PeopleSoft ID from the students table, in quotes.")
  final <- suppressMessages(grade_course(students, gradebook, course, extra_credit)) |>
    filter(student_id == id)
  exams <- if (has_exams(course)) {
    suppressMessages(grade_exams(students, gradebook, course)) |>
      filter(student_id == id) |>
      mutate(place = if (identical(course$weight_by, "exam")) row_number() else
               rank(-grade, ties.method = "first", na.last = TRUE)) |>
      transmute(part = exam, raw = round(100 * raw, 1), score = grade,
                counts = course$exam_share * course$exam_weights[place],
                note = case_when(is.na(grade) ~ "not settled", missed ~ "missed",
                                 makeup & !curved ~ "makeup, not curved",
                                 makeup ~ "makeup", .default = ""))
  }
  work <- if (has_work(course)) {
    grade_work(students, gradebook, course) |>
      filter(student_id == id) |>
      left_join(course$work_shares, by = "work") |>
      mutate(place = rank(if_else(excused, NA, -raw), ties.method = "first",
                          na.last = TRUE),
             keep = max(sum(!excused) - drop[1], 1),
             counts = if_else(!excused & place <= keep, share / keep, 0), .by = work) |>
      transmute(part = assignment, score = 100 * raw, raw = round(score, 1), counts,
                note = case_when(excused ~ "excused", is.na(raw) ~ "not settled",
                                 counts == 0 ~ "dropped", missed ~ "missed", .default = ""))
  }
  bind_rows(exams, work) |>
    mutate(points = round(score * counts, 2), score = round(score, 1)) |>
    bind_rows(tibble(part = c("Extra credit", "Final grade"),
                     points = c(final$extra, final$final),
                     note = c("", coalesce(final$letter, "not settled")))) |>
    select(part, raw, score, counts, points, note)
}

# ---- Exam questions ---------------------------------------------------------
# These work with Classic Quizzes, not New Quizzes. They only read from Canvas.

# Every page of one Canvas API request, as a list.
read_canvas <- function(path, query = list(per_page = 100)) {
  pages <- list()
  while (!is.null(path)) {
    response <- rcanvas::do_query(path, query, process_response = FALSE)
    text <- rawToChar(response$content)
    Encoding(text) <- "UTF-8"
    pages[[length(pages) + 1]] <- jsonlite::fromJSON(text, simplifyVector = FALSE)
    links <- strsplit(paste0("", httr::headers(response)$link), ",")[[1]]
    following <- grep("rel=\"next\"", links, value = TRUE)
    path <- if (length(following) == 1) sub(".*<(.*)>.*", "\\1", following)
    path <- if (!is.null(path)) sub("^/api/v1/", "", path)     # some are only partial
    query <- NULL                       # the next page's address already includes it
  }
  if (length(pages) == 1) pages[[1]] else do.call(c, pages)
}

find_quiz <- function(course_id, exam) {
  need(length(exam) == 1 && !is.na(exam), "Give one exam name.")
  quizzes <- rcanvas::get_course_quizzes(course_id)
  found <- if (NROW(quizzes) == 0) quizzes else filter(quizzes, trimws(title) == trimws(exam))
  need(NROW(found) > 0, paste0("No Classic Quiz is named \"", exam, "\". Check the name. ",
                               "This doesn't work with New Quizzes or paper exams."))
  need(nrow(found) == 1, paste0("More than one quiz is named \"", exam, "\"."))
  found
}

plain_text <- function(html) {
  text <- gsub("<[^>]+>", " ", paste0("", html))
  codes <- c("&nbsp;" = " ", "&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'",
             "&amp;" = "&")
  for (code in names(codes)) text <- gsub(code, codes[[code]], text, fixed = TRUE)
  trimws(gsub("[[:space:]]+", " ", text))
}

# Who got which question right on one exam. `answers` has one row per student per
# question, and `questions` has the text, the correct answer, and the wrong answer
# chosen most. A question left blank is wrong. A question a student was never shown has
# no row. If a student took the exam more than once, only the first attempt counts.
get_answers <- function(course_id, exam, students) {
  quiz <- find_quiz(course_id, exam)
  taken <- read_canvas(c("courses", course_id, "assignments", quiz$assignment_id, "submissions"),
                       list("include[]" = "submission_history", per_page = 100))
  answers <- bind_rows(lapply(taken, function(submission) {
    tries <- Filter(function(try) length(try$submission_data) > 0, submission$submission_history)
    if (length(tries) == 0) return(NULL)
    number <- vapply(tries, function(try) as.numeric(try$attempt), 1)
    first <- tries[[max(which(number == min(number)))]]$submission_data
    tibble(user_id = submission$user_id,
           question_id = vapply(first, function(q) as.character(q$question_id), ""),
           # Canvas uses other words here for essays and partial credit.
           correct = vapply(first, function(q) if (is.logical(q$correct)) q$correct else NA, NA))
  }))
  if (nrow(answers) > 0) answers <- filter(answers, user_id %in% students$user_id)
  need(nrow(answers) > 0, paste0("Canvas has no answers for \"", exam, "\" yet."))

  scored <- summarize(answers, all = !anyNA(correct), .by = question_id)
  if (!all(scored$all))
    message("Left out ", sum(!scored$all), " questions that aren't simply right or wrong, ",
            "such as essays or questions with partial credit.")
  answers <- filter(answers, question_id %in% scored$question_id[scored$all])
  need(nrow(answers) > 0, "None of these questions is simply right or wrong.")

  # Canvas can take a minute to put this together for a big class.
  retakes <- if (isTRUE(quiz$allowed_attempts == 1)) "false" else "true"
  details <- read_canvas(c("courses", course_id, "quizzes", quiz$id, "statistics"),
                         list(all_versions = retakes))$quiz_statistics[[1]]$question_statistics
  questions <- bind_rows(lapply(details, function(q) {
    choices <- Filter(function(a) !is.null(a$text) && a$text != "No Answer", q$answers)
    right <- vapply(choices, function(a) isTRUE(a$correct), NA)
    count <- vapply(choices, function(a) as.numeric(max(a$responses, 0)), 1)
    text <- vapply(choices, function(a) plain_text(a$text), "")
    wrong <- !right & count > 0
    tibble(question_id = as.character(q$id), question = plain_text(q$question_text),
           answer = paste(text[right], collapse = " | "),
           top_wrong = if (any(wrong)) text[wrong][which.max(count[wrong])] else "",
           # The same question can be in two banks, such as one for makeups. Copies count
           # as one question if the wording, choices, and correct answer are identical.
           content = if (length(text) == 0) question_id else
             paste(c(q$question_type, q$question_text, sort(paste(text, right))),
                   collapse = "\r"))
  }))
  questions <- left_join(distinct(answers, question_id), questions, by = "question_id") |>
    mutate(first_id = first(question_id), .by = content) |>
    mutate(first_id = if_else(is.na(content), question_id, first_id))
  answers$question_id <- questions$first_id[match(answers$question_id, questions$question_id)]
  list(answers = distinct(answers, user_id, question_id, .keep_all = TRUE),
       questions = filter(questions, question_id == first_id) |> select(-content, -first_id))
}

# How each question performed, with the ones to look at first. `discrimination` is the
# correlation between getting this question right and the share right on the rest of the
# exam. Below 0, weaker students did better on it than stronger ones, so `check` says to
# check the answer key. "weak" means it hardly separates stronger students from weaker.
analyze_questions <- function(exam_answers, min_students = 30) {
  exam_answers$answers |>
    mutate(rest = if (n() > 1) (sum(correct) - correct) / (n() - 1) else NA, .by = user_id) |>
    summarize(
      students = n(), percent_correct = round(100 * mean(correct), 1),
      discrimination = if (n() > 2 && isTRUE(sd(correct) > 0 && sd(rest) > 0))
        round(cor(correct, rest), 2) else NA,
      .by = question_id
    ) |>
    mutate(check = case_when(
      students < min_students ~ "too few students",
      discrimination < 0 ~ "check the answer key",
      percent_correct < 25 ~ "very hard",
      discrimination < 0.1 ~ "weak",
      .default = ""
    )) |>
    left_join(exam_answers$questions, by = "question_id") |>
    arrange(check == "", students < min_students, discrimination)
}

# An item response theory (IRT) model, the two-parameter logistic, for big classes. For
# each question, `slope` is how sharply it separates students, and `low` and `high` are
# its 95% interval. `difficulty` is the ability a student needs for an even chance, where
# 0 is the average student and most students are between -2 and 2. It's NA when the slope
# is too flat for it to mean anything. Questions with fewer than `min_answers` are left out.
fit_irt <- function(exam_answers, min_students = 200, min_answers = 30) {
  need(requireNamespace("mirt", quietly = TRUE), "Run install.packages(\"mirt\") first.")
  answers <- exam_answers$answers
  people <- n_distinct(answers$user_id)
  need(people >= min_students,
       paste0("Only ", people, " students took this exam, and this model needs about ",
              min_students, ". Use analyze_questions() instead."))
  usable <- summarize(answers, enough = n() >= min_answers,
                      varies = n_distinct(correct) == 2, .by = question_id)
  keep <- usable$question_id[usable$enough & usable$varies]
  if (length(keep) < nrow(usable))
    message("Left out ", sum(!usable$enough), " questions with fewer than ", min_answers,
            " answers, and ", sum(usable$enough & !usable$varies),
            " that everyone got right or everyone got wrong.")
  need(length(keep) >= 10, paste("Only", length(keep), "questions have enough answers, and",
                                 "this model needs 10. Use analyze_questions() instead."))

  ids <- unique(answers$user_id)
  table <- matrix(NA_real_, length(ids), length(keep), dimnames = list(NULL, keep))
  answers <- filter(answers, question_id %in% keep)
  table[cbind(match(answers$user_id, ids), match(answers$question_id, keep))] <- answers$correct
  table <- as.data.frame(table[rowSums(!is.na(table)) > 0, , drop = FALSE], optional = TRUE)

  # Mild priors keep a question with few answers from getting an extreme estimate.
  start <- mirt::mirt(table, 1, "2PL", pars = "values", verbose = FALSE)
  slopes <- start$name == "a1"
  start$prior.type[slopes | start$name == "d"] <- "norm"
  start$prior_1[slopes] <- 1
  start$prior_2[slopes] <- 1
  start$prior_1[start$name == "d"] <- 0
  start$prior_2[start$name == "d"] <- 2.5
  model <- mirt::mirt(table, 1, "2PL", pars = start, SE = TRUE, verbose = FALSE,
                      technical = list(NCYCLES = 3000))
  need(mirt::extract.mirt(model, "converged"),
       "The model didn't settle on an answer. Use analyze_questions() instead.")
  found <- mirt::coef(model, printSE = TRUE)[keep]
  value <- function(row, column) vapply(found, function(x) x[row, column], 1, USE.NAMES = FALSE)
  slope <- value("par", "a1")
  error <- value("SE", "a1")
  tibble(question_id = keep, answers = unname(colSums(!is.na(table))),
         slope = round(slope, 2), low = round(slope - 1.96 * error, 2),
         high = round(slope + 1.96 * error, 2),
         difficulty = if_else(slope >= 0.35, round(-value("par", "d") / slope, 2), NA)) |>
    left_join(exam_answers$questions, by = "question_id") |>
    arrange(slope)
}

# Saves an exam's settings, questions, and answer keys, including every question in the
# banks it draws from. questions.csv is for reading, and the .json files have everything
# Canvas sent. Pictures aren't included, and Canvas can't import these files.
back_up_exam <- function(course_id, exam, folder = "data") {
  quiz <- find_quiz(course_id, exam)
  path <- c("courses", course_id, "quizzes", quiz$id)
  settings <- read_canvas(path)
  groups <- read_canvas(c(path, "groups"))
  groups <- unlist(unname(groups[names(groups) == "quiz_groups"]), recursive = FALSE)
  problems <- character()
  read_or_note <- function(path, what) tryCatch(read_canvas(path), error = function(e) {
    problems <<- c(problems, paste0(what, " (", conditionMessage(e), ")"))
    NULL
  })
  number <- function(x) if (is.null(x)) 0 else x

  # Canvas can refuse this list after a course ends. That matters only if the exam has
  # questions that don't come from a bank.
  bank_of <- lapply(groups, function(g) g$assessment_question_bank_id)
  outside <- number(settings$question_count) -
    sum(vapply(groups, function(g) number(g$pick_count), 1))
  own <- tryCatch(read_canvas(c(path, "questions")), error = function(e) NULL)
  in_group <- lapply(own, function(q) q$quiz_group_id)
  if (sum(lengths(in_group) == 0) < outside)
    problems <- c(problems, "questions that aren't in a bank")
  for (g in groups[lengths(bank_of) == 0])
    if (!g$id %in% unlist(in_group)) problems <- c(problems, paste("question group", g$name))

  banks <- lapply(unique(unlist(bank_of)), function(id) {
    about <- read_or_note(c("question_banks", id), paste("question bank", id))
    questions <- if (!is.null(about))
      read_or_note(c("question_banks", id, "questions"), paste("question bank", about$title))
    list(id = id, title = about$title, questions = questions)
  })

  name <- gsub("(^-|-$)", "", gsub("[^a-z0-9]+", "-", tolower(exam)))
  folder <- file.path(folder, paste0("exam-backup-", name, "-",
                                     format(Sys.time(), "%Y-%m-%d-%H%M%S")))
  need(!dir.exists(folder), "There's already a backup from this second. Try again.")
  dir.create(folder, recursive = TRUE)
  save <- function(x, file) jsonlite::write_json(x, file.path(folder, file), pretty = TRUE,
                                                 auto_unbox = TRUE, null = "null", digits = NA)
  save(settings, "settings.json")
  save(groups, "groups.json")
  save(own, "own-questions.json")
  save(banks, "banks.json")
  readable <- function(questions, bank) bind_rows(lapply(questions, function(q) {
    text <- vapply(q$answers, function(a)
      plain_text(if (length(a$html) && nzchar(a$html)) a$html else a$text), "")
    right <- vapply(q$answers, function(a) isTRUE(a$weight > 0), NA)
    tibble(bank, question_id = as.character(q$id), type = q$question_type,
           question = plain_text(q$question_text), answers = paste(text, collapse = " | "),
           correct = paste(text[right], collapse = " | "))
  }))
  table <- bind_rows(readable(own, "(not in a bank)"),
                     lapply(banks, function(b) readable(b$questions, paste0("", b$title))))
  readr::write_excel_csv(table, file.path(folder, "questions.csv"))
  message("Saved ", nrow(table), " questions from ", length(banks), " banks and the exam ",
          "itself in ", folder, ". It has the answer key, so keep it private.")
  if (length(problems) > 0)
    warning("This backup is incomplete. Canvas didn't give: ",
            paste(problems, collapse = "; "), ".", call. = FALSE)
  invisible(folder)
}

# ---- Send -------------------------------------------------------------------

# Finds a Canvas assignment by its exact name, or by its ID.
find_column <- function(course_id, column) {
  need(length(course_id) == 1 && length(column) == 1 && !is.na(course_id) && !is.na(column),
       "Give one course ID and one column.")
  all <- rcanvas::get_assignment_list(course_id)
  found <- if (is.character(column)) filter(all, trimws(name) == trimws(column)) else
    filter(all, id == column)
  need(nrow(found) > 0, paste0("No assignment \"", column, "\" in this course."))
  need(nrow(found) == 1, paste0("More than one assignment is named \"", column,
                                "\". Rename one in Canvas, or use its ID."))
  found
}

# Lets students see their grades in one Canvas column.
show_grades <- function(course_id, column, user_id) {
  rcanvas::post_grades(course_id, find_column(course_id, column)$id, user_id)
}

# Sends grades to one Canvas column, given by name. By default it only shows the plan; add
# dry_run = FALSE to send. Unchanged grades are skipped. Replacing a grade that's
# already in Canvas also needs overwrite = TRUE. Whatever it sends is also saved to a
# file in the `record` folder, with the old and new grades.
upload_grades <- function(course_id, column, user_id, grade,
                          dry_run = TRUE, overwrite = FALSE,
                          record = "data/uploads") {
  need((isTRUE(dry_run) || isFALSE(dry_run)) && (isTRUE(overwrite) || isFALSE(overwrite)),
       "dry_run and overwrite must be TRUE or FALSE.")
  check_user_id(user_id)
  need(length(user_id) == length(grade), "user_id and grade must be the same length.")
  if (!is.numeric(grade) || !all(is.finite(grade)) || any(grade < 0))
    stop("Every grade must be a number, 0 or higher. Resolve missing grades first.")

  column <- find_column(course_id, column)
  assignment_id <- column$id
  if (!identical(unlist(column$submission_types), "none") ||
      !identical(column$grading_type, "points") || !isTRUE(column$points_possible == 100))
    stop(column$name, " isn't a grade-only column. Use an assignment with ",
         "\"No Submission\", graded in points, out of 100.")
  if (!isTRUE(column$omit_from_final_grade))
    stop("In Canvas, edit ", column$name, " and check \"Do not count this assignment ",
         "towards the final grade\" first.")
  if (!isTRUE(column$published)) stop("Publish ", column$name, " in Canvas first.")
  if (!isTRUE(column$post_manually))
    stop("Students would see these grades at once. In the Canvas Gradebook, set ",
         column$name, "'s Grade Posting Policy to Manually first.")

  current <- rcanvas::get_course_submissions(course_id, assignment_ids = assignment_id)
  if (!"entered_score" %in% names(current)) current$entered_score <- current$score
  if (anyDuplicated(current$user_id) || any(current$assignment_id != assignment_id))
    stop("Canvas returned unexpected records for ", column$name, ". Try again.")
  adjusted <- sum(abs(current$score - current$entered_score) > 0.001, na.rm = TRUE)
  current <- select(current, user_id, current = entered_score, excused, posted_at)
  plan <- tibble(user_id, new = grade) |> left_join(current, by = "user_id")
  unknown <- setdiff(user_id, current$user_id)
  if (length(unknown) > 0)
    stop("Not in this column in Canvas: ", toString(unknown))
  if (any(plan$excused, na.rm = TRUE))
    stop("Excused from this column in Canvas: ",
         toString(plan$user_id[plan$excused %in% TRUE]))

  plan <- plan |>
    filter(is.na(current) | abs(new - current) > 0.001) |>
    mutate(visible = !is.na(posted_at)) |>
    select(user_id, current, new, visible)
  replaced <- sum(!is.na(plan$current))
  message("Course ", course_id, ", assignment ", assignment_id, ", ", column$name, ": ",
          nrow(plan) - replaced, " new, ", replaced, " changed, ",
          length(user_id) - nrow(plan), " unchanged.\nGrades run from ",
          min(grade), " to ", max(grade), ".")
  if (any(grade > 100))
    warning(sum(grade > 100), " grades are above 100. Check that's right.", call. = FALSE)
  if (adjusted > 0)
    warning("Canvas changed ", adjusted, " scores after they were entered, probably with ",
            "a late policy. Check the column in the Gradebook.", call. = FALSE)
  if (any(plan$visible))
    message(sum(plan$visible), " of these students would see the new grade at once, ",
            "because theirs is already posted.")

  if (dry_run) {
    message("Nothing sent. Add dry_run = FALSE to send.")
  } else if (nrow(plan) > 0) {
    if (!overwrite && (replaced > 0 || any(plan$visible)))
      stop("This would replace grades or show them at once. Check the plan, then ",
           "add overwrite = TRUE if that's what you want.")
    # Save the plan before sending, so there's a record even if something fails.
    dir.create(record, recursive = TRUE, showWarnings = FALSE)
    file <- tempfile(paste0(format(Sys.time(), "%Y-%m-%d-%H%M%S"), "-", assignment_id, "-"),
                     record, ".csv")
    log <- mutate(plan, course_id, assignment_id, .before = 1) |> mutate(confirmed = NA)
    readr::write_csv(log, file)
    result <- rcanvas::update_grades(course_id, assignment_id, plan$user_id, plan$new)
    confirmed <- result$user_id[result$verified %in% TRUE]
    log$confirmed <- as.character(log$user_id) %in% as.character(confirmed)
    readr::write_csv(log, file)
    message("Record saved in ", file)
    failed <- setdiff(as.character(plan$user_id), as.character(confirmed))
    if (length(failed) > 0)
      stop("Canvas didn't confirm grades for: ", toString(failed),
           ". Others may have been saved. Check the Gradebook before posting.")
    message("Canvas confirmed the grades. Check the Gradebook, then post them.")
  } else {
    message("Nothing to send: Canvas already has these grades.")
  }
  plan
}

# Letter grades as "PeopleSoft ID, letter", with no header row.
write_letters <- function(final, file) {
  if ("on_hold" %in% names(final)) final <- not_held(final)
  need(no_blanks(final$letter), "Some students have no letter grade yet.")
  need(no_blanks(final$student_id) && !anyDuplicated(final$student_id),
       "A PeopleSoft ID is blank or repeated.")
  readr::write_csv(select(final, student_id, letter), file, col_names = FALSE)
}

# ---- Write to students ------------------------------------------------------

# Sends a Canvas Inbox message. By default it only shows who would get it; add
# dry_run = FALSE to send. Each student gets a separate thread, so students never
# see each other. Anyone in `copy`, such as a TA's full name, joins every thread.
send_message <- function(course_id, user_id, subject, body, copy = NULL, dry_run = TRUE) {
  need(isTRUE(dry_run) || isFALSE(dry_run), "dry_run must be TRUE or FALSE.")
  need(is.character(subject) && length(subject) == 1 && no_blanks(subject) &&
         nchar(subject) <= 255, "Give one subject, up to 255 characters.")
  need(is.character(body) && length(body) == 1 && no_blanks(body), "Give one message.")
  check_user_id(user_id)
  need(length(user_id) <= 100,
       "That's over 100 students. Use post_announcement() to reach a whole class.")

  people <- rcanvas::get_course_items(course_id, "enrollments") |>
    filter(enrollment_state == "active") |>
    distinct(user_id, name = user.name, student = role == "StudentEnrollment")
  unknown <- setdiff(user_id, people$user_id[people$student])
  need(length(unknown) == 0,
       paste("Not active students in this course:", toString(unknown)))
  if (is.character(copy)) {
    matches <- filter(people, !student, name %in% copy) |> distinct(user_id, name)
    need(setequal(matches$name, copy) && !anyDuplicated(matches$name),
         paste("Not one teacher or TA each, by full name:", toString(copy)))
    copy <- matches$user_id
  }
  not_staff <- setdiff(copy, people$user_id[!people$student])
  not_staff <- union(not_staff, intersect(copy, people$user_id[people$student]))
  need(length(not_staff) == 0,
       paste("copy is only for teachers and TAs in this course, not:", toString(not_staff)))

  to <- tibble(user_id) |> left_join(filter(people, student), by = "user_id") |>
    select(user_id, name)
  staff <- unique(people$name[people$user_id %in% copy])
  message("To ", nrow(to), if (nrow(to) == 1) " student" else " students, in separate threads",
          if (length(copy) > 0) paste0(", each with ", toString(staff)), ".\n",
          "Subject: ", subject, "\n\n", body, "\n")
  if (dry_run) {
    message("Nothing sent. Add dry_run = FALSE to send.")
    return(to)
  }

  send <- function(ids, group) rcanvas::create_conversation(
    ids, subject = subject, body = body, course_id = course_id, group_conversation = group)
  reached <- function(threads)
    unlist(lapply(threads, function(t) vapply(t$participants, \(p) as.character(p$id), "")))
  if (length(copy) == 0) {
    failed <- setdiff(as.character(user_id), reached(send(user_id, FALSE)))
  } else {
    # Canvas can drop someone from a shared thread, so rcanvas checks each for a minute.
    ok <- vapply(user_id, function(id) tryCatch(
      all(as.character(c(id, copy)) %in% reached(send(c(id, copy), TRUE))),
      error = function(e) { message(id, ": ", conditionMessage(e)); FALSE }), TRUE)
    failed <- user_id[!ok]
  }
  if (length(failed) > 0)
    stop("Couldn't confirm the message to: ", toString(failed), ". It may still have been ",
         "sent, and the others were. Check your Canvas Inbox before you send again.")
  message("Sent. Canvas shows everyone in their threads.")
  to
}

# Posts an announcement to the whole class. By default it only shows it; add
# dry_run = FALSE to post. Canvas has no draft announcements, so it goes out at once
# unless you give a later time in `post_at`, such as "2027-03-01 09:00".
post_announcement <- function(course_id, title, html, post_at = NULL, dry_run = TRUE,
                              timezone = "America/Chicago") {
  need(isTRUE(dry_run) || isFALSE(dry_run), "dry_run must be TRUE or FALSE.")
  need(is.character(title) && length(title) == 1 && no_blanks(title) &&
         is.character(html) && length(html) == 1 && no_blanks(html),
       "Give one title and one message.")
  when <- "now"
  if (!is.null(post_at)) {
    time <- as.POSIXct(post_at, timezone, "%Y-%m-%d %H:%M")
    need(length(time) == 1 && !is.na(time) && time > Sys.time(),
         "Write post_at as a future time, like \"2027-03-01 09:00\".")
    when <- format(time, "%A, %B %d, %Y at %H:%M %Z")
    post_at <- format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  }
  message("To everyone in course ", course_id, ", ", when, ".\nTitle: ", title, "\n\n",
          html, "\n")
  if (dry_run) {
    message("Nothing posted. Add dry_run = FALSE to post.")
  } else {
    rcanvas::create_announcement(course_id, title, html, published = TRUE,
                                 delayed_post_at = post_at)
  }
  invisible()
}
