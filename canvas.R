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

# Stops with an explanation if a setting in course.R can't be right.
check_course <- function(course) {
  exams <- course$exams
  other <- course$other_work
  excused <- course$excused
  scale <- course$scale
  shares <- c(course$exam_share, other$share)
  day <- as.Date(exams$last_day, format = "%Y-%m-%d")

  need(no_blanks(exams$exam) && !anyDuplicated(exams$exam), "Each exam needs its own name.")
  need(!anyDuplicated(c(exams$assignment_id, other$assignment_id)),
       "An assignment ID is listed twice in course.R.")
  need(all(is.finite(c(exams$max, other$max)) & c(exams$max, other$max) > 0),
       "Every max must be a number above 0.")
  need(all(is.finite(c(exams$curve, exams$plus)) & c(exams$curve, exams$plus) >= 0),
       "curve and plus must be numbers, 0 or higher.")
  need(is.logical(exams[["closed"]]) && !anyNA(exams[["closed"]]) &&
         (nrow(other) == 0 || is.logical(other[["closed"]]) && !anyNA(other[["closed"]])),
       "exams and other_work need a closed column of TRUE or FALSE.")
  need(!anyNA(day), "Write each last_day like \"2027-02-18\".")
  need(course$timezone %in% OlsonNames(), "timezone isn't one R knows.")
  need(length(course$exam_weights) == nrow(exams),
       "exam_weights needs one weight per exam.")
  need(all(course$exam_weights >= 0) && isTRUE(all.equal(sum(course$exam_weights), 1)),
       "exam_weights must be 0 or more and add up to 1.")
  need(all(shares >= 0) && isTRUE(all.equal(sum(shares), 1)),
       "exam_share and the other_work shares must be 0 or more and add up to 1.")
  need(no_blanks(excused$student_id) && !anyDuplicated(excused[c("student_id", "exam")]),
       "excused has a blank ID, or lists a student twice for the same exam.")
  need(is.null(course$curve_unexcused_makeups) || isTRUE(course$curve_unexcused_makeups) ||
         isFALSE(course$curve_unexcused_makeups),
       "curve_unexcused_makeups must be TRUE or FALSE.")
  need(is.null(course$curve_rule) || is.function(course$curve_rule),
       "curve_rule must be a function.")
  need(all(excused$exam %in% exams$exam),
       "excused names an exam that isn't in the exams table.")
  need(is.numeric(scale) && all(is.finite(scale)) && !anyDuplicated(scale) &&
         !is.null(names(scale)) && no_blanks(names(scale)) && !anyDuplicated(names(scale)),
       "scale needs a different letter and a different number for each cutoff.")
  need(!"F" %in% names(scale), "Leave F out of scale. It's anything below the last cutoff.")
}

# Stops if a max in course.R differs from the points possible in Canvas.
check_max <- function(rows, gradebook) {
  in_canvas <- attr(gradebook, "canvas_assignments")
  if (is.null(in_canvas)) return(invisible())
  wrong <- distinct(rows, assignment_id, max) |>
    inner_join(select(in_canvas, assignment_id = id, name, points_possible),
               by = "assignment_id") |>
    filter(abs(max - points_possible) > 0.001)
  need(nrow(wrong) == 0,
       paste0("max in course.R doesn't match the points possible in Canvas: ",
              paste0(wrong$name, " is ", wrong$points_possible, " in Canvas", collapse = "; ")))
}

# Adds Canvas's record of each assignment. `points` is the score, or NA if it's
# unresolved: excused in Canvas, waiting to be graded, resubmitted since grading,
# or not assigned. `absent` marks work never turned in, including work Canvas gave
# an automatic zero for being missing. It's NA until you set `closed` to TRUE in
# course.R, and 0 after that.
add_points <- function(rows, gradebook) {
  check_max(rows, gradebook)
  records <- gradebook |>
    filter(assignment_id %in% rows$assignment_id) |>
    select(user_id, assignment_id, score, submitted_at, workflow_state,
           canvas_excused = excused, current = grade_matches_current_submission,
           any_of(c(canvas_missing = "missing")))
  if (!"canvas_missing" %in% names(records)) records$canvas_missing <- NA
  if (anyDuplicated(records[c("user_id", "assignment_id")]))
    stop("The gradebook repeats a submission. Download it again.")

  rows <- rows |>
    left_join(records, by = c("user_id", "assignment_id")) |>
    mutate(given = any(!is.na(score)), .by = assignment_id) |>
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

# Grade out of 100. The curve applies only where `use_curve` is TRUE. With any
# curve, a zero stays a zero and nothing goes above 100.
exam_grade <- function(raw, use_curve, curve, plus, rule = NULL) {
  if (is.null(rule)) rule <- curve_score
  curved <- rule(raw, curve, plus)
  on <- use_curve & !is.na(raw) & raw > 0
  need(is.numeric(curved) && length(curved) == length(raw) &&
         all(is.finite(curved[on])) && all(curved[on] >= 0),
       "curve_rule must return one number, 0 or higher, for each score.")
  round(100 * if_else(on, pmin(curved, 1), raw), 1)
}

# One row per student per exam. Once an exam is closed, a student who never took it
# has grade 0 and `missed` TRUE. Unresolved work has grade NA (see add_points). An
# exam taken after `last_day` is a makeup. It's curved like any other exam, unless
# curve_unexcused_makeups is FALSE and the student isn't listed in `excused`.
grade_exams <- function(students, gradebook, course) {
  check_students(students)
  check_course(course)
  note_unknown(course$excused$student_id, students, "excused")

  exams <- cross_join(students, course$exams) |>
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
      letter = letter_grade(grade, course$scale)
    )
  if (any(!is.na(exams$submitted_at) & is.na(exams$taken_on)))
    stop("Canvas sent a submission time this code can't read.")
  undated <- sum(!is.na(exams$points) & !exams$missed & is.na(exams$taken_on))
  if (undated > 0)
    message(undated, " scores have no submission date (paper exams, for example), ",
            "so they count as regular exams, not makeups.")
  select(exams, user_id, student, student_id, exam, raw, grade, letter,
         missed, taken_on, makeup, excused, curved)
}

# One row per student. Exams are weighted from each student's best to worst.
# `extra_credit` is an optional table with columns student_id and points.
# `final` is NA for anyone with unresolved work.
grade_course <- function(students, gradebook, course, extra_credit = NULL) {
  if (is.null(extra_credit))
    extra_credit <- tibble(student_id = character(), points = numeric())
  need(no_blanks(extra_credit$student_id) && !anyDuplicated(extra_credit$student_id),
       "extra_credit has a blank ID, or lists a student more than once.")
  need(is.numeric(extra_credit$points) && all(is.finite(extra_credit$points)) &&
         all(extra_credit$points >= 0),
       "Every extra_credit entry needs points, 0 or higher.")
  note_unknown(extra_credit$student_id, students, "extra_credit")

  exams <- grade_exams(students, gradebook, course) |>
    summarize(
      exams = sum(sort(grade, decreasing = TRUE, na.last = TRUE) * course$exam_weights),
      missed = sum(missed), .by = user_id
    )
  other <- cross_join(students, course$other_work) |>
    add_points(gradebook) |>
    summarize(other = sum(100 * points / max * share), .by = user_id)

  final <- students |>
    left_join(exams, by = "user_id") |>
    left_join(other, by = "user_id") |>
    left_join(select(extra_credit, student_id, extra = points), by = "student_id") |>
    mutate(
      other = if (nrow(course$other_work) == 0) 0 else other,
      extra = coalesce(extra, 0),
      final = round(exams * course$exam_share + other + extra, 2),
      letter = letter_grade(final, course$scale)
    )
  unresolved <- sum(is.na(final$final))
  if (unresolved > 0)
    message(unresolved, " students have no final grade yet, because some work is ",
            "ungraded, excused in Canvas, or not closed in course.R. ",
            "See filter(final, is.na(final)).")
  final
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

# ---- Send -------------------------------------------------------------------

# Sends grades to one Canvas column. By default it only shows the plan; add
# dry_run = FALSE to send. Unchanged grades are skipped. Replacing a grade that's
# already in Canvas also needs overwrite = TRUE.
upload_grades <- function(course_id, assignment_id, user_id, grade,
                          dry_run = TRUE, overwrite = FALSE) {
  need(length(course_id) == 1 && length(assignment_id) == 1 &&
         !is.na(course_id) && !is.na(assignment_id),
       "Give one course ID and one assignment ID.")
  need((isTRUE(dry_run) || isFALSE(dry_run)) && (isTRUE(overwrite) || isFALSE(overwrite)),
       "dry_run and overwrite must be TRUE or FALSE.")
  if (length(user_id) == 0 || length(user_id) != length(grade))
    stop("user_id and grade must be the same length, and not empty.")
  if (anyNA(user_id) || anyDuplicated(user_id))
    stop("user_id has a missing or repeated ID.")
  if (!is.numeric(grade) || !all(is.finite(grade)) || any(grade < 0))
    stop("Every grade must be a number, 0 or higher. Resolve missing grades first.")

  column <- rcanvas::get_assignment_list(course_id) |> filter(id == assignment_id)
  if (nrow(column) != 1) stop("No assignment ", assignment_id, " in this course.")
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
          length(user_id) - nrow(plan), " unchanged. Grades run from ",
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
    result <- rcanvas::update_grades(course_id, assignment_id, plan$user_id, plan$new)
    confirmed <- result$user_id[result$verified %in% TRUE]
    failed <- setdiff(as.character(plan$user_id), as.character(confirmed))
    if (length(failed) > 0)
      stop("Canvas didn't confirm grades for: ", toString(failed),
           ". Others may have been saved. Check the Gradebook before posting.")
    message("Canvas confirmed the grades. Check the Gradebook, then post them.")
  }
  plan
}

# Letter grades as "PeopleSoft ID, letter", with no header row.
write_letters <- function(final, file) {
  need(no_blanks(final$letter), "Some students have no letter grade yet.")
  need(no_blanks(final$student_id) && !anyDuplicated(final$student_id),
       "A PeopleSoft ID is blank or repeated.")
  readr::write_csv(select(final, student_id, letter), file, col_names = FALSE)
}

# ---- Write to students ------------------------------------------------------

# Sends a Canvas Inbox message. By default it only shows who would get it; add
# dry_run = FALSE to send. Each student gets a separate thread, so students never
# see each other. Anyone in `copy`, such as a TA, joins every student's thread.
send_message <- function(course_id, user_id, subject, body, copy = NULL, dry_run = TRUE) {
  need(isTRUE(dry_run) || isFALSE(dry_run), "dry_run must be TRUE or FALSE.")
  need(is.character(subject) && length(subject) == 1 && no_blanks(subject) &&
         nchar(subject) <= 255, "Give one subject, up to 255 characters.")
  need(is.character(body) && length(body) == 1 && no_blanks(body), "Give one message.")
  need(length(user_id) > 0 && !anyNA(user_id) && !anyDuplicated(user_id),
       "user_id is empty, or has a missing or repeated ID.")
  need(length(user_id) <= 100,
       "That's over 100 students. Use post_announcement() to reach a whole class.")

  people <- rcanvas::get_course_items(course_id, "enrollments") |>
    filter(enrollment_state == "active") |>
    distinct(user_id, name = user.name, student = role == "StudentEnrollment")
  unknown <- setdiff(user_id, people$user_id[people$student])
  need(length(unknown) == 0, paste("Not active students in this course:", toString(unknown)))
  not_staff <- setdiff(copy, people$user_id[!people$student])
  not_staff <- union(not_staff, intersect(copy, people$user_id[people$student]))
  need(length(not_staff) == 0,
       paste("copy is only for teachers and TAs in this course, not:", toString(not_staff)))

  to <- tibble(user_id) |> left_join(filter(people, student), by = "user_id") |>
    select(user_id, name)
  staff <- unique(people$name[people$user_id %in% copy])
  message("To ", nrow(to), " students, in separate threads",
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
