# Run from the project folder: testthat::test_dir("tests")
# All students are made up, and nothing contacts Canvas.
library(testthat)
root <- if (file.exists("canvas.R")) "." else ".."
source(file.path(root, "canvas.R"), local = TRUE)
source(file.path(root, "course-example.R"), local = TRUE)

course$exams$curve <- 0.2
course$exams$plus <- 0.05
course$exams$closed <- TRUE
course$curve_unexcused_makeups <- FALSE     # the stricter rule; TRUE is tested below
course$exam_share <- 0.9
course$other_work <- tibble(work = "Syllabus quiz", assignment = "Syllabus quiz", max = 20,
                            closed = TRUE)
course$work_shares <- tibble(work = "Syllabus quiz", share = 0.1, drop = 0)
students <- tibble(user_id = 1:3, student = c("A, A", "B, B", "C, C"),
                   student_id = c("0000001", "0000002", "0000003"))
titles <- c("Exam 1", "Exam 2", "Exam 3", "Syllabus quiz", "Quiz 1", "Quiz 2", "Quiz 3")
work <- function(user_id, assignment_id, score, day)
  tibble(user_id, assignment_id, assignment_name = titles[assignment_id - 1000], score,
         submitted_at = if_else(is.na(score), NA, paste0(day, "T18:00:00Z")),
         workflow_state = if_else(is.na(score), "unsubmitted", "graded"),
         excused = NA, grade_matches_current_submission = TRUE)
gradebook <- bind_rows(
  work(1:3, 1001, c(32, 32, 50), c("2027-02-18", "2027-02-20", "2027-02-18")),
  work(1:3, 1002, c(40, 40, NA), "2027-03-25"),          # student 3 misses Exam 2
  work(1:3, 1003, 25, "2027-04-29"),
  work(1:3, 1004, c(20, 10, NA), "2027-01-20")
)
change <- function(id, assignment, ...)
  rows_update(gradebook, tibble(user_id = id, assignment_id = assignment, ...),
              by = c("user_id", "assignment_id"))
quiet <- suppressMessages

test_that("the curve raises scores and stays within bounds", {
  raw <- seq(0, 1, 0.05)
  curved <- curve_score(raw, 0.3, 0.05)
  expect_true(all(curved >= raw & curved <= 1))
  expect_equal(curved[1], 0)
  expect_equal(curve_score(0.64, 0.2, 0.05), 0.81)
})

test_that("ties round up, and exams stop at 100", {
  expect_equal(round_up(c(63.995, 93.995, 63.994, 0.05 * 1279.9), 2), c(64, 94, 63.99, 64))
  over <- change(2, 1001, score = 52)                 # an unexcused, uncurved makeup
  expect_warning(exams <- grade_exams(students, over, course), "above max")
  expect_equal(exams$grade[4], 100)
})

test_that("letters change exactly at the cutoffs", {
  expect_equal(letter_grade(c(100, 94, 93.99, 90, 61, 60.99, 0), course$scale),
               c("A", "A", "A-", "A-", "D-", "F", "F"))
})

test_that("flat and custom curves work, with the same limits", {
  exam1 <- function(course) filter(grade_exams(students, gradebook, course), exam == "Exam 1")
  exam2 <- function(course) filter(grade_exams(students, gradebook, course), exam == "Exam 2")
  course$exams$curve <- 0                                     # a flat 5 points
  expect_equal(exam1(course)$grade, c(69, 64, 100))           # 64 is an unexcused makeup
  expect_equal(exam2(course)$grade, c(85, 85, 0))             # a missed exam stays 0
  course$curve_rule <- function(raw, curve, plus) sqrt(raw)
  expect_equal(exam1(course)$grade, c(80, 64, 100))
  course$curve_rule <- function(raw, curve, plus) raw + 0.3   # missed stays 0, top is 100
  expect_equal(exam2(course)$grade, c(100, 100, 0))
  shown <- compare_curves(grade_exams(students, gradebook, course), "Exam 1", 0, 0,
                          course$scale, rule = \(raw, curve, plus) sqrt(raw))
  expect_equal(shown$median, 80)
  course$curve_rule <- function(raw, curve, plus) mean(raw)
  expect_error(exam1(course), "one number")
  course$curve_rule <- function(raw, curve, plus) raw - 2
  expect_error(exam1(course), "one number")
  course$curve_rule <- "sqrt"
  expect_error(check_course(course), "must be a function")
})

test_that("another letter scale works", {
  course$scale <- c("A" = 90, "B" = 80, "C" = 70, "D" = 60)
  final <- grade_course(students, gradebook, course)
  expect_equal(final$letter, letter_grade(final$final, course$scale))
  expect_equal(letter_grade(c(90, 89.99, 60, 59.99), course$scale), c("A", "B", "D", "F"))
  expect_equal(as.character(letter_table(final$letter, course$scale)$letter),
               c("A", "B", "C", "D", "F"))
  course$scale <- c(course$scale, "F" = 0)
  expect_error(check_course(course), "Leave F out")
})

test_that("makeups are curved by default", {
  grades <- function(course)
    filter(grade_exams(students, gradebook, course), exam == "Exam 1")$grade
  for (setting in list(TRUE, NULL)) {
    course$curve_unexcused_makeups <- setting
    expect_equal(grades(course), c(81, 81, 100))
  }
  shown <- compare_curves(grade_exams(students, gradebook, course), "Exam 1", 0.2, 0.05,
                          course$scale)
  expect_equal(shown$DF, 0)
  course$curve_unexcused_makeups <- NA
  expect_error(check_course(course), "TRUE or FALSE")
})

test_that("with the stricter rule, only unexcused makeups lose the curve", {
  exams <- grade_exams(students, gradebook, course)
  expect_equal(filter(exams, exam == "Exam 1")$grade, c(81, 64, 100))
  course$excused <- tibble(student_id = "0000002", exam = "Exam 1")
  exams <- grade_exams(students, gradebook, course)
  expect_equal(filter(exams, exam == "Exam 1")$grade, c(81, 81, 100))
})

test_that("an evening exam counts on its Houston date, not its UTC date", {
  late <- mutate(gradebook, submitted_at = if_else(
    user_id == 1 & assignment_id == 1001, "2027-02-19T02:00:00Z", submitted_at))
  expect_false(grade_exams(students, late, course)$makeup[1])
})

test_that("a missed exam is a zero, and weights run from best to worst", {
  missed <- grade_exams(students, gradebook, course) |> filter(user_id == 3, exam == "Exam 2")
  expect_true(missed$missed)
  expect_equal(missed$grade, 0)
  final <- grade_course(students, gradebook, course)
  exam3 <- 100 * (0.5 + 0.2 * sqrt(0.5) + 0.05)
  expect_equal(final$exams[3], 100 * 0.40 + round(exam3, 1) * 0.35)
  expect_equal(final$missed, c(0, 0, 1))
})

test_that("a score of zero is not a missed exam", {
  zero <- grade_exams(students, change(1, 1001, score = 0), course)[1, ]
  expect_equal(zero$grade, 0)
  expect_false(zero$missed)
})

test_that("other work and extra credit are added", {
  final <- grade_course(students, gradebook, course,
                        tibble(student_id = "0000002", points = 1.5))
  expect_equal(final$other, c(10, 5, 0))
  expect_equal(final$extra, c(0, 1.5, 0))
  expect_equal(final$final, round(final$exams * 0.9 + final$other + final$extra, 2))
})

test_that("unresolved work gives no final grade, not a zero", {
  has_final <- function(gradebook)
    !is.na(quiet(grade_course(students, gradebook, course))$final)
  expect_equal(has_final(change(1, 1001, excused = TRUE)), c(FALSE, TRUE, TRUE))
  expect_equal(has_final(change(1, 1001, score = NA)), c(FALSE, TRUE, TRUE))
  expect_equal(has_final(change(1, 1002, workflow_state = "pending_review")),
               c(FALSE, TRUE, TRUE))
  expect_equal(has_final(change(1, 1004, grade_matches_current_submission = FALSE)),
               c(FALSE, TRUE, TRUE))
  # No record for one student, and an exam nobody has taken (or a wrong ID)
  expect_equal(has_final(filter(gradebook, user_id != 1 | assignment_id != 1003)),
               c(FALSE, TRUE, TRUE))
  expect_equal(has_final(filter(gradebook, assignment_id != 1003)), rep(FALSE, 3))
  final <- quiet(grade_course(students, change(1, 1001, excused = TRUE), course))
  expect_error(write_letters(final, tempfile()), "no letter")
})

test_that("final grades use the scores and settings passed in", {
  before <- grade_course(students, gradebook, course)$final[1]
  expect_gt(grade_course(students, change(1, 1003, score = 45), course)$final[1], before)
  course$exams$curve <- 0
  expect_lt(grade_course(students, gradebook, course)$final[1], before)
})

test_that("assignments are found by name", {
  expect_message(grade_exams(students, filter(gradebook, assignment_id != 1003), course),
                 "Not in the gradebook yet: Exam 3")
  spaces <- mutate(gradebook, assignment_name = paste0(assignment_name, " "))
  expect_equal(grade_course(students, spaces, course), grade_course(students, gradebook, course))
  same <- mutate(gradebook, assignment_name = sub("Exam 3", "Exam 2", assignment_name))
  expect_error(grade_exams(students, same, course), "More than one assignment in Canvas")
})

test_that("an empty gradebook is explained", {
  expect_error(grade_exams(students, gradebook[0, ], course), "gradebook is empty")
  expect_error(not_scored(students, tibble(), "Exam 1"), "gradebook is empty")
})

test_that("repeated records and unreadable dates are refused", {
  expect_error(grade_exams(students, bind_rows(gradebook, gradebook[1, ]), course), "repeats")
  expect_error(grade_exams(students, change(1, 1001, submitted_at = "Feb 18"), course), "time")
})

test_that("the curve preview matches the grades", {
  exams <- grade_exams(students, gradebook, course)
  shown <- compare_curves(exams, "Exam 1", 0.2, 0.05, course$scale)
  expect_equal(shown$median, 81)              # 81, 64 (unexcused makeup), 100
  expect_equal(c(shown$A, shown$DF), c(33.3, 33.3))
  expect_error(compare_curves(exams, "exam 1", 0, 0, course$scale), "Yours are: Exam 1")
  expect_equal(compare_curves(exams, "Exam 2", 0, 0, course$scale)$median, 80)
})

test_that("settings that can't be right are refused", {
  refuse <- function(problem, ...) {
    course[...names()] <- list(...)
    expect_error(check_course(course), problem)
  }
  expect_no_error(check_course(course))
  refuse("add up to 1", exam_share = 0.8)
  refuse("add up to 1", exam_weights = c(1.1, 0, -0.1))
  refuse("one weight per exam", exam_weights = c(0.5, 0.5))
  refuse("above 0", exams = mutate(course$exams, max = 0))
  refuse("last_day", exams = mutate(course$exams, last_day = "2/18/2027"))
  refuse("closed", exams = select(course$exams, -closed))
  refuse("listed twice", exams = mutate(course$exams, exam = "Exam 1"))
  refuse("timezone", timezone = "Houston")
  refuse("isn't in the exams", excused = tibble(student_id = "0000001", exam = "Exam 9"))
  refuse("twice", excused = tibble(student_id = "0000001", exam = "Exam 1", note = 1:2))
  refuse("scale", scale = c("A" = 94, "B" = 80, 70))
  refuse("scale", scale = c("A" = 90, "B" = NA, "C" = 60))
  refuse("scale", scale = c("A" = 90, "A" = 80))
  refuse("max", exams = mutate(course$exams, max = Inf))
})

test_that("a repeated student is refused, not graded twice", {
  roster <- tibble(student_id = c("0000001", "0000001"), level = c("Junior", "Senior"))
  joined <- left_join(students, roster, by = "student_id")
  expect_error(grade_exams(joined, gradebook, course), "repeated rows")
  expect_error(grade_course(joined, gradebook, course), "repeated rows")
  students$student_id[2] <- NA
  expect_error(grade_course(students, gradebook, course), "blank")
  final <- tibble(student_id = c("0000001", "0000001"), letter = c("A", "B"))
  expect_error(write_letters(final, tempfile()), "repeated")
  expect_error(write_letters(tibble(student_id = "0000001", letter = ""), tempfile()),
               "no letter")
})

test_that("missing work is a zero only once it's closed", {
  open <- course
  open$exams$closed <- c(TRUE, FALSE, TRUE)
  exam2 <- quiet(grade_exams(students, gradebook, open)) |> filter(exam == "Exam 2")
  expect_equal(exam2$grade[3], NA_real_)
  expect_false(exam2$missed[3])
  expect_equal(is.na(quiet(grade_course(students, gradebook, open))$final),
               c(FALSE, FALSE, TRUE))
  # Canvas's automatic zero for missing work is a missed exam, not one taken.
  auto <- mutate(gradebook, missing = user_id == 3 & assignment_id == 1002,
                 score = if_else(missing, 0, score),
                 workflow_state = if_else(missing, "graded", workflow_state))
  expect_true(filter(quiet(grade_exams(students, auto, course)), exam == "Exam 2")$missed[3])
  expect_equal(filter(quiet(grade_exams(students, auto, open)), exam == "Exam 2")$grade[3],
               NA_real_)
  # Turned in, but with no score or date: unresolved, never zero.
  odd <- change(3, 1002, workflow_state = "submitted")
  expect_equal(quiet(grade_course(students, odd, course))$final[3], NA_real_)
})

test_that("max must match Canvas", {
  attr(gradebook, "canvas_assignments") <-
    tibble(id = 1001:1004, name = titles[1:4], points_possible = c(50, 50, 50, 20))
  expect_no_error(grade_course(students, gradebook, course))
  course$exams$max[1] <- 100
  expect_error(grade_course(students, gradebook, course), "points possible")
})

test_that("bad extra credit is refused", {
  try_extra <- function(id, points)
    grade_course(students, gradebook, course, tibble(student_id = id, points = points))
  expect_error(try_extra("0000001", NA_real_), "points")
  expect_error(try_extra("0000001", -10), "points")
  expect_error(try_extra(NA_character_, 1), "blank")
  expect_error(try_extra(1, 1), "read as text")
  expect_error(try_extra(c("0000001", "0000001"), 1), "more than once")
})

test_that("the roster drops blank IDs and refuses repeated ones", {
  roster <- tibble(id = 1:3, sortable_name = c("A, A", "B, B", "Student, Test"),
                   sis_user_id = c("0000001", "0000002", NA),
                   integration_id = c("aa1", "bb2", NA))
  local_mocked_bindings(get_course_items = function(...) roster, .package = "rcanvas")
  expect_equal(quiet(get_students(1))$student_id, c("0000001", "0000002"))
  expect_equal(quiet(get_students(1))$cougarnet, c("aa1", "bb2"))
  expect_true(all(is.na(local({
    local_mocked_bindings(get_course_items = function(...) select(roster, -integration_id),
                          .package = "rcanvas")
    quiet(get_students(1))$cougarnet
  }))))
  roster$sis_user_id[2] <- "0000001"
  expect_error(quiet(get_students(1)), "share an ID")
})

# A pretend Canvas column holding grades 80, 70 and none.
column <- tibble(id = 9, name = "Exam 1 curved", submission_types = list("none"),
                 grading_type = "points", points_possible = 100, published = TRUE,
                 post_manually = TRUE, omit_from_final_grade = TRUE)
in_canvas <- tibble(user_id = 1:3, assignment_id = 9, score = c(80, 70, NA), excused = NA,
                    posted_at = NA_character_)

# Uploads to that column. `reply` is what rcanvas reports back after sending.
record <- tempfile("uploads")
try_upload <- function(user_id = 1:3, grade = c(80, 75, 90), ..., col = column, to = 9,
                       existing = in_canvas, reply = \(sent) mutate(sent, verified = TRUE)) {
  sent <- NULL
  local_mocked_bindings(
    get_assignment_list = function(...) col,
    get_course_submissions = function(...) existing,
    update_grades = function(course_id, assignment_id, user_id, grade) {
      sent <<- tibble(user_id = as.character(user_id), grade)
      reply(sent)
    },
    .package = "rcanvas"
  )
  plan <- quiet(upload_grades(1, to, user_id, grade, record = record, ...))
  list(plan = plan, sent = sent)
}

test_that("upload_grades previews, then sends only changes", {
  preview <- try_upload()
  expect_equal(preview$plan$user_id, 2:3)
  expect_null(preview$sent)
  sent <- try_upload(dry_run = FALSE, overwrite = TRUE)$sent
  expect_equal(sent$grade, c(75, 90))
  expect_null(try_upload(1, 80, dry_run = FALSE)$sent)
})

test_that("replacing or showing a grade needs overwrite = TRUE", {
  expect_error(try_upload(dry_run = FALSE), "overwrite")
  expect_equal(try_upload(3, 90, dry_run = FALSE)$sent$grade, 90)
  posted <- mutate(in_canvas, posted_at = "2027-03-01T00:00:00Z")
  expect_error(try_upload(3, 90, dry_run = FALSE, existing = posted), "overwrite")
})

test_that("upload_grades refuses the wrong kind of column", {
  expect_error(try_upload(col = mutate(column, post_manually = FALSE)), "Manually")
  expect_error(try_upload(col = mutate(column, post_manually = NA)), "Manually")
  expect_error(try_upload(col = mutate(column, published = FALSE)), "Publish")
  expect_error(try_upload(col = mutate(column, points_possible = 20)), "grade-only")
  expect_error(try_upload(col = mutate(column, submission_types = list("online_quiz"))),
               "grade-only")
  expect_error(try_upload(col = mutate(column, omit_from_final_grade = FALSE)),
               "Do not count")
  expect_error(try_upload(col = mutate(column, id = 8)), "No assignment")
})

test_that("a column can be given by name", {
  expect_equal(try_upload(to = "Exam 1 curved")$plan, try_upload()$plan)
  expect_error(try_upload(to = "Exam 1"), "No assignment")
  expect_error(try_upload(to = "Exam 1 curved", col = bind_rows(column, mutate(column, id = 10))),
               "More than one")
})

test_that("upload_grades refuses bad IDs and grades", {
  expect_error(try_upload(1:3, 95), "same length")
  expect_error(try_upload(c(1, 1), c(90, 90)), "repeated")
  expect_error(try_upload("0000001", 90), "Use the user_id column")
  expect_error(try_upload(1:2, c(90, NA)), "number")
  expect_error(try_upload(4, 90), "Not in this column")
  expect_error(try_upload(3, 90, existing = mutate(in_canvas, excused = TRUE)), "Excused")
})

test_that("upload flags must be TRUE or FALSE, and odd grades get a warning", {
  expect_error(try_upload(dry_run = 0), "TRUE or FALSE")
  expect_error(try_upload(dry_run = FALSE, overwrite = 1), "TRUE or FALSE")
  expect_warning(try_upload(3, 800), "above 100")
  late <- mutate(in_canvas, entered_score = c(90, 70, NA))
  expect_warning(plan <- try_upload(1, 90, existing = late)$plan, "late policy")
  expect_equal(nrow(plan), 0)
})

test_that("an upload Canvas doesn't confirm is an error", {
  send <- function(reply) try_upload(dry_run = FALSE, overwrite = TRUE, reply = reply)
  expect_error(send(\(sent) mutate(sent, verified = FALSE)), "didn't confirm")
  expect_error(send(\(sent) mutate(sent, verified = c(TRUE, NA))), "didn't confirm")
  expect_error(send(\(sent) mutate(sent[1, ], verified = TRUE)), "didn't confirm")
  expect_error(send(\(sent) NULL), "didn't confirm")
})

# Messages in a pretend course: students 1 to 3, a TA (8), and a dropped student (5).
# `drop` is someone Canvas leaves out of a thread.
try_message <- function(user_id = 1:2, ..., subject = "Hi", body = "Hello", drop = NULL) {
  sent <- list()
  local_mocked_bindings(
    get_course_items = function(...) tibble(
      user_id = c(1:3, 8, 5), user.name = c("Ann", "Bo", "Cy", "Tia", "Di"),
      role = c(rep("StudentEnrollment", 3), "TaEnrollment", "StudentEnrollment"),
      enrollment_state = c(rep("active", 4), "inactive")),
    create_conversation = function(recipient_ids, subject, body, course_id,
                                   group_conversation) {
      sent[[length(sent) + 1]] <<- list(ids = recipient_ids, group = group_conversation)
      threads <- if (group_conversation) list(recipient_ids) else as.list(recipient_ids)
      lapply(threads, \(ids) list(participants = lapply(setdiff(ids, drop), \(i) list(id = i))))
    },
    .package = "rcanvas"
  )
  to <- quiet(send_message(1, user_id, subject, body, ...))
  list(to = to, sent = sent)
}

test_that("send_message previews, then writes to each student separately", {
  preview <- try_message()
  expect_equal(preview$to$name, c("Ann", "Bo"))
  expect_length(preview$sent, 0)
  expect_equal(try_message(dry_run = FALSE)$sent, list(list(ids = 1:2, group = FALSE)))
  # With a TA, two students are never in the same thread.
  shared <- try_message(copy = 8, dry_run = FALSE)$sent
  expect_equal(lapply(shared, `[[`, "ids"), list(c(1, 8), c(2, 8)))
  expect_true(all(vapply(shared, `[[`, TRUE, "group")))
})

test_that("send_message refuses the wrong people and reports anyone left out", {
  expect_error(try_message(99), "Not active students")
  expect_error(try_message(5), "Not active students")
  expect_error(try_message(8), "Not active students")
  expect_error(try_message(1, copy = 2), "only for teachers and TAs")
  expect_error(try_message(1, copy = "Tina"), "Not one teacher or TA")
  expect_equal(try_message(1, copy = "Tia", dry_run = FALSE)$sent[[1]]$ids, c(1, 8))
  expect_error(try_message(c(1, 1)), "repeated")
  expect_error(try_message(integer()), "no students")
  expect_error(try_message("0000001"), "Use the user_id column")
  expect_error(try_message(1:101), "over 100")
  expect_error(try_message(body = " "), "one message")
  expect_error(try_message(dry_run = 0), "TRUE or FALSE")
  expect_error(try_message(dry_run = FALSE, drop = 2), "confirm the message to: 2")
  expect_error(try_message(copy = 8, dry_run = FALSE, drop = 8), "message to: 1, 2")
})

test_that("post_announcement previews, then posts or schedules", {
  posted <- NULL
  local_mocked_bindings(create_announcement = function(course_id, title, message, published,
                                                       delayed_post_at) {
    posted <<- list(published = published, at = delayed_post_at)
  }, .package = "rcanvas")
  quiet(post_announcement(1, "Hi", "<p>Hello</p>"))
  expect_null(posted)
  quiet(post_announcement(1, "Hi", "<p>Hello</p>", dry_run = FALSE))
  expect_equal(posted, list(published = TRUE, at = NULL))
  quiet(post_announcement(1, "Hi", "Hello", post_at = "2099-07-01 09:00", dry_run = FALSE))
  expect_equal(posted$at, "2099-07-01T14:00:00Z")          # 9 a.m. in Houston
  expect_error(post_announcement(1, "Hi", "Hello", post_at = "2020-01-01 09:00"), "future")
  expect_error(post_announcement(1, "Hi", "Hello", post_at = "July 1"), "future")
  expect_error(post_announcement(1, "", "Hello"), "one title")
})

# Three quizzes worth 15% together, with the lowest dropped, and the syllabus quiz 5%.
with_quizzes <- course
with_quizzes$exam_share <- 0.8
with_quizzes$other_work <- tibble(work = c("Syllabus quiz", rep("Quizzes", 3)),
                                  assignment = titles[4:7], max = c(20, 10, 10, 10),
                                  closed = TRUE)
with_quizzes$work_shares <- tibble(work = c("Syllabus quiz", "Quizzes"), share = c(0.05, 0.15),
                                   drop = c(0, 1))
quiz_book <- bind_rows(gradebook, work(1:3, 1005, c(10, 6, NA), "2027-02-01"),
                       work(1:3, 1006, c(8, 6, NA), "2027-03-01"),
                       work(1:3, 1007, c(2, 9, 10), "2027-04-01"))

test_that("quizzes are averaged with the lowest dropped", {
  final <- quiet(grade_course(students, quiz_book, with_quizzes))
  expect_equal(final$other, c(5 + 15 * 0.9, 2.5 + 15 * 0.75, 0 + 15 * 0.5))
  # An excused quiz is left out: 10 and 2 remain, and the 2 is dropped.
  excused <- mutate(quiz_book, excused = user_id == 1 & assignment_id == 1006)
  expect_equal(quiet(grade_course(students, excused, with_quizzes))$other[1], 5 + 15)
  # An open quiz with a blank score leaves the grade unsettled.
  with_quizzes$other_work$closed[2] <- FALSE
  expect_equal(is.na(quiet(grade_course(students, quiz_book, with_quizzes))$final),
               c(FALSE, FALSE, TRUE))
  with_quizzes$work_shares$drop[2] <- 3
  expect_error(check_course(with_quizzes), "drop must")
  with_quizzes$work_shares$work[2] <- "Quiz"
  expect_error(check_course(with_quizzes), "same work names")
})

test_that("exam weights can follow the exams instead of each student's ranking", {
  course$exams$curve <- course$exams$plus <- 0               # student 1: 64, 80, 50
  course$weight_by <- "exam"
  expect_equal(quiet(grade_course(students, gradebook, course))$exams[1],
               64 * 0.40 + 80 * 0.35 + 50 * 0.25)
  course$weight_by <- "size"
  expect_error(check_course(course), "weight_by")
})

test_that("a course can have only exams, or no exams", {
  course$exam_share <- 1
  course$other_work <- course$work_shares <- NULL
  final <- quiet(grade_course(students, gradebook, course))
  expect_equal(final$final, round_up(final$exams, 2))
  expect_equal(nrow(quiet(at_risk(students, gradebook, course, exam_below = 101))), 3)

  quizzes <- with_quizzes
  quizzes$exams <- NULL
  expect_error(check_course(quizzes), "exam_share must be 0")
  quizzes$exam_share <- 0
  quizzes$work_shares$share <- c(0.4, 0.6)
  expect_equal(grade_course(students, quiz_book, quizzes)$final, c(40 + 54, 20 + 45, 30))
  expect_equal(at_risk(students, quiz_book, quizzes)$user_id, 3)
  expect_equal(tail(explain_grade("0000001", students, quiz_book, quizzes)$points, 1), 94)
})

test_that("at_risk gives reasons, and each cutoff can be changed or turned off", {
  risk <- quiet(at_risk(students, quiz_book, with_quizzes, exam_below = 0))
  expect_equal(risk$user_id, 3)
  expect_equal(risk$missed_work, 3)
  expect_match(risk$reason, "low quizzes and other work; missed quizzes and other work: 3")
  none <- quiet(at_risk(students, quiz_book, with_quizzes, NULL, NULL, NULL, NULL))
  expect_equal(nrow(none), 0)
  expect_match(quiet(at_risk(students, quiz_book, with_quizzes, NULL, 1, NULL, NULL))$reason,
               "^missed exams: 1$")
  # Work that's still open doesn't count against anyone.
  with_quizzes$other_work$closed <- FALSE
  expect_equal(nrow(quiet(at_risk(students, quiz_book, with_quizzes, 0, 1))), 1)
  expect_equal(quiet(at_risk(students, quiz_book, with_quizzes, 0, 1))$missed_work, 0)
  expect_error(at_risk(students, quiz_book, with_quizzes, exam_below = "D"), "one number")
  near <- at_risk(students, change(1, 1004, score = 12.79), course, NULL, NULL, 64, NULL)
  expect_true(1 %in% near$user_id)                            # 63.95 is below 64
})

test_that("not_scored says why there's no score", {
  book <- change(1, 1001, score = NA) |>                      # turned in, not graded
    mutate(excused = user_id == 2 & assignment_id == 1001) |>
    filter(user_id != 3 | assignment_id != 1001)
  expect_equal(not_scored(students, book, "Exam 1")$status,
               c("excused", "not assigned", "waiting to be graded"))
  expect_equal(not_scored(students, gradebook, "Exam 2")$status, "not turned in")
  expect_error(quiet(not_scored(students, gradebook, "Exam 9")), "nothing for")
})

test_that("explain_grade adds up to the final grade", {
  extra <- tibble(student_id = "0000002", points = 1.5)
  final <- quiet(grade_course(students, quiz_book, with_quizzes, extra))
  for (rule in c("rank", "exam")) {
    with_quizzes$weight_by <- rule
    final <- quiet(grade_course(students, quiz_book, with_quizzes, extra))
    for (i in 1:3) {
      parts <- explain_grade(students$student_id[i], students, quiz_book, with_quizzes, extra)
      expect_equal(tail(parts$points, 1), final$final[i])
      expect_equal(sum(head(parts$points, -1)), final$final[i], tolerance = 0.0005)
      expect_equal(sum(parts$counts, na.rm = TRUE), 1)
    }
  }
  expect_equal(filter(parts, note == "missed")$part[1], "Exam 2")
  expect_error(explain_grade("9", students, quiz_book, with_quizzes), "one PeopleSoft ID")
})

test_that("students on hold are left out of what you send", {
  course$on_hold <- "0000002"
  expect_equal(quiet(not_held(grade_course(students, gradebook, course)))$user_id, c(1, 3))
  expect_message(not_held(grade_course(students, gradebook, course)), "B, B")
  file <- tempfile()
  quiet(write_letters(grade_course(students, gradebook, course), file))
  expect_equal(substr(readLines(file), 1, 7), c("0000001", "0000003"))
  course$on_hold <- "0000020"                                # a typo mustn't release it
  expect_error(grade_exams(students, gradebook, course), "aren't in this class")
  expect_error(grade_course(students, gradebook, course), "aren't in this class")
  course$on_hold <- 2
  expect_error(check_course(course), "in quotes")
})

test_that("check_canvas finds settings that don't match", {
  local_mocked_bindings(
    get_course_items = function(...) list(name = "GOVT 1000"),
    get_assignment_list = function(...) tibble(
      id = c(1001, 1002, 1004), name = c("Exam 1", "Exam 2", "Syllabus quiz"),
      points_possible = c(50, 40, 20), published = c(TRUE, TRUE, FALSE)),
    .package = "rcanvas")
  expect_equal(quiet(check_canvas(course))$problem,
               c("", "max differs from Canvas", "no assignment with this name", "not published yet"))
})

test_that("every upload leaves a record, even one that fails", {
  records <- function() list.files(record, full.names = TRUE)
  unlink(record, recursive = TRUE)
  try_upload()
  expect_length(records(), 0)
  try_upload(dry_run = FALSE, overwrite = TRUE)
  saved <- readr::read_csv(records(), show_col_types = FALSE)
  expect_equal(saved$current, c(70, NA))
  expect_equal(saved$new, c(75, 90))
  expect_true(all(saved$confirmed))
  unlink(record, recursive = TRUE)
  expect_error(try_upload(dry_run = FALSE, overwrite = TRUE, reply = \(sent) stop("offline")),
               "offline")
  expect_true(all(is.na(readr::read_csv(records(), show_col_types = FALSE)$confirmed)))
})
