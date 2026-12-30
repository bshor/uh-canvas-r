# Run from the project folder: testthat::test_dir("tests")
# All students are made up, and nothing contacts Canvas.
library(testthat)
root <- if (file.exists("canvas.R")) "." else ".."
source(file.path(root, "canvas.R"), local = TRUE)
source(file.path(root, "course-example.R"), local = TRUE)

course$exams$curve <- 0.2
course$exams$plus <- 0.05
students <- tibble(user_id = 1:3, student = c("A, A", "B, B", "C, C"),
                   student_id = c("0000001", "0000002", "0000003"))
work <- function(user_id, assignment_id, score, day)
  tibble(user_id, assignment_id, score, submitted_at = paste0(day, "T18:00:00Z"))
gradebook <- bind_rows(
  work(1:3, 1001, c(32, 32, 50), c("2027-02-18", "2027-02-20", "2027-02-18")),
  work(1:2, 1002, 40, "2027-03-25"),          # student 3 misses Exam 2
  work(1:3, 1003, 25, "2027-04-29"),
  work(1:3, 1004, c(20, 10, NA), "2027-01-20")
)

test_that("the curve raises scores and stays within bounds", {
  raw <- seq(0, 1, 0.05)
  curved <- curve_score(raw, 0.3, 0.05)
  expect_true(all(curved >= raw & curved <= 1))
  expect_equal(curved[1], 0)
  expect_equal(curve_score(0.64, 0.2, 0.05), 0.81)
})

test_that("letters change exactly at the cutoffs", {
  expect_equal(letter_grade(c(100, 94, 93.99, 90, 61, 60.99, 0), course$scale),
               c("A", "A", "A-", "A-", "D-", "F", "F"))
})

test_that("only unexcused makeups lose the curve", {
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
  exams <- grade_exams(students, gradebook, course)
  missed <- filter(exams, user_id == 3, exam == "Exam 2")
  expect_true(is.na(missed$raw))
  expect_equal(missed$grade, 0)
  final <- grade_course(students, gradebook, exams, course)
  exam3 <- 100 * (0.5 + 0.2 * sqrt(0.5) + 0.05)
  expect_equal(final$exams[3], 100 * 0.40 + round(exam3, 1) * 0.35)
  expect_equal(final$missed, c(0, 0, 1))
})

test_that("other work and extra credit are added", {
  exams <- grade_exams(students, gradebook, course)
  final <- grade_course(students, gradebook, exams, course,
                        tibble(student_id = "0000002", points = 1.5))
  expect_equal(final$other, c(10, 5, 0))
  expect_equal(final$extra, c(0, 1.5, 0))
  expect_equal(final$final, round(final$exams * 0.9 + final$other + final$extra, 2))
})

test_that("settings that don't add up are refused", {
  exams <- grade_exams(students, gradebook, course)
  course$exam_share <- 0.8
  expect_error(grade_course(students, gradebook, exams, course), "add up to 1")
})

test_that("upload_grades previews, refuses unsafe columns and sends only changes", {
  column <- tibble(id = 9, name = "Exam1", is_quiz_assignment = FALSE,
                   published = TRUE, post_manually = TRUE)
  sent <- NULL
  local_mocked_bindings(
    get_assignment_list = function(...) column,
    get_course_submissions = function(...) tibble(user_id = 1:3, score = c(80, 70, NA)),
    update_grades = function(course_id, assignment_id, user_id, grade)
      sent <<- tibble(user_id, grade),
    .package = "rcanvas"
  )
  upload <- function(...) suppressMessages(upload_grades(1, 9, 1:3, c(80, 75, 90), ...))
  expect_equal(upload()$user_id, 2:3)
  expect_null(sent)
  upload(dry_run = FALSE)
  expect_equal(sent, tibble(user_id = 2:3, grade = c(75, 90)))
  column$post_manually <- FALSE
  expect_error(upload(), "Manually")
  column$is_quiz_assignment <- TRUE
  expect_error(upload(), "quiz")
})
