# A made-up course to practice with. Run source("practice.R"), then work through
# workflow.R. Everything works, even with dry_run = FALSE, but it all stays on this
# computer: Canvas is replaced by a pretend one until you restart R.
#
# Use it before you edit course.R, because it matches the settings in course-example.R.

if (!file.exists("course.R")) {
  file.copy("course-example.R", "course.R")
} else if (!identical(readLines("course.R"), readLines("course-example.R"))) {
  message("Your course.R differs from course-example.R, so some steps may not match the ",
          "practice course.")
}
source("canvas.R")

pretend <- new.env()

# ---- A class of 200 ----

local({
  set.seed(2305)
  n <- 200
  id <- 100000 + 1:n
  pretend$people <- tibble(
    user_id = c(id, 900001, 900002),
    name = c(sprintf("Student %03d", 1:n), "Pat Lee", "You"),
    role = c(rep("StudentEnrollment", n), "TaEnrollment", "TeacherEnrollment"))
  pretend$students <- tibble(
    id, sortable_name = sprintf("Student, %03d", 1:n), sis_user_id = sprintf("%07d", 1:n),
    integration_id = sprintf("cougar%03d", 1:n))
  pretend$assignments <- tibble(
    id = c(1001:1007, 1010, 1011),
    name = c("Exam 1", "Exam 2", "Exam 3", "Syllabus quiz", "Quiz 1", "Quiz 2", "Quiz 3",
             "Exam 1 curved", "Final grade"),
    points_possible = c(50, 50, 50, 20, 10, 10, 10, 100, 100),
    submission_types = as.list(c(rep("online_quiz", 7), "none", "none")),
    grading_type = "points", published = TRUE, post_manually = id >= 1010,
    omit_from_final_grade = id >= 1010)

  ability <- rnorm(n, 0.68, 0.12)
  scores <- function(assignment, max, day, extra = 0, spread = 0.08) tibble(
    user_id = id, assignment_id = assignment, submitted_at = paste0(day, "T18:00:00Z"),
    score = round(max * pmin(pmax(ability + rnorm(n, extra, spread), 0.2), 1)))
  who <- function(i) 100000 + i
  pretend$submissions <- bind_rows(
    scores(1001, 50, "2027-02-18"), scores(1002, 50, "2027-03-25"),
    scores(1003, 50, "2027-04-29"), scores(1004, 20, "2027-01-25", 0.2),
    scores(1005, 10, "2027-02-09", 0.08, 0.12), scores(1006, 10, "2027-03-09", 0.08, 0.12),
    scores(1007, 10, "2027-04-13", 0.08, 0.12),
    tibble(user_id = rep(id, 2), assignment_id = rep(c(1010, 1011), each = n))) |>
    mutate(
      # Student 6 took the Exam 1 makeup. Student 9 missed Exam 2 and two quizzes.
      # Student 12 is excused from the syllabus quiz.
      submitted_at = if_else(user_id == who(6) & assignment_id == 1001,
                             "2027-02-22T18:00:00Z", submitted_at),
      excused = user_id == who(12) & assignment_id == 1004,
      none = assignment_id >= 1010 | excused |
        user_id == who(9) & assignment_id %in% c(1002, 1005, 1006),
      score = if_else(none, NA, score), submitted_at = if_else(none, NA, submitted_at),
      workflow_state = if_else(none, "unsubmitted", "graded"),
      entered_score = score, missing = FALSE, posted_at = NA_character_,
      grade_matches_current_submission = TRUE) |>
    select(-none)
})

# ---- A pretend Canvas ----

pretend$canvas <- list(
  get_course_items = function(course_id, item, include = NULL) {
    if (missing(item)) return(list(name = "Practice course"))
    switch(item,
      students = pretend$students,
      enrollments = rename(pretend$people, user.name = name) |>
        mutate(enrollment_state = "active"),
      stop("The practice course doesn't have ", item, "."))
  },
  get_course_list = function(...) tibble(id = 12345, name = "Practice course"),
  get_assignment_list = function(course_id, ...) pretend$assignments,
  get_course_submissions = function(course_id, assignment_ids = NULL, ...)
    filter(pretend$submissions, assignment_id %in% assignment_ids),
  get_course_gradebook = function(course_id, ...) {
    names <- select(pretend$assignments, assignment_id = id, assignment_name = name)
    gradebook <- left_join(pretend$submissions, names, by = "assignment_id")
    attr(gradebook, "canvas_assignments") <- pretend$assignments
    # So that rcanvas refuses to mix a saved practice gradebook into a real course.
    attr(gradebook, "canvas_course_id") <- "practice"
    gradebook
  },
  update_grades = function(course_id, assignment_id, user_id, grade, ...) {
    at <- match(paste(user_id, assignment_id),
                paste(pretend$submissions$user_id, pretend$submissions$assignment_id))
    pretend$submissions$score[at] <- grade
    pretend$submissions$entered_score[at] <- grade
    pretend$submissions$workflow_state[at] <- "graded"
    message("Practice: saved ", length(at), " grades in the pretend Canvas.")
    tibble(user_id = as.character(user_id), verified = TRUE)
  },
  post_grades = function(course_id, assignment_id, user_ids, ...) {
    at <- pretend$submissions$assignment_id == assignment_id &
      pretend$submissions$user_id %in% user_ids
    pretend$submissions$posted_at[at] <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    message("Practice: ", sum(at), " students can now see their grade.")
  },
  create_conversation = function(recipient_ids, ..., group_conversation = FALSE) {
    threads <- if (group_conversation) list(recipient_ids) else as.list(recipient_ids)
    message("Practice: no message was really sent.")
    lapply(threads, function(ids) list(participants = lapply(ids, function(i) list(id = i))))
  },
  create_announcement = function(...) message("Practice: nothing was really posted.")
)

# Stands in for entering a score in Canvas, such as
# practice_score("0000012", "Syllabus quiz", 18). Then download the gradebook again.
practice_score <- function(student_id, assignment, score) {
  need(length(student_id) == 1 && student_id %in% students$student_id,
       "Give one PeopleSoft ID from the practice class, such as \"0000012\".")
  at <- pretend$submissions$user_id == students$user_id[students$student_id == student_id] &
    pretend$submissions$assignment_id == find_column(course$id, assignment)$id
  pretend$submissions[at, c("score", "entered_score")] <- score
  pretend$submissions$excused[at] <- FALSE
  pretend$submissions$workflow_state[at] <- "graded"
  invisible()
}

for (name in names(pretend$canvas))
  utils::assignInNamespace(name, pretend$canvas[[name]], ns = "rcanvas")

# With this in place of your token, anything else that tries to reach Canvas is refused.
Sys.setenv(CANVAS_API_KEY = "practice")

source("course.R")
students <- get_students(course$id)
gradebook <- rcanvas::get_course_gradebook(course$id)
message("Practice course ready, with 200 made-up students. Now try workflow.R.\n",
        "Before you work on a real course, restart R, delete the data folder, and start ",
        "again from a fresh copy of course-example.R.")
