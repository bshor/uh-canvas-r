# Short rcanvas examples. Replace the made-up IDs, then run one at a time.
# Examples marked WRITES change Canvas or send something, so they're commented out.

source("canvas.R")
connect_canvas()
course_id <- 12345

# ---- Find IDs ----
rcanvas::get_course_list() |> select(id, name)
rcanvas::get_assignment_list(course_id) |> select(id, name, points_possible)
rcanvas::get_course_quizzes(course_id)
students <- get_students(course_id)
filter(students, grepl("^Smith", student))

# ---- Messages ----
rcanvas::get_conversations(course_id = course_id)

# WRITES: one shared thread with a student and a TA. Canvas sometimes drops a
# recipient, so rcanvas re-checks for about a minute and repairs the thread.
# rcanvas::create_conversation(
#   c(111, 222), subject = "Makeup exam", body = "You're all set for Friday.",
#   course_id = course_id, group_conversation = TRUE
# )

# WRITES: the same message to several students, each in a private thread.
# rcanvas::create_conversation(
#   c(111, 333), subject = "Great work", body = "Congratulations on Exam 1.",
#   course_id = course_id
# )

# ---- Announcements ----
# WRITES: saved as an unpublished draft. Use published = TRUE to post it.
# rcanvas::create_announcement(course_id, "Exam 1 grades",
#                              "<p>Grades are posted.</p>", published = FALSE)

# ---- Accommodations ----
# WRITES: 30 extra minutes and one extra attempt on a Classic Quiz.
# rcanvas::set_quiz_extensions(course_id, quiz_id = 555, user_ids = 111,
#                              extra_time = 30, extra_attempts = 1)

# WRITES: a different due date for one student.
# rcanvas::create_assignment_override(course_id, assignment_id = 1004,
#                                     student_ids = 111, title = "Extension",
#                                     due_at = "2027-02-20T23:59:00-06:00")

# ---- Anything rcanvas doesn't cover ----
# Every endpoint is documented at https://canvas.instructure.com/doc/api/
rcanvas::do_query(c("courses", course_id, "assignment_groups"))
