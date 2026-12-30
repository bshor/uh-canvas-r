# Run this line by line. Nothing changes in Canvas until you use dry_run = FALSE.
# To practice on a made-up class first, run source("practice.R") and then this file.

source("canvas.R")
source("course.R")
connect_canvas()

check_canvas(course)   # the problem column should be blank for what's published

# ---- 1. Download ----

dir.create(course$folder, recursive = TRUE, showWarnings = FALSE)
students  <- get_students(course$id)
gradebook <- rcanvas::get_course_gradebook(course$id)   # minutes for a big class
saveRDS(gradebook, file.path(course$folder, "gradebook.rds"))

# Later, a much faster refresh that fetches only what changed:
# gradebook <- readRDS(file.path(course$folder, "gradebook.rds"))
# gradebook <- rcanvas::get_course_gradebook(course$id, previous = gradebook)
# saveRDS(gradebook, file.path(course$folder, "gradebook.rds"))

# ---- 2. Grade an exam ----

source("course.R")   # picks up any changes you made
exams <- grade_exams(students, gradebook, course)

exam1 <- filter(exams, exam == "Exam 1", !is.na(grade), !missed)   # only those who took it
summary(exam1$grade)
letter_table(exam1$letter, course$scale)

# Try other curves, then put your choice in course.R and start step 2 again.
compare_curves(exams, "Exam 1", curve = c(0, 0.1, 0.2), plus = c(0, 0.05),
               scale = course$scale, rule = course$curve_rule)

# How did each question do? This works for Classic Quizzes, and can take a few minutes
# for a big class. Read the ones with something under `check` before you set the curve.
exam1_answers <- get_answers(course$id, "Exam 1", students)
saveRDS(exam1_answers, file.path(course$folder, "exam1-answers.rds"))
questions <- analyze_questions(exam1_answers)
filter(questions, check != "")

# For 200 students or more. It needs install.packages("mirt").
# fit_irt(exam1_answers)

# Keep a copy of the exam, with its question banks and answer key.
back_up_exam(course$id, "Exam 1", course$folder)

# ---- 3. Send curved exam grades ----

# First, in Canvas, create a published 100-point assignment with "No Submission"
# that doesn't count toward the final grade, and set its Grade Posting Policy to
# Manually. Use its name here.
column <- "Exam 1 curved"
ready <- not_held(exam1)   # leaves out students listed under on_hold in course.R
upload_grades(course$id, column, ready$user_id, ready$grade)
# upload_grades(course$id, column, ready$user_id, ready$grade, dry_run = FALSE)
# Replacing grades already in Canvas also needs overwrite = TRUE.
# Check the whole column in the Gradebook. Then let these students see their grades:
# show_grades(course$id, column, ready$user_id)

# ---- 4. Final grades ----

# Run step 1 again first, so late scores and new students are included. Set closed to
# TRUE in course.R for everything that's over, so blank scores count as zero.
source("course.R")
extra <- NULL   # or: readr::read_csv("data/extra.csv", col_types = "cd")  # student_id, points
final <- grade_course(students, gradebook, course, extra_credit = extra)
letter_table(final$letter, course$scale)
filter(final, missed > 0)
filter(final, is.na(final))   # settle these in Canvas, or put them on_hold, before you send
# In the practice course, settle a score like this, and then download again:
# practice_score("0000012", "Syllabus quiz", 18)

explain_grade(final$student_id[1], students, gradebook, course, extra)   # check a few this way

ready <- not_held(final)
upload_grades(course$id, "Final grade", ready$user_id, ready$final)   # send as in step 3
write_letters(final, file.path(course$folder, "letters.csv"))

# ---- Students who may need help (any time) ----

at_risk(students, gradebook, course)
not_scored(students, gradebook, "Quiz 1")

# ---- Write to students (any time) ----

# For example, everyone with no Exam 2 grade yet. Both of these are previews.
no_exam2 <- filter(exams, exam == "Exam 2", is.na(grade))
send_message(course$id, no_exam2$user_id, "Exam 2 makeup",
             "I don't have an Exam 2 score for you yet. Do you need a makeup?")
post_announcement(course$id, "Exam 2 grades", "<p>Exam 2 grades are posted.</p>")
