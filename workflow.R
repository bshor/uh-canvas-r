# Run this line by line. Nothing changes in Canvas until you use dry_run = FALSE.

source("canvas.R")
source("course.R")
connect_canvas()

# ---- 1. Download ----

dir.create(course$folder, recursive = TRUE, showWarnings = FALSE)
students  <- get_students(course$id)
gradebook <- rcanvas::get_course_gradebook(course$id)   # minutes for a big class
saveRDS(gradebook, file.path(course$folder, "gradebook.rds"))

# Later, a much faster refresh that fetches only what changed:
# gradebook <- readRDS(file.path(course$folder, "gradebook.rds"))
# gradebook <- rcanvas::get_course_gradebook(course$id, previous = gradebook)

# ---- 2. Grade an exam ----

exams <- grade_exams(students, gradebook, course)

exam1 <- filter(exams, exam == "Exam 1", !is.na(raw))   # only those who took it
summary(exam1$grade)
letter_table(exam1$letter, course$scale)

# Try other curves, then put your choice in course.R and start step 2 again.
compare_curves(exams, "Exam 1", curve = c(0, 0.1, 0.2), plus = c(0, 0.05),
               scale = course$scale)

# ---- 3. Send curved exam grades ----

# First, in Canvas, create a published 100-point assignment with "No Submission"
# and set its Grade Posting Policy to Manually. Use its ID here.
column <- 1010
upload_grades(course$id, column, exam1$user_id, exam1$grade)
# upload_grades(course$id, column, exam1$user_id, exam1$grade, dry_run = FALSE)
# rcanvas::post_grades(course$id, column, exam1$user_id)   # let students see them

# ---- 4. Final grades ----

# Download everything again first (step 1), not just what changed.
# extra <- readr::read_csv("data/extra.csv", col_types = "cd")  # student_id, points
final <- grade_course(students, gradebook, exams, course)   # extra_credit = extra
letter_table(final$letter, course$scale)
filter(final, missed > 0)

upload_grades(course$id, 1011, final$user_id, final$final)
write_letters(final, file.path(course$folder, "letters.csv"))
