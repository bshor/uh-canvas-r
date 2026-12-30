# Settings for one course. Copy this file to course.R and edit the copy.
# course.R is git-ignored because it can hold student IDs.

library(tibble)

course <- list(
  id = 12345,                       # canvas.uh.edu/courses/<this number>
  folder = "data/2027-spring",      # where downloaded grades are saved
  timezone = "America/Chicago",

  # exam:          the assignment's name, exactly as it appears in Canvas
  # max:           points possible, the same as in Canvas
  # last_day:      last regular exam day; anything later is a makeup
  # closed:        TRUE once every makeup and extension is over. Blank scores then
  #                count as zero. Until then, those students have no final grade.
  # curve, plus:   raw + curve * sqrt(1 - raw) + plus, with scores from 0 to 1.
  #                No curve: 0 and 0. A flat 5 points for everyone: 0 and 0.05.
  exams = tribble(
    ~exam,    ~max, ~last_day,    ~closed, ~curve, ~plus,
    "Exam 1", 50,   "2027-02-18", FALSE,   0,      0,
    "Exam 2", 50,   "2027-03-25", FALSE,   0,      0,
    "Exam 3", 50,   "2027-04-29", FALSE,   0,      0
  ),

  # Optional: a different curve for every exam. Scores run from 0 to 1. This one
  # replaces each score with its square root, so a 64 becomes an 80.
  # curve_rule = function(raw, curve, plus) sqrt(raw),

  # weight_by = "rank": weights go from each student's best exam to worst.
  # weight_by = "exam": weights go in the order the exams are listed above.
  # Use equal weights for a plain average. A missed exam counts as zero once closed.
  # No exams? Use exams = NULL and exam_share = 0, and delete these two lines.
  exam_weights = c(0.40, 0.35, 0.25),
  weight_by = "rank",

  # Quizzes, homework, and anything else that counts, by name in Canvas. Rows with
  # the same `work` are averaged together, and each one counts the same.
  other_work = tribble(
    ~work,           ~assignment,     ~max, ~closed,
    "Syllabus quiz", "Syllabus quiz", 20,   FALSE,
    "Quizzes",       "Quiz 1",        10,   FALSE,
    "Quizzes",       "Quiz 2",        10,   FALSE,
    "Quizzes",       "Quiz 3",        10,   FALSE
  ),

  # Shares of the final grade: exam_share plus the shares below must equal 1.
  # drop: how many of each student's lowest scores to leave out.
  exam_share = 0.80,
  work_shares = tribble(
    ~work,           ~share, ~drop,
    "Syllabus quiz", 0.05,   0,
    "Quizzes",       0.15,   1
  ),

  # TRUE curves every makeup like the regular exam. FALSE curves only the makeups
  # listed under excused, and the rest keep their raw score.
  curve_unexcused_makeups = TRUE,

  # Excused makeups, by PeopleSoft ID (in quotes). They change grades only if the
  # setting above is FALSE.
  excused = tibble(
    student_id = character(),         # c("0000001", "0000002")
    exam       = character()          # c("Exam 1",  "Exam 3")
  ),

  # Students whose grades you aren't ready to release, by PeopleSoft ID (in quotes).
  on_hold = character(),              # c("0000001", "0000002")

  # Lowest score for each letter. Anything below the last one is an F, so don't
  # list F. Keep this scale or use your own, such as
  # c("A" = 90, "B" = 80, "C" = 70, "D" = 60).
  scale = c("A" = 94, "A-" = 90, "B+" = 87, "B" = 84, "B-" = 80, "C+" = 77,
            "C" = 74, "C-" = 70, "D+" = 67, "D" = 64, "D-" = 61)
)
