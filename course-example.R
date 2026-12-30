# Settings for one course. Copy this file to course.R and edit the copy.
# course.R is git-ignored because it can hold student IDs.

library(tibble)

course <- list(
  id = 12345,                       # canvas.uh.edu/courses/<this number>
  folder = "data/2027-spring",      # where downloaded grades are saved
  timezone = "America/Chicago",

  # assignment_id: canvas.uh.edu/courses/12345/assignments/<this number>
  # max:           points possible, the same as in Canvas
  # last_day:      last regular exam day; anything later is a makeup
  # closed:        TRUE once every makeup and extension is over. Blank scores then
  #                count as zero. Until then, those students have no final grade.
  # curve, plus:   raw + curve * sqrt(1 - raw) + plus, with scores from 0 to 1.
  #                No curve: 0 and 0. A flat 5 points for everyone: 0 and 0.05.
  exams = tribble(
    ~exam,    ~assignment_id, ~max, ~last_day,    ~closed, ~curve, ~plus,
    "Exam 1", 1001,           50,   "2027-02-18", FALSE,   0,      0,
    "Exam 2", 1002,           50,   "2027-03-25", FALSE,   0,      0,
    "Exam 3", 1003,           50,   "2027-04-29", FALSE,   0,      0
  ),

  # Optional: a different curve for every exam. Scores run from 0 to 1. This one
  # replaces each score with its square root, so a 64 becomes an 80.
  # curve_rule = function(raw, curve, plus) sqrt(raw),

  # Weights from each student's best exam to worst. Use equal weights for a
  # plain average. A missed exam counts as zero once it's closed.
  exam_weights = c(0.40, 0.35, 0.25),

  # Shares of the final grade: exam_share plus the shares below must equal 1.
  exam_share = 0.90,
  other_work = tribble(
    ~assignment_id, ~max, ~closed, ~share,
    1004,           20,   FALSE,   0.10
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

  # Lowest score for each letter. Anything below the last one is an F, so don't
  # list F. Keep this scale or use your own, such as
  # c("A" = 90, "B" = 80, "C" = 70, "D" = 60).
  scale = c("A" = 94, "A-" = 90, "B+" = 87, "B" = 84, "B-" = 80, "C+" = 77,
            "C" = 74, "C-" = 70, "D+" = 67, "D" = 64, "D-" = 61)
)
