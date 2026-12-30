# uh-canvas-r

A small R toolkit for running a University of Houston course through the Canvas
API, built on [rcanvas](https://github.com/daranzolin/rcanvas).

## Major features

**Practice**
- Try everything on a made-up class, with no Canvas token and nothing sent.

**Students and scores**
- Download your roster and gradebook from Canvas. Later refreshes fetch only
  what changed.
- Match Canvas, PeopleSoft, and CougarNet IDs, and add the AccessUH roster.

**Exams**
- Use a flat curve, a square-root curve, both, or your own formula, and compare the
  results side by side before you choose.
- Find makeups by date. Curve them all, or only the ones you excuse.

**Exam questions** (Classic Quizzes)
- See how hard each question was and whether it separates stronger students from weaker
  ones, with a list of those to check for a wrong answer key or confusing wording.
- Fit an item response theory (IRT) model if 200 or more students took the exam.
- Back up an exam, its question banks, and the answer key.

**Final grades**
- Variable exam weights: each student's best exam can count most and the
  worst least. Or give each exam a fixed weight, use a plain average, or drop the
  lowest.
- Quizzes, homework, and other work, averaged in groups, with the lowest dropped if
  you like. Extra credit too.
- Courses with only exams, or no exams.
- Explain any student's grade, line by line.
- Use the plus and minus letter scale provided, or your own.
- Hold back a final grade when work is still unresolved, instead of guessing.
  Blank scores become zeros only when you say an exam or assignment is closed.

**Students who may need help**
- List students with low averages or missed exams and quizzes, with the reasons.
- See who hasn't turned in an assignment.

**Sending grades**
- Use the names of your exams and quizzes in Canvas. There are no assignment IDs to
  look up, and one command checks your settings against Canvas.
- Preview every upload before anything changes in Canvas. Replacing existing
  grades takes a separate step, and each upload is confirmed.
- Hold back grades you aren't ready to release, and keep a record of every upload.
- Write a file of PeopleSoft IDs and letter grades.

**Beyond grades**
- Message chosen students in private threads, with a TA copied if you like, and post
  or schedule announcements. Both show a preview first.
- Examples for setting accommodations and other tasks (`recipes.R`).

Extensively tested, and [issues and pull requests](#testing-issues-and-pull-requests)
are welcome.

## Start here

**Read the guide:** [PDF](guide/guide.pdf), or
[web page](https://bshor.github.io/uh-canvas-r/guide/guide.html). It takes a
made-up class from setup to final grades. It also explains Canvas, PeopleSoft,
and CougarNet IDs, and what the AccessUH roster adds.

**Practice before you use a real class.** Install the packages (step 2 below), and run
`source("practice.R")`. It sets up a made-up class of 200 and a pretend Canvas on your
computer, so you can run all of `workflow.R`, uploads and messages included, without
a token. Nothing reaches Canvas. When you're done, restart R, delete the `data` folder,
and start again from a fresh copy of `course-example.R`.

| File | What it's for |
|---|---|
| `practice.R` | A made-up course to practice with. |
| `course-example.R` | Your settings: exams, dates, weights, letter scale. Copy it to `course.R`. |
| `workflow.R` | The steps, in order. Run it line by line. |
| `recipes.R` | Short examples of other things rcanvas can do. |
| `canvas.R` | The functions. You shouldn't need to edit it. |

## Setup

1. **Get the files.** Click **Use this template** on GitHub and make your copy
   **private**. Or download the ZIP. Then open `uh-canvas-r.Rproj` in RStudio.

2. **Install the packages** (R 4.2 or newer):

   ```r
   install.packages(c("dplyr", "tibble", "readr", "readxl", "httr", "keyring", "remotes", "testthat"))
   remotes::install_github("daranzolin/rcanvas")
   ```

   The IRT model also needs `install.packages("mirt")`.

3. **Get a Canvas token.** Email canvas@uh.edu and ask for a Canvas API token.
   Say what it's for and whether you need to upload grades. When it arrives,
   activate it in Canvas under **Account > Settings**; it won't work until you
   do. Tokens last 90 days, so ask for a new one before yours runs out.

4. **Save the token.** Run `file.edit("~/.Renviron")`, add this line, save, and
   restart R:

   ```
   CANVAS_API_KEY=your-token-here
   ```

   The token can do anything you can do in Canvas. Don't put it in a script,
   email it, or share it.

5. **Describe your course.** Copy `course-example.R` to `course.R` and edit it.
   The course ID is the number in the course's web address. Exams and quizzes go by
   their names in Canvas.

Then open `workflow.R` and start at the top.

## How grades are computed

- **Curve:** `raw + curve * sqrt(1 - raw) + plus`, with scores as proportions
  and a maximum of 1. Set both numbers to 0 for no curve, or only `curve` to 0 for a
  flat one. For another formula, set `curve_rule` in `course.R`.
- **Makeups:** an exam taken after `last_day` is a makeup. Makeups are curved like
  the regular exam. To curve only the ones you list under `excused`, set
  `curve_unexcused_makeups` to `FALSE`.
- **Missed work** counts as zero once you set `closed` to `TRUE` for it in
  `course.R`. Until then, the student has no final grade.
- **Unresolved work** gives no final grade, instead of a zero: an excused exam, or
  anything waiting to be graded or resubmitted. Settle it in Canvas and download
  again. An exam or quiz that nobody has a score for is unresolved too, even if it's
  closed, in case its name is wrong.
- **Quizzes and other work:** an excused quiz is left out, and then the lowest are
  dropped from what remains. If nothing remains, the grade is unresolved.
- **Above 100:** exams stop at 100. Quizzes don't, so bonus points count.
- **Rounding:** each exam grade is rounded to one decimal before it's weighted, and the
  final grade to two. Ties round up.
- **Final grade:** weighted exams, plus other work, plus any extra credit
  points, rounded to two decimals.

Compare a few students against your own arithmetic before you rely on it.

## Before you send anything to Canvas

- `upload_grades()` only shows a plan until you add `dry_run = FALSE`.
- It sends only to a published, 100-point, **No Submission** assignment that is
  set to post grades manually and not to count toward Canvas's own total.
- Replacing a grade, or changing one a student can already see, also needs
  `overwrite = TRUE`.
- It stops with an error if Canvas doesn't confirm every grade. Grades sent before
  the problem stay in Canvas, so check the Gradebook.
- Students see new grades when you post them, in the Gradebook or with
  `rcanvas::post_grades()`.
- `send_message()` and `post_announcement()` also show a preview until you add
  `dry_run = FALSE`. Messages can't be taken back, and Canvas has no draft
  announcements.
- **The rest of `recipes.R` has no preview.** Examples marked WRITES are commented out, and
  act as soon as you run them.

## Student privacy

Rosters and grades are protected by FERPA. Git ignores `course.R`, the `data/`
folder, and common data files, so they aren't sent to GitHub. That doesn't stop
Dropbox, OneDrive, or iCloud from copying them, so keep the project in storage UH
approves for student records. Don't put real names or IDs in the other files or in
GitHub issues.

## Testing, issues, and pull requests

This code has been tested extensively: more than 250 automated checks, tens of
thousands of made-up students, a comparison with the grades of a real course of 590,
and real grade uploads and announcements in a Canvas development course. Sending real
messages hasn't been tested yet. Every course is different, so check a few grades by
hand, and preview before you send.

**Issues and pull requests are welcome.** [Open an
issue](https://github.com/bshor/uh-canvas-r/issues) if something breaks, gives a wrong
grade, or isn't clear. Use made-up students in your example, never real names, IDs, or
grades. The practice course is a good way to show a problem.

To run the checks yourself, use `testthat::test_dir("tests")`. They use made-up students
and never contact Canvas.

The guide is a [Quarto](https://quarto.org) document. To rebuild it after changing
`guide/guide.qmd`, run `quarto render guide/guide.qmd` in a terminal (the PDF needs
LaTeX).
