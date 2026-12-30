# uh-canvas-r

A small R toolkit for running a University of Houston course through the Canvas
API, built on [rcanvas](https://github.com/daranzolin/rcanvas). It can:

- download your roster and gradebook
- curve exams, weight them from best to worst, and compute final grades
- send grades back to Canvas, with a preview first
- write a file of PeopleSoft IDs and letter grades
- message students, post announcements, and set accommodations (`recipes.R`)

**New here? Start with the guide:** [PDF](guide/guide.pdf), or
[HTML](guide/guide.html) (download it and open it in your browser). It takes a
made-up class from setup to final grades. It also explains Canvas, PeopleSoft,
and CougarNet IDs, and what the AccessUH roster adds.

| File | What it's for |
|---|---|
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
   The ID numbers come from Canvas web addresses, or from the first few lines of
   `recipes.R`.

Then open `workflow.R` and start at the top.

## How grades are computed

- **Curve:** `raw + curve * sqrt(1 - raw) + plus`, with scores as proportions
  and a maximum of 1. Set both numbers to 0 for no curve.
- **Makeups:** an exam taken after `last_day` is a makeup. It's curved only if
  you list the student under `excused`.
- **Missed work** counts as zero.
- **Unresolved work** gives no final grade, instead of a zero: anything Canvas
  shows as excused, waiting to be graded, resubmitted, or not yet given. Settle
  it in Canvas and download again.
- **Final grade:** weighted exams, plus other work, plus any extra credit
  points, rounded to two decimals.

Compare a few students against your own arithmetic before you rely on it.

## Before you send anything to Canvas

- `upload_grades()` only shows a plan until you add `dry_run = FALSE`.
- It sends only to a published, 100-point, **No Submission** assignment that is
  set to post grades manually.
- Replacing a grade, or changing one a student can already see, also needs
  `overwrite = TRUE`.
- It stops with an error if Canvas doesn't confirm every grade. Grades sent before
  the problem stay in Canvas, so check the Gradebook.
- Students see new grades when you post them, in the Gradebook or with
  `rcanvas::post_grades()`.
- **`recipes.R` has no preview.** Examples marked WRITES are commented out, and
  act as soon as you run them.

## Student privacy

Rosters and grades are protected by FERPA. Git ignores `course.R`, the `data/`
folder, and common data files, so they aren't sent to GitHub. That doesn't stop
Dropbox, OneDrive, or iCloud from copying them, so keep the project in storage UH
approves for student records. Don't put real names or IDs in the other files or in
GitHub issues.

## Tests

`testthat::test_dir("tests")` checks the arithmetic and the upload safeguards
with made-up students. It never contacts Canvas.

To rebuild the guide after changing `guide/guide.Rmd` (the PDF needs LaTeX):
`install.packages("rmarkdown")`, then `rmarkdown::render("guide/guide.Rmd", "all")`.
