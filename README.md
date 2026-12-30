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
made-up class from setup to final grades.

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
   install.packages(c("dplyr", "tibble", "readr", "httr", "keyring", "remotes", "testthat"))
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
- **Missed exams** count as zero.
- **Final grade:** weighted exams, plus other work, plus any extra credit
  points, rounded to two decimals.

Compare a few students against your own arithmetic before you rely on it.

## Before you send anything to Canvas

- `upload_grades()` only shows a plan until you add `dry_run = FALSE`.
- It refuses quiz columns, unpublished columns, and columns that would show
  students their grades immediately.
- Students see the grades when you post them, in the Gradebook or with
  `rcanvas::post_grades()`.
- **`recipes.R` has no preview.** Lines marked WRITES act immediately.

## Student privacy

Rosters and grades are protected by FERPA. Git ignores `course.R`, the `data/`
folder, and common data files, so they stay on your computer. Don't override
that, and don't paste student records into GitHub issues.

## Tests

`testthat::test_dir("tests")` checks the arithmetic and the upload safeguards
with made-up students. It never contacts Canvas.

To rebuild the guide after changing `guide/guide.Rmd` (the PDF needs LaTeX):
`rmarkdown::render("guide/guide.Rmd", "all")`.
