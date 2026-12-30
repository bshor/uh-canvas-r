# Tests for analyzing and backing up exam questions. Everything is made up, and nothing
# contacts Canvas.
library(testthat)
root <- if (file.exists("canvas.R")) "." else ".."
source(file.path(root, "canvas.R"), local = TRUE)

class_of <- function(n) tibble(user_id = 1:n)
option <- function(text, correct = FALSE, responses = 0) list(text = text, correct = correct,
                                                              responses = responses)
detail <- function(id, text, ...) list(id = as.character(id), question_text = text,
  question_type = "multiple_choice_question", answers = list(...))
mark <- function(id, correct) list(question_id = id, correct = correct)
attempt <- function(number, ...) list(attempt = number, submission_data = list(...))
submission <- function(user, ...) list(user_id = user, submission_history = list(...))

# Runs `code` with Canvas replaced by a list of replies, one for each address. A reply
# that is an error is thrown.
with_canvas <- function(replies, code, quizzes = tibble(
  id = 5, title = "Exam 1 ", assignment_id = 9, allowed_attempts = 1)) {
  asked <- character()
  local_mocked_bindings(.package = "rcanvas",
    get_course_quizzes = function(...) quizzes,
    do_query = function(endpoint, args = NULL, method = "GET", ...) {
      stopifnot(method == "GET")
      address <- paste(endpoint, collapse = "/")
      asked <<- c(asked, address)
      reply <- replies[[address]]
      if (is.null(reply)) stop("Not Found (HTTP 404).")
      if (inherits(reply, "response")) return(reply)
      respond(reply)
    })
  force(code)
}
respond <- function(body, link = NULL) structure(
  list(content = charToRaw(enc2utf8(as.character(
    jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")))),
       headers = httr::insensitive(list(link = link))), class = "response")

taken <- "courses/1/assignments/9/submissions"
stats <- "courses/1/quizzes/5/statistics"
statistics <- function(...) list(quiz_statistics = list(list(question_statistics = list(...))))

test_that("answers come from the first attempt, with later regrades of it", {
  got <- with_canvas(setNames(list(
    list(submission(1, attempt(1, mark(11, FALSE), mark(12, TRUE)),
                    attempt(1, mark(11, TRUE), mark(12, TRUE)),
                    attempt(2, mark(11, FALSE), mark(12, FALSE))),
         submission(2, attempt(1, mark(11, FALSE), mark(12, TRUE))),
         submission(3, list(attempt = NULL)),                       # never took it
         submission(99, attempt(1, mark(11, TRUE)))),               # not on the roster
    statistics(detail(11, "<p>One&nbsp;&amp; two</p>", option("a", TRUE, 1), option("b", FALSE, 1)),
               detail(12, "Three", option("c", TRUE, 2), option("d")))), c(taken, stats)),
    get_answers(1, "Exam 1", class_of(3)))
  expect_equal(got$answers$user_id, c(1, 1, 2, 2))
  expect_equal(got$answers$correct, c(TRUE, TRUE, FALSE, TRUE))
  expect_equal(got$questions$question, c("One & two", "Three"))
  expect_equal(got$questions$answer, c("a", "c"))
  expect_equal(got$questions$top_wrong, c("b", ""))
})

test_that("essays and partial credit are left out for everyone", {
  replies <- setNames(list(
    list(submission(1, attempt(1, mark(11, TRUE), mark(12, "partial"), mark(13, "undefined"))),
         submission(2, attempt(1, mark(11, FALSE), mark(12, TRUE), mark(13, "undefined")))),
    statistics(detail(11, "One", option("a", TRUE)))), c(taken, stats))
  expect_message(got <- with_canvas(replies, get_answers(1, "Exam 1", class_of(2))),
                 "Left out 2 questions")
  expect_equal(unique(got$answers$question_id), "11")
})

test_that("identical copies of a question count as one, and near copies don't", {
  replies <- setNames(list(
    list(submission(1, attempt(1, mark(11, TRUE), mark(13, TRUE))),
         submission(2, attempt(1, mark(12, FALSE), mark(13, TRUE)))),
    statistics(detail(11, "Same", option("a", TRUE), option("b")),
               detail(12, "Same", option("b"), option("a", TRUE)),
               detail(13, "Same", option("a"), option("b", TRUE)))), c(taken, stats))
  got <- with_canvas(replies, get_answers(1, "Exam 1", class_of(2)))
  expect_equal(got$answers$question_id, c("11", "13", "11", "13"))
  expect_equal(nrow(got$questions), 2)
})

test_that("long results are read to the last page, even with a partial address", {
  for (start in c("https://canvas.uh.edu/api/v1/", "/api/v1/")) {
    link <- paste0("<", start, "things?page=1>; rel=\"current\",<", start,
                   "things?page=2>; rel=\"next\"")
    second <- if (start == "/api/v1/") "things?page=2" else paste0(start, "things?page=2")
    replies <- setNames(list(respond(list(1, 2), link), list(3)), c("things", second))
    expect_equal(with_canvas(replies, read_canvas("things")), list(1, 2, 3))
  }
})

test_that("a wrong name, or a New Quiz, is explained", {
  expect_error(with_canvas(list(), find_quiz(1, "Exam 9")), "New Quizzes")
  expect_error(with_canvas(list(), find_quiz(1, "Exam 1"), quizzes = data.frame()), "New Quizzes")
  two <- tibble(id = 5:6, title = "Exam 1", assignment_id = 9)
  expect_error(with_canvas(list(), find_quiz(1, "Exam 1"), quizzes = two), "More than one")
  empty <- setNames(list(list(submission(1, list(attempt = NULL)))), taken)
  expect_error(with_canvas(empty, get_answers(1, "Exam 1", class_of(1))), "no answers")
})

# Made-up answers from the model itself, so the right results are known. With `shown`,
# each student sees only that many questions, as when an exam draws from banks.
simulate <- function(n, slope, ease, shown = length(slope)) {
  set.seed(1)
  ability <- rnorm(n)
  rows <- lapply(1:n, function(i) {
    q <- sort(sample(length(slope), shown))
    tibble(user_id = i, question_id = as.character(q),
           correct = runif(shown) < plogis(slope[q] * ability[i] + ease[q]))
  })
  id <- as.character(seq_along(slope))
  list(answers = bind_rows(rows),
       questions = tibble(question_id = id, question = paste("Q", id), answer = "a", top_wrong = "b"))
}
slope <- c(-1, 0, rep(c(0.7, 1, 1.3, 1.6), 7))
ease <- c(0.5, -1.8, rep(c(-1, 0, 1, 1.5, 0.5, -0.5, 2), 4))
big <- simulate(500, slope, ease)

test_that("question statistics match arithmetic by hand", {
  small <- list(
    answers = tibble(user_id = rep(1:4, each = 3), question_id = rep(c("1", "2", "3"), 4),
                     correct = as.logical(c(1, 1, 1, 1, 1, 0, 1, 0, 0, 0, 0, 1))),
    questions = tibble(question_id = c("1", "2", "3"), question = "", answer = "", top_wrong = ""))
  got <- arrange(analyze_questions(small, min_students = 1), question_id)
  expect_equal(got$students, c(4, 4, 4))
  expect_equal(got$percent_correct, c(75, 50, 50))
  expect_equal(got$discrimination,
               round(c(cor(c(1, 1, 1, 0), c(1, .5, 0, .5)), cor(c(1, 1, 0, 0), c(1, .5, .5, .5)),
                       cor(c(1, 0, 0, 1), c(1, 1, .5, 0))), 2))
  expect_true(all(analyze_questions(small)$check == "too few students"))
})

test_that("bad questions come first, and everyone right or wrong isn't an error", {
  got <- analyze_questions(big)
  expect_equal(got$question_id[1], "1")
  expect_match(got$check[1], "answer key")
  expect_true("2" %in% got$question_id[got$check != ""])
  expect_lte(sum(got$check != ""), 3)
  same <- mutate(big$answers, correct = correct | question_id == "5")
  same <- analyze_questions(list(answers = same, questions = big$questions))
  expect_true(is.na(same$discrimination[same$question_id == "5"]))
  expect_equal(same$check[same$question_id == "5"], "")
})

test_that("the IRT model recovers known questions, with everyone seeing the same ones or not", {
  skip_if_not_installed("mirt")
  for (exam in list(big, simulate(900, slope, ease, shown = 20))) {
    got <- fit_irt(exam)
    at <- as.integer(got$question_id)
    expect_equal(got$question_id[1], "1")
    expect_lt(got$high[1], 0)
    expect_gt(cor(got$slope, slope[at]), 0.85)
    expect_gt(mean(got$low <= slope[at] & slope[at] <= got$high), 0.8)
    expect_true(is.na(got$difficulty[at == 1]))
    fine <- slope[at] >= 0.7
    expect_gt(cor(got$difficulty[fine], (-ease / slope)[at][fine]), 0.95)
  }
})

test_that("the IRT model refuses small classes and thin questions", {
  skip_if_not_installed("mirt")
  expect_error(fit_irt(simulate(199, slope, ease)), "needs about 200")
  expect_error(suppressMessages(fit_irt(simulate(200, slope, ease, shown = 2))), "have enough answers")
  thin <- big
  thin$answers <- filter(big$answers, question_id != "3" | user_id < 30) |>
    mutate(correct = correct | question_id == "4")
  expect_message(got <- fit_irt(thin), "1 questions with fewer than 30 answers, and 1 ")
  expect_false(any(c("3", "4") %in% got$question_id))
})

quiz <- "courses/1/quizzes/5"
bank_question <- function(id) list(id = id, question_type = "multiple_choice_question",
  question_text = "<b>Caf\u00e9</b>?", answers = list(
    list(text = "Yes", weight = 100), list(text = "", html = "<i>No</i>", weight = 0)))
group <- function(bank) list(id = 3, name = "Unit 1", pick_count = 2, assessment_question_bank_id = bank)
backup <- function(count, groups, own, bank = list(bank_question(21), bank_question(22))) {
  replies <- setNames(list(list(id = 5, question_count = count), list(quiz_groups = groups), own,
                           list(id = 7, title = "Bank A"), bank),
                      c(quiz, paste0(quiz, c("/groups", "/questions")), "question_banks/7",
                        "question_banks/7/questions"))
  folder <- tempfile()
  suppressMessages(with_canvas(replies, back_up_exam(1, "Exam 1", folder)))
}

test_that("a backup keeps every question and the answer key", {
  expect_no_warning(folder <- backup(3, list(group(7)), list(bank_question(31))))
  got <- readr::read_csv(file.path(folder, "questions.csv"), show_col_types = FALSE)
  expect_equal(got$question_id, c(31, 21, 22))
  expect_equal(got$bank, c("(not in a bank)", "Bank A", "Bank A"))
  expect_equal(unique(got$question), "Caf\u00e9 ?")
  expect_equal(unique(got$answers), "Yes | No")
  expect_equal(unique(got$correct), "Yes")
  saved <- jsonlite::read_json(file.path(folder, "banks.json"))
  expect_equal(saved[[1]]$questions[[1]]$question_text, "<b>Caf\u00e9</b>?")
})

test_that("a backup says so when something is missing, and only then", {
  expect_no_warning(backup(2, list(group(7)), own = NULL))    # refused, but nothing is lost
  expect_warning(backup(3, list(group(7)), own = NULL), "incomplete.*aren't in a bank")
  expect_warning(backup(2, list(group(7)), list(), bank = NULL), "incomplete.*Bank A.*404")
  expect_warning(backup(2, list(group(NULL)), list()), "incomplete.*question group Unit 1")
})
