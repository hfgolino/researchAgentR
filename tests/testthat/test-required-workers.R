# Script the provider, leaving the actual lead, tool dispatch and workers intact.
.worker_call <- function(name, args = list(task = "Read the Abstract.")) {
  list(id = paste0("call_", name), name = name, arguments = args,
       arguments_raw = .to_json(args))
}

.worker_reply <- function(text = "", calls = list()) {
  list(model = "ollama:test", usage = .usage(input = 10, output = 2),
       latency = 0, cost = 0, content = text, tool_calls = calls, executed_tools = list())
}

.test_reviewers <- function(strict = TRUE, structured = TRUE) {
  issue <- arg_object("Issue", fields = list(quote = arg_string("Evidence")))
  schema <- list(issues = arg_array("Issues", issue))
  reader <- agent("reader", "Review the abstract", model = "ollama:test", output_schema = schema)
  checker <- agent("checker", "Check arithmetic", model = "ollama:test", output_schema = schema)
  team("lead", "Ask the workers", list(reader, checker), model = "ollama:test",
       output_schema = if (structured) schema, require_all_workers = strict)
}

test_that("early final calls name missing workers and successful empty reports count", {
  lead <- .test_reviewers()
  done <- .worker_call("final_answer", list(issues = list()))
  answers <- list(.worker_reply("Please paste the paper."),
                  .worker_reply(calls = list(done)),
                  .worker_reply(calls = list(.worker_call("reader"))),
                  .worker_reply('{"issues":[]}'),
                  .worker_reply(calls = list(done)),
                  .worker_reply(calls = list(.worker_call("checker"))),
                  .worker_reply('{"issues":[]}'),
                  .worker_reply(calls = list(done)))
  n <- 0L
  prompts <- character()
  testthat::local_mocked_bindings(chat = function(messages, ...) {
    n <<- n + 1L
    prompts <<- c(prompts, messages[[length(messages)]]$content)
    answers[[n]]
  })
  ep <- run(lead, "Review", verbose = FALSE)
  expect_equal(n, 8)
  expect_match(prompts[2], "reader, checker")
  expect_match(prompts[3], "reader, checker")
  expect_match(prompts[6], "checker")
  expect_false(grepl("reader", prompts[6]))
  expect_identical(ep$missing_workers, character())
  expect_equal(ep$answer$issues, list())
  expect_equal(ep$stop_reason, "final_answer")
  steps <- episode_steps(ep)
  expect_equal(steps$name[steps$is_error], c("final_answer", "final_answer"))
  expect_match(paste(readLines(view_episode(ep, open = FALSE), warn = FALSE), collapse = ""), "Required workers")
})

test_that("answers in text or JSON and final_call cannot bypass missing workers", {
  testthat::local_mocked_bindings(chat = function(...) .worker_reply('{"issues":[]}'))
  for (structured in c(TRUE, FALSE)) {
    ep <- run(.test_reviewers(structured = structured), "Review",
              budget(max_steps = 2, final_call = TRUE), verbose = FALSE)
    expect_identical(ep$stop_reason, "max_steps")
    expect_equal(ep$missing_workers, c("reader", "checker"))
    expect_null(ep$answer)
    expect_equal(length(ep$steps), 2)
    expect_match(paste(readLines(view_episode(ep, open = FALSE), warn = FALSE), collapse = ""), "Missing workers")
    ordinary <- run(.test_reviewers(strict = FALSE, structured = structured), "Review", verbose = FALSE)
    expect_equal(ordinary$stop_reason, "final_answer")
  }
})

test_that("a failed worker does not count and cannot be replaced by repeated calls to another", {
  n <- 0L
  testthat::local_mocked_bindings(chat = function(messages, ...) {
    if (startsWith(messages[[1]]$content, "Check arithmetic")) stop("Service unavailable")
    if (startsWith(messages[[1]]$content, "Review the abstract")) return(.worker_reply('{"issues":[]}'))
    n <<- n + 1L
    if (n == 1L) return(.worker_reply(calls = list(.worker_call("reader"), .worker_call("checker"))))
    if (n == 2L) return(.worker_reply(calls = list(.worker_call("reader"))))
    .worker_reply(calls = list(.worker_call("final_answer", list(issues = list()))))
  })
  ep <- run(.test_reviewers(), "Review", budget(max_steps = 3), verbose = FALSE)
  expect_identical(ep$stop_reason, "max_steps")
  expect_identical(ep$missing_workers, "checker")
  expect_null(ep$answer)
  steps <- episode_steps(ep)
  expect_equal(steps$name[steps$is_error], c("checker", "final_answer"))
})

test_that("all worker answers must reach the lead before a plain text answer is accepted", {
  n <- 0L
  testthat::local_mocked_bindings(chat = function(...) {
    n <<- n + 1L
    if (n == 1L) return(.worker_reply(calls = list(.worker_call("reader"), .worker_call("checker"))))
    if (n <= 3L) return(.worker_reply('{"issues":[]}'))
    .worker_reply("Done")
  })
  lead <- .test_reviewers(structured = FALSE)
  ep <- run(lead, "Review", verbose = FALSE)
  expect_identical(ep$answer, "Done")
  expect_identical(ep$missing_workers, character())
  again <- run(lead, "Another review", budget(max_steps = 1), verbose = FALSE)
  expect_null(again$answer)
  expect_length(again$missing_workers, 2)
})

test_that("required worker names have to be distinct after conversion to tool names", {
  a <- agent("one reader", "Read", model = "ollama:test")
  b <- agent("one_reader", "Read", model = "ollama:test")
  expect_error(team("t", "Review", list(a, b), require_all_workers = TRUE), "distinct")
  expect_error(.test_reviewers(NA), "TRUE or FALSE")
  expect_error(.test_reviewers(1), "TRUE or FALSE")
})

test_that("a simultaneous final answer is rejected even after both tools run", {
  n <- 0L
  testthat::local_mocked_bindings(chat = function(...) {
    n <<- n + 1L
    if (n == 1L) return(.worker_reply(calls = list(.worker_call("reader"), .worker_call("checker"),
                                                  .worker_call("final_answer", list(issues = list())))))
    .worker_reply('{"issues":[]}')
  })
  ep <- run(.test_reviewers(), "Review", verbose = FALSE)
  expect_equal(n, 4)
  expect_equal(ep$stop_reason, "final_answer")
  expect_length(ep$missing_workers, 0)
  expect_equal(sum(episode_steps(ep)$is_error), 1)
})

test_that("a blank worker response and invalid arguments cannot satisfy a required call", {
  worker <- agent("reader", "Read", model = "ollama:test")
  lead <- team("lead", "Review", worker, model = "ollama:test", require_all_workers = TRUE)
  n <- 0L
  testthat::local_mocked_bindings(chat = function(...) {
    n <<- n + 1L
    if (n == 1L) return(.worker_reply(calls = list(.worker_call("reader", list(bad = 1)))))
    if (n == 2L) return(.worker_reply(calls = list(.worker_call("reader"))))
    .worker_reply("   ")
  })
  ep <- run(lead, "Review", budget(max_steps = 2), verbose = FALSE)
  expect_identical(ep$missing_workers, "reader")
  expect_null(ep$answer)
  expect_equal(sum(episode_steps(ep)$is_error), 2)
})

test_that("a later unanswered assignment is an error even after both workers replied", {
  n <- 0L
  replies <- list(
    .worker_reply(calls = list(.worker_call("reader"), .worker_call("checker"))),
    .worker_reply('{"issues":[]}'),
    .worker_reply('{"issues":[]}'),
    .worker_reply(calls = list(.worker_call("reader", list(task = "Read the Introduction.")))),
    .worker_reply("I still need to check the text."),
    .worker_reply(calls = list(.worker_call("final_answer", list(issues = list()))))
  )
  testthat::local_mocked_bindings(chat = function(messages, ...) {
    n <<- n + 1L
    replies[[n]]
  })
  reviewer <- agent("reader", "Read", model = "ollama:test",
                    output_schema = list(issues = arg_array("Issues", arg_string("Issue"))))
  checker <- reviewer
  checker$name <- "checker"
  lead <- team("lead", "Review", list(reviewer, checker), model = "ollama:test",
               output_schema = reviewer$output_schema, require_all_workers = TRUE,
               worker_budget = budget(max_steps = 1))
  ep <- run(lead, "Review", verbose = FALSE)
  expect_identical(ep$stop_reason, "final_answer")
  expect_identical(ep$missing_workers, character())
  steps <- episode_steps(ep)
  expect_identical(steps$is_error[steps$name == "reader"], c(FALSE, TRUE))
  expect_match(ep$steps[[5]]$result, "max_steps")
  expect_false(grepl("Call these worker tools", ep$steps[[5]]$result, fixed = TRUE))
})
