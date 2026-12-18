test_that("saved and public HTML use the same selection, excluding references", {
  skip_if_not_installed("xml2")
  html <- paste0("<html><body><nav>Skip this</nav><article>",
    "<h2>Abstract</h2><p>Opening words.</p><h2>Methods</h2><p>Study design.</p>",
    "<h2>References</h2><p>Do not submit this section.</p></article></body></html>")
  path <- tempfile(fileext = ".html")
  writeLines(html, path)
  calls <- urls <- character()
  testthat::local_mocked_bindings(
    read_page = function(url, ...) {
      urls <<- c(urls, url)
      list(text = html_to_text(html, engine = "xml2"))
    },
    chat = function(messages, ...) {
      calls <<- c(calls, messages)
      list(content = '{"suggestions":[]}', cost = 0)
    },
    .check_code = function(...) stop("Unexpected code execution"),
    .check_dois = function(...) stop("Unexpected DOI check")
  )
  review <- function(x, ...) review_manuscript(x, model = "ollama:qwen3:4b", confidential = TRUE, ...)
  a <- review(path, sections = 1)
  expect_length(urls, 0)
  expect_length(calls, 1)
  expect_match(calls[1], "Opening words")
  expect_false(grepl("Skip this|Study design", calls[1]))
  b <- review("https://arxiv.org/abs/2601.17010v1?ref=abc", sections = "Abstract")
  expect_identical(urls, "https://arxiv.org/html/2601.17010v1")
  expect_identical(calls[1], calls[2])
  expect_equal(attr(b, "counts")$failed_calls, 0)
  review(path)
  expect_length(calls, 4)
  expect_match(calls[4], "Study design")
  expect_false(any(grepl("Do not submit", calls)))
  expect_error(review(path, sections = 4), "section numbers")
  expect_error(review(path, sections = "References"), "outside the reference")
  expect_error(review(path, sections = 0), "section numbers")
  expect_error(review(path, sections = "Conclusion"), "exact section headings")
  expect_s3_class(review_checks(path, sections = 1, confidential = TRUE), "manuscript_review")
  expect_length(calls, 4)
})

test_that("review selection cannot send the wrong manuscript section", {
  docs <- data.frame(text = c("First", "Second"), section = c(NA_character_, "Methods"))
  expect_identical(.review_selection(.docs(docs), 1)$text, "First")
  expect_identical(.review_selection(.docs(docs), 2)$paragraph, 2L)
  expect_error(.review_selection(docs, numeric()), "at least one")
  expect_error(.review_selection(docs, 1.5), "section numbers")
  expect_error(.review_selection(docs[0, ], 1), "No readable")
  expect_error(review_manuscript("https://example.org", model = "groq:openai/gpt-oss-20b",
                                 confidential = TRUE), "local")
})
