# Offline tests: HTML to text, domain filtering, URL checks and tool schemas.
# Live tests (real searches and page reads) need the network and, for
# Tavily, a key; they are skipped otherwise.

page <- paste0(
  "<html><head><title>Demo &amp; Test</title><script>var secret = 1;</script>",
  "<style>p { color: red; }</style></head><body>",
  "<nav>Home | About</nav>",
  "<main><h1>Results</h1><h2>Reliability</h2>",
  "<p>Cronbach&#39;s alpha was &#945; = .91 &amp; stable.</p>",
  "<ul><li><p>Item 1</p></li><li>Item 2</li></ul></main>",
  "<footer>Copyright 2026</footer></body></html>")

test_that("html_to_text keeps content and drops scripts, styles, navigation and footers", {
  skip_if_not_installed("xml2")
  x <- html_to_text(page, engine = "xml2")
  expect_equal(attr(x, "title"), "Demo & Test")
  expect_match(x, "# Results", fixed = TRUE)
  expect_match(x, "## Reliability", fixed = TRUE)
  expect_match(x, "Cronbach's alpha was \u03b1 = .91 & stable.", fixed = TRUE)
  expect_match(x, "- Item 1", fixed = TRUE)
  expect_false(grepl("secret|color: red|Home \\| About|Copyright", x))
  # A <p> inside an <li> is printed once, not twice.
  expect_equal(lengths(regmatches(x, gregexpr("Item 1", x))), 1)
})

test_that("the regular-expression fallback gives the same text on simple pages", {
  x <- html_to_text(page, engine = "regex")
  expect_equal(attr(x, "title"), "Demo & Test")
  expect_match(x, "# Results", fixed = TRUE)
  expect_match(x, "## Reliability", fixed = TRUE)
  expect_match(x, "Cronbach's alpha was \u03b1 = .91 & stable.", fixed = TRUE)
  expect_match(x, "- Item 2", fixed = TRUE)
  expect_false(grepl("secret|color: red|Home \\| About|Copyright|Demo & Test", x))
  skip_if_not_installed("xml2")
  expect_identical(as.character(x), as.character(html_to_text(page, engine = "xml2")))
})

test_that("pages without block elements still give text", {
  skip_if_not_installed("xml2")
  x <- html_to_text("<html><body><div>Only <b>a div</b> here</div></body></html>")
  expect_equal(as.character(x), "Only a div here")
})

test_that("domains match themselves and their subdomains only", {
  expect_equal(.domain_of(c("https://www.NIH.gov/news?x=1", "http://user@osf.io:8080/abc",
                            "apa.org")), c("nih.gov", "osf.io", "apa.org"))
  urls <- c("https://www.nih.gov/news", "https://example.com/a",
            "https://pubmed.ncbi.nlm.nih.gov/123", "https://notnih.gov")
  res <- data.frame(url = urls, title = letters[1:4])
  kept <- filter_domains(res, include_domains = "nih.gov")
  expect_equal(kept$url, urls[c(1, 3)])
  expect_equal(attr(kept, "n_filtered"), 2)
  dropped <- filter_domains(res, exclude_domains = c("https://example.com", "notnih.gov"))
  expect_equal(dropped$url, urls[c(1, 3)])
  both <- filter_domains(res, include_domains = "nih.gov", exclude_domains = "pubmed.ncbi.nlm.nih.gov")
  expect_equal(both$url, urls[1])
  expect_equal(nrow(filter_domains(res)), 4)
})

test_that("local and private addresses are refused before any request", {
  expect_error(read_page("http://localhost:11434/api/tags"), "local or private")
  expect_error(read_page("http://169.254.169.254/latest/meta-data"), "local or private")
  expect_error(read_page("http://192.168.1.1"), "local or private")
  expect_error(read_page("file:///etc/passwd"), "http")
})

test_that("search engines explain what is missing", {
  withr::local_envvar(TAVILY_API_KEY = "", BRAVE_API_KEY = "")
  withr::local_options(researchAgentR.searxng_url = NULL)
  skip_if(nzchar(.get_key("tavily")))   # a key set in this session with set_tavily_key()
  expect_error(web_search("x"), "TAVILY_API_KEY")
  expect_error(web_search("x", engine = "searxng"), "searxng_url")
  expect_error(web_search("x", engine = "brave"), "BRAVE_API_KEY")
  expect_error(web_search(""), "non-empty")
})

test_that("tool_text keeps the full result for R and short text for the model", {
  df <- data.frame(a = 1:3)
  v <- .tool_text(c("line 1", "line 2"), data = df, cost = 0.008)
  expect_equal(as.character(.as_text(v)), "line 1\nline 2")
  expect_identical(attr(v, "data"), df)
  expect_equal(attr(v, "cost"), 0.008)
})

test_that("web tools have the expected schemas and flags", {
  s <- tool_web_search(include_domains = c("nih.gov", "apa.org"))
  expect_s3_class(s, "agent_tool")
  expect_equal(s$name, "web_search")
  expect_equal(s$schema$required, list("query"))
  expect_equal(s$schema$properties$domains$type, "array")
  expect_true(s$untrusted)
  expect_match(s$description, "nih.gov, apa.org", fixed = TRUE)
  p <- tool_read_page(max_chars = 4000)
  expect_equal(p$name, "read_page")
  expect_true(p$untrusted)
  expect_equal(p$schema$required, list("url", "find"))
  expect_true(p$strict)     # every argument required: providers can enforce the schema
})

test_that("passages around a word are found, merged and kept within a budget", {
  f <- researchAgentR:::.find_passages
  filler <- paste(rep("word", 400), collapse = " ")
  text <- paste(filler, "Cronbach's ALPHA was 0.72.", filler, "The alpha at retest was 0.80.", filler)
  hit <- f(text, "alpha", budget = 4000, window = 60)
  expect_equal(hit$n, 2); expect_equal(hit$passages, 2); expect_equal(hit$shown, 2)
  expect_match(hit$text, "ALPHA was 0.72", fixed = TRUE)       # not case-sensitive
  expect_match(hit$text, "retest was 0.80", fixed = TRUE)
  expect_match(hit$text, "^\\[characters [0-9]+ to [0-9]+\\]")
  near <- f("alpha one and alpha two are close together", "alpha", window = 100)
  expect_equal(near$n, 2); expect_equal(near$passages, 1)       # overlapping windows merge
  small <- f(text, "alpha", budget = 150, window = 60)
  expect_equal(small$shown, 1); expect_equal(small$passages, 2)  # the budget limits what is shown
  expect_equal(f(text, "omega")$n, 0)
  expect_equal(f("a.b (c) [d]", "(c)")$n, 1)                    # literal, not a regular expression
})

test_that("read_page as a tool reads a long page where the needed word is (a recorded page)", {
  skip_if_not_installed("xml2")
  d <- withr::local_tempdir()
  env <- researchAgentR:::.pkg_env
  old_dir <- env$cache_dir
  old <- suppressMessages(use_cache("replay", dir = d))
  on.exit({ suppressMessages(use_cache(old)); env$cache_dir <- old_dir }, add = TRUE)
  url <- "https://example.org/long-article"
  filler <- paste(rep("Loneliness was measured in a large survey of older adults.", 100), collapse = " ")
  html <- paste0("<html><head><title>A long article</title></head><body><p>", filler,
                 "</p><p>Reliability: Cronbach's alpha was 0.72 in the first study.</p><p>", filler,
                 "</p></body></html>")
  req <- researchAgentR:::.request(url, auth = "none")
  key <- researchAgentR:::.hash(list(url = req$url, body = req$body$data, method = req$method,
                                     salt = env$cache_salt))
  researchAgentR:::.cache_write(key, list(body = html, status = 200, latency = 0.1, headers = list(),
                                          recorded_at = "2026-11-22"))
  tool <- tool_read_page(max_chars = 2000)
  top <- call_tool("read_page", list(tool), list(url = url, find = ""))
  expect_false(top$is_error)
  expect_match(top$output, "Showing the first 2000 of", fixed = TRUE)
  expect_match(top$output, "find set to a word", fixed = TRUE)    # the cut says how to read on
  expect_false(grepl("Cronbach", top$output))
  hit <- call_tool("read_page", list(tool), list(url = url, find = "cronbach"))
  expect_match(hit$output, "occurs 1 time", fixed = TRUE)
  expect_match(hit$output, "alpha was 0.72", fixed = TRUE)
  none <- call_tool("read_page", list(tool), list(url = url, find = "omega"))
  expect_match(none$output, "does not occur on this page", fixed = TRUE)
  expect_true(call_tool("read_page", list(tool), list(url = url))$is_error)   # find is required
})

test_that("the model cannot widen the researcher's domain allow list", {
  s <- tool_web_search(include_domains = "nih.gov")
  out <- call_tool("web_search", list(s), list(query = "x", domains = list("example.com")))
  expect_true(out$is_error)
  expect_match(out$output, "outside the allowed list")
})

# ---- Live tests ------------------------------------------------------------

test_that("Tavily search returns results and a cost (live)", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.getenv("TAVILY_API_KEY")), "TAVILY_API_KEY not set")
  skip_if_offline("api.tavily.com")
  res <- web_search("exploratory graph analysis", n = 3, include_domains = "nih.gov")
  expect_true(all(c("title", "url", "content", "score", "engine") %in% names(res)))
  expect_lte(nrow(res), 3)
  expect_true(all(.in_domains(res$url, "nih.gov")))
  expect_gte(attr(res, "cost"), 0)
})

test_that("read_page reads a real page (live)", {
  skip_on_cran()
  skip_if_offline("cran.r-project.org")
  p <- read_page("https://cran.r-project.org/web/packages/EGAnet/index.html")
  expect_equal(nrow(p), 1)
  expect_match(p$text, "EGAnet")
})

test_that("both HTML engines decode named and numeric entities alike", {
  h <- "<html><title>A &amp; B</title><body><p>Caf&eacute; &#233; &alpha; = .91 &le; 1 &amp;lt;</p></body></html>"
  a <- html_to_text(h, engine = "regex")
  expect_equal(as.character(a), "Café é α = .91 ≤ 1 &lt;")
  expect_equal(attr(a, "title"), "A & B")
  skip_if_not_installed("xml2")
  expect_equal(as.character(html_to_text(h, engine = "xml2")), as.character(a))
})

test_that("save_table writes a BOM and plain punctuation", {
  d <- data.frame(a = "Five‑point ‘never’ ≥ 3 items", n = 1)
  f <- save_table(d, tempfile(fileext = ".csv"))
  expect_equal(readBin(f, "raw", 3), as.raw(c(0xEF, 0xBB, 0xBF)))
  back <- read.csv(f, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  expect_equal(back$a, "Five-point 'never' ≥ 3 items")
  expect_equal(names(back), c("a", "n"))
})

# ---- Pages that refuse automated readers (0.1.6) ---------------------------------

test_that("a browser check is recognized, an ordinary page is not", {
  expect_true(.browser_check("Checking your browser - reCAPTCHA",
                             "Checking your browser before accessing the site."))
  expect_true(.browser_check(NA, "Just a moment... Enable JavaScript and cookies to continue"))
  expect_false(.browser_check("A short page", "Three sentences about a loneliness scale."))
  long <- paste(rep("A long article about the design of a captcha.", 100), collapse = " ")
  expect_false(.browser_check("An article", long))
})

test_that("PubMed Central addresses give their PMCID, other addresses do not", {
  expect_equal(.pmcid_of("https://pmc.ncbi.nlm.nih.gov/articles/PMC3979439"), "PMC3979439")
  expect_equal(.pmcid_of("https://www.ncbi.nlm.nih.gov/pmc/articles/pmc3979439/"), "PMC3979439")
  expect_equal(.pmcid_of("https://europepmc.org/article/PMC/PMC3979439"), "PMC3979439")
  expect_true(is.na(.pmcid_of("https://pmc.ncbi.nlm.nih.gov/articles/PMC")))      # no number
  expect_true(is.na(.pmcid_of("https://example.org/articles/PMC3979439")))        # another site
  expect_true(is.na(.pmcid_of("https://pubmed.ncbi.nlm.nih.gov/31999891")))       # PubMed, not PMC
})

# A hand-written miniature of the JATS format (not a recorded response).
jats_mini <- paste0(
  "<?xml version=\"1.0\"?><article><front><article-meta><title-group>",
  "<article-title>A loneliness scale for <italic>older</italic> adults</article-title>",
  "</title-group><abstract><title>Abstract</title><p>The scale was studied in 1,200 adults.</p>",
  "</abstract></article-meta></front>",
  "<body><sec><title>Methods</title><p>Respondents rated 11 statements; sample Cronbach ",
  "&#x003b1; = 0.81.</p><list><list-item><p>Emotional loneliness</p></list-item></list></sec>",
  "<sec><title>Results</title><p>Scores were higher after age 80.</p></sec></body>",
  "<back><ref-list><ref><mixed-citation>Smith J. <article-title>Another paper</article-title>",
  "</mixed-citation></ref></ref-list></back></article>")

test_that("JATS XML becomes text: title, abstract and body, without the reference list", {
  out <- .jats_to_text(jats_mini)
  expect_equal(out$title, "A loneliness scale for older adults")
  expect_match(out$text, "studied in 1,200 adults", fixed = TRUE)
  expect_match(out$text, "Cronbach \u03b1 = 0.81", fixed = TRUE)
  expect_match(out$text, "Methods", fixed = TRUE)
  expect_match(out$text, "Emotional loneliness", fixed = TRUE)
  expect_match(out$text, "higher after age 80", fixed = TRUE)
  expect_false(grepl("Smith|Another paper", out$text))
  # no abstract and no body: nothing to read
  expect_null(.jats_to_text("<article><front><article-title>T</article-title></front></article>"))
})

test_that("read_page reads a PubMed Central article through Europe PMC, or the page itself", {
  pmc <- "https://pmc.ncbi.nlm.nih.gov/articles/PMC3979439"
  asked <- character(0)
  testthat::local_mocked_bindings(.perform = function(req, ...) {
    asked <<- c(asked, req$url)
    list(body = jats_mini)
  })
  p <- read_page(pmc)
  expect_equal(attr(p, "via"), "europepmc")
  expect_equal(p$url, pmc)
  expect_match(p$text, "Cronbach")
  expect_equal(asked, "https://www.ebi.ac.uk/europepmc/webservices/rest/PMC3979439/fullTextXML")

  # Europe PMC has no full text for the article: the page itself is read
  page <- "<html><head><title>An article - PMC</title></head><body><p>The full text.</p></body></html>"
  testthat::local_mocked_bindings(.perform = function(req, ...) {
    if (grepl("europepmc", req$url)) stop("HTTP 404 Not Found.")
    list(body = page)
  })
  p <- read_page(pmc)
  expect_equal(attr(p, "via"), "direct")
  expect_match(p$text, "The full text.")

  # ... and a browser check in its place is an error, not a page
  check <- paste0("<html><head><title>Checking your browser - reCAPTCHA</title></head><body>",
                  "<p>Checking your browser before accessing pmc.ncbi.nlm.nih.gov.</p></body></html>")
  testthat::local_mocked_bindings(.perform = function(req, ...) {
    if (grepl("europepmc", req$url)) stop("HTTP 404 Not Found.")
    list(body = check)
  })
  expect_error(read_page(pmc), "browser check")
})

test_that("the page tool gives the abstract when a publisher refuses a DOI link", {
  testthat::local_mocked_bindings(
    read_page = function(url, ...) stop("HTTP 403 Forbidden. The server refused the request."),
    get_work = function(doi_or_id) {
      data.frame(title = "Validation of a loneliness scale", doi = doi_or_id,
                 abstract = "Cronbach's alpha was 0.85 among adults aged 65 and older.",
                 stringsAsFactors = FALSE)
    })
  tools <- list(tool_read_page(max_chars = 4000))
  res <- call_tool("read_page", tools,
                   arguments = list(url = "https://doi.org/10.1111/ajag.12893", find = "Cronbach"))
  expect_false(res$is_error)
  expect_match(res$output, "NOT the full text")
  expect_match(res$output, "alpha was 0.85")
  expect_equal(attr(attr(res$value, "data"), "via"), "openalex_abstract")
  # an address that is not a DOI link: the error stands
  res <- call_tool("read_page", tools, arguments = list(url = "https://example.org/page", find = ""))
  expect_true(res$is_error)
  expect_match(res$output, "403")
})

test_that("the page tool keeps the error when it is not a refusal or there is no abstract", {
  tools <- list(tool_read_page(max_chars = 4000))
  doi_link <- list(url = "https://doi.org/10.1111/ajag.12893", find = "")
  testthat::local_mocked_bindings(
    read_page = function(url, ...) stop("HTTP 404 Not Found."),
    get_work = function(doi_or_id) stop("get_work() must not be asked after a 404"))
  res <- call_tool("read_page", tools, arguments = doi_link)
  expect_true(res$is_error)
  expect_match(res$output, "404")
  testthat::local_mocked_bindings(
    read_page = function(url, ...) stop("HTTP 403 Forbidden."),
    get_work = function(doi_or_id) data.frame(title = "T", abstract = NA_character_))
  res <- call_tool("read_page", tools, arguments = doi_link)
  expect_true(res$is_error)
  expect_match(res$output, "403")
})

test_that("a short page without the word is shown whole", {
  testthat::local_mocked_bindings(read_page = function(url, ...) {
    data.frame(title = "Measure Library", url = url, text = "A list of measures.", chars = 19L,
               truncated = FALSE, stringsAsFactors = FALSE)
  })
  res <- call_tool("read_page", list(tool_read_page(max_chars = 4000)),
                   arguments = list(url = "https://example.org/x", find = "Cronbach"))
  expect_match(res$output, "does not occur on this page. The whole page", fixed = TRUE)
  expect_match(res$output, "A list of measures.", fixed = TRUE)
})
