# Keep the full article, including its headings. Never pass a URL, HTML, or
# a temporary conversion to the source-code runner.
.review_input <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) return(.docs(path))
  remote <- grepl("^https?://", path, ignore.case = TRUE)
  html <- grepl("\\.(html?|xhtml)$", path, ignore.case = TRUE) && !dir.exists(path)
  if (!remote && !html) return(.docs(path))
  if (!requireNamespace("xml2", quietly = TRUE)) {
    .stop("Install xml2 to review HTML articles: install.packages('xml2').")
  }
  if (remote) {
    # An arXiv abstract page contains metadata, not the article body.
    arxiv <- grepl("^https?://(www[.])?arxiv[.]org/(abs|html)/", path)
    url <- if (arxiv) sub("/abs/", "/html/", sub("[?#].*$", "", path), fixed = TRUE) else path
    page <- read_page(url, max_chars = Inf)
    text <- page$text
    label <- sub("[?#].*$", "", url)
    if (arxiv && !grepl("(?im)^#+[[:space:]]*abstract", text, perl = TRUE)) {
      .stop("Could not find the arXiv article. Choose a saved full-text HTML file or PDF.")
    }
  } else {
    if (!file.exists(path)) .stop("No file at ", path, ".")
    raw_html <- readLines(path, encoding = "UTF-8", warn = FALSE)
    text <- html_to_text(raw_html, engine = "xml2")
    label <- basename(path)
  }
  if (grepl("arxiv.org/abs/", text, fixed = TRUE) && grepl("Submission history", text, fixed = TRUE)) {
    .stop("This is an arXiv abstract page. Save the full HTML article or PDF.")
  }
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  paragraphs <- .paragraphs(lines, heading = .md_heading)
  if (!nrow(paragraphs)) .stop("The page contains no readable paragraphs. Choose a full-text copy.")
  data.frame(file = label, section = paragraphs$section,
             paragraph = seq_len(nrow(paragraphs)), text = paragraphs$text)
}

# Index non-empty sections in reading order, keeping the source paragraph IDs.
.review_selection <- function(docs, sections) {
  if (!nrow(docs) || !any(!is.na(docs$text) & nzchar(trimws(docs$text)))) {
    .stop("No readable manuscript text. Check the file or use a searchable PDF or HTML article.")
  }
  if (is.null(sections)) return(docs)
  headings <- as.character(docs$section)
  headings[is.na(headings) | !nzchar(headings)] <- "(no heading)"
  choices <- unique(headings)
  if (!length(sections) || anyNA(sections)) .stop("Choose at least one section or use sections = NULL.")
  if (is.numeric(sections)) {
    if (any(!is.finite(sections) | sections != floor(sections) | sections < 1 | sections > length(choices))) {
      .stop("Choose section numbers from 1 through ", length(choices), " or use sections = NULL.")
    }
    selected <- choices[sections]
  } else {
    if (!is.character(sections) || !all(sections %in% choices)) {
      .stop("Choose exact section headings or positive section numbers. Available headings: ",
            paste(choices, collapse = ", "))
    }
    selected <- sections
  }
  .msg("Selected: ", paste(selected, collapse = ", "))
  docs[headings %in% selected, , drop = FALSE]
}
