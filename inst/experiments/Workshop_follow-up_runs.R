# LLM Agents for Research Using R | Two follow-up runs to the experiments on more models
# Dr. Hudson Golino, University of Virginia. November 2026.
#
#   1. gpt-oss-120b in the context experiment (it was the one model missing there).
#      240 calls, about 3 US cents. Adds its rows to live_experiments/A_context_models.csv.
#   2. Why did the OpenAI scouts miss a DOI? On November 28 gpt-6-luna and gpt-6.2-sol
#      found all three DOIs in 6 runs of 10 with full history, and ended every run
#      with a normal final answer. Those runs saved the score and not the answer.
#      Here the full-history scout runs 10 times on each of the two models, and on
#      claude-haiku-5-5 for comparison (10 of 10 on November 28), and everything is
#      kept: the answer, the queries, and whether each DOI was in a search result.
#      30 runs, a few US cents. Writes live_experiments/E_scouts_diagnostic.csv and
#      E_scouts_diagnostic_episodes.rds.
#
# Needs in ~/.Renviron: GROQ_API_KEY, OPENAI_API_KEY, ANTHROPIC_API_KEY, OPENALEX_API_KEY.
# "Workshop_experiments_on_more_models.R" must be in the working directory or in the Box folder.

library(researchAgentR)
box <- getwd()
HOME_DIR <- if (dir.exists(box)) box else getwd()
OUT <- if (exists("OUT")) OUT else file.path(HOME_DIR, "live_experiments")
dir.create(OUT, showWarnings = FALSE)
use_cache("off")

# ---- 1. gpt-oss-120b in the context experiment -------------------------------
local({
  MORE_MODELS <- "groq:openai/gpt-oss-120b"; RUN_A <- TRUE; RUN_B <- FALSE; RUN_C <- FALSE
  source(file.path(HOME_DIR, "Workshop_experiments_on_more_models.R"), local = TRUE)
})

# ---- 2. The full-history scout, with everything kept -------------------------
DIAG_MODELS <- c("openai:gpt-6-luna", "openai:gpt-6.2-sol", "anthropic:claude-haiku-5-5")
DIAG_REPS <- 10
set_openai_key(); set_anthropic_key()
lit_task <- paste(
  "Find the DOI of each of these three articles. Search for each one separately.",
  "1. 'Exploratory graph analysis: A new approach for estimating the number of",
  "dimensions in psychological research' (PLoS ONE, 2017).",
  "2. 'Modeling latent topics in social media using dynamic exploratory graph analysis:",
  "The case of the right-wing and left-wing trolls in the 2016 US elections'",
  "(Psychometrika, 2022).",
  "3. 'Entropy fit indices: New fit measures for assessing the structure and",
  "dimensionality of multiple latent variables' (Multivariate Behavioral Research, 2020).")
expected_dois <- c(ega = "10.1371/journal.pone.0174035", trolls = "10.1007/s11336-021-09820-y",
                   entropy = "10.1080/00273171.2020.1779642")
doi_grader <- grader_doi(min_recall = 1)
scout_instructions <- paste(
  "You find scholarly articles. Search OpenAlex once for each article the user lists,",
  "check that title, journal and year match, and finish with one line per article:",
  "the title and its DOI. Never guess a DOI and never answer from memory: a DOI counts",
  "only if a search returned it in this conversation; otherwise write 'not found'.")
search_tool <- define_tool(
  function(query) {
    hits <- search_openalex(query, n = 8)
    filter_output(hits, fields = c("title", "year", "source", "doi", "abstract"),
                  max_items = 8, max_chars_per_field = 400, as_text = TRUE)
  },
  "Search OpenAlex for scholarly works. Returns title, year, source, DOI and the start of the abstract of 8 works.",
  args = list(query = arg_string("Title words, authors or topic")),
  name = "search_openalex", untrusted = TRUE)
has <- function(text, doi) grepl(tolower(doi), tolower(paste(unlist(text), collapse = " ")), fixed = TRUE)
one_line <- function(x, n) substr(gsub("\\s+", " ", paste(unlist(x), collapse = " ")), 1, n)

res <- NULL; episodes <- list()
for (r in seq_len(DIAG_REPS)) for (model in DIAG_MODELS) {
  ep <- tryCatch(run(agent("scout", scout_instructions, model = model, tools = list(search_tool), context = ctx_full()),
                     lit_task, budget = budget(max_steps = 10, max_tokens = 50000, max_cost = 1), verbose = FALSE),
                 error = function(e) conditionMessage(e))
  if (is.character(ep)) { message(model, " run ", r, ": ERROR ", substr(ep, 1, 150)); next }
  episodes[[paste(model, r)]] <- ep
  tool_steps <- Filter(function(s) identical(s$type, "tool"), ep$steps)
  queries <- vapply(tool_steps, function(s) one_line(s$arguments, 200), "")
  results <- vapply(tool_steps, function(s) paste(unlist(s$result), collapse = " "), "")
  verdict <- doi_grader(ep$answer, list(answer = unname(expected_dois)))
  row <- data.frame(
    model = model, rep = r, verified = isTRUE(verdict$pass), grader = verdict$reason, stop_reason = ep$stop_reason,
    searches = length(tool_steps), search_errors = sum(vapply(tool_steps, function(s) isTRUE(s$is_error), TRUE)),
    # for each article: was its DOI in a search result, and was it in the final answer?
    ega_in_results = has(results, expected_dois[["ega"]]), ega_in_answer = has(ep$answer, expected_dois[["ega"]]),
    trolls_in_results = has(results, expected_dois[["trolls"]]), trolls_in_answer = has(ep$answer, expected_dois[["trolls"]]),
    entropy_in_results = has(results, expected_dois[["entropy"]]), entropy_in_answer = has(ep$answer, expected_dois[["entropy"]]),
    queries = paste(queries, collapse = " || "), answer = one_line(ep$answer, 900), stringsAsFactors = FALSE)
  res <- rbind(res, row)
  write.csv(res, file.path(OUT, "E_scouts_diagnostic.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  saveRDS(episodes, file.path(OUT, "E_scouts_diagnostic_episodes.rds"))
  message(sprintf("%-28s run %2d | verified %-5s | %d searches | in results: %d of 3 | in answer: %d of 3", sub("^.*:", "", model), r, row$verified,
                  row$searches, row$ega_in_results + row$trolls_in_results + row$entropy_in_results,
                  row$ega_in_answer + row$trolls_in_answer + row$entropy_in_answer))
}
cat("\nRuns in which the DOI was in a search result / in the final answer:\n")
print(aggregate(cbind(verified, ega_in_results, ega_in_answer, trolls_in_results, trolls_in_answer, entropy_in_results, entropy_in_answer) ~ model,
                res, sum), row.names = FALSE)
cat("\nAnswers of the runs that were not verified:\n")
for (i in which(!res$verified)) cat(sprintf("- %s, run %d (%s)\n    queries: %s\n    answer:  %s\n", res$model[i], res$rep[i], res$grader[i],
                                              substr(res$queries[i], 1, 400), substr(res$answer[i], 1, 500)))
message("Done. Results: ", file.path(OUT, "E_scouts_diagnostic.csv"))
