# LLM Agents for Research Using R | Four context strategies on two models
# Dr. Hudson Golino, University of Virginia. November 2026.
#
# The scouts of Activity 05 (find the DOIs of three articles under four context
# strategies), run on gpt-oss-20b AND gpt-oss-120b, several times each, so the
# slide "four scouts, the same three DOIs" can compare the two models and show
# rates and not single runs. Same task, tool, instructions, budget and grader
# as Activity 05, step 3.
#
# Needs GROQ_API_KEY (and OPENALEX_API_KEY for the search quota) in ~/.Renviron.
# Writes live_experiments/C_scouts_two_models.csv, saves after every run and
# resumes where it stopped. Default: 10 runs per strategy and model (80 runs,
# roughly 400 OpenAlex searches and under US$0.50). Set SCOUT_REPS before source().

library(researchAgentR)
SCOUT_REPS <- if (exists("SCOUT_REPS")) SCOUT_REPS else 10
box <- getwd()
OUT <- if (exists("OUT")) OUT else file.path(if (dir.exists(box)) box else getwd(), "live_experiments")
dir.create(OUT, showWarnings = FALSE)
set_groq_key()
use_cache("off")                        # every run is a live, independent run
MODELS <- c("groq:openai/gpt-oss-20b", "groq:openai/gpt-oss-120b")

lit_task <- paste(
  "Find the DOI of each of these three articles. Search for each one separately.",
  "1. 'Exploratory graph analysis: A new approach for estimating the number of",
  "dimensions in psychological research' (PLoS ONE, 2017).",
  "2. 'Modeling latent topics in social media using dynamic exploratory graph analysis:",
  "The case of the right-wing and left-wing trolls in the 2016 US elections'",
  "(Psychometrika, 2022).",
  "3. 'Entropy fit indices: New fit measures for assessing the structure and",
  "dimensionality of multiple latent variables' (Multivariate Behavioral Research, 2020).")
expected_dois <- c("10.1371/journal.pone.0174035", "10.1007/s11336-021-09820-y",
                   "10.1080/00273171.2020.1779642")
doi_grader <- grader_doi(min_recall = 1)
verified <- function(ep) isTRUE(doi_grader(ep$answer, list(answer = expected_dois))$pass)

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
lit_budget <- budget(max_steps = 10, max_tokens = 50000, max_cost = 0.05)

make_scout <- function(strategy, model, notes_file) {
  notes_ctx <- ctx_notes(notes_file, keep_last = 2)
  context <- switch(strategy, full = ctx_full(), window = ctx_window(keep_last = 2),
                    compact = ctx_compact(trigger_tokens = 2500, keep_last = 2), notes = notes_ctx)
  extra <- if (strategy == "notes") paste(
    "After each search, save the title and DOI you found with note_write",
    "before the next search: older results will no longer be visible.") else NULL
  agent("scout", paste(c(scout_instructions, extra), collapse = " "), model = model,
        tools = c(list(search_tool), if (strategy == "notes") notes_ctx$tools else list()), context = context)
}

file_c <- file.path(OUT, "C_scouts_two_models.csv")
res <- if (file.exists(file_c)) read.csv(file_c, encoding = "UTF-8") else NULL
done <- paste(res$model, res$strategy, res$rep)
for (r in seq_len(SCOUT_REPS)) for (model in MODELS) for (strategy in c("full", "window", "compact", "notes")) {
  if (paste(model, strategy, r) %in% done) next
  notes_file <- tempfile(fileext = ".md")                       # every run starts from empty notes
  ep <- tryCatch(run(make_scout(strategy, model, notes_file), lit_task, budget = lit_budget, verbose = FALSE),
                 error = function(e) conditionMessage(e))
  row <- if (is.character(ep))
    data.frame(model = model, strategy = strategy, rep = r, verified = NA, stop_reason = paste("error:", substr(ep, 1, 120)),
               model_calls = NA, tool_calls = NA, tokens = NA, peak_context = NA, cost = NA, seconds = NA)
  else {
    d <- episodes_df(list(ep))
    data.frame(model = model, strategy = strategy, rep = r, verified = verified(ep), stop_reason = ep$stop_reason,
               model_calls = d$model_calls, tool_calls = d$tool_calls, tokens = d$tokens, peak_context = d$peak_context,
               cost = d$cost, seconds = ep$seconds)
  }
  res <- rbind(res, row)
  write.csv(res, file_c, row.names = FALSE, fileEncoding = "UTF-8")
  message(format(Sys.time(), "%H:%M:%S"), "  rep ", r, " of ", SCOUT_REPS, " | ", sub("groq:openai/", "", model), " | ", strategy,
          " | verified ", row$verified, " | tokens ", row$tokens, " | ", row$stop_reason)
}
ok <- res[!is.na(res$verified), ]
print(aggregate(cbind(verified, tokens, peak_context, cost, seconds) ~ strategy + model, ok, mean), digits = 3)
message("Done. Total cost US$", format(sum(res$cost, na.rm = TRUE), digits = 3))
