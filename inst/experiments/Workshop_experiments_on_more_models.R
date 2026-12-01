# LLM Agents for Research Using R | The workshop experiments on more models
# Dr. Hudson Golino, University of Virginia. November 2026.
#
# The three live experiments of the workshop were run on gpt-oss-20b and
# gpt-oss-120b (Groq). This script repeats them, unchanged, on other models:
# the same study cards (same seeds), the same tasks, instructions, budgets and
# graders. Only the model differs, so the results can be set side by side.
#
#   A. Context strategies, live: 60 conversations x 4 strategies, one call each.
#   B. One agent or several, as the job grows: 20, 80, 240 and 480 study cards;
#      one call, one agent that reads in batches, parallel workers. All three
#      designs use the model under test.
#   C. Four literature scouts (Activity 05): full history, window, compaction, notes.
#
# Needs in ~/.Renviron: GROQ_API_KEY, OPENAI_API_KEY, ANTHROPIC_API_KEY (and
# OPENALEX_API_KEY for part C). A model whose provider has no key is skipped.
# Writes live_experiments/A_context_models.csv, B_scale_models.csv and
# C_scouts_models.csv. Every part saves after each run and RESUMES where it
# stopped: source the script again to continue.
#
# Before source() you can set:
#   MORE_MODELS  the models (default below)
#   RUN_A, RUN_B, RUN_C   FALSE to leave a part out
#   B_REPS       repetitions of part B, one number or one per model (default below)
#   B_SPEND_CAP  part B stops a model when its part-B cost reaches this (default US$40)
#   C_REPS       runs per scout and model (default 10)
#
# COST AND TIME. Parts A and C are small: under US$3 for the five default models.
# Part B is the expensive part. On gpt-oss-120b one repetition (4 sizes x 3 designs)
# used about 550,000 tokens, cost 11 cents and took 3 minutes. Scaled by list price,
# that is roughly 8 cents on gpt-6-luna and claude-haiku-5-5, 60 cents on
# qwen3.8-27b, and US$1.50 on gpt-6.2-sol and claude-sonnet-5-5. A model that
# reads further than gpt-oss did will use more, and OpenAI and Anthropic answer
# more slowly than Groq. B_SPEND_CAP bounds the bill whatever happens.

library(researchAgentR)
MODELS <- if (exists("MORE_MODELS")) MORE_MODELS else c(
  "openai:gpt-6-luna", "anthropic:claude-haiku-5-5",       # small
  "groq:qwen/qwen3.8-27b",
  "openai:gpt-6.2-sol", "anthropic:claude-sonnet-5-5")     # mid-tier
if (!exists("RUN_A")) RUN_A <- TRUE
if (!exists("RUN_B")) RUN_B <- TRUE
if (!exists("RUN_C")) RUN_C <- TRUE
if (!exists("B_REPS")) B_REPS <- c("openai:gpt-6-luna" = 30, "anthropic:claude-haiku-5-5" = 30, "groq:qwen/qwen3.8-27b" = 20,
                                   "openai:gpt-6.2-sol" = 20, "anthropic:claude-sonnet-5-5" = 20)
if (!exists("B_SPEND_CAP")) B_SPEND_CAP <- 40
if (!exists("C_REPS")) C_REPS <- 10
if (!exists("OUT")) {
  box <- getwd()
  OUT <- file.path(if (dir.exists(box)) box else getwd(), "live_experiments")
}
dir.create(OUT, showWarnings = FALSE)
use_cache("off")                              # every call below is a live call

key_var  <- c(groq = "GROQ_API_KEY", openai = "OPENAI_API_KEY", anthropic = "ANTHROPIC_API_KEY")
provider <- function(model) sub(":.*$", "", model)
short    <- function(model) sub("^.*[:/]", "", model)
has_key  <- vapply(key_var, function(v) nzchar(Sys.getenv(v)), TRUE)
for (p in intersect(names(has_key)[has_key], provider(MODELS))) do.call(paste0("set_", p, "_key"), list())
skip <- MODELS[!has_key[provider(MODELS)]]
for (m in skip) message("Skipped (no ", key_var[[provider(m)]], " in ~/.Renviron): ", m)
MODELS <- setdiff(MODELS, skip)
reps_b <- function(model) if (length(B_REPS) == 1 && is.null(names(B_REPS))) B_REPS else if (model %in% names(B_REPS)) B_REPS[[model]] else 20

log_line <- function(...) {
  line <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", ...)
  message(line)
  cat(line, "\n", file = file.path(OUT, "progress_models.log"), append = TRUE)
}
save_csv <- function(x, name) write.csv(x, file.path(OUT, name), row.names = FALSE, fileEncoding = "UTF-8")
load_csv <- function(name) if (file.exists(file.path(OUT, name))) read.csv(file.path(OUT, name), encoding = "UTF-8") else NULL
log_line("researchAgentR ", as.character(packageVersion("researchAgentR")), " | models: ", paste(short(MODELS), collapse = ", "),
         " | mirai installed: ", requireNamespace("mirai", quietly = TRUE))


# ==============================================================================
# STUDY CARDS WITH A KNOWN ANSWER (identical to "Workshop_live_experiments.R")
# ==============================================================================
make_cards <- function(n, seed) {
  set.seed(seed)
  scales <- c("UCLA Loneliness Scale, Version 3", "Three-Item Loneliness Scale",
              "De Jong Gierveld Loneliness Scale, 11 items", "De Jong Gierveld Loneliness Scale, 6 items",
              "Social and Emotional Loneliness Scale for Adults, short form")
  places <- c("Portugal", "Spain", "Japan", "Brazil", "Canada", "Poland", "Norway", "Chile", "Italy", "Ireland")
  modes  <- c("by telephone", "in person at community centres", "by post", "online")
  d <- data.frame(
    id      = sprintf("CARD-%03d", seq_len(n)),
    scale   = sample(scales, n, TRUE), place = sample(places, n, TRUE), mode = sample(modes, n, TRUE),
    age_min = sample(c(50, 55, 60, 65, 65, 65, 70, 70), n, TRUE),
    n       = ifelse(runif(n) < .65, sample(200:900, n, TRUE), sample(60:199, n, TRUE)),
    alpha   = ifelse(runif(n) < .65, sample(80:94, n, TRUE), sample(58:79, n, TRUE)) / 100,
    stringsAsFactors = FALSE)
  d$age_max  <- d$age_min + sample(15:30, n, TRUE)
  d$invited  <- d$n + sample(40:400, n, TRUE)
  d$retest   <- sample(55:92, n, TRUE) / 100
  d$year     <- sample(2009:2025, n, TRUE)
  d$eligible <- d$age_min >= 65 & d$n >= 200 & d$alpha >= .80
  d$text <- sprintf(paste(
    "Study card %s. A validation study of the %s, carried out in %s and published in %d.",
    "Of %d people invited, %d completed the questionnaire and were analysed (N = %d).",
    "Participants were community-dwelling adults aged %d to %d, interviewed %s.",
    "Internal consistency was Cronbach's alpha = %.2f. In a subsample retested after two weeks,",
    "the test-retest correlation was %.2f. The authors report a one-factor solution and note",
    "that the sample was not drawn at random."),
    d$id, d$scale, d$place, d$year, d$invited, d$n, d$n, d$age_min, d$age_max, d$mode, d$alpha, d$retest)
  d
}
CRITERIA <- paste(
  "A card is ELIGIBLE only when all three conditions hold:",
  "(1) every participant is 65 or older, that is, the lower end of the age range is 65 or more;",
  "(2) the analysed sample size N is at least 200;",
  "(3) Cronbach's alpha is at least 0.80.",
  "Numbers of people invited and test-retest correlations do not count.")
card_ids <- function(x) unique(unlist(regmatches(paste(unlist(x), collapse = " "),
                                                 gregexpr("CARD-[0-9]{3}", paste(unlist(x), collapse = " ")))))


# ==============================================================================
# A. CONTEXT STRATEGIES, LIVE
# ==============================================================================
if (RUN_A && length(MODELS)) {
  N_CONV <- 60
  read_card <- function(card) "unused"     # the history is built in R; the tool is only declared
  card_tool <- define_tool(read_card, "Return the text of one study card.",
                           args = list(card = arg_integer("Card number")))
  set.seed(20261127)
  conversations <- lapply(seq_len(N_CONV), function(r) {
    turns <- sample(3:10, 1); where <- sample(turns, 1)
    cards <- make_cards(turns, seed = 1000 + r)
    cards$id <- sprintf("CARD-%03d", sample(100:999, turns))          # ids carry no order
    cards$text <- mapply(function(t, old, new) sub(old, new, t, fixed = TRUE),
                         cards$text, sprintf("CARD-%03d", seq_len(turns)), cards$id)
    msgs <- list(list(role = "system", content = "You are a careful research assistant. Use only what you can see."),
                 list(role = "user", content = "Read the study cards one at a time. A question will follow."))
    for (i in seq_len(turns)) msgs <- c(msgs, list(
      list(role = "assistant", content = "",
           tool_calls = list(list(id = paste0("c", i), name = "read_card", arguments = list(card = i)))),
      list(role = "tool", tool_call_id = paste0("c", i), name = "read_card", content = cards$text[i])))
    list(rep = r, messages = msgs, turns = turns, turns_ago = turns - where, target = cards[where, ])
  })
  # "Answer now, call no tool": each API has its own spelling.
  no_tool <- function(model) if (provider(model) == "anthropic") list(type = "none") else "none"

  ask_context <- function(conv, strategy_name, model) {
    target <- conv$target
    notebook <- tempfile(fileext = ".md")     # the note for the target card, written when it was read
    notes_write(sprintf("%s: ages %d to %d, N = %d, alpha = %.2f", target$id, target$age_min,
                        target$age_max, target$n, target$alpha), notebook, section = "Study cards")
    strategy <- switch(strategy_name,
      "Full history" = ctx_full(), "Window: last turn" = ctx_window(1),
      "Window: last 3 turns" = ctx_window(3), "Notes + last turn" = ctx_notes(notebook, 1))
    sent <- strategy$prepare(conv$messages, NULL)
    question <- sprintf(paste(
      "Question: what is the analysed sample size N of study card %s?",
      "Answer with the number only. If the text of that card is not in what you can see,",
      "answer exactly NOT FOUND. Do not guess."), target$id)
    sent <- c(sent, list(list(role = "user", content = question)))
    text <- vapply(sent, function(m) if (is.null(m$content)) "" else as.character(m$content), "")
    in_request <- grepl(sprintf("N = %d", target$n), paste(text, collapse = " "), fixed = TRUE)
    mode <- "messages"; first_error <- ""
    reply <- tryCatch(chat(sent, model = model, tools = list(card_tool), tool_choice = no_tool(model),
                           max_tokens = 2000, effort = "low"),
                      error = function(e) { first_error <<- substr(gsub("\\s+", " ", conditionMessage(e)), 1, 160); NULL })
    if (is.null(reply)) {          # fallback: the same request as one plain transcript
      mode <- "transcript"
      roles <- vapply(sent, function(m) m$role, "")
      reply <- tryCatch(chat(paste(sprintf("[%s] %s", roles, text), collapse = "\n\n"), model = model,
                             max_tokens = 2000, effort = "low"),
                        error = function(e) list(content = paste("ERROR:", conditionMessage(e)),
                                                 usage = list(input = NA, cache_read = 0, output = NA), cost = NA))
    }
    answer <- trimws(reply$content)
    numbers <- as.numeric(unlist(regmatches(gsub(",", "", answer), gregexpr("[0-9]+", gsub(",", "", answer)))))
    outcome <- if (grepl("^ERROR:", answer)) "error" else
      if (target$n %in% numbers) "correct" else
      if (grepl("NOT FOUND", toupper(answer), fixed = TRUE)) "not found" else "wrong value"
    data.frame(model = model, rep = conv$rep, strategy = strategy_name, turns = conv$turns, turns_ago = conv$turns_ago,
               in_request = in_request, outcome = outcome, answer = substr(answer, 1, 80), truth = target$n,
               input_tokens = sum(reply$usage$input, reply$usage$cache_read, reply$usage$cache_write, na.rm = TRUE),
               cost = reply$cost, mode = mode, first_error = first_error, stringsAsFactors = FALSE)
  }
  STRATEGIES <- c("Full history", "Window: last turn", "Window: last 3 turns", "Notes + last turn")
  res_a <- load_csv("A_context_models.csv")
  for (model in MODELS) {
    done <- paste(res_a$rep, res_a$strategy)[res_a$model == model]
    log_line("A: ", short(model), ", ", N_CONV, " conversations x ", length(STRATEGIES), " strategies")
    for (conv in conversations) {
      for (s in STRATEGIES) if (!paste(conv$rep, s) %in% done) res_a <- rbind(res_a, ask_context(conv, s, model))
      if (conv$rep %% 10 == 0) { save_csv(res_a, "A_context_models.csv"); log_line("A: ", short(model), ", ", conv$rep, " conversations done") }
    }
    save_csv(res_a, "A_context_models.csv")
  }
  print(table(paste(short(res_a$model), res_a$strategy, sep = " | "), res_a$outcome))
  print(table(short(res_a$model), res_a$mode))
  log_line("A: finished. Cost US$", format(sum(res_a$cost, na.rm = TRUE), digits = 3))
}


# ==============================================================================
# C. FOUR LITERATURE SCOUTS (Activity 05, step 3). Runs before B: it is short.
# ==============================================================================
if (RUN_C && length(MODELS)) {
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
  # max_cost is 0.05 in Activity 05; it is raised here so that a dearer model
  # is stopped by the step limit, as gpt-oss was, and not by its price.
  lit_budget <- budget(max_steps = 10, max_tokens = 50000, max_cost = 1)
  make_scout <- function(strategy, model, notes_file) {
    notes_ctx <- ctx_notes(notes_file, keep_last = 2)
    context <- switch(strategy, full = ctx_full(), window = ctx_window(keep_last = 2),
                      compact = ctx_compact(trigger_tokens = 2500, keep_last = 2, model = model), notes = notes_ctx)
    extra <- if (strategy == "notes") paste(
      "After each search, save the title and DOI you found with note_write",
      "before the next search: older results will no longer be visible.") else NULL
    agent("scout", paste(c(scout_instructions, extra), collapse = " "), model = model,
          tools = c(list(search_tool), if (strategy == "notes") notes_ctx$tools else list()), context = context)
  }
  res_c <- load_csv("C_scouts_models.csv")
  done <- paste(res_c$model, res_c$strategy, res_c$rep)
  for (r in seq_len(C_REPS)) for (model in MODELS) for (strategy in c("full", "window", "compact", "notes")) {
    if (paste(model, strategy, r) %in% done) next
    notes_file <- tempfile(fileext = ".md")                       # every run starts from empty notes
    ep <- tryCatch(run(make_scout(strategy, model, notes_file), lit_task, budget = lit_budget, verbose = FALSE),
                   error = function(e) conditionMessage(e))
    row <- if (is.character(ep))
      data.frame(model = model, strategy = strategy, rep = r, verified = NA, stop_reason = paste("error:", substr(ep, 1, 160)),
                 model_calls = NA, tool_calls = NA, tokens = NA, peak_context = NA, cost = NA, seconds = NA)
    else {
      d <- episodes_df(list(ep))
      data.frame(model = model, strategy = strategy, rep = r, verified = verified(ep), stop_reason = ep$stop_reason,
                 model_calls = d$model_calls, tool_calls = d$tool_calls, tokens = d$tokens, peak_context = d$peak_context,
                 cost = d$cost, seconds = ep$seconds)
    }
    res_c <- rbind(res_c, row); save_csv(res_c, "C_scouts_models.csv")
    log_line("C: rep ", r, " of ", C_REPS, " | ", short(model), " | ", strategy, " | verified ", row$verified,
             " | tokens ", row$tokens, " | ", row$stop_reason)
  }
  ok <- res_c[!is.na(res_c$verified), ]
  if (nrow(ok)) print(aggregate(cbind(verified, tokens, peak_context, cost, seconds) ~ strategy + model, ok, mean), digits = 3)
  log_line("C: finished. Cost US$", format(sum(res_c$cost, na.rm = TRUE), digits = 3))
}


# ==============================================================================
# B. ONE AGENT OR SEVERAL, AS THE JOB GROWS
# ==============================================================================
if (RUN_B && length(MODELS)) {
  SIZES <- c(20, 80, 240, 480); BATCH <- 20
  CAP <- 400000                       # the same token budget for every design
  # max_cost per run is 1 in the gpt-oss script and was never reached there (a run cost 2 cents).
  # It is 3 here so that a dearer model is not stopped by its price before the token budget.
  RUN_COST <- 3
  answer_schema <- list(eligible = arg_array("IDs of ALL eligible cards, for example CARD-007; an empty list if none",
                                             items = arg_string("A card ID")))
  screener <- function(model, tools = list(), extra = "") agent(
    name = "screener", model = model, tools = tools, output_schema = answer_schema, max_tokens = 16000,
    instructions = paste("You screen study cards for a review of loneliness scales in older adults.",
                         CRITERIA, "Check every card. Return the IDs of all eligible cards and no others.", extra))
  score <- function(found, cards) {
    truth <- cards$id[cards$eligible]; found <- intersect(found, cards$id)
    tp <- length(intersect(found, truth))
    c(eligible = length(truth), returned = length(found), hits = tp,
      recall = if (length(truth)) tp / length(truth) else NA,
      precision = if (length(found)) tp / length(found) else NA,
      exact = as.numeric(setequal(found, truth)))
  }
  totals <- function(eps) {
    d <- episodes_df(eps)
    c(model_calls = sum(d$model_calls), tokens = sum(d$tokens), peak_context = max(d$peak_context),
      cost = sum(d$cost))
  }
  batches_of <- function(cards) split(cards$text, ceiling(seq_len(nrow(cards)) / BATCH))

  design_one_call <- function(cards, model) {
    ep <- run(screener(model), paste("The study cards:\n\n", paste(cards$text, collapse = "\n\n")),
              budget(max_steps = 3, max_tokens = CAP, max_cost = RUN_COST, max_seconds = 900, final_call = TRUE),
              verbose = FALSE)
    list(found = card_ids(ep$answer), eps = list(ep), stop = ep$stop_reason, seconds = ep$seconds)
  }
  design_one_agent <- function(cards, model) {
    b <- batches_of(cards)
    read_cards <- function(batch) {
      if (!batch %in% seq_along(b)) stop("batch must be between 1 and ", length(b))
      paste(b[[batch]], collapse = "\n\n")
    }
    tool <- define_tool(read_cards, sprintf("Return the %d study cards of one batch.", BATCH),
                        args = list(batch = arg_integer("Batch number, starting at 1")), max_output_tokens = 6000)
    ep <- run(screener(model, list(tool), sprintf(
                "The cards come in %d batches, numbered 1 to %d. Read every batch with read_cards before you answer.",
                length(b), length(b))),
              "Screen all the study cards.",
              budget(max_steps = length(b) + 6, max_tokens = CAP, max_cost = RUN_COST, max_seconds = 900, final_call = TRUE),
              verbose = FALSE)
    asked <- unlist(lapply(Filter(function(s) s$type == "tool", ep$steps), function(s) s$arguments))
    asked_n <- suppressWarnings(as.integer(unlist(regmatches(as.character(asked), gregexpr("[0-9]+", as.character(asked))))))
    list(found = card_ids(ep$answer), eps = list(ep), stop = ep$stop_reason, seconds = ep$seconds,
         batches_read = length(unique(asked)),                               # as in the gpt-oss file: different requests
         batches_valid = length(intersect(asked_n, seq_along(b))))           # different batches that exist
  }
  design_workers <- function(cards, model) {
    tasks <- vapply(batches_of(cards), function(x) paste("The study cards:\n\n", paste(x, collapse = "\n\n")), "")
    t0 <- Sys.time()
    eps <- fan_out(screener(model), tasks, workers = 6,
                   budget = budget(max_steps = 3, max_tokens = 40000, max_cost = 0.5, max_seconds = 300, final_call = TRUE))
    stops <- vapply(eps, function(e) e$stop_reason, "")
    list(found = card_ids(lapply(eps, function(e) e$answer)), eps = unclass(eps),
         stop = paste(names(table(stops)), table(stops), collapse = "; "),
         seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  }
  DESIGNS <- list("One call, everything in the prompt" = design_one_call,
                  "One agent, reads in batches" = design_one_agent,
                  "Parallel workers" = design_workers)
  res_b <- load_csv("B_scale_models.csv")
  done <- paste(res_b$model, res_b$n_cards, res_b$rep, res_b$design)
  capped <- character(0)
  for (r in seq_len(max(vapply(MODELS, reps_b, 1)))) for (model in MODELS) {
    if (r > reps_b(model) || model %in% capped) next
    for (n in SIZES) {
      cards <- make_cards(n, seed = 5000 + 10 * n + r)        # the same cards as the gpt-oss runs
      for (d in names(DESIGNS)) {
        if (paste(model, n, r, d) %in% done) next
        spent <- sum(res_b$cost[res_b$model == model], na.rm = TRUE)
        if (spent >= B_SPEND_CAP) {
          if (!model %in% capped) log_line("B: ", short(model), " reached the spending cap (US$", round(spent, 2), "); no more runs for it.")
          capped <- c(capped, model); break
        }
        out <- tryCatch(DESIGNS[[d]](cards, model), error = function(e) list(error = conditionMessage(e)))
        row <- if (!is.null(out$error))
          data.frame(model = model, n_cards = n, rep = r, design = d, stop = paste("error:", substr(gsub("\\s+", " ", out$error), 1, 200)),
                     t(score(character(0), cards)), model_calls = NA, tokens = NA, peak_context = NA, cost = NA,
                     seconds = NA, batches_read = NA, batches_valid = NA)
        else data.frame(model = model, n_cards = n, rep = r, design = d, stop = out$stop, t(score(out$found, cards)),
                        t(totals(out$eps)), seconds = out$seconds,
                        batches_read = if (is.null(out$batches_read)) NA else out$batches_read,
                        batches_valid = if (is.null(out$batches_valid)) NA else out$batches_valid)
        res_b <- rbind(res_b, row); save_csv(res_b, "B_scale_models.csv")
        log_line("B: rep ", r, " | ", short(model), " | N = ", n, " | ", d, " | recall ", round(row$recall, 2),
                 ", exact ", row$exact, ", tokens ", row$tokens, ", US$", signif(row$cost, 3), ", ", round(row$seconds), " s, ", row$stop)
      }
      if (model %in% capped) break
    }
  }
  ok <- res_b[!grepl("^error", res_b$stop), ]
  if (nrow(ok)) print(aggregate(cbind(recall, exact, tokens, cost, seconds) ~ design + n_cards + model, ok, mean), digits = 3)
  print(aggregate(cost ~ model, res_b, sum))
  log_line("B: finished. Cost US$", format(sum(res_b$cost, na.rm = TRUE), digits = 3))
}
log_line("All done.")
