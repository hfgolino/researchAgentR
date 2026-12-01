# LLM Agents for Research Using R | Workshop live experiments
# Dr. Hudson Golino, University of Virginia. November 2026.
#
# Two experiments with REAL model calls (Groq). Nothing here is simulated
# except the study cards themselves, which are generated in R so that the
# right answer to every question is known exactly and can be graded in code.
#
#   A. Context strategies, live. A conversation holds 3 to 10 study cards as
#      tool results. The question is about ONE card. Each context strategy
#      prepares the request, a model answers, and code grades the answer:
#      correct, "NOT FOUND", or a wrong value.
#   B. One agent or several, as the job grows. The job is to screen N study
#      cards against three inclusion criteria. Four designs, the same cards:
#      one call with everything, one agent that reads in batches, parallel
#      workers (same model), parallel workers (small model).
#
# Needs: GROQ_API_KEY in ~/.Renviron. Writes to the folder "live_experiments".
# Cost at November 2026 list prices: part A about 1.5 cents; part B about 12 cents
# per repetition (about US$12 and 5 hours for the default 100 repetitions).
# Part B saves after every run and RESUMES where it stopped: run it again to continue,
# or set N_REPS <- 30 before source() for a shorter run.
# To run one experiment only: RUN_A <- FALSE or RUN_B <- FALSE before source().

library(researchAgentR)
if (!exists("RUN_A")) RUN_A <- TRUE
if (!exists("RUN_B")) RUN_B <- TRUE
if (!exists("OUT")) {
  box <- getwd()   # the workshop folder, when it exists
  OUT <- file.path(if (dir.exists(box)) box else getwd(), "live_experiments")
}
dir.create(OUT, showWarnings = FALSE)
set_groq_key()          # reads GROQ_API_KEY from ~/.Renviron
use_cache("off")        # every call below is a live call

STRONG <- "groq:openai/gpt-oss-120b"
SMALL  <- "groq:openai/gpt-oss-20b"

log_line <- function(...) {
  line <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", ...)
  message(line)
  cat(line, "\n", file = file.path(OUT, "progress.log"), append = TRUE)
}
save_csv <- function(x, name) write.csv(x, file.path(OUT, name), row.names = FALSE, fileEncoding = "UTF-8")
log_line("researchAgentR ", as.character(packageVersion("researchAgentR")),
         " | mirai installed: ", requireNamespace("mirai", quietly = TRUE))


# ==============================================================================
# STUDY CARDS WITH A KNOWN ANSWER
# ==============================================================================
# Each card describes a validation study of a loneliness scale: age range,
# sample size, Cronbach's alpha, and a few other sentences with numbers that
# are NOT the answer (people invited, retest correlation). A card is eligible
# when the youngest participant is 65 or older, N is at least 200 and alpha is
# at least .80. The eligibility is computed in R, so the answer key is exact.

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
if (RUN_A) {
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

  ask_context <- function(conv, strategy_name) {
    target <- conv$target
    # The notes strategy keeps a file outside the conversation. Here the note
    # for the target card was written when the card was read (one line).
    notebook <- tempfile(fileext = ".md")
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
    mode <- "messages"
    reply <- tryCatch(chat(sent, model = SMALL, tools = list(card_tool), tool_choice = "none",
                           max_tokens = 2000, effort = "low"),
                      error = function(e) NULL)
    if (is.null(reply)) {          # fallback: the same request as one plain transcript
      mode <- "transcript"
      roles <- vapply(sent, function(m) m$role, "")
      reply <- tryCatch(chat(paste(sprintf("[%s] %s", roles, text), collapse = "\n\n"), model = SMALL,
                             max_tokens = 2000, effort = "low"),
                        error = function(e) list(content = paste("ERROR:", conditionMessage(e)),
                                                 usage = list(input = NA, cache_read = 0, output = NA), cost = NA))
    }
    answer <- trimws(reply$content)
    numbers <- as.numeric(unlist(regmatches(gsub(",", "", answer), gregexpr("[0-9]+", gsub(",", "", answer)))))
    outcome <- if (grepl("^ERROR:", answer)) "error" else
      if (target$n %in% numbers) "correct" else
      if (grepl("NOT FOUND", toupper(answer), fixed = TRUE)) "not found" else "wrong value"
    data.frame(rep = conv$rep, strategy = strategy_name, turns = conv$turns, turns_ago = conv$turns_ago,
               in_request = in_request, outcome = outcome, answer = substr(answer, 1, 80), truth = target$n,
               input_tokens = sum(reply$usage$input, reply$usage$cache_read), cost = reply$cost,
               mode = mode, stringsAsFactors = FALSE)
  }
  STRATEGIES <- c("Full history", "Window: last turn", "Window: last 3 turns", "Notes + last turn")
  log_line("A: ", N_CONV, " conversations x ", length(STRATEGIES), " strategies, model ", SMALL)
  res_a <- NULL
  for (conv in conversations) {
    for (s in STRATEGIES) res_a <- rbind(res_a, ask_context(conv, s))
    if (conv$rep %% 10 == 0) { save_csv(res_a, "A_context_live.csv"); log_line("A: ", conv$rep, " conversations done") }
  }
  save_csv(res_a, "A_context_live.csv")
  print(table(res_a$strategy, res_a$outcome))
  log_line("A: finished. Cost US$", format(sum(res_a$cost, na.rm = TRUE), digits = 3))
}


# ==============================================================================
# B. ONE AGENT OR SEVERAL, AS THE JOB GROWS
# ==============================================================================
if (RUN_B) {
  SIZES <- c(20, 80, 240, 480); BATCH <- 20
  REPS <- if (exists("N_REPS")) N_REPS else 100      # set N_REPS before source() to change it
  CAP <- 400000                       # the same token budget for every design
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

  design_one_call <- function(cards) {
    ep <- run(screener(STRONG), paste("The study cards:\n\n", paste(cards$text, collapse = "\n\n")),
              budget(max_steps = 3, max_tokens = CAP, max_cost = 1, max_seconds = 900, final_call = TRUE),
              verbose = FALSE)
    list(found = card_ids(ep$answer), eps = list(ep), stop = ep$stop_reason, seconds = ep$seconds)
  }
  design_one_agent <- function(cards) {
    b <- batches_of(cards)
    read_cards <- function(batch) {
      if (!batch %in% seq_along(b)) stop("batch must be between 1 and ", length(b))
      paste(b[[batch]], collapse = "\n\n")
    }
    tool <- define_tool(read_cards, sprintf("Return the %d study cards of one batch.", BATCH),
                        args = list(batch = arg_integer("Batch number, starting at 1")), max_output_tokens = 6000)
    ep <- run(screener(STRONG, list(tool), sprintf(
                "The cards come in %d batches, numbered 1 to %d. Read every batch with read_cards before you answer.",
                length(b), length(b))),
              "Screen all the study cards.",
              budget(max_steps = length(b) + 6, max_tokens = CAP, max_cost = 1, max_seconds = 900, final_call = TRUE),
              verbose = FALSE)
    asked <- unlist(lapply(Filter(function(s) s$type == "tool", ep$steps), function(s) s$arguments))
    list(found = card_ids(ep$answer), eps = list(ep), stop = ep$stop_reason, seconds = ep$seconds,
         batches_read = length(unique(asked)))        # how many different batches it asked for
  }
  design_workers <- function(model) function(cards) {
    tasks <- vapply(batches_of(cards), function(x) paste("The study cards:\n\n", paste(x, collapse = "\n\n")), "")
    t0 <- Sys.time()
    eps <- fan_out(screener(model), tasks, workers = 6,
                   budget = budget(max_steps = 3, max_tokens = 40000, max_cost = 0.1, max_seconds = 300, final_call = TRUE))
    stops <- vapply(eps, function(e) e$stop_reason, "")
    list(found = card_ids(lapply(eps, function(e) e$answer)), eps = unclass(eps),
         stop = paste(names(table(stops)), table(stops), collapse = "; "),
         seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  }
  DESIGNS <- list("One call, everything in the prompt" = design_one_call,
                  "One agent, reads in batches" = design_one_agent,
                  "Parallel workers" = design_workers(STRONG),
                  "Parallel workers, small model" = design_workers(SMALL))
  file_b <- file.path(OUT, "B_one_or_several.csv")
  res_b <- if (file.exists(file_b)) read.csv(file_b, encoding = "UTF-8") else NULL    # resume
  if (!is.null(res_b) && is.null(res_b$batches_read)) res_b$batches_read <- NA
  done <- paste(res_b$n_cards, res_b$rep, res_b$design)
  for (r in seq_len(REPS)) for (n in SIZES) {
    cards <- make_cards(n, seed = 5000 + 10 * n + r)
    for (d in names(DESIGNS)) {
      if (paste(n, r, d) %in% done) next
      log_line("B: rep ", r, " of ", REPS, ", N = ", n, ", ", d)
      out <- tryCatch(DESIGNS[[d]](cards), error = function(e) list(error = conditionMessage(e)))
      row <- if (!is.null(out$error))
        data.frame(n_cards = n, rep = r, design = d, stop = paste("error:", substr(out$error, 1, 150)),
                   t(score(character(0), cards)), model_calls = NA, tokens = NA, peak_context = NA, cost = NA,
                   seconds = NA, batches_read = NA)
      else {
        if (!is.null(out$batches_read))      # keep the trajectories of the single agent
          saveRDS(out$eps, file.path(OUT, sprintf("B_episodes_n%03d_r%d_%s.rds", n, r, gsub("[^a-z]+", "_", tolower(d)))))
        data.frame(n_cards = n, rep = r, design = d, stop = out$stop, t(score(out$found, cards)),
                   t(totals(out$eps)), seconds = out$seconds,
                   batches_read = if (is.null(out$batches_read)) NA else out$batches_read)
      }
      res_b <- rbind(res_b, row); save_csv(res_b, "B_one_or_several.csv")
      log_line("   recall ", round(row$recall, 2), ", precision ", round(row$precision, 2),
               ", tokens ", row$tokens, ", US$", signif(row$cost, 3), ", ", round(row$seconds), " s, ", row$stop)
    }
  }
  print(aggregate(cbind(recall, precision, exact, tokens, cost, seconds) ~ design + n_cards, res_b, mean))
  log_line("B: finished. Cost US$", format(sum(res_b$cost, na.rm = TRUE), digits = 3))
}
writeLines(format(Sys.time()), file.path(OUT, "DONE.txt"))
log_line("All done.")
