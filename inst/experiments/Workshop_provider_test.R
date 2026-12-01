# LLM Agents for Research Using R | Provider test: OpenAI, Anthropic and Qwen on Groq
# Dr. Hudson Golino, University of Virginia. November 2026.
#
# The workshop was developed and run on gpt-oss-20b and gpt-oss-120b (Groq).
# This script runs the same package functions, live, on other models, one small
# check at a time, and reports for each model and check: OK or FAILED, seconds,
# tokens, cost, and the provider's own error message when a call fails.
# gpt-oss-20b is in the list as a reference: a check that fails there points to
# the script or the package, not to the new model.
#
# Needs in ~/.Renviron: GROQ_API_KEY, OPENAI_API_KEY, ANTHROPIC_API_KEY.
# A provider without a key is skipped. No key is read, printed or saved by this script.
# Writes live_experiments/D_provider_test.csv (one row per model and check).
# About 20 calls per model. With the six default models: a few US cents and
# two to five minutes. To test other models, set TEST_MODELS before source().

library(researchAgentR)
MODELS <- if (exists("TEST_MODELS")) TEST_MODELS else c(
  "groq:openai/gpt-oss-20b",           # reference: known to work
  "groq:qwen/qwen3.8-27b",
  "openai:gpt-6-luna",   "openai:gpt-6.2-sol",
  "anthropic:claude-haiku-5-5", "anthropic:claude-sonnet-5-5")

box <- getwd()
OUT <- if (exists("OUT")) OUT else file.path(if (dir.exists(box)) box else getwd(), "live_experiments")
dir.create(OUT, showWarnings = FALSE)
use_cache("off")                              # every call is live

key_var  <- c(groq = "GROQ_API_KEY", openai = "OPENAI_API_KEY", anthropic = "ANTHROPIC_API_KEY")
provider <- function(model) sub(":.*$", "", model)
has_key  <- vapply(key_var, function(v) nzchar(Sys.getenv(v)), TRUE)
for (p in names(has_key)[has_key]) do.call(paste0("set_", p, "_key"), list())
for (p in names(has_key)[!has_key]) message("No ", key_var[[p]], " in ~/.Renviron: ", p, " models are skipped.")

reg <- model_registry()
known <- paste0(reg$provider, ":", reg$model)
for (m in setdiff(MODELS, known)) message(m, " is not in the package registry: it runs, but its cost is reported as NA.")
message("researchAgentR ", as.character(packageVersion("researchAgentR")), " | ", format(Sys.time(), "%Y-%m-%d %H:%M"))

# ---- Material for the checks: three study cards with made-up facts ------------
# The facts are invented, so a model cannot answer from memory.
cards <- c("CARD-17" = "Study card CARD-17. Loneliness in daily life. Participants were aged 65 to 74. N = 212.",
           "CARD-22" = "Study card CARD-22. Sleep and mood. Participants were aged 18 to 25. N = 96.",
           "CARD-31" = "Study card CARD-31. Work stress. Participants were aged 40 to 55. N = 148.")
ages <- c("CARD-17" = "65 to 74", "CARD-22" = "18 to 25", "CARD-31" = "40 to 55")
read_card <- function(id) {
  if (!id %in% names(cards)) stop("There is no card ", id, ". Valid ids: ", paste(names(cards), collapse = ", "), ".")
  cards[[id]]
}
find_card <- function(topic) "The card about loneliness is CARD-17."
flaky <- new.env()
read_card_flaky <- function(id) {
  flaky$n <- flaky$n + 1
  if (flaky$n == 1) stop("Temporary error. Call the tool again with the same id.")
  read_card(id)
}
read_tool  <- define_tool(read_card, "Return the text of one study card.",
                          args = list(id = arg_string("Card id, for example CARD-17")), name = "read_card", untrusted = FALSE)
find_tool  <- define_tool(find_card, "Return the id of the study card about a topic.",
                          args = list(topic = arg_string("Topic, one or two words")), name = "find_card", untrusted = FALSE)
flaky_tool <- define_tool(read_card_flaky, "Return the text of one study card.",
                          args = list(id = arg_string("Card id, for example CARD-17")), name = "read_card", untrusted = FALSE)
reader_rules <- "You answer questions about study cards. Read a card with the tools before you answer, and never guess."
three_cards <- "Read the cards CARD-17, CARD-22 and CARD-31, one call for each, and then report the age range of each card."
small <- function(steps = 6) budget(max_steps = steps, max_tokens = 30000, max_cost = 0.25, max_seconds = 180)
# A model may write "65\u201374" for "65 to 74": a dash between two numbers is read as "to".
has <- function(x, pattern) grepl(pattern, gsub("([0-9])\\s*[\u2013\u2014-]\\s*([0-9])", "\\1 to \\2", paste(unlist(x), collapse = " ")), fixed = TRUE)
n_ages <- function(x) sum(vapply(ages, function(a) has(x, a), TRUE))
says <- function(ep, good) sprintf("%s | stop: %s | answer: %s", if (good) "correct" else "NOT correct", ep$stop_reason,
                                  substr(gsub("\\s+", " ", paste(unlist(ep$answer), collapse = " ")), 1, 100))

# ---- The checks. Each returns list(ok, detail, x) where x is a reply or episode(s) ----
checks <- list(
  "01 plain call" = function(model) {
    r <- chat("Reply with the single word READY.", model = model, max_tokens = 1024)
    list(ok = has(toupper(r$content), "READY"), detail = substr(r$content, 1, 80), x = r)
  },
  "02 tokens and cost reported" = function(model) {
    r <- chat("Name one primary colour.", model = model, max_tokens = 1024)
    u <- r$usage
    ok <- sum(u$input, u$cache_read, u$cache_write) > 0 && u$output > 0 && isTRUE(r$cost > 0)
    list(ok = ok, detail = sprintf("input %s, output %s, reasoning %s, cost %s", u$input, u$output, u$reasoning, format(r$cost)), x = r)
  },
  "03 system prompt" = function(model) {
    r <- chat("What is the code word?", model = model, max_tokens = 1024,
              system = "The code word is HELIX-42. When asked, answer with the code word only.")
    list(ok = has(r$content, "HELIX-42"), detail = substr(r$content, 1, 80), x = r)
  },
  "04 answer in a JSON schema" = function(model) {
    schema <- list(type = "object",
                   properties = list(city = list(type = "string"), country = list(type = "string")),
                   required = list("city", "country"), additionalProperties = FALSE)
    r <- chat("The Eiffel Tower: which city and which country?", model = model, max_tokens = 1024, output_schema = schema)
    v <- tryCatch(jsonlite::fromJSON(r$content), error = function(e) NULL)
    list(ok = is.list(v) && has(v$city, "Paris") && has(v$country, "France"), detail = substr(r$content, 1, 80), x = r)
  },
  "05 reasoning effort = low" = function(model) {
    r <- chat("What is 17 + 26? Answer with the number only.", model = model, max_tokens = 1024, effort = "low")
    list(ok = has(r$content, "43"), detail = paste(substr(r$content, 1, 40), paste(r$notes, collapse = " ")), x = r)
  },
  "06 temperature = 0" = function(model) {
    r <- chat("What is 9 x 7? Answer with the number only.", model = model, max_tokens = 1024, temperature = 0)
    list(ok = has(r$content, "63"), detail = paste(substr(r$content, 1, 40), paste(r$notes, collapse = " ")), x = r)
  },
  "07 agent, one tool" = function(model) {
    ep <- run(agent("reader", reader_rules, model = model, tools = list(read_tool)),
              "What age range does the study card CARD-17 report?", budget = small(), verbose = FALSE)
    good <- has(ep$answer, "65 to 74") && episodes_df(ep)$tool_calls >= 1
    list(ok = good, detail = says(ep, good), x = ep)
  },
  "08 agent, two tools in sequence" = function(model) {
    ep <- run(agent("reader", reader_rules, model = model, tools = list(find_tool, read_tool)),
              "Find the card about loneliness, read it, and report its sample size (N).", budget = small(), verbose = FALSE)
    good <- has(ep$answer, "212") && episodes_df(ep)$tool_calls >= 2
    list(ok = good, detail = says(ep, good), x = ep)
  },
  "09 agent recovers from a tool error" = function(model) {
    flaky$n <- 0
    ep <- run(agent("reader", reader_rules, model = model, tools = list(flaky_tool)),
              "What age range does the study card CARD-22 report?", budget = small(), verbose = FALSE)
    good <- has(ep$answer, "18 to 25") && episodes_df(ep)$tool_errors >= 1
    list(ok = good, detail = says(ep, good), x = ep)
  },
  "10 agent, structured final answer" = function(model) {
    ag <- agent("reader", reader_rules, model = model, tools = list(read_tool),
                output_schema = list(card = arg_string("The card id"), age_range = arg_string("The age range, as written on the card")))
    ep <- run(ag, "Report the age range of the study card CARD-31.",
              budget = budget(max_steps = 6, max_tokens = 30000, max_cost = 0.25, max_seconds = 180, final_call = TRUE), verbose = FALSE)
    good <- is.list(ep$answer) && has(ep$answer$age_range, "40 to 55")
    list(ok = good, detail = says(ep, good), x = ep)
  },
  "11 budget stop is reported" = function(model) {
    ep <- run(agent("reader", reader_rules, model = model, tools = list(find_tool, read_tool)),
              "Find the card about loneliness, read it, and report its sample size (N).", budget = small(1), verbose = FALSE)
    list(ok = grepl("^max_steps", ep$stop_reason), detail = paste("stop:", ep$stop_reason), x = ep)
  },
  "12 context: full history" = function(model) {
    ep <- run(agent("reader", reader_rules, model = model, tools = list(read_tool), context = ctx_full()),
              three_cards, budget = small(8), verbose = FALSE)
    list(ok = n_ages(ep$answer) == 3, detail = says(ep, n_ages(ep$answer) == 3), x = ep)
  },
  # For the three trimmed strategies the check is that the run completes without
  # an error. Whether the answer is right is in the detail: losing a card with a
  # one-turn window is the behaviour the course teaches, not a fault.
  "13 context: window, runs" = function(model) {
    ep <- run(agent("reader", reader_rules, model = model, tools = list(read_tool), context = ctx_window(keep_last = 1)),
              three_cards, budget = small(8), verbose = FALSE)
    list(ok = nzchar(ep$stop_reason), detail = sprintf("%d of 3 ranges | stop: %s", n_ages(ep$answer), ep$stop_reason), x = ep)
  },
  "14 context: compaction, runs" = function(model) {
    ep <- run(agent("reader", reader_rules, model = model, tools = list(read_tool),
                    context = ctx_compact(trigger_tokens = 150, keep_last = 1, model = model)),
              three_cards, budget = small(8), verbose = FALSE)
    list(ok = nzchar(ep$stop_reason), detail = sprintf("%d of 3 ranges | stop: %s", n_ages(ep$answer), ep$stop_reason), x = ep)
  },
  "15 context: notes, runs" = function(model) {
    notes <- ctx_notes(tempfile(fileext = ".md"), keep_last = 1)
    ep <- run(agent("reader", paste(reader_rules, "After each card, save its id and age range with note_write before the next call: older results will no longer be visible."),
                    model = model, tools = c(list(read_tool), notes$tools), context = notes),
              three_cards, budget = small(10), verbose = FALSE)
    list(ok = nzchar(ep$stop_reason), detail = sprintf("%d of 3 ranges | stop: %s", n_ages(ep$answer), ep$stop_reason), x = ep)
  },
  "16 model as judge" = function(model) {
    judge <- grader_judge("Pass only if the answer names exactly two threats to validity.", model = model)
    v <- judge("History and maturation.", list(instruction = "Name two threats to the internal validity of a one-group pre-post design."))
    list(ok = !is.na(v$pass), detail = sprintf("pass = %s | %s", v$pass, substr(v$reason, 1, 90)),
         x = list(cost = v$cost, usage = list(input = NA, output = NA)))
  },
  "17 parallel workers (fan_out)" = function(model) {
    eps <- fan_out(agent("reader", reader_rules, model = model, tools = list(read_tool)),
                   sprintf("What age range does the study card %s report?", names(cards)), workers = 3, budget = small())
    right <- sum(mapply(function(ep, a) has(ep$answer, a), eps, ages))
    list(ok = right == 3, detail = sprintf("%d of 3 workers correct | stops: %s", right,
                                           paste(vapply(eps, function(e) e$stop_reason, ""), collapse = ", ")), x = eps)
  }
)

# ---- Run ----------------------------------------------------------------------
spent <- function(x) {
  if (inherits(x, "episode")) x <- list(x)
  if (is.list(x) && length(x) && inherits(x[[1]], "episode")) {
    d <- episodes_df(x); return(c(tokens = sum(d$tokens), cost = sum(d$cost)))
  }
  u <- x$usage
  c(tokens = sum(unlist(u[c("input", "cache_read", "cache_write", "output")]), na.rm = TRUE), cost = as.numeric(x$cost %||% NA))
}
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a

res <- NULL
for (model in MODELS) {
  if (!isTRUE(has_key[[provider(model)]])) {
    res <- rbind(res, data.frame(model = model, check = names(checks), result = "skipped", seconds = NA, tokens = NA, cost = NA,
                                 detail = paste("no", key_var[[provider(model)]])))
    next
  }
  message("\n", model)
  for (name in names(checks)) {
    t0 <- Sys.time()
    out <- tryCatch(checks[[name]](model),
                    error = function(e) list(ok = FALSE, detail = paste("ERROR:", gsub("\\s+", " ", conditionMessage(e))), x = NULL))
    s <- if (is.null(out$x)) c(tokens = NA, cost = NA) else tryCatch(spent(out$x), error = function(e) c(tokens = NA, cost = NA))
    row <- data.frame(model = model, check = name, result = if (isTRUE(out$ok)) "OK" else "FAILED",
                      seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1),
                      tokens = s[["tokens"]], cost = s[["cost"]], detail = substr(out$detail, 1, 600))
    res <- rbind(res, row)
    write.csv(res, file.path(OUT, "D_provider_test.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    message(sprintf("  %-38s %-7s %5.1f s  %s", name, row$result, row$seconds, if (row$result == "OK") "" else substr(row$detail, 1, 200)))
  }
}
write.csv(res, file.path(OUT, "D_provider_test.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- Summary --------------------------------------------------------------------
wide <- reshape(res[, c("check", "model", "result")], idvar = "check", timevar = "model", direction = "wide")
names(wide) <- sub("^result\\.", "", sub("^result\\.[a-z]+:", "", names(wide)))
cat("\n"); print(wide, row.names = FALSE)
ran <- res[res$result != "skipped", ]
if (nrow(ran)) {
  per_model <- aggregate(cbind(seconds, tokens, cost) ~ model, ran, sum, na.action = na.pass, na.rm = TRUE)
  per_model$passed <- vapply(per_model$model, function(m) sprintf("%d of %d", sum(res$result[res$model == m] == "OK"), length(checks)), "")
  cat("\n"); print(per_model, row.names = FALSE, digits = 3)
}
failed <- res[res$result == "FAILED", c("model", "check", "detail")]
if (nrow(failed)) {
  cat("\nFailed checks, with the message of the provider or of the package:\n")
  for (i in seq_len(nrow(failed))) cat(sprintf("- %s | %s\n    %s\n", failed$model[i], failed$check[i], failed$detail[i]))
} else cat("\nNo failed check.\n")
message("Done. Total cost US$", format(sum(res$cost, na.rm = TRUE), digits = 3), ". Results: ", file.path(OUT, "D_provider_test.csv"))
