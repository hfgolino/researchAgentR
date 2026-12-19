# An agent is a model, instructions and tools; run() executes one episode:
# ask the model, run the tools it asks for, show it the results, repeat,
# until it gives a final answer or a budget runs out.

#' Create an agent
#'
#' An agent bundles a model, a name, instructions and tools. Nothing is sent
#' until you [run()] it.
#'
#' @param name A short name (shown in traces and used when the agent is a tool
#'   of another agent).
#' @param instructions The system prompt: the agent's job, its rules, and what
#'   a good answer looks like.
#' @param model A `"provider:model"` string; see [set_default_model()].
#' @param tools A list of tools from [define_tool()], [builtin_tool()] or the
#'   research tools such as [tool_openalex()].
#' @param description One sentence saying what the agent does (used by
#'   [as_tool()], routers and teams).
#' @param output_schema Optional structure for the final answer: a named list
#'   of argument descriptions (see [arg_string()], [arg_array()],
#'   [arg_object()]). The agent then finishes by calling a `final_answer`
#'   tool whose arguments are checked in R; an invalid answer is sent back to
#'   the model as an error to fix (counted, never silently repaired).
#' @param context How the conversation is trimmed before each model call; see
#'   [ctx_full()] and the other `ctx_*()` strategies.
#' @param max_tokens Maximum output tokens per model call.
#' @param effort Reasoning effort for reasoning models, or `NULL`.
#' @return An object of class `agent`.
#' @examples
#' word_count <- function(text) length(strsplit(text, "\\s+")[[1]])
#' counter <- agent(
#'   name = "counter",
#'   instructions = "Count words with the word_count tool and report the number.",
#'   model = "groq:openai/gpt-oss-20b",
#'   tools = list(define_tool(word_count, "Count the words in a text.",
#'                            args = list(text = arg_string("The text"))))
#' )
#' counter
#' @export
agent <- function(name, instructions, model = default_model("lead"), tools = list(),
                  description = "", output_schema = NULL, context = ctx_full(),
                  max_tokens = 4096, effort = NULL) {
  parse_model(model)
  if (inherits(tools, c("agent_tool", "builtin_tool"))) tools <- list(tools)
  structure(list(
    name = name, instructions = instructions, model = model, tools = tools,
    description = description, output_schema = output_schema, context = context,
    max_tokens = max_tokens, effort = effort
  ), class = "agent")
}

#' @export
print.agent <- function(x, ...) {
  cat("<agent>", x$name, "|", x$model, "\n")
  if (nzchar(x$description)) cat(x$description, "\n")
  cat("Instructions:", .shorten(x$instructions, 160), "\n")
  tn <- vapply(x$tools, `[[`, character(1), "name")
  cat("Tools:", if (length(tn)) paste(tn, collapse = ", ") else "(none)", "\n")
  if (length(x$required_workers)) cat("Required workers:", paste(x$required_workers, collapse = ", "), "\n")
  if (!is.null(x$output_schema)) cat("Final answer: structured (", paste(names(x$output_schema), collapse = ", "), ")\n")
  cat("Context:", x$context$name, "\n")
  invisible(x)
}

#' Set the limits of an episode
#'
#' Every run stops at the first limit reached, and the episode records which
#' one it was. Set budgets before tuning an agent, not after.
#'
#' @param max_steps Maximum number of model calls.
#' @param max_tokens Maximum billed tokens (input, cached input and output
#'   summed over all calls).
#' @param max_cost Maximum cost in US dollars at list price. Token prices
#'   come from [model_registry()]. Provider-side tools such as Groq's
#'   `browser_search` may also charge per call; such fees are counted only
#'   when set with, for example, `options(researchAgentR.builtin_fees =
#'   c(browser_search = 0.005))` (US$ per call, from the provider's current
#'   price list; the number here is only an example).
#' @param max_seconds Maximum wall-clock time.
#' @param max_tool_errors Stop after this many failed tool calls in a row.
#' @param final_call When an agent with an `output_schema` reaches
#'   `max_steps` or `max_tokens`, or is stopped by `max_tool_errors`, allow one
#'   more model call to hand in what it has so far. That call has no tools:
#'   the work done is sent as text and the model replies with the answer as
#'   JSON, which is checked against the schema (and asked for once more if it
#'   does not pass). The episode then stops with `"max_steps_final_answer"`,
#'   `"max_tokens_final_answer"` or `"max_tool_errors_final_answer"` (a
#'   possibly partial answer: check it) instead of stopping with no answer.
#'   Useful for workers of a team.
#' @return An object of class `budget`.
#' @examples
#' budget(max_steps = 6, max_cost = 0.01)
#' @export
budget <- function(max_steps = 10, max_tokens = 60000, max_cost = 0.10, max_seconds = 300,
                   max_tool_errors = 4, final_call = FALSE) {
  structure(list(max_steps = max_steps, max_tokens = max_tokens, max_cost = max_cost,
                 max_seconds = max_seconds, max_tool_errors = max_tool_errors,
                 final_call = final_call),
            class = "budget")
}

#' @export
print.budget <- function(x, ...) {
  cat(sprintf("<budget> %d steps | %s tokens | $%.4f | %d s | %d tool errors in a row%s\n",
              x$max_steps, format(x$max_tokens, big.mark = ","), x$max_cost,
              x$max_seconds, x$max_tool_errors,
              if (isTRUE(x$final_call)) " | final-answer call when out of steps or tokens" else ""))
  invisible(x)
}

#' Run an agent on a task (one episode)
#'
#' The loop: send the conversation to the model; if it asks for tools, run
#' them and add the results; repeat until it gives a final answer or a budget
#' is exhausted. Every step (model call or tool call) is recorded with its
#' tokens, cost and latency.
#'
#' For [team()] with `require_all_workers = TRUE`, the returned episode
#' records `required_workers` and `missing_workers`. While any worker is
#' missing, a final answer is refused, including the optional budget
#' fallback. A run that reaches a limit keeps its stop reason and no answer.
#'
#' @param agent An [agent()].
#' @param task The task, as text.
#' @param budget Limits from [budget()].
#' @param verbose Print each step as it happens?
#' @return An object of class `episode`: the final answer, the stop reason,
#'   every step, and the totals. Print it, pass it to [view_episode()], or
#'   save it with [save_episode()].
#' @examples
#' \dontrun{
#' ep <- run(counter, "How many words are in 'agents use tools in a loop'?")
#' ep
#' ep$answer
#' }
#' @export
run <- function(agent, task, budget = researchAgentR::budget(), verbose = .verbose()) {
  tools <- .agent_tools(agent)
  ep <- .new_episode(agent, task, budget)
  if (length(agent$required_workers)) {
    ep$required_workers <- agent$required_workers
    ep$missing_workers <- agent$required_workers
  }
  messages <- list(list(role = "system", content = .system_prompt(agent)),
                   list(role = "user", content = task))
  # max_seconds also limits each web request of the episode, so a service
  # that stops answering cannot hold the episode far beyond its time budget.
  earlier <- .set_deadline(budget$max_seconds)
  on.exit(.pkg_env$deadline <- earlier, add = TRUE)
  repeat {
    reason <- .over_budget(ep, budget)
    if (!is.null(reason)) {
      # Out of steps or tokens, or stopped by tool errors in a row: with
      # budget(final_call = TRUE) the agent hands in what it has (see .final_call()).
      if (reason %in% c("max_steps", "max_tokens", "max_tool_errors") &&
          !length(ep$missing_workers) && !is.null(agent$output_schema) && isTRUE(budget$final_call)) {
        return(.final_call(agent, ep, messages, tools, reason, verbose))
      }
      return(.finish(ep, messages, reason, verbose = verbose))
    }
    sent <- agent$context$prepare(messages, ep)
    ep <- .record_context(ep, sent, agent$context$name)   # e.g. the cost of a summary
    reply <- tryCatch(
      chat(sent, model = agent$model, tools = tools, max_tokens = agent$max_tokens,
           effort = agent$effort),
      error = function(e) e)
    if (inherits(reply, "error")) {
      if (!.invalid_tool_call(reply)) {
        if (.seconds_left() < 1) return(.finish(ep, messages, "max_seconds", verbose = verbose))   # the request ran out of time
        return(.finish(ep, messages, paste("api_error:", .plain(conditionMessage(reply))), verbose = verbose))
      }
      # The provider rejected a malformed tool call (for example a tool that
      # does not exist): count it as a tool error and let the model retry.
      ep <- .record_invalid_call(ep, reply, verbose)
      messages <- c(messages, list(list(role = "user", content = paste0(
        "Your last reply was rejected: ", .error_line(reply), " Call only these tools: ",
        paste(vapply(tools, `[[`, character(1), "name"), collapse = ", "), ".",
        # gpt-oss models have called tools named "answer" or "json" at this point
        if (length(ep$missing_workers)) paste("", .worker_reminder(ep$missing_workers))
        else if (!is.null(agent$output_schema)) " To give your answer, call the tool named final_answer."))))
      next
    }
    reply$tool_calls <- .clean_tool_calls(reply$tool_calls, tools)
    ep <- .record_model(ep, reply, sent, verbose)
    messages <- c(messages, list(.assistant_message(reply)))
    if (length(reply$tool_calls) == 0) {
      # The same rule covers plain text and JSON sent without a tool call.
      if (length(ep$missing_workers)) {
        messages <- c(messages, list(list(role = "user", content = .worker_reminder(ep$missing_workers))))
        next
      }
      if (is.null(agent$output_schema)) return(.finish(ep, messages, "final_answer", reply$content, verbose = verbose))
      # A structured answer written as JSON text instead of a call to
      # final_answer is accepted when it follows the schema.
      as_call <- .text_as_tool_call(reply$content, "final_answer")
      if (!is.null(as_call)) {
        res <- call_tool(as_call, tools)
        if (!res$is_error) {
          ep <- .record_tool(ep, as_call, res, verbose)
          return(.finish(ep, messages, "final_answer", res$value, verbose = verbose))
        }
      }
      messages <- c(messages, list(list(role = "user", content =
        "Give your final answer by calling the final_answer tool, not as plain text.")))
      next
    }
    # final_answer counts only when called alone: called together with other
    # tools, it was written before their results were known.
    early <- length(reply$tool_calls) > 1
    for (tc in reply$tool_calls) {
      if (tc$name == "final_answer" && length(ep$missing_workers)) {
        res <- .early_final(tc)
        res$output <- paste("Final answer rejected.", .worker_reminder(ep$missing_workers))
      } else if (early && tc$name == "final_answer") {
        res <- .early_final(tc)
      } else {
        res <- call_tool(tc, tools)
      }
      # A worker can finish one assignment and run out of steps on the next.
      # Check each call separately. Participation only needs one valid reply.
      if (tc$name %in% ep$required_workers && !res$is_error) {
        if (.worker_answered(res)) {
          ep$missing_workers <- setdiff(ep$missing_workers, tc$name)
        } else {
          res$is_error <- TRUE
          reason <- if (is.null(res$child)) "no worker episode" else sub_episodes(res$child)$stop_reason
          res$output <- paste0("Worker ", tc$name, " returned no answer (", reason, "). ",
                               "Retry with a narrower task. Do not claim this assignment was completed.")
          if (length(ep$missing_workers)) {
            res$output <- paste(res$output, .worker_reminder(ep$missing_workers))
          }
        }
      }
      res$output <- .note_repeat(res$output, tc, ep)   # loops are a common failure
      ep <- .record_tool(ep, tc, res, verbose)
      messages <- c(messages, list(list(role = "tool", tool_call_id = tc$id, name = tc$name,
                                        content = res$output, is_error = res$is_error)))
      if (tc$name == "final_answer" && !res$is_error) {
        return(.finish(ep, messages, "final_answer", res$value, verbose = verbose))
      }
    }
  }
}

# The tools the model sees: the agent's tools plus final_answer when the
# answer is structured.
.agent_tools <- function(agent) {
  tools <- agent$tools
  if (!is.null(agent$output_schema)) tools <- c(tools, list(.final_answer_tool(agent$output_schema)))
  tools
}

.final_answer_tool <- function(fields) {
  if (!all(vapply(fields, inherits, logical(1), "tool_arg"))) {
    .stop("Describe output_schema fields with arg_string(), arg_array(), arg_object() and similar.")
  }
  structure(list(
    name = "final_answer",
    description = "Submit the final answer. Call this once, when the task is complete.",
    fn = function(...) list(...), args = fields,
    schema = c(list(type = "object"), .fields_schema(fields)),
    strict = .all_required(fields), approval = FALSE, timeout = 10,
    max_output_tokens = 200, cost_per_call = 0, untrusted = FALSE
  ), class = "agent_tool")
}

.system_prompt <- function(agent) {
  finish <- if (is.null(agent$output_schema)) {
    "When the task is complete, reply with the answer as plain text and do not call a tool."
  } else {
    "When the task is complete, call the final_answer tool with arguments that follow its schema."
  }
  paste(agent$instructions,
        # options(researchAgentR.today = "2026-12-01") pins the date, so a run
        # recorded on one day replays from the cache on another.
        paste0("Today's date is ", .opt("today", format(Sys.Date())), "."),
        .untrusted_rule, finish, sep = "\n\n")
}

.assistant_message <- function(reply) {
  list(role = "assistant", content = reply$content, tool_calls = reply$tool_calls,
       reasoning = reply$reasoning, native = reply$native, native_api = reply$native_api)
}

.over_budget <- function(ep, b) {
  t <- .totals(ep)
  if (t$model_calls >= b$max_steps) return("max_steps")
  if (t$tokens >= b$max_tokens) return("max_tokens")
  if (!is.na(t$cost) && t$cost >= b$max_cost) return("max_cost")
  if (t$seconds >= b$max_seconds) return("max_seconds")
  if (.errors_in_a_row(ep) >= b$max_tool_errors) return("max_tool_errors")
  NULL
}

.errors_in_a_row <- function(ep) {
  tools <- Filter(function(s) s$type == "tool", ep$steps)
  n <- 0
  for (s in rev(tools)) if (isTRUE(s$is_error)) n <- n + 1 else break
  n
}

#' Keep the whole conversation (the default context strategy)
#'
#' Sends every message to the model at every step. Simple and lossless, but
#' the context, and the cost of each call, grows with every step. See the
#' other `ctx_*()` strategies for alternatives.
#'
#' @return A context strategy (a list with a `name` and a `prepare` function).
#' @examples
#' ctx_full()
#' @export
ctx_full <- function() {
  structure(list(name = "full", prepare = function(messages, episode) messages),
            class = "context_strategy")
}

#' @export
print.context_strategy <- function(x, ...) {
  cat("<context_strategy>", x$name, "\n")
  invisible(x)
}

# Groq rejects a tool call that does not match the request's tools with HTTP 400
# ("Tool call validation failed", code tool_use_failed); gpt-oss sometimes
# calls a tool named "json" or writes broken arguments. Such errors are the
# model's mistakes, so the loop reports them back instead of stopping.
.invalid_tool_call <- function(e) {
  grepl("tool call validation failed|tool_use_failed|failed to call a function|failed_generation|failed to parse tool call",
        conditionMessage(e), ignore.case = TRUE)
}

.error_line <- function(e) {
  lines <- strsplit(.plain(conditionMessage(e)), "\n")[[1]]
  lines <- trimws(sub("^\\W+", "", lines, perl = TRUE))
  paste(.shorten(lines[nzchar(lines)][-1], 300), collapse = " ")
}

.record_invalid_call <- function(ep, e, verbose, label = "(invalid tool call)") {
  step <- list(step = length(ep$steps) + 1, type = "tool", time = .now(), tool = label,
               arguments = "", latency = 0, cost = 0, is_error = TRUE, truncated = FALSE,
               result = .error_line(e), result_chars = nchar(.error_line(e)),
               child_episode = NA_character_)
  ep$steps[[length(ep$steps) + 1]] <- step
  if (verbose) .print_step(step)
  ep
}

.early_final <- function(tc) {
  list(id = tc$id, name = tc$name, is_error = TRUE, value = NULL, truncated = FALSE, cost = 0,
       latency = 0, output = paste(
         "final_answer was not accepted: it was called in the same turn as other tools,",
         "before their results were known. Read those results, then call final_answer alone."))
}

# Error messages from httr2/cli may carry terminal colour codes; logs keep plain text.
.plain <- function(x) gsub("\033\\[[0-9;]*m", "", x)

# A small model may call the same tool with the same arguments again and
# again. The call still runs, but the result says so, which often breaks the loop.
.note_repeat <- function(output, tc, ep) {
  if (tc$name == "final_answer") return(output)
  same <- Filter(function(s) identical(s$type, "tool") && identical(s$tool, tc$name) &&
                   identical(s$arguments, tc$arguments_raw %||% ""), ep$steps)
  if (!length(same)) return(output)
  paste0(output, "\n[Note: this exact call was already made ", length(same), " time(s) ",
         "(first at step ", same[[1]]$step, ") and gave this same result. ",
         "Use it, change the arguments, or finish.]")
}

# Out of steps or tokens, or stopped by tool errors in a row, with a
# structured answer due: one more model call to hand in what the agent has
# found. Small models often keep searching; a partial, structured answer
# (marked in the stop reason) is more useful to a lead agent, and to a
# researcher, than nothing.
#
# The call offers NO tools and is a new, short conversation: the model is
# asked to write the answer of an assistant that ran out of budget, from that
# assistant's instructions and a log of its work (task, tool calls, results),
# as one JSON object. The object is checked against the schema like any call
# to final_answer. Why not ask the agent itself for a call to final_answer,
# forced with the provider's tool choice? That was the first design. In live
# runs on Groq with gpt-oss models (November 2026) the model called another
# tool or none, the provider rejected a correct call (it read the tool name as
# "final_answer<|channel|>commentary"), or the reply came back empty with 800
# output tokens billed. Three more lessons from live runs are in the code
# below: little reasoning is asked for, an attempt to call a tool is answered
# and tried again, and the model is told to report what the log supports
# (told to "leave out what was not checked", a scout returned an empty list).
# Every failure is recorded as a step, so the trajectory shows it.
.final_call <- function(agent, ep, messages, tools, reason, verbose, attempts = 3) {
  prepared <- agent$context$prepare(messages, ep)
  ep <- .record_context(ep, prepared, agent$context$name)   # e.g. the cost of a summary
  msgs <- .final_request(agent, prepared)
  ask <- msgs[[2]]$content
  # Writing down what was found needs little reasoning: a small model once
  # spent all 4,096 output tokens on reasoning and returned nothing.
  effort <- agent$effort %||% .light_effort(agent$model)
  max_tokens <- agent$max_tokens
  for (k in seq_len(attempts)) {
    reply <- tryCatch(chat(msgs, model = agent$model, max_tokens = max_tokens, effort = effort),
                      error = function(e) e)
    if (inherits(reply, "error")) {
      ep <- .record_invalid_call(ep, reply, verbose, label = "(final call failed)")
      # A model that has called tools all episode may try once more, and the
      # provider refuses ("Tool choice is none, but model called a tool"):
      # say so and ask again. Any other error (network, account) ends it.
      if (!.tool_call_refused(reply)) break
      problem <- "you tried to call a tool, and no tool exists in this conversation."
    } else {
      ep <- .record_model(ep, reply, msgs, verbose)
      answer <- .text_as_tool_call(reply$content, "final_answer")
      res <- if (!is.null(answer)) call_tool(answer, tools)     # the schema check
      if (!is.null(res)) ep <- .record_tool(ep, answer, res, verbose)
      if (!is.null(res) && !res$is_error) {
        messages <- c(messages, list(
          list(role = "user", content = "[Final-answer call: the work above was sent as a log, without tools.]"),
          list(role = "assistant", content = reply$content)))
        return(.finish(ep, messages, paste0(reason, "_final_answer"), res$value, verbose = verbose))
      }
      problem <- if (is.null(res)) "it held no JSON object." else res$output
      if (identical(reply$stop_reason, "length")) max_tokens <- 2 * agent$max_tokens   # cut off: more room
    }
    # Ask again, saying what was wrong. (One user message, rewritten: an
    # empty reply cannot be sent back as an assistant message.)
    msgs[[2]]$content <- paste0(ask, "\n\nYour previous reply was not accepted: ", problem,
                                "\nReply again with ONE JSON object that follows the schema, as plain text.")
  }
  .finish(ep, messages, reason, verbose = verbose)
}

# The request of the final-answer call: a system message that sets the job
# (write the answer from a log; no tools), then one message with the agent's
# instructions, the log of its work, what is asked, and the schema.
.final_request <- function(agent, prepared) {
  log <- .transcript(Filter(function(m) !identical(m$role, "system"), prepared), max_tool_tokens = NULL)
  system <- paste(
    paste("You finish the work of a research assistant that ran out of budget. You receive the",
          "instructions it worked under and a log of its work: the task, each tool call and each",
          "result. Write its final answer from the log. No tools exist in this conversation:",
          "reply with text only and never try to call a tool."),
    paste0("Today's date is ", .opt("today", format(Sys.Date())), "."),
    .untrusted_rule, sep = "\n\n")
  user <- paste0(
    "The assistant's instructions:\n<instructions>\n", agent$instructions, "\n</instructions>\n\n",
    "The log of its work:\n<log>\n", log, "\n</log>\n\n",
    "Write the final answer now. Report every item that the tool results in the log support, ",
    "also where the assistant did not finish checking it, and add nothing that is not in the log. ",
    "A partial answer is worth more than an empty one: when the log supports an item but not one ",
    "of its fields, keep the item, leave the field out if it is optional, and write \"not stated\" ",
    "in it if it is a required text field. Leave out only an item that no tool result supports. ",
    "If the log holds nothing that answers the task, return empty lists.\n\n",
    "Reply with ONE JSON object and nothing else. It must follow this JSON Schema:\n",
    .to_json(.final_answer_tool(agent$output_schema)$schema))
  list(list(role = "system", content = system), list(role = "user", content = user))
}

# Did the provider refuse a reply because the model tried to call a tool
# where none can be called (or called one wrongly)?
.tool_call_refused <- function(e) {
  .invalid_tool_call(e) ||
    grepl("called a tool|tool choice is none|did not call a tool|could not be parsed",
          conditionMessage(e), ignore.case = TRUE)
}

# A final answer written as JSON text in a reply instead of a tool call: the
# text from its first "{" to its last "}", as a tool call, or NULL when that
# is not one JSON object. call_tool() then checks it against the schema.
.text_as_tool_call <- function(text, name) {
  text <- paste(text %||% "", collapse = "\n")
  found <- regmatches(text, regexpr("(?s)\\{.*\\}", text, perl = TRUE))
  if (!length(found)) return(NULL)
  args <- tryCatch(jsonlite::fromJSON(found, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(args) || is.null(names(args))) return(NULL)
  list(id = "text", name = name, arguments = args, arguments_raw = found)
}

# gpt-oss sometimes prefixes a tool name with its namespace
# ("functions.final_answer") or leaves a marker of its output format after it
# ("final_answer<|channel|>commentary"). Such a name that matches a tool once
# cleaned is that tool. (Some providers reject these names before R sees them.)
.clean_tool_calls <- function(calls, tools) {
  known <- vapply(tools, `[[`, character(1), "name")
  lapply(calls, function(tc) {
    if (!is.null(tc$name) && !tc$name %in% known) {
      bare <- sub("^(functions|tools)[.:]+", "", sub("<\\|.*$", "", tc$name))
      if (bare %in% known) tc$name <- bare
    }
    tc
  })
}
