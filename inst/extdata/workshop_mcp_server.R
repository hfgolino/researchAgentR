# Minimal stdio MCP server for the workshop. Rscript starts this second R process.
# Standard output carries one JSON-RPC message per line.
library(jsonlite)
input <- file("stdin", open = "r")
empty <- setNames(list(), character())
integer_arg <- list(type = "integer", minimum = 1)
tool <- list(name = "planned_prompts", description = "Count scheduled prompts per participant.",
  inputSchema = list(type = "object", properties = list(days = integer_arg, per_day = integer_arg),
                     required = list("days", "per_day"), additionalProperties = FALSE))
version <- "2025-11-25"
ready <- FALSE
send <- function(body) {
  cat(toJSON(c(list(jsonrpc = "2.0", id = msg$id), body), auto_unbox = TRUE, null = "null"), "\n", sep = "")
  flush(stdout())
}
positive_integer <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x == floor(x)
}
repeat {
  line <- readLines(input, n = 1, warn = FALSE)
  if (!length(line)) break
  msg <- fromJSON(line, simplifyVector = FALSE)
  if (identical(msg$method, "notifications/initialized")) ready <- TRUE
  if (is.null(msg$id)) next
  if (identical(msg$method, "server/discover")) {
    ready <- TRUE
    send(list(result = list(resultType = "complete", supportedVersions = list("2026-07-28"),
      capabilities = list(tools = empty), `_meta` = list(
        `io.modelcontextprotocol/serverInfo` = list(name = "workshop-schedule", version = "1.0")))))
  } else if (identical(msg$method, "initialize")) {
    send(list(result = list(protocolVersion = version, capabilities = list(tools = empty),
                            serverInfo = list(name = "workshop-schedule", version = "1.0"))))
  } else if (ready && identical(msg$method, "tools/list")) {
    send(list(result = list(tools = list(tool))))
  } else if (ready && identical(msg$method, "tools/call")) {
    args <- msg$params$arguments
    ok <- identical(msg$params$name, tool$name) &&
      setequal(names(args), c("days", "per_day")) &&
      positive_integer(args$days) && positive_integer(args$per_day)
    answer <- if (ok) sprintf("%g scheduled prompts per participant.", args$days * args$per_day) else
      "Expected planned_prompts with two positive integers, days and per_day."
    send(list(result = list(content = list(list(type = "text", text = answer)), isError = !ok)))
  } else {
    send(list(error = list(code = -32601L, message = "Unknown or unavailable method.")))
  }
}
close(input)
