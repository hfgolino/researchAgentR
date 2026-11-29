# Activity 08c. Three reviewers and three calculations
# AI Horizons | LLM Agents for Research Using R | November 2026
# Allow five minutes with the saved responses. The optional rerun uses local Ollama.
# Inspired by Patiño et al., Scaling Swarms to Thousands of Agents (2026).
# https://huggingfaceswarms-scaling-swarms.hf.space/
#
# Read the six saved answers first. A second part lets you repeat the comparison
# with Ollama running qwen3:4b on this computer. No hosted requests are needed.
library(researchAgentR)

records <- c(A = "A: 6 prompts per day for 14 days. The draft reports 840.",
             B = "B: 12 classes with 8 students each. The draft reports 86.",
             C = "C: 15 people answered 4 items each. The draft reports 75.")
correct <- c(A = 84L, B = 96L, C = 60L)
score_reviews <- function(answers) {
  # Require exactly the requested format. A malformed answer stays in the denominator.
  parts <- regmatches(trimws(answers), regexec("^([ABC])=([0-9]+)$", trimws(answers)))
  vapply(parts, function(p) {
    if (length(p) != 3L || as.numeric(p[3]) != correct[[p[2]]]) return(NA_character_)
    p[2]
  }, character(1), USE.NAMES = FALSE)
}
coverage <- function(rows) {
  do.call(rbind, lapply(split(rows, rows$assignment), function(x) {
    valid <- na.omit(score_reviews(x$answer))
    labels <- sub("=.*", "", x$answer)
    labels <- labels[labels %in% names(correct)]
    data.frame(reviews = nrow(x), records_chosen = length(unique(labels)),
               repeated_choices = sum(duplicated(labels)), correct = length(valid),
               distinct_correct = length(unique(valid)), tokens = sum(x$tokens))
  }))
}
run_reviews <- function() {
  old <- use_cache("off")
  on.exit(use_cache(old), add = TRUE)
  schema <- list(type = "object", properties = list(
    record = list(type = "string", enum = list("A", "B", "C")),
    value = list(type = "integer")), required = list("record", "value"))
  task <- paste(unname(records), collapse = "\n")
  choices <- c(rep("Pick any one record.", 3L), paste("Check only record", names(records)))
  # Six independent calls, in order on one laptop. The schema controls the
  # shape of the answer. It does not provide the right number.
  check_one <- function(instruction) {
    reply <- chat(paste(task, instruction, sep = "\n"),
      system = "Check one arithmetic claim. Return its record letter and the corrected number.",
      model = "ollama:qwen3:4b", effort = "none", max_tokens = 80L, output_schema = schema)
    parsed <- tryCatch(jsonlite::fromJSON(reply$content), error = function(e) NULL)
    answer <- if (length(parsed$record) == 1 && length(parsed$value) == 1)
      paste0(parsed$record, "=", parsed$value) else ""
    data.frame(instruction, answer, raw = reply$content, stop_reason = reply$stop_reason,
               tokens = reply$usage$input + reply$usage$output)
  }
  rows <- do.call(rbind, lapply(choices, check_one))
  data.frame(assignment = rep(c("Free choice", "Assigned records"), each = 3L),
             reviewer = rep(1:3, 2), rows)
}
# An installed copy ships the six responses alongside the activity. From the
# package checkout use the file in inst/extdata. Set the flag for new runs.
if (identical(Sys.getenv("RUN_LOCAL_SWARM"), "1")) {
  reviews <- run_reviews()
} else {
  candidates <- c("researchAgentR/inst/extdata/swarm_review_trials.csv",
                  "inst/extdata/swarm_review_trials.csv",
                  system.file("extdata", "swarm_review_trials.csv", package = "researchAgentR"))
  saved <- candidates[nzchar(candidates) & file.exists(candidates)][1]
  if (is.na(saved)) stop("Install the updated package or run from the workshop or package folder.")
  reviews <- read.csv(saved)
}
print(reviews)
print(coverage(reviews))
# Predict which arm will change if record B is correct as written. What should
# count as a successful review then? Keep accuracy and duplicate work separate.

# Verify the arithmetic directly when preparing the answer key.
r_check <- c(A = 6L * 14L, B = 12L * 8L, C = 15L * 4L)
draft <- c(A = 840L, B = 86L, C = 75L)
print(data.frame(draft, r_check, needs_correction = draft != r_check))
stopifnot(identical(correct, r_check))

# A shared assignment board for a lead and reviewers running in one R session.
# The board lasts as long as these tools do. A new board starts empty.
# For parallel workers in separate processes, coordinate assignments in the
# parent before calling fan_out(). Each worker would otherwise get its own copy.
review_board <- function(ids) {
  stopifnot(length(ids) > 0, !anyDuplicated(ids), all(nzchar(ids)))
  owners <- setNames(rep("", length(ids)), ids)
  claim_record <- function(record, reviewer) {
    if (!(record %in% ids) || !nzchar(trimws(reviewer))) stop("Choose a listed record and a reviewer name.")
    if (!nzchar(owners[[record]])) owners[[record]] <<- reviewer
    list(record = record, owner = owners[[record]], assigned_to_you = owners[[record]] == reviewer)
  }
  list_records <- function() data.frame(record = ids, owner = unname(owners))
  list(define_tool(claim_record, "Claim one unassigned record or learn who already claimed it.",
         args = list(record = arg_enum("Record ID", values = ids), reviewer = arg_string("Reviewer name"))),
       define_tool(list_records, "List the records and their current reviewers."))
}
board <- review_board(names(records))
first <- call_tool("claim_record", board, list(record = "A", reviewer = "Maya"))$value
second <- call_tool("claim_record", board, list(record = "A", reviewer = "Luis"))$value
print(first)
print(second)
print(call_tool("list_records", board, list())$value)
stopifnot(isTRUE(first$assigned_to_you), identical(second$assigned_to_you, FALSE),
          identical(second$owner, "Maya"))
# Give these same tool objects to two agent(..., tools = board) calls in the
# same R session. Tracking who owns A still leaves the calculation to verify.
