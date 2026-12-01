# LLM Agents for Research Using R | Figures for the live experiments
# Reads the two result files written by "Workshop_live_experiments.R"
# and by "Workshop_scouts_on_two_models.R" (folder live_experiments) and writes
# the figures to the folder "figures". Intervals are 95%: exact binomial for
# proportions, percentile bootstrap (2,000 resamples) for means.
# No model is called here.
library(ggplot2)
navy <- "#153E57"; teal <- "#00766F"; orange <- "#C8551B"; grey <- "#9AA7AD"
theme_set(theme_minimal(base_size = 15) +
  theme(plot.title = element_text(face = "bold", colour = navy), panel.grid.minor = element_blank(),
        legend.position = "bottom", strip.text = element_text(face = "bold", colour = navy)))
dir.create("figures", showWarnings = FALSE)
a <- read.csv("live_experiments/A_context_live.csv", encoding = "UTF-8")
b <- read.csv("live_experiments/B_one_or_several.csv", encoding = "UTF-8")

# ---- A. Context strategies: what a real model answered ----------------------
lv <- c("Full history", "Notes + last turn", "Window: last 3 turns", "Window: last turn")
a$strategy <- factor(a$strategy, levels = rev(lv))
a$outcome <- factor(a$outcome, levels = c("wrong value", "not found", "correct"),
                    labels = c("A wrong number", "“NOT FOUND”", "Correct number"))
counts <- as.data.frame(table(strategy = a$strategy, outcome = a$outcome))
ci <- do.call(rbind, lapply(lv, function(s) {
  k <- sum(a$strategy == s & a$outcome == "Correct number"); n <- sum(a$strategy == s)
  data.frame(strategy = s, label = sprintf("correct %d of %d  (95%% CI %.0f to %.0f%%)", k, n,
             100 * binom.test(k, n)$conf.int[1], 100 * binom.test(k, n)$conf.int[2]))
}))
print(table(a$strategy, a$outcome)); print(ci)
print(table(evidence_in_request = a$in_request, a$outcome))
p_a <- ggplot(counts, aes(y = strategy, x = Freq, fill = outcome)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = ifelse(Freq > 0, Freq, "")), position = position_stack(vjust = 0.5), colour = "white", size = 5.5, fontface = "bold") +
  geom_text(data = ci, aes(y = strategy, x = 62, label = label), inherit.aes = FALSE, hjust = 0, size = 4.6, colour = navy) +
  scale_fill_manual(values = c("A wrong number" = "#8B1E1E", "“NOT FOUND”" = orange, "Correct number" = teal), drop = FALSE,
                    guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 60, 20)) +
  labs(x = "Conversations (of 60)", y = NULL, fill = "The model answered",
       title = "The same 60 conversations, four ways to prepare the request",
       subtitle = "gpt-oss-20b on Groq, November 27, 2026. Graded in code against the known sample size.")
ggsave("figures/live_context.png", p_a, width = 12, height = 4.4, dpi = 200, bg = "white")

# ---- B. One agent or several, as the job grows -----------------------------
dl <- c("One agent, reads in batches", "One call, everything in the prompt", "Parallel workers", "Parallel workers, small model")
b$design <- factor(b$design, levels = dl)
pal <- setNames(c(orange, navy, teal, "#6FB7AE"), dl)
m <- aggregate(cbind(recall, precision, seconds, cost, tokens) ~ design + n_cards, b, mean)
print(m, digits = 3)
reps <- max(table(b$design, b$n_cards)); set.seed(1)
# 95% interval for the mean recall: percentile bootstrap over the runs (needs 10 runs or more)
ci <- do.call(rbind, lapply(split(b, list(b$design, b$n_cards)), function(d) {
  x <- d$recall[!is.na(d$recall)]
  q <- if (length(x) >= 10) quantile(replicate(2000, mean(sample(x, replace = TRUE))), c(.025, .975)) else c(NA, NA)
  data.frame(design = d$design[1], n_cards = d$n_cards[1], recall = mean(x), lo = q[1], hi = q[2])
}))
print(ci, digits = 3)
p_recall <- ggplot(b, aes(x = n_cards, y = recall, colour = design)) +
  geom_point(size = if (reps > 10) 1.2 else 2.6, alpha = if (reps > 10) 0.15 else 0.55,
             position = position_jitter(width = if (reps > 10) 6 else 0, height = 0)) +
  geom_ribbon(data = ci[!is.na(ci$lo), ], aes(ymin = lo, ymax = hi, fill = design), alpha = 0.2, colour = NA, show.legend = FALSE) +
  scale_fill_manual(values = pal) +
  geom_line(data = m, linewidth = 1.3) + geom_point(data = m, size = 3.6, shape = 18) +
  scale_colour_manual(values = pal) +
  scale_x_continuous(breaks = c(20, 80, 240, 480)) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1.02), breaks = seq(0, 1, .25)) +
  labs(x = "Study cards to screen", y = "Eligible cards found (recall)", colour = NULL,
       title = "How many of the eligible cards did each design find?",
       subtitle = sprintf("Dots: %d runs per size, each with new cards. Lines: means%s. gpt-oss-120b, small model gpt-oss-20b.",
                          reps, if (reps >= 10) ", bands: 95% bootstrap intervals" else "")) +
  guides(colour = guide_legend(nrow = 2), fill = "none")
ggsave("figures/live_scale_recall.png", p_recall, width = 12, height = 4.8, dpi = 200, bg = "white")

boot_mean <- function(x) { x <- x[!is.na(x)]; q <- quantile(replicate(2000, mean(sample(x, replace = TRUE))), c(.025, .975)); c(mean = mean(x), lo = q[[1]], hi = q[[2]]) }
by_cell <- function(d, col, by) do.call(rbind, lapply(split(d, d[by], drop = TRUE), function(x) cbind(x[1, by, drop = FALSE], t(boot_mean(x[[col]])))))
long <- rbind(cbind(by_cell(b, "seconds", c("design", "n_cards")), what = "Seconds until the answer"),
              cbind(transform(by_cell(transform(b, cents = 100 * cost), "cents", c("design", "n_cards"))), what = "Cost per run (US cents)"))
long$what <- factor(long$what, levels = c("Seconds until the answer", "Cost per run (US cents)"))
p_cost <- ggplot(long, aes(x = n_cards, y = mean, colour = design, fill = design)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 1.2) + geom_point(size = 2.6) +
  facet_wrap(~what, scales = "free_y") +
  scale_colour_manual(values = pal) + scale_fill_manual(values = pal) + scale_x_continuous(breaks = c(20, 80, 240, 480)) +
  labs(x = "Study cards to screen", y = NULL, colour = NULL, title = sprintf("Time and cost of the same runs (means of %d, with 95%% intervals)", reps)) +
  guides(colour = guide_legend(nrow = 2), fill = "none")
ggsave("figures/live_scale_time_cost.png", p_cost, width = 12, height = 4.6, dpi = 200, bg = "white")

# ---- B, continued: perfect lists, and how far the single agent read ----------
binom_ci <- function(k, n) { ci <- binom.test(k, n)$conf.int; c(rate = k / n, lo = ci[1], hi = ci[2]) }
ex <- do.call(rbind, lapply(split(b, list(b$design, b$n_cards)), function(d) data.frame(design = d$design[1], n_cards = d$n_cards[1], t(binom_ci(sum(d$exact == 1, na.rm = TRUE), nrow(d))))))
print(ex, digits = 3)
p_exact <- ggplot(ex, aes(x = n_cards, y = rate, colour = design, fill = design)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, colour = NA, show.legend = FALSE) +
  geom_line(linewidth = 1.3) + geom_point(size = 3) +
  scale_colour_manual(values = pal) + scale_fill_manual(values = pal) +
  scale_x_continuous(breaks = c(20, 80, 240, 480)) + scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1)) +
  labs(x = "Study cards to screen", y = "Runs with a perfect list", colour = NULL,
       title = "How often was the whole list right?",
       subtitle = sprintf("Every eligible card and no other. %d runs per point, exact 95%% intervals.", reps)) +
  guides(colour = guide_legend(nrow = 2), fill = "none")
ggsave("figures/live_scale_exact.png", p_exact, width = 12, height = 4.8, dpi = 200, bg = "white")

one <- b[b$design == "One agent, reads in batches" & !is.na(b$batches_read) & b$n_cards > 20, ]
one$panel <- factor(sprintf("%d cards: %d batches to read", one$n_cards, one$n_cards / 20), levels = sprintf("%d cards: %d batches to read", c(80, 240, 480), c(4, 12, 24)))
need <- unique(data.frame(panel = one$panel, need = one$n_cards / 20))
p_batches <- ggplot(one, aes(x = batches_read)) +
  geom_histogram(binwidth = 1, fill = orange, colour = "white") +
  geom_vline(data = need, aes(xintercept = need), linetype = "dashed", colour = navy, linewidth = 0.8) +
  geom_text(data = need, aes(x = need, y = Inf, label = "all batches", hjust = ifelse(need < 20, -0.08, 1.08)), vjust = 1.6, colour = navy, size = 4.2) +
  facet_wrap(~panel, scales = "free_y") + scale_x_continuous(limits = c(0, 25.5), breaks = seq(0, 24, 4)) +
  labs(x = "Different batches the agent asked for before it answered", y = "Runs",
       title = "The single agent: how far did it read?",
       subtitle = "Runs 4 to 100. A request beyond the last batch also counts, so 5 can appear where there are 4.")
ggsave("figures/live_scale_batches.png", p_batches, width = 12, height = 4.2, dpi = 200, bg = "white")

# ---- C. Four context strategies on two models -------------------------------
sc <- read.csv("live_experiments/C_scouts_two_models.csv", encoding = "UTF-8")
sc <- sc[!is.na(sc$verified), ]
sc$model <- factor(sub("groq:openai/", "", sc$model), levels = c("gpt-oss-20b", "gpt-oss-120b"))
sl <- c(full = "Full history", compact = "Compact: summarize old turns", notes = "Notes + last two turns", window = "Window: last two turns")
sc$strategy <- factor(sl[sc$strategy], levels = rev(sl))
mpal <- c("gpt-oss-20b" = "#6FB7AE", "gpt-oss-120b" = navy)
ok <- do.call(rbind, lapply(split(sc, list(sc$strategy, sc$model)), function(d) data.frame(strategy = d$strategy[1], model = d$model[1], n = nrow(d), t(binom_ci(sum(d$verified), nrow(d))))))
print(ok, digits = 3)
dodge <- position_dodge(width = 0.55)
p_sc_ok <- ggplot(ok, aes(x = rate, y = strategy, colour = model)) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.18, linewidth = 1, position = dodge) +
  geom_point(size = 4, position = dodge) +
  geom_text(aes(label = sprintf("%d of %d", round(rate * n), n), x = pmin(hi + 0.02, 1.02)), hjust = 0, size = 4.6, position = dodge, show.legend = FALSE) +
  scale_colour_manual(values = mpal, guide = guide_legend(reverse = TRUE)) +
  scale_x_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1.17), breaks = seq(0, 1, .25)) +
  labs(x = "Runs in which all three DOIs were found", y = NULL, colour = NULL,
       title = "Did the scout find all three papers?",
       subtitle = sprintf("%d live runs per strategy and model, exact 95%% intervals. November 27, 2026.", max(ok$n))) +
  theme(panel.grid.major.y = element_blank())
ggsave("figures/scouts_success.png", p_sc_ok, width = 10, height = 4.6, dpi = 200, bg = "white")

tok <- rbind(cbind(by_cell(sc, "tokens", c("strategy", "model")), what = "Tokens billed for the whole run"),
             cbind(by_cell(sc, "peak_context", c("strategy", "model")), what = "Largest single request (tokens)"))
tok$what <- factor(tok$what, levels = c("Tokens billed for the whole run", "Largest single request (tokens)"))
raw <- rbind(data.frame(sc[, c("strategy", "model")], value = sc$tokens, what = "Tokens billed for the whole run"),
             data.frame(sc[, c("strategy", "model")], value = sc$peak_context, what = "Largest single request (tokens)"))
raw$what <- factor(raw$what, levels = levels(tok$what))
print(tok, digits = 4)
p_sc_tok <- ggplot(tok, aes(x = mean, y = strategy, colour = model)) +
  geom_point(data = raw, aes(x = value), alpha = 0.3, size = 1.6, position = position_jitterdodge(jitter.height = 0.08, jitter.width = 0, dodge.width = 0.55)) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.18, linewidth = 1, position = dodge) +
  geom_point(size = 3.6, shape = 18, position = dodge) +
  facet_wrap(~what, scales = "free_x") +
  scale_colour_manual(values = mpal, guide = guide_legend(reverse = TRUE)) + scale_x_continuous(labels = scales::comma, limits = c(0, NA)) +
  labs(x = NULL, y = NULL, colour = NULL, title = "What each strategy cost, and how large its requests were",
       subtitle = "Small dots: single runs. Diamonds: means with 95% bootstrap intervals.") +
  theme(panel.grid.major.y = element_blank())
ggsave("figures/scouts_tokens.png", p_sc_tok, width = 12, height = 4.8, dpi = 200, bg = "white")

# ---- D. Manuscript review: planted errors found by each reviewer --------------
# Counts from the live logs of November 22 and 23, 2026 (Activity 08, steps 7 to 10).
rv <- data.frame(
  reviewer = c("Checks in code (R, no model)", "Checks + one model pass", rep("Single agent reviewer", 3), rep("Lead with workers", 5)),
  found = c(4, 5, 4, 3, 3, 2, 1, 0, 3, 3))
rv$reviewer <- factor(rv$reviewer, levels = rev(unique(rv$reviewer)))
rv$kind <- ifelse(grepl("code|Checks", rv$reviewer), "Uses the R checks", "Agents only")
p_review <- ggplot(rv, aes(x = found, y = reviewer, colour = kind)) +
  geom_vline(xintercept = 6, linetype = "dashed", colour = "grey55") +
  geom_point(size = 5.5, alpha = 0.75, position = position_jitter(width = 0, height = 0.13, seed = 3)) +
  scale_colour_manual(values = c("Uses the R checks" = teal, "Agents only" = orange)) +
  scale_x_continuous(breaks = 0:6, limits = c(-0.2, 6.2)) +
  labs(x = "Planted errors found (of 6)", y = NULL, colour = NULL,
       title = "One manuscript, six planted errors",
       subtitle = "Each dot is one attempt. The code checks give the same result every time.") +
  theme(panel.grid.major.y = element_blank())
ggsave("figures/review_found.png", p_review, width = 10, height = 4.4, dpi = 200, bg = "white")

# ==============================================================================
# E. The same three experiments on five more models (November 28, 2026)
# ==============================================================================
# Written by "Workshop_experiments_on_more_models.R". The gpt-oss results above
# are added so that all seven models can be read side by side.
if (file.exists("live_experiments/B_scale_models.csv")) {
  short <- function(m) sub("^.*[:/]", "", m)
  MODEL_ORDER <- c("gpt-oss-20b", "gpt-oss-120b", "qwen3.8-27b", "gpt-6-luna", "gpt-6.2-sol", "claude-haiku-5-5", "claude-sonnet-5-5")
  as_model <- function(m) factor(short(m), levels = MODEL_ORDER)
  grey <- "#9AA5AD"

  # ---- E1. Context: what each model answered, with and without the card in view
  am <- read.csv("live_experiments/A_context_models.csv", encoding = "UTF-8")
  a0 <- read.csv("live_experiments/A_context_live.csv", encoding = "UTF-8"); a0$model <- "groq:openai/gpt-oss-20b"
  ctx <- rbind(am[, c("model", "strategy", "in_request", "outcome", "answer")], a0[, c("model", "strategy", "in_request", "outcome", "answer")])
  # No reply held a number other than the right one (checked below), so "wrong value"
  # here means: the model wrote that it would read the card, wrote a tool call as
  # text, or returned nothing usable.
  stopifnot(!any(ctx$outcome == "wrong value" & grepl("^[0-9, .]+$", trimws(ctx$answer))))
  ctx$what <- factor(c(correct = "Correct", "not found" = "Said NOT FOUND", "wrong value" = "Tried to read the card,\nor no usable answer")[ctx$outcome],
                     levels = c("Correct", "Said NOT FOUND", "Tried to read the card,\nor no usable answer"))
  ctx$model <- droplevels(as_model(ctx$model))
  ctx$panel <- factor(ifelse(ctx$in_request, "The card (or a note about it) was in the request", "The card was not in the request"),
                      levels = c("The card (or a note about it) was in the request", "The card was not in the request"))
  ctx$strategy <- factor(ctx$strategy, levels = rev(lv))
  cnt <- as.data.frame(table(model = ctx$model, strategy = ctx$strategy, what = ctx$what))
  right <- aggregate(Freq ~ model + strategy, cnt[cnt$what == "Correct", ], sum)
  right$label <- sprintf("%d of 60 correct", right$Freq)
  print(reshape(cnt, idvar = c("model", "strategy"), timevar = "what", direction = "wide"), row.names = FALSE)
  wpal <- c("Correct" = teal, "Said NOT FOUND" = orange, "Tried to read the card,\nor no usable answer" = navy)
  p_mctx <- ggplot(cnt, aes(y = strategy, x = Freq, fill = what)) +
    geom_col(width = 0.66) +
    geom_text(aes(label = ifelse(Freq > 3, Freq, "")), position = position_stack(vjust = 0.5), colour = "white", size = 4, fontface = "bold") +
    geom_text(data = right, aes(y = strategy, x = 62, label = label), inherit.aes = FALSE, hjust = 0, size = 3.9, colour = navy) +
    facet_wrap(~model, ncol = 4) +
    scale_fill_manual(values = wpal, guide = guide_legend(reverse = TRUE)) +
    scale_x_continuous(limits = c(0, 104), breaks = c(0, 20, 40, 60)) +
    labs(x = "Conversations (of 60)", y = NULL, fill = "The model") +
    theme(legend.position = c(0.885, 0.2), legend.direction = "vertical", legend.key.height = unit(1.9, "lines"), panel.grid.major.y = element_blank())
  ggsave("figures/models_context.png", p_mctx, width = 13, height = 4.7, dpi = 200, bg = "white")

  # ---- E2. Screening: perfect lists by size, design and model
  bm <- read.csv("live_experiments/B_scale_models.csv", encoding = "UTF-8")
  b0 <- read.csv("live_experiments/B_one_or_several.csv", encoding = "UTF-8")
  b0$model <- ifelse(grepl("small model", b0$design), "groq:openai/gpt-oss-20b", "groq:openai/gpt-oss-120b")
  b0$design <- sub(", small model", "", b0$design); b0$batches_valid <- NA
  keep <- c("model", "n_cards", "rep", "design", "exact", "recall", "precision", "cost", "seconds", "tokens", "batches_read", "batches_valid")
  ball <- rbind(bm[, keep], b0[, keep]); ball$model <- as_model(ball$model)
  dpal <- c("One call, everything in the prompt" = navy, "One agent, reads in batches" = orange, "Parallel workers" = teal)
  ball$design <- factor(ball$design, levels = names(dpal))
  exm <- do.call(rbind, lapply(split(ball, list(ball$model, ball$design, ball$n_cards), drop = TRUE), function(d)
    data.frame(model = d$model[1], design = d$design[1], n_cards = d$n_cards[1], runs = nrow(d), t(binom_ci(sum(d$exact == 1, na.rm = TRUE), nrow(d))))))
  print(reshape(transform(exm, cell = sprintf("%d/%d", round(rate * runs), runs))[, c("model", "design", "n_cards", "cell")],
                idvar = c("model", "design"), timevar = "n_cards", direction = "wide"), row.names = FALSE)
  runs_lab <- aggregate(runs ~ model, exm, max); runs_lab$lab <- sprintf("%s (%d runs)", runs_lab$model, runs_lab$runs)
  exm$panel <- factor(runs_lab$lab[match(exm$model, runs_lab$model)], levels = runs_lab$lab[order(runs_lab$model)])
  p_mex <- ggplot(exm, aes(x = n_cards, y = rate, colour = design, fill = design)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
    geom_line(linewidth = 1.1) + geom_point(size = 2.4) +
    facet_wrap(~panel, nrow = 2) +
    scale_colour_manual(values = dpal) + scale_fill_manual(values = dpal) +
    scale_x_continuous(breaks = c(20, 80, 240, 480)) + scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1)) +
    labs(x = "Study cards to screen", y = "Runs with a perfect list", colour = NULL,
         title = "The screening job on seven models: how often was the whole list right?",
         subtitle = "Every eligible card and no other. Bands: exact 95% intervals. gpt-oss-20b was run as workers only.") +
    guides(fill = "none") + theme(legend.position = c(0.88, 0.2), legend.direction = "vertical", axis.text.x = element_text(size = 10))
  ggsave("figures/models_scale_exact.png", p_mex, width = 12.5, height = 6, dpi = 200, bg = "white")

  # ---- E3. The single agent: how many batches did each model read?
  one <- ball[ball$design == "One agent, reads in batches" & ball$n_cards %in% c(240, 480) & !is.na(ball$batches_read), ]
  one$needed <- one$n_cards / 20
  # New runs: different existing batches asked for. gpt-oss-120b: different requests, capped at the number of batches
  # (its file counted a request for a batch that does not exist as well).
  one$read <- ifelse(is.na(one$batches_valid), pmin(one$batches_read, one$needed), one$batches_valid)
  one$panel <- factor(sprintf("%d cards: %d batches to read", one$n_cards, one$needed), levels = sprintf("%d cards: %d batches to read", c(240, 480), c(12, 24)))
  print(aggregate(read ~ model + n_cards, one, function(v) sprintf("median %g, range %g to %g, all in %d of %d", median(v), min(v), max(v), sum(v >= max(v[1], 0) & v == max(one$needed[one$n_cards == one$n_cards[1]])), length(v))))
  print(aggregate(cbind(all = read >= needed) ~ model + n_cards, one, function(v) sprintf("%d of %d", sum(v), length(v))))
  allb <- do.call(rbind, lapply(split(one, list(one$model, one$panel), drop = TRUE), function(d)
    data.frame(model = d$model[1], panel = d$panel[1], runs = nrow(d), k = sum(d$read >= d$needed), med = median(d$read), needed = d$needed[1])))
  allb$share <- allb$k / allb$runs
  allb$label <- sprintf("%d of %d runs   (typical run: %g of %d batches)", allb$k, allb$runs, allb$med, allb$needed)
  print(allb, row.names = FALSE)
  p_mbat <- ggplot(allb, aes(x = share, y = model, fill = share >= 0.9)) +
    geom_col(width = 0.62) +
    geom_text(aes(label = label, x = pmin(share, 0.02) * 0 + ifelse(share > 0.5, 0.03, share + 0.03), colour = share > 0.5), hjust = 0, size = 4.1) +
    facet_wrap(~panel) + scale_y_discrete(limits = rev) +
    scale_fill_manual(values = c("TRUE" = teal, "FALSE" = orange), guide = "none") +
    scale_colour_manual(values = c("TRUE" = "white", "FALSE" = navy), guide = "none") +
    scale_x_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1), breaks = seq(0, 1, .25)) +
    labs(x = "Runs in which the single agent asked for every batch before it answered", y = NULL) +
    theme(panel.grid.major.y = element_blank())
  ggsave("figures/models_batches.png", p_mbat, width = 13, height = 4.1, dpi = 200, bg = "white")

  # ---- E4. Scouts: success by strategy and model
  cm <- read.csv("live_experiments/C_scouts_models.csv", encoding = "UTF-8")
  c0 <- read.csv("live_experiments/C_scouts_two_models.csv", encoding = "UTF-8")
  call <- rbind(cm[, names(c0)], c0); call <- call[!is.na(call$verified), ]
  call$model <- as_model(call$model)
  call$strategy <- factor(sl[call$strategy], levels = sl)
  okm <- do.call(rbind, lapply(split(call, list(call$strategy, call$model), drop = TRUE), function(d)
    data.frame(strategy = d$strategy[1], model = d$model[1], n = nrow(d), calls = mean(d$model_calls), tokens = mean(d$tokens), t(binom_ci(sum(d$verified), nrow(d))))))
  print(okm[order(okm$model, okm$strategy), ], digits = 3, row.names = FALSE)
  okm$strategy <- factor(okm$strategy, levels = rev(sl))
  p_msc <- ggplot(okm, aes(x = rate, y = strategy)) +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.22, linewidth = 0.9, colour = navy) +
    geom_point(aes(colour = rate >= 0.9), size = 3.6) +
    geom_text(aes(label = sprintf("%d of %d", round(rate * n), n), x = 1.08), hjust = 0, colour = "grey20", size = 3.8) +
    facet_wrap(~model, ncol = 4) +
    scale_colour_manual(values = c("TRUE" = teal, "FALSE" = orange), guide = "none") +
    scale_x_continuous(labels = function(x) paste0(100 * x, "%"), breaks = c(0, .5, 1), limits = c(-0.02, 1.42)) +
    labs(x = "Runs in which all three DOIs were found", y = NULL,
         subtitle = "10 live runs per scout and model. Bars: exact 95% intervals (10 of 10 still allows a true rate of 69%).") +
    theme(panel.grid.major.y = element_blank())
  ggsave("figures/models_scouts.png", p_msc, width = 13, height = 4.7, dpi = 200, bg = "white")

  call$strategy <- factor(call$strategy, levels = rev(sl))
  tk <- rbind(cbind(by_cell(call, "tokens", c("strategy", "model")), what = "Tokens billed for the whole run"),
              cbind(by_cell(call, "peak_context", c("strategy", "model")), what = "Largest single request"))
  tk$what <- factor(tk$what, levels = c("Tokens billed for the whole run", "Largest single request"))
  print(reshape(transform(tk, mean = round(mean))[, c("strategy", "model", "what", "mean")], idvar = c("strategy", "model"), timevar = "what", direction = "wide"), row.names = FALSE)
  p_mtok <- ggplot(tk, aes(x = mean, y = strategy)) +
    geom_point(data = call, aes(x = tokens), colour = navy, alpha = 0.18, size = 1.3, position = position_jitter(height = 0.1, width = 0, seed = 2)) +
    geom_errorbarh(data = tk[tk$what == "Tokens billed for the whole run", ], aes(xmin = lo, xmax = hi), height = 0.2, linewidth = 0.8, colour = navy) +
    geom_point(aes(shape = what, colour = what), size = 3.4, stroke = 1.2) +
    facet_wrap(~model, ncol = 4) +
    scale_shape_manual(values = c("Tokens billed for the whole run" = 18, "Largest single request" = 1)) +
    scale_colour_manual(values = c("Tokens billed for the whole run" = navy, "Largest single request" = orange)) +
    scale_x_continuous(labels = function(x) ifelse(x == 0, "0", paste0(x / 1000, "k")), limits = c(0, NA)) +
    labs(x = "Tokens (k = thousands). Diamonds: mean of 10 runs with 95% interval; small dots: single runs.", y = NULL, shape = NULL, colour = NULL) +
    theme(legend.position = c(0.875, 0.2), legend.direction = "vertical", panel.grid.major.y = element_blank())
  ggsave("figures/models_scouts_tokens.png", p_mtok, width = 13, height = 4.7, dpi = 200, bg = "white")

  mc <- by_cell(call, "model_calls", c("strategy", "model"))
  print(reshape(transform(mc, mean = round(mean, 1))[, c("strategy", "model", "mean")], idvar = "model", timevar = "strategy", direction = "wide"), row.names = FALSE)
  p_mcalls <- ggplot(mc, aes(x = mean, y = model, fill = grepl("gpt-oss", model))) +
    geom_col(width = 0.62) +
    geom_text(aes(label = sprintf("%.1f", mean)), hjust = -0.25, size = 4, colour = "grey20") +
    facet_wrap(~factor(strategy, levels = sl), nrow = 1, labeller = label_wrap_gen(20)) + scale_y_discrete(limits = rev) +
    scale_fill_manual(values = c("TRUE" = orange, "FALSE" = teal), guide = "none") +
    scale_x_continuous(limits = c(0, 12), breaks = c(0, 2, 4, 6, 8, 10)) +
    labs(x = "Model calls per run (mean of 10 runs; the step limit was 10)", y = NULL,
         subtitle = "Two calls means: all three searches in one step, then the answer.") +
    theme(panel.grid.major.y = element_blank())
  ggsave("figures/models_scouts_calls.png", p_mcalls, width = 13, height = 4.2, dpi = 200, bg = "white")

  # ---- E5. Quality and cost at 480 cards
  big <- ball[ball$n_cards == 480, ]
  fr <- do.call(rbind, lapply(split(big, list(big$model, big$design), drop = TRUE), function(d)
    data.frame(model = d$model[1], design = d$design[1], runs = nrow(d), cents = 100 * mean(d$cost, na.rm = TRUE), seconds = mean(d$seconds, na.rm = TRUE),
               t(binom_ci(sum(d$exact == 1, na.rm = TRUE), nrow(d))))))
  print(fr[order(fr$design, fr$cents), ], digits = 3, row.names = FALSE)
  fr$label <- sprintf("%d of %d  |  %s", round(fr$rate * fr$runs), fr$runs,
                      ifelse(fr$cents < 9.95, sprintf("%.1f cents", fr$cents), sprintf("%.0f cents", fr$cents)))
  p_mfr <- ggplot(fr, aes(x = design, y = model, fill = rate)) +
    geom_tile(colour = "white", linewidth = 2.5) +
    geom_text(aes(label = label, colour = rate > 0.3 & rate < 0.8), size = 5.2, fontface = "bold") +
    scale_y_discrete(limits = rev) + scale_x_discrete(position = "top") +
    scale_fill_gradientn(colours = c(orange, "#F0E3D2", teal), values = c(0, 0.55, 1), limits = c(0, 1), labels = function(x) paste0(100 * x, "%"),
                         guide = guide_colourbar(barwidth = 14, barheight = 0.7, title.position = "left", title.vjust = 1)) +
    scale_colour_manual(values = c("TRUE" = navy, "FALSE" = "white"), guide = "none") +
    labs(x = NULL, y = NULL, fill = "Runs with a perfect list  ",
         subtitle = "In each cell: runs with a perfect list, and the mean cost of one run. gpt-oss-20b ran as workers only.") +
    theme(panel.grid = element_blank(), axis.text.x = element_text(face = "bold", colour = navy, size = 13), axis.text.y = element_text(size = 13))
  ggsave("figures/models_frontier.png", p_mfr, width = 13, height = 4.9, dpi = 200, bg = "white")
}
