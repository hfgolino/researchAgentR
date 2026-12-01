# LLM Agents for Research Using R | Workshop simulations and figures
# Run from the workshop folder. No API key and no model call is needed:
#   1. one real attention head of BERT, computed step by step in R;
#   2. what each context strategy sends, over 500 simulated conversations;
#   3. pass@k and pass^k over 2,000 simulated evaluations.
# Figures are written to the folder "figures".
library(researchAgentR)
library(ggplot2)
dir.create("figures", showWarnings = FALSE)
navy <- "#153E57"; teal <- "#00766F"; orange <- "#C8551B"; grey <- "#9AA7AD"
theme_set(theme_minimal(base_size = 15) +
            theme(plot.title = element_text(face = "bold", colour = navy),
                  panel.grid.minor = element_blank(), legend.position = "bottom"))

# ==============================================================================
# 1. ONE REAL ATTENTION HEAD, STEP BY STEP
# ==============================================================================
# "Workshop_attention_head.rds" holds what one head of bert-base-uncased needs
# for two sentences: the vectors that enter layer 1 (X, one row per token, 768
# numbers each) and the head's own weights (Wq, Wk, Wv: 768 x 64; bq, bk, bv).
# Layer 1, head 3 was chosen because "pen" attends to "letter" in one sentence
# and to "pig" in the other.
head <- readRDS("Workshop_attention_head.rds")
head$sentences
softmax <- function(z) exp(z - max(z)) / sum(exp(z - max(z)))

attention <- function(X, head) {
  Q <- sweep(X %*% head$Wq, 2, head$bq, "+")     # what each token is looking for
  K <- sweep(X %*% head$Wk, 2, head$bk, "+")     # what each token offers
  V <- sweep(X %*% head$Wv, 2, head$bv, "+")     # what each token passes on
  scores  <- Q %*% t(K) / sqrt(ncol(Q))          # one score per pair of tokens
  weights <- t(apply(scores, 1, softmax))        # each row now sums to 1
  list(scores = scores, weights = weights, output = weights %*% V)
}

a1 <- attention(head$X[[1]], head)
a2 <- attention(head$X[[2]], head)
tok1 <- head$tokens[[1]]; tok2 <- head$tokens[[2]]
dimnames(a1$weights) <- list(tok1, tok1); dimnames(a2$weights) <- list(tok2, tok2)

# The row of "pen": how much "pen" takes from every token of its sentence.
round(a1$weights["pen", ], 2)
round(a2$weights["pen", ], 2)
rowSums(a1$weights)                               # every row sums to 1

# ---- 1b. LOOK AT ANY HEAD: which words does a word take information from? ----
# "Workshop_attention_all_heads.rds" holds the attention weights of ALL 144
# heads of the same model (12 layers x 12 heads) for four sentences, computed
# from the published weights exactly as above. attention[[key]][layer, head,
# from, to]: the weight that token `from` gives to token `to`.
bert <- readRDS("Workshop_attention_all_heads.rds")
bert$sentences

attention_row <- function(key, word, layer, head) {
  tok <- bert$tokens[[key]]
  data.frame(key = key, sentence = bert$sentences[[key]], token = tok, position = seq_along(tok),
             from = word, weight = bert$attention[[key]][layer, head, match(word, tok), ])
}
attention_row("letter", "pen", layer = 1, head = 3)      # the same numbers as a1$weights["pen", ]

# The picture: every token on the left, the word we ask about on the right.
# The darker the line and the box, the more that token contributes.
plot_attention <- function(keys, word, layer, head, title = NULL, ncol = length(keys)) {
  d <- do.call(rbind, lapply(keys, attention_row, word = word, layer = layer, head = head))
  d$sentence <- factor(d$sentence, levels = unique(d$sentence))
  d$y <- -d$position
  d$w <- pmin(d$weight, 0.6)                      # one very large weight should not hide the rest
  target <- do.call(rbind, lapply(split(d, d$key), function(x) x[match(word, x$token), ]))
  d$y_to <- target$y[match(d$key, target$key)]
  ggplot(d) +
    geom_tile(aes(x = -0.03, y = y, alpha = w), fill = orange, width = 0.62, height = 0.92) +
    geom_segment(aes(x = 0.29, xend = 0.98, y = y, yend = y_to, alpha = w, linewidth = w),
                 colour = orange, lineend = "round") +
    geom_text(aes(x = 0.25, y = y, label = token), hjust = 1, size = 5, colour = navy) +
    geom_text(aes(x = -0.32, y = y, label = sprintf("%.2f", weight)), hjust = 0, size = 3.6, colour = "grey35") +
    geom_text(aes(x = 1.02, y = y, label = token, fontface = ifelse(token == word & y == y_to, "bold", "plain"),
                  colour = token == word & y == y_to), hjust = 0, size = 5) +
    scale_colour_manual(values = c(`FALSE` = "grey60", `TRUE` = navy), guide = "none") +
    scale_alpha_continuous(range = c(0.04, 1), limits = c(0, 0.6), guide = "none") +
    scale_linewidth_continuous(range = c(0.2, 2.6), limits = c(0, 0.6), guide = "none") +
    scale_x_continuous(limits = c(-0.36, 1.5)) +
    facet_wrap(~ sentence, ncol = ncol, scales = "free_y") +
    labs(title = if (!is.null(title)) title else sprintf("Where \"%s\" looks: BERT, layer %d, head %d", word, layer, head)) +
    theme_void(base_size = 15) +
    theme(plot.title = element_text(face = "bold", colour = navy, margin = margin(b = 8)),
          strip.text = element_text(face = "italic", colour = navy, size = 13, margin = margin(b = 6)),
          plot.margin = margin(10, 10, 10, 10))
}

p_att <- plot_attention(c("letter", "pig"), "pen", layer = 1, head = 3)
ggsave("figures/attention_pen.png", p_att, width = 9.6, height = 5, dpi = 200, bg = "white")

# One head is one opinion. The 12 heads of layer 1, the same word, the same sentence:
heads <- do.call(rbind, lapply(1:12, function(h) cbind(attention_row("pig", "pen", 1, h), head = h)))
heads$label <- factor(paste("Head", heads$head), levels = paste("Head", 1:12))
p_heads <- ggplot(heads, aes(x = reorder(paste0(position, "_", token), position), y = weight, fill = head == 3)) +
  geom_col() + facet_wrap(~ label, ncol = 6) +
  scale_x_discrete(labels = function(x) sub("^[0-9]+_", "", x)) +
  scale_fill_manual(values = c(`FALSE` = grey, `TRUE` = orange), guide = "none") +
  labs(x = NULL, y = "Weight from \"pen\"", title = "Twelve heads in the same layer, twelve different answers",
       subtitle = "\"John saw a pig in the pen\": where \"pen\" looks in each head of layer 1") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 9), panel.grid.major.x = element_blank())
ggsave("figures/attention_heads.png", p_heads, width = 12, height = 5, dpi = 200, bg = "white")

# A head deeper in the model, and a harder question: what does "it" refer to?
p_it <- plot_attention(c("tired", "wide"), "it", layer = 7, head = 11)
ggsave("figures/attention_it.png", p_it, width = 9.6, height = 6.6, dpi = 200, bg = "white")
round(rbind(tired = bert$attention$tired[7, 11, 11, c(3, 9)], wide = bert$attention$wide[7, 11, 11, c(3, 9)]), 2)  # animal, street

# ==============================================================================
# 2. WHAT EACH CONTEXT STRATEGY SENDS: 500 SIMULATED CONVERSATIONS
# ==============================================================================
# Each conversation has 3 to 10 tool results of random length. One of them, at a
# random position, holds the evidence we need later (a source ID and an age
# range). For every conversation we ask each strategy what it would send next,
# and record (a) whether the evidence is still in the request and (b) the size
# of the request. No model is called: this measures the harness, the part of
# the agent that is R code. The notes strategy assumes the agent wrote one line
# to its notes file when it read the evidence.
set.seed(2026)
fact <- "Source CARD-17. Participants were 65 to 74."
one_conversation <- function() {
  turns <- sample(3:10, 1); where <- sample(turns, 1)
  msgs <- list(list(role = "system", content = "Report evidence with a source."),
               list(role = "user", content = "Find the age range for the study."))
  for (i in seq_len(turns)) {
    filler <- strrep("Additional source text. ", sample(20:120, 1))
    body <- if (i == where) paste(fact, filler) else filler
    msgs <- c(msgs, list(
      list(role = "assistant", content = "",
           tool_calls = list(list(id = paste0("c", i), name = "read_card", arguments = list(card = i)))),
      list(role = "tool", tool_call_id = paste0("c", i), name = "read_card", content = body)))
  }
  list(messages = msgs, turns = turns, turns_ago = turns - where)
}
notebook <- tempfile(fileext = ".md")
notes_write(fact, notebook, section = "Study card")
strategies <- list("Full history" = ctx_full(), "Window: last turn" = ctx_window(1),
                   "Window: last 3 turns" = ctx_window(3), "Notes + last turn" = ctx_notes(notebook, 1))
measure <- function(strategy, conv) {
  sent <- strategy$prepare(conv$messages, NULL)
  text <- vapply(sent, function(m) if (is.null(m$content)) "" else m$content, "")
  c(kept = grepl("CARD-17", paste(text, collapse = " "), fixed = TRUE) &&
           grepl("65 to 74", paste(text, collapse = " "), fixed = TRUE),
    tokens = sum(count_tokens(text)))
}
sims <- do.call(rbind, lapply(seq_len(500), function(r) {
  conv <- one_conversation()
  out <- t(vapply(strategies, measure, numeric(2), conv = conv))
  data.frame(rep = r, strategy = names(strategies), turns = conv$turns,
             turns_ago = conv$turns_ago, kept = out[, "kept"], tokens = out[, "tokens"])
}))
sims$strategy <- factor(sims$strategy, levels = names(strategies))
ci_prop <- function(x) { b <- binom.test(sum(x), length(x)); c(est = mean(x), lo = b$conf.int[1], hi = b$conf.int[2]) }
ci_mean <- function(x) { t <- t.test(x); c(est = mean(x), lo = t$conf.int[1], hi = t$conf.int[2]) }
kept <- do.call(rbind, lapply(split(sims, sims$strategy), function(d) data.frame(strategy = d$strategy[1], t(ci_prop(d$kept)))))
tokens <- do.call(rbind, lapply(split(sims, list(sims$strategy, sims$turns)), function(d)
  if (nrow(d) > 1) data.frame(strategy = d$strategy[1], turns = d$turns[1], t(ci_mean(d$tokens)))))
overall <- do.call(rbind, lapply(split(sims, sims$strategy), function(d) data.frame(strategy = d$strategy[1], t(ci_mean(d$tokens)))))
print(kept, digits = 3); print(overall, digits = 4)
pal <- c("Full history" = navy, "Window: last turn" = orange, "Window: last 3 turns" = "#E0A070", "Notes + last turn" = teal)
p_kept <- ggplot(kept, aes(x = strategy, y = est, colour = strategy)) +
  geom_pointrange(aes(ymin = lo, ymax = hi), linewidth = 1.2, size = 1) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * est)), vjust = -1.1, size = 5, colour = navy) +
  scale_colour_manual(values = pal, guide = "none") +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1.12), breaks = seq(0, 1, .25)) +
  scale_x_discrete(labels = function(x) gsub(": |\\+ ", "\n", x)) +
  labs(x = NULL, y = "Evidence still in the request", title = "Is the evidence still there?",
       subtitle = "500 conversations, 95% confidence intervals")
p_tokens <- ggplot(tokens, aes(x = turns, y = est, colour = strategy, fill = strategy)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, colour = NA) + geom_line(linewidth = 1.2) + geom_point(size = 2) +
  scale_colour_manual(values = pal) + scale_fill_manual(values = pal) +
  scale_x_continuous(breaks = 3:10) +
  labs(x = "Tool results so far", y = "Tokens in the next request (estimate)", colour = NULL, fill = NULL,
       title = "How large is the next request?", subtitle = "Mean and 95% confidence interval") +
  guides(colour = guide_legend(nrow = 2), fill = guide_legend(nrow = 2))
ggsave("figures/context_kept.png", p_kept, width = 5.6, height = 4.4, dpi = 200, bg = "white")
ggsave("figures/context_tokens.png", p_tokens, width = 6.4, height = 4.4, dpi = 200, bg = "white")

# ==============================================================================
# 3. pass@k AND pass^k: 2,000 SIMULATED EVALUATIONS
# ==============================================================================
# An agent passes a task with probability p on every trial. An evaluation runs
# n trials and counts c passes. pass_at_k(n, c, k) estimates the chance that at
# least one of k runs passes; pass_hat_k(n, c, k) that all k pass. We repeat
# the evaluation 2,000 times to see how much the estimates move.
set.seed(2026)
simulate_eval <- function(p, n, reps = 2000) {
  do.call(rbind, lapply(seq_len(reps), function(r) {
    c_pass <- rbinom(1, n, p); k <- 1:5
    data.frame(p = p, n = n, rep = r, k = k,
               at_k  = vapply(k, function(i) pass_at_k(n, c_pass, i), numeric(1)),
               hat_k = vapply(k, function(i) pass_hat_k(n, c_pass, i), numeric(1)))
  }))
}
ev <- do.call(rbind, lapply(c(0.6, 0.8, 0.95), simulate_eval, n = 5))
long <- rbind(data.frame(ev[, c("p", "k")], metric = "pass@k: at least one of k runs passes", value = ev$at_k),
              data.frame(ev[, c("p", "k")], metric = "pass^k: all k runs pass", value = ev$hat_k))
band <- do.call(rbind, lapply(split(long, list(long$p, long$k, long$metric)), function(d)
  data.frame(p = d$p[1], k = d$k[1], metric = d$metric[1], est = mean(d$value),
             lo = unname(quantile(d$value, 0.025)), hi = unname(quantile(d$value, 0.975)))))
band$truth <- ifelse(grepl("@", band$metric), 1 - (1 - band$p)^band$k, band$p^band$k)
band$agent <- factor(paste0("True pass rate ", 100 * band$p, "%"))
print(band[band$k %in% c(1, 3, 5), c("agent", "metric", "k", "est", "lo", "hi", "truth")], digits = 2, row.names = FALSE)
p_pass <- ggplot(band, aes(x = k, y = est, colour = metric, fill = metric)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1.2) + geom_point(size = 2.2) +
  geom_line(aes(y = truth), linetype = "dashed", linewidth = 0.6) +
  facet_wrap(~ agent) +
  scale_colour_manual(values = c(teal, orange)) + scale_fill_manual(values = c(teal, orange)) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "k (number of runs)", y = NULL, colour = NULL, fill = NULL,
       title = "The same agent, two questions",
       subtitle = "5 trials per evaluation, 2,000 evaluations. Line: mean estimate. Band: middle 95% of estimates. Dashed: true value.")
ggsave("figures/pass_k_curves.png", p_pass, width = 12, height = 4.5, dpi = 200, bg = "white")

# How much does one evaluation tell you? pass^3 for an agent that passes 80% of
# the time, estimated from 5 trials and from 20.
few <- rbind(simulate_eval(0.8, 5), simulate_eval(0.8, 20))
few <- few[few$k == 3, ]
few$design <- factor(paste(few$n, "trials"), levels = c("5 trials", "20 trials"))
aggregate(hat_k ~ design, few, function(x) round(c(mean = mean(x), lo = unname(quantile(x, .025)), hi = unname(quantile(x, .975))), 2))
p_few <- ggplot(few, aes(x = hat_k)) +
  geom_histogram(binwidth = 0.05, fill = teal, colour = "white") +
  geom_vline(xintercept = 0.8^3, colour = orange, linewidth = 1.1, linetype = "dashed") +
  facet_wrap(~ design) +
  scale_x_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Estimated pass^3", y = "Evaluations (of 2,000)",
       title = "One evaluation with 5 trials can land almost anywhere",
       subtitle = "True pass rate 80%, so the true pass^3 is 51% (dashed line)")
ggsave("figures/pass_k_trials.png", p_few, width = 12, height = 4.3, dpi = 200, bg = "white")
