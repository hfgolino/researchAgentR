# Experiments: the scripts and results behind the slides

The slides label six experiments. Experiments 1, 2, 4 and 5 can be rerun
from this folder. Copy it to a working folder first:

```r
file.copy(system.file("experiments", package = "researchAgentR"), ".", recursive = TRUE)
setwd("experiments")
```

On the slides and in the instructor's folder the file names are written with
spaces ("Workshop live experiments.R"). Here they have underscores.

| Script | Experiment | Needs a model? |
|---|---|---|
| `Workshop_simulations.R` | 1 (context strategies, simulated), 5 (pass@k), and the attention pictures of Day 1 | No |
| `Workshop_live_experiments.R` | 1 (context strategies, live) and 4 (screening 20 to 480 study cards), on gpt-oss | Yes: Groq |
| `Workshop_scouts_on_two_models.R` | 2 (four literature scouts), on gpt-oss | Yes: Groq, OpenAlex |
| `Workshop_experiments_on_more_models.R` | 1, 2 and 4 on OpenAI, Anthropic and Qwen models | Yes: paid keys |
| `Workshop_follow-up_runs.R` | Why the OpenAI scouts missed a paper (30 runs with everything kept) | Yes: paid keys |
| `Workshop_provider_test.R` | 17 small checks of the package on any model | Yes |
| `Workshop_live_experiment_figures.R` | Draws every figure of experiments 1, 2 and 4 from the result files | No |

Experiment 3 (one manuscript, six planted errors) is Activity 08. Experiment 6
is a separate study (Ramirez & Golino) and is not in this package.

## The results that are already here

`live_experiments/` holds the instructor's runs of November 27 to 29, 2026:
one row per call or per run. With them, `Workshop_live_experiment_figures.R`
redraws the figures of the slides without calling a model.

The live scripts save after every run and resume where they stopped. Started
in this folder, they find the instructor's runs and report that nothing is
left to do. To make runs of your own, send them to another folder first:

```r
OUT <- "my_runs"; dir.create(OUT)
N_REPS <- 3                   # the slides use 100; 3 costs a few cents
source("Workshop_live_experiments.R")
```

`OUT` works for every live script in this folder.

## Cost

The gpt-oss runs behind the slides cost about US$13 at 100 repetitions (Groq
list prices). The runs on five more models cost about US$82. Read the cost
notes at the top of each script and start small. Keys stay in `~/.Renviron`.
