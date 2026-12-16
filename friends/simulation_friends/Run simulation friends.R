#--------------------------------------------------------------------------
# AI-ML screening simulation: FRIENDS data (new AI screening, FRIENDS_4)
#--------------------------------------------------------------------------
library(dplyr)
library(purrr)
library(tidyr)

source("simulation/Simulation function.R")

# The object must be called friends_data: embed_corpus() and load_embeddings() name the files after it
friends_data <- readRDS("friends/data/friends_FRIENDS_4_cleaned.rds")
stopifnot(attr(friends_data, "data_name") == "friends_data")

# The simulation functions look records up by "eppi_id"
friends_data$eppi_id <- as.character(friends_data$eppi_id)
attr(friends_data, "data_name") <- "friends_data"

python_dir <- "C:/Users/B375477/AppData/Local/miniconda3/envs/positron-python/python.exe"
embedding_dir <- "friends/data/embeddings"
results_dir <- "friends/data/results"

# Every finally included study must be included by the AI (and by the humans), or it cannot be a target
cat("Records:", nrow(friends_data), "| human and AI in:", sum(friends_data$human_and_ai_in == 1),
    "| finally included:", sum(friends_data$included_final == 1),
    "| finally included missed by the AI:", sum(friends_data$included_final == 1 & friends_data$decision_binary == 0), "\n")

#--------------------------------------------------------------------------
# Small test: one run of generate_prioritized_data() with one model
#--------------------------------------------------------------------------
embed_corpus(friends_data, "tfidf", python_dir = python_dir, dir = embedding_dir)

test_run <- generate_prioritized_data(
  data           = friends_data,
  model          = "tfidf",
  included_var   = "human_and_ai_in",
  c_target       = 0.95,
  R_c            = 0.9,
  alpha          = 0,
  known_seed_pct = 0.5,
  ai_miss_pct    = 0,
  seed           = 03112026,
  embed_dir      = embedding_dir
)

dim(test_run)
head(test_run)
summary <- estimate_f(test_run)
summary$workload_saved

# Finally included studies that are still unscreened after the last target study
last_target_row <- max(test_run$row_number[test_run$is_target == 1], na.rm = TRUE)
left_after_target <- test_run |>
  filter(included_final == 1, row_number > last_target_row) |>
  select(row_number, eppi_id, title, abstract, decision_binary, human_code)

cat("Last target at row:", last_target_row, "of", nrow(test_run), "\n")
cat("Finally included studies in the priority set:", sum(test_run$included_final == 1, na.rm = TRUE), "\n")
cat("Finally included studies left after the last target:", nrow(left_after_target), "\n")
left_after_target$abstract

#--------------------------------------------------------------------------
# Embeddings (skipped when the file exists; "Embed friends_data.R" makes them too)
#--------------------------------------------------------------------------
tictoc::tic()
embed_corpus(friends_data, "tfidf", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "all-MiniLM-L6-v2", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "BAAI/bge-m3", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "Alibaba-NLP/gte-base-en-v1.5", python_dir = python_dir, dir = embedding_dir)
embed_corpus(friends_data, "Alibaba-NLP/gte-large-en-v1.5", python_dir = python_dir, dir = embedding_dir)
tictoc::toc()

#--------------------------------------------------------------------------
# Experimental design (same as the group-based simulation)
#--------------------------------------------------------------------------
params <-
  tidyr::expand_grid(
    model          = c("tfidf",
                       "all-MiniLM-L6-v2",
                       "BAAI/bge-m3",
                       "Alibaba-NLP/gte-base-en-v1.5",
                       "Alibaba-NLP/gte-large-en-v1.5"),
    included_var   = c("human_and_ai_in", "decision_binary"),
    c_target       = 0.95,
    R_c            = 0.9,
    alpha          = c(0, 0.5, 1, 2),
    ai_miss_pct    = 0,
    known_seed_pct = 0.1,
    seed           = 03112026
  ) |>
  mutate(iterations = 1000) |>
  relocate(iterations) |>
  as.data.frame() |>
  # Sort by model so each worker gets a contiguous block of rows sharing one embedding matrix:
  # the worker-local cache then reloads roughly once per worker instead of once per row.
  arrange(model, alpha) |>
  tibble()

# All look right?
params
nrow(params)

#--------------------------------------------------------------------------
# Run simulation
#--------------------------------------------------------------------------
set.seed(03112026)

library(future)
library(furrr)

workers <- min(nrow(params), future::availableCores() - 1)
previous_plan <- future::plan()
future::plan(future::multisession, workers = workers)

tictoc::tic()
results <- tryCatch(
  furrr::future_pmap(
    .l = params,
    .f = run_sim,
    data = friends_data,
    embed_dir = normalizePath(embedding_dir, winslash = "/"),
    .progress = TRUE,
    .options = furrr::furrr_options(
      seed = TRUE,
      globals = c(
        "params", "friends_data", "run_sim", "generate_prioritized_data",
        "sample_target", "estimate_f", "assess_performance",
        "load_embeddings", "embedding_dir"
      ),
      packages = c("dplyr", "purrr", "tibble", "glmnet", "ranger", "AIscreenR")
    )
  ),
  finally = future::plan(previous_plan)
) |>
  purrr::list_rbind()

tictoc::toc()
glimpse(results)
results$reliability_pstar
# Print parameters for the rows with more than 2 missed finally included studies
for (i in which(results$n_more_than_2_missed > 0)) {
  cat("Row", i, "parameters:\n")
  print(params[i, ])
  cat("\n")
}
results$need_see_mean
results$missed_after_target_pct
results$recall_pstar_mean

#--------------------------------------------------------------------------
# Save results and details
#--------------------------------------------------------------------------
session_info <- sessionInfo()
run_date <- date()

save(params, results, session_info, run_date, file = file.path(results_dir, "friends-simulation-results.Rdata"))
