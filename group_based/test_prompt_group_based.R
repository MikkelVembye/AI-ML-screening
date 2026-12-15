library(dplyr)
devtools::install("C:/Users/B375477/Desktop/AIscreenR-1")
library(AIscreenR)
library(future)

#--------------------------------------------------------------------------
# Prompt
#--------------------------------------------------------------------------
prompt2 <- readLines("group_based/data/prompt_from_protocol_v2.txt") |> paste(collapse = "\n")
#--------------------------------------------------------------------------
# Data: about 200 studies = 5 edge cases + 98 human included + 98 human excluded
#--------------------------------------------------------------------------
# Edge cases (eppi_id): the AI must code these in the same way as the humans did
# 3 human included and finally included: the AI must find them (added_5 Somers, added_3 Schafer, 73519573 Crawford)
# 2 human excluded, but they could be included according to the protocol (73491295, 73519561)
edge_cases <- c("added_5", "added_3", "73519573", "73491295", "73519561")

raw <- readRDS("group_based/data/group_based_data.rds") |>
  transmute(
    id             = eppi_id,
    title          = title,
    abstract       = abstract,
    human_code     = as.numeric(human_code),
    included_final = as.integer(included_final),
    # The decision of each individual human screener (needed by solve_or_guess)
    across(starts_with("human_screener_"))
  )

stopifnot("Edge cases not found exactly once" = sum(raw$id %in% edge_cases) == length(edge_cases))

set.seed(123)
data <- bind_rows(
  raw |> filter(id %in% edge_cases),
  raw |> filter(!id %in% edge_cases, human_code == 1) |> slice_sample(n = 150),
  raw |> filter(!id %in% edge_cases, human_code == 0) |> slice_sample(n = 150)
) |>
  as_tibble()

table(human_code = data$human_code)
table(included_final = data$included_final)


#--------------------------------------------------------------------------
# Screening
#--------------------------------------------------------------------------
plan(multisession)

res_test <- AIscreenR::tabscreen_gpt(
  data = data,
  prompt = prompt2,
  studyid = id,
  title = title,
  abstract = abstract,
  model = "gpt-6-luna",
  reps = 1,
  reasoning_effort = "high",
  verbosity = "low",
  overinclusive = FALSE,
  decision_description = TRUE,
  confidence = TRUE
)

plan(sequential)

res_test |> screen_analyzer()

table(AI = res_test$answer_data$decision_binary, human = res_test$answer_data$human_code, included_final = res_test$answer_data$included_final)

#--------------------------------------------------------------------------
# Check the disagreements between the AI and the humans
#--------------------------------------------------------------------------
# False negatives: included by humans but excluded by AI
false_negatives <- res_test$answer_data |>
  filter(human_code == 1 & decision_binary == 0) |>
  select(id, title, abstract, human_code, decision_binary, included_final, detailed_description)

false_negatives

# False positives: excluded by humans but included by AI
false_positives <- res_test$answer_data |>
  filter(human_code == 0 & decision_binary == 1) |>
  select(id, title, abstract, human_code, decision_binary, included_final, detailed_description)

false_positives

for (i in seq_len(nrow(false_negatives))) {
  cat("\n\n")
  cat("ID:", false_negatives$id[i], "\n")
  cat("Title:", false_negatives$title[i], "\n")
  cat("Abstract:", false_negatives$abstract[i], "\n")
  cat("Human code:", false_negatives$human_code[i], "\n")
  cat("AI code:", false_negatives$decision_binary[i], "\n")
  cat("Included final:", false_negatives$included_final[i], "\n")
  cat("AI reasoning:\n", false_negatives$detailed_description[i], "\n")
}

#--------------------------------------------------------------------------
# Check if edge cases were caught
#--------------------------------------------------------------------------
# The AI should code all edge cases in the same way as the humans
edge <- res_test$answer_data |> filter(id %in% edge_cases)

edge |> select(id, title, abstract, human_code, decision_binary, detailed_description, included_final)
stopifnot(all(edge$decision_binary == edge$human_code))

for (i in seq_len(nrow(edge))) {
  cat("\n\n")
  cat("ID:", edge$id[i], "\n")
  cat("Title:", edge$title[i], "\n")
  cat("Abstract:", edge$abstract[i], "\n")
  cat("Human code:", edge$human_code[i], "\n")
  cat("Included final:", edge$included_final[i], "\n")
  cat("AI code:", edge$decision_binary[i], "\n")
  cat("AI reasoning:\n", edge$detailed_description[i], "\n")
}

# Run solve or guess on the results:
# Only screeners with enough studies in this sample are used as reference raters.
# Screeners 4 and 5 have only 3 and 6 studies in the sample, and with so few studies the bootstrap
# gets resamples where the model cannot be fitted ("system is exactly singular")
screener_cols <- paste0("human_screener_", 1:8)
n_studies <- colSums(!is.na(data[screener_cols]))
n_studies
reference_raters <- names(n_studies)[n_studies >= 20]

solve_or_guess(res_test,
               system_rater_id = "gpt-6-luna",
               reference_raters = reference_raters,
               B = 100)
