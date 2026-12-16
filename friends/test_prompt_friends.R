library(dplyr)
devtools::install("C:/Users/B375477/Desktop/AIscreenR-1")
library(AIscreenR)
library(future)

#--------------------------------------------------------------------------
# Prompt
#--------------------------------------------------------------------------
prompt <- paste(

  # --- TASK -------------------------------------------------------------------------------------
  "TASK. Screen one title and abstract for a systematic review of the FRIENDS preventive programme for reducing anxiety symptoms in children and adolescents. FRIENDS is a manualised group cognitive behavioural programme of about 10 sessions, with booster and parent sessions, taught by teachers or mental health staff to whole classes or small groups. It exists as Fun FRIENDS (age 4-7), FRIENDS for Life (age 8-11) and My FRIENDS Youth (age 12-16), and earlier as FRIENDS for Children and FRIENDS for Youth.",
  "This is the first screening step. Wrongly excluding an eligible study is much worse than including a doubtful one, because every included record is read in full text by two reviewers.",
  "Exclude only when the title and abstract clearly show that a requirement is not met.",

  # --- INPUT ------------------------------------------------------------------------------------
  "INPUT. Use only the title and abstract. Do not assume details that are not written there. An unreported detail is never a reason to exclude.",
  "The word 'friends' or 'friendship' in the sense of peer relationships is not the FRIENDS programme.",

  # --- WHAT THE REVIEW WANTS --------------------------------------------------------------------
  "WHAT THE REVIEW WANTS.",
  "(1) INTERVENTION: the FRIENDS programme used to prevent anxiety. This means (a) a programme named FRIENDS, FRIENDS for Life, Fun FRIENDS, My FRIENDS, FRIENDS for Youth, FRIENDS for Children or 'the Friends programme', also in other languages or spellings; or (b) a programme described as an adaptation, translation, version or derivative of FRIENDS; or (c) a school-, class- or group-based cognitive behavioural programme that prevents anxiety or builds emotional resilience in children or adolescents, whether universal, selective or indicated, even when the abstract does not name FRIENDS (for example 'a universal school-based cognitive-behavioural intervention for child anxiety'). Treat (c) as FRIENDS unless the abstract names a different programme and never mentions FRIENDS. A comparison of FRIENDS with another programme counts.",
  "(2) PARTICIPANTS: children and adolescents, roughly 4 to 16 years old, in schools or the community. Prevention can be universal (everyone), selective (a group at higher risk, for example refugees, migrants, disadvantaged communities or children exposed to violence) or indicated (children with high anxiety scores or early symptoms who do not have an anxiety disorder diagnosis). Parents or teachers may take part as well. A mixed sample is fine.",
  "(3) COMPARISON: the study has at least two groups that are compared, for example a randomised or cluster-randomised trial, a quasi-experimental or other non-randomised controlled study, or an intervention group against a no-treatment, wait-list, monitoring, attention-control, usual-care or alternative-programme group. Results and effect sizes are not needed.",
  "(4) OUTCOMES: the study measures or reports anxiety symptoms or anxiety diagnoses. Depression, self-esteem, coping, resilience or other emotional outcomes reported together with anxiety are fine. The abstract may also only say that the programme aims to reduce anxiety, without describing the measures.",

  # --- EXCLUDE ----------------------------------------------------------------------------------
  "EXCLUDE only when the text clearly shows one of the following.",
  "- The programme is not FRIENDS: it is clearly another programme or generic CBT with no link to FRIENDS, or there is no intervention at all (for example a study of friendships or peer relations).",
  "- All participants are clearly clinically diagnosed with an anxiety disorder or referred to a clinic for treatment, for example 'children who met diagnostic criteria for an anxiety disorder', 'clinically referred' or 'outpatient clinic'. The words 'treatment', 'therapy' or 'anxious children' alone do not show this. A school-based programme, or children selected by a high anxiety score, is prevention and is eligible.",
  "- The abstract positively says the study has only one group: single-group, single-arm, uncontrolled, open trial, pre-post only, a series of single cases, or no comparison or control group. Silence about a control group is NOT enough to exclude.",
  "- The record is a review, meta-analysis, commentary, discussion or conceptual paper that describes no empirical study of its own, or a trial protocol that only describes a planned study and has no data. A record is a protocol even if it does not call itself one when the study is described in the future tense (for example 'will be conducted', 'will be assigned') and no results are reported.",
  "- The study looks only at non-symptom outcomes of the programme, such as social validity, acceptability, satisfaction, implementation fidelity, treatment integrity, attendance, social skills or academic results, and gives no sign that anxiety or other emotional symptoms are measured.",
  "- All participants are clearly outside the age range: adults, university students, or infants and toddlers.",

  # --- OVERRIDES AND AMBIGUOUS CASES ------------------------------------------------------------
  "DO NOT BE MISLED BY WORDING. Words such as 'pilot', 'preliminary', 'feasibility', 'effectiveness study', 'evaluation' or 'report' in the title do not mean there is no comparison. If the abstract mentions a control group, comparison group, wait-list, monitoring group, attention control, randomisation, clusters, or compares two programmes or formats, a comparison is present. A follow-up report or secondary analysis of a trial counts. A study with some ineligible arms, subgroups or outcomes is still included if an eligible part exists.",
  "AMBIGUOUS CASES. If the programme, age group, diagnosis status, comparison or outcomes are unclear or not stated, include. Exclude only if you can point to words in the title or abstract that show a requirement is not met.",

  sep = " "
)


#--------------------------------------------------------------------------
# Data: about 166 studies = 6 edge cases + 60 human included + 100 human excluded
#--------------------------------------------------------------------------
# Edge cases (eppi_id): the AI must code these in the same way as the humans did
# 3 human included and finally included: the AI must find them. None of them names FRIENDS in the abstract:
#   91578682 and 91578703 (universal school-based CBT for child anxiety, two developmental stages), 91578709 (early intervention for adolescent anxiety)
# 3 human excluded, FRIENDS-like, and the protocol supports excluding them (treatment of diagnosed children, no symptom outcomes):
#   91101938 (RCT of FRIENDS vs wait-list for children who met criteria for an anxiety disorder), 91102237 (Friends for Life in Norwegian clinics, single cases), 91102576 (social validity of the German FRIENDS programme)
edge_cases <- c("91578682", "91578703", "91578709", "91101938", "91102237", "91102576")

raw <- readRDS("friends/data/friends_FRIENDS_3_cleaned.rds") |>
  transmute(
    id             = as.character(eppi_id),
    title          = title,
    abstract       = abstract,
    human_code     = as.numeric(human_code),
    included_final = as.integer(included_final),
    # The decision of each of the two human screeners (needed by solve_or_guess). They are stored as text in the file
    screener_T     = as.numeric(screener_T),
    screener_M     = as.numeric(screener_M)
  )

stopifnot("Edge cases not found exactly once" = sum(raw$id %in% edge_cases) == length(edge_cases))
stopifnot("Duplicated ids" = !anyDuplicated(raw$id))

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
  prompt = prompt,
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

# Save with its own name so an earlier run is never overwritten. Change run_label for every new prompt version
run_label <- "v1"
dir.create("friends/data/results", showWarnings = FALSE)
saveRDS(res_test, paste0("friends/data/results/res_test_friends_", run_label, ".rds"))

res_test |> screen_analyzer()

table(AI = res_test$answer_data$decision_binary, human = res_test$answer_data$human_code, included_final = res_test$answer_data$included_final)

#--------------------------------------------------------------------------
# Check the disagreements between the AI and the humans
#--------------------------------------------------------------------------
# Finally included studies the AI excluded. This must be empty
missed_final <- res_test$answer_data |>
  filter(included_final == 1 & decision_binary == 0) |>
  select(id, title, abstract, decision_binary, confidence, detailed_description)

cat("Finally included studies missed by the AI:", nrow(missed_final), "\n")
missed_final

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

edge |> select(id, title, human_code, decision_binary, confidence, detailed_description, included_final)

# A warning instead of stopifnot(), so the analysis below still runs when an edge case is coded differently
if (any(edge$decision_binary != edge$human_code)) {
  warning("The AI coded these edge cases differently from the humans: ",
          paste(edge$id[edge$decision_binary != edge$human_code], collapse = ", "))
}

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

#--------------------------------------------------------------------------
# Solve or guess
#--------------------------------------------------------------------------
# Both human screeners (T and M) rated every study, so both are used as reference raters
screener_cols <- c("screener_T", "screener_M")
n_studies <- colSums(!is.na(data[screener_cols]))
n_studies
reference_raters <- names(n_studies)[n_studies >= 20]

solve_or_guess(res_test,
               system_rater_id = "gpt-6-luna",
               reference_raters = reference_raters,
               B = 100,
               seed = 123)
