library(dplyr)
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
# Data
#--------------------------------------------------------------------------
# The cleaned data already holds the abstracts that were found online. It also holds the old AI decisions, which are dropped here
friends_data <- readRDS("friends/data/friends_FRIENDS_2_cleaned.rds")

# All records without an abstract are removed before screening, including finally included studies
no_abstract <- is.na(friends_data$abstract) |
  trimws(friends_data$abstract) == "" |
  friends_data$abstract == "No information"

removed_ids <- friends_data$eppi_id[no_abstract]
included_final_ids <- friends_data$eppi_id[no_abstract & friends_data$included_final == 1] # finally included, removed too

cat("Records in data:                               ", nrow(friends_data), "\n")
cat("Records without abstract (all removed):        ", sum(no_abstract), "\n")
cat("  of which finally included:                   ", length(included_final_ids), "\n")

screening_data <- friends_data[!no_abstract, ] |>
  mutate(
    eppi_id        = as.character(eppi_id),
    human_code     = as.numeric(human_code),
    included_final = as.integer(included_final)
  ) |>
  # old AI results (tabscreen_gpt makes new ones)
  select(-any_of(c("promptid", "studyid", "prompt", "model", "iterations", "req_per_min", "question", "reasoning_effort",
                   "verbosity", "topp", "decision_gpt", "decision_binary", "prompt_tokens", "completion_tokens",
                   "submodel", "run_time", "run_date", "n", "human_and_ai_in")))

stopifnot(!anyDuplicated(screening_data$eppi_id), !anyNA(screening_data$eppi_id), !anyNA(screening_data$human_code), !anyNA(screening_data$included_final))

cat("Records to screen:                             ", nrow(screening_data), "\n")
cat("  human included:                              ", sum(screening_data$human_code == 1), "\n")
cat("  finally included:                            ", sum(screening_data$included_final == 1), "\n")


#--------------------------------------------------------------------------
# Screening
#--------------------------------------------------------------------------
plan(multisession)

res_all <- AIscreenR::tabscreen_gpt(
  data = screening_data,
  prompt = prompt,
  studyid = eppi_id,
  title = title,
  abstract = abstract,
  model = "gpt-6-luna",
  reps = 1,
  reasoning_effort = "high",
  verbosity = "low",
  confidence = TRUE,
  overinclusive = FALSE,
  decision_description = FALSE
)

# # Rescreen records that failed:
# rescreened <-
#   res_all |>
#   AIscreenR::screen_errors()

plan(sequential)

# res_all <- rescreened

# # screen_errors() returns the re-screened records without the extra columns (eppi_id, human_code, included_final and so on).
# # The studyid is kept, so the columns are put back from screening_data.
# res_all$answer_data <- res_all$answer_data |>
#   select(-any_of(names(screening_data))) |>
#   mutate(eppi_id = as.character(studyid)) |>
#   left_join(screening_data, by = "eppi_id")

# stopifnot(!anyNA(res_all$answer_data$eppi_id), !anyNA(res_all$answer_data$human_code), !anyNA(res_all$answer_data$decision_binary))

AIscreenR::screen_analyzer(res_all)

# Confusion matrices: AI against the human decision and against the final decision
table(AI = res_all$answer_data$decision_binary, human = res_all$answer_data$human_code)

table(AI = res_all$answer_data$decision_binary, final = res_all$answer_data$included_final)

# False negatives: included by humans but excluded by AI
false_negatives <- res_all$answer_data |>
  filter(human_code == 1 & decision_binary == 0) |>
  select(eppi_id, title, abstract, human_code, decision_binary, included_final)

cat("False negatives (human in, AI out):", nrow(false_negatives),
    "| of which finally included:", sum(false_negatives$included_final == 1), "\n")

# False positives: excluded by humans but included by AI
false_positives <- res_all$answer_data |>
  filter(human_code == 0 & decision_binary == 1) |>
  select(eppi_id, title, abstract, human_code, decision_binary, included_final)

cat("False positives (human out, AI in):", nrow(false_positives), "\n")

#--------------------------------------------------------------------------
# Save (new files, the FRIENDS_3 files are not overwritten)
#--------------------------------------------------------------------------
saveRDS(res_all, "friends/data/screening_FRIENDS_4_ai.rds")
saveRDS(removed_ids, "friends/data/screening_FRIENDS_4_removed_no_abstract_ids.rds")


#--------------------------------------------------------------------------
# Prepare the data for the simulation
#--------------------------------------------------------------------------
# answer_data already holds the human columns, included_final and the new AI decisions for every screened record.
friends_data_new <- res_all$answer_data |>
  mutate(
    human_code      = as.numeric(human_code),
    decision_binary = as.numeric(decision_binary),
    included_final  = as.integer(included_final),
    human_and_ai_in = as.integer(decision_binary == 1 & human_code == 1) # included by both the AI and the humans
  )

# Checks: unique ids, no missing decisions, every record has a row in an existing embedding file
stopifnot(
  !anyDuplicated(friends_data_new$eppi_id),
  !anyNA(friends_data_new$decision_binary),
  !anyNA(friends_data_new$human_code),
  !anyNA(friends_data_new$included_final)
)
emb_file <- "simulation/embeddings/friends_data_tfidf.rds"
if (file.exists(emb_file)) {
  stopifnot(all(as.character(friends_data_new$eppi_id) %in% rownames(readRDS(emb_file))))
}

cat("Prepared data:", nrow(friends_data_new), "records |",
    "AI included:", sum(friends_data_new$decision_binary == 1),
    "| human included:", sum(friends_data_new$human_code == 1),
    "| human and AI:", sum(friends_data_new$human_and_ai_in == 1),
    "| finally included:", sum(friends_data_new$included_final == 1), "\n")

# Every finally included study with an abstract must be included by the AI
missed_final <- friends_data_new |> filter(included_final == 1, decision_binary == 0)
if (nrow(missed_final) > 0) {
  warning(nrow(missed_final), " finally included studies were excluded by the AI: ", paste(missed_final$eppi_id, collapse = ", "))
}

# The simulation finds the embedding files through this attribute ("friends_data" = the name the existing files were built under)
attr(friends_data_new, "data_name") <- "friends_data"
saveRDS(friends_data_new, "friends/data/friends_FRIENDS_4_cleaned.rds")


#--------------------------------------------------------------------------
# Solve or guess
#--------------------------------------------------------------------------
# The two human screeners (T and M) are stored as text, solve_or_guess needs numbers
screener_cols <- c("screener_T", "screener_M")

res_sog <- res_all
res_sog$answer_data <- res_sog$answer_data |>
  mutate(across(all_of(screener_cols), as.numeric))

n_studies <- colSums(!is.na(res_sog$answer_data[screener_cols]))
n_studies
reference_raters <- names(n_studies)[n_studies >= 20]

plan(multisession, workers = min(future::availableCores() - 1, 21))
sog_full <- solve_or_guess(res_sog,
                           system_rater_id = "gpt-6-luna",
                           reference_raters = reference_raters,
                           B = 100, seed = 123)
plan(sequential)

sog_full

saveRDS(sog_full, "friends/data/results/sog_full_friends.rds")
