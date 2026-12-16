library(dplyr)
library(AIscreenR)
library(future)

#--------------------------------------------------------------------------
# Prompt
#--------------------------------------------------------------------------
prompt <- paste(

  # --- TASK -------------------------------------------------------------------------------------
  "TASK. Screen one title and abstract for a systematic review of group-based community interventions that support the social reintegration of adults with mental illness and related problems.",
  "This is the first screening step. Wrongly excluding an eligible study is much worse than including a doubtful one, because every included record is read in full text by two reviewers.",
  "Exclude only when the title and abstract clearly show that a requirement is not met.",

  # --- INPUT ------------------------------------------------------------------------------------
  "INPUT. Use only the title and abstract. Do not assume details that are not written there. An unreported detail is never a reason to exclude.",

  # --- WHAT THE REVIEW WANTS --------------------------------------------------------------------
  "WHAT THE REVIEW WANTS.",
  "(1) POPULATION: adults (18 or older, young adults are fine) with any psychiatric diagnosis, self-reported or assessed by a professional, for example psychosis, schizophrenia, bipolar disorder, depression, anxiety disorders, personality disorder, PTSD, dissociative disorder, eating disorder, ADHD, autism or dual diagnosis; or with serious mental illness, mental health problems, psychological distress, suicide risk or self-harm. The participants often also have personal or social problems such as substance or alcohol use, criminal behaviour, homelessness, poverty, unemployment, repeated hospital admissions, low well-being or quality of life, social isolation or loneliness, but a diagnosis alone is enough because the extra problem is often only found in the full text. A mixed sample is fine if it includes such adults.",
  "(2) GROUP DELIVERY: more than one participant receives the intervention at the same time and place from the same therapists, case workers or mentors, for example group therapy, group psychoeducation, group skills, cognitive or social-cognition training, peer-led or mutual-aid groups, multi-family groups, day programmes or day clinics, therapeutic communities, congregate or shared housing, or group sessions added to individual care.",
  "It is enough that ONE study arm is delivered in groups, including the comparison arm (for example individual therapy versus group counselling, or supported employment versus a peer-support job club).",
  "The words 'intervention group', 'treatment group' or 'control group' only name study arms and are not evidence of group delivery. If the format is not stated and the intervention is a psychosocial or rehabilitation programme, group delivery is plausible.",
  "(3) COMPARISON: two or more groups of participants are compared, for example a randomised trial (also pilot, feasibility or cluster), a quasi-randomised, matched or other non-randomised comparison, against no treatment, usual care, a waiting list, or another intervention. Comparing two active treatments counts (for example group versus individual, or two group formats). Results and effect sizes are not needed.",
  "(4) INTERVENTION: a psychosocial, rehabilitative, supportive or psychotherapeutic intervention aimed at recovery, functioning, social life, work, housing, substance use, quality of life, well-being or symptoms. Group therapy aimed at one diagnosis is acceptable, and symptom outcomes alone are not a reason to exclude. Settings are community or outpatient (day programmes, community housing, primary care, aftercare) and the setting is rarely decisive.",

  # --- EXCLUDE ----------------------------------------------------------------------------------
  "EXCLUDE only when the text clearly shows one of the following.",
  "- All participants are children or adolescents under 18; or only healthy, student or general-population samples; or only people with a physical illness and no mental health problem; or only family members, carers or staff; or people defined only by substance or alcohol use with no mental health problem of any kind mentioned; or groups defined by a role or a physical condition (for example teachers, students, caregivers, grandparents, pregnant women, people with HIV, multiple sclerosis or frailty) when mental health is only an outcome that is measured and the abstract describes no psychiatric diagnosis, mental illness or clinical-level selection (a clinical cut-off score or use of mental health services). A mental illness together with such a condition (for example HIV with a mental disorder) is eligible.",
  "- No arm is delivered in a group and the delivery is clearly individual (one-to-one therapy, individual case management, telephone or internet self-help, a single brief session), or the treatment is only medication or brain stimulation.",
  "- The abstract describes only one group of participants with no comparison: a single-group pre-post study, an uncontrolled or naturalistic study, a case report, qualitative research, a survey or cross-sectional study, a cohort study of predictors or factors associated with outcomes that does not compare interventions, or a programme description with no evaluation.",
  "- The record is a review, meta-analysis, commentary or theoretical paper, or a trial protocol that only describes a planned study and has no data. A record is a protocol even if it does not call itself one when the study is described in the future tense (for example 'will be conducted', 'will be assigned', 'it is hypothesized') and no results are reported. A study that reports results, even if some sentences use the future tense, is not a protocol.",
  "- The intervention is given only to acutely admitted inpatients on a ward, and the abstract mentions no outpatient, community, discharge or follow-up part.",
  "- The study is clearly set only in a country outside the OECD (for example China, India, Iran, Brazil, Nigeria; note that Japan, Korea, Turkey, Israel, Mexico, Chile and Colombia are OECD), or the title and abstract are not in English, Danish, Swedish or Norwegian.",

  # --- OVERRIDES AND AMBIGUOUS CASES ------------------------------------------------------------
  "DO NOT BE MISLED BY WORDING. Words such as 'case study', 'pilot', 'feasibility', 'preliminary', 'open trial' or 'secondary analysis' in the title do not mean there is no comparison. If the abstract mentions controls, a comparison group, randomisation, a waiting list, usual care, matched or parallel controls, a quasi-experimental or non-randomised controlled design, or compares arms, the comparison is present. A secondary analysis of a trial counts. A study with some ineligible arms, subgroups or outcomes is still included if an eligible part exists.",
  "AMBIGUOUS CASES. If the delivery format, comparison, diagnosis, setting, age or country is unclear or not stated, include. Exclude only if you can point to words in the title or abstract that show a requirement is not met.",

  sep = " "
)


#--------------------------------------------------------------------------
# Data
#--------------------------------------------------------------------------
# Duplicates and studies without abstract are already removed in "combine data.R"
raw <- readRDS("group_based/data/group_based_data.rds")

# id is the eppi_id (the studies added by hand have a fake one, made in "combine data.R")
screening_data <- raw |>
  transmute(
    id             = eppi_id,
    title          = title,
    abstract       = abstract,
    author         = author,
    year           = as.integer(year),
    human_code     = as.numeric(human_code),
    included_final = as.integer(included_final)
  )

stopifnot(!anyDuplicated(screening_data$id), !anyNA(screening_data$id), !anyNA(screening_data$human_code), !anyNA(screening_data$included_final))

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
  studyid = id,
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

# Rescreen:
rescreened <- 
  res_all |>
  AIscreenR::screen_errors()

plan(sequential)

res_all <- rescreened

# screen_errors() returns the re-screened records without the extra columns (id, author, year, human_code, included_final).
# Their id is NA, which breaks the checks below. The studyid is kept, so the columns are put back from screening_data.
res_all$answer_data <- res_all$answer_data |>
  select(-any_of(c("id", "author", "year", "human_code", "included_final"))) |>
  mutate(id = as.character(studyid)) |>
  left_join(select(screening_data, id, author, year, human_code, included_final), by = "id")

stopifnot(!anyNA(res_all$answer_data$id), !anyNA(res_all$answer_data$human_code))

AIscreenR::screen_analyzer(res_all)
# # A tibble: 1 × 8
#   promptid model       reps p_agreement recall specificity n_screened n_missing
#      <int> <chr>      <dbl>       <dbl>  <dbl>       <dbl>      <int>     <int>
# 1        1 gpt-6-luna     1       0.899  0.736       0.904      18590         0
table(AI = res_all$answer_data$decision_binary, human = res_all$answer_data$human_code)

table(AI = res_all$answer_data$decision_binary, final = res_all$answer_data$included_final)

# False negatives: included by humans but excluded by AI
false_negatives <- res_all$answer_data |>
  filter(human_code == 1 & decision_binary == 0) |>
  select(id, title, abstract, human_code, decision_binary, included_final)

cat("False negatives (human in, AI out):", nrow(false_negatives),
    "| of which finally included:", sum(false_negatives$included_final == 1), "\n")

# False positives: excluded by humans but included by AI
false_positives <- res_all$answer_data |>
  filter(human_code == 0 & decision_binary == 1) |>
  select(id, title, abstract, human_code, decision_binary, included_final)

# for (i in seq_len(nrow(false_positives))) {
#   cat("ID:", false_positives$id[i], "\n")
#   cat("Title:", false_positives$title[i], "\n")
#   # Print only the first 300 characters of the abstract, to avoid cluttering the console with long abstracts
#   cat("Abstract:", substr(false_positives$abstract[i], 1, 300), ifelse(nchar(false_positives$abstract[i]) > 300, "...", ""), "\n")
#   cat("Human code:", false_positives$human_code[i], "| AI code:", false_positives$decision_binary[i], "| Finally included:", false_positives$included_final[i], "\n\n")
# }

saveRDS(res_all, "group_based/data/results/screening_group_based_ai.rds")


#--------------------------------------------------------------------------
# Prepare the data for the simulation
#--------------------------------------------------------------------------
group_based_data <- res_all$answer_data |>
  mutate(
    id              = as.character(id),
    human_code      = as.numeric(human_code),
    decision_binary = as.numeric(decision_binary),
    included_final  = as.integer(included_final),
    human_and_ai_in = as.integer(decision_binary == 1 & human_code == 1) # included by both the AI and the humans
  )

stopifnot(!anyDuplicated(group_based_data$id), !anyNA(group_based_data$decision_binary))

cat("Prepared data:", nrow(group_based_data), "records |",
    "AI included:", sum(group_based_data$decision_binary == 1),
    "| human included:", sum(group_based_data$human_code == 1),
    "| human and AI:", sum(group_based_data$human_and_ai_in == 1),
    "| finally included:", sum(group_based_data$included_final == 1), "\n")

attr(group_based_data, "data_name") <- "group_based_data"
saveRDS(group_based_data, "group_based/data/group_based_cleaned.rds")

# Run solve or guess on the results:
screener_cols <- paste0("human_screener_", 1:8)

raw <- readRDS("group_based/data/group_based_data.rds")

res_all$answer_data <- res_all$answer_data |>
  left_join(raw |> transmute(id = eppi_id, across(all_of(screener_cols))), by = "id")

n_studies <- colSums(!is.na(res_all$answer_data[screener_cols]))
n_studies
reference_raters <- names(n_studies)[n_studies >= 20]

plan(multisession, workers = 21)   # 22 cores on this machine; leave some free
sog_full <- solve_or_guess(res_all,
                           system_rater_id = "gpt-6-luna",
                           reference_raters = reference_raters,
                           B = 100, seed = 123)
plan(sequential)

saveRDS(sog_full, "group_based/data/results/sog_full_group_based.rds")
