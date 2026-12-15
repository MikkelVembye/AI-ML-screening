library(dplyr)
devtools::install("C:/Users/B375477/Desktop/AIscreenR-1")
library(AIscreenR)
library(future)

#--------------------------------------------------------------------------
# Prompt
#--------------------------------------------------------------------------
# Goal 1 (hard requirement): never miss a finally included study (included_final == 1).
# Goal 2: otherwise act like the human screeners (human_code) while following the Campbell protocol
#         (Dalgaard et al., 2022, https://doi.org/10.1002/cl2.1254), so the AI can be used together with the ML model.
# Built with paste(sep = " ") because tabscreen_gpt() deletes single line breaks, which would glue words together.
# No output instructions here: decision, reasoning and confidence are handled by tabscreen_gpt().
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

)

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

res_test |> screen_analyzer()

table(AI = res_test$answer_data$decision_binary, human = res_test$answer_data$human_code, included_final = res_test$answer_data$included_final)
saveRDS(res_test, "group_based/data/results/res_test_luna.rds")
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
