# Builds the week 9 datasets from the medicaldata package
# (https://higgi13425.github.io/medicaldata/), with variables renamed and values
# recoded to be easier to read. Run from the msci-321 folder.

library(tidyverse)
library(medicaldata)

yes_no <- function(x) if_else(as.numeric(x) == 1, "yes", "no")
strip_code <- function(x) str_remove(as.character(x), "^\\d+_")

# Rectal indomethacin to prevent post-ERCP pancreatitis (Elmunzer et al., NEJM 2012)
indo_rct %>%
  transmute(
    id,
    site = strip_code(site),
    treatment = strip_code(rx),
    age,
    sex = strip_code(gender),
    risk_score = risk,
    sod = strip_code(sod),
    previous_pep = strip_code(pep),
    pancreatitis = strip_code(outcome)
  ) %>%
  write_csv("data/indomethacin.csv")

# Licorice gargle before intubation to prevent sore throat (Ruetzler et al., Anesth Analg 2013)
licorice_gargle %>%
  transmute(
    id = row_number(),
    treatment = if_else(treat == 1, "licorice", "sugar water"),
    sex = if_else(preOp_gender == 1, "female", "male"),
    age = preOp_age,
    bmi = preOp_calcBMI,
    asa = preOp_asa,
    mallampati = preOp_mallampati,
    smoking = c("current", "past", "never")[preOp_smoking],
    throat_pain_30min = pacu30min_throatPain,
    throat_pain_90min = pacu90min_throatPain,
    throat_pain_4hr = postOp4hour_throatPain,
    throat_pain_pod1 = pod1am_throatPain,
    cough_extubation = if_else(extubation_cough > 0, "yes", "no")
  ) %>%
  write_csv("data/licorice.csv")

# Biochemical recurrence after radical prostatectomy (Cata et al., Mayo Clin Proc 2011)
blood_storage %>%
  transmute(
    id = row_number(),
    age = Age,
    african_american = yes_no(AA),
    family_history = yes_no(FamHx),
    preop_psa = PreopPSA,
    organ_confined = yes_no(OrganConfined),
    rbc_storage = c("younger", "middle", "older")[RBC.Age.Group],
    recurrence = Recurrence,
    months = TimeToRecurrence
  ) %>%
  write_csv("data/prostate.csv")
