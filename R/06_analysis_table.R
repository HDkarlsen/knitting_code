source("R/02_data_prep.R")
source("R/03_data_analysis_h1.R")
source("R/04_data_analysis_h2.R")
source("R/05_data_analysis_h3.R")

# ---- Create table showing regression results ----

library(gt)

coef_score <- fixef(fit_score) |> 
  as.data.frame() |> 
  rownames_to_column(var = "Predictor") |> 
  tibble() |> 
  mutate(
    Predictor = case_when(
      Predictor == "round2" ~ "Round 2 vs. 1",
      Predictor == "treatmentT" ~ "Knitting vs. not knitting", 
      Predictor == "sequenceTC" ~ "Knitting first vs. last",
      TRUE ~ Predictor
    ),
    CI = paste0("[", round(Q2.5, 2), ", ", round(Q97.5, 2), "]")
  ) |> 
  select(-c(Q2.5, Q97.5))

coef_mot <- fixef(fit_motivation) |> 
  as.data.frame() |> 
  rownames_to_column(var = "Predictor") |> 
  tibble() |> 
  mutate(
    Predictor = case_when(
      Predictor == "round2" ~ "Round 2 vs. 1",
      Predictor == "treatmentT" ~ "Knitting vs. not knitting", 
      Predictor == "sequenceTC" ~ "Knitting first vs. last",
      TRUE ~ Predictor
    ),
    CI = paste0("[", round(Q2.5, 2), ", ", round(Q97.5, 2), "]")
  ) |> 
  select(-c(Q2.5, Q97.5))

coef_sle <- fixef(fit_sleep) |> 
  as.data.frame() |> 
  rownames_to_column(var = "Predictor") |> 
  tibble() |> 
  mutate(
    Predictor = case_when(
      Predictor == "round2" ~ "Round 2 vs. 1",
      Predictor == "treatmentT" ~ "Knitting vs. not knitting", 
      Predictor == "sequenceTC" ~ "Knitting first vs. last",
      TRUE ~ Predictor
    ),
    CI = paste0("[", round(Q2.5, 2), ", ", round(Q97.5, 2), "]")
  ) |> 
  select(-c(Q2.5, Q97.5))

tbl_analysis <- coef_score |> 
  add_row(coef_mot) |> 
  add_row(coef_sle) |> 
  gt() |> 
  fmt_number(c(Estimate, Est.Error), decimals = 2) |> 
  cols_label(
    # Estimate = "b", 
    Estimate = "β",
    Est.Error = "SE") |> 
  tab_row_group(
    "Outcome: Sleepiness", 
    rows = 9:12
  ) |> 
  tab_row_group(
    "Outcome: Motivation", 
    rows = 5:8
  ) |> 
  tab_row_group(
    "Outcome: Test score", 
    rows = 1:4
  ) |> 
  tab_footnote(md("*N* = 26. *CI* = 95% Credibility interval."))
tbl_analysis

tbl_analysis |> gtsave(filename = "img/analysis.png")
tbl_analysis |> gtsave(filename = "img/analysis.docx")
tbl_analysis |> gtsave(filename = "img/analysis.html")

