source("R/02_data_prep.R")

# Creating descriptive tables of M(SD) across rounds and conditions.

tab1 <- tidy_dat |> 
  group_by(round, treatment) |> 
  summarise(
    mean_score = mean(score, na.rm = TRUE),
    sd_score = sd(score, na.rm = TRUE)
  )

tab2 <- tidy_mot2  |> 
  group_by(round, treatment) |> 
  summarise(
    mean_mot = mean(motivation, na.rm = TRUE),
    sd_mot = sd(motivation, na.rm = TRUE)
  )

tab3 <- tidy_sle2  |> 
  group_by(round, treatment) |> 
  summarise(
    mean_sle = mean(sleep, na.rm = TRUE),
    sd_sle = sd(sleep, na.rm = TRUE)
  )

tab1 <- tab1 |> 
  mutate(score = paste0(
    round(mean_score, 2),
     " (",
     round(sd_score, 2),
     ")")) |> 
  select(-c(mean_score, sd_score))

tab2 <- tab2 |> 
  mutate(mot = paste0(
    round(mean_mot, 2),
     " (",
     round(sd_mot, 2),
     ")")) |> 
  select(-c(mean_mot, sd_mot))

tab3 <- tab3 |> 
  mutate(sle = paste0(
    round(mean_sle, 2),
     " (",
     round(sd_sle, 2),
     ")")) |> 
  select(-c(mean_sle, sd_sle))

tab_desc <- tab1 |> 
  add_column(tab2[,3]) |> 
  add_column(tab3[,3]) |> 
  ungroup() |> 
  mutate(
    treatment = ifelse(treatment == "C", "Control", "Knitting")
  )

library(gt)

tab_desc_gt <- tab_desc |>  
  gt() |> 
  cols_label(
    round = "Round", 
    treatment = "Treatment", 
    score = "Test score", 
    mot = "Motivation",
    sle = "Sleepiness"
  ) |> 
  tab_footnote(md("Table shows mean scores with standard deviations in brackets. *N* = 26."))

tab_desc_gt |> gtsave(filename = "img/descriptive.png")
tab_desc_gt |> gtsave(filename = "img/descriptive.docx")
tab_desc_gt |> gtsave(filename = "img/descriptive.html")
