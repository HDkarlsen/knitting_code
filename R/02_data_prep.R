source("R/01_import_data.R")

library(haven)

# The file is in the wide format, so we change it to long format
# And also recode some variables to be consistent.
# Note that the naming schemes for variables were slightly inconsistent, 
# so we change them to be more consistent here.  

# Change 0 = control, 1 = treatment.
dat <- dat |> 
  mutate(
    across(c(Strikker, O2R2Strikker, B2Strikker, R1O1Strikker, R2O1Strikker, R1O2Strikker), 
  \(x) case_when(
    x == 1 ~ "C",
    x == 2 ~ "T",
    TRUE ~ NA_character_
  ))
  ) |> 
  # Turn into a factor
  mutate(
    across(c(Strikker, O2R2Strikker, B2Strikker, R1O1Strikker, R2O1Strikker, R1O2Strikker),
           \(x) factor(x, levels = c("C", "T"), ordered = FALSE)
          )
        )


# Some participants have filled out only one round's knitting condition. 
# They are consistent, so we can fill in the others.
dat[9, "B2Strikker"]   <- "C"
dat[9, "R2O1Strikker"] <- "C"
dat[17, "B2Strikker"] <- "T"
dat[20, "B2Strikker"] <- "C"
dat[20, "R2O1Strikker"] <- "C"
dat[24, "B2Strikker"] <- "T"

# Participant X is missing on their control round. So we remove theme.
dat <- dat |> filter(ID != "X")

# First: burnout lecture, then emotion lecture. 

dat <- dat |> 
  mutate(
    ID = factor(ID),
    sequence = paste0(Strikker, O2R2Strikker) 
  ) |> 
  rename(
    R1_score = USumRG, 
    R2_score = ESumRG
  )

# In the next part we prepare separate datasets for each hypothesis.
# The procedure is the same. 

# ---- Scores on test ----------------------------------------
# Pivoting scores to long.
dat_scores <- dat |> 
  select(ID, contains("score")) |> 
  pivot_longer(
    cols = c(R2_score, R1_score),
    names_to = "round",
    values_to = "score",
    names_transform = \(x) str_sub(x, 2, 2) |> 
      as.factor()
  )

# Pivoting control-treatment
dat_treatment <- dat |> 
  select(ID, Strikker, O2R2Strikker, sequence) |> 
  pivot_longer(
    cols = c(Strikker, O2R2Strikker), 
    names_to = "round",
    values_to = "treatment", 
    names_transform = \(x) as.factor(if_else(x == "Strikker", 1, 2))
  ) 
  
# Combining the two to get our tidy data.
tidy_dat <- dat_treatment |> 
  arrange(ID, round) |> 
  left_join(
    dat_scores,
    by = join_by(ID, round))


# Remove NA from dataset
tidy_dat <- tidy_dat |> 
  filter(str_detect(sequence, "NA", negate = TRUE))

# ---- Motivation --------------------------------------------
# Repeat the procedure, then append the column. 
# Pivoting scores
dat_motivation <- dat |> 
  rename(
    B1Motivasjon = Motivasjon
  ) |> 
  select(ID, contains("Motivasjon")) |> 
  pivot_longer(
    cols = all_of(matches("Motivasjon")),
    names_to = "round",
    values_to = "motivation"
  )

# Fixing a naming scheme for motivation measures. 
# R = round. O0, 1, 2 = baseline, oppfølging 1, 2
dat_motivation <- dat_motivation |> 
  mutate(
    round = str_remove(round, "Motivasjon")
  ) |> 
  mutate(
    round = case_when(
      str_detect(round, "B1") ~ "R1O0", 
      str_detect(round, "B2") ~ "R2O0", 
      str_detect(round, "O2R2") ~ "R2O2",
      TRUE ~ round
    )
  )

# Pivoting control-treatment
dat_treatment <- dat |> 
  select(ID, Strikker, O2R2Strikker, B2Strikker, R1O1Strikker, R2O1Strikker, R1O2Strikker, sequence) |> 
  pivot_longer(
    cols = all_of(matches("Strikker")), 
    names_to = "round",
    values_to = "treatment"
  ) |> 
  mutate(
    round = case_when(
      str_equal(round, "Strikker") ~ "R1O0", 
      str_detect(round, "R1O1") ~ "R1O1", 
      str_detect(round, "R1O2") ~ "R1O2", 
      str_detect(round, "B2") ~ "R2O0", 
      str_detect(round, "R2O1") ~ "R2O1", 
      str_detect(round, "O2R2") ~ "R2O2",
      TRUE ~ round
    )
  )
  
# Combinging the two to get our tidy data.
tidy_motivation <- dat_treatment |> 
  arrange(ID, round) |> 
  left_join(
    dat_motivation,
    by = join_by(ID, round))


# Remove NA from dataset
tidy_motivation <- tidy_motivation |> 
  filter(str_detect(sequence, "NA", negate = TRUE))

# Only motivation during the lecture
tidy_mot2 <- tidy_motivation |> 
  filter(round == "R1O1" | round == "R2O1") |> 
  mutate(
    round = factor(ifelse(round == "R1O1", 1, 2))
  )

# ---- Sleep -------------------------------------------------
dat_sleep <- dat |> 
  rename(
    B1Søvnighet = Søvnighet,
    R2O1Søvnighet= R201Søvnighet
  ) |> 
  select(ID, contains("Søvnighet")) |> 
  pivot_longer(
    cols = all_of(matches("Søvnighet")),
    names_to = "round",
    values_to = "sleep"
  )

# Fixing a naming scheme for stress measures. 
# R = round. O0, 1, 2 = baseline, oppfølging 1, 2
dat_sleep <- dat_sleep |> 
  mutate(
    round = str_remove(round, "Søvnighet")
  ) |> 
  mutate(
    round = case_when(
      str_detect(round, "B1") ~ "R1O0", 
      str_detect(round, "B2") ~ "R2O0", 
      str_detect(round, "O2R2") ~ "R2O2",
      TRUE ~ round
    )
  )

# Pivoting control-treatment 
# Re-using dat_treatment from above.
# Combinging the two dfs to get our tidy data.
tidy_sleep <- dat_treatment |> 
  arrange(ID, round) |> 
  left_join(
    dat_sleep,
    by = join_by(ID, round))

# Remove NA from dataset
tidy_sleep <- tidy_sleep |> 
  filter(str_detect(sequence, "NA", negate = TRUE))

# Only sleep during the lecture
tidy_sle2 <- tidy_sleep |> 
  filter(round == "R1O1" | round == "R2O1") |> 
  mutate(
    round = factor(ifelse(round == "R1O1", 1, 2))
  )

