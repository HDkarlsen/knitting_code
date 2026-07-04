source("R/02_data_prep.R")

library(brms)

# ---- Motivation ----

## Bar plots
tidy_mot2 |> 
  ggplot(aes(x = motivation, fill = treatment)) + 
  geom_bar(position = "dodge")

tidy_mot2 |> 
  group_by(treatment) |> 
  count(motivation)

## Bayes analysis ----

# Model specification
model_motivation <- "motivation ~ round + treatment + sequence + (1|ID)"

# Priors
priors_motivation <- c(
    prior(normal(4, 1), class = "Intercept"),
    prior(normal(0, 0.5), class = "b"),
    prior(student_t(3, 0, 1), class = "sd"),
    prior(student_t(3, 0, 1), class = "sigma")
)

# Check priors ----
fit_prior_motivation <- brm(
  model_motivation,
  data = tidy_mot2,
  family = gaussian(),
  prior = priors_motivation,
  sample_prior = "only"
)

pp_check(fit_prior_motivation, type = "dens_overlay", ndraws = 100)

# Fit the model ----
fit_motivation <- brm(
  model_motivation,
  data = tidy_mot2,
  family = gaussian(),
  prior = priors_motivation,
  chains = 4, iter = 4000
)

plot(fit_motivation)

pp_check(fit_motivation, type = "dens_overlay", ndraws = 100)

plot(residuals(fit_motivation))

summary(fit_motivation)
bayes_R2(fit_motivation)

# Sensitivity check: Check the priors for robustness ----

priors_motivation_narrow <- c(
  prior(normal(4, 1), class = "Intercept"),
  prior(normal(0, 0.5), class = "b", coef = "round2"),
  prior(normal(0, 0.5), class = "b", coef = "sequenceTC"), 
  prior(normal(0, 0.25), class = "b", coef = "treatmentT"),
  prior(student_t(3, 0, 1), class = "sd"),
  prior(student_t(3, 0, 1), class = "sigma")
)

# the medium priors = the initial priors specified above.

priors_motivation_wide <- c(
  prior(normal(4, 1), class = "Intercept"),
  prior(normal(0, 0.5), class = "b", coef = "round2"),
  prior(normal(0, 0.5), class = "b", coef = "sequenceTC"),
  prior(normal(0, 1.0), class = "b", coef = "treatmentT"),
  prior(student_t(3, 0, 1), class = "sd"),
  prior(student_t(3, 0, 1), class = "sigma")
)

fit_prior_motivation_narrow <- brm(
  formula = model_motivation,
  data = tidy_mot2,
  family = gaussian(),
  prior = priors_motivation_narrow,
  sample_prior = "only"
)

fit_prior_motivation_wide <- brm(
  formula = model_motivation,
  data = tidy_mot2,
  family = gaussian(),
  prior = priors_motivation_wide,
  sample_prior = "only"
)

pp_check(fit_prior_motivation, type = "dens_overlay", ndraws = 100)
pp_check(fit_prior_motivation_narrow, type = "dens_overlay", ndraws = 100)
pp_check(fit_prior_motivation_wide, type = "dens_overlay", ndraws = 100)

# Posterior check ----
fit_motivation_narrow <- brm(
  model_motivation,
  data = tidy_mot2,
  family = gaussian(),
  prior = priors_motivation_narrow,
  chains = 4,
  iter = 4000, 
  control = list(adapt_delta = 0.95)
)

fit_motivation_wide <- brm(
  model_motivation,
  data = tidy_mot2,
  family = gaussian(),
  prior = priors_motivation_wide,
  chains = 4,
  iter = 4000,
  control = list(adapt_delta = 0.95)
)

print(".................................")
summary(fit_motivation_narrow)
summary(fit_motivation)
summary(fit_motivation_wide)

hypothesis(fit_motivation_narrow, "treatmentT > 0")
hypothesis(fit_motivation, "treatmentT > 0")
hypothesis(fit_motivation_wide, "treatmentT > 0")
bayes_R2(fit_motivation)

# Check Bayes factor ----

# Fit the model
fit_motivation <- brm(
  model_motivation,
  data = tidy_mot2,
  family = gaussian(), 
  prior = priors_motivation,
  sample_prior = TRUE,
  save_pars = save_pars(all = TRUE),
  chains = 4,
  iter = 8000
)

# The null model
model_motivation_null <- bf(motivation ~ round + sequence + (1|ID))

fit_motivation_null <- brm(
  model_motivation_null,
  data = tidy_mot2,
  family = gaussian(),
  prior = priors_motivation,
  sample_prior = TRUE,
  save_pars = save_pars(all = TRUE),
  chains = 4,
  iter = 8000,
  control = list(adapt_delta = 0.95)
)

bf_motivation <- bayes_factor(fit_motivation, fit_motivation_null)
bf_motivation
