source("R/02_data_prep.R")

library(brms)


## Bar plots ----

tidy_sle2 |> 
  ggplot(aes(x = sleep, fill = treatment)) + 
  geom_bar(position = "dodge")

tidy_sle2 |> 
  group_by(treatment) |> 
  count(sleep)

## Bayes analysis ----

# Model specification
model_sleep <- "sleep ~ round + treatment + sequence + (1|ID)"

# Priors
priors_sleep <- c(
  prior(normal(3, 1.5), class = "Intercept"),
  prior(normal(0, 0.5), class = "b"),
  prior(student_t(3, 0, 0.75), class = "sd"),
  prior(student_t(3, 0, 0.75), class = "sigma")
)

# Check priors ----
fit_prior_sleep <- brm(
  model_sleep,
  data = tidy_sle2,
  family = gaussian(),
  prior = priors_sleep,
  sample_prior = "only"
)

pp_check(fit_prior_sleep, type = "dens_overlay", ndraws = 50)

# Fit the model ----
fit_sleep <- brm(
  model_sleep,
  data = tidy_sle2,
  family = gaussian(),
  prior = priors_sleep,
  chains = 4, iter = 4000
)

plot(fit_sleep)

pp_check(fit_sleep, type = "dens_overlay", ndraws = 100)

plot(residuals(fit_sleep))

summary(fit_sleep)
bayes_R2(fit_sleep)

hypothesis(fit_sleep, "treatmentT = 0")

# Sensitivity check: Check the priors for robustness ----

priors_sleep_narrow <- c(
  prior(normal(3, 1.5), class = "Intercept"),
  prior(normal(0, 0.5), class = "b", coef = "round2"),
  prior(normal(0, 0.5), class = "b", coef = "sequenceTC"), 
  prior(normal(0, 0.25), class = "b", coef = "treatmentT"),
  prior(student_t(3, 0, 0.75), class = "sd"),
  prior(student_t(3, 0, 0.75), class = "sigma")
)

# the medium priors = the initial priors specified above.

priors_sleep_wide <- c(
  prior(normal(3, 1.5), class = "Intercept"),
  prior(normal(0, 0.5), class = "b", coef = "round2"),
  prior(normal(0, 0.5), class = "b", coef = "sequenceTC"), 
  prior(normal(0, 1.0), class = "b", coef = "treatmentT"),
  prior(student_t(3, 0, 0.75), class = "sd"),
  prior(student_t(3, 0, 0.75), class = "sigma")
)

fit_prior_sleep_narrow <- brm(
  formula = model_sleep,
  data = tidy_sle2,
  family = gaussian(),
  prior = priors_sleep_narrow,
  sample_prior = "only"
)

fit_prior_sleep_wide <- brm(
  formula = model_sleep,
  data = tidy_sle2,
  family = gaussian(),
  prior = priors_sleep_wide,
  sample_prior = "only"
)

pp_check(fit_prior_sleep, type = "dens_overlay", ndraws = 100)
pp_check(fit_prior_sleep_narrow, type = "dens_overlay", ndraws = 100)
pp_check(fit_prior_sleep_wide, type = "dens_overlay", ndraws = 100)

# Posterior check ----
fit_sleep_narrow <- brm(
  model_sleep,
  data = tidy_sle2,
  family = gaussian(),
  prior = priors_sleep_narrow,
  chains = 4,
  iter = 4000, 
  control = list(adapt_delta = 0.95)
)

fit_sleep_wide <- brm(
  model_sleep,
  data = tidy_sle2,
  family = gaussian(),
  prior = priors_sleep_wide,
  chains = 4,
  iter = 4000,
  control = list(adapt_delta = 0.95)
)

print(".................................")
summary(fit_sleep_narrow)
summary(fit_sleep)
summary(fit_sleep_wide)

hypothesis(fit_sleep_narrow, "treatmentT > 0")
hypothesis(fit_sleep, "treatmentT > 0")
hypothesis(fit_sleep_wide, "treatmentT > 0")
bayes_R2(fit_sleep)

# Check Bayes factor ----

# Fit the model
fit_sleep <- brm(
  model_sleep,
  data = tidy_sle2,
  family = gaussian(), 
  prior = priors_sleep,
  sample_prior = TRUE,
  save_pars = save_pars(all = TRUE),
  chains = 4,
  iter = 8000,
  control = list(adapt_delta = 0.95)
)

# The null model
model_sleep_null <- bf(sleep ~ round + sequence + (1|ID))

fit_sleep_null <- brm(
  model_sleep_null,
  data = tidy_sle2,
  family = gaussian(),
  prior = priors_sleep,
  sample_prior = TRUE,
  save_pars = save_pars(all = TRUE),
  chains = 4,
  iter = 8000,
  control = list(adapt_delta = 0.95)
)

bf_sleep <- bayes_factor(fit_sleep, fit_sleep_null)
bf_sleep