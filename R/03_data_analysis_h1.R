source("R/02_data_prep.R")

## Bar plots ----
tidy_dat |> 
  ggplot(aes(x = score, fill = treatment)) + 
  geom_bar(position = "dodge")

tidy_dat |> 
  group_by(score) |> 
  count(motivation)

## Bayes analysis ----

library(brms)

# Model specification
model_score <- "score ~ round + treatment + sequence + (1|ID)"

# Weakly informed priors
priors_score <- c(
  prior(normal(10, 1.5), class = "Intercept"),
  prior(normal(0, 0.5), class = "b"),          
  prior(student_t(3, 0, 1), class = "sd"),     
  prior(student_t(3, 0, 1), class = "sigma")   
)

# Check the fit of the priors. Ought to be reasonable. 
fit_prior_score <- brm(
  formula = model_score,
  data = tidy_dat,
  family = gaussian(),
  prior = priors_score,
  sample_prior = "only"
)

pp_check(fit_prior_score)

# Fit the model

fit_score <- brm(
  model_score,
  data = tidy_dat,
  family = gaussian(),
  prior = priors_score,
  chains = 4, iter = 4000,
  control = list(adapt_delta = 0.95)
)

# Check fit of model
plot(fit_score)

pp_check(fit_score, type = "dens_overlay", ndraws = 100)

# Interpret effect 
summary(fit_score)
bayes_R2(fit_score)


# Sensitivity analysis ----
# Vary the priors and check the effect on the model.
# get_prior(
#   model_score,
#   data = tidy_dat,
#   family = gaussian()
# )

priors_score_narrow <- c(
  prior(normal(10, 1.5), class = "Intercept"),
  prior(normal(0, 0.5), class = "b", coef = "round2"),
  prior(normal(0, 0.5), class = "b", coef = "sequenceTC"), 
  prior(normal(0, 0.25), class = "b", coef = "treatmentT"),
  prior(student_t(3, 0, 1), class = "sd"),
  prior(student_t(3, 0, 1), class = "sigma")
)

# the medium priors = the initial priors specified above.

priors_score_wide <- c(
  prior(normal(10, 1.5), class = "Intercept"),
  prior(normal(0, 0.5), class = "b", coef = "round2"),
  prior(normal(0, 0.5), class = "b", coef = "sequenceTC"),
  prior(normal(0, 1.0), class = "b", coef = "treatmentT"),
  prior(student_t(3, 0, 1), class = "sd"),
  prior(student_t(3, 0, 1), class = "sigma")
)

# Prior check

fit_prior_score_narrow <- brm(
  formula = model_score,
  data = tidy_dat,
  family = gaussian(),
  prior = priors_score_narrow,
  sample_prior = "only"
)

fit_prior_score_wide <- brm(
  formula = model_score,
  data = tidy_dat,
  family = gaussian(),
  prior = priors_score_wide,
  sample_prior = "only"
)

pp_check(fit_prior_score)
pp_check(fit_prior_score_narrow)
pp_check(fit_prior_score_wide)

# Posterior check
fit_score_narrow <- brm(
  model_score,
  data = tidy_dat,
  family = gaussian(),
  prior = priors_score_narrow,
  chains = 4,
  iter = 4000,
  control = list(adapt_delta = 0.95)
)

fit_score_wide <- brm(
  model_score,
  data = tidy_dat,
  family = gaussian(),
  prior = priors_score_wide,
  chains = 4,
  iter = 4000,
  control = list(adapt_delta = 0.95)
)

print(".................................")
summary(fit_score_narrow)
summary(fit_score)
summary(fit_score_wide)

hypothesis(fit_score_narrow, "treatmentT > 0")
hypothesis(fit_score, "treatmentT > 0")
hypothesis(fit_score_wide, "treatmentT > 0")

# Check Bayes factor ----

# Fit the model
fit_score <- brm(
  model_score,
  data = tidy_dat,
  family = gaussian(), 
  prior = priors_score,
  sample_prior = TRUE,
  save_pars = save_pars(all = TRUE),
  chains = 4,
  iter = 8000,
  control = list(adapt_delta = 0.95)
)

# The null model
model_score_null <- bf(score ~ round + sequence + (1|ID))

fit_score_null <- brm(
  model_score_null,
  data = tidy_dat,
  family = gaussian(),
  prior = priors_score,
  sample_prior = TRUE,
  save_pars = save_pars(all = TRUE),
  chains = 4,
  iter = 8000,
  control = list(adapt_delta = 0.95)
)

bf_score <- bayes_factor(fit_score, fit_score_null)
bf_score