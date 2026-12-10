############################################################
# Test of functional form in the full regression model
############################################################

# 1. Create dataset
# Same observations in all models

data_functional_form <- data_horsens_subdata_logprices %>%
  filter(
    Areal_Grund > 0,
    AarSidenOpførsel > 0,
    !is.na(Log_Prices),
    !is.na(Areal_Grund),
    !is.na(AarSidenOpførsel)
  ) %>%
  mutate(
    Areal_Grund_log = log(Areal_Grund),
    AarSidenOpfoersel_log = log(AarSidenOpførsel)
  )


# 2. Model 1: Both variables in levels
model_full_level <- lm(
  Log_Prices ~ .,
  data = data_functional_form %>%
    select(-Areal_Grund_log, -AarSidenOpfoersel_log)
)


# 3. Model 2: Ground area in log
model_full_log_grund <- lm(
  Log_Prices ~ .,
  data = data_functional_form %>%
    select(-Areal_Grund, -AarSidenOpfoersel_log)
)


# 4. Model 3: Age in log
model_full_log_alder <- lm(
  Log_Prices ~ .,
  data = data_functional_form %>%
    select(-AarSidenOpførsel, -Areal_Grund_log)
)


# 5. Model 4: Both variables in log
model_full_begge_log <- lm(
  Log_Prices ~ .,
  data = data_functional_form %>%
    select(-Areal_Grund, -AarSidenOpførsel)
)


# 6. Compare models using AIC and R-squared

comparison_full_models <- data.frame(
  Model = c(
    "Both in levels",
    "Ground area in log",
    "Age in log",
    "Both in log"
  ),
  AIC = c(
    AIC(model_full_level),
    AIC(model_full_log_grund),
    AIC(model_full_log_alder),
    AIC(model_full_begge_log)
  ),
  R_squared = c(
    summary(model_full_level)$r.squared,
    summary(model_full_log_grund)$r.squared,
    summary(model_full_log_alder)$r.squared,
    summary(model_full_begge_log)$r.squared
  ),
  Adjusted_R_squared = c(
    summary(model_full_level)$adj.r.squared,
    summary(model_full_log_grund)$adj.r.squared,
    summary(model_full_log_alder)$adj.r.squared,
    summary(model_full_begge_log)$adj.r.squared
  )
)

comparison_full_models <- comparison_full_models %>%
  arrange(AIC) %>%
  mutate(
    across(
      c(AIC, R_squared, Adjusted_R_squared),
      ~ round(.x, 4)
    )
  )

print(comparison_full_models)


# 7. Display summaries of all four models

summary(model_full_level)
summary(model_full_log_grund)
summary(model_full_log_alder)
summary(model_full_begge_log)
