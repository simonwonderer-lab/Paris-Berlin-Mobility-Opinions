############################################################
# Trust index and transport policy support
# Excludes:
# - police (P10r4)
# - judiciary/legal system (P10r3)
# - climate-specific trust (P9r1)
############################################################

library(dplyr)
library(broom)
library(tidyr)
library(ggplot2)

############################################################
# 1. Build Trust Index
############################################################

df_edit <- df_edit %>%
  mutate(
    # General political/institutional trust only
    trust_index = rowMeans(
      cbind(
        P10r1,   # national parliament
        P10r2,   # city parliament
        P10r5,   # politicians
        P10r6,   # political parties
        P10r7,   # European Parliament
        P10r8,   # United Nations
        P10r9    # scientists
      ),
      na.rm = TRUE
    )
  )

# Check
summary(df_edit$trust_index)

############################################################
# 2. Split data
############################################################

df_berlin <- df_edit %>% filter(market == 1)
df_paris  <- df_edit %>% filter(market == 2)

############################################################
# 3. Run regressions
############################################################

run_models <- function(df) {
  list(
    speed = lm(C17r1 ~ trust_index + rec_age + income + City_center, data = df),
    tax = lm(C17r2 ~ trust_index + rec_age + income + City_center, data = df),
    env = lm(C17r3 ~ trust_index + rec_age + income + City_center, data = df),
    bike = lm(C17r4 ~ trust_index + rec_age + income + City_center, data = df),
    pt = lm(C17r5 ~ trust_index + rec_age + income + City_center, data = df),
    parking = lm(C17r6 ~ trust_index + rec_age + income + City_center, data = df),
    congestion = lm(C2 ~ trust_index + rec_age + income + City_center, data = df),
    lez = lm(C16 ~ trust_index + rec_age + income + City_center, data = df)
  )
}

models_B <- run_models(df_berlin)
models_P <- run_models(df_paris)

############################################################
# 4. Extract coefficients
############################################################

extract_coef <- function(model, policy, city) {
  tidy(model, conf.int = TRUE) %>%
    filter(term == "trust_index") %>%
    mutate(
      policy = policy,
      city = city,
      stars = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01  ~ "**",
        p.value < 0.05  ~ "*",
        p.value < 0.1   ~ "+",
        TRUE ~ ""
      ),
      result = paste0(round(estimate, 3), stars)
    ) %>%
    select(policy, city, estimate, conf.low, conf.high, result)
}

results_trust <- bind_rows(
  extract_coef(models_B$speed, "30 km/h speed limits", "Berlin"),
  extract_coef(models_P$speed, "30 km/h speed limits", "Paris"),
  extract_coef(models_B$tax, "Registration tax", "Berlin"),
  extract_coef(models_P$tax, "Registration tax", "Paris"),
  extract_coef(models_B$env, "Environmental standards", "Berlin"),
  extract_coef(models_P$env, "Environmental standards", "Paris"),
  extract_coef(models_B$bike, "Bike lanes", "Berlin"),
  extract_coef(models_P$bike, "Bike lanes", "Paris"),
  extract_coef(models_B$pt, "Public transport", "Berlin"),
  extract_coef(models_P$pt, "Public transport", "Paris"),
  extract_coef(models_B$parking, "Parking fees", "Berlin"),
  extract_coef(models_P$parking, "Parking fees", "Paris"),
  extract_coef(models_B$congestion, "Congestion charge", "Berlin"),
  extract_coef(models_P$congestion, "Congestion charge", "Paris"),
  extract_coef(models_B$lez, "Low-emission zone", "Berlin"),
  extract_coef(models_P$lez, "Low-emission zone", "Paris")
)

############################################################
# 5. Table
############################################################

table_trust <- results_trust %>%
  select(policy, city, result) %>%
  pivot_wider(names_from = city, values_from = result)

print(table_trust)
write.csv(table_trust, "trust_summary.csv", row.names = FALSE)
############################################################
# 6. Plot
############################################################

policy_order <- results_trust %>%
  group_by(policy) %>%
  summarise(avg = mean(estimate, na.rm = TRUE)) %>%
  arrange(avg) %>%
  pull(policy)

results_trust <- results_trust %>%
  mutate(policy = factor(policy, levels = policy_order))

p_trust <- ggplot(results_trust, aes(x = estimate, y = policy, shape = city)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.2,
    position = position_dodge(0.5),
    orientation = "y"
  ) +
  geom_point(position = position_dodge(0.5), size = 2.5) +
  scale_shape_manual(values = c(16, 17)) +
  labs(
    title = "Effect of Institutional Trust on Transport Policy Support",
    subtitle = "OLS coefficients with 95% confidence intervals",
    x = "Coefficient for trust index",
    y = NULL
  ) +
  theme_minimal()

p_trust