############################################################
# Nature index and transport policy support
############################################################

library(dplyr)
library(broom)
library(tidyr)
library(ggplot2)

############################################################
# 1. Build Nature Index
############################################################

df_edit <- df_edit %>%
  mutate(
    # Reverse anthropocentric items (so higher = pro-nature)
    P3_P8P3_rev = 8 - P3_P8P3,  # humans can reshape nature
    P3_P8P6_rev = 8 - P3_P8P6,  # nature is robust
    P3_P8P7_rev = 8 - P3_P8P7,  # humans should dominate nature
    
    # Keep pro-environmental items as is
    nature_index = rowMeans(
      cbind(
        P3_P8P3_rev,
        P3_P8P4,   # humans abuse planet
        P3_P8P5,   # equal rights for nature
        P3_P8P6_rev,
        P3_P8P7_rev,
        P3_P8P8    # nature fragile
      ),
      na.rm = TRUE
    )
  )

# Check
summary(df_edit$nature_index)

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
    speed = lm(C17r1 ~ nature_index + rec_age + income + City_center, data = df),
    tax = lm(C17r2 ~ nature_index + rec_age + income + City_center, data = df),
    env = lm(C17r3 ~ nature_index + rec_age + income + City_center, data = df),
    bike = lm(C17r4 ~ nature_index + rec_age + income + City_center, data = df),
    pt = lm(C17r5 ~ nature_index + rec_age + income + City_center, data = df),
    parking = lm(C17r6 ~ nature_index + rec_age + income + City_center, data = df),
    congestion = lm(C2 ~ nature_index + rec_age + income + City_center, data = df),
    lez = lm(C16 ~ nature_index + rec_age + income + City_center, data = df)
  )
}

models_B <- run_models(df_berlin)
models_P <- run_models(df_paris)

############################################################
# 4. Extract coefficients
############################################################

extract_coef <- function(model, policy, city) {
  tidy(model, conf.int = TRUE) %>%
    filter(term == "nature_index") %>%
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

results_nat <- bind_rows(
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
# 5. Simple table
############################################################

table_nat <- results_nat %>%
  select(policy, city, result) %>%
  pivot_wider(names_from = city, values_from = result)

print(table_nat)

write.csv(table_nat, "nature_summary.csv", row.names = FALSE)

############################################################
# 6. Plot
############################################################

policy_order <- results_nat %>%
  group_by(policy) %>%
  summarise(avg = mean(estimate)) %>%
  arrange(avg) %>%
  pull(policy)

results_nat <- results_nat %>%
  mutate(policy = factor(policy, levels = policy_order))

p_nat <- ggplot(results_nat, aes(x = estimate, y = policy, shape = city)) +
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
    title = "Effect of Pro-Environmental Values on Transport Policy Support",
    subtitle = "OLS coefficients with 95% confidence intervals",
    x = "Coefficient for nature index",
    y = NULL
  ) +
  theme_minimal()

p_nat

ggsave("nature_plot.png", p_nat, width = 8, height = 5.5, dpi = 300)