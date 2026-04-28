############################################################
# Hierarchy index and transport policy support
############################################################

library(dplyr)
library(modelsummary)

############################################################
# 1. Build Hierarchy Index
############################################################

df_edit <- df_edit %>%
  mutate(
    # Reverse pro-equality items so that higher values = more hierarchical
    P2r2_rev = 8 - P2r2,
    P2r3_rev = 8 - P2r3,
    P2r4_rev = 8 - P2r4,
    
    # Higher = more hierarchical / anti-egalitarian
    hierarchy_index = rowMeans(
      cbind(P2r1, P2r5, P2r6, P2r2_rev, P2r3_rev, P2r4_rev),
      na.rm = TRUE
    ),
    
    # Clean low-emission zone: 6 = "I don't know" -> missing
    C16 = ifelse(C16 == 6, NA, C16)
  )

# Optional check
summary(df_edit$hierarchy_index)

############################################################
# 2. Split data by city
############################################################

df_berlin <- df_edit %>% filter(market == 1)
df_paris  <- df_edit %>% filter(market == 2)

############################################################
# 3. Berlin models
############################################################

model_B_h_speed <- lm(C17r1 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)
model_B_h_tax <- lm(C17r2 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)
model_B_h_env <- lm(C17r3 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)
model_B_h_bike <- lm(C17r4 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)
model_B_h_pt <- lm(C17r5 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)
model_B_h_parking <- lm(C17r6 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)
model_B_h_congestion <- lm(C2 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)
model_B_h_lez <- lm(C16 ~ hierarchy_index + rec_age + income + City_center, data = df_berlin)

############################################################
# 4. Paris models
############################################################

model_P_h_speed <- lm(C17r1 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)
model_P_h_tax <- lm(C17r2 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)
model_P_h_env <- lm(C17r3 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)
model_P_h_bike <- lm(C17r4 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)
model_P_h_pt <- lm(C17r5 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)
model_P_h_parking <- lm(C17r6 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)
model_P_h_congestion <- lm(C2 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)
model_P_h_lez <- lm(C16 ~ hierarchy_index + rec_age + income + City_center, data = df_paris)

############################################################
# 5. Regression table
############################################################

modelsummary(
  list(
    "Berlin – 30 km/h speed limits" = model_B_h_speed,
    "Paris – 30 km/h speed limits" = model_P_h_speed,
    "Berlin – Registration tax" = model_B_h_tax,
    "Paris – Registration tax" = model_P_h_tax,
    "Berlin – Environmental standards" = model_B_h_env,
    "Paris – Environmental standards" = model_P_h_env,
    "Berlin – Bike lanes" = model_B_h_bike,
    "Paris – Bike lanes" = model_P_h_bike,
    "Berlin – Public transport" = model_B_h_pt,
    "Paris – Public transport" = model_P_h_pt,
    "Berlin – Parking fees" = model_B_h_parking,
    "Paris – Parking fees" = model_P_h_parking,
    "Berlin – Congestion charge" = model_B_h_congestion,
    "Paris – Congestion charge" = model_P_h_congestion,
    "Berlin – Low-emission zone" = model_B_h_lez,
    "Paris – Low-emission zone" = model_P_h_lez
  ),
  stars = TRUE
)

############################################################
# 6. Optional: inspect one model
############################################################

summary(model_B_h_bike)


############################################################
# Visualize: hierarchy results table + coefficient plot
############################################################

library(broom)
library(dplyr)
library(tidyr)
library(ggplot2)

############################################################
# 1. Function to extract hierarchy coefficient
############################################################

extract_coef <- function(model, var_name, policy, city) {
  tidy(model, conf.int = TRUE) %>%
    filter(term == var_name) %>%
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
    select(policy, city, estimate, conf.low, conf.high, p.value, result)
}

############################################################
# 2. Extract hierarchy results
############################################################

hierarchy_results <- bind_rows(
  extract_coef(model_B_h_speed, "hierarchy_index", "30 km/h speed limits", "Berlin"),
  extract_coef(model_P_h_speed, "hierarchy_index", "30 km/h speed limits", "Paris"),
  
  extract_coef(model_B_h_tax, "hierarchy_index", "Registration tax", "Berlin"),
  extract_coef(model_P_h_tax, "hierarchy_index", "Registration tax", "Paris"),
  
  extract_coef(model_B_h_env, "hierarchy_index", "Environmental standards", "Berlin"),
  extract_coef(model_P_h_env, "hierarchy_index", "Environmental standards", "Paris"),
  
  extract_coef(model_B_h_bike, "hierarchy_index", "Bike lanes", "Berlin"),
  extract_coef(model_P_h_bike, "hierarchy_index", "Bike lanes", "Paris"),
  
  extract_coef(model_B_h_pt, "hierarchy_index", "Public transport", "Berlin"),
  extract_coef(model_P_h_pt, "hierarchy_index", "Public transport", "Paris"),
  
  extract_coef(model_B_h_parking, "hierarchy_index", "Parking fees", "Berlin"),
  extract_coef(model_P_h_parking, "hierarchy_index", "Parking fees", "Paris"),
  
  extract_coef(model_B_h_congestion, "hierarchy_index", "Congestion charge", "Berlin"),
  extract_coef(model_P_h_congestion, "hierarchy_index", "Congestion charge", "Paris"),
  
  extract_coef(model_B_h_lez, "hierarchy_index", "Low-emission zone", "Berlin"),
  extract_coef(model_P_h_lez, "hierarchy_index", "Low-emission zone", "Paris")
)

############################################################
# 3. Simple table for thesis
############################################################

hierarchy_table <- hierarchy_results %>%
  select(policy, city, result) %>%
  pivot_wider(names_from = city, values_from = result)

print(hierarchy_table)

# Optional export without extra packages
write.csv(hierarchy_table, "hierarchy_summary_table.csv", row.names = FALSE)

############################################################
# 4. Order policies by average effect size
############################################################

policy_order <- hierarchy_results %>%
  group_by(policy) %>%
  summarise(avg_effect = mean(estimate, na.rm = TRUE)) %>%
  arrange(avg_effect) %>%
  pull(policy)

hierarchy_results <- hierarchy_results %>%
  mutate(policy = factor(policy, levels = policy_order))

############################################################
# 5. Coefficient plot
############################################################

p_hierarchy <- ggplot(
  hierarchy_results,
  aes(x = estimate, y = policy, shape = city)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    linewidth = 0.4,
    color = "grey50"
  ) +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.2,
    position = position_dodge(width = 0.5),
    linewidth = 0.5,
    color = "grey35",
    orientation = "y"
  ) +
  geom_point(
    position = position_dodge(width = 0.5),
    size = 2.6,
    color = "black"
  ) +
  scale_shape_manual(values = c("Berlin" = 16, "Paris" = 17)) +
  labs(
    title = "Effect of Hierarchical Worldview on Transport Policy Support",
    subtitle = "OLS coefficients with 95% confidence intervals",
    x = "Coefficient for hierarchy index",
    y = NULL,
    shape = NULL,
    caption = "Models control for age, household income, and city-centre residence."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(linewidth = 0.3, color = "grey85"),
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0)
  )

p_hierarchy

############################################################
# 6. Export figure
############################################################

ggsave(
  "hierarchy_transport_policy_coefficients.png",
  p_hierarchy,
  width = 8,
  height = 5.5,
  dpi = 300
)

ggsave(
  "hierarchy_transport_policy_coefficients.pdf",
  p_hierarchy,
  width = 8,
  height = 5.5
)