############################################################
# Build Non-Car Mobility Index
############################################################

library(dplyr)

df_edit <- df_edit %>%
  mutate(
    ########################################################
    # 1. Convert travel modes into non-car indicators
    ########################################################
    
    # Business travel:
    # 1 = non-car mode, 0 = car/motorcycle
    noncar_business = case_when(
      M4 %in% c(3, 4, 5) ~ 1,      # public transport, bicycle, walking
      M4 %in% c(1, 2) ~ 0,         # car, motorcycle
      M4 %in% c(6, 7) ~ NA_real_,  # other, not applicable
      TRUE ~ NA_real_
    ),
    
    # Private travel:
    noncar_personal = case_when(
      M5 %in% c(3, 4, 5) ~ 1,
      M5 %in% c(1, 2) ~ 0,
      M5 %in% c(6, 7) ~ NA_real_,
      TRUE ~ NA_real_
    ),
    
    ########################################################
    # 2. Clean public transport access
    ########################################################
    
    # M8: 1 = very poor, 5 = excellent, 6 = don't know
    pt_access = case_when(
      M8 %in% 1:5 ~ M8,
      M8 == 6 ~ NA_real_,
      TRUE ~ NA_real_
    ),
    
    ########################################################
    # 3. Standardize components
    ########################################################
    
    noncar_business_z = as.numeric(scale(noncar_business)),
    noncar_personal_z = as.numeric(scale(noncar_personal)),
    pt_access_z = as.numeric(scale(pt_access)),
    
    ########################################################
    # 4. Combine into one index
    ########################################################
    
    noncar_mobility = rowMeans(
      cbind(noncar_business_z, noncar_personal_z, pt_access_z),
      na.rm = TRUE
    )
  ) %>%
  mutate(
    noncar_mobility = ifelse(is.nan(noncar_mobility), NA, noncar_mobility)
  )

############################################################
# Check distribution
############################################################

summary(df_edit$noncar_mobility)

############################################################
# NON-CAR MOBILITY → TRANSPORT POLICY SUPPORT
# Full workflow: regressions + table + plot
############################################################

library(dplyr)
library(broom)
library(tidyr)
library(ggplot2)

############################################################
# 1. Split data by city
############################################################

df_berlin <- df_edit %>% filter(market == 1)
df_paris  <- df_edit %>% filter(market == 2)

############################################################
# 2. Run regressions
############################################################

# Berlin
model_B_nc_speed      <- lm(C17r1 ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)
model_B_nc_tax        <- lm(C17r2 ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)
model_B_nc_env        <- lm(C17r3 ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)
model_B_nc_bike       <- lm(C17r4 ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)
model_B_nc_pt         <- lm(C17r5 ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)
model_B_nc_parking    <- lm(C17r6 ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)
model_B_nc_congestion <- lm(C2    ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)
model_B_nc_lez        <- lm(C16   ~ noncar_mobility + rec_age + income + City_center, data = df_berlin)

# Paris
model_P_nc_speed      <- lm(C17r1 ~ noncar_mobility + rec_age + income + City_center, data = df_paris)
model_P_nc_tax        <- lm(C17r2 ~ noncar_mobility + rec_age + income + City_center, data = df_paris)
model_P_nc_env        <- lm(C17r3 ~ noncar_mobility + rec_age + income + City_center, data = df_paris)
model_P_nc_bike       <- lm(C17r4 ~ noncar_mobility + rec_age + income + City_center, data = df_paris)
model_P_nc_pt         <- lm(C17r5 ~ noncar_mobility + rec_age + income + City_center, data = df_paris)
model_P_nc_parking    <- lm(C17r6 ~ noncar_mobility + rec_age + income + City_center, data = df_paris)
model_P_nc_congestion <- lm(C2    ~ noncar_mobility + rec_age + income + City_center, data = df_paris)
model_P_nc_lez        <- lm(C16   ~ noncar_mobility + rec_age + income + City_center, data = df_paris)

############################################################
# 3. Extract coefficients
############################################################

extract_nc <- function(model, policy, city) {
  tidy(model, conf.int = TRUE) %>%
    filter(term == "noncar_mobility") %>%
    mutate(policy = policy, city = city) %>%
    select(policy, city, estimate, conf.low, conf.high, p.value)
}

results_nc <- bind_rows(
  extract_nc(model_B_nc_speed, "30 km/h speed limits", "Berlin"),
  extract_nc(model_P_nc_speed, "30 km/h speed limits", "Paris"),
  
  extract_nc(model_B_nc_tax, "Registration tax", "Berlin"),
  extract_nc(model_P_nc_tax, "Registration tax", "Paris"),
  
  extract_nc(model_B_nc_env, "Environmental standards", "Berlin"),
  extract_nc(model_P_nc_env, "Environmental standards", "Paris"),
  
  extract_nc(model_B_nc_bike, "Bike lanes", "Berlin"),
  extract_nc(model_P_nc_bike, "Bike lanes", "Paris"),
  
  extract_nc(model_B_nc_pt, "Public transport", "Berlin"),
  extract_nc(model_P_nc_pt, "Public transport", "Paris"),
  
  extract_nc(model_B_nc_parking, "Parking fees", "Berlin"),
  extract_nc(model_P_nc_parking, "Parking fees", "Paris"),
  
  extract_nc(model_B_nc_congestion, "Congestion charge", "Berlin"),
  extract_nc(model_P_nc_congestion, "Congestion charge", "Paris"),
  
  extract_nc(model_B_nc_lez, "Low-emission zone", "Berlin"),
  extract_nc(model_P_nc_lez, "Low-emission zone", "Paris")
)

############################################################
# 4. Create simple results table
############################################################

results_nc_table <- results_nc %>%
  mutate(
    stars = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ "+",
      TRUE ~ ""
    ),
    coef = paste0(round(estimate, 3), stars)
  ) %>%
  select(policy, city, coef) %>%
  pivot_wider(names_from = city, values_from = coef)

# View table
results_nc_table

# Export
write.csv(results_nc_table, "noncar_mobility_results.csv", row.names = FALSE)

############################################################
# 5. Plot (same style as other figures)
############################################################

# Order policies
policy_order <- results_nc %>%
  group_by(policy) %>%
  summarise(avg = mean(estimate)) %>%
  arrange(avg) %>%
  pull(policy)

results_nc <- results_nc %>%
  mutate(policy = factor(policy, levels = policy_order))

p_nc <- ggplot(results_nc, aes(x = estimate, y = policy, shape = city)) +
  
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.2,
    position = position_dodge(0.5),
    orientation = "y",
    color = "grey35"
  ) +
  
  geom_point(
    position = position_dodge(0.5),
    size = 2.6,
    color = "black"
  ) +
  
  scale_shape_manual(values = c(16, 17)) +
  
  labs(
    title = "Effect of Non-Car Mobility on Transport Policy Support",
    subtitle = "OLS coefficients with 95% confidence intervals",
    x = "Coefficient for non-car mobility index",
    y = NULL,
    shape = NULL,
    caption = "Models control for age, household income, and city-centre residence."
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey85"),
    legend.position = "top",
    plot.title = element_text(face = "bold")
  )

p_nc

# Save plot
ggsave("noncar_mobility_plot.png", p_nc, width = 8, height = 5.5, dpi = 300)
ggsave("noncar_mobility_plot.pdf", p_nc, width = 8, height = 5.5)