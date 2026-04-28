############################################################
# Car dependency + left-right ideology → transport policy support
# Models run separately for Berlin and Paris
############################################################

library(dplyr)
library(broom)
library(tidyr)
library(ggplot2)

############################################################
# 1. Prepare ideology variable
############################################################

df_edit <- df_edit %>%
  mutate(
    left_right = ifelse(P12r1 == 99, NA, P12r1),
    C16 = ifelse(C16 == 6, NA, C16)
  )

############################################################
# 2. Split data by city
############################################################

df_berlin <- df_edit %>% filter(market == 1)
df_paris  <- df_edit %>% filter(market == 2)

############################################################
# 3. Run combined models
############################################################

# Berlin
model_B_cd_lr_speed      <- lm(C17r1 ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)
model_B_cd_lr_tax        <- lm(C17r2 ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)
model_B_cd_lr_env        <- lm(C17r3 ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)
model_B_cd_lr_bike       <- lm(C17r4 ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)
model_B_cd_lr_pt         <- lm(C17r5 ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)
model_B_cd_lr_parking    <- lm(C17r6 ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)
model_B_cd_lr_congestion <- lm(C2    ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)
model_B_cd_lr_lez        <- lm(C16   ~ car_dependency + left_right + rec_age + income + City_center, data = df_berlin)

# Paris
model_P_cd_lr_speed      <- lm(C17r1 ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)
model_P_cd_lr_tax        <- lm(C17r2 ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)
model_P_cd_lr_env        <- lm(C17r3 ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)
model_P_cd_lr_bike       <- lm(C17r4 ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)
model_P_cd_lr_pt         <- lm(C17r5 ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)
model_P_cd_lr_parking    <- lm(C17r6 ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)
model_P_cd_lr_congestion <- lm(C2    ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)
model_P_cd_lr_lez        <- lm(C16   ~ car_dependency + left_right + rec_age + income + City_center, data = df_paris)

############################################################
# 4. Extract car dependency coefficient
############################################################

extract_cd_lr <- function(model, policy, city) {
  tidy(model, conf.int = TRUE) %>%
    filter(term == "car_dependency") %>%
    mutate(policy = policy, city = city) %>%
    select(policy, city, estimate, conf.low, conf.high, p.value)
}

results_cd_lr <- bind_rows(
  extract_cd_lr(model_B_cd_lr_speed, "30 km/h speed limits", "Berlin"),
  extract_cd_lr(model_P_cd_lr_speed, "30 km/h speed limits", "Paris"),
  
  extract_cd_lr(model_B_cd_lr_tax, "Registration tax", "Berlin"),
  extract_cd_lr(model_P_cd_lr_tax, "Registration tax", "Paris"),
  
  extract_cd_lr(model_B_cd_lr_env, "Environmental standards", "Berlin"),
  extract_cd_lr(model_P_cd_lr_env, "Environmental standards", "Paris"),
  
  extract_cd_lr(model_B_cd_lr_bike, "Bike lanes", "Berlin"),
  extract_cd_lr(model_P_cd_lr_bike, "Bike lanes", "Paris"),
  
  extract_cd_lr(model_B_cd_lr_pt, "Public transport", "Berlin"),
  extract_cd_lr(model_P_cd_lr_pt, "Public transport", "Paris"),
  
  extract_cd_lr(model_B_cd_lr_parking, "Parking fees", "Berlin"),
  extract_cd_lr(model_P_cd_lr_parking, "Parking fees", "Paris"),
  
  extract_cd_lr(model_B_cd_lr_congestion, "Congestion charge", "Berlin"),
  extract_cd_lr(model_P_cd_lr_congestion, "Congestion charge", "Paris"),
  
  extract_cd_lr(model_B_cd_lr_lez, "Low-emission zone", "Berlin"),
  extract_cd_lr(model_P_cd_lr_lez, "Low-emission zone", "Paris")
)

############################################################
# 5. Simple summary table
############################################################

table_cd_lr <- results_cd_lr %>%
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

table_cd_lr

write.csv(table_cd_lr, "car_dependency_holding_ideology_constant.csv", row.names = FALSE)

############################################################
# 6. Plot car dependency effect while holding ideology constant
############################################################

policy_order <- results_cd_lr %>%
  group_by(policy) %>%
  summarise(avg = mean(estimate, na.rm = TRUE)) %>%
  arrange(avg) %>%
  pull(policy)

results_cd_lr <- results_cd_lr %>%
  mutate(policy = factor(policy, levels = policy_order))

p_cd_lr <- ggplot(results_cd_lr, aes(x = estimate, y = policy, shape = city)) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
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
  scale_shape_manual(values = c("Berlin" = 16, "Paris" = 17)) +
  labs(
    title = "Effect of Car Dependency on Transport Policy Support",
    subtitle = "OLS coefficients controlling for ideology, age, income, and city-centre residence",
    x = "Coefficient for car dependency",
    y = NULL,
    shape = NULL,
    caption = "Models additionally control for left–right self-placement."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey85"),
    panel.grid.minor = element_blank(),
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(size = 9, color = "grey35", hjust = 0)
  )

p_cd_lr

ggsave("car_dependency_holding_ideology_constant.png", p_cd_lr, width = 8, height = 5.5, dpi = 300)
ggsave("car_dependency_holding_ideology_constant.pdf", p_cd_lr, width = 8, height = 5.5)