
### Car Dependency Vs Transport Policy Regression ###

library(dplyr)
library(modelsummary)

############################################################
# Clean special cases
############################################################

df_edit <- df_edit %>%
  mutate(
    C16 = ifelse(C16 == 6, NA, C16)
  )

# Rebuild car dependency
df_edit <- df_edit %>%
  mutate(
    car_business = case_when(
      M4 %in% c(1, 2) ~ 1,
      M4 %in% c(3, 4, 5) ~ 0,
      TRUE ~ NA_real_
    ),
    
    car_personal = case_when(
      M5 %in% c(1, 2) ~ 1,
      M5 %in% c(3, 4, 5) ~ 0,
      TRUE ~ NA_real_
    ),
    
    fuel_budget = case_when(
      M2r1 >= 0 ~ M2r1,
      TRUE ~ NA_real_
    ),
    
    fuel_log = log1p(fuel_budget),
    
    fuel_z = as.numeric(scale(fuel_log)),
    business_car_z = as.numeric(scale(car_business)),
    personal_car_z = as.numeric(scale(car_personal)),
    
    car_dependency = rowMeans(
      cbind(fuel_z, business_car_z, personal_car_z),
      na.rm = TRUE
    )
  )

df_edit <- df_edit %>%
  mutate(
    car_dependency = ifelse(is.nan(car_dependency), NA, car_dependency)
  )
############################################################
# Split dataset
############################################################

df_berlin <- df_edit %>% filter(market == 1)
df_paris  <- df_edit %>% filter(market == 2)

############################################################
# BERLIN MODELS
############################################################

model_B_bike <- lm(C17r4 ~ car_dependency + rec_age + income + City_center, data = df_berlin)
model_B_parking <- lm(C17r6 ~ car_dependency + rec_age + income + City_center, data = df_berlin)
model_B_pt <- lm(C17r5 ~ car_dependency + rec_age + income + City_center, data = df_berlin)
model_B_speed <- lm(C17r1 ~ car_dependency + rec_age + income + City_center, data = df_berlin)
model_B_tax <- lm(C17r2 ~ car_dependency + rec_age + income + City_center, data = df_berlin)
model_B_env <- lm(C17r3 ~ car_dependency + rec_age + income + City_center, data = df_berlin)
model_B_congestion <- lm(C2 ~ car_dependency + rec_age + income + City_center, data = df_berlin)
model_B_lez <- lm(C16 ~ car_dependency + rec_age + income + City_center, data = df_berlin)

############################################################
# PARIS MODELS
############################################################

model_P_bike <- lm(C17r4 ~ car_dependency + rec_age + income + City_center, data = df_paris)
model_P_parking <- lm(C17r6 ~ car_dependency + rec_age + income + City_center, data = df_paris)
model_P_pt <- lm(C17r5 ~ car_dependency + rec_age + income + City_center, data = df_paris)
model_P_speed <- lm(C17r1 ~ car_dependency + rec_age + income + City_center, data = df_paris)
model_P_tax <- lm(C17r2 ~ car_dependency + rec_age + income + City_center, data = df_paris)
model_P_env <- lm(C17r3 ~ car_dependency + rec_age + income + City_center, data = df_paris)
model_P_congestion <- lm(C2 ~ car_dependency + rec_age + income + City_center, data = df_paris)
model_P_lez <- lm(C16 ~ car_dependency + rec_age + income + City_center, data = df_paris)

############################################################
# OUTPUT TABLES
############################################################

modelsummary(
  list(
    "Berlin – Bike lanes" = model_B_bike,
    "Paris – Bike lanes"  = model_P_bike,
    
    "Berlin – Parking fees" = model_B_parking,
    "Paris – Parking fees"  = model_P_parking,
    
    "Berlin – Public transport" = model_B_pt,
    "Paris – Public transport"  = model_P_pt,
    
    "Berlin – Speed limits" = model_B_speed,
    "Paris – Speed limits"  = model_P_speed,
    
    "Berlin – Car taxation" = model_B_tax,
    "Paris – Car taxation"  = model_P_tax,
    
    "Berlin – Environmental standards" = model_B_env,
    "Paris – Environmental standards"  = model_P_env,
    
    "Berlin – Congestion charge" = model_B_congestion,
    "Paris – Congestion charge"  = model_P_congestion,
    
    "Berlin – Low-emission zone" = model_B_lez,
    "Paris – Low-emission zone"  = model_P_lez
  ),
  stars = TRUE
)


############################################################
### Visualize ###
############################################################

library(broom)
library(dplyr)

# Function to extract car_dependency coefficient
get_coef <- function(model, policy, city) {
  tidy(model) %>%
    filter(term == "car_dependency") %>%
    mutate(
      policy = policy,
      city = city
    )
}

results <- bind_rows(
  get_coef(model_B_bike, "Bike lanes", "Berlin"),
  get_coef(model_P_bike, "Bike lanes", "Paris"),
  
  get_coef(model_B_parking, "Parking fees", "Berlin"),
  get_coef(model_P_parking, "Parking fees", "Paris"),
  
  get_coef(model_B_pt, "Public transport", "Berlin"),
  get_coef(model_P_pt, "Public transport", "Paris")
)

library(ggplot2)

ggplot(results, aes(x = estimate, y = policy, color = city)) +
  geom_point(position = position_dodge(width = 0.5), size = 3) +
  
  geom_errorbarh(
    aes(
      xmin = estimate - 1.96 * std.error,
      xmax = estimate + 1.96 * std.error
    ),
    height = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  
  geom_vline(xintercept = 0, linetype = "dashed") +
  
  labs(
    title = "Effect of Car Dependency on Transport Policy Support",
    x = "Coefficient (Effect Size)",
    y = "",
    color = "City"
  ) +
  
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    legend.position = "top"
  )

############################################################
### Visualize Official ###
############################################################

library(dplyr)
library(broom)
library(ggplot2)
library(forcats)

get_coef <- function(model, policy, city) {
  tidy(model, conf.int = TRUE) %>%
    filter(term == "car_dependency") %>%
    transmute(
      policy = policy,
      city = city,
      estimate = estimate,
      conf.low = conf.low,
      conf.high = conf.high,
      p.value = p.value
    )
}

coef_data <- bind_rows(
  get_coef(model_B_bike, "Bike lanes", "Berlin"),
  get_coef(model_P_bike, "Bike lanes", "Paris"),
  get_coef(model_B_parking, "Parking fees", "Berlin"),
  get_coef(model_P_parking, "Parking fees", "Paris"),
  get_coef(model_B_pt, "Public transport", "Berlin"),
  get_coef(model_P_pt, "Public transport", "Paris"),
  get_coef(model_B_speed, "30 km/h speed limits", "Berlin"),
  get_coef(model_P_speed, "30 km/h speed limits", "Paris"),
  get_coef(model_B_tax, "Registration tax", "Berlin"),
  get_coef(model_P_tax, "Registration tax", "Paris"),
  get_coef(model_B_env, "Environmental standards", "Berlin"),
  get_coef(model_P_env, "Environmental standards", "Paris"),
  get_coef(model_B_congestion, "Congestion charge", "Berlin"),
  get_coef(model_P_congestion, "Congestion charge", "Paris"),
  get_coef(model_B_lez, "Low-emission zone", "Berlin"),
  get_coef(model_P_lez, "Low-emission zone", "Paris")
)

### ordering ###

policy_order <- coef_data %>%
  group_by(policy) %>%
  summarise(avg_est = mean(estimate, na.rm = TRUE)) %>%
  arrange(avg_est) %>%
  pull(policy)

coef_data <- coef_data %>%
  mutate(policy = factor(policy, levels = policy_order))

### visualize ###
p <- ggplot(coef_data, aes(x = estimate, y = policy, shape = city)) +
  
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4, color = "grey50") +
  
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
    title = "Effect of Car Dependency on Transport Policy Support",
    subtitle = "OLS coefficients with 95% confidence intervals",
    x = "Coefficient (Car Dependency)",
    y = "",
    shape = ""
  ) +
  
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(linewidth = 0.3, color = "grey85"),
    legend.position = "top",
    plot.title = element_text(face = "bold")
  )


### export as PDF ###

setwd("/Users/simonwalker/Documents/Hertie/Masters Thesis/R Graphs /Regression Tables")
ggsave("car_dependency_coefficients.pdf", p, width = 8, height = 5.5, device = cairo_pdf)
ggsave("car_dependency_coefficients.png", p, width = 8, height = 5.5, dpi = 300)



