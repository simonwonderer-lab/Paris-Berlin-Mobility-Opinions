############################################################
# Controlled regression:
# Car dependency → Support for bike lanes
# Controls: age, income, city center
# Separate models for Berlin and Paris
############################################################

library(dplyr)
library(ggplot2)
library(broom)

############################################################
# 1. Build car dependency index
############################################################

df_edit <- df_edit %>%
  mutate(
    
    # Car use for business travel
    car_business = case_when(
      M4 %in% c(1, 2) ~ 1,
      M4 %in% c(3, 4, 5) ~ 0,
      TRUE ~ NA_real_
    ),
    
    # Car use for personal travel
    car_personal = case_when(
      M5 %in% c(1, 2) ~ 1,
      M5 %in% c(3, 4, 5) ~ 0,
      TRUE ~ NA_real_
    ),
    
    # Fuel budget
    fuel_budget = case_when(
      M2r1 >= 0 ~ M2r1,
      TRUE ~ NA_real_
    ),
    
    # Log-transform fuel spending to reduce skew
    fuel_log = log1p(fuel_budget),
    
    # Standardize components
    fuel_z = as.numeric(scale(fuel_log)),
    business_car_z = as.numeric(scale(car_business)),
    personal_car_z = as.numeric(scale(car_personal)),
    
    # Car dependency index
    car_dependency = rowMeans(
      cbind(fuel_z, business_car_z, personal_car_z),
      na.rm = TRUE
    )
  )

############################################################
# 2. Clean bike lane outcome and city variable
############################################################

df_edit <- df_edit %>%
  mutate(
    bike_lanes = ifelse(C17r4 == 99, NA, C17r4),
    
    city = case_when(
      market == 1 ~ "Berlin",
      market == 2 ~ "Paris",
      TRUE ~ NA_character_
    )
  )

############################################################
# 3. Run controlled regressions separately by city
############################################################

model_bike_berlin <- lm(
  bike_lanes ~ car_dependency + rec_age + income + City_center,
  data = df_edit %>% filter(city == "Berlin")
)

model_bike_paris <- lm(
  bike_lanes ~ car_dependency + rec_age + income + City_center,
  data = df_edit %>% filter(city == "Paris")
)

############################################################
# 4. View model summaries
############################################################

summary(model_bike_berlin)
summary(model_bike_paris)

############################################################
# 5. Extract only the car dependency coefficient
############################################################

bike_results <- bind_rows(
  tidy(model_bike_berlin) %>%
    filter(term == "car_dependency") %>%
    mutate(city = "Berlin"),
  
  tidy(model_bike_paris) %>%
    filter(term == "car_dependency") %>%
    mutate(city = "Paris")
)

bike_results

############################################################
# 6. Coefficient plot for car dependency effect
############################################################

ggplot(bike_results, aes(x = estimate, y = city, color = city)) +
  geom_point(size = 3) +
  geom_errorbarh(
    aes(
      xmin = estimate - 1.96 * std.error,
      xmax = estimate + 1.96 * std.error
    ),
    height = 0.2
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    title = "Car Dependency and Support for Bike Lanes",
    subtitle = "Controlling for age, income, and city-center residence",
    x = "Coefficient for car dependency",
    y = NULL
  ) +
  theme_minimal()