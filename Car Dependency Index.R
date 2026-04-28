############################################################
# Build Car Dependency Index
############################################################

library(dplyr)

SIMONEDIT_final_data_congestion -> df_edit

df_edit <- df_edit %>%
  mutate(
    
    ########################################################
    # 1. Convert travel modes into car-use indicators
    ########################################################
    
    # Business travel: 1 = car-dependent, 0 = not
    car_business = case_when(
      M4 %in% c(1, 2) ~ 1,                  # Car or motorcycle
      M4 %in% c(3, 4, 5) ~ 0,              # Public transport, bike, walking
      TRUE ~ NA_real_
    ),
    
    # Personal travel: same logic
    car_personal = case_when(
      M5 %in% c(1, 2) ~ 1,
      M5 %in% c(3, 4, 5) ~ 0,
      TRUE ~ NA_real_
    ),
    
    ########################################################
    # 2. Clean and transform fuel budget
    ########################################################
    
    # Keep valid fuel values only
    fuel_budget = case_when(
      M2r1 >= 0 ~ M2r1,
      TRUE ~ NA_real_
    ),
    
    # Log-transform to reduce skew (important)
    fuel_log = log1p(fuel_budget),
    
    ########################################################
    # 3. Standardize all components
    ########################################################
    
    fuel_z = as.numeric(scale(fuel_log)),
    business_car_z = as.numeric(scale(car_business)),
    personal_car_z = as.numeric(scale(car_personal)),
    
    ########################################################
    # 4. Combine into a single index
    ########################################################
    
    car_dependency = rowMeans(
      cbind(fuel_z, business_car_z, personal_car_z),
      na.rm = TRUE
    )
  )

############################################################
# Optional: clean NaN values
############################################################

df_edit <- df_edit %>%
  mutate(
    car_dependency = ifelse(is.nan(car_dependency), NA, car_dependency)
  )

############################################################
# Optional: check distribution
############################################################

summary(df_edit$car_dependency)