############################################################
# Left-right self-placement and transport policy support
############################################################

library(dplyr)
library(modelsummary)

############################################################
# Prepare ideology variable and clean policy special case
############################################################

df_edit <- df_edit %>%
  mutate(
    left_right = P12r1,
    C16 = ifelse(C16 == 6, NA, C16)   # recode "don't know" on low-emission zone to NA
  )

############################################################
# Split data by city
############################################################

df_berlin <- df_edit %>% filter(market == 1)
df_paris  <- df_edit %>% filter(market == 2)

############################################################
# Berlin models
############################################################

model_B_lr_speed <- lm(C17r1 ~ left_right + rec_age + income + City_center, data = df_berlin)
model_B_lr_tax <- lm(C17r2 ~ left_right + rec_age + income + City_center, data = df_berlin)
model_B_lr_env <- lm(C17r3 ~ left_right + rec_age + income + City_center, data = df_berlin)
model_B_lr_bike <- lm(C17r4 ~ left_right + rec_age + income + City_center, data = df_berlin)
model_B_lr_pt <- lm(C17r5 ~ left_right + rec_age + income + City_center, data = df_berlin)
model_B_lr_parking <- lm(C17r6 ~ left_right + rec_age + income + City_center, data = df_berlin)
model_B_lr_congestion <- lm(C2 ~ left_right + rec_age + income + City_center, data = df_berlin)
model_B_lr_lez <- lm(C16 ~ left_right + rec_age + income + City_center, data = df_berlin)

############################################################
# Paris models
############################################################

model_P_lr_speed <- lm(C17r1 ~ left_right + rec_age + income + City_center, data = df_paris)
model_P_lr_tax <- lm(C17r2 ~ left_right + rec_age + income + City_center, data = df_paris)
model_P_lr_env <- lm(C17r3 ~ left_right + rec_age + income + City_center, data = df_paris)
model_P_lr_bike <- lm(C17r4 ~ left_right + rec_age + income + City_center, data = df_paris)
model_P_lr_pt <- lm(C17r5 ~ left_right + rec_age + income + City_center, data = df_paris)
model_P_lr_parking <- lm(C17r6 ~ left_right + rec_age + income + City_center, data = df_paris)
model_P_lr_congestion <- lm(C2 ~ left_right + rec_age + income + City_center, data = df_paris)
model_P_lr_lez <- lm(C16 ~ left_right + rec_age + income + City_center, data = df_paris)

############################################################
# Regression table
############################################################

modelsummary(
  list(
    "Berlin – 30 km/h speed limits" = model_B_lr_speed,
    "Paris – 30 km/h speed limits" = model_P_lr_speed,
    "Berlin – Registration tax" = model_B_lr_tax,
    "Paris – Registration tax" = model_P_lr_tax,
    "Berlin – Environmental standards" = model_B_lr_env,
    "Paris – Environmental standards" = model_P_lr_env,
    "Berlin – Bike lanes" = model_B_lr_bike,
    "Paris – Bike lanes" = model_P_lr_bike,
    "Berlin – Public transport" = model_B_lr_pt,
    "Paris – Public transport" = model_P_lr_pt,
    "Berlin – Parking fees" = model_B_lr_parking,
    "Paris – Parking fees" = model_P_lr_parking,
    "Berlin – Congestion charge" = model_B_lr_congestion,
    "Paris – Congestion charge" = model_P_lr_congestion,
    "Berlin – Low-emission zone" = model_B_lr_lez,
    "Paris – Low-emission zone" = model_P_lr_lez
  ),
  stars = TRUE
)

############################################################
# Extract key coefficients into a clean table
############################################################

library(broom)
library(dplyr)
library(tidyr)
library(writexl)
install.packages("writexl")

############################################################
# Function to extract one coefficient
############################################################

extract_coef <- function(model, var_name, policy, city) {
  tidy(model) %>%
    filter(term == var_name) %>%
    mutate(
      policy = policy,
      city = city,
      
      # Add significance stars
      stars = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01  ~ "**",
        p.value < 0.05  ~ "*",
        p.value < 0.1   ~ "+",
        TRUE ~ ""
      ),
      
      # Combine estimate + stars
      result = paste0(round(estimate, 3), stars)
    ) %>%
    select(policy, city, result)
}

############################################################
# Build table for LEFT-RIGHT ideology
############################################################

results_lr <- bind_rows(
  extract_coef(model_B_lr_bike, "left_right", "Bike lanes", "Berlin"),
  extract_coef(model_P_lr_bike, "left_right", "Bike lanes", "Paris"),
  
  extract_coef(model_B_lr_parking, "left_right", "Parking fees", "Berlin"),
  extract_coef(model_P_lr_parking, "left_right", "Parking fees", "Paris"),
  
  extract_coef(model_B_lr_pt, "left_right", "Public transport", "Berlin"),
  extract_coef(model_P_lr_pt, "left_right", "Public transport", "Paris"),
  
  extract_coef(model_B_lr_speed, "left_right", "30 km/h speed limits", "Berlin"),
  extract_coef(model_P_lr_speed, "left_right", "30 km/h speed limits", "Paris"),
  
  extract_coef(model_B_lr_tax, "left_right", "Registration tax", "Berlin"),
  extract_coef(model_P_lr_tax, "left_right", "Registration tax", "Paris"),
  
  extract_coef(model_B_lr_env, "left_right", "Environmental standards", "Berlin"),
  extract_coef(model_P_lr_env, "left_right", "Environmental standards", "Paris"),
  
  extract_coef(model_B_lr_congestion, "left_right", "Congestion charge", "Berlin"),
  extract_coef(model_P_lr_congestion, "left_right", "Congestion charge", "Paris"),
  
  extract_coef(model_B_lr_lez, "left_right", "Low-emission zone", "Berlin"),
  extract_coef(model_P_lr_lez, "left_right", "Low-emission zone", "Paris")
)

############################################################
# Reshape into final table
############################################################

table_lr <- results_lr %>%
  pivot_wider(names_from = city, values_from = result)

############################################################
# View table
############################################################

print(table_lr)

############################################################
# Export to Excel (for thesis use)
############################################################

write_xlsx(table_lr, "left_right_summary.xlsx")
