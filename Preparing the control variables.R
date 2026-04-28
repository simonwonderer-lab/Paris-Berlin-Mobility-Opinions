
### Preparing the control variables ###

library(dplyr)

df_edit <- SIMONEDIT_final_data_congestion

df_edit <- df_edit %>%
  mutate(
    # Age: ordered factor
    rec_age = factor(
      rec_age,
      levels = 1:5,
      labels = c("18-29", "30-39", "40-49", "50-59", "60-69"),
      ordered = TRUE
    ),
    
    # Clean city-center variable in case of extra spaces/casing differences
    `City center` = trimws(as.character(`City center`)),
    `City center` = case_when(
      `City center` %in% c("Center", "center") ~ "Center",
      `City center` %in% c("Non-center", "non-center", "Non center", "non center") ~ "Non-center",
      TRUE ~ NA_character_
    ),
    
    # City center: factor with Non-center as reference category
    City_center = factor(
      `City center`,
      levels = c("Non-center", "Center")
    ),
    
    # Income: set refusal category (15) to missing, then make ordered factor
    income = ifelse(B7 == 15, NA, B7),
    income = factor(
      income,
      levels = 1:14,
      labels = c(
        "<500 EUR",
        "500-999 EUR",
        "1000-1499 EUR",
        "1500-1999 EUR",
        "2000-2499 EUR",
        "2500-2999 EUR",
        "3000-3499 EUR",
        "3500-3999 EUR",
        "4000-4499 EUR",
        "4500-4999 EUR",
        "5000-5499 EUR",
        "5500-5999 EUR",
        "6000-6499 EUR",
        "6500+ EUR"
      ),
      ordered = TRUE
    )
  )

# Optional checks
str(df_edit$rec_age)
table(df_edit$City_center, useNA = "ifany")
table(df_edit$income, useNA = "ifany")