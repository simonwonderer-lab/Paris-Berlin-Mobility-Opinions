############################################################
# Bar chart: Support for transport policies across cities
############################################################

library(dplyr)
library(tidyr)
library(ggplot2)

############################################################
# 1. Clean policy variables and create city variable
############################################################

df_plot <- df_edit %>%
  mutate(
    city = case_when(
      market == 1 ~ "Berlin",
      market == 2 ~ "Paris",
      TRUE ~ NA_character_
    ),
    
    congestion = ifelse(C2 == 99, NA, C2),
    
    lez = case_when(
      C16 %in% 1:5 ~ C16,
      TRUE ~ NA_real_
    ),
    
    policy_30km = ifelse(C17r1 == 99, NA, C17r1),
    policy_regtax = ifelse(C17r2 == 99, NA, C17r2),
    policy_envstand = ifelse(C17r3 == 99, NA, C17r3),
    policy_bikelanes = ifelse(C17r4 == 99, NA, C17r4),
    policy_transit = ifelse(C17r5 == 99, NA, C17r5),
    policy_parking = ifelse(C17r6 == 99, NA, C17r6)
  )

############################################################
# 2. Put policies into long format
############################################################

df_long <- df_plot %>%
  select(
    city,
    congestion,
    lez,
    policy_30km,
    policy_regtax,
    policy_envstand,
    policy_bikelanes,
    policy_transit,
    policy_parking
  ) %>%
  pivot_longer(
    cols = -city,
    names_to = "policy",
    values_to = "support"
  ) %>%
  filter(!is.na(city), !is.na(support)) %>%
  mutate(
    support = factor(
      support,
      levels = 1:5,
      labels = c(
        "Strongly oppose",
        "Somewhat oppose",
        "Neutral",
        "Somewhat support",
        "Strongly support"
      )
    ),
    
    policy = recode(
      policy,
      congestion = "Congestion pricing",
      lez = "Low Emission Zone (LEZ)",
      policy_30km = "30 km/h limit",
      policy_regtax = "Polluting car registration tax",
      policy_envstand = "Stricter environmental standards",
      policy_bikelanes = "More bicycle lanes",
      policy_transit = "Better public transport",
      policy_parking = "Higher parking fees"
    )
  )

############################################################
# 3. Plot
############################################################

ggplot(df_long, aes(x = support, fill = city)) +
  geom_bar(position = position_dodge(width = 0.8), width = 0.7) +
  facet_wrap(~ policy, scales = "free_y", ncol = 2) +
  scale_fill_manual(
    values = c(
      "Berlin" = "grey40",
      "Paris" = "grey70"
    )
  ) +
  labs(
    title = "Support for transport policies across cities",
    x = "Support level",
    y = "Number of respondents",
    fill = "City"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    strip.text = element_text(face = "bold", size = 11),
    axis.text.x = element_text(angle = 35, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

ggsave(
  filename = "transport_policies_cities.png",
  width = 10,      # width in inches
  height = 8,      # height in inches
  dpi = 300        # high resolution for publication
)