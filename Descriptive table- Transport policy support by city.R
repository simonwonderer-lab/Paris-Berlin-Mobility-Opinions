############################################################
# Descriptive table: Transport policy support by city
############################################################

library(dplyr)
library(tidyr)

# Step 1: Create working dataset with city variable
df_desc <- SIMONEDIT_final_data_congestion %>%
  mutate(
    city = case_when(
      market == 1 ~ "Berlin",
      market == 2 ~ "Paris",
      TRUE ~ NA_character_
    ),
    
    # Clean policy variables (remove invalid values like 99)
    policy_30km     = ifelse(C17r1 == 99, NA, C17r1),
    policy_regtax   = ifelse(C17r2 == 99, NA, C17r2),
    policy_envstand = ifelse(C17r3 == 99, NA, C17r3),
    policy_bikelanes= ifelse(C17r4 == 99, NA, C17r4),
    policy_transit  = ifelse(C17r5 == 99, NA, C17r5),
    policy_parking  = ifelse(C17r6 == 99, NA, C17r6),
    
    congestion = ifelse(C2 == 99, NA, C2),
    
    lez = case_when(
      C16 %in% 1:5 ~ C16,
      TRUE ~ NA_real_
    )
  )

# Step 2: Create descriptive table (means)
desc_table <- df_desc %>%
  group_by(city) %>%
  summarise(
    `30 km/h speed limits` = mean(policy_30km, na.rm = TRUE),
    `Registration tax` = mean(policy_regtax, na.rm = TRUE),
    `Environmental standards` = mean(policy_envstand, na.rm = TRUE),
    `Bike lanes` = mean(policy_bikelanes, na.rm = TRUE),
    `Public transport` = mean(policy_transit, na.rm = TRUE),
    `Parking fees` = mean(policy_parking, na.rm = TRUE),
    `Congestion charge` = mean(congestion, na.rm = TRUE),
    `Low-emission zone` = mean(lez, na.rm = TRUE)
  ) %>%
  pivot_longer(-city, names_to = "policy", values_to = "mean") %>%
  pivot_wider(names_from = city, values_from = mean) %>%
  mutate(
    Berlin = round(Berlin, 2),
    Paris  = round(Paris, 2)
  )

# View table
desc_table


desc_table_sd <- df_desc %>%
  group_by(city) %>%
  summarise(
    `30 km/h speed limits` = paste0(round(mean(policy_30km, na.rm = TRUE),2)," (",round(sd(policy_30km, na.rm=TRUE),2),")"),
    `Registration tax` = paste0(round(mean(policy_regtax, na.rm = TRUE),2)," (",round(sd(policy_regtax, na.rm=TRUE),2),")"),
    `Environmental standards` = paste0(round(mean(policy_envstand, na.rm = TRUE),2)," (",round(sd(policy_envstand, na.rm=TRUE),2),")"),
    `Bike lanes` = paste0(round(mean(policy_bikelanes, na.rm = TRUE),2)," (",round(sd(policy_bikelanes, na.rm=TRUE),2),")"),
    `Public transport` = paste0(round(mean(policy_transit, na.rm = TRUE),2)," (",round(sd(policy_transit, na.rm=TRUE),2),")"),
    `Parking fees` = paste0(round(mean(policy_parking, na.rm = TRUE),2)," (",round(sd(policy_parking, na.rm=TRUE),2),")"),
    `Congestion charge` = paste0(round(mean(congestion, na.rm = TRUE),2)," (",round(sd(congestion, na.rm=TRUE),2),")"),
    `Low-emission zone` = paste0(round(mean(lez, na.rm = TRUE),2)," (",round(sd(lez, na.rm=TRUE),2),")")
  ) %>%
  pivot_longer(-city, names_to = "policy", values_to = "value") %>%
  pivot_wider(names_from = city, values_from = value)

desc_table_sd


############################################################
# Visualize 
############################################################

library(ggplot2)
library(tidyr)

# Convert table to long format for plotting
desc_plot <- desc_table %>%
  pivot_longer(cols = c(Berlin, Paris),
               names_to = "city",
               values_to = "mean")

# Plot
p_desc <- ggplot(desc_plot, aes(x = mean, y = policy, fill = city)) +
  
  geom_col(
    position = position_dodge(width = 0.7),
    width = 0.6
  ) +
  
  labs(
    title = "Average Support for Transport Policies by City",
    subtitle = "Mean responses (1 = oppose, 5 = support)",
    x = "Mean level of support",
    y = NULL,
    fill = NULL
  ) +
  
  scale_fill_manual(values = c("Berlin" = "grey40", "Paris" = "grey70")) +
  
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(linewidth = 0.3, color = "grey85"),
    legend.position = "top",
    plot.title = element_text(face = "bold")
  )

p_desc

# Save
ggsave("descriptive_policy_barplot.png", p_desc, width = 8, height = 5.5, dpi = 300)
ggsave("descriptive_policy_barplot.pdf", p_desc, width = 8, height = 5.5)
