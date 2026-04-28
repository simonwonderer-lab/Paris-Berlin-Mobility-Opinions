### Emotional intensity tables and figure by city
### Dataset: SIMONEDIT_final_data_congestion
### market: 1 = Berlin, 2 = Paris
### Emotional variables:
###   C2_1 emotion_intensity
###   F2 Emotion

library(dplyr)
library(tidyr)
library(ggplot2)
library(flextable)
library(officer)

# -----------------------------
# 1. Prepare data
# -----------------------------

df_emotion <- SIMONEDIT_final_data_congestion %>%
  mutate(
    city = case_when(
      market == 1 ~ "Berlin",
      market == 2 ~ "Paris",
      TRUE ~ NA_character_
    ),
    city = factor(city, levels = c("Berlin", "Paris")),
    
    C1_2_emotion = `C2_1 emotion_intensity`,
    F2_emotion = `F2 Emotion`
  ) %>%
  filter(!is.na(city))


# -----------------------------
# 2. Function to create clean table
# -----------------------------

make_emotion_table <- function(data, emotion_var, title_text) {
  
  emotion_var <- rlang::ensym(emotion_var)
  
  table_main <- data %>%
    filter(!is.na(!!emotion_var)) %>%
    mutate(
      emotion_score = as.numeric(!!emotion_var),
      emotion_label = case_when(
        emotion_score == 0 ~ "0: No emotional engagement",
        emotion_score == 1 ~ "1: Low emotional intensity",
        emotion_score == 2 ~ "2: Moderate emotional intensity",
        emotion_score == 3 ~ "3: High emotional intensity",
        emotion_score == 4 ~ "4: Very high emotional intensity",
        TRUE ~ as.character(emotion_score)
      )
    ) %>%
    group_by(city, emotion_label) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(city) %>%
    mutate(percent = n / sum(n) * 100) %>%
    ungroup() %>%
    mutate(
      value = paste0(n, " (", sprintf("%.1f", percent), "%)")
    ) %>%
    select(emotion_label, city, value) %>%
    pivot_wider(
      names_from = city,
      values_from = value
    )
  
  reactive_row <- data %>%
    filter(!is.na(!!emotion_var)) %>%
    mutate(emotion_score = as.numeric(!!emotion_var)) %>%
    group_by(city) %>%
    summarise(
      n = sum(emotion_score >= 2, na.rm = TRUE),
      percent = mean(emotion_score >= 2, na.rm = TRUE) * 100,
      .groups = "drop"
    ) %>%
    mutate(
      emotion_label = "Scores 2–4: Emotionally expressive responses",
      value = paste0(n, " (", sprintf("%.1f", percent), "%)")
    ) %>%
    select(emotion_label, city, value) %>%
    pivot_wider(
      names_from = city,
      values_from = value
    )
  
  high_reactive_row <- data %>%
    filter(!is.na(!!emotion_var)) %>%
    mutate(emotion_score = as.numeric(!!emotion_var)) %>%
    group_by(city) %>%
    summarise(
      n = sum(emotion_score >= 3, na.rm = TRUE),
      percent = mean(emotion_score >= 3, na.rm = TRUE) * 100,
      .groups = "drop"
    ) %>%
    mutate(
      emotion_label = "Scores 3–4: Highly reactive responses",
      value = paste0(n, " (", sprintf("%.1f", percent), "%)")
    ) %>%
    select(emotion_label, city, value) %>%
    pivot_wider(
      names_from = city,
      values_from = value
    )
  
  final_table <- bind_rows(
    table_main,
    reactive_row,
    high_reactive_row
  ) %>%
    rename(
      `Emotional intensity` = emotion_label
    )
  
  ft <- flextable(final_table) %>%
    set_caption(title_text) %>%
    theme_booktabs() %>%
    bold(part = "header") %>%
    bold(i = grepl("Scores", final_table$`Emotional intensity`), bold = TRUE) %>%
    align(align = "center", part = "all") %>%
    align(j = "Emotional intensity", align = "left", part = "all") %>%
    autofit() %>%
    fontsize(size = 10, part = "all") %>%
    font(fontname = "Times New Roman", part = "all")
  
  return(ft)
}


# -----------------------------
# 3. Create Word-ready tables
# -----------------------------

table_F2 <- make_emotion_table(
  df_emotion,
  F2_emotion,
  "Table X. Emotional intensity of final open-ended comments (F2), by city"
)

table_C1_2 <- make_emotion_table(
  df_emotion,
  C1_2_emotion,
  "Table X. Emotional intensity of video association responses (C1.2), by city"
)


# -----------------------------
# 4. Export tables to Word document
# -----------------------------

doc <- read_docx() %>%
  body_add_par("Emotional Intensity by City", style = "heading 1") %>%
  body_add_par(
    "Cells report number of responses, with column percentages in parentheses.",
    style = "Normal"
  ) %>%
  body_add_flextable(table_F2) %>%
  body_add_par("", style = "Normal") %>%
  body_add_flextable(table_C1_2)

print(doc, target = "emotional_intensity_tables_by_city.docx")


# -----------------------------
# 5. Publication-quality bar chart:
#    extreme / expressive responses only
# -----------------------------

plot_F2_extreme <- df_emotion %>%
  filter(!is.na(F2_emotion)) %>%
  mutate(F2_emotion = as.numeric(F2_emotion)) %>%
  filter(F2_emotion >= 2) %>%
  group_by(city, F2_emotion) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(city) %>%
  mutate(percent = n / sum(n) * 100) %>%
  ungroup()

figure_F2 <- ggplot(
  plot_F2_extreme,
  aes(x = factor(F2_emotion), y = percent, fill = city)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65,
    colour = "black",
    linewidth = 0.2
  ) +
  scale_fill_manual(
    values = c("Berlin" = "grey40", "Paris" = "grey70")
  ) +
  labs(
    title = "Emotionally expressive final comments by city",
    x = "Emotional intensity score",
    y = "Percentage of emotionally expressive responses",
    fill = "City"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.08))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    text = element_text(family = "Times New Roman"),
    plot.title = element_text(face = "bold", size = 13),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    legend.position = "top",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

figure_F2


# -----------------------------
# 6. Save figure for Word
# -----------------------------

ggsave(
  filename = "F2_emotional_intensity_extreme_by_city.png",
  plot = figure_F2,
  width = 6.5,
  height = 4,
  dpi = 300
)


# -----------------------------
# 7. Optional: same chart for C1.2
# -----------------------------

plot_C1_2_extreme <- df_emotion %>%
  filter(!is.na(C1_2_emotion)) %>%
  mutate(C1_2_emotion = as.numeric(C1_2_emotion)) %>%
  filter(C1_2_emotion >= 2) %>%
  group_by(city, C1_2_emotion) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(city) %>%
  mutate(percent = n / sum(n) * 100) %>%
  ungroup()

figure_C1_2 <- ggplot(
  plot_C1_2_extreme,
  aes(x = factor(C1_2_emotion), y = percent, fill = city)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65,
    colour = "black",
    linewidth = 0.2
  ) +
  scale_fill_manual(
    values = c("Berlin" = "grey40", "Paris" = "grey70")
  ) +
  labs(
    title = "Emotionally expressive video associations by city",
    x = "Emotional intensity score",
    y = "Percentage of emotionally expressive responses",
    fill = "City"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.08))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    text = element_text(family = "Times New Roman"),
    plot.title = element_text(face = "bold", size = 13),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    legend.position = "top",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

figure_C1_2

ggsave(
  filename = "C1_2_emotional_intensity_extreme_by_city.png",
  plot = figure_C1_2,
  width = 6.5,
  height = 4,
  dpi = 300
)