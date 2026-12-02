# 1. Load packages
library(readr)
library(dplyr)
library(ggplot2)

# 2. Load the correct dataset
screentimementalhealth <- read_csv(
  "screentimementalhealth.csv",
  show_col_types = FALSE
)

# 3. Prepare age groups
screentimementalhealth <- screentimementalhealth %>%
  mutate(
    Age_Group = case_when(
      `Age (Years)` >= 0 & `Age (Years)` <= 5 ~ "Preschool (0-5)",
      `Age (Years)` >= 6 & `Age (Years)` <= 10 ~ "Young Children (6-10)",
      `Age (Years)` >= 11 & `Age (Years)` <= 13 ~ "Older Children (11-13)",
      `Age (Years)` >= 14 & `Age (Years)` <= 17 ~ "Adolescents (14-17)",
      TRUE ~ NA_character_
    ),
    Age_Group = factor(
      Age_Group,
      levels = c(
        "Preschool (0-5)",
        "Young Children (6-10)",
        "Older Children (11-13)",
        "Adolescents (14-17)"
      )
    )
  )

# 4. Create folder for graphs
if (!dir.exists("graphs")) {
  dir.create("graphs")
}

# GRAPH 1: Distribution of weekday screen time
graph1 <- ggplot(
  screentimementalhealth,
  aes(x = Screentime)
) +
  geom_bar(fill = "#B9A4D6") +
  labs(
    title = "Children's Weekday Screen Time",
    x = "Screen Time",
    y = "Number of Children"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))


graph2_data <- screentimementalhealth %>%
  filter(!is.na(Screentime), !is.na(`Mental Health Treatment`)) %>%
  count(Screentime, `Mental Health Treatment`) %>%
  group_by(Screentime) %>%
  mutate(p = n / sum(n)) %>%
  ungroup()

graph2 <- ggplot(
  graph2_data,
  aes(x = p, y = Screentime, fill = `Mental Health Treatment`)
) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(
    aes(label = scales::percent(p, accuracy = 0.1)),
    hjust = -0.15,
    size = 4,
    fontface = "bold",
    color = "#403653"
  ) +
  facet_wrap(~ `Mental Health Treatment`, ncol = 2) +
  scale_x_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0, 0.18))
  ) +
  scale_y_discrete(limits = rev) +
  scale_fill_manual(
    values = c(
      "Does Not Need Treatment" = "#9BB7D4",
      "Needs Treatment" = "#A995D0"
    )
  ) +
  labs(
    title = "Mental Health Treatment by Screen Time",
    subtitle = "Percentage of children in each screen time group",
    x = "Percentage of Children",
    y = "Screen Time"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(
      face = "bold", size = 17, color = "#403653"
    ),
    plot.subtitle = element_text(
      color = "#77717F", size = 11
    ),
    axis.title = element_text(
      face = "bold", color = "#514A5C"
    ),
    axis.text = element_text(color = "#514A5C"),
    strip.text = element_text(
      face = "bold", size = 13, color = "#514466"
    ),
    strip.background = element_rect(
      fill = "#EAE4F2", color = NA
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.spacing = unit(1.5, "lines")
  )

print(graph2)

# GRAPH 3: Treatment not received by screen time
graph3 <- ggplot(
  screentimementalhealth,
  aes(x = Screentime, fill = `Treatment Not Received`)
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Mental Health Treatment Not Received",
    x = "Screen Time",
    y = "Percentage of Children",
    fill = "Treatment Not Received"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# GRAPH 4: Age distribution across screen-time categories
graph4 <- ggplot(
  screentimementalhealth,
  aes(x = Screentime, y = `Age (Years)`)
) +
  geom_boxplot(fill = "#A8D8C8") +
  labs(
    title = "Age Distribution by Screen Time",
    x = "Screen Time",
    y = "Age in Years"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# GRAPH 5: Screen time patterns by sex
graph5 <- ggplot(
  screentimementalhealth,
  aes(x = Screentime, fill = Sex)
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Screen Time Patterns by Sex",
    x = "Screen Time",
    y = "Percentage of Children",
    fill = "Sex"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

# GRAPH 6: Mental health treatment by age group
graph6 <- ggplot(
  screentimementalhealth,
  aes(x = Age_Group, fill = `Mental Health Treatment`)
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Mental Health Treatment Across Age Groups",
    x = "Age Group",
    y = "Percentage of Children",
    fill = "Treatment"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

# 5. Display all six graphs
print(graph1)
print(graph2)
print(graph3)
print(graph4)
print(graph5)
print(graph6)

# 6. Save all six graphs
ggsave("graphs/graph1_screen_time.png", graph1, width = 9, height = 6)
ggsave("graphs/graph2_treatment.png", graph2, width = 9, height = 6)
ggsave("graphs/graph3_treatment_not_received.png", graph3, width = 9, height = 6)
ggsave("graphs/graph4_age.png", graph4, width = 9, height = 6)
ggsave("graphs/graph5_sex.png", graph5, width = 9, height = 6)
ggsave("graphs/graph6_age_treatment.png", graph6, width = 9, height = 6)

# 7. Check dataset size
print(dim(screentimementalhealth))

cat("Analysis complete! Six graphs saved in the graphs folder.\n")


# --------------------------------
# DATA CLEANING
# --------------------------------

library(dplyr)
library(readr)

# Load original dataset
screentimementalhealth <- read_csv(
  "screentimementalhealth.csv",
  show_col_types = FALSE
)

# Clean extra spaces from text columns
screentimementalhealth <- screentimementalhealth %>%
  mutate(
    across(where(is.character), trimws)
  )

# Make sure age is numeric
screentimementalhealth <- screentimementalhealth %>%
  mutate(
    `Age (Years)` = as.numeric(`Age (Years)`)
  )

# Create age groups
screentimementalhealth <- screentimementalhealth %>%
  mutate(
    Age_Group = case_when(
      `Age (Years)` >= 0 & `Age (Years)` <= 5 ~ "Preschool (0-5)",
      `Age (Years)` >= 6 & `Age (Years)` <= 10 ~ "Young Children (6-10)",
      `Age (Years)` >= 11 & `Age (Years)` <= 13 ~ "Older Children (11-13)",
      `Age (Years)` >= 14 & `Age (Years)` <= 17 ~ "Adolescents (14-17)",
      TRUE ~ NA_character_
    ),
    Age_Group = factor(
      Age_Group,
      levels = c(
        "Preschool (0-5)",
        "Young Children (6-10)",
        "Older Children (11-13)",
        "Adolescents (14-17)"
      )
    )
  )

# Check missing values after cleaning
colSums(is.na(screentimementalhealth))

# Check invalid ages
sum(
  screentimementalhealth$`Age (Years)` < 0 |
    screentimementalhealth$`Age (Years)` > 17,
  na.rm = TRUE
)

# Check duplicate-looking records (do not automatically remove)
sum(duplicated(screentimementalhealth))

# Save cleaned dataset as a separate file
write_csv(
  screentimementalhealth,
  "screentimementalhealth_clean.csv"
)
dim(screentimementalhealth)


# Graph 3: Treatment Not Received by Screen Time
# Exclude missing responses from this visualization only

graph3_data <- screentimementalhealth %>%
  filter(!is.na(`Treatment Not Received`))

graph3 <- ggplot(
  graph3_data,
  aes(
    x = Screentime,
    fill = `Treatment Not Received`
  )
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Mental Health Treatment Not Received",
    x = "Screen Time",
    y = "Percentage of Children",
    fill = "Treatment Not Received"
  ) +
  theme_minimal()

print(graph3)

ggsave(
  "graphs/graph3_treatment_not_received.png",
  graph3,
  width = 9,
  height = 6
)
