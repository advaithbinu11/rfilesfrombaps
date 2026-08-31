library(dplyr)
library(ggplot2)
library(tidyverse)
library(showtext)
font_add_google("Roboto Slab", "roboto_slab")
showtext_auto()
data <- read.csv(file.choose(), na.strings = c("","NA"))
data %>% filter(!is.na(Grade) & Hours_Outside <= 20) %>%
  group_by(Grade) %>%
  summarize(Mean_Hours = mean(Hours_Outside, na.rm = TRUE)) %>%
  mutate(Grade = fct_relevel(Grade, "Freshman", "Sophomore", "Junior", "Senior")) %>%
  ggplot(aes(x = Grade, y = Mean_Hours)) +
  geom_col(fill = "mediumorchid2") + theme_linedraw() + labs(
    title = "Average Time Spent Outside by Grade",
    x = "Grade Level",
    y = "Average Hours",
    caption = "Source: Student Survey Data"
  )+theme(text = element_text(face = "bold"), plot.title = element_text(size = 15, hjust = 0.5))
grade_colors <- c("Freshman" = "maroon2", 
                  "Sophomore" = "steelblue2", 
                  "Junior" = "springgreen2", 
                  "Senior" = "darkorange1")
data %>%
  filter(!is.na(Grade), !is.na(Percent_Read)) %>%
  mutate(Grade = fct_relevel(Grade, "Freshman", "Sophomore", "Junior", "Senior")) %>%
  group_by(Grade) %>%
  summarize(Avg_Read = mean(Percent_Read, na.rm = TRUE)) %>%
  mutate(Remaining = 100 - Avg_Read) %>%
  pivot_longer(cols = c(Avg_Read, Remaining), names_to = "Category", values_to = "Value") %>%
  ggplot(aes(x = 2, y = Value, fill = Category)) +
  geom_col(aes(fill = ifelse(Category == "Avg_Read", as.character(Grade), "None")), 
           color = "white", linewidth = 1.5, show.legend = FALSE) +
  coord_polar("y", start = 0) +
  xlim(0.5, 2.5) + 
  facet_wrap(~Grade) + 
  scale_fill_manual(values = c(grade_colors, "None" = "grey90")) +
  theme_void(base_family = "roboto_slab") +
  theme(
    text = element_text(face = "bold"),
    plot.title = element_text(size = 15, hjust = 0.5)
  ) +
  labs(
    title = "Average Book Completion Percentages by Grade",
    fill = "Amount Read",
    caption = "Source: Student Survey Data"
  ) + geom_text(data = . %>% filter(Category == "Avg_Read"),
                aes(x = 0.5, y = 0, label = paste0(round(Value), "%")),
                family = "roboto_slab", fontface = "bold", size = 7)

data %>%
  filter(!is.na(Grade), !is.na(Percent_Read)) %>% 
  group_by(Grade) %>% 
  summarize(Avg_Read = mean(Percent_Read, na.rm = TRUE))
