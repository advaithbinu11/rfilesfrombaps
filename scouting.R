library(tidyverse)
library(dplyr)
library(ggplot2)
library(cluster)
library(factoextra)
data <- read.csv(file.choose(), na.strings = c("","NA"))

data$Team <- as.factor(data$Team)

summary(data)

team2689 <- data %>% filter(Team == 2689)

comparison <- data %>%
  mutate(
    shot_diff = Tele.Shot - team2689$Tele.Shot,
    feed_diff = Tele.Feed - team2689$Tele.Feed,
    defense_diff = Tele.Defense - team2689$Tele.Defense,
    climb_diff = Tele.Climb - team2689$Tele.Climb
  )

print(comparison)
scaled <- data %>%
  mutate(
    shot_z = scale(Tele.Shot),
    feed_z = scale(Tele.Feed),
    defense_z = scale(Tele.Defense),
    climb_z = scale(Tele.Climb),
    auto_z = scale(Auto.Shot + Auto.Feed)
  )
roles <- scaled %>%
  mutate(
    role = case_when(
      Tele.Shot >= 20 ~ "Primary Scorer",
      Tele.Feed >= 3 ~ "Feeder",
      Tele.Defense >= 15 ~ "Defender",
      Tele.Climb >= 5 ~ "Climber",
      TRUE ~ "Support"
    )
  )

roles %>% select(Team, role)
team2689 <- data %>% filter(Team == 2689)

fit <- data %>%
  filter(Team != 2689) %>%
  mutate(
    fit_score =
      (Tele.Feed * 1.5) +
      (Tele.Defense * 1.2) +
      (Tele.Climb * 1.0) +
      (Auto.Shot * 1.3)
  ) %>%
  arrange(desc(fit_score))

head(fit, 10)
ggplot(data, aes(x=Tele.Defense, y=Tele.Shot, label=Team)) +
  geom_point(size=3) +
  geom_text(vjust=-0.5) +
  theme_minimal()
picklist <- data %>%
  mutate(
    score =
      Tele.Shot*2 +
      Tele.Feed*1.5 +
      Tele.Defense*1.2 +
      Tele.Climb*1.3 +
      Auto.Shot*1.5 +
      Auto.Feed
  ) %>%
  arrange(desc(score))

picklist

features <- data %>%
  select(Tele.Shot, Tele.Feed, Tele.Defense, Tele.Climb)

scaled <- scale(features)

kmeans_model <- kmeans(scaled, centers = 4)

data$role_cluster <- kmeans_model$cluster
fviz_cluster(kmeans_model, data = scaled)

data$TotalScore <- data$Estimate.Auto + data$Estimate.Tele

data$TotalFeed <- data$Estimate.Auto + data$Estimate.Tele
  data %>% filter( Team == 624 |Team == 1296) %>% ggplot(aes(x = Match, y = Estimate.Tele+Estimate.Auto+(Tele.Climb*10), group = Team, color = as.factor(Team))) +
  geom_line() +
  geom_point() +
  labs(
      title = "Total Score by Match for Each Team",
    x = "Match",
    y = "Estimated Total Score",
    color = "Team"
  ) +
  theme_minimal()
data %>% filter(Team == 9080) %>%ggplot(aes(x = Match, y = Auto.Feed+Tele.Feed, group = Team, color = as.factor(Team))) +
  geom_line() +
  geom_point() +
  labs(
    title = "Total Feed by Match for Each Team",
    x = "Match",
    y = "Estimated FEEDS",
    color = "Team"
  ) +
  theme_minimal()

data %>% filter(Team == 9080) %>%ggplot(aes(x = Match, y = Tele.Defense, group = Team, color = as.factor(Team))) +
  geom_line() +
  geom_point() +
  labs(
    title = "Total Defense by Match for Each Team",
    x = "Match",
    y = "Estimated FEEDS",
    color = "Team"
  ) +
  theme_minimal()
mean(filter(data, Team == 148)$Estimate.Auto, na.rm = TRUE)
mean(filter(data, Team == 148)$Estimate.Tele, na.rm = TRUE)
min(filter(data, Team == 9418)$Estimate.Tele, na.rm = TRUE)
max(filter(data, Team == 9418)$Estimate.Tele, na.rm = TRUE)
