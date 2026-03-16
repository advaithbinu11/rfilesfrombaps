library(dplyr)
library(ggplot2)
library(openintro)
creativity <- read.csv(file.choose(), na.strings = c("","NA"))
attach(creativity)
creativityNew <- creativity %>% filter(grade %in% c("9", "12"))
creativityNew %>% 
  with(table(grade, creativeRating))
ggplot(creativityNew, aes(x = creativeRating)) +
  geom_histogram(boundary = 0, closed = "left") +
  scale_x_continuous(breaks = seq(0,7,1), limits = c(0,8)) +
  facet_grid(grade ~ .)
creativityNew %>%
  group_by(grade) %>%
  summarize(mean = mean(creativeRating),
            sd = sd(creativeRating),
            count = length(creativeRating))
t.test(creativeRating ~ grade, 
       data = creativityNew, 
       alternative = "less")
creativity %>% 
  filter(!is.na(numCreative)) %>%
  ggplot(aes(x = numCreative)) +
  geom_histogram(boundary = 0, closed = "left",
                 binwidth = 1, col = "black") +
  theme_classic() +
  labs(x = "Number of Classes Allowing Creativity") +
  theme(axis.text = element_text(size = 16),
        axis.title = element_text(size = 16)) +
  scale_x_continuous(breaks = seq(0, 8, 1),
                     limits = c(0, 8))
t.test(numCreative, conf.level = 0.95)
qt(0.025, 72)

creativeClean <- creativity %>%
  filter(!is.na(numCreative),
         !is.na(hoursCreativity))

creativeClean %>%
  ggplot(aes(x = hoursCreativity, y = numCreative)) +
  geom_point(size = 2) +
  geom_smooth(method = lm, se = FALSE) +
  labs(x = "Hours of Creative Activity",
       y = "Number of Creative Classes",
       title = "Creativity vs. Creative Classes") +
  theme(title = element_text(size = 14, face = "bold"))
creativelm <- lm(numCreative ~ hoursCreativity, data = creativeClean)
creativeRes <- resid(creativelm)

creativeClean %>%
  ggplot(aes(x = hoursCreativity, y = creativeRes)) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0, col = "blue", size = 1.3) +
  labs(x = "Hours of Creative Activity", y = "Residuals",
       title = "Residual Plot") +
  theme(title = element_text(size = 14, face = "bold"))

creativeClean %>%
  ggplot(aes(x = creativeRes)) +
  geom_histogram(fill = "green", col = "black",
                 binwidth = 1, boundary = 0, closed = "left") +
  labs(x = "Residuals") +
  theme(title = element_text(size = 14, face = "bold"))

summary(creativelm)
