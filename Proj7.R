library(dplyr)
library(ggplot2)
library(openintro)
utbeau <- read.csv(file.choose(), na.strings = c("","NA"))
attach(utbeau)
utbeau %>%
  summarize(mean = mean(score), sd = sd(score), n = length(score))
utbeau %>%
  ggplot(aes(x = score)) +
  geom_histogram(
    binwidth = 0.5, boundary = 0, closed = "left", 
    color = "black", fill = "skyblue")  +
  theme_classic() +
  labs(
    x = "Average Course Evaluation Score",
    y = "Number of Courses",
    title = "Distribution of UT Course Evaluation Scores"
  ) +
  scale_x_continuous(
    breaks = seq(1, 5, 0.5),
    limits = c(1, 5)
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    plot.title = element_text(size = 15, hjust = 0.5)
  )
t.test(utbeau$score, mu = 4.0, alternative = "greater", conf.level = 0.95)
utbeau %>% group_by(cls_level) %>%
  summarize(mean = mean(bty_avg), sd = sd(bty_avg), n = length(bty_avg))
utbeau %>%
  ggplot(aes(x = bty_avg)) +
  geom_histogram(
    binwidth = 1, boundary = 0, closed = "left",
    color = "black", fill = "tomato") +
  facet_wrap(~ cls_level) +
  theme_classic() +
  labs(
    x = "Beauty Average Rating",
    y = "Number of Courses",
    title = "Distribution of Beauty Ratings by Course Level"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    plot.title = element_text(size = 15, hjust = 0.5)
  )
t.test(utbeau$bty_avg ~ utbeau$cls_level, conf.level = 0.95)
chitab <- table(utbeau$ethnicity, utbeau$rank)
chitab
chisq.test(chitab)
chisquared1 <- chisq.test(chitab)
chisquared1$expected
utbeau %>%
  ggplot(aes(x = rank, fill = ethnicity)) +
  geom_bar(position = "fill", color = "black")  +
  labs(
    title = "Distribution of Tenure Rank by Ethnicity",
    x = "Tenure Rank",
    y = "Proportion",
    fill = "Ethnicity"
  ) +
  theme_classic() +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 13),
    plot.title = element_text(size = 15, hjust = 0.5)
  )
