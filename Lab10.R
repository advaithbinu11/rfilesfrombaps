library(dplyr)
library(broom)
library(ggplot2)
library(ggrepel)
library(infer)

sb <- read.csv(file.choose(), na.strings = c("","NA"))
sb %>%
  ggplot(aes(x = fat, y = calories)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme(text = element_text(size = 20, family = "serif")) +
  labs(x = "Fat", y = "Calories", 
       title = "Starbucks Food Items")
attach(sb)
sblm <- lm(calories ~ fat)
summary(sblm)
sblm <- lm(calories ~ fat)
tidy(sblm)
glance(sblm)
samp1 <- sb %>%
  sample_n(size = 20)
samp2 <- sb %>%
  sample_n(size = 20)
samp3 <- sb %>%
  sample_n(size = 20)
threeSamp <- bind_rows(samp1, samp2,samp3, .id = "replicate")
threeSamp %>%
  ggplot(aes(x = fat, y = calories, color = replicate)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme(text = element_text(size = 20, family = "serif")) +
  labs(x = "Fat", y = "Calories", 
       title = "Starbucks Food Items")

samplesSb <- sb %>%
  rep_sample_n(size = 20, reps = 1000)

samplelms <- samplesSb %>%
  group_by(replicate) %>%
  do(lm(calories ~ fat, data = .) %>% 
       tidy()) %>%
  filter(term == "fat")
print(samplelms)
samplelms %>%
  ggplot(aes(x = estimate)) +
  geom_histogram(binwidth = 0.5, fill = "purple", color = "hotpink1") +
  geom_vline(xintercept = 12.7586) +
  theme(text = element_text(size = 20, family = "serif")) +
  labs(x="Slope Estimates", title="Sampling Distribution of the Slope")
