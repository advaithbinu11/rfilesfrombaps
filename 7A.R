library(dplyr)
library(ggplot2)
library(openintro)
creativity <- read.csv(file.choose(), na.strings = c("","NA"))
attach(creativity)
creativity %>% select(grade, comfortCreativity) %>% table()
prop.test(c(11, 13), c(25, 41),
          alternative = "two.sided",
          conf.level = 0.95, correct = FALSE)
table(favoriteCreativity)
length(favoriteCreativity)
prop.test(26, 124,
          correct = FALSE, conf.level = 0.9)
creativity %>%
  filter(!is.na(favoriteCreativity)) %>%
  ggplot(aes(x = "", fill = factor(favoriteCreativity))) +
  geom_bar() +
  coord_polar("y")+theme_void()

table(absAn)
chisq.test(table(absAn, grade))
chisquared1 <- chisq.test((table(absAn, grade)))
chisquared1$expected
