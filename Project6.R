library(dplyr)
library(ggplot2)
library(openintro)
creativity <- read.csv(file.choose(), na.strings = c("","NA"))
attach(creativity)
boxplot(hoursCreativity ~ grade,
        data = creativity,
        horizontal = TRUE,
        col = c("lightblue", "lightgreen", "lightpink", "orange"),
        main = "Hours Spent on Creativity by Grade",
        xlab = "Hours Spent",
        ylab = "Grade Level", pch = 19)
hist(creativeRating, xlab = "Rating", ylab = "frequency",
     main = "Creative Rating of Westlake Students", col = "tomato",
     cex.lab = 1, cex.main = 1.2, cex.axis = 1, las = 1,
     breaks = seq(0, 6, by = 1), right = FALSE,
     ylim = c(0, 60))
creativity <- mutate(creativity, creativCat = cut(numCreative,
                                        breaks = c(-1,2,4,7),
                                        labels = c("Few", "Some", "A Lot")))
table(creativity$creativCat)/length(creativity$creativCat)
creativity %>%
  ggplot(aes(x = "", fill = factor(creativCat))) +
  geom_bar() +
  coord_polar("y", start = 1.57) +
  scale_fill_manual(name = "How many Creative \nActivities Do Students Do?",
                    limits = c("Few", "Some", "A Lot"),
                    labels = c("Few 61.3%", "Some 27.4%",
                               "A Lot 11.3%"),
                    values = c("red", "yellow", "blue")) +
  theme_void()
creativity %>%
  filter(!is.na(favoriteCreativity),
         !is.na(absAn)) %>%
  ggplot(aes(x = absAn, fill = factor(favoriteCreativity))) +
  geom_bar(position = "fill") +
  labs(
    title = " Favorite Creativity vs. Creativity Type",
    x = "Abstract or Analytical",
    y = "Proportion",
    fill = "Favorite Creativity"
  )
creativity %>%
  ggplot(aes(x = numCreative, y = hoursCreativity, color = gender)) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq(0, 7, 1)) +
  scale_y_continuous(breaks = seq(0, 20, 2)) +
  labs(title = "Creative Activities vs. Creative Time spent", x = "Creative Activities",
       y = "Creative Time spent (hrs)", color = "Gender") +
  theme(legend.position = "bottom")+theme_minimal()

