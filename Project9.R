library(dplyr)
library(ggplot2)
library(openintro)
library(countrycode)
library(pairwiseCI)
# Read data
taekwon <- read.csv(file.choose(), na.strings = c("", "NA"))
# Clean Height
taekwon$Height <- as.numeric(taekwon$Height)
taekwon <- taekwon %>% filter(taekwon$Height != "NA")
taekwon <- taekwon %>% filter(taekwon$Total_Olympic_Medals != "NA")
ggplot(taekwon, aes(x = Height)) +
  geom_histogram(binwidth = 10, fill = "aquamarine", color = "black") +
  labs(title = "Histogram of Height of Taekwondo Fighters",
       x = "Height",
       y = "Count") +
  theme_minimal()
taekwon <- taekwon %>%
  mutate(Height_Class = cut(Height, 
                          breaks = c(154, 170, 180, 190, 208), 
                          labels = c("154-170", "170-180", "180-190", "190+")))
attach(taekwon)
boxplot(Total_Olympic_Medals ~ Height_Class,
        data = taekwon,
        horizontal = TRUE,
        col = c("tomato1","lightblue2","peachpuff","chocolate1"),
        main = "Total Olympic Medals by Height Class",
        xlab = "Total Olympic Medals",
        ylab = "Height Class")
taekwon %>% group_by(Height_Class) %>% summarize(n = length(Total_Olympic_Medals), mean = mean(Total_Olympic_Medals), sd = sd(Total_Olympic_Medals))
anova <- aov(Total_Olympic_Medals ~ Height_Class)
summary(anova)
hist(residuals(anova), col = "ivory1", main = "Histogram of ANOVA Residuals", xlab = "Residuals")
pairwiseCI(Total_Olympic_Medals ~ Height_Class, data = taekwon,
           method = "Param.diff", conf.level = 0.95, var.equal = TRUE)
pairwise.t.test(Total_Olympic_Medals, Height_Class, p.adj = "bonferroni")
