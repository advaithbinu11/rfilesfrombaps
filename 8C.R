library(dplyr)
insects <- c(
  16, 11, 20, 21, 14, 7,      
  37, 32, 20, 29, 37, 32,     
  21, 12, 14, 17, 13, 20,     
  45, 59, 48, 46, 38, 47      
)

colors <- rep(c("blue", "green", "white", "yellow"), each = 6)

data <- data.frame(
  insects = insects,
  color = colors
)


head(data)          
str(data)           
table(data$color)  

board_df <- data.frame(
  color = colors,
  insects = insects
)
board_df %>%
  group_by(color) %>%
  summarize(
    n = length(insects),
    mean = mean(insects),
    sd = sd(insects)
  )
boxplot(insects ~ color, data = data,
        col = c("blue","green","white","yellow"),
        main = "Number of Insects Trapped by Board Color",
        xlab = "Board Color",
        ylab = "Number of Insects")


anova_result <- aov(insects ~ color, data = data)
summary(anova_result)  
residuals(anova_result)
