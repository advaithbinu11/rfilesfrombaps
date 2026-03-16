library(dplyr)
library(fivethirtyeight)
relations <- read.csv(file.choose())
barplot(table(relations$familyClosest), col = topo.colors(8),
        main = "Closest Family Member", las = 1)
barplot(table(relations$familyClosest), col = topo.colors(8), main = "Closest Family Member",  ylab = "Count (Frequency)", xlab = "Family Members", las = 1)
barplot(table(relations$attractedFeature), col = "pink",
        main = "Most Attractive Feature", ylab = "Count (Frequency)", xlab = "Most Attractive Feature",las = 1)
install.packages("MASS")
library(MASS)
cereal <- UScereal
attach(cereal)
hist(UScereal$sodium,breaks = seq(0, 800, by = 40), xlab = "Sodium", main = "Sodium in US Cereals", col = "lightgreen", right = FALSE)
plot(UScereal$carbo, UScereal$calories, xlab = "Carbohydrates", ylab = "Calories", main = "Calories vs. Carbohydrates", pch = 19, col = "purple")
cleaned_cereal <- subset(UScereal, !(calories > 300))
plot(cleaned_cereal$carbo, cleaned_cereal$calories,
     xlab = "Carbohydrates", ylab = "Calories (no outliers)",
     main = "Calories vs. Carbohydrates (w/ Removed Outliers)",
     pch = 19, col = "blue")
par(mfrow = c(2, 1))
boxplot(UScereal$fibre, horizontal = TRUE,
        xlab = "Fiber", main = "Fiber in US Cereals", col = "lightblue")
boxplot(UScereal$potassium, horizontal = TRUE,
        xlab = "Potassium", main = "Potassium in US Cereals", col = "orange")
