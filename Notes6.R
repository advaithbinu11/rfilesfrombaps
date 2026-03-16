install.packages("MASS")
library(MASS)
cereal <- UScereal
attach(cereal)
?UScereal
plot(cereal)
plot(mfr)
plot(protein, calories)
boxplot(fat)
hist(fat, horizontal=TRUE)
barplot(table(mfr)/length(mfr), col = rainbow(6))
plot(mfr, xlab = "Manufacturer",ylab = "Frequency", main = "US Cereal Manufacturers", col = topo.colors(6), las = 1)
par(mfrow = c(2,1))
boxplot(fat, horizontal = TRUE, xlab = "fat (in grams)", main = "Fat in US Cereals", pch =8, col = "royalblue")
boxplot(protein, horizontal = TRUE, xlab = "protein (in grams")
boxplot(protein ~ shelf, horizontal = TRUE, pch = 19, main = "Protein Content by Shelf")
hist(fat, xlab = "fat (in grams)", ylab = "frequency",
     main = "Fat in US Cereals", col = "lightblue",
     cex.lab = 1.5, cex.main = 2, cex.axis = 1.5, las = 1,
     breaks = seq(0, 12, by = 2), right = FALSE,
     ylim = c(0, 50))
plot(protein, calories, col = "green", pch=19,
     ylim = c(0,500), cex = 1.5)
points(protein[shelf==1], calories[shelf==1],
       col = "red", pch=19, cex = 1.5)
points(protein[shelf==2], calories[shelf==2],
       col = "blue", pch=19, cex = 1.5)
legend("topleft", pch=19, col = c("red", "blue", "green"),
       legend = c("Bottom Shelf", "Middle Shelf", "Top Shelf"))

