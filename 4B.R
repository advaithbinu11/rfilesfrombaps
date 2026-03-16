gtky <- read.csv(file.choose(), na.strings = c("","NA"))
attach(gtky)
sgtky <- na.omit(gtky)
gtky$shoesCat[shoes >= 30] <- "I love my shoes!"
gtky$shoesCat[shoes < 30] <- "Shoes are good"
gtky$shoesCat <- ifelse(shoes >= 30, "I love my shoes!",  "Shoes are good")
gtkyHair <- subset(gtky, hair == "blonde" | hair == "red")
gtkyHair <- gtky[which(hair == "blonde" | hair == "red"),]
gtkyNoMult <- subset(gtky, mathThis !="Multivariable Calculus")
plot(factor(gtkyNoMult$mathThis))
gtky$shoesCatNum <- ifelse(gtky$shoes >= 30, 1, 0)
sum(gtky$shoesCatNum, na.rm = TRUE)
mean(gtky$shoesCatNum, na.rm = TRUE)
gtky$textH <- ifelse(texts > 100, "lots!", ifelse(texts >= 50, "in the middle", "few"))
plot(factor(gtky$textH))