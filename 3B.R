hair <- c("black", "brown", "black", "black", "brown", "blonde")
exercise <- c(8,20,18,7,25,16)
politics <- c(7,5,10,8,6,8)
print(sum(politics)/length(politics))
  liberals <- politics >= 8
studentNames <- c("Ally", "Betty", "Charlie", "Daisy", "Emmy", "Frankie")
names(politics) <- studentNames
liberals <- politics >= 8
print(liberals)
studentMatrix <- matrix(c(hair, exercise, politics), byrow=TRUE, nrow=3)
rownames(studentMatrix) <- c("Hair","Exercise", "Politics")
colnames(studentMatrix) <- studentNames
print(studentMatrix)
  print(studentMatrix[, politics>=8])
print(studentMatrix[,hair=="blonde"])
print(hair)
factorHair <- factor(hair)
print(factorHair)
summary(hair)
summary(factorHair)
anticipation <- c("Doing cartwheels!", "Doing cartwheels!", "Not Sure", "Yuck!", "Yuck!", "Doing cartwheels!")
factorAnt <- factor(anticipation, levels = c("Yuck!", "Not Sure", "Doing cartwheels!"))
print(factorAnt)
summary(factorAnt)
