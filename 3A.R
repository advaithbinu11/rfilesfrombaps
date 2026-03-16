shoes <- c(5,10,11,20,4,6)
texts <- c(11,6,52,210,30,6)
eyes <- c("brown", "hazel", "green", "brown", "green", "blue")
studentNames <- c("Ally", "Betty", "Charlie", "Daisy", "Emmy", "Frankie")
names(shoes) <- studentNames
names(texts) <- studentNames
names(eyes) <- studentNames
print(shoes)
print(texts)
print(eyes)
studentMatrix <- matrix(c(shoes, texts, eyes), byrow = TRUE, nrow = 3)
colnames(studentMatrix) <- studentNames
rownames(studentMatrix) <- c("Shoes", "Texts", "Eyes")
print(studentMatrix)
print(studentMatrix[,3])
print(studentMatrix[3,])
print(studentMatrix[3,2])
