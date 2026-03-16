roller <- read.csv(file.choose(), na.strings = c("","NA"))
attach(roller)
newdf <- roller[which(speed>50),]
hist(newdf$speed)
typeF <- factor(newdf$type)
designF <- factor(newdf$design)
newdf$typeF <- typeF
newdf$designF <- designF
woodes <- subset(roller, type == "Wood" & design == "Sit Down")
table(woodes$design)
table(woodes$type)
roller$heightCat <- ifelse(roller$height>61, "tall", "short")
plot(factor(roller$heightCat))
roller$ageCat[roller$year<1960] <- "very old"
roller$ageCat[roller$year<=2010 & roller$year>=1960] <- 'old'
roller$ageCat[roller$year>2010] <- 'new'
plot(factor(roller$ageCat))
recbui <- roller[which(roller$year>1990), ] 
sum(ifelse(recbui$type=="Wood", 1, 0), na.rm = TRUE)/length(recbui$type)
steelRoller <- roller[which(type == "Steel"),]
sum(ifelse(steelRoller$speed>30, 1, 0), na.rm = TRUE)/length(steelRoller$type)
