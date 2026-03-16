library("openintro")
?mariokart
attach(mariokart)
mariokart <-  mariokart[total_pr < 60, ]
barplot(table(ship_sp)/length(ship_sp),xlab="shipping method", ylab="relative freq. ",las=2,  col = "red",cex.lab = 1.0,cex.names = 0.8)
par(mfrow = c(2, 1))
m1 <- subset(mariokart, cond== "new" & total_pr<70)
m2 <- subset(mariokart, cond == "used" & total_pr<60)
boxplot(m1$total_pr, horizontal = TRUE,
        xlab = "total price for new", main = "Total Price In New", col = "lightblue")
boxplot(m2$total_pr, horizontal = TRUE,
        xlab = "total price for used", main = "Total Price In Used", col = "orange")
par(mfrow = c(1, 1))
plot(wheels, total_pr,pch=19,xlab = "Number of Wheels",
     ylab = "Total Price ($)",
     main = "Total Price vs Number of Wheels",
     cex.lab = 1.2, cex.main = 1.3)
points(wheels[cond == "new"],total_pr[cond == "new"], col = "green",pch=16 )
points(wheels[cond == "used"],total_pr[cond == "used"], pch=16,col = "brown" )
legend("topleft", pch=16, col = c("green", "brown"), legend = c("New Games", "Used Games"))
hist(n_bids,
     breaks = seq(min(n_bids), max(n_bids), by = 1),
     col = "black",
     main = "Histogram of Number of Bids",
     xlab = "Number of Bids",
     ylab = "Frequency",
     cex.lab = 1.2, cex.main = 1.3)
satgpa <- satgpa
?satgpa
attach(satgpa)
hist(hs_gpa,
     breaks = seq(0, 5.0, by = 0.2),
     col = "blue",
     main = "High School GPA for 1000 Students",
     xlab = "High School GPA",
     ylab = "Frequency",
     cex.lab = 1.2, cex.main = 1.3)
boxplot(fy_gpa,
     pch = 16,
     col = "yellow",
     main = "First Year College GPA",
     xlab = "First Year GPA",
     cex.lab = 1.2, cex.main = 1.3,horizontal = TRUE)
plot(sat_m, sat_v,pch=16,xlab = "Math Percentile",
     ylab = "Verbal Percentile",
     main = "SAT Math and SAT Verbal Percentile Scores",
     cex.lab = 1.2, cex.main = 1.3)
points(sat_m[sex == 1],sat_v[sex == 1], pch=16,col = "blue" )
points(sat_m[sex == 2],sat_v[sex == 2], pch=16,col = "red" )
legend("topleft", pch=19, col = c("blue", "red"), legend = c("Males", "Females"))
letter_grade <- cut(satgpa$hs_gpa,
                    breaks = c(0.0, 1.5, 2.0, 3.0, 4.0, 5.0),
                    labels = c("F", "C", "B", "A", "A+"),
                    right = TRUE)
grade_counts <- table(letter_grade)

barplot(grade_counts,
        col = topo.colors(5),
        main = "High School GPA by Letter Grade",
        xlab = "Letter Grade",
        ylab = "Number of Students",
        cex.lab = 1.2,
        cex.main = 1.3)

