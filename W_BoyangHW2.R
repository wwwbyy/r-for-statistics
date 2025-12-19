#HW2
#Quesstion1
library(multtest)
data(golub)
#(a)
index <- grep("PERIPHERIN",golub.gnames[,2])
values <- golub[index,]
effect_size= mean(values)/sd(values)
effect_size

#(b)
amldata <- golub[1:1800,gol.fac=="AML"]
amlsize <- apply(amldata,1,function(x) mean(x)/sd(x))

#(c)
hist(amlsize)

#(d)
MaxIndex <- which.max(amlsize)
MinIndex <- which.min(amlsize)
largest_name<-golub.gnames[MaxIndex,2]
smallest_name<-golub.gnames[MinIndex,2]

rm(list=ls())
#Question 2
library(ALL)
data(ALL)
#(a)
table(ALL$BT)
pie(table(ALL$BT))

#(b)
stage_T <- exprs(ALL[,ALL$BT=="T"])
boxplot(stage_T)

#(c)
colMeans(stage_T)

#Question 3
library(MASS)
data(cats)
#(a)
sum((subset(cats, Sex == "M"))$Bwt > 3.3)

#(b)
female_cats <- subset(cats, Sex == "F")
write.csv(female_cats[,c("Bwt","Hwt")],file="CatsF.csv")

#(c)
plot(cats$Hwt[cats$Sex == "M"], cats$Bwt[cats$Sex == "M"], 
     xlab = "Hwt (g)", ylab = "Bwt (kg)",
     main = "Body weight versus Heart Weight", 
     pch = 8, col = "orange") 
points(cats$Hwt[cats$Sex == "F"], cats$Bwt[cats$Sex == "F"], 
       pch = 18, col = "blue")
legend("topleft", legend = c("Male", "Female"), 
       col = c("orange", "blue"), pch = c(8, 18))
