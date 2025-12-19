#1
#(a)
data(golub, package='multtest')
gol.fac <- factor(golub.cl, levels=0:1, labels=c("ALL","AML"))
shapiro.test(golub[1042, gol.fac == "ALL"])
shapiro.test(golub[1042, gol.fac == "AML"])

#(b)
MB1_ALL <- golub[1042, gol.fac == "ALL"]
MB1_AML <- golub[1042, gol.fac == "AML"]
wilcox.test(MB1_ALL, MB1_AML, alternative = "greater")

#(c)
wilcox.test(golub[1042,], golub[2384,], paired = T)

#2
#(a)
rm(list = ls())
data(golub, package='multtest')
gol.fac <- factor(golub.cl, levels=0:1, labels=c("ALL","AML"))
var(golub[1042, gol.fac == "ALL"])
var(golub[1042, gol.fac == "AML"])


#3
rm(list=ls())
library(ALL)
data(ALL)
ALLTexp<-exprs(ALL[,ALL$BT %in% c("T","T1","T2","T3", "T4")])
pvals <- apply(ALLTexp, 1, function(x) shapiro.test(x)$p.value)
pvals_fdr <- p.adjust(p=pvals, method = "fdr")
sum(pvals_fdr < 0.01)


#4
install.packages("catdata")
library(catdata)
data(knee)
obs <- table(knee$R4)
prob <- c(5, 4, 3, 2, 1) / 15
chisq.test(obs, p = prob)


#5
table <- matrix(c(121, 54, 501, 324), nrow = 2)
rownames(table) <- c("Low", "Middle-Upper")
colnames(table) <- c("Yes", "No")
table
chisq.test(table)
