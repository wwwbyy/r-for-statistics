#1
#(a)
library(MASS)
data(anorexia)
treatment <- subset(anorexia,Treat %in% c("CBT", "FT"))
t.test(treatment$Postwt, mu = 88, alternative = "greater")

#(b)
t.test(treatment$Prewt, treatment$Postwt, paired = TRUE, alternative = "less")

#(c)
control <- subset(anorexia, Treat == "Cont")
t.test(control$Postwt, treatment$Postwt, alternative = "two.sided")

#(d)
pC3 <- sum((control$Postwt - control$Prewt) >= 3)
prop.test(pC3, nrow(control), p = 0.5, alternative = "less")

#2
n <- 10000
p <- 0.05
mu <- n*p
sigma <- sqrt(n*p*(1-p))
P<- 1 - pnorm(515, mean = mu, sd = sigma)
P

#3
library(multtest)
data(golub)
gol.fac <- factor(golub.cl, levels = 0:1, labels = c("ALL", "AML"))
all <- golub[, golub.cl == 0]  
p.values <- apply(all, 1, function(x) t.test(x, mu = 0.7, alternative = "greater")$p.value)
p.bon <- p.adjust(p.values, method = "bonferroni")
p.fdr <- p.adjust(p.values, method = "fdr")
sum(p.bon < 0.05)
sum(p.fdr < 0.05)


#4
#(a)
library(ALL)
data(ALL)
expB2<-exprs(ALL[,ALL$BT=="B2"])
expB3<-exprs(ALL[,ALL$BT=="B3"])
X <- expB2["39710_at", ]
Y <- expB3["39710_at", ]
t.test(X, Y, alternative = "two.sided")

#(b)
px <- sum(X>7)
py <- sum(Y>7)
nx <- length(X)
ny <- length(Y)
prop.test(c(px, py), c(nx, ny), alternative = "two.sided")