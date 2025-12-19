#1
#(a)
library(ALL); data(ALL)
ALLBT <- ALL[, ALL$BT %in% c("B2", "B3", "T2", "T3")]
y <- exprs(ALLBT)["210_at",]
anova(lm(y ~ ALLBT$BT))

#(b)
summary(lm(y ~ ALLBT$BT))

#(d)
pairwise.t.test(y, ALLBT$BT, p.adjust.method = "fdr")

#2
#(a)
install.packages("lmtest")
library(lmtest)
y2 <- exprs(ALLBT)["1284_at",]
shapiro.test(residuals(lm(y2 ~ ALLBT$BT)))
bptest(lm(y2 ~ ALLBT$BT), studentize = FALSE)
kruskal.test(y2 ~ ALLBT$BT)

#(b)
y3 <- exprs(ALLBT)["802_at",]
shapiro.test(residuals(lm(y3 ~ ALLBT$BT)))
bptest(lm(y3 ~ ALLBT$BT), studentize = FALSE)
kruskal.test(y3 ~ ALLBT$BT)

#3
#(a)
data(mtcars)
Tran<-factor(mtcars$am,levels=0:1,labels=c("A","M"))
Eng<-factor(mtcars$vs,levels=0:1,labels=c("V","S"))
y<-mtcars$qsec
summary(aov(y ~ Tran * Eng))

#(b)
SM <- lm(y ~ Tran + Eng)
summary(SM)

#(c)
shapiro.test(residuals(lm(y ~ Tran * Eng)))
bptest(lm(y ~ Tran * Eng), studentize = FALSE)