#Q1
#(b)
lik <- function(theta) {
theta^4 * (1 - theta)^9
}
mle <- optimize(lik, interval = c(0, 1), maximum = TRUE)$maximum
mle

#Q2
#(a)
sample<-c(4.69, 5.54, 4.30, 4.13, 3.37, 2.18, 5.27, 4.21, 3.18, 1.06)
n <- 10
a <- 0.05
chi2_lower <- qchisq(1 - a/2, df = 9)
chi2_upper <- qchisq(a/2, df = 9)
var <- c(9 * var(sample) / chi2_upper, (9 * var(sample) / chi2_lower))
var

#(b)
si <- sqrt(var)
si

#(c)
a <- 0.01
ondeside <- qchisq(a,df=9)
oneside_var <- 9*var(sample)/ondeside
oneside_sd <- sqrt(oneside_var)
c(0,oneside_sd)

#3
#(a)
p <- 45/200
p
#(b)
interval <- p+c(-1, 1) * qnorm(0.95)*sqrt(p*(1-p)/200)
interval

#4
library(multtest)
data(golub)
gol.fac <- factor(golub.cl,levels=0:1, labels= c("ALL","AML"))
grep("MB-1 gene",golub.gnames[,2])
MB1AML<-golub[1162,gol.fac=="AML"]
MB1ALL<-golub[1162,gol.fac=="ALL"]
nAML<-length(MB1AML)
nALL<-length(MB1ALL)
nboot<-1000

#(a)
boot.xbar.ALL <- rep(NA, nboot)  
boot.xbar.AML <- rep(NA, nboot)  
for (i in 1:nboot) {
  data.star <- MB1ALL[sample(1:length(MB1ALL), replace=TRUE)] 
  boot.xbar.ALL[i] <- mean(data.star) 
}

for (i in 1:nboot) {
  data.star <- MB1AML[sample(1:length(MB1AML), replace=TRUE)]
  boot.xbar.AML[i] <- mean(data.star)
}
ci_ALL_boot <- quantile(boot.xbar.ALL, c(0.025, 0.975))
ci_AML_boot <- quantile(boot.xbar.AML, c(0.025, 0.975))

ci_ALL_boot
ci_AML_boot
#(b)
ci_ALL_t <- mean(MB1ALL) + qt(c(0.025, 0.975), df = length(MB1ALL) - 1) * sd(MB1ALL) / sqrt(length(MB1ALL))
ci_AML_t <- mean(MB1AML) + qt(c(0.025, 0.975), df = length(MB1AML) - 1) * sd(MB1AML) / sqrt(length(MB1AML))

ci_ALL_t
ci_AML_t