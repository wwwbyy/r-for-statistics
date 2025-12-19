#3
#(a)
X <- rnorm(n=25000, mean = 0, sd = 3)
Y <- rnorm(n=25000, mean = 0, sd = 5)
Z <- (1/9) * X^2 + (1/25) * Y^2
meanZ <- mean(Z)
print(meanZ)
#(b)
qqplot(qchisq(ppoints(25000), df = 2), Z, main = expression("Q-Q Plot for Z and Chi-Square (df=2)"), xlab = "Theoretical", ylab = "Sample")
qqline(Z, distribution = function(p) qchisq(p, df = 2), col = 2)

#4
#(b)
E_X <- 0
var_X <- 2
n <- 100 
sigma_Xbar <- sqrt(var_X / n)
prob <- pnorm(-0.1, mean = E_X, sd = sigma_Xbar)
print(prob, 4)

#5
nsim <- 10000  
XmeanLess <- rep(NA, nsim)
for (i in 1:nsim) {
  data100 <- rt(100, df = 4)
  xbar <- mean(data100)
  XmeanLess[i] <- xbar
}
estimate <- mean(XmeanLess <= -0.1)
round(estimate, 4)