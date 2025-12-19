#Question 1
#(a)
v <- 4:9
y <- c(TRUE,FALSE,TRUE)
v-2*y


rm(list=ls())
#(b)
(!(0<3))|(4==7)


rm(list=ls())
#(c)
M <- matrix(1:100,nrow=10)
M[5:9,c(-1,-3,-6)]


rm(list=ls())
#(d)
x <- 10
g<- function(y){
  x <- 2
  11*x+4*cos(pi*y)
}
g(3)
x-7


rm(list=ls())
#Question 2
#(a)
X = c(-12,-10,-8,-6,-4,-2,0,2,4,6,8,10)
Y = X^2-8*X
#(b)
max(Y)
#(c)
min(Y)
#(d)
sum(Y)
#(e)
sum(Y<0)

rm(list=ls())
#Question 3
sum <- 0
for(i in 1:100){
  sum <- sum + i/(i+2)
}
sum

#Question 4
#(a)
A <- matrix(c(1),nrow=20,ncol =2)
#(b)
A[,1] <- c(1:20)*2
#(c)
for(k in 1:20){
  if (k%%2 == 0){
    A[k,2] <- sqrt(k)
  }else{
    integrand <- function(t) log(t)
    A[k,2] <- integrate(integrand, lower=exp(1),upper=k)$value
  }
}
A