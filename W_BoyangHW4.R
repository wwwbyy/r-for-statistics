#1
#(a)
set.X <- c(15:50)
sum(dbinom(set.X,size=50,p=0.25))

#(b)
set.X <- c(9,10)
sum(dbinom(set.X,size=50,p=0.25))

#2
#(a)
1-pgamma(5, shape=3,scale = 2)

#(b)(i)
x <- rgamma(n=50000,shape=3,scale=2)
mean(x>5)
#(ii)
x <- rgamma(n=50000,shape=3,scale=2)
mean(x)

#3
#(a)4
#(b)
ppois(19,16)-ppois(12,16)


#5
#(a)
pnorm(7,mean=6.3,sd=0.7) - pnorm(6.5, mean = 6.3, sd=0.7)
#(b)
35*(pnorm(7,mean=6.3,sd=0.7) - pnorm(6.5, mean = 6.3, sd=0.7))