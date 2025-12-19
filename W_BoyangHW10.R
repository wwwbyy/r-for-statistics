#1
price<-c(43.85, 8.16, 19.52, 12.31, 6.95, 5.90, 18.27, 22.56, 20.97, 41.45, 36.23, 24.20, 44.23, 27.70, 47.38, 26.36, 29.76, 30.73, 25.56, 31.93, 27.90, 16.75, 22.04, 6.39, 12.89, 17.78, 8.63, 4.05, 17.93, 26.71, 31.97,25.39, 23.87, 48.33, 24.64, 49.46, 46.04, 21.38,7.63,11.34)

miles<-c(39.7, 116.3, 91.3, 67.1, 88.5, 95.8, 72.0, 25.7, 63.8, 16.2, 51.1, 49.7, 20.7, 54.5, 7.7, 64.4, 50.6, 48.9, 74.0, 9.4, 37.7, 63.3, 72.5, 77.2, 98.7, 56.8, 73.9, 84.6, 53.8, 46.6, 57.5, 22.4, 65.5, 13.6, 37.3, 40.1, 15.1, 35.5,131.8,108.2)

year<-c(2022, 2010, 2018, 2013, 2009, 2011, 2014, 2018, 2013, 2021, 2019, 2016, 2022, 2018, 2025, 2019, 2015, 2021, 2017, 2019, 2020, 2013, 2014, 2008, 2007, 2011, 2014, 2011, 2014, 2016, 2018, 2020, 2017, 2024, 2019, 2021, 2024, 2017,2009,2015)
bmw<-data.frame(price,year,miles)
cor(bmw$price, bmw$miles)

#(b)
cor.test(bmw$price, bmw$miles, conf.level = 0.99)$conf.int

#(C)
nboot <- 2000
boot.cor <- rep(NA, nboot)
for (i in 1:nboot) {
  index <- sample(1:nrow(bmw), replace = TRUE)
  boot.cor[i] <- cor(bmw$price[index], bmw$miles[index])
}
quantile(boot.cor, c(0.005, 0.995))

#2
#(a)
bmw$age <- 2025 - bmw$year
model <- lm(price ~ age, data = bmw)
summary(model)

#(c)
predict(model, newdata = data.frame(age = 7), interval = "prediction", level = 0.95)

#(f)
plot(model, which = 1)
plot(model, which = 2)

#3
library(multtest)
data(golub)
hoxa9 <- which(golub.gnames[,2] == "HOXA9 Homeo box A9")
cor <- apply(golub, 1, function(x) cor(x, golub[hoxa9, ]))
cor[hoxa9] <- NA

largest <- which.max(abs(cor))
golub.gnames[largest, 2]
cor[largest] 

#4
install.packages("Sleuth2")
library(Sleuth2)
data(ex1605)
#(a)
model2 <- lm(Age13IQ ~ AMED + BMIQ, data = ex1605)
summary(model2)

#(c)
predict(model2, newdata = data.frame(AMED = 10, BMIQ = 100), interval = "confidence", level = 0.80)

#(d)
confint(model2, level = 0.80)