library(fitdistrplus)
library(R330)
library(car)
library(s20x)
library(mgcv)
library(ggplot2)
library(e1071)

#MLR
#with method 1 variables
mlr.fit1 <- with(
  m,
  lm(
    sqrt(Pesticide) ~
      poly(Rainfall, 2) +
      poly(Green_veg.., 3) +
      banana +
      Horse.studs +
      Intensive.horticulture +
      Irrigated.perennial.horticulture +
      macadamia
  )
)

summary(mlr.fit1) #R2= 0.5957
par(mfrow=c(3, 2))
plot(mlr.fit1, main="mlr.fit1") 
plot(mlr.fit1, main="mlr.fit1", which = 4)

# FIt 2 remove point 184 
mlr.fit2 <- with(
  m[-c(184),],
  lm(
    sqrt(Pesticide) ~
      poly(Rainfall, 2) +
      poly(Green_veg.., 3) +
      banana +
      Horse.studs +
      Intensive.horticulture +
      Irrigated.perennial.horticulture +
      macadamia
  )
)

summary(mlr.fit2) #R2= 0.6021  
par(mfrow=c(3, 2))
plot(mlr.fit2, main="mlr.fit2") 
plot(mlr.fit2, main="mlr.fit2", which = 4)


# FIt 3 also remove point 120
mlr.fit3 <- with(
  m[-c(184, 120),],
  lm(
    sqrt(Pesticide) ~
      poly(Rainfall, 2) +
      poly(Green_veg.., 3) +
      banana +
      Horse.studs +
      Intensive.horticulture +
      Irrigated.perennial.horticulture +
      macadamia
  )
)

summary(mlr.fit3) #R2= 0.6133   
par(mfrow=c(3, 2))
plot(mlr.fit3, main="mlr.fit3") 
plot(mlr.fit3, main="mlr.fit3", which = 4)

#############################
#fit 4 try method 2 variables
mlr.fit4 <- with(
  m,
  lm(
    sqrt(Pesticide) ~
      poly(Rainfall, 2) +
      poly(Green_veg.., 3) +
      banana +
      Channel.aqueduct +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

summary(mlr.fit4) #R2= 0.599  
par(mfrow=c(3, 2))
plot(mlr.fit4, main="mlr.fit4") 
plot(mlr.fit4, main="mlr.fit4", which = 4)

#fit 5 remove point 184(outlier)
mlr.fit5 <- with(
  m[-c(184),],
  lm(
    sqrt(Pesticide) ~
      poly(Rainfall, 2) +
      poly(Green_veg.., 3) +
      banana +
      Channel.aqueduct +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

summary(mlr.fit5) #R2= 0.6048  
par(mfrow=c(3, 2))
plot(mlr.fit5, main="mlr.fit5") 
plot(mlr.fit5, main="mlr.fit5", which = 4)

#fit 6 remove 120
mlr.fit6 <- with(
  m[-c(184, 120),],
  lm(
    sqrt(Pesticide) ~
      poly(Rainfall, 2) +
      poly(Green_veg.., 3) +
      banana +
      Channel.aqueduct +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

summary(mlr.fit6) #R2= 0.6165   
par(mfrow=c(3, 2))
plot(mlr.fit6, main="mlr.fit6") 
plot(mlr.fit6, main="mlr.fit6", which = 4)

#fit 7 remove 298
mlr.fit7 <- with(
  m[-c(184, 120, 298),],
  lm(
    sqrt(Pesticide) ~
      poly(Rainfall, 2) +
      poly(Green_veg.., 3) +
      banana +
      Channel.aqueduct +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

summary(mlr.fit7) #R2= 0.617, minor improvement, keep 298

######################
#GAM with method 1 variables
gam.fit1 <- mgcv::gam(
  sqrt(Pesticide) ~
    s(Rainfall) +
    s(Green_veg..) +
    s(banana, k = 4) +
    s(Horse.studs, k = 5) +
    s(Intensive.horticulture) +
    s(Irrigated.perennial.horticulture) +
    s(macadamia),
  data = m
)

summary(gam.fit1) #R2= 0.662 banana, Horse.studs insignificant

#Fit 2 remove banana, Horse.studs
gam.fit2 <- mgcv::gam(
  sqrt(Pesticide) ~
    s(Rainfall) +
    s(Green_veg..) +
    s(Intensive.horticulture) +
    s(Irrigated.perennial.horticulture) +
    s(macadamia),
  data = m
)

summary(gam.fit2) #R2 =0.661 Deviance explained = 68.4%

#GAM for method 2
gam.fit3 <- mgcv::gam(
  sqrt(Pesticide) ~
    s(Rainfall) +
    s(Green_veg..) +
    s(banana, k = 4) +
    s(Channel.aqueduct) +
    s(Irrigated.perennial.horticulture) +
    s(Irrigated.seasonal.horticulture) +
    s(Irrigated.sugar),
  data = m
)

summary(gam.fit3) #R2 = 0.664 Deviance explained = 68.7%