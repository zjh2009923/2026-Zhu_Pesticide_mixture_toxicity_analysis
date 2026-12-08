library(fitdistrplus)
library(R330)
library(car)
library(s20x)
library(mgcv)
library(ggplot2)
library(e1071)

# Method 1 - All Possible Regressions for Variable Selection
###########################################################################################

# All remaining variables for Method 1, no soils
full_variable <- with(
  m,
  lm(
    Pesticide ~
      Rainfall +
      Bare_ground_cover.. +
      Green_veg.. +
      banana +
      Channel.aqueduct +
      Dairy.sheds.and.yards +
      Grazing.irrigated.modified.pastures +
      Grazing.native.vegetation +
      Horse.studs +
      Intensive.horticulture +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar +
      Lake +
      Land.in.transition +
      macadamia +
      Mining +
      olive +
      Perennial.horticulture +
      pineapple +
      Plantation.forests +
      Production.native.forests +
      River +
      Urban.residential
  )
)

# Apply all possible regression
allpossregs(full_variable, data=m)

#fit 1, use variables suggested from the model 
allpossregs.fit1 <- with(
  m,
  lm(
    Pesticide ~
      Rainfall +
      Green_veg.. +
      banana + Horse.studs + Grazing.native.vegetation + 
      Intensive.horticulture + Irrigated.perennial.horticulture + 
      macadamia
  )
)

summary(allpossregs.fit1) #R2 = 0.5424, Grazing.native.vegetation not significant

# Plot fit 1
par(mfrow=c(3, 2))
plot(allpossregs.fit1, main="allpossregs.fit1") 
plot(allpossregs.fit1, main="allpossregs.fit1", which = 4) 

#calculate skewness
e1071::skewness(m$Pesticide, na.rm = TRUE)

#fit 2 sqrt y
allpossregs.fit2 <- with(
  m,
  lm(
    sqrt(Pesticide) ~
      Rainfall +
      Green_veg.. +
      banana + Horse.studs + Grazing.native.vegetation + 
      Intensive.horticulture + Irrigated.perennial.horticulture + 
      macadamia
  )
)

summary(allpossregs.fit2) # R2=0.5642, Grazing.native.vegetation not significant

# Plot fit 2
par(mfrow=c(3, 2))
plot(allpossregs.fit2, main="allpossregs.fit2") 
plot(allpossregs.fit2, main="allpossregs.fit2", which = 4) 

#Fit 3 remove Grazing.native.vegetation
allpossregs.fit3 <- with(
  m,
  lm(
    sqrt(Pesticide) ~
      Rainfall +
      Green_veg.. +
      banana + Horse.studs + 
      Intensive.horticulture + Irrigated.perennial.horticulture + 
      macadamia
  )
)

summary(allpossregs.fit3) #R2=0.565

#plot fit 3
par(mfrow=c(3, 2))
plot(allpossregs.fit3, main="allpossregs.fit3") 
plot(allpossregs.fit3, main="allpossregs.fit3", which = 4)

#Fit 4 remove point 300 as outlier
allpossregs.fit4 <- with(
  m[-c(300), ],
  lm(
    sqrt(Pesticide) ~
      Rainfall +
      Green_veg.. +
      banana + Horse.studs + 
      Intensive.horticulture + Irrigated.perennial.horticulture + 
      macadamia
  )
)

summary(allpossregs.fit4) #r= 0.5713


#plot fit 4
par(mfrow=c(3, 2))
plot(allpossregs.fit4, main="allpossregs.fit4") 
plot(allpossregs.fit4, main="allpossregs.fit4", which = 4) 

# test VIF
vif(allpossregs.fit4)

#Method 2 - Stepwise Regressions for Variable Selection
###################################################################################
# Proceed with Stepwise Regression and rule variables out
step(full_variable, direction = "backward") 

# Use variables suggested by stepwise regression to fit all possible regression 
full_variable_2 <- with(
  m,
  lm(
    Pesticide ~
      Rainfall +
      Green_veg.. +
      banana +
      Channel.aqueduct +
      Grazing.native.vegetation +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

allpossregs(full_variable_2, data=m)

# Investigate model with all variables to start with, then reassess
Step.fit1 <- with(
  m,
  lm(
    Pesticide ~
      Rainfall +
      Green_veg.. +
      banana +
      Channel.aqueduct +
      Grazing.native.vegetation +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

summary(Step.fit1) #R=0.5416 
#plot fit 1
par(mfrow=c(3, 2))
plot(Step.fit1, main="Step.fit1") 
plot(Step.fit1, main="Step.fit1", which = 4)

#fit 2 Try square root Y
Step.fit2 <- with(
  m,
  lm(
    sqrt(Pesticide) ~
      Rainfall +
      Green_veg.. +
      banana +
      Channel.aqueduct +
      Grazing.native.vegetation +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

summary(Step.fit2) #R2= 0.5651 Grazing.native.vegetation insignificant

par(mfrow=c(3, 2))
plot(Step.fit2, main="Step.fit2") 
plot(Step.fit2, main="Step.fit2", which = 4) 

#Remove green veg
Step.fit3 <- with(
  m,
  lm(
    sqrt(Pesticide) ~
      Rainfall +
      Green_veg.. +
      banana +
      Channel.aqueduct +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)

summary(Step.fit3) #R2= 0.5655   
par(mfrow=c(3, 2))
plot(Step.fit3, main="Step.fit3") 
plot(Step.fit3, main="Step.fit3", which = 4) 

#Fit 4 keep green veg remove 300
Step.fit4 <- with(
  m[-c(300),],
  lm(
    sqrt(Pesticide) ~
      Rainfall +
      Green_veg.. +
      banana +
      Channel.aqueduct +
      Irrigated.perennial.horticulture +
      Irrigated.seasonal.horticulture +
      Irrigated.sugar
  )
)
summary(Step.fit4) #R=0.571  
par(mfrow=c(3, 2))
plot(Step.fit4, main="Step.fit4") 
plot(Step.fit4, main="Step.fit4", which = 4) 

#test vif
vif(Step.fit4)