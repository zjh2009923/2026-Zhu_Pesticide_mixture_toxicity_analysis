library(fitdistrplus)
library(R330)
library(car)
library(s20x)
library(mgcv)
library(ggplot2)
library(e1071)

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


### PLOT result
par(mfrow = c(1, 1))

# Rainfall
plot(gam.fit3, select = 1, ylim = c(-4, 4),
     main = "sqrt Pesticide")

# Green vegetation
plot(gam.fit2, select = 2, ylim = c(-3, 3),
     main = "sqrt Pesticide")

# Intensive horticulture
plot(gam.fit2, select = 3, ylim = c(-5, 5),
     main = "sqrt Pesticide")

# Irrigated perennial horticulture
plot(gam.fit2, select = 4, ylim = c(-5, 8),
     main = "sqrt Pesticide")

# Macadamia
plot(gam.fit2, select = 5, ylim = c(-5, 5),
     main = "sqrt Pesticide")

# Validation
###################################
# Initialize empty vectors to store predictions
predicted_values <- numeric(nrow(m))
absolute_percentage_errors <- numeric(nrow(m))

# Loop over each observation
for (i in 1:nrow(m)) {
  
  # Create training and testing datasets
  train_data <- m[-i, ]
  test_data <- m[i, , drop = FALSE]
  
  # Fit GAM model to training data
  model <- mgcv::gam(
    sqrt(Pesticide) ~
      s(Rainfall) +
      s(Green_veg..) +
      s(Intensive.horticulture) +
      s(Irrigated.perennial.horticulture) +
      s(macadamia),
    data = train_data
  )
  
  # Predict sqrt(Pesticide) for the left-out observation
  predicted_values[i] <- predict(
    model,
    newdata = test_data,
    type = "response"
  )
}

# Actual values on sqrt(Pesticide) scale
actual_values <- sqrt(m$Pesticide)

# Calculate MAPE
absolute_percentage_errors <-
  abs((actual_values - predicted_values) / actual_values) * 100

mape <- mean(absolute_percentage_errors)

# Calculate MAE
mae <- mean(abs(actual_values - predicted_values))

# Calculate RMSE
rmse <- sqrt(mean((actual_values - predicted_values)^2))

cat("MAPE:", mape, "%\n")
cat("MAE:", mae, "\n")
cat("RMSE:", rmse, "\n")