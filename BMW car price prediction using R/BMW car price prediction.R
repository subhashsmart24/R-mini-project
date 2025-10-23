# ----------------------------------------------------
# 🚗 BMW Car Price Prediction using Linear Regression
# ----------------------------------------------------

# Step 1: Install required package (only first time)
# Uncomment if not installed
# install.packages("Metrics")

# Step 2: Load the necessary library
install.packages("Metrics")
library(Metrics)

# Step 3: Load the dataset (update path if needed)
bmw <- read.csv("C:/Users/subha/Downloads/bmw.csv")

# Step 4: Check structure of data
str(bmw)

# Step 5: Convert text columns to factors
bmw$model <- as.factor(bmw$model)
bmw$transmission <- as.factor(bmw$transmission)
bmw$fuelType <- as.factor(bmw$fuelType)

# Step 6: Split the data into Train (80%) and Test (20%)
set.seed(123)  # ensures same split every time
sample_index <- sample(1:nrow(bmw), 0.8 * nrow(bmw))
train <- bmw[sample_index, ]
test <- bmw[-sample_index, ]

# Step 7: Build the Linear Regression model
lm_model <- lm(price ~ year + mileage + tax + mpg + engineSize + 
                 transmission + fuelType + model, data = train)

# Step 8: Check model summary (coefficients, R² value, etc.)
summary(lm_model)

# Step 9: Predict prices on test data
predictions <- predict(lm_model, newdata = test)

# Step 10: Evaluate model performance
rmse_value <- rmse(test$price, predictions)
mae_value <- mae(test$price, predictions)
cat("RMSE (Root Mean Squared Error):", rmse_value, "\n")
cat("MAE (Mean Absolute Error):", mae_value, "\n")

# Step 11: Compare Actual vs Predicted values
result <- data.frame(Actual = test$price, Predicted = round(predictions, 0))
head(result)

# Step 12: Visualization
plot(test$price, predictions,
     col = "blue", pch = 19,
     xlab = "Actual Price",
     ylab = "Predicted Price",
     main = "Actual vs Predicted BMW Prices")
abline(0, 1, col = "red", lwd = 2)
