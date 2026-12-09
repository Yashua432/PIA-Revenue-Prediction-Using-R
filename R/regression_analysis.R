R/regression_analysis.R
# ============================================================
# Course: Introduction to Regression Analysis
# Project: Simple Linear Regression on PIA Flight Operations Dataset
# Software: R / RStudio
# Objective: Analyze the relationship between ticket price and revenue
# ============================================================

# 1. Load required libraries
library(readxl)
library(ggplot2)

# 2. Import PIA dataset from Excel
airline <- read_excel(file.choose())

# 3. Exploratory data inspection
dim(airline)
head(airline, 20)
View(airline)
colnames(airline)
names(airline)
str(airline)

# 4. Scatter plot: Revenue vs Ticket Price
ggplot(data = airline) +
  geom_point(
    mapping = aes(x = Ticket_Price_USD, y = Revenue_USD),
    colour = "darkcyan"
  )

# 5. Fit the Simple Linear Regression model
fit <- lm(Revenue_USD ~ Ticket_Price_USD, data = airline)

# Display regression results
summary(fit)

# 6. Generate predicted values
yhat <- predict(fit)
actual <- airline$Revenue_USD

# Calculate prediction errors
errors <- actual - yhat

# 7. Calculate model evaluation metrics
mse <- mean(errors^2)
rmse <- sqrt(mse)
mae <- mean(abs(errors))
mape <- mean(abs(errors / actual)) * 100

# 8. Display evaluation results
cat("Mean Squared Error (MSE):", mse, "\n")
cat("Root Mean Squared Error (RMSE):", rmse, "\n")
cat("Mean Absolute Error (MAE):", mae, "\n")
cat("Mean Absolute Percentage Error (MAPE):", mape, "%\n")
