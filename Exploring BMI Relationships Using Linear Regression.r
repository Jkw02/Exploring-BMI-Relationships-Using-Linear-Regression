install.packages("lmtest")
install.packages("haven")
install.packages("tidyverse")


# Load packages
library(haven)      # for reading Stata dataset files
library(tidyverse)  # for manipulating data (includes multiple packages)
library(lmtest)     # for likelihood ratio test


# Load data
data <- read_dta("bmi.dta")

# Count IDs
n_distinct(data$patid)

# Graph outcome
hist(data$bmi)
summary(data$bmi)


# Explanatory variable
hist(data$age)
summary(data$age)

## print a histogram using ggplot2
ggplot(data, aes(x = age)) +
  geom_bar(aes(y = after_stat(count) / sum(after_stat(count)) * 100), stat = "count") +
  labs(y = "Percentage", x = "Age") +
  scale_y_continuous(labels = scales::percent)


# Sex
table(data$sex)             # for frequency
prop.table(table(data$sex)) # for percentages




# Look at relationship (Scatterplot)
plot(data$age, data$bmi, xlab = "Age", ylab = "BMI", main = "Scatter Plot of BMI vs Age", pch = 19)


# Regression model
mA <- lm(bmi ~ age, data = data)
summary(mA)


# Likelihood ratio test for age
mB <- lm(bmi ~ 1, data = data)
summary(mB)

lrtest(mA, mB)


# Look at both together
plot(data$age, data$bmi, xlab = "Age", ylab = "BMI", main = "Scatter Plot of BMI vs Age", pch = 19)
model <- lm(bmi ~ age, data = data)
abline(model, col = "red", lwd = 2) # lwd thickens line


# Non-linear relationship between BMI and age
mC <- lm(bmi ~ age + I(age^2), data = data)
summary(mC)


# Effect of sex
mD <- lm(bmi ~ age + sex, data = data)
summary(mD)


# Does the age-BMI association vary by sex?
mE <- lm(bmi ~ sex*age, data = data)
summary(mE)


# Plot for showing that the association between BMI and age varies by sex

# Load necessary library
library(haven)

# Create a scatter plot of BMI vs Age
plot(data$age, data$bmi, xlab = "Age", ylab = "BMI", main = "Scatter Plot of BMI vs Age", pch = 19)

# Fit the two regression models
mD <- lm(bmi ~ age + sex, data = data)     # Model with additive effects of age and sex
mE <- lm(bmi ~ sex*age, data = data)       # Model with interaction between sex and age

# Generate a sequence of ages for prediction (based on the range of the data)
age_seq <- seq(min(data$age), max(data$age), length.out = 100)

# Create predictions for males (sex = 0) and females (sex = 1)
# For mD (additive model)
pred_mD_male <- predict(mD, newdata = data.frame(age = age_seq, sex = 0))
pred_mD_female <- predict(mD, newdata = data.frame(age = age_seq, sex = 1))

# For mE (interaction model)
pred_mE_male <- predict(mE, newdata = data.frame(age = age_seq, sex = 0))
pred_mE_female <- predict(mE, newdata = data.frame(age = age_seq, sex = 1))

# Plot regression lines for mD
lines(age_seq, pred_mD_male, col = "red", lwd = 2, lty = 1)   # Line for males in red
lines(age_seq, pred_mD_female, col = "red", lwd = 2, lty = 2) # Line for females in red (dashed)

# Plot regression lines for mE
lines(age_seq, pred_mE_male, col = "green", lwd = 2, lty = 1)  # Line for males in green
lines(age_seq, pred_mE_female, col = "green", lwd = 2, lty = 2) # Line for females in green (dashed)

# Add legend for clarity
legend("topright", legend = c("mD (Male)", "mD (Female)", "mE (Male)", "mE (Female)"),
       col = c("red", "red", "green", "green"), lty = c(1, 2, 1, 2), lwd = 2)




# Fit model
model <- lm(bmi ~ age, data = data)

# Predicted values (yhat)
data$yhat <- predict(model)

# Standard errors for the fitted values (stdp equivalent)
pred_se_line <- predict(model, se.fit = TRUE)

# Standard errors for the predictions (stdf equivalent)
pred_se_predict <- predict(model, interval = "prediction", level = 0.95)

# Store the standard errors for the fitted line
data$se_line <- pred_se_line$se.fit

# Store the upper and lower bounds of the prediction interval
data$lb_pi <- pred_se_predict[, "lwr"]
data$ub_pi <- pred_se_predict[, "upr"]

# 95% confidence intervals for the mean
data$ub_ci <- data$yhat + 1.96 * data$se_line
data$lb_ci <- data$yhat - 1.96 * data$se_line


# Sort the dataframe by age 
data <- data %>%
  arrange(age)

# Scatter plot of bmi vs age
plot(data$age, data$bmi, pch = 19, xlab = "Age", ylab = "BMI", main = "BMI vs Age with Confidence and Prediction Intervals")

# Add the fitted line (yhat)
lines(data$age, data$yhat, col = "blue", lwd = 2)

# Add the 95% confidence intervals (CI)
lines(data$age, data$ub_ci, col = "red", lwd = 2, lty = 2)  # Upper CI
lines(data$age, data$lb_ci, col = "red", lwd = 2, lty = 2)  # Lower CI

# Add the 95% prediction intervals (PI)
lines(data$age, data$ub_pi, col = "green", lwd = 2, lty = 3)  # Upper PI
lines(data$age, data$lb_pi, col = "green", lwd = 2, lty = 3)  # Lower PI