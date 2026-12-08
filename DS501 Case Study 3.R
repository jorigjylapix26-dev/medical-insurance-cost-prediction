install.packages("ggplot2")
library(ggplot2)

insurance <- read.csv("insurance.csv")

# Displays the first six observations
head(insurance)

# Displays the dimensions of the data set
dim(insurance)

# Displays the variable names
names(insurance)

# Examines variable types and structure
str(insurance)

# Displays summary statistics
summary(insurance)

# Counts missing values in each column
colSums(is.na(insurance))

# Converts categorical data into factors
insurance$sex <- factor(insurance$sex)
insurance$smoker <- factor(insurance$smoker)
insurance$region <- factor(insurance$region)

# Counts duplicate observations
sum(duplicated(insurance))

# Removes duplicate observations
insurance <- unique(insurance)

ggplot(insurance, aes(x = charges)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Medical Charges",
    x = "Medical Charges ($)",
    y = "Frequency"
  ) +
  theme_minimal()

ggplot(insurance, aes(x = age, y = charges)) +
  geom_point(alpha = 0.5) +
  labs(
    title = "Age vs. Medical Charges",
    x = "Age",
    y = "Medical Charges ($)"
  ) +
  theme_minimal()

ggplot(insurance, aes(x = smoker, y = charges)) +
  geom_boxplot() +
  labs(
    title = "Medical Charges by Smoking Status",
    x = "Smoker",
    y = "Medical Charges ($)"
  ) +
  theme_minimal()

ggplot(insurance, aes(x = bmi, y = charges, color = smoker)) +
  geom_point(alpha = 0.5) +
  labs(
    title = "BMI vs. Medical Charges by Smoking Status",
    x = "BMI",
    y = "Medical Charges ($)",
    color = "Smoker"
  ) +
  theme_minimal()

# Sets seed for reproducibility
set.seed(123)

# Determines training sample size
n <- nrow(insurance)
training_size <- floor(0.8 * n)

# Randomly selects training observations
training_indices <- sample(seq_len(n), size = training_size)

# Splits data into training and testing data sets
training <- insurance[training_indices, ]
testing <- insurance[-training_indices, ]

# Verify dimensions
dim(training)
dim(testing)

model1 <- lm(
  charges ~ age + sex + bmi + children + smoker + region,
  data = training
)

# Fit multiple linear regression model with interaction
model2 <- lm(
  charges ~ age + sex + bmi + children + smoker + region +
    bmi:smoker,
  data = training
)

summary(model2)

# Fit baseline multiple linear regression model
model1 <- lm(
  charges ~ age + sex + bmi + children + smoker + region,
  data = training
)

# Display model results
summary(model1)


# Generates predictions using the testing dataset
predictions1 <- predict(model1, newdata = testing)
predictions2 <- predict(model2, newdata = testing)

# Stores actual medical charges
actual <- testing$charges

# Computes and stores model error
errors1 <- actual - predictions1
errors2 <- actual - predictions2

# Computes and stores mean error
mae1 <- mean(abs(errors1))
mae2 <- mean(abs(errors2))

rmse1 <- sqrt(mean(errors1^2))
rmse2 <- sqrt(mean(errors2^2))

sst <- sum((actual - mean(actual))^2)

r2_1 <- 1 - sum(errors1^2) / sst
r2_2 <- 1 - sum(errors2^2) / sst

# Compare model performance
results <- data.frame(
  Model = c("Baseline", "Interaction"),
  MAE = c(mae1, mae2),
  RMSE = c(rmse1, rmse2),
  R_squared = c(r2_1, r2_2)
)

print(results)

prediction_data <- data.frame(
  Actual = rep(actual, 2),
  Predicted = c(predictions1, predictions2),
  Residual = c(errors1, errors2),
  Model = rep(
    c("Baseline", "Interaction"),
    each = length(actual)
  )
)

ggplot(prediction_data, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.5) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed"
  ) +
  facet_wrap(~ Model) +
  labs(
    title = "Actual vs. Predicted Medical Charges",
    x = "Actual Charges ($)",
    y = "Predicted Charges ($)"
  ) +
  theme_minimal()

ggplot(prediction_data, aes(x = Predicted, y = Residual)) +
  geom_point(alpha = 0.5) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  facet_wrap(~ Model) +
  labs(
    title = "Prediction Error Analysis",
    x = "Predicted Charges ($)",
    y = "Prediction Error ($)"
  ) +
  theme_minimal()

# Investigate the three strata of medical charges

insurance$risk_group <- with(
  insurance,
  ifelse(
    smoker == "no",
    "Nonsmoker",
    ifelse(
      bmi < 30,
      "Smoker (BMI < 30)",
      "Smoker (BMI >= 30)"
    )
  )
)

ggplot(
  insurance,
  aes(x = age, y = charges, color = risk_group)
) +
  geom_point(alpha = 0.6) +
  labs(
    title = "Age vs. Medical Charges by Risk Group",
    x = "Age",
    y = "Medical Charges ($)",
    color = "Risk Group"
  ) +
  theme_minimal()










