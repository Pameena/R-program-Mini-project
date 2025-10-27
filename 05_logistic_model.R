# STEP 5: Train-Test Split and Logistic Regression Model
library(tidyverse)
library(caret)

# 1️⃣ Load the cleaned dataset
df <- read_csv("cleaned_diabetes.csv")

# 2️⃣ Check structure
glimpse(df)

# 3️⃣ Split data: 75% training, 25% testing
set.seed(123)  # for reproducibility
train_index <- createDataPartition(df$diabetes, p = 0.75, list = FALSE)
train_data <- df[train_index, ]
test_data <- df[-train_index, ]

# Confirm split
cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")

# 4️⃣ Build Logistic Regression Model
# diabetes ~ . means "diabetes as target, all other columns as predictors"
model <- glm(diabetes ~ ., data = train_data, family = binomial)

# View model summary
summary(model)

# 5️⃣ Predict on test data
pred_prob <- predict(model, newdata = test_data, type = "response")

# Convert probabilities to classes (threshold 0.5)
pred_class <- ifelse(pred_prob >= 0.5, 1, 0)

# 6️⃣ Evaluate the model
conf_mat <- confusionMatrix(
  factor(pred_class),
  factor(test_data$diabetes),
  positive = "1"
)

print(conf_mat)

# 7️⃣ Optional: Check model coefficients (odds ratios)
exp(cbind(Odds_Ratio = coef(model), confint(model)))

# 8️⃣ Save model
saveRDS(model, "logistic_model.rds")
cat("✅ Logistic Regression Model saved as logistic_model.rds\n")

