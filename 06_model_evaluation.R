# STEP 6: Model Evaluation using ROC Curve and AUC

library(tidyverse)
library(pROC)
library(caret)

# 1️⃣ Load the cleaned data and trained model
df <- read_csv("cleaned_diabetes.csv")
model <- readRDS("logistic_model.rds")

# 2️⃣ Split data again (same way as before)
set.seed(123)
train_index <- createDataPartition(df$diabetes, p = 0.75, list = FALSE)
test_data <- df[-train_index, ]  # use the test set only

# 3️⃣ Predict probabilities on the test data
pred_prob <- predict(model, newdata = test_data, type = "response")

# 4️⃣ Compute ROC curve
roc_obj <- roc(test_data$diabetes, pred_prob)

# 5️⃣ Print AUC value
auc_value <- auc(roc_obj)
cat("✅ Area Under the Curve (AUC):", round(auc_value, 3), "\n")

# 6️⃣ Plot ROC curve
plot(roc_obj, col = "blue", lwd = 3,
     main = paste("ROC Curve (AUC =", round(auc_value, 3), ")"))
abline(a = 0, b = 1, lty = 2, col = "gray")  # diagonal reference line

# 7️⃣ (Optional) Find optimal threshold (Youden's Index)
best_coords <- coords(roc_obj, "best", best.method = "youden",
                      ret = c("threshold", "sensitivity", "specificity"))
print(best_coords)
