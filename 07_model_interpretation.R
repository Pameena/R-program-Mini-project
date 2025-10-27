# STEP 7: Interpreting Logistic Regression Coefficients

library(tidyverse)
library(broom)

# 1️⃣ Load trained model
model <- readRDS("logistic_model.rds")

# 2️⃣ Summarize model coefficients
summary(model)

# 3️⃣ Create a tidy summary using broom
tidy_summary <- tidy(model)

# 4️⃣ Add odds ratio (exp of coefficients)
tidy_summary <- tidy_summary %>%
  mutate(odds_ratio = exp(estimate)) %>%
  arrange(desc(abs(estimate)))

# 5️⃣ Display tidy summary
print(tidy_summary)

# 6️⃣ Visualize the effect of predictors (optional)
tidy_summary %>%
  filter(term != "(Intercept)") %>%
  ggplot(aes(x = reorder(term, odds_ratio), y = odds_ratio)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Effect of Variables on Diabetes Odds",
       x = "Variables",
       y = "Odds Ratio (>1 increases risk)") +
  theme_minimal()
