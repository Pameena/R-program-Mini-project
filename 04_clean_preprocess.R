# STEP 4: Data Cleaning and Preprocessing
library(tidyverse)
library(mlbench)

# Load dataset again
data("PimaIndiansDiabetes2")
df <- as_tibble(PimaIndiansDiabetes2)

# 1️⃣ Check missing values
colSums(is.na(df))

# 2️⃣ Handle missing values
# Replace missing values with median (for numeric columns)
df <- df %>%
  mutate(across(where(is.numeric),
                ~ ifelse(is.na(.), median(., na.rm = TRUE), .)))

# Check again after filling NAs
colSums(is.na(df))

# 3️⃣ Convert diabetes variable to numeric (0 and 1)
# "pos" → 1 (has diabetes), "neg" → 0 (no diabetes)
df <- df %>%
  mutate(diabetes = factor(ifelse(diabetes == "pos", 1, 0)))

# 4️⃣ View cleaned data
head(df)
summary(df)

# 5️⃣ Optional: check distribution after cleaning
table(df$diabetes)

# 6️⃣ Save cleanet (for next steps)
write_csv(df, "cleaned_diabetes.csv")
cat("✅ Data cleaned and saved as cleaned_diabetes.csv\n")
