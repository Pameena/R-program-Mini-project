# STEP 3: Load and Explore Diabetes Dataset
library(tidyverse)
library(mlbench)

# Load the dataset
data("PimaIndiansDiabetes2")

# Convert to tibble (modern data frame)
df <- as_tibble(PimaIndiansDiabetes2)

# View first few rows
head(df)

# Check the structure of the dataset
glimpse(df)

# View summary statistics
summary(df)

# Check how many people have diabetes (target variable)
table(df$diabetes)

# Check for missing values in each column
colSums(is.na(df))

# Check the proportion of diabetes vs non-diabetes
prop.table(table(df$diabetes))


# Histogram of glucose levels
ggplot(df, aes(x = glucose, fill = diabetes)) +
  geom_histogram(bins = 30, alpha = 0.7, position = "identity") +
  theme_minimal() +
  labs(title = "Glucose Distribution by Diabetes Status")

# Boxplot of BMI
ggplot(df, aes(x = diabetes, y = mass, fill = diabetes)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "BMI vs Diabetes Status", x = "Diabetes", y = "BMI")

# Correlation check (numeric columns only)
numeric_df <- df %>% select(where(is.numeric))
cor_matrix <- cor(numeric_df, use = "complete.obs")
print(cor_matrix)

