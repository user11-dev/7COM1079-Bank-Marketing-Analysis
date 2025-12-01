# Load required libraries
if(!require(readxl)) install.packages("readxl")
if(!require(dplyr)) install.packages("dplyr")
if(!require(ggplot2)) install.packages("ggplot2")
if(!require(effsize)) install.packages("effsize")
if(!require(corrplot)) install.packages("corrplot")

library(readxl)
library(dplyr)
library(ggplot2)
library(effsize)
library(corrplot)

# 1. Import the Dataset
data <- read_excel("C:/Users/admin/Downloads/RStudio/30 nov/bank-additional-full (1).xlsx")

# 2. Clean and Prepare Data
data$y <- as.factor(tolower(data$y))

data <- data %>%
  mutate(
    age = as.numeric(age),
    duration = as.numeric(duration),
    job = as.factor(job),
    marital = as.factor(marital),
    education = as.factor(education),
    default = as.factor(default),
    housing = as.factor(housing),
    loan = as.factor(loan),
    contact = as.factor(contact),
    month = as.factor(month),
    day_of_week = as.factor(day_of_week),
    poutcome = as.factor(poutcome)
  ) %>%
  filter(!is.na(duration))

# 3. Explore the Data
cat("\nSummary of numeric variables:\n")
print(summary(data[, sapply(data, is.numeric)]))

cat("\nFrequency of subscription outcome (y):\n")
print(table(data$y))

# 4. Visualisations

# Bar plot: Subscription by Job
ggplot(data, aes(x = job, fill = y)) +
  geom_bar(position = "dodge") +
  labs(title = "Figure 1: Term Deposit Subscription by Job",
       x = "Job",
       y = "Count",
       fill = "Subscribed") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Histogram: Age distribution by subscription
ggplot(data, aes(x = age, fill = y)) +
  geom_histogram(binwidth = 5, position = "dodge", color = "black") +
  labs(title = "Figure 2: Age Distribution by Subscription Outcome",
       x = "Age",
       y = "Count",
       fill = "Subscribed")

# Boxplot: Call duration by subscription
ggplot(data, aes(x = y, y = duration, fill = y)) +
  geom_boxplot() +
  labs(title = "Figure 3: Call Duration by Subscription Outcome",
       x = "Subscribed",
       y = "Call Duration (seconds)",
       fill = "Subscribed")

# Improved correlation heatmap
numeric_data <- data[, sapply(data, is.numeric)]
corr_matrix <- cor(numeric_data)
corrplot(corr_matrix, method = "color", type = "upper", 
         tl.col = "black", tl.srt = 45, addCoef.col = "black",
         number.cex = 0.7, title = "Figure 4: Correlation Heatmap of Numeric Variables", mar=c(0,0,2,0))

# Contingency tables
table_marital <- table(data$marital, data$y)
table_education <- table(data$education, data$y)
table_housing <- table(data$housing, data$y)

cat("\nTable 1: Marital Status vs Subscription\n")
print(table_marital)

cat("\nTable 2: Education vs Subscription\n")
print(table_education)

cat("\nTable 3: Housing vs Subscription\n")
print(table_housing)

# 5. Statistical Analysis
shapiro_result <- shapiro.test(data$duration[1:5000])
cat("\nShapiro-Wilk Test for Normality (duration, sample 5000):\n")
print(shapiro_result)

# Summary statistics for duration by subscription
duration_summary <- data %>% 
  group_by(y) %>% 
  summarise(mean_duration = mean(duration),
            sd_duration = sd(duration),
            n = n())
cat("\nTable 4: Summary Statistics for Duration by Subscription\n")
print(duration_summary)

# Two-sample t-test
t_test_result <- t.test(duration ~ y, data = data)
cat("\nTwo-Sample Welch t-test for Duration by Subscription:\n")
print(t_test_result)

# Effect size
effect_size <- cohen.d(duration ~ y, data = data)
cat("\nCohen's d Effect Size:\n")
print(effect_size)

# Chi-square tests for categorical variables
chi_test_marital <- chisq.test(table_marital)
cat("\nChi-Square Test: Marital Status vs Subscription\n")
print(chi_test_marital)

chi_test_education <- chisq.test(table_education)
cat("\nChi-Square Test: Education vs Subscription\n")
print(chi_test_education)

chi_test_housing <- chisq.test(table_housing)
cat("\nChi-Square Test: Housing vs Subscription\n")
print(chi_test_housing)

