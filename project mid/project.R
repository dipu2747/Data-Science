# Installing Required Packages

install.packages("tidyverse")
install.packages("ggplot2")
install.packages("caret")
install.packages("dplyr")
install.packages("naniar")
install.packages("VIM")
install.packages("caTools")

library(tidyverse)
library(ggplot2)
library(caret)
library(dplyr)
library(naniar)
library(VIM)
library(caTools)




#Loading the Dataset
df <- read.csv("D:/AIUB/10th Semister_2025-2026, Spring/INTRODUCTION TO DATA SCIENCE [L]/PROJECT/archive/loan_approval_dataset.csv", stringsAsFactors = FALSE)

head(df)
str(df)


#Missing Values Detection
missing_counts <- sapply(df, function(x) {
  sum(is.na(x) | (is.character(x) & x == ""))
})

missing_counts

# Convert empty strings to NA
df$education[df$education == ""] <- NA
df$self_employed[df$self_employed == ""] <- NA
df$loan_status[df$loan_status == ""] <- NA

# Replace categorical missing values
df$education[is.na(df$education)] <- "Unknown"
df$self_employed[is.na(df$self_employed)] <- "Unknown"
df$loan_status[is.na(df$loan_status)] <- "Unknown"

# Replace numeric missing values with mean
df$income_annum[is.na(df$income_annum)] <- mean(df$income_annum, na.rm = TRUE)
df$loan_amount[is.na(df$loan_amount)] <- mean(df$loan_amount, na.rm = TRUE)
df$cibil_score[is.na(df$cibil_score)] <- mean(df$cibil_score, na.rm = TRUE)


gg_miss_var(df)
vis_miss(df)


sum(duplicated(df))
df <- df[!duplicated(df), ]

boxplot(df$income_annum, main = "Outliers in Income")

Q1 <- quantile(df$income_annum, 0.25, na.rm = TRUE)
Q3 <- quantile(df$income_annum, 0.75, na.rm = TRUE)
IQR_val <- IQR(df$income_annum, na.rm = TRUE)

lower_bound <- Q1 - 1.5 * IQR_val
upper_bound <- Q3 + 1.5 * IQR_val

df <- df[df$income_annum >= lower_bound & df$income_annum <= upper_bound, ]






df$loan_status <- ifelse(df$loan_status == "Approved", 1, 0)
df$education <- as.numeric(as.factor(df$education))
df$self_employed <- as.numeric(as.factor(df$self_employed))


df$income_group <- cut(df$income_annum,
                       breaks = c(0, 500000, 1000000, 2000000, Inf),
                       labels = c("Low", "Medium", "High", "Very High"))

df$cibil_group <- cut(df$cibil_score,
                      breaks = c(300, 600, 700, 800, 900),
                      labels = c("Poor", "Average", "Good", "Excellent"))











df$income_norm <- scale(df$income_annum)
df$loan_amount_norm <- scale(df$loan_amount)




table(df$loan_status)

set.seed(123)
max_n <- max(table(df$loan_status))

df_balanced <- df %>%
  group_by(loan_status) %>%
  slice_sample(n = max_n, replace = TRUE) %>%
  ungroup()

table(df_balanced$loan_status)



df_balanced$loan_status <- as.factor(df_balanced$loan_status)

set.seed(123)
split <- sample.split(df_balanced$loan_status, SplitRatio = 0.7)

train_data <- subset(df_balanced, split == TRUE)
test_data  <- subset(df_balanced, split == FALSE)


summary(df$income_annum)

df %>%
  group_by(loan_status) %>%
  summarise(
    Mean_Income = mean(income_annum, na.rm = TRUE),
    SD_Income = sd(income_annum, na.rm = TRUE)
  )


# Mean income by loan status
df %>%
  group_by(loan_status) %>%
  summarise(
    Mean_Income = mean(income_annum, na.rm = TRUE),
    Mean_Loan = mean(loan_amount, na.rm = TRUE),
    Mean_CIBIL = mean(cibil_score, na.rm = TRUE)
  )

# Variation comparison
df %>%
  group_by(loan_status) %>%
  summarise(
    SD_Income = sd(income_annum, na.rm = TRUE),
    SD_Loan = sd(loan_amount, na.rm = TRUE)
  )


ggplot(df, aes(x = factor(loan_status))) +
  geom_bar(fill = "skyblue") +
  ggtitle("Loan Approval Count")


ggplot(df, aes(income_annum)) +
  geom_histogram(fill = "purple", bins = 30) +
  ggtitle("Income Distribution")


ggplot(df, aes(x = factor(loan_status), y = income_annum, fill = factor(loan_status))) +
  geom_boxplot() +
  ggtitle("Income vs Loan Status")




# Filter high income applicants
high_income <- df %>% filter(income_annum > 1000000)

# Filter approved loans
approved_loans <- df %>% filter(loan_status == 1)

# Filter self employed applicants
self_employed_people <- df %>% filter(self_employed == 1)


# Summary to detect invalid values
summary(df)

# Check invalid income
invalid_income <- df %>% filter(income_annum <= 0)

# Check invalid loan amount
invalid_loan <- df %>% filter(loan_amount <= 0)

invalid_income
invalid_loan

#CIBIL Group vs Loan Status
ggplot(df, aes(x = factor(loan_status), y = cibil_score, fill = factor(loan_status))) +
  geom_boxplot() +
  ggtitle("CIBIL Score vs Loan Status")

ggplot(df, aes(x = income_annum)) +
  geom_dotplot(binwidth = 50000, fill = "blue") +
  ggtitle("Dot Plot of Income")


ggplot(df, aes(x = income_annum, y = loan_amount)) +
  geom_point(color = "red") +
  ggtitle("Income vs Loan Amount")    

ggplot(df, aes(x = factor(education), fill = factor(loan_status))) +
  geom_bar(position = "dodge") +
  ggtitle("Education vs Loan Status")






loan_counts <- table(df$loan_status)

pie(loan_counts, col = c("blue", "green"),
    main = "Loan Approval Distribution")
ggplot(df, aes(x = factor(loan_status), y = income_annum, fill = factor(loan_status))) +
  geom_violin() +
  ggtitle("Income Distribution by Loan Status")














