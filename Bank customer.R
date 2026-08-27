# ============================================================
# BANK CUSTOMER CHURN ANALYTICS USING R
# ============================================================

# 1. Install packages if required
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("corrplot")

library(ggplot2)
library(dplyr)
library(corrplot)

# ------------------------------------------------------------
# 2. Create Bank Customer Dataset
# ------------------------------------------------------------

set.seed(123)

n <- 500

customer_data <- data.frame(
  CustomerID = 1001:(1000 + n),
  CreditScore = sample(350:850, n, replace = TRUE),
  Geography = sample(c("France", "Germany", "Spain"),
                     n, replace = TRUE),
  Gender = sample(c("Male", "Female"), n, replace = TRUE),
  Age = sample(18:75, n, replace = TRUE),
  Tenure = sample(0:10, n, replace = TRUE),
  Balance = round(runif(n, 0, 250000), 2),
  NumOfProducts = sample(1:4, n, replace = TRUE),
  HasCrCard = sample(c(0, 1), n, replace = TRUE),
  IsActiveMember = sample(c(0, 1), n, replace = TRUE),
  EstimatedSalary = round(runif(n, 20000, 200000), 2)
)

# ------------------------------------------------------------
# 3. Create Churn Variable
# ------------------------------------------------------------

churn_probability <- 0.15

churn <- rbinom(n, 1, churn_probability)

# Increase churn for inactive customers
churn[customer_data$IsActiveMember == 0] <-
  rbinom(sum(customer_data$IsActiveMember == 0), 1, 0.30)

# Increase churn for customers with 3 or more products
churn[customer_data$NumOfProducts >= 3] <-
  rbinom(sum(customer_data$NumOfProducts >= 3), 1, 0.35)

customer_data$Churn <- churn

# ------------------------------------------------------------
# 4. Display Basic Dataset Information
# ------------------------------------------------------------

print(head(customer_data))

print(tail(customer_data))

print(dim(customer_data))

print(names(customer_data))

str(customer_data)

summary(customer_data)

# ------------------------------------------------------------
# 5. Check Missing Values
# ------------------------------------------------------------

missing_values <- colSums(is.na(customer_data))

print(missing_values)

# Remove missing values if any
customer_data <- na.omit(customer_data)

# ------------------------------------------------------------
# 6. Check Duplicate Records
# ------------------------------------------------------------

duplicate_count <- sum(duplicated(customer_data))

cat("Number of duplicate records:", duplicate_count, "\n")

customer_data <- customer_data[!duplicated(customer_data), ]

# ------------------------------------------------------------
# 7. Convert Variables into Factors
# ------------------------------------------------------------

customer_data$Geography <- as.factor(customer_data$Geography)

customer_data$Gender <- as.factor(customer_data$Gender)

customer_data$Churn <- as.factor(customer_data$Churn)

# ------------------------------------------------------------
# 8. Churn Count
# ------------------------------------------------------------

churn_count <- table(customer_data$Churn)

print(churn_count)

# ------------------------------------------------------------
# 9. Churn Percentage
# ------------------------------------------------------------

churn_percentage <- prop.table(churn_count) * 100

print(round(churn_percentage, 2))

# ------------------------------------------------------------
# 10. Gender-wise Churn Analysis
# ------------------------------------------------------------

gender_churn <- customer_data %>%
  group_by(Gender) %>%
  summarise(
    Total_Customers = n(),
    Churned_Customers = sum(Churn == 1),
    Churn_Rate = mean(Churn == 1) * 100
  )

print(gender_churn)

# ------------------------------------------------------------
# 11. Geography-wise Churn Analysis
# ------------------------------------------------------------

geo_churn <- customer_data %>%
  group_by(Geography) %>%
  summarise(
    Total_Customers = n(),
    Churned_Customers = sum(Churn == 1),
    Churn_Rate = mean(Churn == 1) * 100
  )

print(geo_churn)

# ------------------------------------------------------------
# 12. Active Member Churn Analysis
# ------------------------------------------------------------

active_churn <- customer_data %>%
  group_by(IsActiveMember) %>%
  summarise(
    Total_Customers = n(),
    Churned_Customers = sum(Churn == 1),
    Churn_Rate = mean(Churn == 1) * 100
  )

print(active_churn)

# ------------------------------------------------------------
# 13. Product-wise Churn Analysis
# ------------------------------------------------------------

product_churn <- customer_data %>%
  group_by(NumOfProducts) %>%
  summarise(
    Total_Customers = n(),
    Churned_Customers = sum(Churn == 1),
    Churn_Rate = mean(Churn == 1) * 100
  )

print(product_churn)

# ------------------------------------------------------------
# 14. Credit Score Analysis
# ------------------------------------------------------------

credit_analysis <- customer_data %>%
  group_by(Churn) %>%
  summarise(
    Average_CreditScore = mean(CreditScore),
    Minimum_CreditScore = min(CreditScore),
    Maximum_CreditScore = max(CreditScore)
  )

print(credit_analysis)

# ------------------------------------------------------------
# 15. Age Analysis
# ------------------------------------------------------------

age_analysis <- customer_data %>%
  group_by(Churn) %>%
  summarise(
    Average_Age = mean(Age),
    Minimum_Age = min(Age),
    Maximum_Age = max(Age)
  )

print(age_analysis)

# ------------------------------------------------------------
# 16. Balance Analysis
# ------------------------------------------------------------

balance_analysis <- customer_data %>%
  group_by(Churn) %>%
  summarise(
    Average_Balance = mean(Balance),
    Maximum_Balance = max(Balance)
  )

print(balance_analysis)

# ------------------------------------------------------------
# 17. Salary Analysis
# ------------------------------------------------------------

salary_analysis <- customer_data %>%
  group_by(Churn) %>%
  summarise(
    Average_Salary = mean(EstimatedSalary)
  )

print(salary_analysis)

# ------------------------------------------------------------
# 18. Tenure Analysis
# ------------------------------------------------------------

tenure_analysis <- customer_data %>%
  group_by(Tenure) %>%
  summarise(
    Customers = n(),
    Churned = sum(Churn == 1),
    Churn_Rate = mean(Churn == 1) * 100
  )

print(tenure_analysis)

# ------------------------------------------------------------
# 19. Correlation Analysis
# ------------------------------------------------------------

numeric_data <- customer_data %>%
  select(
    CreditScore,
    Age,
    Tenure,
    Balance,
    NumOfProducts,
    HasCrCard,
    IsActiveMember,
    EstimatedSalary
  )

correlation_matrix <- cor(numeric_data)

print(round(correlation_matrix, 2))

corrplot(
  correlation_matrix,
  method = "circle",
  type = "upper"
)

# ------------------------------------------------------------
# 20. Visualization - Churn Distribution
# ------------------------------------------------------------

ggplot(customer_data, aes(x = Churn)) +
  geom_bar() +
  labs(
    title = "Customer Churn Distribution",
    x = "Churn Status",
    y = "Number of Customers"
  )

# ------------------------------------------------------------
# 21. Visualization - Gender Churn
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = Gender, fill = Churn)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Gender-wise Customer Churn",
    x = "Gender",
    y = "Customers"
  )

# ------------------------------------------------------------
# 22. Visualization - Geography Churn
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = Geography, fill = Churn)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Geography-wise Customer Churn",
    x = "Country",
    y = "Customers"
  )

# ------------------------------------------------------------
# 23. Visualization - Age Distribution
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = Age, fill = Churn)) +
  geom_histogram(
    bins = 20,
    position = "identity",
    alpha = 0.6
  ) +
  labs(
    title = "Age Distribution of Customers",
    x = "Age",
    y = "Frequency"
  )

# ------------------------------------------------------------
# 24. Visualization - Credit Score
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = Churn, y = CreditScore)) +
  geom_boxplot() +
  labs(
    title = "Credit Score vs Churn",
    x = "Churn",
    y = "Credit Score"
  )

# ------------------------------------------------------------
# 25. Visualization - Balance
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = Churn, y = Balance)) +
  geom_boxplot() +
  labs(
    title = "Account Balance vs Churn",
    x = "Churn",
    y = "Balance"
  )

# ------------------------------------------------------------
# 26. Visualization - Number of Products
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = factor(NumOfProducts),
           fill = Churn)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Products Owned vs Customer Churn",
    x = "Number of Products",
    y = "Customers"
  )

# ------------------------------------------------------------
# 27. Visualization - Active Members
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = factor(IsActiveMember),
           fill = Churn)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Active Member vs Churn",
    x = "Active Member (0 = No, 1 = Yes)",
    y = "Customers"
  )

# ------------------------------------------------------------
# 28. Visualization - Tenure
# ------------------------------------------------------------

ggplot(customer_data,
       aes(x = factor(Tenure),
           fill = Churn)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Tenure-wise Customer Churn",
    x = "Tenure",
    y = "Customers"
  )

# ------------------------------------------------------------
# 29. Customer Segmentation
# ------------------------------------------------------------

customer_data$CustomerSegment <- ifelse(
  customer_data$Balance > 150000 &
    customer_data$EstimatedSalary > 100000,
  "Premium",
  ifelse(
    customer_data$Balance > 75000,
    "Regular",
    "Basic"
  )
)

segment_analysis <- customer_data %>%
  group_by(CustomerSegment) %>%
  summarise(
    Customers = n(),
    Churned = sum(Churn == 1),
    Churn_Rate = mean(Churn == 1) * 100
  )

print(segment_analysis)

# ------------------------------------------------------------
# 30. High Risk Customers
# ------------------------------------------------------------

high_risk <- customer_data %>%
  filter(
    IsActiveMember == 0 |
    NumOfProducts >= 3 |
    Age > 60
  )

print(head(high_risk, 20))

# ------------------------------------------------------------
# 31. Final Summary
# ------------------------------------------------------------

total_customers <- nrow(customer_data)

total_churned <- sum(customer_data$Churn == 1)

overall_churn_rate <- total_churned /
  total_customers * 100

cat(
  "====================================\n"
)

cat("BANK CUSTOMER CHURN ANALYTICS\n")

cat(
  "====================================\n"
)

cat(
  "Total Customers:",
  total_customers,
  "\n"
)

cat(
  "Total Churned Customers:",
  total_churned,
  "\n"
)

cat(
  "Overall Churn Rate:",
  round(overall_churn_rate, 2),
  "%\n"
)

cat(
  "====================================\n"
)

# End of Project