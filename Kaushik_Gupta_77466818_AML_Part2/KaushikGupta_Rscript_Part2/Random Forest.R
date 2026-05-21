# Load necessary libraries
library(ggplot2)
library(dplyr)
library(RColorBrewer)
library(caret)
library(corrplot)
library(psych)
library(mice)
library(tidyr)

# Load dataset from CSV
campaign_data <- read.csv("D:/Semester 6/AML/Bank Marketing Campaign.csv")

# Dataset dimensions
print(dim(campaign_data))

# Inspect dataset structure
str(campaign_data)

# Summarize dataset
summary(campaign_data)

# Calculate total missing values
total_na <- sum(is.na(campaign_data))
total_na

# Variance calculation
campaign_variance <- var(campaign_data)
campaign_variance

# Identify columns with near-zero variance
nzv_columns <- nearZeroVar(campaign_data)
nzv_columns

# Factor conversion for categorical variables
campaign_data$job <- as.factor(campaign_data$job)
campaign_data$education <- as.factor(campaign_data$education)
campaign_data$marital <- as.factor(campaign_data$marital)
campaign_data$month <- factor(campaign_data$month, levels = c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"))
campaign_data$poutcome <- as.factor(campaign_data$poutcome)
campaign_data$y <- as.factor(campaign_data$y)

# Fact 1: Previous Contact Impact
ggplot(data, aes(x = previous, fill = y)) +
  geom_histogram(bins = 30, position = "identity", alpha = 0.6) +
  theme_minimal() +
  labs(title = "Effect of Previous Contacts on Subscription", x = "Number of Previous Contacts", y = "Count")

# Fact 2: Housing Loan Impact
ggplot(data, aes(x = housing, fill = y)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Impact of Housing Loan on Subscription", y = "Proportion", x = "Housing Loan Status")

# Fact 3: Marital Status vs Education
ggplot(data, aes(x = marital, fill = education)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Education Levels across Marital Status", y = "Proportion", x = "Marital Status")

# Fact 4: Day of Month vs Previous Campaign Outcome
ggplot(data, aes(x = day, fill = poutcome)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Day of Month vs Previous Campaign Outcome", y = "Proportion", x = "Day of Month")

# Fact 5: Job vs Balance and Subscription
ggplot(bank_data, aes(x = job, y = balance, fill = y)) +
  geom_boxplot() +
  theme_minimal() +
  labs(
    title = "Balance Comparison Across Jobs and Subscription",
    y = "Balance (Euros)",
    x = "Job Category"
  )

# Numeric correlations visualization
numeric_campaign <- campaign_data %>% select_if(is.numeric)
corrplot(cor(numeric_campaign, use = "complete.obs"), method = "ellipse", type = "upper")

# PCA analysis
campaign_pca <- principal(numeric_campaign, nfactors = 2, rotate = "varimax", scores = TRUE)
print(campaign_pca)
plot(campaign_pca$scores, main = "PCA Components", xlab = "Component 1", ylab = "Component 2")

# Missing data analysis
column_na_percentage <- colMeans(is.na(campaign_data)) * 100
column_na_percentage

overall_na_percentage <- mean(column_na_percentage)
overall_na_percentage

# Missing data imputation
imputation_model <- mice(data = campaign_data, m=5, method = "pmm", maxit=10)
completed_data <- complete(imputation_model, 2)
summary(completed_data)
md.pattern(completed_data)
md.pattern(campaign_data, rotate.names = TRUE)

# Boxplots for numeric columns
numeric_only <- campaign_data %>% select_if(is.numeric)
numeric_long <- numeric_only %>% pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value")
ggplot(numeric_long, aes(x = Variable, y = Value, fill = Variable)) + geom_boxplot() + theme_minimal() +
  labs(title = "Boxplots for Numeric Variables", x = "Variable", y = "Value") + scale_fill_brewer(palette = "Set3")

# Combined categorical and numeric plot before outlier removal
ggplot() +
  geom_boxplot(data = campaign_data, aes(x = marital, y = balance, fill = marital), alpha = 0.5) +
  geom_bar(data = campaign_data, aes(x = job, fill = y), position = "dodge", alpha = 0.5) + theme_minimal() +
  labs(title = "Combined Variables Analysis", x = "Variable", y = "Frequency/Value", fill = "Subscription") + scale_fill_brewer(palette = "Set3")

# Outlier removal function
clean_outliers <- function(df){
  nums <- df[sapply(df, is.numeric)]
  Q1 <- apply(nums, 2, quantile, 0.25, na.rm=TRUE)
  Q3 <- apply(nums, 2, quantile, 0.75, na.rm=TRUE)
  IQR <- Q3 - Q1
  no_outliers <- !(sweep(nums, 2, Q1 - 1.5*IQR, "<") | sweep(nums, 2, Q3 + 1.5*IQR, ">"))
  df[rowSums(no_outliers)==ncol(nums),]
}

filtered_data <- clean_outliers(campaign_data)

# Post-outlier removal plot
ggplot() +
  geom_boxplot(data = filtered_data, aes(x = marital, y = balance, fill = marital), alpha = 0.5) +
  geom_bar(data = filtered_data, aes(x = job, fill = y), position = "dodge", alpha = 0.5) + theme_minimal() +
  labs(title = "Cleaned Data Variables", x = "Variable", y = "Frequency/Value", fill = "Subscription") + scale_fill_brewer(palette = "Set3")

# Correlation matrix for numeric columns
numeric_corr <- cor(numeric_only, use = "pairwise.complete.obs")
corrplot(numeric_corr, method = "color", tl.col = "red", tl.cex = 1, number.cex = 0.8)
categorical_columns <- campaign_data[sapply(campaign_data, function(x) is.factor(x) || is.character(x))]
categorical_columns <- data.frame(lapply(categorical_columns, as.factor))
# Chi-square test for categorical associations
chi_sq_results <- matrix(NA, ncol = ncol(categorical_columns), nrow = ncol(categorical_columns))
colnames(chi_sq_results) <- rownames(chi_sq_results) <- colnames(categorical_columns)

for (i in 1:ncol(categorical_columns)) {
  for (j in i:ncol(categorical_columns)) {
    test <- chisq.test(table(categorical_columns[, i], categorical_columns[, j]), simulate.p.value = TRUE)
    chi_sq_results[i, j] <- test$p.value
    chi_sq_results[j, i] <- test$p.value  # Symmetric matrix
  }
}

chi_sq_results  # Lower p-values indicate stronger associations

# Load corrplot libraries
library(corrplot)
# Visualize the correlation matrix
corrplot(numeric_corr, method = "color", tl.col = "red", tl.cex = 1, number.cex = 0.8)


# Convert p-values to -log10 scale (to highlight strong associations)
chi_sq_matrix <- -log10(chi_sq_results)

# Set diagonal to 0 (self-correlation isn't meaningful)
diag(chi_sq_matrix) <- 0  

# Plot chi-square association matrix
corrplot(chi_sq_matrix, method = "color", 
         tl.col = "blue", tl.cex = 1, number.cex = 0.8, 
         is.corr = FALSE)  # Set is.corr = FALSE since these aren't correlation values


#Scaling Data
# Scaling Data with Proper NA Handling

normalize <- function(x) {
  return((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))
}

# Select only numeric columns
numeric_columns <- campaign_data[sapply(campaign_data, is.numeric)]

# Replace NA values with the median for each column
for (col in colnames(numeric_columns)) {
  numeric_columns[[col]][is.na(numeric_columns[[col]])] <- median(numeric_columns[[col]], na.rm = TRUE)
}


# Normalize numeric columns
normalize <- function(x) (x - min(x, na.rm=TRUE)) / (max(x, na.rm=TRUE) - min(x, na.rm=TRUE))
numeric_scaled <- numeric_only %>% mutate_all(~ifelse(is.na(.), median(., na.rm=TRUE), .)) %>% mutate_all(normalize)
final_data <- cbind(numeric_scaled, categorical_only)
summary(final_data)


# Convert normalized numeric data into long format for easier plotting
normalized_long <- numeric_scaled %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "NormalizedValue")

# Boxplot visualization for normalized numeric variables
ggplot(normalized_long, aes(x = Variable, y = NormalizedValue, fill = Variable)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Boxplots of Normalized Numeric Variables",
       x = "Numeric Variables",
       y = "Normalized Value (0 to 1)") +
  scale_fill_brewer(palette = "Set2") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Random Forest Model

library(pROC)
library(randomForest)

# Confusion Matrix Plot

plot_confusion_matrix <- function(cm, title) {
  cm_table <- as.table(cm$table)
  cm_df <- as.data.frame(cm_table)
  colnames(cm_df) <- c("Prediction", "Reference", "Freq")
  ggplot(data = cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
    geom_tile() +
    geom_text(aes(label = Freq), color = "white", size = 5) +
    scale_fill_gradient(low = "skyblue", high = "maroon") +
    labs(title = title, x = "Actual", y = "Predicted") +
    theme_minimal()
}

# Prepare data
set.seed(123)
final_data$y <- as.factor(final_data$y)

# Train-test split
trainIndex <- createDataPartition(final_data$y, p = 0.8, list = FALSE)
train_data <- final_data[trainIndex, ]
test_data <- final_data[-trainIndex, ]

# Control setup
ctrl <- trainControl(method = "cv", number = 10, classProbs = TRUE, summaryFunction = twoClassSummary)


# Random Forest – BEFORE TUNING

model_rf_base <- train(
  y ~ ., data = train_data,
  method = "rf",
  trControl = ctrl,
  metric = "ROC",
  tuneGrid = data.frame(mtry = 2),  # default for before-tuning comparison
  ntree = 150
)

pred_probs_rf_base <- predict(model_rf_base, newdata = test_data, type = "prob")[, "yes"]
pred_classes_rf_base <- predict(model_rf_base, newdata = test_data)

conf_mat_rf_base <- confusionMatrix(pred_classes_rf_base, test_data$y, positive = "yes")
roc_rf_base <- roc(test_data$y, pred_probs_rf_base)
auc_rf_base <- auc(roc_rf_base)

print("----- BEFORE TUNING -----")
print(conf_mat_rf_base)

# Plot Confusion Matrix Before Tuning
plot_confusion_matrix(conf_mat_rf_base, "Confusion Matrix – Random Forest (Before Tuning)")

print(paste("AUC Before Tuning:", round(auc_rf_base, 4)))
plot(roc_rf_base, col = "red", main = "ROC – Random Forest (Before Tuning)", lwd = 2)

# Random Forest – AFTER TUNING

rfGrid <- expand.grid(mtry = c(2, 4, 6, 8))

model_rf <- train(
  y ~ ., data = train_data,
  method = "rf",
  trControl = ctrl,
  metric = "ROC",
  tuneGrid = rfGrid,
  ntree = 150
)

pred_probs_rf <- predict(model_rf, newdata = test_data, type = "prob")[, "yes"]
pred_classes_rf <- predict(model_rf, newdata = test_data)

conf_mat_rf <- confusionMatrix(pred_classes_rf, test_data$y, positive = "yes")
roc_rf <- roc(test_data$y, pred_probs_rf)
auc_rf <- auc(roc_rf)

print("----- AFTER TUNING -----")
print(conf_mat_rf)
print(paste("AUC After Tuning:", round(auc_rf, 4)))
plot(roc_rf, col = "orange", main = "ROC – Random Forest (After Tuning)", lwd = 2)

#Plot Confusion Matrix After Tuning
plot_confusion_matrix(conf_mat_rf, "Confusion Matrix – Random Forest (After Tuning)")


# Variable Importance Plot
varImpPlot(model_rf$finalModel, main = "Variable Importance – Random Forest")


# Extract and plot the first tree
getTree(model_rf$finalModel, k = 1, labelVar = TRUE)

