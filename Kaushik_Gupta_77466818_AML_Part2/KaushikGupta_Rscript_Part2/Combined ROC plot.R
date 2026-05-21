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


# Required libraries
library(glmnet)
library(naivebayes)
library(rpart)
library(rpart.plot)
library(pROC)
library(class)
library(randomForest)


set.seed(123)

final_data$y <- as.factor(final_data$y)
trainIndex <- createDataPartition(final_data$y, p = 0.8, list = FALSE)
train_data <- final_data[trainIndex, ]
test_data <- final_data[-trainIndex, ]

# Control settings
ctrl <- trainControl(method = "cv", number = 10, classProbs = TRUE, summaryFunction = twoClassSummary)

# LOGISTIC REGRESSION 
x_train <- model.matrix(y ~ ., data = train_data)[, -1]
x_test <- model.matrix(y ~ ., data = test_data)[, -1]
y_train <- train_data$y
y_test <- test_data$y

# Before Tuning
model_lr_base <- train(x = x_train, y = y_train, method = "glm", trControl = ctrl, metric = "ROC")
pred_probs_lr_base <- predict(model_lr_base, newdata = x_test, type = "prob")[, "yes"]
roc_lr_base <- roc(y_test, pred_probs_lr_base)
conf_mat_lr_base <- confusionMatrix(predict(model_lr_base, x_test), y_test, positive = "yes")

# After Tuning
tune_grid <- expand.grid(alpha = c(0, 0.5, 1), lambda = 10^seq(-4, 1, length = 10))
model_lr <- train(x = x_train, y = y_train, method = "glmnet", trControl = ctrl, tuneGrid = tune_grid, metric = "ROC")
pred_probs_lr <- predict(model_lr, newdata = x_test, type = "prob")[, "yes"]
roc_lr <- roc(y_test, pred_probs_lr)
conf_mat_lr <- confusionMatrix(predict(model_lr, x_test), y_test, positive = "yes")

# KNN
train_X <- scale(train_data[, sapply(train_data, is.numeric)])
test_X <- scale(test_data[, sapply(test_data, is.numeric)],
                center = attr(train_X, "scaled:center"),
                scale = attr(train_X, "scaled:scale"))
train_Y <- train_data$y
test_Y <- test_data$y

# Before Tuning
model_knn_base <- train(x = train_X, y = train_Y, method = "knn", trControl = ctrl,
                        metric = "ROC", tuneGrid = data.frame(k = 5))
pred_probs_knn_base <- predict(model_knn_base, newdata = test_X, type = "prob")[, "yes"]
roc_knn_base <- roc(test_Y, pred_probs_knn_base)
conf_mat_knn_base <- confusionMatrix(predict(model_knn_base, test_X), test_Y, positive = "yes")

# After Tuning
model_knn <- train(x = train_X, y = train_Y, method = "knn", trControl = ctrl, metric = "ROC", tuneLength = 10)
pred_probs_knn <- predict(model_knn, newdata = test_X, type = "prob")[, "yes"]
roc_knn <- roc(test_Y, pred_probs_knn)
conf_mat_knn <- confusionMatrix(predict(model_knn, test_X), test_Y, positive = "yes")

# NAIVE BAYES
# Before Tuning
model_nb_base <- train(y ~ ., data = train_data, method = "naive_bayes", trControl = ctrl, metric = "ROC")
pred_probs_nb_base <- predict(model_nb_base, newdata = test_data, type = "prob")[, "yes"]
roc_nb_base <- roc(test_data$y, pred_probs_nb_base)
conf_mat_nb_base <- confusionMatrix(predict(model_nb_base, test_data), test_data$y, positive = "yes")

# After Tuning
tune_grid_nb <- expand.grid(laplace = c(0, 0.5, 1), usekernel = c(TRUE, FALSE), adjust = 1)
model_nb <- train(y ~ ., data = train_data, method = "naive_bayes", trControl = ctrl,
                  tuneGrid = tune_grid_nb, metric = "ROC")
pred_probs_nb <- predict(model_nb, newdata = test_data, type = "prob")[, "yes"]
roc_nb <- roc(test_data$y, pred_probs_nb)
conf_mat_nb <- confusionMatrix(predict(model_nb, test_data), test_data$y, positive = "yes")

# DECISION TREE
# Before Tuning
model_dt_base <- train(y ~ ., data = train_data, method = "rpart",
                       trControl = ctrl, tuneGrid = data.frame(cp = 0.01), metric = "ROC")
pred_probs_dt_base <- predict(model_dt_base, newdata = test_data, type = "prob")[, "yes"]
roc_dt_base <- roc(test_data$y, pred_probs_dt_base)
conf_mat_dt_base <- confusionMatrix(predict(model_dt_base, test_data), test_data$y, positive = "yes")

# After Tuning
model_dt <- train(y ~ ., data = train_data, method = "rpart", trControl = ctrl,
                  tuneLength = 10, metric = "ROC")
pred_probs_dt <- predict(model_dt, newdata = test_data, type = "prob")[, "yes"]
roc_dt <- roc(test_data$y, pred_probs_dt)
conf_mat_dt <- confusionMatrix(predict(model_dt, test_data), test_data$y, positive = "yes")

# RANDOM FOREST
# Before Tuning
model_rf_base <- train(y ~ ., data = train_data, method = "rf",
                       trControl = ctrl, metric = "ROC",
                       tuneGrid = data.frame(mtry = 2), ntree = 150)
pred_probs_rf_base <- predict(model_rf_base, newdata = test_data, type = "prob")[, "yes"]
roc_rf_base <- roc(test_data$y, pred_probs_rf_base)
conf_mat_rf_base <- confusionMatrix(predict(model_rf_base, test_data), test_data$y, positive = "yes")

# After Tuning
rfGrid <- expand.grid(mtry = c(2, 4, 6, 8))
model_rf <- train(y ~ ., data = train_data, method = "rf",
                  trControl = ctrl, metric = "ROC", tuneGrid = rfGrid, ntree = 150)
pred_probs_rf <- predict(model_rf, newdata = test_data, type = "prob")[, "yes"]
roc_rf <- roc(test_data$y, pred_probs_rf)
conf_mat_rf <- confusionMatrix(predict(model_rf, test_data), test_data$y, positive = "yes")

# COMBINED ROC & ACCURACY PLOTS

# ROC Plot: Before Tuning
plot(roc_lr_base, col = "red", lwd = 2, main = "Combined ROC – Before Tuning")
plot(roc_knn_base, col = "blue", lwd = 2, add = TRUE)
plot(roc_nb_base, col = "green", lwd = 2, add = TRUE)
plot(roc_dt_base, col = "orange", lwd = 2, add = TRUE)
plot(roc_rf_base, col = "purple", lwd = 2, add = TRUE)
legend("bottomright", legend = c("LR", "KNN", "NB", "DT", "RF"), col = c("red", "blue", "green", "orange", "purple"), lwd = 2)

# ROC Plot: After Tuning
plot(roc_lr, col = "red", lwd = 2, main = "Combined ROC – After Tuning")
plot(roc_knn, col = "blue", lwd = 2, add = TRUE)
plot(roc_nb, col = "green", lwd = 2, add = TRUE)
plot(roc_dt, col = "orange", lwd = 2, add = TRUE)
plot(roc_rf, col = "purple", lwd = 2, add = TRUE)
legend("bottomright", legend = c("LR", "KNN", "NB", "DT", "RF"), col = c("red", "blue", "green", "orange", "purple"), lwd = 2)

# Accuracy Barplot
accuracy_before <- c(conf_mat_lr_base$overall['Accuracy'],
                     conf_mat_knn_base$overall['Accuracy'],
                     conf_mat_nb_base$overall['Accuracy'],
                     conf_mat_dt_base$overall['Accuracy'],
                     conf_mat_rf_base$overall['Accuracy'])

accuracy_after <- c(conf_mat_lr$overall['Accuracy'],
                    conf_mat_knn$overall['Accuracy'],
                    conf_mat_nb$overall['Accuracy'],
                    conf_mat_dt$overall['Accuracy'],
                    conf_mat_rf$overall['Accuracy'])

barplot(rbind(accuracy_before, accuracy_after),
        beside = TRUE,
        col = c("skyblue", "orange"),
        names.arg = c("LR", "KNN", "NB", "DT", "RF"),
        legend.text = c("Before Tuning", "After Tuning"),
        args.legend = list(x = "bottomright"),
        main = "Model Accuracy Comparison",
        ylab = "Accuracy")
