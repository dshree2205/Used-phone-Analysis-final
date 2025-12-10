library(tidyverse)
library(randomForest)
library(corrplot)
library(factoextra)
library(dplyr)
library(VIM)


df <- read.csv("used_device_data.csv")
names(df) <- tolower(names(df))
df <- df[!duplicated(df), ]
df <- df[!is.na(df$normalized_used_price), ]

str(df)
head(df)
summary(df)

set.seed(123)

num_cols <- names(df)[sapply(df, is.numeric)]
cat_cols <- setdiff(names(df), num_cols)

colSums(is.na(df))

# ===============================
# 2) MISSINGNESS PATTERN (VIM)
# ===============================
aggr(df, numbers = TRUE, sortVars = TRUE,
     col = c("lightblue", "red"),
     cex.axis = 0.7,
     labels = names(df),
     gap = 3,
     ylab = c("Missing Values", "Pattern of Missingness"))

# ===============================
# 2A) IMPUTE MISSING VALUES FIRST
# ===============================
for (col in num_cols) {
  df[[col]][is.na(df[[col]])] <- median(df[[col]], na.rm = TRUE)
}

# ===============================
# 2B) DISTRIBUTION PLOTS (NUMERIC)
# ===============================

ggplot(df, aes(screen_size)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Screen Size")

ggplot(df, aes(rear_camera_mp)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Rear Camera MP")

ggplot(df, aes(front_camera_mp)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Front Camera MP")

ggplot(df, aes(internal_memory)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Internal Memory")

ggplot(df, aes(ram)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: RAM")

ggplot(df, aes(battery)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Battery")

ggplot(df, aes(weight)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Weight")

ggplot(df, aes(days_used)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Days Used")

ggplot(df, aes(normalized_used_price)) +
  geom_histogram(bins=30, fill="skyblue", color="black") +
  labs(title="Distribution: Used Price")

# ===============================
# 2C) CATEGORICAL DISTRIBUTIONS
# ===============================

ggplot(df, aes(device_brand)) +
  geom_bar(fill="lightgreen", color="black") +
  theme(axis.text.x = element_text(angle=45)) +
  labs(title="Count: Device Brand")

ggplot(df, aes(os)) +
  geom_bar(fill="lightgreen", color="black") +
  labs(title="Count: Operating System")

ggplot(df, aes(factor(x4g))) +
  geom_bar(fill="lightgreen", color="black") +
  labs(title="Count: 4G Support", x="4G Support")

ggplot(df, aes(factor(x5g))) +
  geom_bar(fill="lightgreen", color="black") +
  labs(title="Count: 5G Support", x="5G Support")

# ===============================
# 2D) BOXPLOTS FOR OUTLIERS
# ===============================

ggplot(df, aes(y=screen_size)) +
  geom_boxplot(fill="orange") +
  labs(title="Boxplot: Screen Size")

ggplot(df, aes(y=battery)) +
  geom_boxplot(fill="orange") +
  labs(title="Boxplot: Battery")

ggplot(df, aes(y=ram)) +
  geom_boxplot(fill="orange") +
  labs(title="Boxplot: RAM")

# ===============================
# 2E) REMOVE OUTLIERS USING IQR
# ===============================

cap_outliers <- function(x){
  Q1 <- quantile(x, 0.25, na.rm=TRUE)
  Q3 <- quantile(x, 0.75, na.rm=TRUE)
  IQR <- Q3 - Q1
  lower <- Q1 - 1.5*IQR
  upper <- Q3 + 1.5*IQR
  x[x < lower] <- lower # Cap extreme low values
  x[x > upper] <- upper # Cap extreme high values
  return(x)
}

df_clean <- df # Use imputed data frame
# Apply capping to all numeric columns
df_clean[num_cols] <- lapply(df_clean[num_cols], cap_outliers)

# ===============================
# 2F) DISTRIBUTIONS AFTER OUTLIER REMOVAL
# ===============================

ggplot(df_clean, aes(screen_size)) +
  geom_histogram(bins=30, fill="lightgreen", color="black") +
  labs(title="After Outlier Removal: Screen Size")

ggplot(df_clean, aes(ram)) +
  geom_histogram(bins=30, fill="lightgreen", color="black") +
  labs(title="After Outlier Removal: RAM")

ggplot(df_clean, aes(battery)) +
  geom_histogram(bins=30, fill="lightgreen", color="black") +
  labs(title="After Outlier Removal: Battery")

# ============================================================
# 3) ADDITIONAL BUSINESS-GOAL EDA
# ============================================================

# ------------------------------
# A) Price vs RAM
# ------------------------------
ggplot(df_clean, aes(ram, normalized_used_price)) +
  geom_point(alpha=0.5, color="blue") +
  labs(title="RAM vs Used Price")

# ------------------------------
# B) Price vs Battery
# ------------------------------
ggplot(df_clean, aes(battery, normalized_used_price)) +
  geom_point(alpha=0.5, color="darkgreen") +
  labs(title="Battery vs Used Price")

# ------------------------------
# C) Brand vs Price
# ------------------------------
ggplot(df_clean, aes(device_brand, normalized_used_price)) +
  geom_boxplot(fill="pink") +
  theme(axis.text.x = element_text(angle=45)) +
  labs(title="Used Price by Brand")

# ------------------------------
# D) OS vs Price
# ------------------------------
ggplot(df_clean, aes(os, normalized_used_price)) +
  geom_boxplot(fill="purple") +
  labs(title="Used Price by Operating System")

# ------------------------------
# E) CORRELATION HEATMAP
# ------------------------------
corrplot(cor(df_clean[num_cols]), method="color", tl.cex=0.7)

# ------------------------------
# G) Price vs Age Group
# ------------------------------
df_clean$age_group <- cut(df_clean$days_used,
                          breaks=c(0,300,600,900,1500),
                          labels=c("0-300","300-600","600-900","900+"))
ggplot(df_clean, aes(age_group, normalized_used_price)) +
  geom_boxplot(fill="tomato") +
  labs(title="Used Price by Age Group")

# ------------------------------
# H) Price vs 5G Support
# ------------------------------
ggplot(df_clean, aes(factor(x5g), normalized_used_price)) +
  geom_boxplot(fill="cyan") +
  labs(title="Used Price by 5G Support", x="5G Support")

# ------------------------------
# I) Performance Score vs Price
# ------------------------------
df_clean$perf_score <- df_clean$ram + df_clean$internal_memory +
  df_clean$rear_camera_mp + df_clean$battery

ggplot(df_clean, aes(perf_score, normalized_used_price)) +
  geom_point(alpha=0.5, color="darkblue") +
  labs(title="Performance Score vs Used Price")


# ------------------------------
# F) RANDOM FOREST FEATURE IMPORTANCE
# ------------------------------
rf <- randomForest(normalized_used_price ~ ., data=df_clean, ntree=200)
varImpPlot(rf)



library(caret)
library(randomForest)
set.seed(123)

data <- df_clean
data$normalized_new_price <- NULL   

target <- "normalized_used_price"

# ============================================================
# 1. DATA SPLIT (70 / 15 / 15)
# ============================================================

idx <- createDataPartition(data[[target]], p=0.70, list=FALSE)
train <- data[idx, ]
temp  <- data[-idx, ]

idx2 <- createDataPartition(temp[[target]], p=0.50, list=FALSE)
valid <- temp[idx2, ]
test  <- temp[-idx2, ]

cat("Train:", nrow(train), " Valid:", nrow(valid), " Test:", nrow(test), "\n")



counts <- data.frame(
  Set = c("Train", "Validation", "Test"),
  Size = c(nrow(train), nrow(valid), nrow(test))
)

ggplot(counts, aes(Set, Size, fill = Set)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Size), vjust = -0.3) +
  theme_minimal()


# ============================================================
# 2. LINEAR REGRESSION 
# ============================================================

lm_model <- train(normalized_used_price ~ ., data=train, method="lm")

lm_pred <- predict(lm_model, valid)
lm_rmse <- sqrt(mean((lm_pred - valid[[target]])^2))
lm_mae  <- mean(abs(lm_pred - valid[[target]]))
lm_r2   <- cor(lm_pred, valid[[target]])^2

cat("\n--- LINEAR REGRESSION (BASELINE) ---\n")
cat("RMSE:", lm_rmse, "\nMAE:", lm_mae, "\nR2:", lm_r2, "\n")

lm_pred <- predict(lm_model, valid)

plot(lm_pred, valid$normalized_used_price,
     xlab="Predicted Price (LM Baseline)",
     ylab="Actual Price (LM Baseline)",
     main="Actual vs Predicted - LM Baseline",
     col="blue", pch=16)

abline(0, 1, col="red", lwd=2)

# ============================================================
# 3. RANDOM FOREST 
# ============================================================

rf_model <- train(
  normalized_used_price ~ ., data=train,
  method="rf",
  trControl=trainControl(method="none"),
  ntree=100,
  tuneGrid=data.frame(mtry=floor(sqrt(ncol(train))))
)

rf_pred <- predict(rf_model, valid)
rf_rmse <- sqrt(mean((rf_pred - valid[[target]])^2))
rf_mae  <- mean(abs(rf_pred - valid[[target]]))
rf_r2   <- cor(rf_pred, valid[[target]])^2

cat("\n--- RANDOM FOREST (BASELINE) ---\n")
cat("RMSE:", rf_rmse, "\nMAE:", rf_mae, "\nR2:", rf_r2, "\n")

rf_pred <- predict(rf_model, valid)

plot(rf_pred, valid$normalized_used_price,
     xlab="Predicted Price (RF Baseline)",
     ylab="Actual Price",
     main="Actual vs Predicted - RF Baseline",
     col="darkgreen", pch=16)

abline(0, 1, col="red", lwd=2)


# ============================================================
# 4. KNN 
# ============================================================

knn_model <- train(normalized_used_price ~ ., data=train, method="knn")

knn_pred <- predict(knn_model, valid)
knn_rmse <- sqrt(mean((knn_pred - valid[[target]])^2))
knn_mae  <- mean(abs(knn_pred - valid[[target]]))
knn_r2   <- cor(knn_pred, valid[[target]])^2

cat("\n--- KNN (BASELINE) ---\n")
cat("RMSE:", knn_rmse, "\nMAE:", knn_mae, "\nR2:", knn_r2, "\n")

knn_pred <- predict(knn_model, valid)

plot(knn_pred, valid$normalized_used_price,
     xlab="Predicted Price (KNN Baseline)",
     ylab="Actual Price",
     main="Actual vs Predicted - KNN Baseline",
     col="purple", pch=16)

abline(0, 1, col="red", lwd=2)

# ============================================================
# 5. RANDOM FOREST (TUNED WITH CV)
# ============================================================

rf_tuned <- train(
  normalized_used_price ~ ., data=train,
  method="rf",
  trControl=trainControl(method="cv", number=3),
  ntree=100,
  tuneGrid=data.frame(mtry=c(3,5,7))
)


rf_tuned_pred <- predict(rf_tuned, valid)
rf_tuned_rmse <- sqrt(mean((rf_tuned_pred - valid[[target]])^2))
rf_tuned_mae  <- mean(abs(rf_tuned_pred - valid[[target]]))
rf_tuned_r2   <- cor(rf_tuned_pred, valid[[target]])^2

cat("\n--- RANDOM FOREST (TUNED) ---\n")
cat("RMSE:", rf_tuned_rmse, "\nMAE:", rf_tuned_mae, "\nR2:", rf_tuned_r2, "\n")

rf_tuned_pred <- predict(rf_tuned, valid)

plot(rf_tuned_pred, valid$normalized_used_price,
     xlab="Predicted Price (RF Tuned)",
     ylab="Actual Price",
     main="Actual vs Predicted - RF Tuned",
     col="brown", pch=16)

abline(0, 1, col="red", lwd=2)


# ============================================================
# 6. KNN (TUNED WITH CV)
# ============================================================

knn_tuned <- train(
  normalized_used_price ~ ., data=train,
  method="knn",
  trControl=trainControl(method="cv", number=5),
  tuneLength=5
)

knn_tuned_pred <- predict(knn_tuned, valid)
knn_tuned_rmse <- sqrt(mean((knn_tuned_pred - valid[[target]])^2))
knn_tuned_mae  <- mean(abs(knn_tuned_pred - valid[[target]]))
knn_tuned_r2   <- cor(knn_tuned_pred, valid[[target]])^2

cat("\n--- KNN (TUNED) ---\n")
cat("RMSE:", knn_tuned_rmse, "\nMAE:", knn_tuned_mae, "\nR2:", knn_tuned_r2, "\n")


knn_tuned_pred <- predict(knn_tuned, valid)

plot(knn_tuned_pred, valid$normalized_used_price,
     xlab="Predicted Price (KNN Tuned)",
     ylab="Actual Price",
     main="Actual vs Predicted - KNN Tuned",
     col="darkred", pch=16)

abline(0, 1, col="red", lwd=2)

# ============================================================
# 7. COMPARE MODELS VISUALLY (RMSE BAR PLOT)
# ============================================================

Model <- c("LM_Base","RF_Base","KNN_Base","RF_Tuned","KNN_Tuned")
RMSE  <- c(lm_rmse, rf_rmse, knn_rmse, rf_tuned_rmse, knn_tuned_rmse)

df_plot <- data.frame(Model, RMSE)

ggplot(df_plot, aes(x=Model, y=RMSE, fill=Model)) +
  geom_col() +
  theme(axis.text.x=element_text(angle=45, hjust=1)) +
  labs(title="Model Comparison (RMSE)", y="RMSE")

# ============================================================
# 8. SCATTER PLOT FOR BEST MODEL
# ============================================================

best_index <- which.min(RMSE)
best_model_name <- Model[best_index]

if(best_model_name == "LM_Base") best_model <- lm_model
if(best_model_name == "RF_Base") best_model <- rf_model
if(best_model_name == "KNN_Base") best_model <- knn_model
if(best_model_name == "RF_Tuned") best_model <- rf_tuned
if(best_model_name == "KNN_Tuned") best_model <- knn_tuned

valid$Pred <- predict(best_model, valid)

ggplot(valid, aes(x=normalized_used_price, y=Pred)) +
  geom_point(alpha=.5, color="blue") +
  geom_abline(intercept=0, slope=1, color="red") +
  labs(title=paste("Actual vs Predicted -", best_model_name),
       x="Actual", y="Predicted")



# Create comparison dataframe
Model <- c(
  "LM Baseline",
  "RF Baseline",
  "KNN Baseline",
  "RF Tuned",
  "KNN Tuned"
)

RMSE <- c(
  lm_rmse,
  rf_rmse,
  knn_rmse,
  rf_tuned_rmse,
  knn_tuned_rmse
)

df_bar <- data.frame(Model, RMSE)

# BAR PLOT
library(ggplot2)

ggplot(df_bar, aes(x = Model, y = RMSE, fill = Model)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(RMSE, 3)), vjust = -0.5, size = 4) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "RMSE Comparison of All 6 Models",
    x = "Model",
    y = "RMSE"
  )


# ============================================================
# 9. CLASSIFICATION MODELS (USING EXISTING TRAIN/VALID/TEST)
# ============================================================

library(caret)

# ------------------------------------------------------------
# Create binary classification target (High vs Low)
# ------------------------------------------------------------
median_price <- median(data$normalized_used_price)

data$price_class <- ifelse(data$normalized_used_price >= median_price, "High", "Low")

# Correct factor ordering: Low first, High second (positive class)
data$price_class <- factor(data$price_class, levels = c("Low", "High"))

# Remove regression target
class_data <- data
class_data$normalized_used_price <- NULL

# ------------------------------------------------------------
# Use SAME ROWS as regression splits — keeps everything aligned
# ------------------------------------------------------------
train_c <- class_data[rownames(train), ]
valid_c <- class_data[rownames(valid), ]
test_c  <- class_data[rownames(test), ]


# ============================================================
# 9A. LOGISTIC REGRESSION (BASELINE)
# ============================================================

log_model <- train(
  price_class ~ ., data=train_c,
  method="glm", family="binomial"
)

log_pred <- predict(log_model, valid_c)
log_acc <- mean(log_pred == valid_c$price_class)

cat("\n--- LOGISTIC REGRESSION (BASELINE) ---\n")
cat("Accuracy:", log_acc, "\n")

cat("\nConfusion Matrix - Logistic Regression (Baseline):\n")
print(confusionMatrix(log_pred, valid_c$price_class, positive = "High"))


# ============================================================
# 9B. LOGISTIC REGRESSION (TUNED WITH CV)
# ============================================================

log_tuned <- train(
  price_class ~ ., data=train_c,
  method="glm",
  trControl=trainControl(method="cv", number=5)
)

log_tuned_pred <- predict(log_tuned, valid_c)
log_tuned_acc <- mean(log_tuned_pred == valid_c$price_class)

cat("\n--- LOGISTIC REGRESSION (TUNED) ---\n")
cat("Accuracy:", log_tuned_acc, "\n")

cat("\nConfusion Matrix - Logistic Regression (Tuned):\n")
print(confusionMatrix(log_tuned_pred, valid_c$price_class, positive = "High"))


# ============================================================
# 10A. RANDOM FOREST CLASSIFIER (BASELINE)
# ============================================================

rf_class <- train(
  price_class ~ ., data=train_c,
  method="rf",
  trControl=trainControl(method="none"),
  ntree=150,
  tuneGrid=data.frame(mtry=floor(sqrt(ncol(train_c))))
)

rf_class_pred <- predict(rf_class, valid_c)
rf_class_acc <- mean(rf_class_pred == valid_c$price_class)

cat("\n--- RANDOM FOREST CLASSIFIER (BASELINE) ---\n")
cat("Accuracy:", rf_class_acc, "\n")

cat("\nConfusion Matrix - Random Forest (Baseline):\n")
print(confusionMatrix(rf_class_pred, valid_c$price_class, positive = "High"))


# ============================================================
# 10B. RANDOM FOREST CLASSIFIER (TUNED WITH CV)
# ============================================================

rf_class_tuned <- train(
  price_class ~ ., data=train_c,
  method="rf",
  trControl=trainControl(method="cv", number=5),
  ntree=150,
  tuneGrid=data.frame(mtry=c(3,5,7))
)

rf_class_tuned_pred <- predict(rf_class_tuned, valid_c)
rf_class_tuned_acc <- mean(rf_class_tuned_pred == valid_c$price_class)

cat("\n--- RANDOM FOREST CLASSIFIER (TUNED) ---\n")
cat("Accuracy:", rf_class_tuned_acc, "\n")

cat("\nConfusion Matrix - Random Forest (Tuned):\n")
print(confusionMatrix(rf_class_tuned_pred, valid_c$price_class, positive = "High"))


# ============================================================
# 11A. KNN CLASSIFIER (BASELINE)
# ============================================================

knn_class <- train(
  price_class ~ ., data=train_c,
  method="knn"
)

knn_class_pred <- predict(knn_class, valid_c)
knn_class_acc <- mean(knn_class_pred == valid_c$price_class)

cat("\n--- KNN CLASSIFIER (BASELINE) ---\n")
cat("Accuracy:", knn_class_acc, "\n")

cat("\nConfusion Matrix - KNN (Baseline):\n")
print(confusionMatrix(knn_class_pred, valid_c$price_class, positive = "High"))


# ============================================================
# 11B. KNN CLASSIFIER (TUNED WITH CV)
# ============================================================

knn_class_tuned <- train(
  price_class ~ ., data=train_c,
  method="knn",
  trControl=trainControl(method="cv", number=5),
  tuneLength=10
)

knn_class_tuned_pred <- predict(knn_class_tuned, valid_c)
knn_class_tuned_acc <- mean(knn_class_tuned_pred == valid_c$price_class)

cat("\n--- KNN CLASSIFIER (TUNED) ---\n")
cat("Accuracy:", knn_class_tuned_acc, "\n")

cat("\nConfusion Matrix - KNN (Tuned):\n")
print(confusionMatrix(knn_class_tuned_pred, valid_c$price_class, positive = "High"))


# ============================================================
# 12. CLASSIFICATION MODEL COMPARISON BAR CHART (ACCURACY)
# ============================================================

# Create vectors of model names and accuracies
Class_Model <- c(
  "Logistic Baseline",
  "Logistic Tuned",
  "RF Baseline",
  "RF Tuned",
  "KNN Baseline",
  "KNN Tuned"
)

Class_Accuracy <- c(
  log_acc,
  log_tuned_acc,
  rf_class_acc,
  rf_class_tuned_acc,
  knn_class_acc,
  knn_class_tuned_acc
)

df_class_plot <- data.frame(Class_Model, Class_Accuracy)

# Plot accuracy comparison
library(ggplot2)

ggplot(df_class_plot, aes(x = Class_Model, y = Class_Accuracy, fill = Class_Model)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(Class_Accuracy, 3)), 
            vjust = -0.5, size = 4) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  ) +
  labs(
    title = "Classification Model Comparison (Accuracy)",
    x = "Model",
    y = "Accuracy"
  )
