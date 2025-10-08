###CSDA 6010 CASE 1 PROJECT SATHWIKA RUPIREDDY

#installing and loading required packages
install.packages(c("ggplot2", "dplyr", "corrplot", "reshape2", 
                   "lattice", "gridExtra", "randomForest", "gbm"))
library(ggplot2)
library(dplyr)
library(corrplot)
library(reshape2)
library(lattice)
library(gridExtra)
library(randomForest)
library(gbm)

##loading the dataset 
data <- read.csv("C:/Users/sathw/Downloads/used_device_data.csv") 

##summary and structure of the data 
summary(data)
str(data)

# Summary of numeric features
num_cols <- sapply(data, is.numeric)
summary(data[num_cols])

# Summary of categorical features
cat_cols <- sapply(data, is.character)
summary(data[cat_cols])

##checking total no. of missing values in dataset
sum(is.na(data))

##checking no. of missing values in each column.
colSums(is.na(data))

###Identify numeric and categorical columns by name
num_cols <- names(data)[sapply(data, is.numeric)]
cat_cols <- names(data)[sapply(data, is.character)]

## handling missing values 

# Function to get mode
get_mode <- function(x) {
  uniq_vals <- unique(x[!is.na(x)])
  uniq_vals[which.max(tabulate(match(x, uniq_vals)))]
}

# Mode imputation for categorical columns
for(col in cat_cols) {
  data[[col]][is.na(data[[col]])] <- get_mode(data[[col]])
}

# Median imputation for numeric columns
for(col in num_cols) {
  data[[col]][is.na(data[[col]])] <- median(data[[col]], na.rm = TRUE)
}

# Verify missing values are handled
colSums(is.na(data))

##########checking for outliers########
z_score_outliers <- sapply(num_cols, function(col) {
  z <- scale(data[[col]])
  sum(abs(z) > 3, na.rm = TRUE)
})

z_score_outliers

#removing outliers 
# Function to cap outliers using IQR method
cap_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  x[x < lower] <- lower
  x[x > upper] <- upper
  return(x)}

# Apply capping to all numeric columns
data[num_cols] <- lapply(data[num_cols], cap_outliers)

###Convert categorical columns to factor
data[cat_cols] <- lapply(data[cat_cols], as.factor)

numeric_cols <- c("screen_size", "rear_camera_mp", "front_camera_mp", 
                  "internal_memory", "ram", "battery", "weight", 
                  "release_year", "days_used", "normalized_used_price", 
                  "normalized_new_price")

##scatter plot for Screen Size vs Used Price
ggplot(data, aes(x = screen_size, y = normalized_used_price)) +
  geom_point(color="blue", alpha=0.5) +
  geom_smooth(method="lm", color="red") +
  theme_minimal() +
  ggtitle("Screen Size vs Used Price")

# Remove NA values in relevant columns
plot_data <- data %>%
  filter(!is.na(internal_memory) & !is.na(normalized_used_price))%>%
  filter( internal_memory >= 4)

#Internal Memory vs Normalized Used Price
ggplot(plot_data, aes(x = factor(internal_memory), y = normalized_used_price)) +
  stat_summary(fun = mean, geom = "bar", fill = "steelblue", color = "black") +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  theme_minimal() +
  labs(
    x = "Internal Memory (GB)",
    y = "Average Normalized Used Price",
    title = "Average Used Price by Internal Memory"
  )


## Histogram of Device Brand vs used price 
## Shows average normalized price per brand
ggplot(data, aes(x = device_brand, y = normalized_used_price)) +
  stat_summary(fun = mean, geom = "col", fill="lightblue", color="black") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle=45, hjust=1)) +
  xlab("Device Brand") + ylab("Normalized Used Price") +
  ggtitle("Used Price by Device Brand")

## Battery vs Price
## Shows how battery capacity affects price
ggplot(data, aes(x = battery, y = normalized_used_price)) +
  geom_point(color="lightpink", alpha=0.5, na.rm = TRUE) +
  geom_smooth(method="lm", color="red", na.rm = TRUE) +
  theme_minimal() +
  ggtitle("Battery Capacity vs Normalized Used Price")

##scatterplot for Rear Camera MP vs Used Price
ggplot(data, aes(x = rear_camera_mp, y = normalized_used_price)) +
  geom_point(color="green", alpha=0.5, na.rm = TRUE) +
  geom_smooth(method="lm", color="red", na.rm = TRUE) +
  theme_minimal() +
  ggtitle("Rear Camera MP vs Used Price")

####################################################################
# Predictor Analysis and Relevancy

# Compute correlation matrix for numeric features
cor_matrix <- cor(data[num_cols], use = "complete.obs")

# Melt the correlation matrix into long format
cor_data <- melt(cor_matrix)

# Plot heatmap
ggplot(cor_data, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") + 
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", 
                       midpoint = 0, limit = c(-1,1), space = "Lab", 
                       name="Correlation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust=1)) +
  labs(title = "Heatmap of Numeric Feature Correlations",
       x = "Features",
       y = "Features")

###scatterplot of normalized_used_price vs days_used
ggplot(data, aes(x = days_used, y = normalized_used_price)) +
  geom_point(alpha = 0.4, color = "lightgreen") +   
  geom_smooth(method = "lm", color = "blue", se = FALSE) +  
  theme_minimal() +
  labs(title = "Used Price vs days_used",x = "Days Used",
    y = "Normalized Used Price")

# --- Scatter plot: Used Price vs New Price ---
ggplot(data, aes(x = normalized_new_price, y = normalized_used_price)) +
  geom_point(alpha = 0.6, color = "blue") +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Used Price vs New Price", x = "Normalized New Price", y = "Normalized Used Price")

######################################################################
#step 5 Dimension Reduction
#not needed 

######################################################################
# STEP 6: Data Engineering and Transformation

# Create new column for device age
data$device_age <- 2022 - data$release_year

#Histogram of Distribution of Device Age 
ggplot(data, aes(x = device_age)) +
  geom_histogram(binwidth = 1, fill = "lightblue", color = "black") +
  theme_minimal() +
  labs( x = "Device Age (Years)",y = "Count of Devices",
    title = "Distribution of Device Age")

########################################################################
# STEP 7: Data Partitioning

library(caret)

set.seed(123) 

# Keep only complete cases for regression
data_clean <- data[complete.cases(data[, c("normalized_used_price",
                                           "screen_size", "rear_camera_mp", 
                                           "front_camera_mp", "internal_memory",
                                           "ram", "battery", "weight", 
                                           "device_age", "normalized_new_price")]), ]

train_index <- createDataPartition(data_clean$normalized_used_price, p = 0.7, list = FALSE)
train_data <- data_clean[train_index, ]
test_data <- data_clean[-train_index, ]


########################################################################
#step 8 and 9: Model selection and model fitting 

# 1. Linear Regression
lm_model <- lm(normalized_used_price ~ screen_size + rear_camera_mp + front_camera_mp + 
                 internal_memory  + battery + weight + device_age + normalized_new_price, 
               data = train_data)
summary(lm_model)

# 2. Random Forest Regression
rf_model <- randomForest(normalized_used_price ~ screen_size + rear_camera_mp + front_camera_mp + 
                           internal_memory + ram + battery + weight + device_age + normalized_new_price, 
                         data = train_data, ntree = 500, mtry = 3, importance = TRUE)
summary(rf_model)

# 3. Gradient Boosting Regression
set.seed(123)
gbm_model <- gbm(normalized_used_price ~ screen_size + rear_camera_mp + front_camera_mp + 
                   internal_memory + battery + weight + device_age + 
                   normalized_new_price, 
                 data = train_data, distribution = "gaussian",
                 n.trees = 500, interaction.depth = 3, 
                 shrinkage = 0.01, cv.folds = 5, n.minobsinnode = 10)
summary(gbm_model)
# Find the best iteration (number of trees) using cross-validation
best_iter <- gbm.perf(gbm_model, method = "cv")
###################################################################################
####Validation and test metrics(accuracy)
library(Metrics)  

evaluate_model <- function(true, pred) {
  r2 <- cor(true, pred)^2
  rmse_val <- rmse(true, pred)
  mae_val <- mae(true, pred)
  return(c(R2 = r2, RMSE = rmse_val, MAE = mae_val))
}

# --- Linear Regression ---
lm_pred_train <- predict(lm_model, newdata = train_data)
lm_pred_test  <- predict(lm_model, newdata = test_data)

# --- Random Forest ---
rf_pred_train <- predict(rf_model, newdata = train_data)
rf_pred_test  <- predict(rf_model, newdata = test_data)

# --- Gradient Boosting ---
gbm_pred_train <- predict(gbm_model, newdata = train_data, n.trees = best_iter)
gbm_pred_test  <- predict(gbm_model, newdata = test_data,  n.trees = best_iter)

# Linear Regression metrics
lm_metrics_train <- evaluate_model(train_data$normalized_used_price, lm_pred_train)
lm_metrics_test  <- evaluate_model(test_data$normalized_used_price, lm_pred_test)

# Random Forest metrics
rf_metrics_train <- evaluate_model(train_data$normalized_used_price, rf_pred_train)
rf_metrics_test  <- evaluate_model(test_data$normalized_used_price, rf_pred_test)

# Gradient Boosting metrics
gbm_metrics_train <- evaluate_model(train_data$normalized_used_price, gbm_pred_train)
gbm_metrics_test  <- evaluate_model(test_data$normalized_used_price, gbm_pred_test)

#Combine metrics into a table
metrics_df <- data.frame(
  Model = rep(c("Linear Regression", "Random Forest", "Gradient Boosting"), each = 2),
  Dataset = rep(c("Train", "Test"), 3),
  R2 = c(lm_metrics_train["R2"], lm_metrics_test["R2"],
         rf_metrics_train["R2"], rf_metrics_test["R2"],
         gbm_metrics_train["R2"], gbm_metrics_test["R2"]),
  RMSE = c(lm_metrics_train["RMSE"], lm_metrics_test["RMSE"],
           rf_metrics_train["RMSE"], rf_metrics_test["RMSE"],
           gbm_metrics_train["RMSE"], gbm_metrics_test["RMSE"]),
  MAE = c(lm_metrics_train["MAE"], lm_metrics_test["MAE"],
          rf_metrics_train["MAE"], rf_metrics_test["MAE"],
          gbm_metrics_train["MAE"], gbm_metrics_test["MAE"])
)

metrics_df
