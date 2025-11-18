.libPaths('C:/Users/91775/Documents/R/win-library/4.5')
# install.packages("reshape2")
library(readxl)
library(dplyr)
library(ggplot2)
library(reshape2)

df <- read_excel("Real estate valuation data set.xlsx")
colnames(df) <- make.names(colnames(df))

print(head(df))
print(summary(df))

print(colSums(is.na(df)))

# Visualise distribution
df_as_dataframe <- as.data.frame(df)
num_cols <- sapply(df_as_dataframe, is.numeric)
df_num <- df_as_dataframe[, num_cols]
par(mfrow = c(ceiling(ncol(df_num)/3), 3))
for(i in seq_along(df_num)) {
  hist(df_num[[i]], main = names(df_num)[i], xlab = '')
}
par(mfrow = c(1,1))


# Corelation Heatmap
corr <- cor(df[, sapply(df, is.numeric)], use = 'complete.obs')
melted_corr <- melt(corr)
ggplot(data = melted_corr, aes(Var1, Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = 'blue', mid = 'white', high = 'red', midpoint = 0) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#  House Age vs Price 
ggplot(df, aes(x = X2.house.age, y = Y.house.price.of.unit.area)) +
  geom_point() +
  ggtitle('House Age vs Price')


#   Convenience Stores vs Price
ggplot(df, aes(x = X4.number.of.convenience.stores, y = Y.house.price.of.unit.area)) +
  geom_point() +
  ggtitle('Convenience Stores vs Price')


#   Test Data
# install.packages("caTools")
library(caTools)
set.seed(42)
split <- sample.split(df$Y.house.price.of.unit.area, SplitRatio = 0.8)
train <- subset(df, split == TRUE)
test <- subset(df, split == FALSE)


# Model 1: Multiple Linear Regression bold text
predictors <- c('X1.transaction.date', 'X2.house.age', 'X3.distance.to.the.nearest.MRT.station', 'X4.number.of.convenience.stores', 'X5.latitude', 'X6.longitude')
formula <- as.formula(paste('Y.house.price.of.unit.area ~', paste(predictors, collapse = ' + ')))
lr <- lm(formula, data = train)
y_pred_lr <- predict(lr, newdata = test)
y_test <- test$Y.house.price.of.unit.area
rmse_lr <- sqrt(mean((y_test - y_pred_lr)^2))
r2_lr <- 1 - sum((y_test - y_pred_lr)^2) / sum((y_test - mean(y_test))^2)
print(paste('Linear Regression RMSE:', round(rmse_lr, 4)))
print(paste('Linear Regression R2:', round(r2_lr, 4)))


# Model 2: Decision Tree Regression
library(rpart)
dt <- rpart(formula, data = train, method = 'anova')
y_pred_dt <- predict(dt, newdata = test)
rmse_dt <- sqrt(mean((y_test - y_pred_dt)^2))
r2_dt <- 1 - sum((y_test - y_pred_dt)^2) / sum((y_test - mean(y_test))^2)
print(paste('Decision Tree RMSE:', round(rmse_dt, 4)))
print(paste('Decision Tree R2:', round(r2_dt, 4)))


# Model 3: Random Forest Regression
# install.packages("randomForest")
library(randomForest)
rf <- randomForest(formula, data = train, ntree = 200, importance = TRUE)
y_pred_rf <- predict(rf, newdata = test)
rmse_rf <- sqrt(mean((y_test - y_pred_rf)^2))
r2_rf <- 1 - sum((y_test - y_pred_rf)^2) / sum((y_test - mean(y_test))^2)
print(paste('Random Forest RMSE:', round(rmse_rf, 4)))
print(paste('Random Forest R2:', round(r2_rf, 4)))


# Compare All Models
results <- data.frame(
  Model = c('Linear Regression', 'Decision Tree', 'Random Forest'),
  RMSE = c(rmse_lr, rmse_dt, rmse_rf),
  R2 = c(r2_lr, r2_dt, r2_rf)
)
print(results)