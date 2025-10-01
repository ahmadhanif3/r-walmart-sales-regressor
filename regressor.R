library(caret)
set.seed(123)

sales <- read.csv('simpleRegressor/Walmart_Sales.csv')

sales <- subset(sales, select = -c(Date))
print(head(sales))
print(summary(sales))


# --- REMOVING OUTLIERS ---
boxplot(sales$Weekly_Sales)

print('Number of rows before outlier removal:')
print(nrow(sales))

q1 <- quantile(sales$Weekly_Sales, .25)
q3 <- quantile(sales$Weekly_Sales, .75)
iqr <- IQR(sales$Weekly_Sales)
upper <- q3 + iqr * 1.5
lower <- q1 - iqr * 1.5
sales <- subset(sales, Weekly_Sales < upper & Weekly_Sales > lower)

print('Number of rows after outlier removal:')
print(nrow(sales))

# --- SPLIT TRAIN & TEST ---
train.index <- createDataPartition(sales$Weekly_Sales, p = 0.8, list = FALSE)

df.train <- sales[train.index,]
df.test <- sales[-train.index,]

# --- TRAIN RANDOM FOREST ---
tunegrid.rf <- expand.grid(mtry = c(2, 3))

model.rf <- train(
  Weekly_Sales ~ .,
  data = df.train,
  method = 'rf',
  trControl = trainControl(method = "cv", number = 3),
  tuneGrid = tunegrid.rf,
  ntree = 25,
)

print(model.rf)

# --- TRAIN XGBOOST ---
tunegrid.xg <- expand.grid(
  nrounds = 50,
  max_depth = 3,
  eta = 0.3,
  gamma = 0,
  colsample_bytree = 1,
  min_child_weight = 1,
  subsample = 1
)

model.xg <- train(
  Weekly_Sales ~ .,
  data = df.train,
  method = 'xgbTree',
  tuneGrid = tunegrid.xg
)

print(model.xg)

# --- EVALUATION ---
pred.rf <- predict(model.rf, df.test)
metrics.rf <- postResample(pred = pred.rf, obs = df.test$Weekly_Sales)
print("Random Forest Evaluation Metrics:")
print(metrics.rf)

pred.xg <- predict(model.xg, df.test)
metrics.xg <- postResample(pred = pred.xg, obs = df.test$Weekly_Sales)
print("XGBoost Evaluation Metrics:")
print(metrics.xg)