# 安装和加载所需的包
install.packages("readxl")
install.packages("ggplot2")
install.packages("caret")
library(readxl)
library(ggplot2)
library(caret)

# 函数：读取并预处理数据
read_and_preprocess_data <- function(file_path) {
  data <- read_xlsx(file_path)
  data$region <- as.factor(data$region)
  data$room <- as.factor(data$room)
  data$floor_grp <- as.factor(data$floor_grp)
  data$subway <- as.factor(data$subway)
  data$heating <- as.factor(data$heating)
  return(data)
}

#3.1
# 读入数据
train_data <- read_and_preprocess_data("C:\\Users\\13611\\Desktop\\HW2\\train_data.xlsx")

# 汇总统计
summary(train_data)

# 绘制月租金直方图
ggplot(train_data, aes(x = rent)) +
  geom_histogram(binwidth = 100,  color = "black") 

# 绘制月租金与城区的箱型图
ggplot(train_data, aes(x = region, y = rent, fill = region)) +
  geom_boxplot() 



#3.2
# 函数：创建设计矩阵
create_design_matrix <- function(data) {
  return(model.matrix(~ region + room + floor_grp + subway + heating + bedroom +
                        bathroom + livingroom + area, data = data))
}

# 提取响应变量和设计矩阵
y_train <- train_data$rent
X_train <- create_design_matrix(train_data)

# 计算最小二乘估计系数
beta_hat <- solve(t(X_train) %*% X_train) %*% t(X_train) %*% y_train

# 模型函数
model <- function(X, beta) {
  X %*% beta
}

# 计算测试集的MSE
test_data <- read_and_preprocess_data("C:\\Users\\13611\\Desktop\\HW2\\test_data.xlsx")
X_test <- create_design_matrix(test_data)
y_test <- test_data$rent
predictions <- model(X_test, beta_hat)
mse <- mean((predictions - y_test)^2)
print(mse)



#3.3
# 函数：计算岭回归系数
ridge_regression <- function(X, y, lambda) {
  return(solve(t(X) %*% X + lambda * diag(ncol(X))) %*% t(X) %*% y)
}

# 函数：十折交叉验证
ten_fold_cv <- function(lambdas, X, y) {
  set.seed(123)
  folds <- createFolds(y, k = 10)
  mse_results <- numeric(length(lambdas))
  
  for (i in seq_along(lambdas)) {
    lambda <- lambdas[i]
    mse_folds <- numeric(length(folds))
    
    for (j in seq_along(folds)) {
      test_indices <- folds[[j]]
      train_indices <- setdiff(seq_along(y), test_indices)
      X_train_fold <- X[train_indices, ]
      y_train_fold <- y[train_indices]
      X_test_fold <- X[test_indices, ]
      y_test_fold <- y[test_indices]
      
      beta_ridge <- ridge_regression(X_train_fold, y_train_fold, lambda)
      predictions <- X_test_fold %*% beta_ridge
      mse_folds[j] <- mean((predictions - y_test_fold)^2)
    }
    
    mse_results[i] <- mean(mse_folds)
  }
  
  return(mse_results)
}

# 选择最佳lambda
lambdas <- seq(0.1, 0.6, length = 100)
mse_results <- ten_fold_cv(lambdas, X_train, y_train)
best_lambda <- lambdas[which.min(mse_results)]

# 绘制MSE与lambda的关系
plot(lambdas, mse_results, type = 'l')



#3.4
# 用最佳lambda拟合最终模型并计算测试集MSE
beta_ridge <- ridge_regression(X_test, y_test, best_lambda)
predictions <- X_test %*% beta_ridge
mse_test <- mean((predictions - test_data$rent)^2)
print(mse_test)