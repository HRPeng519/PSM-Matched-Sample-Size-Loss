# 07_非完全匹配组建模.R（更新版）
# 功能：对1:1匹配和最大比例匹配的数据（非完全匹配组）进行LASSO回归和随机森林建模
# 更新：使用训练集数据，测试集评估，整合model_comparison_table

# 设置输出目录
output_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/画图"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("创建输出目录:", output_dir, "\n")
}

# 设置日志文件路径
log_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/程序"
log_file <- file.path(log_dir, paste0("非完全匹配组日志_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))

# 重定向输出到日志文件
log_con <- file(log_file, open = "wt")
sink(log_con, split = TRUE)
cat("========================================\n")
cat("07 非完全匹配组建模分析日志（训练集版本）\n")
cat("开始时间:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("========================================\n\n")

# ==================== 模型参数汇总表（全局变量，供05/06/07文件共用）====================
# 初始化模型参数汇总表
cat("========================================\n")
cat("初始化模型参数汇总表\n")
cat("========================================\n")

if (exists("model_comparison_table")) {
  cat("检测到已存在的model_comparison_table，将追加新记录...\n")
} else {
  cat("创建新的模型参数汇总表...\n")
  model_comparison_table <- data.frame(
    Model_Type = character(),
    Predictor = character(),
    Sample_Condition = character(),
    Train_R2 = numeric(),
    Test_R2 = numeric(),
    Train_AdjR2 = numeric(),
    Test_AdjR2 = numeric(),
    Train_RMSE = numeric(),
    Test_RMSE = numeric(),
    Train_MAE = numeric(),
    Test_MAE = numeric(),
    Overfitting_Degree = numeric(),
    CV_R2 = numeric(),
    OOB_R2 = numeric(),
    stringsAsFactors = FALSE
  )
  assign("model_comparison_table", model_comparison_table, envir = .GlobalEnv)
}
cat("模型参数汇总表已初始化\n\n")

# 添加模型参数到汇总表的函数（与05/06/07程序一致）
add_model_to_comparison <- function(Model_Type, Predictor = NA, Sample_Condition = "All_Samples",
                                     Train_R2 = NA, Test_R2 = NA, 
                                     Train_AdjR2 = NA, Test_AdjR2 = NA,
                                     Train_RMSE = NA, Test_RMSE = NA,
                                     Train_MAE = NA, Test_MAE = NA,
                                     Overfitting_Degree = NA, CV_R2 = NA, OOB_R2 = NA) {
  # 确保全局表存在
  if (!exists("model_comparison_table")) {
    model_comparison_table <- data.frame(
      Model_Type = character(),
      Predictor = character(),
      Sample_Condition = character(),
      Train_R2 = numeric(),
      Test_R2 = numeric(),
      Train_AdjR2 = numeric(),
      Test_AdjR2 = numeric(),
      Train_RMSE = numeric(),
      Test_RMSE = numeric(),
      Train_MAE = numeric(),
      Test_MAE = numeric(),
      Overfitting_Degree = numeric(),
      CV_R2 = numeric(),
      OOB_R2 = numeric(),
      stringsAsFactors = FALSE
    )
  }

  # 创建新行
  new_row <- data.frame(
    Model_Type = Model_Type,
    Predictor = Predictor,
    Sample_Condition = Sample_Condition,
    Train_R2 = Train_R2,
    Test_R2 = Test_R2,
    Train_AdjR2 = Train_AdjR2,
    Test_AdjR2 = Test_AdjR2,
    Train_RMSE = Train_RMSE,
    Test_RMSE = Test_RMSE,
    Train_MAE = Train_MAE,
    Test_MAE = Test_MAE,
    Overfitting_Degree = Overfitting_Degree,
    CV_R2 = CV_R2,
    OOB_R2 = OOB_R2,
    stringsAsFactors = FALSE
  )

  # 检查是否已存在相同模型类型和预测指标的记录
  if (exists("model_comparison_table") && nrow(model_comparison_table) > 0) {
    dup_idx <- which(model_comparison_table$Model_Type == Model_Type & 
                     model_comparison_table$Predictor == Predictor &
                     model_comparison_table$Sample_Condition == Sample_Condition)
    if (length(dup_idx) > 0) {
      # 替换已有记录
      model_comparison_table[dup_idx[1], ] <<- new_row
      cat(sprintf("已更新模型到汇总表: %s - %s (%s)\n", Model_Type, Predictor, Sample_Condition))
    } else {
      # 添加新记录
      model_comparison_table <<- rbind(model_comparison_table, new_row)
      cat(sprintf("已添加模型到汇总表: %s - %s (%s)\n", Model_Type, Predictor, Sample_Condition))
    }
  } else {
    # 添加到全局表
    model_comparison_table <<- rbind(model_comparison_table, new_row)
    cat(sprintf("已添加模型到汇总表: %s - %s (%s)\n", Model_Type, Predictor, Sample_Condition))
  }

  return(model_comparison_table)
}

# 安装并加载必要的包
install_if_missing <- function(packages) {
  for (pkg in packages) {
    if (!require(pkg, character.only = TRUE)) {
      install.packages(pkg, repos = "https://cran.r-project.org")
      library(pkg, character.only = TRUE)
    }
  }
}

required_packages <- c("ggplot2", "dplyr", "glmnet", "gridExtra", "ranger", "parallel", "shapviz", "kernelshap")
install_if_missing(required_packages)

# 检查数据是否存在（修改为使用psm_all_data_split）
check_data_existence <- function() {
  data_exists <- exists("psm_all_data_split")
  cat("========================================\n")
  cat("检查数据存在性\n")
  cat("========================================\n")
  cat(sprintf("psm_all_data_split 存在: %s\n", ifelse(data_exists, "是", "否")))
  cat("\n")
  
  if (!data_exists) {
    cat("错误：psm_all_data_split 不存在！\n")
    cat("请先运行05数据分层划分.R\n")
    return(FALSE)
  }
  return(TRUE)
}

# 清理本程序的模型记录（防止重复运行堆积数据）
cleanup_model_comparison <- function() {
  if (exists("model_comparison_table")) {
    cat("========================================\n")
    cat("清理模型参数汇总表中的旧记录\n")
    cat("========================================\n")
    
    # 本程序生成的模型类型
    model_types_to_remove <- c("非完全匹配组-LASSO回归", "非完全匹配组-随机森林")
    
    # 记录清理前的行数
    n_before <- nrow(model_comparison_table)
    
    # 删除本程序生成的记录
    idx_to_remove <- which(model_comparison_table$Model_Type %in% model_types_to_remove)
    if (length(idx_to_remove) > 0) {
      model_comparison_table <<- model_comparison_table[-idx_to_remove, ]
      n_after <- nrow(model_comparison_table)
      cat(sprintf("已清理 %d 条旧记录\n", n_before - n_after))
      cat(sprintf("当前汇总表记录数: %d\n", n_after))
    } else {
      cat("没有需要清理的旧记录\n")
    }
    cat("\n")
  }
}

# ==================== LASSO回归模型构建（训练集训练 + 测试集评估）====================

build_lasso_non_full_match <- function(train_data, test_data, indicator, indicator_name) {
  cat(sprintf("\n========================================\n"))
  cat(sprintf("【%s】非完全匹配组LASSO回归模型（训练集训练 + 测试集评估）\n", indicator_name))
  cat(sprintf("========================================\n"))
  
  # 筛选1:1匹配和最大比例匹配的数据
  train_non_full <- train_data[train_data$ratio_type %in% c("1:1匹配", "最大比例匹配"), ]
  test_non_full <- test_data[test_data$ratio_type %in% c("1:1匹配", "最大比例匹配"), ]
  
  if (nrow(train_non_full) == 0) {
    cat("警告：训练集中没有找到1:1匹配或最大比例匹配的数据\n")
    return(NULL)
  }
  
  cat(sprintf("训练集样本量: %d\n", nrow(train_non_full)))
  cat(sprintf("测试集样本量: %d\n", nrow(test_non_full)))
  cat(sprintf("其中训练集1:1匹配: %d, 最大比例匹配: %d\n",
              sum(train_non_full$ratio_type == "1:1匹配"),
              sum(train_non_full$ratio_type == "最大比例匹配")))
  
  # 准备训练数据
  y_train <- train_non_full$sample_loss_rate
  
  # 构建与06程序LASSO模型相同的变量
  base_vars <- c(indicator, "distance_method", "noise_level", "structure", "sample_size", "ratio_type")
  existing_vars <- base_vars[base_vars %in% colnames(train_non_full)]
  cat(sprintf("\n纳入模型的变量: %s\n", paste(existing_vars, collapse = ", ")))
  
  # 创建训练集模型矩阵
  formula_str <- paste("sample_loss_rate ~", paste(existing_vars, collapse = " + "))
  X_train <- model.matrix(as.formula(formula_str), data = train_non_full)[, -1]
  
  # 添加预测指标的平方项
  cat("\n添加预测指标的平方项...\n")
  if (indicator %in% colnames(train_non_full) && is.numeric(train_non_full[[indicator]])) {
    squared_term <- train_non_full[[indicator]]^2
    X_train <- cbind(X_train, squared_term)
    colnames(X_train)[ncol(X_train)] <- paste0(indicator, "_squared")
    cat(sprintf("  添加平方项: %s_squared\n", indicator))
  }
  
  # 添加交互项
  cat("添加显著的交互项...\n")
  interaction_terms <- c("distance_method", "noise_level", "structure", "sample_size")
  for (var in interaction_terms) {
    if (var %in% colnames(train_non_full)) {
      interaction_col <- train_non_full[[indicator]] * as.numeric(as.factor(train_non_full[[var]]))
      X_train <- cbind(X_train, interaction_col)
      colnames(X_train)[ncol(X_train)] <- paste0(indicator, "_", var)
      cat(sprintf("  添加交互项: %s_%s\n", indicator, var))
    }
  }
  
  cat(sprintf("\n训练集设计矩阵维度: %d 行 × %d 列\n", nrow(X_train), ncol(X_train)))
  
  # 使用交叉验证选择最优lambda
  cat("\n进行10折交叉验证选择最优lambda...\n")
  set.seed(123)
  cv_fit <- cv.glmnet(X_train, y_train, alpha = 1, nfolds = 10)
  
  lambda_min <- cv_fit$lambda.min
  lambda_1se <- cv_fit$lambda.1se
  
  cat(sprintf("最优lambda (min): %.6f\n", lambda_min))
  cat(sprintf("最优lambda (1se): %.6f\n", lambda_1se))
  
  # 使用lambda.min拟合最终模型
  lasso_model <- glmnet(X_train, y_train, alpha = 1, lambda = lambda_min)
  
  # 提取系数
  coef_matrix <- as.matrix(coef(lasso_model))
  non_zero_coef <- coef_matrix[coef_matrix[, 1] != 0, , drop = FALSE]
  n_nonzero <- nrow(non_zero_coef) - 1
  
  cat(sprintf("\nLASSO模型系数统计:\n"))
  cat(sprintf("  非零系数个数: %d (含截距)\n", nrow(non_zero_coef)))
  cat(sprintf("  被压缩为0的系数: %d\n", nrow(coef_matrix) - nrow(non_zero_coef)))
  
  # 显示所有非零系数
  if (nrow(non_zero_coef) > 1) {
    cat(sprintf("\n========================================\n"))
    cat(sprintf("所有非零系数（按绝对值降序排列）\n"))
    cat(sprintf("========================================\n"))
    coef_abs <- abs(non_zero_coef[-1, ])
    sorted_idx <- order(coef_abs, decreasing = TRUE)
    
    cat(sprintf("%-50s %12s\n", "变量名", "系数值"))
    cat(sprintf("%-50s %12s\n", "------", "------"))
    for (i in sorted_idx) {
      var_name <- rownames(non_zero_coef)[i + 1]
      coef_val <- non_zero_coef[i + 1, 1]
      cat(sprintf("%-50s %12.4f\n", var_name, coef_val))
    }
  }
  
  # ==================== 训练集性能评估 ====================
  cat("\n--- 训练集性能评估 ---\n")
  y_pred_train <- predict(lasso_model, newx = X_train)
  mse_train <- mean((y_train - y_pred_train)^2)
  rmse_train <- sqrt(mse_train)
  mae_train <- mean(abs(y_train - y_pred_train))
  r_squared_train <- 1 - sum((y_train - y_pred_train)^2) / sum((y_train - mean(y_train))^2)
  
  n_train <- length(y_train)
  p <- nrow(non_zero_coef) - 1
  adj_r_squared_train <- 1 - (1 - r_squared_train) * (n_train - 1) / (n_train - p - 1)
  
  cat(sprintf("训练集R²: %.4f\n", r_squared_train))
  cat(sprintf("训练集调整R²: %.4f\n", adj_r_squared_train))
  cat(sprintf("训练集RMSE: %.4f\n", rmse_train))
  cat(sprintf("训练集MAE: %.4f\n", mae_train))
  
  # ==================== 测试集性能评估 ====================
  cat("\n--- 测试集性能评估 ---\n")
  
  if (nrow(test_non_full) > 0) {
    y_test <- test_non_full$sample_loss_rate
    
    # 创建测试集模型矩阵
    X_test <- model.matrix(as.formula(formula_str), data = test_non_full)[, -1]
    
    # 添加平方项
    if (indicator %in% colnames(test_non_full) && is.numeric(test_non_full[[indicator]])) {
      squared_term_test <- test_non_full[[indicator]]^2
      X_test <- cbind(X_test, squared_term_test)
      colnames(X_test)[ncol(X_test)] <- paste0(indicator, "_squared")
    }
    
    # 添加交互项
    for (var in interaction_terms) {
      if (var %in% colnames(test_non_full)) {
        interaction_col_test <- test_non_full[[indicator]] * as.numeric(as.factor(test_non_full[[var]]))
        X_test <- cbind(X_test, interaction_col_test)
        colnames(X_test)[ncol(X_test)] <- paste0(indicator, "_", var)
      }
    }
    
    y_pred_test <- predict(lasso_model, newx = X_test)
    mse_test <- mean((y_test - y_pred_test)^2)
    rmse_test <- sqrt(mse_test)
    mae_test <- mean(abs(y_test - y_pred_test))
    # 使用训练集均值作为基准计算R²
    r_squared_test <- 1 - sum((y_test - y_pred_test)^2) / sum((y_test - mean(y_train))^2)
    
    n_test <- length(y_test)
    adj_r_squared_test <- 1 - (1 - r_squared_test) * (n_test - 1) / (n_test - p - 1)
    
    # 计算过拟合度
    overfitting_degree <- r_squared_train - r_squared_test
    
    cat(sprintf("测试集R²: %.4f\n", r_squared_test))
    cat(sprintf("测试集调整R²: %.4f\n", adj_r_squared_test))
    cat(sprintf("测试集RMSE: %.4f\n", rmse_test))
    cat(sprintf("测试集MAE: %.4f\n", mae_test))
    cat(sprintf("过拟合度: %.4f\n", overfitting_degree))
  } else {
    cat("警告：测试集无数据\n")
    y_test <- NULL
    y_pred_test <- NULL
    r_squared_test <- NA
    adj_r_squared_test <- NA
    rmse_test <- NA
    mae_test <- NA
    overfitting_degree <- NA
  }
  
  # 绘制LASSO结果图
  plot_lasso_results(lasso_model, cv_fit, X_train, y_train, X_test, y_pred_test, y_test, indicator_name)
  
  # 保存结果
  result <- list(
    indicator = indicator,
    indicator_name = indicator_name,
    model = lasso_model,
    cv_fit = cv_fit,
    lambda_min = lambda_min,
    lambda_1se = lambda_1se,
    coefficients = coef_matrix,
    non_zero_coef = non_zero_coef,
    n_nonzero = n_nonzero,
    train_r2 = r_squared_train,
    train_adj_r2 = adj_r_squared_train,
    train_rmse = rmse_train,
    train_mae = mae_train,
    test_r2 = r_squared_test,
    test_adj_r2 = adj_r_squared_test,
    test_rmse = rmse_test,
    test_mae = mae_test,
    overfitting_degree = overfitting_degree,
    n_train = n_train,
    n_test = ifelse(exists("n_test"), n_test, 0)
  )
  
  # 添加到全局模型参数汇总表
  if (exists("add_model_to_comparison")) {
    add_model_to_comparison(
      Model_Type = "非完全匹配组-LASSO回归",
      Predictor = indicator_name,
      Sample_Condition = "1:1匹配+最大比例匹配",
      Train_R2 = r_squared_train,
      Test_R2 = r_squared_test,
      Train_AdjR2 = adj_r_squared_train,
      Test_AdjR2 = adj_r_squared_test,
      Train_RMSE = rmse_train,
      Test_RMSE = rmse_test,
      Train_MAE = mae_train,
      Test_MAE = mae_test,
      Overfitting_Degree = overfitting_degree,
      CV_R2 = NA,
      OOB_R2 = NA
    )
    cat("\nLASSO模型参数已添加到全局汇总表\n")
  }
  
  return(result)
}

# 绘制LASSO模型结果图（更新版，包含测试集评估）
plot_lasso_results <- function(lasso_model, cv_fit, X_train, y_train, X_test, y_pred_test, y_test, indicator_name) {
  cat(sprintf("\n绘制%s LASSO模型结果图...\n", indicator_name))
  
  png(file.path(output_dir, sprintf("07_%s_非完全匹配组_LASSO模型图.png", indicator_name)),
      width = 1600, height = 1200, res = 150)
  
  par(mfrow = c(2, 3))
  
  # 1. 交叉验证曲线
  plot(cv_fit)
  title("交叉验证选择lambda", line = 2)
  
  # 2. 系数路径图
  plot(lasso_model, xvar = "lambda", label = TRUE)
  title("LASSO系数路径", line = 2)
  
  # 3. 训练集实际值 vs 预测值
  y_pred_train <- predict(lasso_model, newx = X_train)
  plot(y_train, y_pred_train,
       xlab = "实际值", ylab = "预测值",
       main = "训练集：实际值 vs 预测值",
       pch = 20, col = rgb(0, 0, 0.8, 0.3))
  abline(0, 1, col = "red", lty = 2)
  
  # 4. 训练集残差分布
  residuals_train <- y_train - y_pred_train
  hist(residuals_train, breaks = 50,
       main = "训练集残差分布",
       xlab = "残差", col = "lightblue", border = "white")
  abline(v = 0, col = "red", lty = 2, lwd = 2)
  
  # 5. 测试集实际值 vs 预测值
  if (!is.null(X_test) && nrow(X_test) > 0 && !is.null(y_test) && length(y_test) > 0) {
    plot(y_test, y_pred_test,
         xlab = "实际值", ylab = "预测值",
         main = "测试集：实际值 vs 预测值",
         pch = 20, col = rgb(0, 0.8, 0, 0.3))
    abline(0, 1, col = "red", lty = 2)
    
    # 6. 测试集残差分布
    residuals_test <- as.numeric(y_test) - as.numeric(y_pred_test)
    hist(residuals_test, breaks = 50,
         main = "测试集残差分布",
         xlab = "残差", col = "lightgreen", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
  } else {
    # 如果没有测试集，绘制空白图
    plot.new()
    text(0.5, 0.5, "无测试集数据", cex = 1.5)
    plot.new()
    text(0.5, 0.5, "无测试集数据", cex = 1.5)
  }
  
  dev.off()
  cat(sprintf("LASSO模型图已保存: 07_%s_非完全匹配组_LASSO模型图.png\n", indicator_name))
}

# 汇总所有LASSO模型
summarize_lasso_results <- function(lasso_results) {
  cat("\n========================================\n")
  cat("非完全匹配组LASSO模型汇总\n")
  cat("========================================\n")
  
  summary_table <- data.frame(
    预测指标 = sapply(lasso_results, function(x) x$indicator_name),
    训练样本量 = sapply(lasso_results, function(x) x$n_train),
    测试样本量 = sapply(lasso_results, function(x) x$n_test),
    训练R2 = sapply(lasso_results, function(x) round(x$train_r2, 4)),
    测试R2 = sapply(lasso_results, function(x) round(x$test_r2, 4)),
    训练调整R2 = sapply(lasso_results, function(x) round(x$train_adj_r2, 4)),
    测试调整R2 = sapply(lasso_results, function(x) round(x$test_adj_r2, 4)),
    训练RMSE = sapply(lasso_results, function(x) round(x$train_rmse, 4)),
    测试RMSE = sapply(lasso_results, function(x) round(x$test_rmse, 4)),
    训练MAE = sapply(lasso_results, function(x) round(x$train_mae, 4)),
    测试MAE = sapply(lasso_results, function(x) round(x$test_mae, 4)),
    过拟合度 = sapply(lasso_results, function(x) round(x$overfitting_degree, 4)),
    非零系数 = sapply(lasso_results, function(x) x$n_nonzero),
    最优lambda = sapply(lasso_results, function(x) round(x$lambda_min, 6)),
    stringsAsFactors = FALSE
  )
  
  print(summary_table, row.names = FALSE)
  
  return(summary_table)
}

# ==================== 随机森林模型构建（ranger版本，训练集训练 + 测试集评估）====================

build_ranger_non_full_match <- function(train_data, test_data) {
  cat("\n========================================\n")
  cat("非完全匹配组ranger随机森林模型（训练集训练 + 测试集评估）\n")
  cat("========================================\n")
  
  # 筛选1:1匹配和最大比例匹配的数据
  train_non_full <- train_data[train_data$ratio_type %in% c("1:1匹配", "最大比例匹配"), ]
  test_non_full <- test_data[test_data$ratio_type %in% c("1:1匹配", "最大比例匹配"), ]
  
  if (nrow(train_non_full) == 0) {
    cat("警告：训练集中没有找到1:1匹配或最大比例匹配的数据\n")
    return(NULL)
  }
  
  cat(sprintf("训练集样本量: %d\n", nrow(train_non_full)))
  cat(sprintf("测试集样本量: %d\n", nrow(test_non_full)))
  cat(sprintf("其中训练集1:1匹配: %d, 最大比例匹配: %d\n",
              sum(train_non_full$ratio_type == "1:1匹配"),
              sum(train_non_full$ratio_type == "最大比例匹配")))
  
  # 检测CPU核心数
  n_cores <- detectCores()
  cat(sprintf("检测到CPU核心数: %d，将使用 %d 个线程\n", n_cores, n_cores - 1))
  
  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 定义其他因素
  other_factors <- c("distance_method", "noise_level", "structure", "sample_size", "ratio_type")
  
  # 存储所有随机森林模型结果
  rf_results <- list()
  
  # 对每个预测性能指标建立随机森林模型
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    cat(sprintf("\n========================================\n"))
    cat(sprintf("【%s】非完全匹配组ranger随机森林模型\n", name))
    cat(sprintf("========================================\n"))
    
    # 检查指标是否存在
    if (!(indicator %in% colnames(train_non_full))) {
      cat(sprintf("警告：%s 列不存在，跳过\n", name))
      next
    }
    
    # 构建模型公式
    formula_str <- paste("sample_loss_rate ~", indicator, "+", paste(other_factors, collapse = " + "))
    cat(sprintf("模型公式: %s\n", formula_str))
    
    # 筛选完整数据
    model_vars <- c("sample_loss_rate", indicator, other_factors)
    model_vars <- model_vars[model_vars %in% colnames(train_non_full)]
    
    complete_train <- train_non_full[complete.cases(train_non_full[, model_vars]), ]
    complete_test <- test_non_full[complete.cases(test_non_full[, model_vars]), ]
    
    cat(sprintf("训练集样本量: %d\n", nrow(complete_train)))
    cat(sprintf("测试集样本量: %d\n", nrow(complete_test)))
    
    # 计算训练集均值（作为R²计算的基准）
    train_mean <- mean(complete_train$sample_loss_rate)
    cat(sprintf("训练集样本量损失率均值: %.4f\n", train_mean))
    
    p <- length(model_vars) - 1
    
    # ========== 1. mtry超参数调优（使用OOB） ==========
    cat("\n--- mtry超参数调优（基于OOB） ---\n")
    set.seed(123)
    
    mtry_candidates <- unique(c(2, 3, 4, floor(sqrt(p)), floor(p/3), p))
    mtry_candidates <- mtry_candidates[mtry_candidates >= 1 & mtry_candidates <= p]
    mtry_candidates <- sort(mtry_candidates)
    
    cat(sprintf("mtry候选值: %s\n", paste(mtry_candidates, collapse = ", ")))
    
    best_mtry <- mtry_candidates[1]
    best_oob_mse <- Inf
    
    for (mtry in mtry_candidates) {
      start_time <- Sys.time()
      
      temp_model <- ranger(
        formula_str,
        data = complete_train,
        num.trees = 200,
        mtry = mtry,
        num.threads = n_cores - 1,
        importance = "none",
        write.forest = FALSE
      )
      
      end_time <- Sys.time()
      time_taken <- as.numeric(end_time - start_time, units = "secs")
      
      oob_mse <- temp_model$prediction.error
      oob_r2 <- temp_model$r.squared
      
      cat(sprintf("  mtry=%2d: OOB MSE=%.4f, OOB R²=%.4f (耗时%.1f秒)\n", 
                  mtry, oob_mse, oob_r2, time_taken))
      
      if (oob_mse < best_oob_mse) {
        best_oob_mse <- oob_mse
        best_mtry <- mtry
      }
    }
    
    cat(sprintf("\n最优mtry: %d (OOB MSE=%.4f)\n", best_mtry, best_oob_mse))
    
    # ========== 2. 建立最终模型 ==========
    cat("\n--- 建立最终模型 ---\n")
    set.seed(123)
    
    cat("训练模型(permutation重要性)...\n")
    rf_model <- ranger(
      formula_str,
      data = complete_train,
      num.trees = 500,
      mtry = best_mtry,
      importance = "permutation",
      num.threads = n_cores - 1,
      write.forest = TRUE,
      keep.inbag = TRUE
    )
    
    # ========== 3. 训练集性能评估（OOB） ==========
    cat("\n--- 训练集性能评估（OOB） ---\n")
    
    train_pred_oob <- rf_model$predictions
    train_actual <- complete_train$sample_loss_rate
    n_train <- nrow(complete_train)
    
    train_r2_oob <- rf_model$r.squared
    train_rmse_oob <- sqrt(rf_model$prediction.error)
    train_mae_oob <- mean(abs(train_actual - train_pred_oob))
    train_adj_r2_oob <- 1 - (1 - train_r2_oob) * (n_train - 1) / (n_train - p - 1)
    
    cat(sprintf("训练集OOB R²: %.4f\n", train_r2_oob))
    cat(sprintf("训练集OOB 调整R²: %.4f\n", train_adj_r2_oob))
    cat(sprintf("训练集OOB RMSE: %.4f\n", train_rmse_oob))
    cat(sprintf("训练集OOB MAE: %.4f\n", train_mae_oob))
    
    # ========== 4. 测试集性能评估 ==========
    cat("\n--- 测试集性能评估 ---\n")
    
    if (nrow(complete_test) > 0) {
      test_pred <- predict(rf_model, data = complete_test)$predictions
      test_actual <- complete_test$sample_loss_rate
      n_test <- nrow(complete_test)
      
      # 使用训练集均值作为基准计算R²
      test_r2 <- 1 - sum((test_actual - test_pred)^2) / sum((test_actual - train_mean)^2)
      test_rmse <- sqrt(mean((test_actual - test_pred)^2))
      test_mae <- mean(abs(test_actual - test_pred))
      test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
      
      # 计算过拟合度
      overfitting_degree <- train_r2_oob - test_r2
      
      cat(sprintf("测试集R²: %.4f\n", test_r2))
      cat(sprintf("测试集调整R²: %.4f\n", test_adj_r2))
      cat(sprintf("测试集RMSE: %.4f\n", test_rmse))
      cat(sprintf("测试集MAE: %.4f\n", test_mae))
      cat(sprintf("过拟合度: %.4f\n", overfitting_degree))
    } else {
      cat("警告：测试集无数据\n")
      test_r2 <- NA
      test_adj_r2 <- NA
      test_rmse <- NA
      test_mae <- NA
      overfitting_degree <- NA
      n_test <- 0
    }
    
    # ========== 5. 特征重要性 ==========
    cat("\n--- 特征重要性分析 ---\n")
    
    imp_permutation <- rf_model$variable.importance
    imp_df <- data.frame(
      Variable = names(imp_permutation),
      Importance = imp_permutation
    )
    imp_df <- imp_df[order(imp_df$Importance, decreasing = TRUE), ]
    rownames(imp_df) <- NULL
    
    cat("\nPermutation重要性排序:\n")
    print(imp_df)
    
    important_vars <- imp_df$Variable[imp_df$Importance > 0]
    cat(sprintf("\n重要变量 (%d个): %s\n", length(important_vars), paste(important_vars, collapse = ", ")))
    
    # ========== 6. SHAP分析（抽样1000次） ==========
    cat("\n--- SHAP分析（抽样1000次） ---\n")
    
    shap_result <- NULL
    tryCatch({
      set.seed(123)
      shap_sample_idx <- sample(1:nrow(complete_train), min(1000, nrow(complete_train)))
      shap_data <- complete_train[shap_sample_idx, ]
      
      cat(sprintf("SHAP分析样本量: %d\n", nrow(shap_data)))
      cat("正在计算SHAP值（这可能需要一些时间）...\n")
      
      bg_data <- complete_train[sample(1:nrow(complete_train), min(100, nrow(complete_train))), model_vars[-1]]
      
      pred_fun <- function(model, newdata) {
        predict(model, data = newdata)$predictions
      }
      
      ks_result <- kernelshap(
        object = rf_model,
        X = shap_data[, model_vars[-1]],
        bg_X = bg_data,
        pred_fun = pred_fun
      )
      
      shap_result <- shapviz(ks_result, X = shap_data)
      
      cat("SHAP分析完成\n")
    }, error = function(e) {
      cat(sprintf("SHAP分析出错: %s\n", e$message))
      cat("将跳过SHAP分析，继续其他分析...\n")
    })
    
    # ========== 7. 保存结果 ==========
    rf_results[[indicator]] <- list(
      indicator = indicator,
      indicator_name = name,
      formula = formula_str,
      model = rf_model,
      best_mtry = best_mtry,
      train_r2_oob = train_r2_oob,
      train_adj_r2_oob = train_adj_r2_oob,
      train_rmse_oob = train_rmse_oob,
      train_mae_oob = train_mae_oob,
      test_r2 = test_r2,
      test_adj_r2 = test_adj_r2,
      test_rmse = test_rmse,
      test_mae = test_mae,
      overfitting_degree = overfitting_degree,
      importance = imp_df,
      important_vars = important_vars,
      train_data = complete_train,
      test_data = if(nrow(complete_test) > 0) complete_test else NULL,
      train_pred = train_pred_oob,
      test_pred = if(exists("test_pred")) test_pred else NULL,
      shap_result = shap_result,
      n_train = n_train,
      n_test = n_test,
      n_features = p
    )
    
    cat(sprintf("\n【%s】随机森林模型构建完成\n", name))
    
    # 添加到全局模型参数汇总表
    if (exists("add_model_to_comparison")) {
      add_model_to_comparison(
        Model_Type = "非完全匹配组-随机森林",
        Predictor = name,
        Sample_Condition = "1:1匹配+最大比例匹配",
        Train_R2 = train_r2_oob,
        Test_R2 = test_r2,
        Train_AdjR2 = train_adj_r2_oob,
        Test_AdjR2 = test_adj_r2,
        Train_RMSE = train_rmse_oob,
        Test_RMSE = test_rmse,
        Train_MAE = train_mae_oob,
        Test_MAE = test_mae,
        Overfitting_Degree = overfitting_degree,
        CV_R2 = NA,
        OOB_R2 = train_r2_oob
      )
    }
  }
  
  # 汇总所有模型
  cat("\n========================================\n")
  cat("非完全匹配组随机森林模型性能汇总\n")
  cat("========================================\n")
  
  summary_table <- data.frame(
    预测指标 = sapply(rf_results, function(x) x$indicator_name),
    训练集OOB_R2 = sapply(rf_results, function(x) round(x$train_r2_oob, 4)),
    训练集OOB_调整R2 = sapply(rf_results, function(x) round(x$train_adj_r2_oob, 4)),
    测试集R2 = sapply(rf_results, function(x) round(x$test_r2, 4)),
    测试集调整R2 = sapply(rf_results, function(x) round(x$test_adj_r2, 4)),
    训练集OOB_RMSE = sapply(rf_results, function(x) round(x$train_rmse_oob, 4)),
    测试集RMSE = sapply(rf_results, function(x) round(x$test_rmse, 4)),
    训练集OOB_MAE = sapply(rf_results, function(x) round(x$train_mae_oob, 4)),
    测试集MAE = sapply(rf_results, function(x) round(x$test_mae, 4)),
    过拟合度 = sapply(rf_results, function(x) round(x$overfitting_degree, 4)),
    最优mtry = sapply(rf_results, function(x) x$best_mtry),
    训练样本量 = sapply(rf_results, function(x) x$n_train),
    测试样本量 = sapply(rf_results, function(x) x$n_test)
  )
  
  print(summary_table, row.names = FALSE)
  
  return(rf_results)
}

# 绘制随机森林结果图（与06程序一致，6个子图）
plot_rf_non_full_match <- function(rf_results) {
  cat("\n========================================\n")
  cat("绘制非完全匹配组随机森林结果图\n")
  cat("========================================\n")
  
  for (result in rf_results) {
    if (is.null(result)) next
    
    name <- result$indicator_name
    cat(sprintf("\n绘制【%s】随机森林结果图...\n", name))
    
    # 创建大图（3行2列布局，与06程序一致）
    png(file.path(output_dir, sprintf("07_%s_非完全匹配组_随机森林_完整评估报告.png", name)), 
        width = 1600, height = 2000, res = 150)
    
    # 设置布局
    layout(matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, ncol = 2, byrow = TRUE))
    
    # 1. 预测值 vs 实际值（测试集）
    if (!is.null(result$test_data) && !is.null(result$test_pred)) {
      plot(result$test_data$sample_loss_rate, result$test_pred,
           xlab = "实际值", ylab = "预测值",
           main = sprintf("预测值 vs 实际值（测试集）\nR²=%.3f", result$test_r2),
           pch = 20, col = rgb(0, 0, 0.8, 0.3))
      abline(0, 1, col = "red", lty = 2, lwd = 2)
    } else {
      plot.new()
      text(0.5, 0.5, "无测试集数据", cex = 1.5)
    }
    
    # 2. 残差分布（测试集）
    if (!is.null(result$test_data) && !is.null(result$test_pred)) {
      test_residuals <- result$test_data$sample_loss_rate - result$test_pred
      hist(test_residuals, breaks = 50, 
           main = "残差分布（测试集）",
           xlab = "残差", col = "lightblue", border = "white")
      abline(v = 0, col = "red", lty = 2, lwd = 2)
    } else {
      plot.new()
      text(0.5, 0.5, "无测试集数据", cex = 1.5)
    }
    
    # 3. 残差Q-Q图（测试集）
    if (!is.null(result$test_data) && !is.null(result$test_pred)) {
      qqnorm(test_residuals, main = "残差Q-Q图（测试集）")
      qqline(test_residuals, col = "red", lwd = 2)
    } else {
      plot.new()
      text(0.5, 0.5, "无测试集数据", cex = 1.5)
    }
    
    # 4. Permutation重要性（降序）
    imp_data <- result$importance
    imp_data_sorted <- imp_data[order(imp_data$Importance, decreasing = TRUE), ]
    barplot(imp_data_sorted$Importance, names.arg = imp_data_sorted$Variable,
            main = "Permutation重要性", xlab = "重要性",
            col = "steelblue", horiz = TRUE, las = 1)
    
    # 5. SHAP重要性条形图（如果有）
    if (!is.null(result$shap_result)) {
      tryCatch({
        shap_imp <- colMeans(abs(result$shap_result$S))
        shap_imp_sorted <- sort(shap_imp, decreasing = TRUE)
        barplot(shap_imp_sorted, main = "SHAP重要性（绝对值均值）",
                xlab = "平均|SHAP值|", col = "coral", horiz = TRUE, las = 1)
      }, error = function(e) {
        plot.new()
        text(0.5, 0.5, "SHAP分析失败", cex = 1.5)
      })
    } else {
      plot.new()
      text(0.5, 0.5, "无SHAP结果", cex = 1.5)
    }
    
    # 6. SHAP Beeswarm Plot（标准版）
    if (!is.null(result$shap_result)) {
      tryCatch({
        sv_plot(result$shap_result)
        title("SHAP Beeswarm Plot", line = 0.5)
      }, error = function(e) {
        tryCatch({
          shap_values <- result$shap_result$S
          X_data <- result$shap_result$X
          
          shap_imp <- colMeans(abs(shap_values))
          shap_imp_sorted <- sort(shap_imp, decreasing = TRUE)
          top_vars <- names(shap_imp_sorted)[1:min(10, length(shap_imp_sorted))]
          
          n_vars <- length(top_vars)
          plot(0, 0, type = "n", xlim = range(shap_values[, top_vars]), ylim = c(0.5, n_vars + 0.5),
               xlab = "SHAP值（对模型输出的影响）", ylab = "",
               main = "SHAP Beeswarm Plot", yaxt = "n")
          axis(2, at = 1:n_vars, labels = top_vars, las = 1)
          
          for (i in 1:n_vars) {
            var <- top_vars[i]
            shap_vals <- shap_values[, var]
            feature_vals <- X_data[[var]]
            y_jitter <- i + runif(length(shap_vals), -0.3, 0.3)
            
            if (is.numeric(feature_vals)) {
              feature_normalized <- (feature_vals - min(feature_vals, na.rm = TRUE)) / 
                                    (max(feature_vals, na.rm = TRUE) - min(feature_vals, na.rm = TRUE) + 1e-10)
              colors <- rgb(feature_normalized, 0, 1 - feature_normalized)
            } else {
              feature_as_num <- as.numeric(as.factor(feature_vals))
              feature_normalized <- (feature_as_num - min(feature_as_num)) / 
                                    (max(feature_as_num) - min(feature_as_num) + 1e-10)
              colors <- rgb(feature_normalized, 0, 1 - feature_normalized)
            }
            
            points(shap_vals, y_jitter, col = colors, pch = 20, cex = 0.6)
          }
          abline(v = 0, col = "gray", lty = 2)
          
          legend("topright", legend = c("高特征值", "低特征值"), 
                 col = c("red", "blue"), pch = 20, cex = 0.8, bg = "white")
        }, error = function(e2) {
          plot.new()
          text(0.5, 0.5, "SHAP蜂群图绘制失败", cex = 1.5)
        })
      })
    } else {
      plot.new()
      text(0.5, 0.5, "无SHAP结果", cex = 1.5)
    }
    
    dev.off()
    cat(sprintf("  07_%s_非完全匹配组_随机森林_完整评估报告.png 已保存\n", name))
  }
  
  cat("\n所有随机森林图片绘制完成!\n")
}

# 主函数
main <- function() {
  cat("开始非完全匹配组建模分析（训练集版本）...\n\n")
  
  # 检查数据
  if (!check_data_existence()) {
    return(NULL)
  }
  
  # 清理旧记录
  cleanup_model_comparison()
  
  # 使用psm_all_data_split，分离训练集和测试集
  data <- psm_all_data_split
  train_data <- data[data$dataset_type == "训练集", ]
  test_data <- data[data$dataset_type == "测试集", ]
  
  cat(sprintf("数据划分情况:\n"))
  cat(sprintf("  总样本量: %d\n", nrow(data)))
  cat(sprintf("  训练集: %d (%.1f%%)\n", nrow(train_data), 100 * nrow(train_data) / nrow(data)))
  cat(sprintf("  测试集: %d (%.1f%%)\n", nrow(test_data), 100 * nrow(test_data) / nrow(data)))
  cat("\n")
  
  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # ==================== LASSO建模 ====================
  cat("========================================\n")
  cat("开始非完全匹配组LASSO回归建模\n")
  cat("========================================\n")
  
  lasso_results <- list()
  
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (!(indicator %in% colnames(train_data))) {
      cat(sprintf("警告：%s 列不存在，跳过\n", name))
      next
    }
    
    result <- build_lasso_non_full_match(train_data, test_data, indicator, name)
    
    if (!is.null(result)) {
      lasso_results[[indicator]] <- result
    }
  }
  
  # 汇总LASSO结果
  if (length(lasso_results) > 0) {
    summary_table <- summarize_lasso_results(lasso_results)
    assign("lasso_non_full_match_results", lasso_results, envir = .GlobalEnv)
    cat("\n非完全匹配组LASSO模型结果已保存到 lasso_non_full_match_results\n")
  }
  
  # ==================== 随机森林建模 ====================
  cat("\n========================================\n")
  cat("开始非完全匹配组随机森林建模\n")
  cat("========================================\n")
  
  rf_results <- build_ranger_non_full_match(train_data, test_data)
  
  # 绘制随机森林图
  if (!is.null(rf_results) && length(rf_results) > 0) {
    plot_rf_non_full_match(rf_results)
    assign("rf_non_full_match_results", rf_results, envir = .GlobalEnv)
    cat("\n非完全匹配组随机森林模型结果已保存到 rf_non_full_match_results\n")
  }
  
  # 输出完成信息
  cat("\n========================================\n")
  cat("分析完成!\n")
  cat("========================================\n")
  cat(sprintf("结果图片保存在: %s\n", output_dir))
  cat(sprintf("日志文件保存在: %s\n", log_file))
  
  # 关闭日志
  sink()
  close(log_con)
  
  return(list(
    lasso_results = lasso_results,
    rf_results = rf_results
  ))
}

# 运行主函数
main()
