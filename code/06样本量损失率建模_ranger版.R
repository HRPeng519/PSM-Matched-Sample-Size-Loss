# 样本量损失率建模分析 - ranger随机森林版本（重构版）
# 功能：使用ranger包构建高速随机森林模型，支持训练集/测试集分离
# 特点：使用OOB选择参数，SHAP分析，整合model_comparison_table

# 设置输出目录
output_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/画图"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("创建输出目录:", output_dir, "\n")
}

# 设置日志文件路径
log_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/程序"
log_file <- file.path(log_dir, paste0("建模日志_ranger_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))

# 重定向输出到日志文件
log_con <- file(log_file, open = "wt")
sink(log_con, split = TRUE)
cat("========================================\n")
cat("样本量损失率建模分析日志 - ranger版本（重构版）\n")
cat("开始时间:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("========================================\n\n")

# 安装并加载必要的包
cat("========================================\n")
cat("检查并安装必要的R包\n")
cat("========================================\n\n")

required_packages <- c("ggplot2", "dplyr", "broom", "car", "ranger", "doParallel", 
                       "gridExtra", "grid", "reshape2", "moments", "shapviz", "kernelshap")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat(sprintf("正在安装 %s...\n", pkg))
    install.packages(pkg, repos = "https://cran.r-project.org")
    library(pkg, character.only = TRUE)
  }
  cat(sprintf("  ✓ %s 加载成功\n", pkg))
}
cat("\n所有包加载完成!\n\n")

# 检查数据是否存在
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

# ==================== 随机森林模型构建（ranger版本）====================

build_ranger_models <- function(train_data, test_data) {
  cat("\n========================================\n")
  cat("构建ranger随机森林模型（训练集训练 + 测试集评估）\n")
  cat("========================================\n")
  
  # 检测CPU核心数
  n_cores <- detectCores()
  cat(sprintf("检测到CPU核心数: %d\n", n_cores))
  cat(sprintf("将使用 %d 个线程进行并行计算\n", n_cores - 1))
  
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
    cat(sprintf("【%s】ranger随机森林模型\n", name))
    cat(sprintf("========================================\n"))
    
    # 检查指标是否存在
    if (!(indicator %in% colnames(train_data))) {
      cat(sprintf("警告：%s 列不存在，跳过\n", name))
      next
    }
    
    # 构建模型公式
    formula_str <- paste("sample_loss_rate ~", indicator, "+", paste(other_factors, collapse = " + "))
    cat(sprintf("模型公式: %s\n", formula_str))
    
    # 筛选完整数据
    model_vars <- c("sample_loss_rate", indicator, other_factors)
    model_vars <- model_vars[model_vars %in% colnames(train_data)]
    
    complete_train <- train_data[complete.cases(train_data[, model_vars]), ]
    complete_test <- test_data[complete.cases(test_data[, model_vars]), ]
    
    cat(sprintf("训练集样本量: %d\n", nrow(complete_train)))
    cat(sprintf("测试集样本量: %d\n", nrow(complete_test)))
    cat(sprintf("预测变量数: %d\n", length(model_vars) - 1))
    
    # 计算训练集均值（作为R²计算的基准）
    train_mean <- mean(complete_train$sample_loss_rate)
    cat(sprintf("训练集样本量损失率均值: %.4f\n", train_mean))
    
    # ========== 1. mtry超参数调优（使用OOB） ==========
    cat("\n--- mtry超参数调优（基于OOB） ---\n")
    set.seed(123)
    
    p <- length(model_vars) - 1
    mtry_candidates <- unique(c(2, 3, 4, floor(sqrt(p)), floor(p/3), p))
    mtry_candidates <- mtry_candidates[mtry_candidates >= 1 & mtry_candidates <= p]
    mtry_candidates <- sort(mtry_candidates)
    
    cat(sprintf("mtry候选值: %s\n", paste(mtry_candidates, collapse = ", ")))
    
    cv_results <- data.frame(
      mtry = integer(),
      oob_mse = numeric(),
      oob_r2 = numeric(),
      time_seconds = numeric()
    )
    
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
      
      cv_results <- rbind(cv_results, data.frame(
        mtry = mtry,
        oob_mse = oob_mse,
        oob_r2 = oob_r2,
        time_seconds = time_taken
      ))
      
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
    
    # 训练集R²（使用OOB预测，训练集均值作为基准）
    train_r2_oob <- rf_model$r.squared
    train_rmse_oob <- sqrt(rf_model$prediction.error)
    train_mae_oob <- mean(abs(train_actual - train_pred_oob))
    
    # 计算训练集调整R²
    # 调整R² = 1 - (1 - R²) * (n - 1) / (n - p - 1)
    # 其中n是样本量，p是预测变量数
    p <- length(model_vars) - 1  # 预测变量数
    train_adj_r2_oob <- 1 - (1 - train_r2_oob) * (n_train - 1) / (n_train - p - 1)
    
    cat(sprintf("训练集OOB R²: %.4f\n", train_r2_oob))
    cat(sprintf("训练集OOB 调整R²: %.4f\n", train_adj_r2_oob))
    cat(sprintf("训练集OOB RMSE: %.4f\n", train_rmse_oob))
    cat(sprintf("训练集OOB MAE: %.4f\n", train_mae_oob))
    
    # ========== 4. 测试集性能评估 ==========
    cat("\n--- 测试集性能评估 ---\n")
    
    test_pred <- predict(rf_model, data = complete_test)$predictions
    test_actual <- complete_test$sample_loss_rate
    n_test <- nrow(complete_test)
    
    # 测试集R²（使用训练集均值作为基准）
    test_r2 <- 1 - sum((test_actual - test_pred)^2) / sum((test_actual - train_mean)^2)
    test_rmse <- sqrt(mean((test_actual - test_pred)^2))
    test_mae <- mean(abs(test_actual - test_pred))
    
    # 计算测试集调整R²（使用测试集样本量）
    test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
    
    cat(sprintf("测试集R²: %.4f\n", test_r2))
    cat(sprintf("测试集调整R²: %.4f\n", test_adj_r2))
    cat(sprintf("测试集RMSE: %.4f\n", test_rmse))
    cat(sprintf("测试集MAE: %.4f\n", test_mae))
    
    # 计算过拟合度
    overfitting_degree <- train_r2_oob - test_r2
    cat(sprintf("过拟合度: %.4f\n", overfitting_degree))
    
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
    
    # 获取重要变量（重要性>0）
    important_vars <- imp_df$Variable[imp_df$Importance > 0]
    cat(sprintf("\n重要变量 (%d个): %s\n", length(important_vars), paste(important_vars, collapse = ", ")))
    
    # ========== 6. SHAP分析（抽样1000次） ==========
    cat("\n--- SHAP分析（抽样1000次） ---\n")
    
    shap_result <- NULL
    tryCatch({
      # 从训练集中抽样1000个样本用于SHAP分析
      set.seed(123)
      shap_sample_idx <- sample(1:nrow(complete_train), min(1000, nrow(complete_train)))
      shap_data <- complete_train[shap_sample_idx, ]
      
      cat(sprintf("SHAP分析样本量: %d\n", nrow(shap_data)))
      cat("正在计算SHAP值（这可能需要一些时间）...\n")
      
      # 使用kernelshap计算SHAP值（支持ranger模型）
      # 准备背景数据（用于SHAP计算）
      bg_data <- complete_train[sample(1:nrow(complete_train), min(100, nrow(complete_train))), model_vars[-1]]
      
      # 定义预测函数
      pred_fun <- function(model, newdata) {
        predict(model, data = newdata)$predictions
      }
      
      # 计算SHAP值
      ks_result <- kernelshap(
        object = rf_model,
        X = shap_data[, model_vars[-1]],
        bg_X = bg_data,
        pred_fun = pred_fun
      )
      
      # 转换为shapviz对象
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
      cv_results = cv_results,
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
      test_data = complete_test,
      train_pred = train_pred_oob,
      test_pred = test_pred,
      shap_result = shap_result,
      n_train = n_train,
      n_test = n_test,
      n_features = p
    )
    
    cat(sprintf("\n【%s】模型构建完成\n", name))
    
    # 添加到全局模型参数汇总表
    if (exists("add_model_to_comparison")) {
      add_model_to_comparison(
        Model_Type = "Random_Forest_Ranger",
        Predictor = name,
        Sample_Condition = "Train_Test",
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
  cat("ranger随机森林模型性能汇总\n")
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

# ==================== 绘制ranger结果图（重构版）====================

plot_ranger_results <- function(rf_results) {
  cat("\n========================================\n")
  cat("绘制ranger随机森林结果图\n")
  cat("========================================\n")
  
  for (result in rf_results) {
    if (is.null(result)) next
    
    name <- result$indicator_name
    cat(sprintf("\n绘制【%s】结果图...\n", name))
    
    # 创建大图（3行2列布局）
    png(file.path(output_dir, sprintf("06_%s_ranger_完整评估报告.png", name)), 
        width = 1600, height = 2000, res = 150)
    
    # 设置布局
    layout(matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, ncol = 2, byrow = TRUE))
    
    # 1. 预测值 vs 实际值（测试集）
    plot(result$test_data$sample_loss_rate, result$test_pred,
         xlab = "实际值", ylab = "预测值",
         main = sprintf("预测值 vs 实际值（测试集）\nR²=%.3f", result$test_r2),
         pch = 20, col = rgb(0, 0, 0.8, 0.3))
    abline(0, 1, col = "red", lty = 2, lwd = 2)
    
    # 2. 残差分布（测试集）
    test_residuals <- result$test_data$sample_loss_rate - result$test_pred
    hist(test_residuals, breaks = 50, 
         main = "残差分布（测试集）",
         xlab = "残差", col = "lightblue", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
    
    # 3. 残差Q-Q图（测试集）
    qqnorm(test_residuals, main = "残差Q-Q图（测试集）")
    qqline(test_residuals, col = "red", lwd = 2)
    
    # 4. Permutation重要性（降序）
    imp_data <- result$importance
    # 按重要性降序排序
    imp_data_sorted <- imp_data[order(imp_data$Importance, decreasing = TRUE), ]
    barplot(imp_data_sorted$Importance, names.arg = imp_data_sorted$Variable,
            main = "Permutation重要性", xlab = "重要性",
            col = "steelblue", horiz = TRUE, las = 1)
    
    # 5. SHAP重要性条形图（如果有）
    if (!is.null(result$shap_result)) {
      tryCatch({
        # 手动绘制SHAP重要性条形图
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
        # 使用shapviz的sv_plot绘制标准蜂群图
        # sv_plot会根据特征值自动着色（高值=红，低值=蓝）
        sv_plot(result$shap_result)
        title("SHAP Beeswarm Plot", line = 0.5)
      }, error = function(e) {
        # 如果sv_plot失败，尝试手动绘制标准版
        tryCatch({
          shap_values <- result$shap_result$S
          X_data <- result$shap_result$X
          
          # 获取特征重要性排序
          shap_imp <- colMeans(abs(shap_values))
          shap_imp_sorted <- sort(shap_imp, decreasing = TRUE)
          top_vars <- names(shap_imp_sorted)[1:min(10, length(shap_imp_sorted))]
          
          # 标准版蜂群图（根据特征值着色）
          n_vars <- length(top_vars)
          plot(0, 0, type = "n", xlim = range(shap_values[, top_vars]), ylim = c(0.5, n_vars + 0.5),
               xlab = "SHAP值（对模型输出的影响）", ylab = "",
               main = "SHAP Beeswarm Plot", yaxt = "n")
          axis(2, at = 1:n_vars, labels = top_vars, las = 1)
          
          for (i in 1:n_vars) {
            var <- top_vars[i]
            shap_vals <- shap_values[, var]
            feature_vals <- X_data[[var]]
            
            # 添加抖动
            y_jitter <- i + runif(length(shap_vals), -0.3, 0.3)
            
            # 根据特征值着色（标准版：高值=红，低值=蓝）
            if (is.numeric(feature_vals)) {
              # 数值型特征：使用颜色渐变（蓝到红）
              feature_normalized <- (feature_vals - min(feature_vals, na.rm = TRUE)) / 
                                    (max(feature_vals, na.rm = TRUE) - min(feature_vals, na.rm = TRUE) + 1e-10)
              colors <- rgb(feature_normalized, 0, 1 - feature_normalized)  # 蓝到红渐变
            } else {
              # 分类型特征：转换为数值后使用渐变
              # 将因子转换为整数（1, 2, 3, ...）
              feature_as_num <- as.numeric(as.factor(feature_vals))
              feature_normalized <- (feature_as_num - min(feature_as_num)) / 
                                    (max(feature_as_num) - min(feature_as_num) + 1e-10)
              colors <- rgb(feature_normalized, 0, 1 - feature_normalized)  # 同样使用蓝到红渐变
            }
            
            points(shap_vals, y_jitter, col = colors, pch = 20, cex = 0.6)
          }
          abline(v = 0, col = "gray", lty = 2)
          
          # 添加颜色条说明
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
    cat(sprintf("  %s_ranger_完整评估报告.png 已保存\n", name))
  }
  
  cat("\n所有图片绘制完成!\n")
}

# ==================== 主函数 ====================

main <- function() {
  cat("开始样本量损失率建模分析（ranger版本）...\n\n")
  
  # 检查数据
  if (!check_data_existence()) {
    return(NULL)
  }
  
  # 使用psm_all_data_split，分离训练集和测试集
  data <- psm_all_data_split
  train_data <- data[data$dataset_type == "训练集", ]
  test_data <- data[data$dataset_type == "测试集", ]
  
  cat(sprintf("数据划分情况:\n"))
  cat(sprintf("  总样本量: %d\n", nrow(data)))
  cat(sprintf("  训练集: %d (%.1f%%)\n", nrow(train_data), 100 * nrow(train_data) / nrow(data)))
  cat(sprintf("  测试集: %d (%.1f%%)\n", nrow(test_data), 100 * nrow(test_data) / nrow(data)))
  cat("\n")
  
  # 构建随机森林模型
  rf_results <- build_ranger_models(train_data, test_data)
  
  # 绘制结果图
  plot_ranger_results(rf_results)
  
  # 保存结果到全局环境
  assign("ranger_model_results", rf_results, envir = .GlobalEnv)
  cat("\nranger模型结果已保存到 ranger_model_results\n")
  
  # 输出完成信息
  cat("\n========================================\n")
  cat("分析完成!\n")
  cat("========================================\n")
  cat(sprintf("结果图片保存在: %s\n", output_dir))
  cat(sprintf("日志文件保存在: %s\n", log_file))
  
  # 关闭日志
  sink()
  close(log_con)
  
  return(rf_results)
}

# 运行主函数
main()
