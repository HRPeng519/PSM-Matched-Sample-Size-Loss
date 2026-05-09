# 分析预测性能与样本量损失率关系
# 功能：对psm_all_data中的四个预测性能指标和样本量损失率进行六数概括，并绘制合并散点图

# ==================== 性能优化设置 ====================
# 设置详细输出模式（FALSE = 减少日志输出，加速运行）
VERBOSE_OUTPUT <- FALSE

# 辅助函数：条件输出
verbose_cat <- function(...) {
  if (VERBOSE_OUTPUT) {
    cat(...)
  }
}

# ==================== 模型参数汇总表（全局变量，供05/06/07文件共用）====================
# 初始化模型参数汇总表
# 每次运行都重新创建，清空旧数据
if (exists("model_comparison_table")) {
  cat("检测到已存在的表格，重新创建以清空旧数据...\n")
} else {
  cat("创建新的模型参数汇总表...\n")
}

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
cat("已创建全局模型参数汇总表: model_comparison_table\n")

# 添加模型参数到汇总表的函数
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
                     model_comparison_table$Predictor == Predictor)
    if (length(dup_idx) > 0) {
      # 替换已有记录
      model_comparison_table[dup_idx[1], ] <<- new_row
      cat(sprintf("已更新模型到汇总表: %s - %s\n", Model_Type, Predictor))
    } else {
      # 添加新记录
      model_comparison_table <<- rbind(model_comparison_table, new_row)
      cat(sprintf("已添加模型到汇总表: %s - %s\n", Model_Type, Predictor))
    }
  } else {
    # 添加到全局表
    model_comparison_table <<- rbind(model_comparison_table, new_row)
    cat(sprintf("已添加模型到汇总表: %s - %s\n", Model_Type, Predictor))
  }

  return(model_comparison_table)
}

# 保存汇总表到文件的函数（仅打印，不保存文件）
save_model_comparison_table <- function(output_dir) {
  if (exists("model_comparison_table") && nrow(model_comparison_table) > 0) {
    # 仅打印汇总表，不保存文件
    cat("\n========================================\n")
    cat("当前模型参数汇总表\n")
    cat("========================================\n")
    print(model_comparison_table, row.names = FALSE)
    
    return(TRUE)
  } else {
    cat("警告：模型参数汇总表为空\n")
    return(FALSE)
  }
}

# 设置输出目录
output_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/画图"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("创建输出目录:", output_dir, "\n")
}

# 设置日志文件路径
log_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/程序"
log_file <- file.path(log_dir, paste0("运行日志_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))

# 重定向输出到日志文件（同时显示在控制台和保存到文件）
log_con <- file(log_file, open = "wt")
sink(log_con, split = TRUE)  # split=TRUE表示同时输出到控制台和文件
cat("========================================\n")
cat("程序运行日志\n")
cat("开始时间:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("========================================\n\n")

# 安装并加载必要的包
install_if_missing <- function(packages) {
  for (pkg in packages) {
    if (!require(pkg, character.only = TRUE)) {
      install.packages(pkg, repos = "https://cran.r-project.org")
      library(pkg, character.only = TRUE)
    }
  }
}

# 需要的包
required_packages <- c("ggplot2", "dplyr", "gridExtra", "corrplot")
install_if_missing(required_packages)

# 检查数据是否存在并提取训练集
check_data_existence <- function() {
  data_exists <- exists("psm_all_data_split")

  cat("========================================\n")
  cat("检查数据存在性\n")
  cat("========================================\n")
  cat(sprintf("psm_all_data_split 存在: %s\n", ifelse(data_exists, "是", "否")))
  cat("\n")

  if (!data_exists) {
    cat("错误：psm_all_data_split 不存在！\n")
    cat("请先运行05数据分层划分程序\n")
    return(FALSE)
  }

  # 提取训练集
  train_data <<- psm_all_data_split[psm_all_data_split$dataset_type == "训练集", ]
  test_data <<- psm_all_data_split[psm_all_data_split$dataset_type == "测试集", ]

  cat(sprintf("训练集样本量: %d (%.2f%%)\n", nrow(train_data), nrow(train_data)/nrow(psm_all_data_split)*100))
  cat(sprintf("测试集样本量: %d (%.2f%%)\n", nrow(test_data), nrow(test_data)/nrow(psm_all_data_split)*100))
  cat("\n注意：所有分析仅在训练集上进行，避免数据泄露\n")

  return(TRUE)
}

# 六数概括分析
six_number_summary <- function(data) {
  cat("========================================\n")
  cat("六数概括分析\n")
  cat("========================================\n")

  # 定义五个指标
  indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index", "sample_loss_rate")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数", "样本量损失率")

  # 存储结果
  summary_results <- data.frame()

  for (i in 1:length(indicators)) {
    indicator <- indicators[i]
    name <- indicator_names[i]

    if (indicator %in% colnames(data)) {
      # 计算六数概括
      min_val <- min(data[[indicator]], na.rm = TRUE)
      q1 <- quantile(data[[indicator]], 0.25, na.rm = TRUE)
      median_val <- median(data[[indicator]], na.rm = TRUE)
      mean_val <- mean(data[[indicator]], na.rm = TRUE)
      q3 <- quantile(data[[indicator]], 0.75, na.rm = TRUE)
      max_val <- max(data[[indicator]], na.rm = TRUE)

      # 输出结果
      cat(sprintf("\n%s:\n", name))
      cat(sprintf("  最小值: %.4f\n", min_val))
      cat(sprintf("  第一四分位数(Q1): %.4f\n", q1))
      cat(sprintf("  中位数: %.4f\n", median_val))
      cat(sprintf("  均值: %.4f\n", mean_val))
      cat(sprintf("  第三四分位数(Q3): %.4f\n", q3))
      cat(sprintf("  最大值: %.4f\n", max_val))

      # 添加到结果表
      summary_results <- rbind(summary_results, data.frame(
        指标 = name,
        最小值 = min_val,
        Q1 = q1,
        中位数 = median_val,
        均值 = mean_val,
        Q3 = q3,
        最大值 = max_val
      ))
    } else {
      cat(sprintf("\n警告：%s 列不存在\n", indicator))
    }
  }

  cat("\n")
  return(summary_results)
}

# 绘制合并散点图（优化版本）
plot_combined_scatter <- function(data) {
  cat("========================================\n")
  cat("绘制散点图\n")
  cat("========================================\n")

  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")

  # 创建散点图列表（仅用于合并，不返回）
  plot_list <- list()
  valid_count <- 0

  # 数据采样（如果数据量过大）
  n_rows <- nrow(data)
  if (n_rows > 5000) {
    set.seed(123)
    data_sample <- data[sample(n_rows, 5000), ]
    cat(sprintf("数据量较大(%d行)，使用采样(5000行)加速绘图\n", n_rows))
  } else {
    data_sample <- data
  }

  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]

    if (indicator %in% colnames(data) && "sample_loss_rate" %in% colnames(data)) {
      valid_count <- valid_count + 1

      # 计算相关系数（使用完整数据）
      corr <- cor(data[[indicator]], data$sample_loss_rate, use = "complete.obs")
      cat(sprintf("%s 与样本量损失率的相关系数: %.4f\n", name, corr))

      # 创建散点图 - 使用采样数据加速
      p <- ggplot(data_sample, aes(x = .data[["sample_loss_rate"]], y = .data[[indicator]])) +
        geom_point(alpha = 0.5, size = 1.5, color = "steelblue", shape = 16) +
        geom_smooth(method = "lm", color = "red", se = FALSE, linewidth = 1) +
        labs(
          title = paste(name, "vs 样本量损失率"),
          x = "样本量损失率 (%)",
          y = name
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
          axis.title = element_text(size = 10),
          axis.text = element_text(size = 8),
          panel.grid.minor = element_blank()
        )

      plot_list[[valid_count]] <- p
    } else {
      cat(sprintf("警告：%s 列不存在，跳过该图\n", name))
    }
  }

  # 合并四张图到一张并保存
  if (length(plot_list) > 0) {
    # 使用更高效的布局方式
    combined_plot <- grid.arrange(grobs = plot_list, ncol = 2, nrow = 2,
                                  top = "预测性能指标与样本量损失率关系",
                                  padding = unit(5, "mm"))

    # 保存图片
    output_file <- file.path(output_dir, "01_预测性能指标与样本量损失率散点图汇总.png")
    ggsave(output_file, combined_plot, width = 12, height = 10, dpi = 150)
    cat("\n图片已保存:", output_file, "\n")
  } else {
    cat("\n警告：没有有效的图表可以合并\n")
  }

  cat("\n")
  # return(plot_list)  # 不再返回图片列表
}

# 相关性分析汇总表
correlation_summary <- function(data) {
  cat("========================================\n")
  cat("相关性分析汇总\n")
  cat("========================================\n")

  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")

  # 存储相关性结果
  correlation_results <- data.frame()

  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]

    if (indicator %in% colnames(data) && "sample_loss_rate" %in% colnames(data)) {
      # 计算相关系数
      corr_test <- cor.test(data[[indicator]], data$sample_loss_rate, use = "complete.obs")

      # 提取结果
      correlation <- corr_test$estimate
      p_value <- corr_test$p.value

      # 判断显著性
      significance <- ifelse(p_value < 0.001, "***",
                            ifelse(p_value < 0.01, "**",
                                   ifelse(p_value < 0.05, "*", "ns")))

      # 输出结果
      cat(sprintf("\n%s 与样本量损失率:\n", name))
      cat(sprintf("  相关系数: %.4f\n", correlation))
      cat(sprintf("  p值: %.4e\n", p_value))
      cat(sprintf("  显著性: %s\n", significance))

      # 添加到结果表
      correlation_results <- rbind(correlation_results, data.frame(
        预测性能指标 = name,
        相关系数 = round(correlation, 4),
        p值 = format(p_value, scientific = TRUE, digits = 4),
        显著性 = significance
      ))
    } else {
      cat(sprintf("\n警告：%s 列不存在，跳过相关性分析\n", indicator))
    }
  }

  # 添加显著性说明
  cat("\n显著性标注: *** p<0.001, ** p<0.01, * p<0.05, ns 不显著\n")
  cat("\n")

  return(correlation_results)
}

# 5折交叉验证函数
# 修正：使用全局训练集均值作为R²计算基准
cross_validation_lm <- function(formula, data, k = 5, seed = 123) {
  set.seed(seed)
  n <- nrow(data)
  
  # 计算全局训练集均值（作为所有R²计算的基准）
  global_train_mean <- mean(data$sample_loss_rate)
  
  # 创建折索引
  folds <- sample(rep(1:k, length.out = n))
  
  # 存储每折的结果
  fold_train_r2 <- numeric(k)
  fold_val_r2 <- numeric(k)
  fold_train_rmse <- numeric(k)
  fold_val_rmse <- numeric(k)
  fold_train_mae <- numeric(k)
  fold_val_mae <- numeric(k)
  
  cat(sprintf("\n执行%d折交叉验证...\n", k))
  cat(sprintf("  全局训练集均值: %.4f\n", global_train_mean))
  
  for (i in 1:k) {
    # 划分训练集和验证集（当前折）
    val_idx <- which(folds == i)
    fold_train_idx <- which(folds != i)
    
    fold_train_data <- data[fold_train_idx, ]
    fold_val_data <- data[val_idx, ]
    
    # 训练模型
    model <- lm(formula, data = fold_train_data)
    
    # 训练集预测（当前折的训练部分）
    fold_train_pred <- predict(model, fold_train_data)
    fold_train_actual <- fold_train_data$sample_loss_rate
    
    # 验证集预测（当前折的验证部分）
    fold_val_pred <- predict(model, fold_val_data)
    fold_val_actual <- fold_val_data$sample_loss_rate
    
    # 计算训练集指标（使用全局训练集均值作为R²基准）
    fold_train_r2[i] <- 1 - sum((fold_train_actual - fold_train_pred)^2) / sum((fold_train_actual - global_train_mean)^2)
    fold_train_rmse[i] <- sqrt(mean((fold_train_actual - fold_train_pred)^2))
    fold_train_mae[i] <- mean(abs(fold_train_actual - fold_train_pred))
    
    # 计算验证集指标（使用全局训练集均值作为R²基准）
    fold_val_r2[i] <- 1 - sum((fold_val_actual - fold_val_pred)^2) / sum((fold_val_actual - global_train_mean)^2)
    fold_val_rmse[i] <- sqrt(mean((fold_val_actual - fold_val_pred)^2))
    fold_val_mae[i] <- mean(abs(fold_val_actual - fold_val_pred))
  }
  
  # 计算平均指标
  cv_results <- list(
    Train_R2 = mean(fold_train_r2),
    Val_R2 = mean(fold_val_r2),
    Train_RMSE = mean(fold_train_rmse),
    Val_RMSE = mean(fold_val_rmse),
    Train_MAE = mean(fold_train_mae),
    Val_MAE = mean(fold_val_mae),
    CV_R2 = mean(fold_val_r2)  # CV R2就是验证集R2的平均
  )
  
  cat(sprintf("  训练集R²: %.4f (±%.4f)\n", cv_results$Train_R2, sd(fold_train_r2)))
  cat(sprintf("  验证集R²: %.4f (±%.4f)\n", cv_results$Val_R2, sd(fold_val_r2)))
  cat(sprintf("  CV R²: %.4f\n", cv_results$CV_R2))
  
  return(cv_results)
}

# 回归分析函数（带5折交叉验证 + 独立测试集评估）
regression_analysis <- function(data) {
  cat("========================================\n")
  cat("回归分析（训练集5折CV + 独立测试集评估）\n")
  cat("========================================\n")

  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")

  # 定义其他因素（移除matching_method，因为与ratio_type完全共线）
  other_factors <- c("distance_method", "noise_level", "sample_size", "structure", "ratio_type", "source")
  cat("注意：已移除 matching_method（与ratio_type完全共线）\n")

  # 设置ratio_type的参考组为"1:1匹配"
  if ("ratio_type" %in% colnames(data)) {
    data$ratio_type <- factor(data$ratio_type, levels = c("1:1匹配", "完全匹配", "最大比例匹配"))
    cat("已将 ratio_type 的参考组设置为: 1:1匹配\n")
    cat("ratio_type 水平顺序:", paste(levels(data$ratio_type), collapse = ", "), "\n")
  }

  # 存储所有回归结果
  all_regression_results <- list()

  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]

    if (!(indicator %in% colnames(data))) {
      cat(sprintf("\n警告：%s 列不存在，跳过回归分析\n", name))
      next
    }

    cat(sprintf("\n========================================\n"))
    cat(sprintf("%s 的回归分析\n", name))
    cat(sprintf("========================================\n"))

    # 存储当前指标的回归结果
    indicator_results <- list()

    # 多元线性回归（样本量损失率 ~ 预测性能指标 + 其他因素）
    cat(sprintf("\n多元线性回归（样本量损失率 ~ %s + 其他因素）\n", name))

    # 检查其他因素是否存在
    available_factors <- other_factors[other_factors %in% colnames(data)]
    if (length(available_factors) > 0) {
      formula <- as.formula(paste("sample_loss_rate ~", indicator, "+", paste(available_factors, collapse = " + ")))
      
      # 在完整训练集上训练最终模型
      model <- lm(formula, data = data)
      print(summary(model))
      indicator_results[["model"]] <- model

      # 输出控制其他因素后的净效应
      cat(sprintf("\n控制其他因素后，%s 对样本量损失率的影响：\n", name))
      coef_summary <- summary(model)$coefficients
      if (indicator %in% rownames(coef_summary)) {
        cat(sprintf("  回归系数: %.4f\n", coef_summary[indicator, "Estimate"]))
        cat(sprintf("  标准误: %.4f\n", coef_summary[indicator, "Std. Error"]))
        cat(sprintf("  t值: %.4f\n", coef_summary[indicator, "t value"]))
        cat(sprintf("  p值: %.4e\n", coef_summary[indicator, "Pr(>|t|)"]))
      }
      
      # 计算全局训练集均值（作为所有R²计算的基准）
      global_train_mean <- mean(data$sample_loss_rate)
      
      # 执行5折交叉验证
      cat(sprintf("\n%s 的5折交叉验证结果：\n", name))
      cv_results <- cross_validation_lm(formula, data, k = 5, seed = 123)
      
      # 计算完整训练集的拟合结果（使用全局均值作为R²基准）
      model_summary <- summary(model)
      n_train <- nrow(data)
      p <- length(coef(model)) - 1
      
      # 在完整训练集上进行预测
      final_train_pred <- predict(model, data)
      final_train_actual <- data$sample_loss_rate
      
      # 计算最终训练集指标（使用全局训练集均值作为R²基准）
      final_train_r2 <- 1 - sum((final_train_actual - final_train_pred)^2) / sum((final_train_actual - global_train_mean)^2)
      final_train_adj_r2 <- 1 - (1 - final_train_r2) * (n_train - 1) / (n_train - p - 1)
      final_train_rmse <- sqrt(mean((final_train_actual - final_train_pred)^2))
      final_train_mae <- mean(abs(final_train_actual - final_train_pred))
      
      # 在独立测试集上进行最终评估
      cat(sprintf("\n%s 的独立测试集评估：\n", name))
      test_pred <- predict(model, test_data)
      test_actual <- test_data$sample_loss_rate
      
      # 计算测试集指标（使用训练集均值作为R²基准）
      n_test <- nrow(test_data)
      test_r2 <- 1 - sum((test_actual - test_pred)^2) / sum((test_actual - global_train_mean)^2)
      test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
      test_rmse <- sqrt(mean((test_actual - test_pred)^2))
      test_mae <- mean(abs(test_actual - test_pred))
      
      cat(sprintf("  测试集R²: %.4f\n", test_r2))
      cat(sprintf("  测试集调整R²: %.4f\n", test_adj_r2))
      cat(sprintf("  测试集RMSE: %.4f\n", test_rmse))
      cat(sprintf("  测试集MAE: %.4f\n", test_mae))
      
      # 计算过拟合度（最终训练集R² - 测试集R²）
      overfitting_degree <- final_train_r2 - test_r2
      cat(sprintf("  过拟合度: %.4f\n", overfitting_degree))
      
      # 输出性能指标汇总
      cat(sprintf("\n模型性能指标汇总:\n"))
      cat(sprintf("  最终训练集R²: %.4f\n", final_train_r2))
      cat(sprintf("  最终训练集调整R²: %.4f\n", final_train_adj_r2))
      cat(sprintf("  CV验证集R²: %.4f\n", cv_results$CV_R2))
      cat(sprintf("  独立测试集R²: %.4f\n", test_r2))
      cat(sprintf("  独立测试集调整R²: %.4f\n", test_adj_r2))
      cat(sprintf("  最终训练集RMSE: %.4f\n", final_train_rmse))
      cat(sprintf("  独立测试集RMSE: %.4f\n", test_rmse))
      cat(sprintf("  最终训练集MAE: %.4f\n", final_train_mae))
      cat(sprintf("  独立测试集MAE: %.4f\n", test_mae))
      
      # 添加到汇总表（包含测试集指标）
      add_model_to_comparison(
        Model_Type = "Multiple_Linear_Regression",
        Predictor = name,
        Sample_Condition = "Train_Test",
        Train_R2 = final_train_r2,
        Test_R2 = test_r2,
        Train_AdjR2 = final_train_adj_r2,
        Test_AdjR2 = test_adj_r2,
        Train_RMSE = final_train_rmse,
        Test_RMSE = test_rmse,
        Train_MAE = final_train_mae,
        Test_MAE = test_mae,
        Overfitting_Degree = overfitting_degree,
        CV_R2 = cv_results$CV_R2,
        OOB_R2 = NA
      )
    } else {
      cat("警告：其他因素列不存在，跳过多元回归\n")
    }

    # 保存当前指标的结果
    all_regression_results[[indicator]] <- indicator_results
  }

  cat("\n========================================\n")
  cat("回归分析完成\n")
  cat("========================================\n")

  return(all_regression_results)
}

# 绘制五个变量的分布图
plot_distribution <- function(data) {
  cat("========================================\n")
  cat("绘制变量分布图\n")
  cat("========================================\n")

  # 定义五个指标
  indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index", "sample_loss_rate")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数", "样本量损失率")

  # 创建分布图列表（仅用于合并，不返回）
  dist_plot_list <- list()
  valid_count <- 0

  # 数据采样（如果数据量过大）
  n_rows <- nrow(data)
  if (n_rows > 5000) {
    set.seed(123)
    data_sample <- data[sample(n_rows, 5000), ]
  } else {
    data_sample <- data
  }

  for (i in 1:length(indicators)) {
    indicator <- indicators[i]
    name <- indicator_names[i]

    if (indicator %in% colnames(data)) {
      valid_count <- valid_count + 1

      # 创建密度图
      p <- ggplot(data_sample, aes(x = .data[[indicator]])) +
        geom_density(fill = "steelblue", alpha = 0.5, color = "darkblue") +
        geom_vline(aes(xintercept = mean(.data[[indicator]], na.rm = TRUE)),
                   color = "red", linetype = "dashed", linewidth = 1) +
        labs(
          title = paste(name, "分布"),
          x = name,
          y = "密度"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
          axis.title = element_text(size = 10),
          axis.text = element_text(size = 8),
          panel.grid.minor = element_blank()
        )

      dist_plot_list[[valid_count]] <- p
      cat(sprintf("%s 分布图已生成\n", name))
    } else {
      cat(sprintf("警告：%s 列不存在，跳过该分布图\n", name))
    }
  }

  # 合并五张图到一张（3行2列，最后一个位置留空）并保存
  if (length(dist_plot_list) > 0) {
    # 如果只有5个图，添加一个空图占位
    if (length(dist_plot_list) == 5) {
      dist_plot_list[[6]] <- ggplot() + theme_void()
    }

    combined_dist_plot <- grid.arrange(grobs = dist_plot_list, ncol = 2, nrow = 3,
                                       top = "五个变量的分布图",
                                       padding = unit(5, "mm"))

    # 保存图片
    output_file <- file.path(output_dir, "02_五个变量分布图汇总.png")
    ggsave(output_file, combined_dist_plot, width = 12, height = 15, dpi = 150)
    cat("\n分布图已保存:", output_file, "\n")
  } else {
    cat("\n警告：没有有效的分布图可以合并\n")
  }

  cat("\n")
  # return(dist_plot_list)  # 不再返回图片列表
}

# 分组分析函数
group_analysis <- function(data) {
  cat("========================================\n")
  cat("分组分析\n")
  cat("========================================\n")

  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")

  # 定义分组因素
  grouping_factors <- list(
    list(name = "distance_method", label = "评分计算方法"),
    list(name = "noise_level", label = "噪声比例"),
    list(name = "structure", label = "混杂结构"),
    list(name = "sample_size", label = "样本数量"),
    list(name = "ratio_type", label = "匹配比例类型"),
    list(name = "source", label = "数据来源")
  )

  # 存储所有分组分析结果
  all_group_results <- list()
  all_group_plots <- list()

  # 对每个分组因素进行分析
  for (factor_info in grouping_factors) {
    factor_name <- factor_info$name
    factor_label <- factor_info$label

    if (!(factor_name %in% colnames(data))) {
      cat(sprintf("\n警告：%s 列不存在，跳过分组分析\n", factor_label))
      next
    }

    cat(sprintf("\n========================================\n"))
    cat(sprintf("按%s分组分析\n", factor_label))
    cat(sprintf("========================================\n"))

    # 1. 绘制分组箱线图（一列五行布局）
    cat(sprintf("\n绘制%s分组箱线图...\n", factor_label))

    # 创建5张箱线图（4个指标 + 1个样本量损失率）
    factor_plots <- list()

    # 4个预测性能指标的箱线图
    for (i in 1:length(performance_indicators)) {
      indicator <- performance_indicators[i]
      name <- indicator_names[i]

      if (indicator %in% colnames(data)) {
        p_indicator <- ggplot(data, aes_string(x = factor_name, y = indicator, fill = factor_name)) +
          geom_boxplot(alpha = 0.7) +
          labs(
            title = paste(name, "按", factor_label, "分组"),
            x = factor_label,
            y = name
          ) +
          theme_minimal() +
          theme(
            plot.title = element_text(hjust = 0.5, size = 10),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none"
          )

        factor_plots[[indicator]] <- p_indicator
      }
    }

    # 样本量损失率箱线图（放在最后）
    p_loss <- ggplot(data, aes_string(x = factor_name, y = "sample_loss_rate", fill = factor_name)) +
      geom_boxplot(alpha = 0.7) +
      labs(
        title = paste("样本量损失率 按", factor_label, "分组"),
        x = factor_label,
        y = "样本量损失率 (%)"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, size = 10),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none"
      )

    factor_plots[["sample_loss_rate"]] <- p_loss

    # 合并该因素的所有箱线图（一列五行）并保存
    if (length(factor_plots) > 0) {
      combined_factor_plot <- grid.arrange(grobs = factor_plots, ncol = 1,
                                           top = paste(factor_label, "分组箱线图汇总"),
                                           padding = unit(3, "mm"))

      # 保存分组箱线图
      output_file <- file.path(output_dir, sprintf("03_%s分组箱线图汇总.png", factor_label))
      ggsave(output_file, combined_factor_plot, width = 10, height = 20, dpi = 150)
      cat(sprintf("%s分组箱线图已保存: %s\n", factor_label, output_file))

      # all_group_plots[[factor_name]] <- factor_plots  # 不再保存图片列表
    }

    # 2. 对每个指标进行详细分组分析
    factor_results <- list()

    for (i in 1:length(performance_indicators)) {
      indicator <- performance_indicators[i]
      name <- indicator_names[i]

      if (!(indicator %in% colnames(data))) next

      cat(sprintf("\n--- %s 在%s分组下的分析 ---\n", name, factor_label))

      # 计算各组统计量（使用基础R加速）
      factor_levels <- unique(data[[factor_name]])
      group_stats_list <- list()
      
      for (level_idx in seq_along(factor_levels)) {
        level <- factor_levels[level_idx]
        subset_data <- data[data[[factor_name]] == level, ]
        
        group_stats_list[[level_idx]] <- data.frame(
          factor_level = level,
          mean_indicator = mean(subset_data[[indicator]], na.rm = TRUE),
          mean_loss = mean(subset_data$sample_loss_rate, na.rm = TRUE),
          correlation = cor(subset_data[[indicator]], subset_data$sample_loss_rate, use = "complete.obs"),
          count = nrow(subset_data)
        )
      }
      
      group_stats <- do.call(rbind, group_stats_list)
      colnames(group_stats)[1] <- factor_label
      cat(sprintf("\n%s分组统计：\n", factor_label))
      print(group_stats)

      # 斜率同质性检验
      cat(sprintf("\n斜率同质性检验（%s与%s的交互作用）：\n", factor_label, name))
      interaction_p_value <- NA

      tryCatch({
        interaction_formula <- as.formula(paste("sample_loss_rate ~", indicator, "*", factor_name))
        interaction_model <- lm(interaction_formula, data = data)
        interaction_anova <- anova(interaction_model)
        print(interaction_anova)

        # 提取交互项的p值
        for (row_idx in 1:nrow(interaction_anova)) {
          row_name <- rownames(interaction_anova)[row_idx]
          if (grepl(paste0(indicator, ":"), row_name) || grepl(paste0(":", indicator), row_name)) {
            interaction_p_value <- interaction_anova[row_idx, "Pr(>F)"]
            break
          }
        }
      }, error = function(e) {
        cat(sprintf("斜率同质性检验错误：%s\n", e$message))
      })

      # 根据交互作用结果选择分析方法
      tryCatch({
        if (!is.na(interaction_p_value)) {
          if (interaction_p_value < 0.05) {
            cat(sprintf("\n发现显著交互作用（p = %.4f），使用含交互项的多元线性回归\n", interaction_p_value))
            regression_formula <- as.formula(paste("sample_loss_rate ~", indicator, "*", factor_name))
            regression_model <- lm(regression_formula, data = data)
            cat("多元线性回归结果（含交互项）：\n")
            print(summary(regression_model))

            factor_results[[indicator]] <- list(
              group_stats = group_stats,
              interaction_p = interaction_p_value,
              model_type = "interaction",
              model = regression_model
            )
          } else {
            cat(sprintf("\n无显著交互作用（p = %.4f），使用协方差分析（ANCOVA）\n", interaction_p_value))
            ancova_formula <- as.formula(paste("sample_loss_rate ~", indicator, "+", factor_name))
            ancova_model <- lm(ancova_formula, data = data)
            cat("协方差分析结果：\n")
            print(summary(ancova_model))

            factor_results[[indicator]] <- list(
              group_stats = group_stats,
              interaction_p = interaction_p_value,
              model_type = "ancova",
              model = ancova_model
            )
          }
        } else {
          cat("\n无法进行交互作用检验，使用基本回归分析\n")
          basic_formula <- as.formula(paste("sample_loss_rate ~", indicator, "+", factor_name))
          basic_model <- lm(basic_formula, data = data)
          print(summary(basic_model))

          factor_results[[indicator]] <- list(
            group_stats = group_stats,
            interaction_p = NA,
            model_type = "basic",
            model = basic_model
          )
        }
      }, error = function(e) {
        cat(sprintf("回归分析错误：%s\n", e$message))
      })
    }

    all_group_results[[factor_name]] <- factor_results
  }

  # 3. 绘制预测性能与其他因素的交互效应图
  cat("\n========================================\n")
  cat("绘制预测性能与其他因素的交互效应图\n")
  cat("========================================\n")
  plot_performance_interactions(data, grouping_factors, performance_indicators, indicator_names)

  cat("\n========================================\n")
  cat("分组分析完成\n")
  cat("========================================\n")

  return(all_group_results)  # 只返回结果，不返回图片列表
}

# 绘制预测性能与其他因素的交互效应图
# 每个预测性能指标生成一张汇总图，共4张图
plot_performance_interactions <- function(data, grouping_factors, performance_indicators, indicator_names) {
  cat("\n绘制预测性能指标与其他因素的交互效应图...\n")
  
  # 数据采样加速（如果数据量过大）
  n_rows <- nrow(data)
  if (n_rows > 10000) {
    set.seed(123)
    data_sample <- data[sample(n_rows, 10000), ]
    cat(sprintf("  数据量较大(%d行)，使用采样(10000行)加速绘图\n", n_rows))
  } else {
    data_sample <- data
  }
  
  # 对每个预测性能指标，生成一张汇总图
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    ind_name <- indicator_names[i]
    
    if (!(indicator %in% colnames(data))) next
    if (!is.numeric(data[[indicator]])) next
    
    cat(sprintf("\n  生成 %s 的交互效应汇总图...\n", ind_name))
    
    # 收集该预测性能指标与所有因素的交互图
    indicator_plots <- list()
    plot_count <- 0
    
    # 对每个分组因素
    for (factor_info in grouping_factors) {
      factor_name <- factor_info$name
      factor_label <- factor_info$label
      
      if (!(factor_name %in% colnames(data))) next
      
      # 创建交互效应图：使用采样数据加速
      p <- ggplot(data_sample, aes_string(x = indicator, y = "sample_loss_rate", color = factor_name)) +
        geom_point(alpha = 0.3, size = 0.8) +
        geom_smooth(method = "lm", se = FALSE, aes_string(fill = factor_name), alpha = 0.2) +
        labs(
          title = factor_label,
          x = ind_name,
          y = "样本量损失率 (%)",
          color = factor_label,
          fill = factor_label
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(hjust = 0.5, size = 9, face = "bold"),
          axis.title = element_text(size = 8),
          axis.text = element_text(size = 7),
          legend.position = "right",
          legend.title = element_text(size = 7),
          legend.text = element_text(size = 6)
        )
      
      plot_count <- plot_count + 1
      indicator_plots[[plot_count]] <- p
    }
    
    # 将该预测性能指标的所有交互图汇总到一张图
    if (length(indicator_plots) > 0) {
      # 计算布局：每行3个图
      n_plots <- length(indicator_plots)
      n_rows <- ceiling(n_plots / 3)
      
      # 创建汇总图
      combined_plot <- grid.arrange(grobs = indicator_plots, ncol = 3, nrow = n_rows,
                                    top = paste(ind_name, "与其他因素的交互效应"),
                                    padding = unit(3, "mm"))
      
      # 保存该预测性能指标的汇总图
      output_file <- file.path(output_dir, sprintf("04_%s_交互效应汇总图.png", indicator))
      ggsave(output_file, combined_plot, width = 15, height = 5 * n_rows, dpi = 150)
      cat(sprintf("  已保存: %s\n", output_file))
    }
  }
  
  cat("\n所有预测性能指标的交互效应图已生成（共4张）\n")
}

# 相关系数矩阵分析函数
# 探索其他因素之间的交互效应
explore_factor_interactions <- function(data) {
  cat("========================================\n")
  cat("探索其他因素之间的交互效应\n")
  cat("========================================\n")
  
  # 定义其他因素
  other_factors <- c("distance_method", "noise_level", "sample_size", "structure", "ratio_type", "source")
  factor_labels <- c("评分方法", "噪声水平", "样本量", "混杂结构", "匹配比例", "数据来源")
  names(factor_labels) <- other_factors
  
  # 存储所有交互效应结果
  all_interactions <- list()
  
  # 对每对因素进行交互效应分析
  cat("\n对每对因素进行交互效应分析（以样本量损失率为结局变量）：\n")
  cat("----------------------------------------------------------------\n")
  
  for (i in 1:(length(other_factors)-1)) {
    for (j in (i+1):length(other_factors)) {
      factor1 <- other_factors[i]
      factor2 <- other_factors[j]
      label1 <- factor_labels[factor1]
      label2 <- factor_labels[factor2]
      
      # 检查因素是否存在
      if (!(factor1 %in% colnames(data)) || !(factor2 %in% colnames(data))) {
        next
      }
      
      cat(sprintf("\n【%s × %s】\n", label1, label2))
      
      # 1. 交叉表分析
      cat(sprintf("  1. 交叉表分析：\n"))
      cross_tab <- table(data[[factor1]], data[[factor2]])
      cat(sprintf("     %s vs %s 的样本分布：\n", label1, label2))
      print(cross_tab)
      
      # 2. 卡方检验
      chi_test <- chisq.test(cross_tab)
      cat(sprintf("     卡方检验：χ² = %.2f, p = %.4f %s\n", 
                  chi_test$statistic, chi_test$p.value,
                  ifelse(chi_test$p.value < 0.05, "***", "")))
      
      # 3. 对样本量损失率的影响（交互效应检验）
      cat(sprintf("  2. 交互效应检验（样本量损失率 ~ %s * %s）：\n", label1, label2))
      
      tryCatch({
        # 主效应模型
        main_formula <- as.formula(paste("sample_loss_rate ~", factor1, "+", factor2))
        main_model <- lm(main_formula, data = data)
        main_r2 <- summary(main_model)$r.squared
        
        # 交互效应模型
        interaction_formula <- as.formula(paste("sample_loss_rate ~", factor1, "*", factor2))
        interaction_model <- lm(interaction_formula, data = data)
        interaction_r2 <- summary(interaction_model)$r.squared
        
        # ANOVA比较
        anova_result <- anova(main_model, interaction_model)
        p_value <- anova_result$`Pr(>F)`[2]
        
        cat(sprintf("     主效应模型 R² = %.4f\n", main_r2))
        cat(sprintf("     交互效应模型 R² = %.4f\n", interaction_r2))
        cat(sprintf("     R²增加 = %.4f\n", interaction_r2 - main_r2))
        cat(sprintf("     交互效应显著性：p = %.4f %s\n", 
                    p_value, ifelse(p_value < 0.05, "***", "")))
        
        # 4. 各组合下的样本量损失率均值（使用基础R加速）
        cat(sprintf("  3. 各组合下的样本量损失率均值：\n"))
        group_means <- aggregate(sample_loss_rate ~ data[[factor1]] + data[[factor2]], 
                                  data = data, 
                                  FUN = function(x) c(mean = mean(x, na.rm = TRUE), 
                                                      sd = sd(x, na.rm = TRUE), 
                                                      n = length(x)))
        colnames(group_means)[1:2] <- c(factor1, factor2)
        group_means <- do.call(data.frame, group_means)
        colnames(group_means) <- c(factor1, factor2, "mean_loss", "sd_loss", "n")
        print(group_means)
        
        # 保存结果
        all_interactions[[paste(factor1, factor2, sep = "_")]] <- list(
          factor1 = factor1,
          factor2 = factor2,
          label1 = label1,
          label2 = label2,
          cross_tab = cross_tab,
          chi_test = chi_test,
          main_r2 = main_r2,
          interaction_r2 = interaction_r2,
          r2_increase = interaction_r2 - main_r2,
          interaction_p = p_value,
          group_means = group_means,
          significant = p_value < 0.05
        )
        
      }, error = function(e) {
        cat(sprintf("     错误：%s\n", e$message))
      })
    }
  }
  
  # 汇总显著的交互效应
  cat("\n========================================\n")
  cat("交互效应汇总\n")
  cat("========================================\n")
  
  significant_interactions <- list()
  for (key in names(all_interactions)) {
    if (all_interactions[[key]]$significant) {
      significant_interactions[[key]] <- all_interactions[[key]]
    }
  }
  
  cat(sprintf("\n显著的交互效应（p < 0.05）共 %d 个：\n", length(significant_interactions)))
  if (length(significant_interactions) > 0) {
    for (key in names(significant_interactions)) {
      result <- significant_interactions[[key]]
      cat(sprintf("  - %s × %s: R²增加 = %.4f, p = %.4f\n", 
                  result$label1, result$label2, result$r2_increase, result$interaction_p))
    }
  } else {
    cat("  无\n")
  }
  
  cat(sprintf("\n不显著的交互效应（p >= 0.05）共 %d 个\n", 
              length(all_interactions) - length(significant_interactions)))
  
  # 绘制显著的交互效应图
  if (length(significant_interactions) > 0) {
    cat("\n绘制显著的交互效应图...\n")
    plot_factor_interactions(significant_interactions, data)
  }
  
  return(list(
    all_interactions = all_interactions,
    significant_interactions = significant_interactions
  ))
}

# 绘制因素间交互效应图
plot_factor_interactions <- function(significant_interactions, data) {
  cat("\n========================================\n")
  cat("绘制因素间交互效应图\n")
  cat("========================================\n")
  
  plot_list <- list()
  plot_count <- 0
  
  for (key in names(significant_interactions)) {
    result <- significant_interactions[[key]]
    factor1 <- result$factor1
    factor2 <- result$factor2
    label1 <- result$label1
    label2 <- result$label2
    
    cat(sprintf("绘制 %s × %s 交互效应图...\n", label1, label2))
    
    # 创建交互效应图
    p <- ggplot(data, aes_string(x = factor1, y = "sample_loss_rate", color = factor2, group = factor2)) +
      stat_summary(fun = mean, geom = "point", size = 3, position = position_dodge(width = 0.5)) +
      stat_summary(fun = mean, geom = "line", linewidth = 1, position = position_dodge(width = 0.5)) +
      stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2, 
                   position = position_dodge(width = 0.5), alpha = 0.5) +
      labs(
        title = paste(label1, "×", label2, "交互效应"),
        subtitle = paste("R²增加 =", round(result$r2_increase, 4), 
                        ", p =", format(result$interaction_p, scientific = TRUE, digits = 3)),
        x = label1,
        y = "样本量损失率 (%)",
        color = label2
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 10),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right"
      )
    
    plot_count <- plot_count + 1
    plot_list[[plot_count]] <- p
  }
  
  # 保存所有交互效应图
  if (length(plot_list) > 0) {
    # 计算布局（每行2个）
    n_plots <- length(plot_list)
    n_rows <- ceiling(n_plots / 2)
    
    combined_plot <- grid.arrange(grobs = plot_list, ncol = 2, nrow = n_rows,
                                  top = "其他因素间显著交互效应图",
                                  padding = unit(5, "mm"))
    
    output_file <- file.path(output_dir, "05_其他因素间交互效应图.png")
    ggsave(output_file, combined_plot, width = 14, height = 6 * n_rows, dpi = 150)
    cat(sprintf("\n交互效应图已保存: %s\n", output_file))
  }
}

correlation_matrix_analysis <- function(data) {
  cat("========================================\n")
  cat("相关系数矩阵分析\n")
  cat("========================================\n")

  # 定义需要分析的变量
  # 预测性能指标
  performance_vars <- c("c_statistic", "brier_score", "f1_score", "youden_index", "sample_loss_rate")
  performance_labels <- c("C统计量", "Brier得分", "F1得分", "Youden指数", "样本量损失率")

  # 其他因素（数值型或需要编码的分类变量）
  other_factors <- c("distance_method", "noise_level", "sample_size", "structure", "ratio_type", "source")

  # 创建用于相关性分析的数据框
  corr_data <- data[, performance_vars, drop = FALSE]

  # 对分类变量进行数值编码
  for (factor in other_factors) {
    if (factor %in% colnames(data)) {
      # 将因子转换为数值编码（1, 2, 3, ...）
      corr_data[[factor]] <- as.numeric(factor(data[[factor]]))
    }
  }

  # 重命名列以便显示中文
  colnames(corr_data)[1:5] <- performance_labels

  # 计算相关系数矩阵
  corr_matrix <- cor(corr_data, use = "complete.obs")

  cat("\n相关系数矩阵:\n")
  print(round(corr_matrix, 4))

  # 保存相关系数矩阵
  assign("correlation_matrix", corr_matrix, envir = .GlobalEnv)
  cat("\n相关系数矩阵已保存到 correlation_matrix\n")

  # 绘制相关系数热图
  cat("\n绘制相关系数热图...\n")

  # 设置输出文件
  output_file <- file.path(output_dir, "04_相关系数矩阵热图.png")

  # 使用corrplot绘制热图
  png(output_file, width = 1200, height = 1000, res = 150)

  # 绘制热图
  corrplot(corr_matrix,
           method = "color",           # 使用颜色填充
           type = "upper",             # 只显示上三角
           order = "original",         # 保持原始顺序
           addCoef.col = "black",      # 添加相关系数值
           number.cex = 0.7,           # 数值大小
           tl.col = "black",           # 标签颜色
           tl.srt = 45,                # 标签旋转角度
           tl.cex = 0.8,               # 标签大小
           diag = TRUE,                # 显示对角线
           title = "相关系数矩阵热图",
           mar = c(0, 0, 2, 0))        # 边距

  dev.off()

  cat("相关系数热图已保存:", output_file, "\n")

  # 提取与样本量损失率相关的系数（绝对值排序）
  cat("\n与样本量损失率的相关性（按绝对值排序）:\n")
  loss_corr <- corr_matrix["样本量损失率", ]
  loss_corr_sorted <- sort(abs(loss_corr), decreasing = TRUE)
  print(round(loss_corr_sorted, 4))

  return(corr_matrix)
}

# 主程序
main <- function() {
  # 检查数据并提取训练集
  if (!check_data_existence()) {
    return(NULL)
  }

  # 获取训练集数据（所有分析仅在训练集上进行）
  data <- train_data
  cat("\n========================================\n")
  cat(sprintf("开始使用训练集进行分析 (n=%d)\n", nrow(data)))
  cat("========================================\n\n")

  # 六数概括
  summary_table <- six_number_summary(data)

  # 保存六数概括结果
  assign("performance_summary_table", summary_table, envir = .GlobalEnv)
  cat("六数概括结果已保存到 performance_summary_table\n\n")

  # 相关性分析汇总
  correlation_table <- correlation_summary(data)

  # 保存相关性分析结果
  assign("performance_correlation_table", correlation_table, envir = .GlobalEnv)
  cat("相关性分析结果已保存到 performance_correlation_table\n\n")

  # 绘制散点图（已保存到文件，不返回列表）
  plot_combined_scatter(data)

  # 回归分析（带5折交叉验证 + 独立测试集评估）
  regression_results <- regression_analysis(data)

  # 保存回归分析结果
  assign("performance_regression_results", regression_results, envir = .GlobalEnv)
  cat("回归分析结果已保存到 performance_regression_results\n\n")

  # 探索其他因素之间的交互效应
  cat("========================================\n")
  cat("探索其他因素之间的交互效应\n")
  cat("========================================\n")
  interaction_results <- explore_factor_interactions(data)
  assign("factor_interaction_results", interaction_results, envir = .GlobalEnv)
  cat("其他因素交互效应分析结果已保存到 factor_interaction_results\n\n")

  # 绘制分布图（已保存到文件，不返回列表）
  plot_distribution(data)

  # 分组分析（已保存到文件，只返回结果，包含预测性能交互效应图）
  group_results <- group_analysis(data)

  # 保存分组分析结果
  assign("performance_group_results", group_results, envir = .GlobalEnv)
  cat("分组分析结果已保存到 performance_group_results\n\n")

  # 相关系数矩阵分析
  corr_matrix <- correlation_matrix_analysis(data)

  # 保存相关系数矩阵
  assign("correlation_matrix", corr_matrix, envir = .GlobalEnv)
  cat("相关系数矩阵已保存到 correlation_matrix\n\n")

  # 保存模型参数汇总表
  cat("\n========================================\n")
  cat("保存模型参数汇总表\n")
  cat("========================================\n")
  save_model_comparison_table(output_dir)
  
  cat("\n========================================\n")
  cat("分析完成！\n")
  cat(sprintf("训练集样本量: %d\n", nrow(train_data)))
  cat(sprintf("测试集样本量: %d (仅用于最终模型评估)\n", nrow(test_data)))
  cat("所有图片已保存到:", output_dir, "\n")
  cat("========================================\n")
  
  return(list(summary = summary_table, correlation = correlation_table, regression = regression_results, group_analysis = group_results, corr_matrix = corr_matrix))
}

# 运行主程序
result <- main()

# 关闭日志文件
cat("\n========================================\n")
cat("程序运行结束\n")
cat("结束时间:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("日志文件保存位置:", log_file, "\n")
cat("========================================\n")
sink()  # 关闭重定向
close(log_con)  # 关闭日志文件连接
cat("日志已保存到:", log_file, "\n")
