# 探索低值样本与各变量的关系建模（训练集版本）
# 功能：分析低值样本（样本量损失率≤阈值）与各预测变量的关系
# 输出：可视化图表和统计检验结果
# 更新：使用训练集数据，整合model_comparison_table

# 设置输出目录
output_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/画图"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("创建输出目录:", output_dir, "\n")
}

# 设置日志文件路径
log_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/程序"
log_file <- file.path(log_dir, paste0("探索关系日志_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))

# 重定向输出到日志文件
log_con <- file(log_file, open = "wt")
sink(log_con, split = TRUE)
cat("========================================\n")
cat("探索低值样本关系建模分析日志（训练集版本）\n")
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

# 添加模型参数到汇总表的函数（与05程序一致）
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

required_packages <- c("ggplot2", "dplyr", "gridExtra", "grid", "parallel", "ranger", "xgboost", "mgcv", "glmnet", "ggpubr", "shapviz", "kernelshap")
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

# 探索低值样本与所有变量的综合关系
explore_low_values_comprehensive <- function(data, threshold = 10) {
  cat("\n========================================\n")
  cat("综合探索低值样本与所有变量的关系\n")
  cat("========================================\n")
  
  # 定义低值样本（样本量损失率≤阈值）
  low_value_samples <- data$sample_loss_rate <= threshold
  high_value_samples <- data$sample_loss_rate > threshold
  
  cat(sprintf("低值样本数: %d (%.1f%%)\n", sum(low_value_samples), 100*mean(low_value_samples)))
  cat(sprintf("高值样本数: %d (%.1f%%)\n", sum(high_value_samples), 100*mean(high_value_samples)))
  
  # 定义预测性能指标
  indicator_col <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_label <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 检查哪些预测性能指标存在
  existing_indicators <- indicator_col[indicator_col %in% colnames(data)]
  n_indicators <- length(existing_indicators)
  
  # 定义分类变量
  categorical_vars <- c("distance_method", "noise_level", "structure", "sample_size", "ratio_type")
  var_labels <- c("距离方法", "噪声水平", "混杂结构", "样本量", "匹配比例")
  existing_categorical <- categorical_vars[categorical_vars %in% colnames(data)]
  n_categorical <- length(existing_categorical)
  
  # 计算需要的子图数量
  # 第1行: 1个直方图 + n_indicators个箱线图
  # 第2-3行: n_categorical个条形图
  total_plots <- 1 + n_indicators + n_categorical
  
  cat(sprintf("将生成 %d 个子图 (1个分布图 + %d个性能指标 + %d个分类变量)\n", 
              total_plots, n_indicators, n_categorical))
  
  # 创建综合对比图 - 使用2列布局，自动计算行数
  n_cols <- 2
  n_rows <- ceiling(total_plots / n_cols)
  
  png(file.path(output_dir, "07_综合低值样本探索.png"), 
      width = 1200, height = 300 * n_rows, res = 150)
  
  par(mfrow = c(n_rows, n_cols))
  
  # 1. 样本量损失率分布
  hist(data$sample_loss_rate[!low_value_samples], breaks = 30, col = rgb(0, 0, 1, 0.5), 
       main = "样本量损失率分布", xlab = "样本量损失率", 
       xlim = range(data$sample_loss_rate))
  hist(data$sample_loss_rate[low_value_samples], breaks = 30, col = rgb(1, 0, 0, 0.5), add = TRUE)
  legend("topright", legend = c("低值(≤10)", "高值(>10)"), 
         fill = c(rgb(1, 0, 0, 0.5), rgb(0, 0, 1, 0.5)))
  
  # 2. 预测性能指标的箱线图对比
  for (i in 1:length(indicator_col)) {
    if (indicator_col[i] %in% colnames(data)) {
      values <- data[[indicator_col[i]]]
      boxplot(values[low_value_samples], values[high_value_samples], 
              names = c("低值", "高值"),
              main = sprintf("%s分布", indicator_label[i]),
              ylab = indicator_label[i],
              col = c("red", "blue"))
      
      # 添加均值线
      abline(h = mean(values[low_value_samples], na.rm = TRUE), col = "red", lty = 2)
      abline(h = mean(values[high_value_samples], na.rm = TRUE), col = "blue", lty = 2)
      
      # 添加统计检验p值
      test_result <- t.test(values[low_value_samples], values[high_value_samples])
      legend("topright", legend = sprintf("p=%.4f", test_result$p.value), bty = "n", cex = 0.8)
    }
  }
  
  # 3. 分类变量与低值样本的关系
  for (i in 1:length(categorical_vars)) {
    var <- categorical_vars[i]
    if (var %in% colnames(data)) {
      # 计算各水平的低值比例
      cross_tab <- table(data[[var]], low_value_samples)
      prop_low <- prop.table(cross_tab, margin = 1)[, "TRUE"]
      
      # 绘制条形图
      barplot(prop_low, main = sprintf("%s的低值样本比例", var_labels[i]),
              ylab = "低值样本比例", col = "skyblue",
              ylim = c(0, max(prop_low, na.rm = TRUE) * 1.2))
      
      # 添加数值标签
      if (length(prop_low) > 0) {
        text(x = seq_along(prop_low) * 1.2 - 0.5, y = prop_low + 0.01, 
             labels = sprintf("%.2f", prop_low), cex = 0.8)
      }
    }
  }
  
  dev.off()
  cat("综合探索图已保存: 07_综合低值样本探索.png\n")
  
  # 输出预测性能指标的统计对比
  cat("\n\n预测性能指标对比（低值样本 vs 高值样本）:\n")
  cat("========================================\n")
  
  for (i in 1:length(indicator_col)) {
    if (indicator_col[i] %in% colnames(data)) {
      values <- data[[indicator_col[i]]]
      cat(sprintf("\n【%s】\n", indicator_label[i]))
      cat(sprintf("低值样本均值: %.4f (SD=%.4f)\n", 
                  mean(values[low_value_samples], na.rm = TRUE),
                  sd(values[low_value_samples], na.rm = TRUE)))
      cat(sprintf("高值样本均值: %.4f (SD=%.4f)\n", 
                  mean(values[high_value_samples], na.rm = TRUE),
                  sd(values[high_value_samples], na.rm = TRUE)))
      
      test_result <- t.test(values[low_value_samples], values[high_value_samples])
      cat(sprintf("t检验: t=%.4f, p=%.4f %s\n", 
                  test_result$statistic, test_result$p.value,
                  ifelse(test_result$p.value < 0.05, "***", "")))
    }
  }
  
  # 输出各因素水平与低值样本比例汇总
  cat("\n\n各因素水平与低值样本比例汇总:\n")
  cat("========================================\n")
  
  for (i in 1:length(categorical_vars)) {
    var <- categorical_vars[i]
    if (var %in% colnames(data)) {
      cat(sprintf("\n【%s】\n", var_labels[i]))
      
      cross_tab <- table(data[[var]], low_value_samples)
      prop_tab <- prop.table(cross_tab, margin = 1)
      
      result_df <- data.frame(
        水平 = rownames(prop_tab),
        总样本数 = rowSums(cross_tab),
        低值样本数 = cross_tab[, "TRUE"],
        低值比例 = sprintf("%.2f%%", prop_tab[, "TRUE"] * 100)
      )
      
      print(result_df, row.names = FALSE)
      
      # 找出低值比例最高和最低的水平
      prop_low <- prop_tab[, "TRUE"]
      cat(sprintf("  → 低值比例最高: %s (%.2f%%)\n", 
                  names(which.max(prop_low)), max(prop_low) * 100))
      cat(sprintf("  → 低值比例最低: %s (%.2f%%)\n", 
                  names(which.min(prop_low)), min(prop_low) * 100))
    }
  }
}

# 绘制不同匹配比例下的样本量损失率分布图（频数直方图叠加）
plot_loss_rate_by_ratio_type <- function(data) {
  cat("\n========================================\n")
  cat("绘制不同匹配比例下的样本量损失率分布\n")
  cat("========================================\n")
  
  if (!"ratio_type" %in% colnames(data)) {
    cat("警告：数据中不存在ratio_type变量\n")
    return(NULL)
  }
  
  # 获取匹配比例的唯一值
  ratio_levels <- unique(data$ratio_type)
  n_levels <- length(ratio_levels)
  
  cat(sprintf("发现 %d 种匹配比例类型: %s\n", n_levels, paste(ratio_levels, collapse = ", ")))
  
  # 创建图形 - 频数直方图叠加
  png(file.path(output_dir, "07_匹配比例类型样本量损失率分布.png"), 
      width = 1200, height = 800, res = 150)
  
  # 定义颜色（半透明）
  colors <- c(rgb(0.53, 0.81, 0.92, 0.6),   # skyblue 半透明
              rgb(0.56, 0.93, 0.56, 0.6),   # lightgreen 半透明
              rgb(0.94, 0.50, 0.50, 0.6))   # lightcoral 半透明
  colors_border <- c("blue", "green", "red")
  
  # 确定统一的区间
  all_values <- data$sample_loss_rate
  breaks_seq <- seq(min(all_values, na.rm = TRUE), 
                    max(all_values, na.rm = TRUE), 
                    length.out = 31)
  
  # 先计算每个组的最大频数，用于设置y轴范围
  max_freq <- 0
  hist_list <- list()
  for (i in 1:n_levels) {
    ratio_level <- ratio_levels[i]
    subset_data <- data[data$ratio_type == ratio_level, ]
    hist_obj <- hist(subset_data$sample_loss_rate, breaks = breaks_seq, plot = FALSE)
    hist_list[[i]] <- hist_obj
    max_freq <- max(max_freq, max(hist_obj$counts))
  }
  
  # 绘制第一个匹配比例的直方图
  plot(hist_list[[1]], 
       main = "不同匹配比例类型的样本量损失率分布",
       xlab = "样本量损失率",
       ylab = "频数",
       col = colors[1],
       border = colors_border[1],
       ylim = c(0, max_freq * 1.1),
       xlim = range(all_values, na.rm = TRUE))
  
  # 叠加其他匹配比例的直方图
  if (n_levels > 1) {
    for (i in 2:n_levels) {
      plot(hist_list[[i]], 
           add = TRUE,
           col = colors[i],
           border = colors_border[i])
    }
  }
  
  # 添加图例
  legend("topright", 
         legend = sprintf("%s (n=%d)", ratio_levels, 
                          sapply(ratio_levels, function(x) sum(data$ratio_type == x))),
         fill = colors[1:n_levels],
         border = colors_border[1:n_levels],
         bty = "n",
         cex = 0.9)
  
  dev.off()
  cat("匹配比例类型样本量损失率分布图已保存: 07_匹配比例类型样本量损失率分布.png\n")
  
  # 输出统计汇总表
  cat("\n各匹配比例类型的样本量损失率统计:\n")
  cat("========================================\n")
  
  summary_stats <- data.frame(
    匹配比例 = character(),
    样本数 = integer(),
    均值 = numeric(),
    中位数 = numeric(),
    标准差 = numeric(),
    最小值 = numeric(),
    最大值 = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (i in 1:n_levels) {
    ratio_level <- ratio_levels[i]
    subset_data <- data[data$ratio_type == ratio_level, ]
    
    summary_stats <- rbind(summary_stats, data.frame(
      匹配比例 = ratio_level,
      样本数 = nrow(subset_data),
      均值 = round(mean(subset_data$sample_loss_rate, na.rm = TRUE), 2),
      中位数 = round(median(subset_data$sample_loss_rate, na.rm = TRUE), 2),
      标准差 = round(sd(subset_data$sample_loss_rate, na.rm = TRUE), 2),
      最小值 = round(min(subset_data$sample_loss_rate, na.rm = TRUE), 2),
      最大值 = round(max(subset_data$sample_loss_rate, na.rm = TRUE), 2)
    ))
  }
  
  print(summary_stats, row.names = FALSE)
  
  # 进行方差分析
  cat("\n\n方差分析（ANOVA）:\n")
  cat("========================================\n")
  anova_result <- aov(sample_loss_rate ~ ratio_type, data = data)
  print(summary(anova_result))
  
  # 事后检验（Tukey HSD）
  cat("\n\nTukey HSD 事后检验:\n")
  cat("========================================\n")
  tukey_result <- TukeyHSD(anova_result)
  print(tukey_result)
}

# 分层LASSO回归建模（训练集训练 + 测试集评估）
build_stratified_lasso_models <- function(train_data, test_data) {
  cat("\n========================================\n")
  cat("分层LASSO回归建模（训练集训练 + 测试集评估）\n")
  cat("========================================\n")
  
  if (!"ratio_type" %in% colnames(train_data)) {
    cat("警告：数据中不存在ratio_type变量\n")
    return(NULL)
  }
  
  # 加载glmnet包
  if (!require("glmnet", character.only = TRUE)) {
    install.packages("glmnet", repos = "https://cran.r-project.org")
    library(glmnet, character.only = TRUE)
  }
  
  # 获取匹配比例的唯一值
  ratio_levels <- unique(train_data$ratio_type)
  n_levels <- length(ratio_levels)
  
  cat(sprintf("发现 %d 种匹配比例类型\n", n_levels))
  
  # 定义预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 存储所有分层模型结果
  stratified_results <- list()
  
  # 对每个匹配比例类型分别建立LASSO模型
  for (ratio_level in ratio_levels) {
    cat(sprintf("\n========================================\n"))
    cat(sprintf("【%s】LASSO建模\n", ratio_level))
    cat(sprintf("========================================\n"))
    
    # 提取该匹配比例的训练集和测试集数据
    train_subset <- train_data[train_data$ratio_type == ratio_level, ]
    test_subset <- test_data[test_data$ratio_type == ratio_level, ]
    
    cat(sprintf("训练集样本量: %d\n", nrow(train_subset)))
    cat(sprintf("测试集样本量: %d\n", nrow(test_subset)))
    
    # 存储该组的模型结果
    group_models <- list()
    
    # 对每个预测性能指标建立LASSO模型
    for (i in 1:length(performance_indicators)) {
      indicator <- performance_indicators[i]
      name <- indicator_names[i]
      
      if (!(indicator %in% colnames(train_subset))) {
        cat(sprintf("警告：%s 列不存在，跳过\n", name))
        next
      }
      
      cat(sprintf("\n--- %s模型 ---\n", name))
      
      # 准备训练数据
      y_train <- train_subset$sample_loss_rate
      x_train <- train_subset[[indicator]]
      
      # 添加其他因素的交互项（简化版，只考虑主效应）
      other_vars <- c("distance_method", "noise_level", "structure", "sample_size")
      formula_str <- paste("~", indicator, "+", 
                          paste(other_vars, collapse = " + "),
                          "+", indicator, ":", "noise_level")
      
      # 创建训练集模型矩阵
      x_matrix_train <- tryCatch({
        model.matrix(as.formula(formula_str), data = train_subset)[, -1]
      }, error = function(e) {
        cat(sprintf("创建模型矩阵出错: %s\n", e$message))
        cat("使用简化模型...\n")
        # 简化模型：只包含主效应
        simple_formula <- paste("~", indicator, "+", paste(other_vars, collapse = " + "))
        model.matrix(as.formula(simple_formula), data = train_subset)[, -1]
      })
      
      # 移除NA值
      valid_idx_train <- complete.cases(y_train, x_matrix_train)
      y_clean_train <- y_train[valid_idx_train]
      x_clean_train <- x_matrix_train[valid_idx_train, ]
      
      cat(sprintf("训练集有效样本量: %d\n", length(y_clean_train)))
      cat(sprintf("预测变量数: %d\n", ncol(x_clean_train)))
      
      # 准备测试数据
      if (nrow(test_subset) > 0 && indicator %in% colnames(test_subset)) {
        y_test <- test_subset$sample_loss_rate
        x_matrix_test <- tryCatch({
          model.matrix(as.formula(formula_str), data = test_subset)[, -1]
        }, error = function(e) {
          cat(sprintf("创建测试集模型矩阵出错: %s\n", e$message))
          simple_formula <- paste("~", indicator, "+", paste(other_vars, collapse = " + "))
          model.matrix(as.formula(simple_formula), data = test_subset)[, -1]
        })
        
        valid_idx_test <- complete.cases(y_test, x_matrix_test)
        y_clean_test <- y_test[valid_idx_test]
        x_clean_test <- x_matrix_test[valid_idx_test, ]
        cat(sprintf("测试集有效样本量: %d\n", length(y_clean_test)))
      } else {
        y_clean_test <- NULL
        x_clean_test <- NULL
        cat("警告：测试集无数据或指标不存在\n")
      }
      
      # 建立LASSO模型
      # 最大比例匹配组使用lambda.1se（更保守），其他组使用lambda.min
      use_lambda_1se <- (ratio_level == "最大比例匹配")
      
      if (use_lambda_1se) {
        cat("使用 lambda.1se（更保守的选择）\n")
      } else {
        cat("使用 lambda.min\n")
      }
      
      # 交叉验证选择lambda（在训练集上进行）
      cv_fit <- cv.glmnet(x_clean_train, y_clean_train, alpha = 1, nfolds = 10)
      
      # 选择lambda
      if (use_lambda_1se) {
        best_lambda <- cv_fit$lambda.1se
        lambda_type <- "lambda.1se"
      } else {
        best_lambda <- cv_fit$lambda.min
        lambda_type <- "lambda.min"
      }
      
      # 使用选定的lambda建立最终模型
      final_model <- glmnet(x_clean_train, y_clean_train, alpha = 1, lambda = best_lambda)
      
      # 提取系数
      coef_matrix <- as.matrix(coef(final_model))
      non_zero_coef <- coef_matrix[coef_matrix[, 1] != 0, , drop = FALSE]
      
      cat(sprintf("\n最优lambda (%s): %.6f\n", lambda_type, best_lambda))
      cat(sprintf("非零系数个数: %d\n", nrow(non_zero_coef) - 1))  # 减1去掉截距
      
      # ==================== 训练集性能评估 ====================
      cat("\n--- 训练集性能评估 ---\n")
      y_pred_train <- predict(final_model, newx = x_clean_train)
      n_train <- length(y_clean_train)
      p <- nrow(non_zero_coef) - 1  # 非零系数个数（去掉截距）
      
      mse_train <- mean((y_clean_train - y_pred_train)^2)
      rmse_train <- sqrt(mse_train)
      mae_train <- mean(abs(y_clean_train - y_pred_train))
      r_squared_train <- 1 - sum((y_clean_train - y_pred_train)^2) / sum((y_clean_train - mean(y_clean_train))^2)
      adj_r_squared_train <- 1 - (1 - r_squared_train) * (n_train - 1) / (n_train - p - 1)
      
      cat(sprintf("训练集MSE: %.4f\n", mse_train))
      cat(sprintf("训练集RMSE: %.4f\n", rmse_train))
      cat(sprintf("训练集MAE: %.4f\n", mae_train))
      cat(sprintf("训练集R²: %.4f\n", r_squared_train))
      cat(sprintf("训练集调整R²: %.4f\n", adj_r_squared_train))
      
      # ==================== 测试集性能评估 ====================
      cat("\n--- 测试集性能评估 ---\n")
      
      if (!is.null(y_clean_test) && length(y_clean_test) > 0) {
        y_pred_test <- predict(final_model, newx = x_clean_test)
        n_test <- length(y_clean_test)
        
        mse_test <- mean((y_clean_test - y_pred_test)^2)
        rmse_test <- sqrt(mse_test)
        mae_test <- mean(abs(y_clean_test - y_pred_test))
        # 使用训练集均值作为基准计算R²
        r_squared_test <- 1 - sum((y_clean_test - y_pred_test)^2) / sum((y_clean_test - mean(y_clean_train))^2)
        adj_r_squared_test <- 1 - (1 - r_squared_test) * (n_test - 1) / (n_test - p - 1)
        
        cat(sprintf("测试集MSE: %.4f\n", mse_test))
        cat(sprintf("测试集RMSE: %.4f\n", rmse_test))
        cat(sprintf("测试集MAE: %.4f\n", mae_test))
        cat(sprintf("测试集R²: %.4f\n", r_squared_test))
        cat(sprintf("测试集调整R²: %.4f\n", adj_r_squared_test))
        
        # 计算过拟合度
        overfitting_degree <- r_squared_train - r_squared_test
        cat(sprintf("过拟合度: %.4f\n", overfitting_degree))
      } else {
        cat("警告：测试集无有效数据，跳过测试集评估\n")
        mse_test <- NA
        rmse_test <- NA
        mae_test <- NA
        r_squared_test <- NA
        adj_r_squared_test <- NA
        overfitting_degree <- NA
      }
      
      # 输出非零系数
      if (nrow(non_zero_coef) > 1) {
        cat("\n非零系数:\n")
        coef_df <- data.frame(
          变量 = rownames(non_zero_coef),
          系数 = round(non_zero_coef[, 1], 6)
        )
        print(coef_df, row.names = FALSE)
      }
      
      # 保存模型结果
      group_models[[indicator]] <- list(
        model = final_model,
        cv_fit = cv_fit,
        lambda = best_lambda,
        lambda_type = lambda_type,
        coefficients = non_zero_coef,
        performance = list(
          train_mse = mse_train,
          train_rmse = rmse_train,
          train_mae = mae_train,
          train_r_squared = r_squared_train,
          train_adj_r_squared = adj_r_squared_train,
          test_mse = mse_test,
          test_rmse = rmse_test,
          test_mae = mae_test,
          test_r_squared = r_squared_test,
          test_adj_r_squared = adj_r_squared_test,
          overfitting_degree = overfitting_degree
        ),
        n_train = n_train,
        n_test = ifelse(is.null(y_clean_test), 0, length(y_clean_test)),
        n_vars = ncol(x_clean_train)
      )
    }
    
    stratified_results[[ratio_level]] <- group_models
  }
  
  # 汇总各组模型性能
  cat("\n\n========================================\n")
  cat("分层LASSO模型性能汇总\n")
  cat("========================================\n")
  
  for (ratio_level in names(stratified_results)) {
    cat(sprintf("\n【%s】\n", ratio_level))
    group_models <- stratified_results[[ratio_level]]
    
    for (indicator in names(group_models)) {
      perf <- group_models[[indicator]]$performance
      cat(sprintf("  %s: 训练R²=%.4f, 测试R²=%.4f, 训练RMSE=%.4f, 测试RMSE=%.4f, n_train=%d, n_test=%d\n", 
                  indicator, perf$train_r_squared, perf$test_r_squared, 
                  perf$train_rmse, perf$test_rmse,
                  group_models[[indicator]]$n_train, group_models[[indicator]]$n_test))
    }
  }
  
  # 添加到全局模型参数汇总表
  if (exists("add_model_to_comparison")) {
    cat("\n将分层LASSO模型参数添加到全局汇总表...\n")
    for (ratio_level in names(stratified_results)) {
      group_models <- stratified_results[[ratio_level]]
      for (indicator in names(group_models)) {
        model_info <- group_models[[indicator]]
        perf <- model_info$performance
        indicator_name <- switch(indicator,
                                "c_statistic" = "C统计量",
                                "brier_score" = "Brier得分",
                                "f1_score" = "F1得分",
                                "youden_index" = "Youden指数",
                                indicator)
        add_model_to_comparison(
          Model_Type = paste0("分层LASSO回归(", ratio_level, ")"),
          Predictor = indicator_name,
          Sample_Condition = ratio_level,
          Train_R2 = perf$train_r_squared,
          Test_R2 = perf$test_r_squared,
          Train_AdjR2 = perf$train_adj_r_squared,
          Test_AdjR2 = perf$test_adj_r_squared,
          Train_RMSE = perf$train_rmse,
          Test_RMSE = perf$test_rmse,
          Train_MAE = perf$train_mae,
          Test_MAE = perf$test_mae,
          Overfitting_Degree = perf$overfitting_degree,
          CV_R2 = NA,
          OOB_R2 = NA
        )
      }
    }
    cat("分层LASSO模型参数已添加到全局汇总表\n")
  }
  
  # 保存结果到全局环境
  assign("stratified_lasso_results", stratified_results, envir = .GlobalEnv)
  cat("\n分层LASSO模型结果已保存到 stratified_lasso_results\n")
  
  return(stratified_results)
}

# 绘制完全匹配组所有变量与样本量损失率的关系图
# 连续变量绘制散点图，分类变量绘制箱线图
plot_full_match_scatter_comprehensive <- function(data) {
  cat("\n========================================\n")
  cat("绘制完全匹配组所有变量与样本量损失率的关系图\n")
  cat("========================================\n")

  if (!"ratio_type" %in% colnames(data)) {
    cat("警告：数据中不存在ratio_type变量\n")
    return(NULL)
  }

  # 提取完全匹配组的数据
  full_match_data <- data[data$ratio_type == "完全匹配", ]

  if (nrow(full_match_data) == 0) {
    cat("警告：完全匹配组没有数据\n")
    return(NULL)
  }

  cat(sprintf("完全匹配组样本量: %d\n", nrow(full_match_data)))
  cat(sprintf("样本量损失率范围: %.4f - %.4f\n",
              min(full_match_data$sample_loss_rate, na.rm = TRUE),
              max(full_match_data$sample_loss_rate, na.rm = TRUE)))

  # 定义所有要绘制的变量
  all_vars <- list(
    list(name = "c_statistic", label = "C统计量"),
    list(name = "brier_score", label = "Brier得分"),
    list(name = "f1_score", label = "F1得分"),
    list(name = "youden_index", label = "Youden指数"),
    list(name = "distance_method", label = "距离方法"),
    list(name = "noise_level", label = "噪声水平"),
    list(name = "structure", label = "混杂结构"),
    list(name = "sample_size", label = "样本量")
  )

  # 筛选存在的变量
  existing_vars <- list()
  for (var in all_vars) {
    if (var$name %in% colnames(full_match_data)) {
      existing_vars <- append(existing_vars, list(var))
      cat(sprintf("  找到变量: %s (%s)\n", var$name, var$label))
    } else {
      cat(sprintf("  未找到变量: %s (%s)\n", var$name, var$label))
    }
  }

  n_vars <- length(existing_vars)
  if (n_vars == 0) {
    cat("警告：没有可用的变量绘制图形\n")
    return(NULL)
  }

  cat(sprintf("将绘制 %d 个变量的图形\n", n_vars))

  # 创建图形列表
  plot_list <- list()
  plot_count <- 0

  for (var in existing_vars) {
    x_values <- full_match_data[[var$name]]
    y_values <- full_match_data$sample_loss_rate

    cat(sprintf("\n处理变量: %s (列名: %s)\n", var$label, var$name))
    cat(sprintf("  原始数据点数: %d\n", length(x_values)))
    cat(sprintf("  x_values类型: %s\n", class(x_values)))
    cat(sprintf("  x_values前5个值: %s\n", paste(head(x_values, 5), collapse = ", ")))
    cat(sprintf("  x_values NA个数: %d\n", sum(is.na(x_values))))

    # 判断变量类型
    is_char_or_factor <- is.character(x_values) || is.factor(x_values)

    # 移除NA值和Inf值
    # 对于字符型/因子型变量，只检查NA；对于数值型，还要检查is.finite
    if (is_char_or_factor) {
      valid_idx <- complete.cases(x_values, y_values)
    } else {
      valid_idx <- complete.cases(x_values, y_values) &
                   is.finite(x_values) & is.finite(y_values)
    }
    x_clean <- x_values[valid_idx]
    y_clean <- y_values[valid_idx]

    cat(sprintf("  有效数据点数: %d\n", length(x_clean)))

    if (length(x_clean) == 0 || length(y_clean) == 0) {
      cat(sprintf("  警告: %s 没有有效数据，跳过\n", var$label))
      next
    }

    n_unique <- length(unique(x_clean))
    cat(sprintf("  有效数据: %d, 唯一值: %d\n", length(x_clean), n_unique))

    # 判断变量类型
    is_char_or_factor <- is.character(x_clean) || is.factor(x_clean)
    is_numeric <- is.numeric(x_clean)
    is_categorical <- is_char_or_factor || (is_numeric && n_unique <= 10)

    if (n_unique < 2) {
      cat(sprintf("  警告: %s 只有1个水平，跳过\n", var$label))
      next
    }

    plot_count <- plot_count + 1

    if (is_categorical) {
      # 分类变量：绘制箱线图
      cat(sprintf("  %s 是分类变量，绘制箱线图\n", var$label))

      # 创建数据框用于ggplot2
      plot_data <- data.frame(
        x = as.factor(x_clean),
        y = y_clean
      )

      # 计算统计信息
      anova_result <- aov(y ~ x, data = plot_data)
      p_value <- summary(anova_result)[[1]]["x", "Pr(>F)"]

      p <- ggplot(plot_data, aes(x = x, y = y)) +
        geom_boxplot(fill = "lightblue", alpha = 0.7, color = "darkblue", outlier.size = 1.5) +
        stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "red") +
        labs(
          title = sprintf("%s vs 样本量损失率", var$label),
          subtitle = sprintf("p = %.4f %s", p_value, ifelse(p_value < 0.05, "***", "")),
          x = var$label,
          y = "样本量损失率"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
          plot.subtitle = element_text(hjust = 0.5, size = 10, color = "red"),
          axis.text.x = element_text(angle = 45, hjust = 1),
          axis.title = element_text(size = 10)
        )

      cat(sprintf("  %s 方差分析 p值: %.4f %s\n",
                  var$label, p_value, ifelse(p_value < 0.05, "***", "")))
    } else {
      # 连续变量：绘制散点图
      cat(sprintf("  %s 是连续变量，绘制散点图\n", var$label))

      # 计算相关系数和R²
      cor_val <- cor(x_clean, y_clean, use = "complete.obs")
      lm_fit <- lm(y_clean ~ x_clean)
      r_squared <- summary(lm_fit)$r.squared

      # 创建数据框用于ggplot2
      plot_data <- data.frame(
        x = x_clean,
        y = y_clean
      )

      p <- ggplot(plot_data, aes(x = x, y = y)) +
        geom_point(alpha = 0.5, color = "steelblue", size = 1.5) +
        geom_smooth(method = "lm", color = "red", se = TRUE, fill = "pink", alpha = 0.3) +
        labs(
          title = sprintf("%s vs 样本量损失率", var$label),
          subtitle = sprintf("r = %.4f, R² = %.4f", cor_val, r_squared),
          x = var$label,
          y = "样本量损失率"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
          plot.subtitle = element_text(hjust = 0.5, size = 10, color = "red"),
          axis.title = element_text(size = 10)
        )

      cat(sprintf("  %s: 相关系数 = %.4f, R² = %.4f\n", var$label, cor_val, r_squared))
    }

    plot_list[[plot_count]] <- p
  }

  # 合并所有图形
  if (length(plot_list) > 0) {
    n_cols <- 2
    n_rows <- ceiling(length(plot_list) / n_cols)

    combined_plot <- grid.arrange(grobs = plot_list, ncol = n_cols, nrow = n_rows,
                                  top = "完全匹配组：各变量与样本量损失率关系",
                                  padding = unit(5, "mm"))

    # 保存图片
    output_file <- file.path(output_dir, "07_完全匹配组变量关系图.png")
    ggsave(output_file, combined_plot, width = 12, height = 5 * n_rows, dpi = 150)
    cat(sprintf("\n图形已保存: %s\n", output_file))
  } else {
    cat("\n警告：没有有效的图形可以保存\n")
  }
}

# ==================== XGBoost模型 ====================

build_xgboost_models <- function(data) {
  cat("\n========================================\n")
  cat("构建XGBoost模型\n")
  cat("========================================\n")

  # 安装xgboost包
  if (!require("xgboost", character.only = TRUE)) {
    install.packages("xgboost", repos = "https://cran.r-project.org")
    library(xgboost, character.only = TRUE)
  }

  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")

  # 定义其他因素
  other_factors <- c("distance_method", "noise_level", "structure", "sample_size", "ratio_type")

  # 存储结果
  xgb_results <- list()

  # 对每个预测性能指标建立XGBoost模型
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]

    cat(sprintf("\n========================================\n"))
    cat(sprintf("【%s】XGBoost模型\n", name))
    cat(sprintf("========================================\n"))

    # 检查指标是否存在
    if (!(indicator %in% colnames(data))) {
      cat(sprintf("警告：%s 列不存在，跳过\n", name))
      next
    }

    # 构建模型公式
    formula_str <- paste("sample_loss_rate ~", indicator, "+", paste(other_factors, collapse = " + "))
    cat(sprintf("模型公式: %s\n", formula_str))

    # 筛选完整数据
    model_vars <- c("sample_loss_rate", indicator, other_factors)
    model_vars <- model_vars[model_vars %in% colnames(data)]
    complete_data <- data[complete.cases(data[, model_vars]), ]

    cat(sprintf("用于建模的样本量: %d\n", nrow(complete_data)))

    # 准备XGBoost数据（将分类变量转为数值）
    model_matrix <- model.matrix(as.formula(formula_str), data = complete_data)
    x_data <- model_matrix[, -1]  # 去掉截距
    y_data <- complete_data$sample_loss_rate

    # 划分训练集和测试集（80/20）
    set.seed(123)
    train_idx <- sample(1:nrow(x_data), 0.8 * nrow(x_data))
    x_train <- x_data[train_idx, ]
    y_train <- y_data[train_idx]
    x_test <- x_data[-train_idx, ]
    y_test <- y_data[-train_idx]

    cat(sprintf("训练集: %d, 测试集: %d\n", length(y_train), length(y_test)))

    # 超参数调优（简化版）
    cat("\n--- 超参数调优 ---\n")

    param_grid <- expand.grid(
      max_depth = c(3, 6, 9),
      eta = c(0.01, 0.1, 0.3),
      subsample = c(0.8, 1.0)
    )

    best_rmse <- Inf
    best_params <- list()
    cv_results <- data.frame()

    for (j in 1:nrow(param_grid)) {
      params <- list(
        objective = "reg:squarederror",
        max_depth = param_grid$max_depth[j],
        eta = param_grid$eta[j],
        subsample = param_grid$subsample[j],
        eval_metric = "rmse"
      )

      # 创建DMatrix用于交叉验证
      dtrain_cv <- xgb.DMatrix(data = x_train, label = y_train)

      cv_model <- xgb.cv(
        params = params,
        data = dtrain_cv,
        nrounds = 100,
        nfold = 5,
        early_stopping_rounds = 10,
        verbose = 0
      )

      min_rmse <- min(cv_model$evaluation_log$test_rmse_mean)
      best_iter <- which.min(cv_model$evaluation_log$test_rmse_mean)

      cat(sprintf("  max_depth=%d, eta=%.2f, subsample=%.1f: CV RMSE=%.4f (最佳轮数=%d)\n",
                  params$max_depth, params$eta, params$subsample, min_rmse, best_iter))

      cv_results <- rbind(cv_results, data.frame(
        max_depth = params$max_depth,
        eta = params$eta,
        subsample = params$subsample,
        cv_rmse = min_rmse,
        best_iter = best_iter
      ))

      if (min_rmse < best_rmse) {
        best_rmse <- min_rmse
        best_params <- params
        best_nrounds <- best_iter
      }
    }

    cat(sprintf("\n最优参数: max_depth=%d, eta=%.2f, subsample=%.1f\n",
                best_params$max_depth, best_params$eta, best_params$subsample))
    cat(sprintf("最优CV RMSE: %.4f (轮数: %d)\n", best_rmse, best_nrounds))

    # 训练最终模型
    cat("\n--- 训练最终模型 ---\n")
    dtrain <- xgb.DMatrix(data = x_train, label = y_train)
    dtest <- xgb.DMatrix(data = x_test, label = y_test)

    final_model <- xgb.train(
      params = best_params,
      data = dtrain,
      nrounds = best_nrounds,
      evals = list(train = dtrain, test = dtest),
      verbose = 0
    )

    # 预测和评估
    train_pred <- predict(final_model, dtrain)
    test_pred <- predict(final_model, dtest)

    train_r2 <- 1 - sum((y_train - train_pred)^2) / sum((y_train - mean(y_train))^2)
    test_r2 <- 1 - sum((y_test - test_pred)^2) / sum((y_test - mean(y_test))^2)
    train_rmse <- sqrt(mean((y_train - train_pred)^2))
    test_rmse <- sqrt(mean((y_test - test_pred)^2))
    test_mae <- mean(abs(y_test - test_pred))

    cat(sprintf("\n模型性能:\n"))
    cat(sprintf("  训练集 R²: %.4f, RMSE: %.4f\n", train_r2, train_rmse))
    cat(sprintf("  测试集 R²: %.4f, RMSE: %.4f\n", test_r2, test_rmse))
    cat(sprintf("  测试集 MAE: %.4f\n", test_mae))

    # 特征重要性
    cat("\n特征重要性:\n")
    importance_matrix <- xgb.importance(model = final_model)
    print(importance_matrix)

    xgb_results[[indicator]] <- list(
      indicator = indicator,
      indicator_name = name,
      model = final_model,
      params = best_params,
      nrounds = best_nrounds,
      train_r2 = train_r2,
      test_r2 = test_r2,
      train_rmse = train_rmse,
      test_rmse = test_rmse,
      test_mae = test_mae,
      importance = importance_matrix,
      n_samples = nrow(complete_data)
    )
  }

  # 汇总
  cat("\n========================================\n")
  cat("XGBoost模型性能汇总\n")
  cat("========================================\n")

  summary_table <- data.frame(
    预测指标 = sapply(xgb_results, function(x) x$indicator_name),
    训练R2 = sapply(xgb_results, function(x) round(x$train_r2, 4)),
    测试R2 = sapply(xgb_results, function(x) round(x$test_r2, 4)),
    训练RMSE = sapply(xgb_results, function(x) round(x$train_rmse, 4)),
    测试RMSE = sapply(xgb_results, function(x) round(x$test_rmse, 4)),
    测试MAE = sapply(xgb_results, function(x) round(x$test_mae, 4)),
    样本量 = sapply(xgb_results, function(x) x$n_samples)
  )

  print(summary_table, row.names = FALSE)

  assign("xgb_model_results", xgb_results, envir = .GlobalEnv)
  return(xgb_results)
}

# ==================== 完全匹配组建模（多项式+GAM+随机森林+XGBoost+模型对比）====================

build_full_match_models <- function(train_data, test_data) {
  cat("\n========================================\n")
  cat("完全匹配组建模分析（训练集训练 + 测试集评估）\n")
  cat("========================================\n")

  if (!"ratio_type" %in% colnames(train_data)) {
    cat("警告：数据中不存在ratio_type变量\n")
    return(NULL)
  }

  # 提取完全匹配组数据（训练集和测试集）
  full_match_train <- train_data[train_data$ratio_type == "完全匹配", ]
  full_match_test <- test_data[test_data$ratio_type == "完全匹配", ]
  
  if (nrow(full_match_train) == 0) {
    cat("警告：完全匹配组训练集没有数据\n")
    return(NULL)
  }

  cat(sprintf("完全匹配组训练集样本量: %d\n", nrow(full_match_train)))
  cat(sprintf("完全匹配组测试集样本量: %d\n", nrow(full_match_test)))
  cat(sprintf("训练集样本损失率范围: %.2f - %.2f\n",
              min(full_match_train$sample_loss_rate, na.rm = TRUE),
              max(full_match_train$sample_loss_rate, na.rm = TRUE)))

  # 安装mgcv包（用于GAM）
  if (!require("mgcv", character.only = TRUE)) {
    install.packages("mgcv", repos = "https://cran.r-project.org")
    library(mgcv, character.only = TRUE)
  }

  # 安装ranger包（用于随机森林）
  if (!require("ranger", character.only = TRUE)) {
    install.packages("ranger", repos = "https://cran.r-project.org")
    library(ranger, character.only = TRUE)
  }

  # 安装xgboost包
  if (!require("xgboost", character.only = TRUE)) {
    install.packages("xgboost", repos = "https://cran.r-project.org")
    library(xgboost, character.only = TRUE)
  }

  # 定义建模变量
  predictors <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  pred_labels <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  categorical <- c("distance_method", "noise_level", "structure", "sample_size")

  # 检查变量存在性
  existing_pred <- predictors[predictors %in% colnames(full_match_train)]
  existing_cat <- categorical[categorical %in% colnames(full_match_train)]

  cat(sprintf("\n连续变量: %s\n", paste(existing_pred, collapse = ", ")))
  cat(sprintf("分类变量: %s\n", paste(existing_cat, collapse = ", ")))

  # 准备训练数据（移除NA）
  model_vars <- c("sample_loss_rate", existing_pred, existing_cat)
  model_data <- full_match_train[complete.cases(full_match_train[, model_vars]), ]
  cat(sprintf("完整训练数据样本量: %d\n", nrow(model_data)))
  
  # 准备测试数据
  test_model_data <- full_match_test[complete.cases(full_match_test[, model_vars]), ]
  cat(sprintf("完整测试数据样本量: %d\n", nrow(test_model_data)))
  
  # 计算训练集均值（用于R²计算）
  train_mean <- mean(model_data$sample_loss_rate)

  # 存储模型结果
  model_results <- list()

  # 对每个连续预测变量建立五种模型
  for (i in 1:length(existing_pred)) {
    pred <- existing_pred[i]
    label <- pred_labels[match(pred, predictors)]

    cat(sprintf("\n========================================\n"))
    cat(sprintf("【%s】建模分析\n", label))
    cat(sprintf("========================================\n"))

    x <- model_data[[pred]]
    y <- model_data$sample_loss_rate
    
    # 准备测试集数据
    x_test <- test_model_data[[pred]]
    y_test <- test_model_data$sample_loss_rate
    n_test <- nrow(test_model_data)
    
    # 计算训练集均值（用于R²计算基准）
    train_mean <- mean(y)

    # 1. 线性模型
    cat("\n--- 模型1: 线性回归 ---\n")
    lm_formula <- as.formula(paste("sample_loss_rate ~", pred, "+", paste(existing_cat, collapse = " + ")))
    lm_model <- lm(lm_formula, data = model_data)
    lm_summary <- summary(lm_model)
    
    # 训练集性能
    lm_train_pred <- predict(lm_model, model_data)
    lm_train_r2 <- 1 - sum((y - lm_train_pred)^2) / sum((y - train_mean)^2)
    lm_train_rmse <- sqrt(mean((y - lm_train_pred)^2))
    lm_train_mae <- mean(abs(y - lm_train_pred))
    
    # 测试集性能
    if (nrow(test_model_data) > 0) {
      lm_test_pred <- predict(lm_model, test_model_data)
      lm_test_r2 <- 1 - sum((y_test - lm_test_pred)^2) / sum((y_test - train_mean)^2)
      lm_test_rmse <- sqrt(mean((y_test - lm_test_pred)^2))
      lm_test_mae <- mean(abs(y_test - lm_test_pred))
      lm_overfitting <- lm_train_r2 - lm_test_r2
    } else {
      lm_test_r2 <- NA
      lm_test_rmse <- NA
      lm_test_mae <- NA
      lm_overfitting <- NA
    }

    cat(sprintf("训练集: R² = %.4f, RMSE = %.4f, MAE = %.4f\n",
                lm_train_r2, lm_train_rmse, lm_train_mae))
    cat(sprintf("测试集: R² = %.4f, RMSE = %.4f, MAE = %.4f\n",
                lm_test_r2, lm_test_rmse, lm_test_mae))
    cat(sprintf("过拟合度: %.4f\n", lm_overfitting))
    cat(sprintf("AIC = %.2f, BIC = %.2f\n", AIC(lm_model), BIC(lm_model)))

    # 2. 多项式模型（2次）
    cat("\n--- 模型2: 多项式回归(2次) ---\n")
    poly_formula <- as.formula(paste("sample_loss_rate ~ poly(", pred, ", 2) +", paste(existing_cat, collapse = " + ")))
    poly_model <- lm(poly_formula, data = model_data)
    poly_summary <- summary(poly_model)
    
    # 训练集性能
    poly_train_pred <- predict(poly_model, model_data)
    poly_train_r2 <- 1 - sum((y - poly_train_pred)^2) / sum((y - train_mean)^2)
    poly_train_rmse <- sqrt(mean((y - poly_train_pred)^2))
    poly_train_mae <- mean(abs(y - poly_train_pred))
    
    # 测试集性能
    if (nrow(test_model_data) > 0) {
      poly_test_pred <- predict(poly_model, test_model_data)
      poly_test_r2 <- 1 - sum((y_test - poly_test_pred)^2) / sum((y_test - train_mean)^2)
      poly_test_rmse <- sqrt(mean((y_test - poly_test_pred)^2))
      poly_test_mae <- mean(abs(y_test - poly_test_pred))
      poly_overfitting <- poly_train_r2 - poly_test_r2
    } else {
      poly_test_r2 <- NA
      poly_test_rmse <- NA
      poly_test_mae <- NA
      poly_overfitting <- NA
    }

    cat(sprintf("训练集: R² = %.4f, RMSE = %.4f, MAE = %.4f\n",
                poly_train_r2, poly_train_rmse, poly_train_mae))
    cat(sprintf("测试集: R² = %.4f, RMSE = %.4f, MAE = %.4f\n",
                poly_test_r2, poly_test_rmse, poly_test_mae))
    cat(sprintf("过拟合度: %.4f\n", poly_overfitting))
    cat(sprintf("AIC = %.2f, BIC = %.2f\n", AIC(poly_model), BIC(poly_model)))

    # 3. GAM模型（平滑样条）
    cat("\n--- 模型3: GAM平滑样条 ---\n")
    gam_formula_str <- paste("sample_loss_rate ~ s(", pred, ", k=10) +", paste(existing_cat, collapse = " + "))
    gam_model <- gam(as.formula(gam_formula_str), data = model_data, method = "REML")
    gam_summary <- summary(gam_model)
    
    # 训练集性能
    gam_train_pred <- predict(gam_model, model_data)
    gam_train_r2 <- 1 - sum((y - gam_train_pred)^2) / sum((y - train_mean)^2)
    gam_train_rmse <- sqrt(mean((y - gam_train_pred)^2))
    gam_train_mae <- mean(abs(y - gam_train_pred))
    
    # 测试集性能
    if (nrow(test_model_data) > 0) {
      gam_test_pred <- predict(gam_model, test_model_data)
      gam_test_r2 <- 1 - sum((y_test - gam_test_pred)^2) / sum((y_test - train_mean)^2)
      gam_test_rmse <- sqrt(mean((y_test - gam_test_pred)^2))
      gam_test_mae <- mean(abs(y_test - gam_test_pred))
      gam_overfitting <- gam_train_r2 - gam_test_r2
    } else {
      gam_test_r2 <- NA
      gam_test_rmse <- NA
      gam_test_mae <- NA
      gam_overfitting <- NA
    }

    cat(sprintf("训练集: R² = %.4f, RMSE = %.4f, MAE = %.4f\n",
                gam_train_r2, gam_train_rmse, gam_train_mae))
    cat(sprintf("测试集: R² = %.4f, RMSE = %.4f, MAE = %.4f\n",
                gam_test_r2, gam_test_rmse, gam_test_mae))
    cat(sprintf("过拟合度: %.4f\n", gam_overfitting))
    cat(sprintf("AIC = %.2f, BIC = %.2f, GCV = %.4f\n", 
                AIC(gam_model), BIC(gam_model), gam_model$gcv.ubre))
    cat(sprintf("GCV = %.4f\n", gam_model$gcv.ubre))

    # 4. 随机森林模型（参照06文件）
    cat("\n--- 模型4: 随机森林 ---\n")
    n_cores <- detectCores()
    rf_formula_str <- paste("sample_loss_rate ~", pred, "+", paste(existing_cat, collapse = " + "))
    
    # 准备测试数据
    complete_test <- test_model_data
    
    # mtry超参数调优（使用OOB）
    cat("\n--- mtry超参数调优（基于OOB） ---\n")
    set.seed(123)
    
    p <- length(existing_cat) + 1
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
        rf_formula_str,
        data = model_data,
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
    
    # 建立最终模型（permutation重要性）
    cat("\n--- 建立最终模型 ---\n")
    set.seed(123)
    
    cat("训练模型(permutation重要性)...\n")
    rf_model <- ranger(
      rf_formula_str,
      data = model_data,
      num.trees = 500,
      mtry = best_mtry,
      importance = "permutation",
      num.threads = n_cores - 1,
      write.forest = TRUE,
      keep.inbag = TRUE
    )
    
    # 训练集性能评估（OOB）
    cat("\n--- 训练集性能评估（OOB） ---\n")
    
    train_pred_oob <- rf_model$predictions
    train_actual <- model_data$sample_loss_rate
    n_train <- nrow(model_data)
    
    # 训练集R²（使用OOB预测，训练集均值作为基准）
    train_r2_oob <- rf_model$r.squared
    train_rmse_oob <- sqrt(rf_model$prediction.error)
    train_mae_oob <- mean(abs(train_actual - train_pred_oob))
    
    # 计算训练集调整R²
    train_adj_r2_oob <- 1 - (1 - train_r2_oob) * (n_train - 1) / (n_train - p - 1)
    
    cat(sprintf("训练集OOB R²: %.4f\n", train_r2_oob))
    cat(sprintf("训练集OOB 调整R²: %.4f\n", train_adj_r2_oob))
    cat(sprintf("训练集OOB RMSE: %.4f\n", train_rmse_oob))
    cat(sprintf("训练集OOB MAE: %.4f\n", train_mae_oob))
    
    # 测试集性能评估
    cat("\n--- 测试集性能评估 ---\n")
    
    test_pred <- predict(rf_model, data = complete_test)$predictions
    test_actual <- complete_test$sample_loss_rate
    n_test <- nrow(complete_test)
    
    # 测试集R²（使用训练集均值作为基准）
    test_r2 <- 1 - sum((test_actual - test_pred)^2) / sum((test_actual - train_mean)^2)
    test_rmse <- sqrt(mean((test_actual - test_pred)^2))
    test_mae <- mean(abs(test_actual - test_pred))
    
    # 计算测试集调整R²
    test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
    
    cat(sprintf("测试集R²: %.4f\n", test_r2))
    cat(sprintf("测试集调整R²: %.4f\n", test_adj_r2))
    cat(sprintf("测试集RMSE: %.4f\n", test_rmse))
    cat(sprintf("测试集MAE: %.4f\n", test_mae))
    
    # 计算过拟合度
    overfitting_degree <- train_r2_oob - test_r2
    cat(sprintf("过拟合度: %.4f\n", overfitting_degree))
    
    # 特征重要性分析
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
    
    # SHAP分析（抽样1000次）
    cat("\n--- SHAP分析（抽样1000次） ---\n")
    
    shap_result <- NULL
    tryCatch({
      # 从训练集中抽样1000个样本用于SHAP分析
      set.seed(123)
      shap_sample_idx <- sample(1:nrow(model_data), min(1000, nrow(model_data)))
      shap_data <- model_data[shap_sample_idx, ]
      
      cat(sprintf("SHAP分析样本量: %d\n", nrow(shap_data)))
      cat("正在计算SHAP值（这可能需要一些时间）...\n")
      
      # 使用kernelshap计算SHAP值
      bg_data <- model_data[sample(1:nrow(model_data), min(100, nrow(model_data))), model_vars[-1]]
      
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
    
    # 残差分析
    cat("\n--- 残差分析 ---\n")
    rf_residuals <- train_actual - train_pred_oob
    rf_std_residuals <- rf_residuals / sd(rf_residuals)
    
    cat(sprintf("残差统计:\n"))
    cat(sprintf("  均值: %.4f (应接近0)\n", mean(rf_residuals)))
    cat(sprintf("  标准差: %.4f\n", sd(rf_residuals)))
    cat(sprintf("  最小值: %.4f\n", min(rf_residuals)))
    cat(sprintf("  最大值: %.4f\n", max(rf_residuals)))
    cat(sprintf("  中位数: %.4f\n", median(rf_residuals)))
    
    # Shapiro-Wilk正态性检验（样本太大时跳过）
    if (length(rf_residuals) <= 5000) {
      shapiro_test <- shapiro.test(rf_residuals)
      cat(sprintf("\nShapiro-Wilk正态性检验: W=%.4f, p=%.4e\n", 
                  shapiro_test$statistic, shapiro_test$p.value))
    } else {
      cat("\n样本量过大，跳过Shapiro-Wilk检验\n")
    }
    
    # 保存随机森林结果
    rf_results <- list(
      indicator = pred,
      indicator_name = label,
      formula = rf_formula_str,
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
      train_data = model_data,
      test_data = complete_test,
      train_pred = train_pred_oob,
      test_pred = test_pred,
      shap_result = shap_result,
      n_train = n_train,
      n_test = n_test,
      n_features = p
    )
    
    # 绘制随机森林完整评估报告图（参照06文件）
    cat(sprintf("\n绘制【%s】随机森林完整评估报告图...\n", label))
    
    # 创建大图（3行2列布局）
    png(file.path(output_dir, sprintf("07_%s_随机森林_完整评估报告.png", label)), 
        width = 1600, height = 2000, res = 150)
    
    # 设置布局
    layout(matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, ncol = 2, byrow = TRUE))
    
    # 1. 预测值 vs 实际值（测试集）
    plot(complete_test$sample_loss_rate, test_pred,
         xlab = "实际值", ylab = "预测值",
         main = sprintf("预测值 vs 实际值（测试集）\nR²=%.3f", test_r2),
         pch = 20, col = rgb(0, 0, 0.8, 0.3))
    abline(0, 1, col = "red", lty = 2, lwd = 2)
    
    # 2. 残差分布（测试集）
    test_residuals <- complete_test$sample_loss_rate - test_pred
    hist(test_residuals, breaks = 50, 
         main = "残差分布（测试集）",
         xlab = "残差", col = "lightblue", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
    
    # 3. 残差Q-Q图（测试集）
    qqnorm(test_residuals, main = "残差Q-Q图（测试集）")
    qqline(test_residuals, col = "red", lwd = 2)
    
    # 4. Permutation重要性（降序）
    imp_data_sorted <- imp_df[order(imp_df$Importance, decreasing = TRUE), ]
    barplot(imp_data_sorted$Importance, names.arg = imp_data_sorted$Variable,
            main = "Permutation重要性", xlab = "重要性",
            col = "steelblue", horiz = TRUE, las = 1)
    
    # 5. SHAP重要性条形图（如果有）
    if (!is.null(shap_result)) {
      tryCatch({
        shap_imp <- colMeans(abs(shap_result$S))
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
    if (!is.null(shap_result)) {
      tryCatch({
        # 使用shapviz的sv_plot绘制标准蜂群图
        sv_plot(shap_result)
        title("SHAP Beeswarm Plot", line = 0.5)
      }, error = function(e) {
        # 如果sv_plot失败，尝试手动绘制标准版
        tryCatch({
          shap_values <- shap_result$S
          X_data <- shap_result$X
          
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
    cat(sprintf("  07_%s_随机森林_完整评估报告.png 已保存\n", label))

    # 5. XGBoost模型
    cat("\n--- 模型5: XGBoost ---\n")
    
    # 准备XGBoost数据（使用独立的训练集和测试集）
    xgb_formula_str <- paste("sample_loss_rate ~", pred, "+", paste(existing_cat, collapse = " + "))
    
    # 训练集
    xgb_matrix_train <- model.matrix(as.formula(xgb_formula_str), data = model_data)
    xgb_x_train <- xgb_matrix_train[, -1]
    xgb_y_train <- y
    
    # 测试集
    if (nrow(test_model_data) > 0) {
      xgb_matrix_test <- model.matrix(as.formula(xgb_formula_str), data = test_model_data)
      xgb_x_test <- xgb_matrix_test[, -1]
      xgb_y_test <- y_test
    } else {
      xgb_x_test <- NULL
      xgb_y_test <- NULL
    }
    
    # 超参数调优（使用5折交叉验证在训练集上进行）
    cat("\n--- XGBoost超参数调优（5折交叉验证） ---\n")
    
    xgb_param_grid <- expand.grid(
      max_depth = c(3, 6, 9),
      eta = c(0.01, 0.1, 0.3),
      subsample = c(0.8, 1.0)
    )
    
    best_cv_rmse <- Inf
    best_xgb_params <- list()
    
    for (j in 1:nrow(xgb_param_grid)) {
      params <- list(
        objective = "reg:squarederror",
        max_depth = xgb_param_grid$max_depth[j],
        eta = xgb_param_grid$eta[j],
        subsample = xgb_param_grid$subsample[j],
        eval_metric = "rmse"
      )
      
      # 创建DMatrix用于交叉验证
      dtrain_cv <- xgb.DMatrix(data = xgb_x_train, label = xgb_y_train)
      
      cv_result <- xgb.cv(
        params = params,
        data = dtrain_cv,
        nrounds = 100,
        nfold = 5,
        early_stopping_rounds = 10,
        verbose = 0
      )
      
      min_rmse <- min(cv_result$evaluation_log$test_rmse_mean)
      best_iter <- which.min(cv_result$evaluation_log$test_rmse_mean)
      
      cat(sprintf("  max_depth=%d, eta=%.2f, subsample=%.1f: CV RMSE=%.4f (最佳轮数=%d)\n",
                  params$max_depth, params$eta, params$subsample, min_rmse, best_iter))
      
      if (min_rmse < best_cv_rmse) {
        best_cv_rmse <- min_rmse
        best_xgb_params <- params
        best_xgb_nrounds <- best_iter
      }
    }
    
    cat(sprintf("\n最优参数: max_depth=%d, eta=%.2f, subsample=%.1f\n",
                best_xgb_params$max_depth, best_xgb_params$eta, best_xgb_params$subsample))
    cat(sprintf("最优CV RMSE: %.4f (轮数: %d)\n", best_cv_rmse, best_xgb_nrounds))
    
    # 使用最优参数训练最终模型
    dtrain <- xgb.DMatrix(data = xgb_x_train, label = xgb_y_train)
    
    if (!is.null(xgb_x_test) && nrow(xgb_x_test) > 0) {
      dtest <- xgb.DMatrix(data = xgb_x_test, label = xgb_y_test)
      xgb_model <- xgb.train(params = best_xgb_params, data = dtrain, nrounds = best_xgb_nrounds,
                             evals = list(train = dtrain, test = dtest),
                             verbose = 0)
    } else {
      xgb_model <- xgb.train(params = best_xgb_params, data = dtrain, nrounds = best_xgb_nrounds,
                             verbose = 0)
    }
    
    # ==================== 训练集性能评估 ====================
    cat("\n--- 训练集性能评估 ---\n")
    xgb_train_pred <- predict(xgb_model, dtrain)
    n_train_xgb <- length(xgb_y_train)
    p_xgb <- ncol(xgb_x_train)
    
    xgb_train_r2 <- 1 - sum((xgb_y_train - xgb_train_pred)^2) / sum((xgb_y_train - mean(xgb_y_train))^2)
    xgb_train_adj_r2 <- 1 - (1 - xgb_train_r2) * (n_train_xgb - 1) / (n_train_xgb - p_xgb - 1)
    xgb_train_rmse <- sqrt(mean((xgb_y_train - xgb_train_pred)^2))
    xgb_train_mae <- mean(abs(xgb_y_train - xgb_train_pred))
    
    cat(sprintf("训练集R² = %.4f, 调整R² = %.4f\n", xgb_train_r2, xgb_train_adj_r2))
    cat(sprintf("训练集RMSE = %.4f, MAE = %.4f\n", xgb_train_rmse, xgb_train_mae))
    
    # ==================== 测试集性能评估 ====================
    cat("\n--- 测试集性能评估 ---\n")
    
    if (!is.null(xgb_x_test) && nrow(xgb_x_test) > 0) {
      xgb_test_pred <- predict(xgb_model, dtest)
      n_test_xgb <- length(xgb_y_test)
      
      # 使用训练集均值作为基准计算R²
      xgb_test_r2 <- 1 - sum((xgb_y_test - xgb_test_pred)^2) / sum((xgb_y_test - mean(xgb_y_train))^2)
      xgb_test_adj_r2 <- 1 - (1 - xgb_test_r2) * (n_test_xgb - 1) / (n_test_xgb - p_xgb - 1)
      xgb_test_rmse <- sqrt(mean((xgb_y_test - xgb_test_pred)^2))
      xgb_test_mae <- mean(abs(xgb_y_test - xgb_test_pred))
      xgb_overfitting <- xgb_train_r2 - xgb_test_r2
      
      cat(sprintf("测试集R² = %.4f, 调整R² = %.4f\n", xgb_test_r2, xgb_test_adj_r2))
      cat(sprintf("测试集RMSE = %.4f, MAE = %.4f\n", xgb_test_rmse, xgb_test_mae))
      cat(sprintf("过拟合度: %.4f\n", xgb_overfitting))
    } else {
      cat("警告：测试集无有效数据，跳过测试集评估\n")
      xgb_test_r2 <- NA
      xgb_test_adj_r2 <- NA
      xgb_test_rmse <- NA
      xgb_test_mae <- NA
      xgb_overfitting <- NA
    }

    # 模型对比（包含所有5种模型）
    cat("\n--- 模型对比 ---\n")
    comparison <- data.frame(
      模型 = c("线性回归", "多项式回归(2次)", "GAM平滑样条", "随机森林", "XGBoost"),
      训练R方 = c(lm_train_r2, poly_train_r2, gam_train_r2, train_r2_oob, xgb_train_r2),
      测试R方 = c(lm_test_r2, poly_test_r2, gam_test_r2, test_r2, xgb_test_r2),
      训练调整R方 = c(lm_summary$adj.r.squared, poly_summary$adj.r.squared, gam_summary$r.sq, train_adj_r2_oob, xgb_train_adj_r2),
      测试调整R方 = c(lm_test_r2, poly_test_r2, gam_test_r2, test_adj_r2, xgb_test_adj_r2),
      训练RMSE = c(lm_train_rmse, poly_train_rmse, gam_train_rmse, train_rmse_oob, xgb_train_rmse),
      测试RMSE = c(lm_test_rmse, poly_test_rmse, gam_test_rmse, test_rmse, xgb_test_rmse),
      测试MAE = c(lm_test_mae, poly_test_mae, gam_test_mae, test_mae, xgb_test_mae),
      过拟合度 = c(lm_overfitting, poly_overfitting, gam_overfitting, overfitting_degree, xgb_overfitting),
      AIC = c(AIC(lm_model), AIC(poly_model), AIC(gam_model), NA, NA),
      BIC = c(BIC(lm_model), BIC(poly_model), BIC(gam_model), NA, NA)
    )
    print(comparison, row.names = FALSE)

    # 选择最佳模型（基于测试集R²）
    model_test_r2 <- c(lm_test_r2, poly_test_r2, gam_test_r2, test_r2, xgb_test_r2)
    best_idx <- which.max(model_test_r2)
    best_model_name <- c("线性回归", "多项式回归", "GAM", "随机森林", "XGBoost")[best_idx]
    cat(sprintf("\n→ 最佳模型: %s (测试集R² = %.4f)\n", best_model_name, model_test_r2[best_idx]))

    # 模型诊断图
    cat("\n--- 生成模型诊断图 ---\n")

    # 根据最佳模型生成拟合图
    if (best_idx == 1) {
      best_model <- lm_model
      pred_values <- lm_test_pred
      y_plot <- y_test
      x_plot <- x_test
    } else if (best_idx == 2) {
      best_model <- poly_model
      pred_values <- poly_test_pred
      y_plot <- y_test
      x_plot <- x_test
    } else if (best_idx == 3) {
      best_model <- gam_model
      pred_values <- gam_test_pred
      y_plot <- y_test
      x_plot <- x_test
    } else if (best_idx == 4) {
      best_model <- rf_model
      pred_values <- test_pred
      y_plot <- test_actual
      x_plot <- complete_test[[pred]]
    } else {
      best_model <- xgb_model
      pred_values <- xgb_test_pred
      y_plot <- xgb_y_test
      x_plot <- xgb_x_test[, 1]
    }

    residuals <- y_plot - pred_values

    # 创建诊断图数据
    diag_data <- data.frame(
      实际值 = y_plot,
      预测值 = pred_values,
      残差 = residuals,
      标准化残差 = scale(residuals)
    )

    # 1. 拟合曲线图
    plot_data <- data.frame(x = x_plot, y = y_plot, pred = pred_values)
    plot_data <- plot_data[order(plot_data$x), ]

    p_fit <- ggplot(plot_data, aes(x = x, y = y)) +
      geom_point(alpha = 0.3, color = "steelblue", size = 0.8) +
      geom_line(aes(y = pred), color = "red", linewidth = 1) +
      labs(
        title = sprintf("%s - %s拟合曲线", label, best_model_name),
        subtitle = sprintf("测试集R² = %.4f, 测试RMSE = %.4f", comparison$测试R方[best_idx], comparison$测试RMSE[best_idx]),
        x = label,
        y = "样本量损失率"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 10, color = "red")
      )

    # 2. 预测值vs实际值
    p_pred <- ggplot(diag_data, aes(x = 实际值, y = 预测值)) +
      geom_point(alpha = 0.3, color = "steelblue", size = 0.8) +
      geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
      labs(
        title = "预测值 vs 实际值",
        x = "实际值",
        y = "预测值"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, size = 12, face = "bold"))

    # 3. 残差图
    p_resid <- ggplot(diag_data, aes(x = 预测值, y = 残差)) +
      geom_point(alpha = 0.3, color = "steelblue", size = 0.8) +
      geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
      geom_smooth(method = "lm", formula = y ~ x, color = "red", se = FALSE, linewidth = 0.5) +
      labs(title = "残差 vs 预测值", x = "预测值", y = "残差") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, size = 12, face = "bold"))

    # 4. 残差分布
    p_resid_hist <- ggplot(diag_data, aes(x = 残差)) +
      geom_histogram(aes(y = after_stat(density)), bins = 30,
                     fill = "steelblue", alpha = 0.7, color = "white") +
      geom_density(color = "red", linewidth = 1) +
      geom_vline(xintercept = 0, color = "red", linetype = "dashed") +
      labs(title = "残差分布", x = "残差", y = "密度") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, size = 12, face = "bold"))

    # 组合诊断图
    # 安全检查：确保所有图形对象都有效
    if (!is.null(p_fit) && !is.null(p_pred) && !is.null(p_resid) && !is.null(p_resid_hist)) {
      # 使用ggarrange替代grid.arrange（更稳定）
      if (require("ggpubr", character.only = TRUE)) {
        diag_combined <- ggarrange(p_fit, p_pred, p_resid, p_resid_hist,
                                    ncol = 2, nrow = 2,
                                    common.legend = FALSE)
        diag_combined <- annotate_figure(diag_combined, 
                                          top = text_grob(sprintf("%s - %s模型诊断", label, best_model_name), 
                                                          face = "bold", size = 14))
      } else {
        # 回退到grid.arrange，但不使用textGrob
        diag_combined <- grid.arrange(p_fit, p_pred, p_resid, p_resid_hist,
                                       ncol = 2,
                                       top = sprintf("%s - %s模型诊断", label, best_model_name))
      }
    } else {
      cat("警告：某些诊断图为空，跳过保存\n")
      diag_combined <- NULL
    }

    if (!is.null(diag_combined)) {
      ggsave(file.path(output_dir, sprintf("07_%s_%s模型诊断.png", label, best_model_name)),
             diag_combined, width = 12, height = 10, dpi = 100)
      cat(sprintf("模型诊断图已保存: 07_%s_%s模型诊断.png\n", label, best_model_name))
    }

    # 保存结果
    model_results[[pred]] <- list(
      变量名 = label,
      线性模型 = list(
        model = lm_model, 
        summary = lm_summary, 
        AIC = AIC(lm_model), 
        BIC = BIC(lm_model),
        train_r2 = lm_train_r2,
        test_r2 = lm_test_r2,
        train_rmse = lm_train_rmse,
        test_rmse = lm_test_rmse,
        train_mae = lm_train_mae,
        test_mae = lm_test_mae,
        overfitting = lm_overfitting
      ),
      多项式模型 = list(
        model = poly_model, 
        summary = poly_summary, 
        AIC = AIC(poly_model), 
        BIC = BIC(poly_model),
        train_r2 = poly_train_r2,
        test_r2 = poly_test_r2,
        train_rmse = poly_train_rmse,
        test_rmse = poly_test_rmse,
        train_mae = poly_train_mae,
        test_mae = poly_test_mae,
        overfitting = poly_overfitting
      ),
      GAM模型 = list(
        model = gam_model, 
        summary = gam_summary, 
        AIC = AIC(gam_model), 
        BIC = BIC(gam_model),
        train_r2 = gam_train_r2,
        test_r2 = gam_test_r2,
        train_rmse = gam_train_rmse,
        test_rmse = gam_test_rmse,
        train_mae = gam_train_mae,
        test_mae = gam_test_mae,
        overfitting = gam_overfitting
      ),
      随机森林 = rf_results,
      XGBoost = list(
        model = xgb_model,
        train_r2 = xgb_train_r2,
        test_r2 = xgb_test_r2,
        train_adj_r2 = xgb_train_adj_r2,
        test_adj_r2 = xgb_test_adj_r2,
        train_rmse = xgb_train_rmse,
        test_rmse = xgb_test_rmse,
        train_mae = xgb_train_mae,
        test_mae = xgb_test_mae,
        overfitting = xgb_overfitting
      ),
      最佳模型 = best_model_name,
      对比表 = comparison
    )
  }

  # 汇总所有变量的最佳模型
  cat("\n========================================\n")
  cat("完全匹配组建模汇总\n")
  cat("========================================\n")

  summary_table <- data.frame(
    预测变量 = sapply(model_results, function(x) x$变量名),
    最佳模型 = sapply(model_results, function(x) x$最佳模型),
    线性_训练R2 = sapply(model_results, function(x) round(x$线性模型$train_r2, 4)),
    线性_测试R2 = sapply(model_results, function(x) round(x$线性模型$test_r2, 4)),
    多项式_训练R2 = sapply(model_results, function(x) round(x$多项式模型$train_r2, 4)),
    多项式_测试R2 = sapply(model_results, function(x) round(x$多项式模型$test_r2, 4)),
    GAM_训练R2 = sapply(model_results, function(x) round(x$GAM模型$train_r2, 4)),
    GAM_测试R2 = sapply(model_results, function(x) round(x$GAM模型$test_r2, 4)),
    随机森林_训练R2 = sapply(model_results, function(x) round(x$随机森林$train_r2_oob, 4)),
    随机森林_测试R2 = sapply(model_results, function(x) round(x$随机森林$test_r2, 4)),
    XGBoost_训练R2 = sapply(model_results, function(x) round(x$XGBoost$train_r2, 4)),
    XGBoost_测试R2 = sapply(model_results, function(x) round(x$XGBoost$test_r2, 4)),
    stringsAsFactors = FALSE
  )
  print(summary_table, row.names = FALSE)

  # 添加到全局模型参数汇总表（仅最佳模型）
  if (exists("add_model_to_comparison")) {
    cat("\n将完全匹配组最佳模型参数添加到全局汇总表...\n")
    for (pred in names(model_results)) {
      result <- model_results[[pred]]
      best_model <- result$最佳模型
      
      # 根据最佳模型类型，提取对应参数
      if (best_model == "线性回归") {
        add_model_to_comparison(
          Model_Type = "完全匹配组-线性回归",
          Predictor = result$变量名,
          Sample_Condition = "完全匹配组",
          Train_R2 = result$线性模型$train_r2,
          Test_R2 = result$线性模型$test_r2,
          Train_AdjR2 = result$线性模型$summary$adj.r.squared,
          Test_AdjR2 = result$线性模型$test_r2,
          Train_RMSE = result$线性模型$train_rmse,
          Test_RMSE = result$线性模型$test_rmse,
          Train_MAE = result$线性模型$train_mae,
          Test_MAE = result$线性模型$test_mae,
          Overfitting_Degree = result$线性模型$overfitting,
          CV_R2 = NA,
          OOB_R2 = NA
        )
      } else if (best_model == "多项式回归") {
        add_model_to_comparison(
          Model_Type = "完全匹配组-多项式回归",
          Predictor = result$变量名,
          Sample_Condition = "完全匹配组",
          Train_R2 = result$多项式模型$train_r2,
          Test_R2 = result$多项式模型$test_r2,
          Train_AdjR2 = result$多项式模型$summary$adj.r.squared,
          Test_AdjR2 = result$多项式模型$test_r2,
          Train_RMSE = result$多项式模型$train_rmse,
          Test_RMSE = result$多项式模型$test_rmse,
          Train_MAE = result$多项式模型$train_mae,
          Test_MAE = result$多项式模型$test_mae,
          Overfitting_Degree = result$多项式模型$overfitting,
          CV_R2 = NA,
          OOB_R2 = NA
        )
      } else if (best_model == "GAM") {
        add_model_to_comparison(
          Model_Type = "完全匹配组-GAM",
          Predictor = result$变量名,
          Sample_Condition = "完全匹配组",
          Train_R2 = result$GAM模型$train_r2,
          Test_R2 = result$GAM模型$test_r2,
          Train_AdjR2 = result$GAM模型$summary$r.sq,
          Test_AdjR2 = result$GAM模型$test_r2,
          Train_RMSE = result$GAM模型$train_rmse,
          Test_RMSE = result$GAM模型$test_rmse,
          Train_MAE = result$GAM模型$train_mae,
          Test_MAE = result$GAM模型$test_mae,
          Overfitting_Degree = result$GAM模型$overfitting,
          CV_R2 = NA,
          OOB_R2 = NA
        )
      } else if (best_model == "随机森林") {
        rf_params <- list(
          test_r2 = ifelse(is.null(result$随机森林$test_r2), NA, result$随机森林$test_r2),
          test_adj_r2 = ifelse(is.null(result$随机森林$test_adj_r2), NA, result$随机森林$test_adj_r2),
          test_rmse = ifelse(is.null(result$随机森林$test_rmse), NA, result$随机森林$test_rmse),
          test_mae = ifelse(is.null(result$随机森林$test_mae), NA, result$随机森林$test_mae),
          train_r2_oob = ifelse(is.null(result$随机森林$train_r2_oob), NA, result$随机森林$train_r2_oob),
          train_adj_r2_oob = ifelse(is.null(result$随机森林$train_adj_r2_oob), NA, result$随机森林$train_adj_r2_oob),
          train_rmse_oob = ifelse(is.null(result$随机森林$train_rmse_oob), NA, result$随机森林$train_rmse_oob),
          train_mae_oob = ifelse(is.null(result$随机森林$train_mae_oob), NA, result$随机森林$train_mae_oob),
          overfitting_degree = ifelse(is.null(result$随机森林$overfitting_degree), NA, result$随机森林$overfitting_degree)
        )
        
        add_model_to_comparison(
          Model_Type = "完全匹配组-随机森林",
          Predictor = result$变量名,
          Sample_Condition = "完全匹配组",
          Train_R2 = rf_params$train_r2_oob,
          Test_R2 = rf_params$test_r2,
          Train_AdjR2 = rf_params$train_adj_r2_oob,
          Test_AdjR2 = rf_params$test_adj_r2,
          Train_RMSE = rf_params$train_rmse_oob,
          Test_RMSE = rf_params$test_rmse,
          Train_MAE = rf_params$train_mae_oob,
          Test_MAE = rf_params$test_mae,
          Overfitting_Degree = rf_params$overfitting_degree,
          CV_R2 = NA,
          OOB_R2 = rf_params$train_r2_oob
        )
      } else if (best_model == "XGBoost") {
        xgb_params <- list(
          test_r2 = ifelse(is.null(result$XGBoost$test_r2), NA, result$XGBoost$test_r2),
          test_adj_r2 = ifelse(is.null(result$XGBoost$test_adj_r2), NA, result$XGBoost$test_adj_r2),
          test_rmse = ifelse(is.null(result$XGBoost$test_rmse), NA, result$XGBoost$test_rmse),
          test_mae = ifelse(is.null(result$XGBoost$test_mae), NA, result$XGBoost$test_mae),
          train_r2 = ifelse(is.null(result$XGBoost$train_r2), NA, result$XGBoost$train_r2),
          train_rmse = ifelse(is.null(result$XGBoost$train_rmse), NA, result$XGBoost$train_rmse)
        )
        
        add_model_to_comparison(
          Model_Type = "完全匹配组-XGBoost",
          Predictor = result$变量名,
          Sample_Condition = "完全匹配组",
          Train_R2 = xgb_params$train_r2,
          Test_R2 = xgb_params$test_r2,
          Train_AdjR2 = xgb_params$test_adj_r2,
          Test_AdjR2 = xgb_params$test_adj_r2,
          Train_RMSE = xgb_params$train_rmse,
          Test_RMSE = xgb_params$test_rmse,
          Train_MAE = xgb_params$test_mae,
          Test_MAE = xgb_params$test_mae,
          Overfitting_Degree = xgb_params$train_r2 - xgb_params$test_r2,
          CV_R2 = NA,
          OOB_R2 = NA
        )
      }
    }
    cat("完全匹配组最佳模型参数已添加到全局汇总表\n")
  }

  # 保存结果到全局环境
  assign("full_match_model_results", model_results, envir = .GlobalEnv)
  cat("\n完全匹配组建模结果已保存到 full_match_model_results\n")

  return(list(
    linear_models = model_results
  ))
}

# 清理本程序的模型记录（防止重复运行堆积数据）
cleanup_model_comparison <- function() {
  if (exists("model_comparison_table")) {
    cat("========================================\n")
    cat("清理模型参数汇总表中的旧记录\n")
    cat("========================================\n")
    
    # 本程序生成的模型类型
    model_types_to_remove <- c("分层LASSO回归(1:1匹配)", "分层LASSO回归(完全匹配)", "分层LASSO回归(最大比例匹配)",
                                "完全匹配组-线性回归", "完全匹配组-多项式回归", "完全匹配组-GAM", 
                                "完全匹配组-随机森林", "完全匹配组-XGBoost")
    
    # 记录清理前的行数
    n_before <- nrow(model_comparison_table)
    
    # 删除本程序的模型记录
    model_comparison_table <<- model_comparison_table[
      !(model_comparison_table$Model_Type %in% model_types_to_remove), 
    ]
    
    n_after <- nrow(model_comparison_table)
    n_removed <- n_before - n_after
    
    if (n_removed > 0) {
      cat(sprintf("已清理 %d 条旧记录\n", n_removed))
    } else {
      cat("未发现需要清理的旧记录\n")
    }
    cat(sprintf("当前汇总表记录数: %d\n\n", n_after))
  }
}

# 主函数
main <- function() {
  cat("开始探索低值样本关系建模分析（训练集版本）...\n\n")
  
  # 检查数据
  if (!check_data_existence()) {
    return(NULL)
  }
  
  # 清理旧记录
  cleanup_model_comparison()
  
  # 使用psm_all_data_split，提取训练集
  data <- psm_all_data_split
  train_data <- data[data$dataset_type == "训练集", ]
  test_data <- data[data$dataset_type == "测试集", ]
  
  cat(sprintf("数据划分情况:\n"))
  cat(sprintf("  总样本量: %d\n", nrow(data)))
  cat(sprintf("  训练集: %d (%.1f%%)\n", nrow(train_data), 100 * nrow(train_data) / nrow(data)))
  cat(sprintf("  测试集: %d (%.1f%%)\n", nrow(test_data), 100 * nrow(test_data) / nrow(data)))
  cat("\n注意：所有建模分析仅在训练集上进行\n\n")
  
  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 综合探索低值样本与所有变量的关系（使用训练集）
  explore_low_values_comprehensive(train_data, threshold = 10)
  
  # 绘制不同匹配比例下的样本量损失率分布（使用训练集）
  plot_loss_rate_by_ratio_type(train_data)
  
  # 绘制完全匹配组所有变量与样本量损失率的散点图（使用训练集）
  plot_full_match_scatter_comprehensive(train_data)
  
  # 分层LASSO回归建模（使用训练集训练 + 测试集评估）
  stratified_results <- build_stratified_lasso_models(train_data, test_data)
  
  # 完全匹配组建模（使用训练集，包含多项式+GAM+随机森林+XGBoost）
  full_match_results <- build_full_match_models(train_data, test_data)
  
  cat("\n========================================\n")
  cat("探索低值样本关系建模分析完成\n")
  cat("========================================\n")
  
  # 关闭日志
  sink()
  close(log_con)
  cat("\n日志文件已保存:", log_file, "\n")
  
  return(list(
    stratified_lasso = stratified_results,
    full_match = full_match_results
  ))
}

# 运行主函数
exploration_results <- main()
