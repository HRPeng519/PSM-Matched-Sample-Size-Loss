# 07平衡数据建模.R
# 功能：筛选平衡数据后进行建模分析
# 1. 按样本量分层筛选符合平衡性标准的数据
# 2. 8:2分层划分训练集和测试集
# 3. 相关性分析、交互效应分析
# 4. 多元线性回归（含交互项和平方项）
# 5. ranger随机森林模型
# 6. LASSO回归模型

# ==================== 模型参数汇总表（全局变量）====================
# 初始化模型参数汇总表
if (!exists("model_comparison_table")) {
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
  cat("已创建全局模型参数汇总表: model_comparison_table\n")
} else {
  cat("检测到已存在的表格，保留已有数据并追加新模型...\n")
  cat(sprintf("当前表格已有 %d 条记录\n", nrow(model_comparison_table)))
}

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

  # 检查是否已存在相同模型类型、预测指标和样本条件的记录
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

# 设置输出目录
output_dir <- "c:/Users/30402/Desktop/download/毕设(1)(1)(1)(1)(1)(1)(1)/画图"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("创建输出目录:", output_dir, "\n")
}

# 设置日志文件路径
log_dir <- "c:/Users/30402/Desktop/download/毕设(1)(1)(1)(1)(1)(1)(1)/程序"
log_file <- file.path(log_dir, paste0("07平衡数据建模日志_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))

# 重定向输出到日志文件
log_con <- file(log_file, open = "wt")
sink(log_con, split = TRUE)
cat("========================================\n")
cat("07 平衡数据建模分析日志\n")
cat("开始时间:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("========================================\n\n")

# 安装并加载必要的包
install_if_missing <- function(packages) {
  for (pkg in packages) {
    if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
      cat(sprintf("正在安装 %s...\n", pkg))
      install.packages(pkg, repos = "https://cran.r-project.org")
      library(pkg, character.only = TRUE)
    }
  }
}

required_packages <- c("ggplot2", "dplyr", "broom", "car", "ranger", "doParallel", 
                       "gridExtra", "grid", "reshape2", "moments", "shapviz", "kernelshap")
install_if_missing(required_packages)

# ==================== 平衡性标准设置 ====================

# 根据样本量设置平衡性标准
get_balance_thresholds <- function(sample_size) {
  
  # 将样本量转换为数值
  n <- as.numeric(as.character(sample_size))
  
  # SMD按样本量分层，方差比使用统一标准
  if (n <= 500) {
    # 小样本：SMD适当放宽
    mean_smd_th <- 0.15
    max_smd_th <- 0.25
    level <- "小样本标准"
    
  } else if (n <= 1000) {
    # 中等样本：SMD适中标准
    mean_smd_th <- 0.12
    max_smd_th <- 0.22
    level <- "中等样本标准"
    
  } else {
    # 大样本：SMD严格标准
    mean_smd_th <- 0.10
    max_smd_th <- 0.20
    level <- "大样本标准"
  }
  
  # 方差比统一使用宽松标准
  thresholds <- list(
    mean_smd = mean_smd_th,
    max_smd = max_smd_th,
    vr_lower = 0.67,      # 统一标准
    vr_upper = 1.50       # 统一标准
  )
  
  return(list(thresholds = thresholds, level = level))
}

# ==================== 数据筛选函数 ====================

# 筛选符合平衡性标准的数据
filter_balanced_data <- function(data) {
  cat("========================================\n")
  cat("按样本量分层筛选平衡数据\n")
  cat("========================================\n\n")
  
  # 检查必要的变量是否存在
  required_vars <- c("sample_size", "mean_smd", "max_smd", "mean_variance_ratio")
  missing_vars <- required_vars[!required_vars %in% colnames(data)]
  
  if (length(missing_vars) > 0) {
    cat("错误：数据缺少必要变量:\n")
    cat(paste(missing_vars, collapse = ", "), "\n")
    return(NULL)
  }
  
  # 获取所有样本量水平
  sample_sizes <- unique(data$sample_size)
  cat(sprintf("发现 %d 种样本量水平: %s\n\n", 
              length(sample_sizes), 
              paste(sample_sizes, collapse = ", ")))
  
  # 存储各层筛选结果
  filtered_results <- list()
  summary_stats <- data.frame()
  
  # 按样本量分层处理
  for (ss in sample_sizes) {
    cat(sprintf("\n----------------------------------------\n"))
    cat(sprintf("【样本量: %s】\n", ss))
    cat(sprintf("----------------------------------------\n"))
    
    # 获取该样本量的数据
    subset_data <- data[data$sample_size == ss, ]
    n_total <- nrow(subset_data)
    
    cat(sprintf("该层总样本数: %d\n", n_total))
    
    # 获取平衡性标准
    balance_std <- get_balance_thresholds(ss)
    th <- balance_std$thresholds
    
    cat(sprintf("应用标准: %s\n", balance_std$level))
    cat(sprintf("  - 平均SMD ≤ %.2f\n", th$mean_smd))
    cat(sprintf("  - 最大SMD ≤ %.2f\n", th$max_smd))
    cat(sprintf("  - 平均方差比: %.2f - %.2f\n", th$vr_lower, th$vr_upper))
    
    # 筛选条件
    condition <- with(subset_data, 
                      mean_smd <= th$mean_smd & 
                      max_smd <= th$max_smd & 
                      mean_variance_ratio >= th$vr_lower & 
                      mean_variance_ratio <= th$vr_upper)
    
    # 筛选后的数据
    balanced_subset <- subset_data[condition, ]
    n_balanced <- nrow(balanced_subset)
    
    cat(sprintf("\n筛选结果:\n"))
    cat(sprintf("  - 符合标准: %d (%.1f%%)\n", 
                n_balanced, 100 * n_balanced / n_total))
    cat(sprintf("  - 不符合标准: %d (%.1f%%)\n", 
                n_total - n_balanced, 100 * (n_total - n_balanced) / n_total))
    
    # 存储结果
    if (n_balanced > 0) {
      filtered_results[[as.character(ss)]] <- balanced_subset
      
      # 记录统计信息
      summary_stats <- rbind(summary_stats, data.frame(
        样本量 = ss,
        总样本数 = n_total,
        平衡样本数 = n_balanced,
        筛选比例 = sprintf("%.1f%%", 100 * n_balanced / n_total),
        平均SMD范围 = sprintf("%.3f - %.3f", 
                              min(balanced_subset$mean_smd, na.rm = TRUE),
                              max(balanced_subset$mean_smd, na.rm = TRUE)),
        最大SMD范围 = sprintf("%.3f - %.3f",
                              min(balanced_subset$max_smd, na.rm = TRUE),
                              max(balanced_subset$max_smd, na.rm = TRUE)),
        方差比范围 = sprintf("%.3f - %.3f",
                             min(balanced_subset$mean_variance_ratio, na.rm = TRUE),
                             max(balanced_subset$mean_variance_ratio, na.rm = TRUE)),
        标准类型 = balance_std$level,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # 合并所有筛选后的数据
  if (length(filtered_results) > 0) {
    balanced_data <- do.call(rbind, filtered_results)
    cat(sprintf("\n\n========================================\n"))
    cat("筛选完成汇总\n")
    cat("========================================\n")
    cat(sprintf("原始数据总行数: %d\n", nrow(data)))
    cat(sprintf("筛选后数据总行数: %d\n", nrow(balanced_data)))
    cat(sprintf("总体筛选比例: %.1f%%\n", 100 * nrow(balanced_data) / nrow(data)))
    
    return(list(
      balanced_data = balanced_data,
      summary = summary_stats,
      by_sample_size = filtered_results
    ))
  } else {
    cat("\n警告：没有数据符合平衡性标准\n")
    return(NULL)
  }
}

# ==================== 数据分层划分函数 ====================

# 8:2分层划分训练集和测试集
split_train_test <- function(data, train_ratio = 0.8, seed = 123) {
  cat("\n========================================\n")
  cat("数据分层划分（8:2训练测试集）\n")
  cat("========================================\n")
  
  set.seed(seed)
  
  # 按样本量分层
  sample_sizes <- unique(data$sample_size)
  train_data_list <- list()
  test_data_list <- list()
  
  for (ss in sample_sizes) {
    subset_data <- data[data$sample_size == ss, ]
    n_subset <- nrow(subset_data)
    
    # 计算训练集样本数
    n_train <- round(n_subset * train_ratio)
    
    # 随机抽样
    train_idx <- sample(1:n_subset, n_train)
    
    train_subset <- subset_data[train_idx, ]
    test_subset <- subset_data[-train_idx, ]
    
    train_data_list[[as.character(ss)]] <- train_subset
    test_data_list[[as.character(ss)]] <- test_subset
    
    cat(sprintf("样本量 %s: 总样本 %d, 训练集 %d, 测试集 %d\n", 
                ss, n_subset, nrow(train_subset), nrow(test_subset)))
  }
  
  # 合并
  train_data <- do.call(rbind, train_data_list)
  test_data <- do.call(rbind, test_data_list)
  
  # 添加数据集类型标识
  train_data$dataset_type <- "训练集"
  test_data$dataset_type <- "测试集"
  
  cat(sprintf("\n总数据划分:\n"))
  cat(sprintf("  训练集: %d (%.1f%%)\n", nrow(train_data), 100 * nrow(train_data) / nrow(data)))
  cat(sprintf("  测试集: %d (%.1f%%)\n", nrow(test_data), 100 * nrow(test_data) / nrow(data)))
  
  return(list(train = train_data, test = test_data))
}

# ==================== 相关性分析 ====================

correlation_analysis <- function(train_data) {
  cat("\n========================================\n")
  cat("1. 预测性能与样本量损失率的相关性分析\n")
  cat("========================================\n")
  
  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  correlation_results <- data.frame()
  
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (indicator %in% colnames(train_data) && "sample_loss_rate" %in% colnames(train_data)) {
      # 计算相关系数
      corr_test <- cor.test(train_data[[indicator]], train_data$sample_loss_rate, use = "complete.obs")
      
      correlation <- corr_test$estimate
      p_value <- corr_test$p.value
      
      # 判断显著性
      significance <- ifelse(p_value < 0.001, "***",
                            ifelse(p_value < 0.01, "**",
                                   ifelse(p_value < 0.05, "*", "ns")))
      
      cat(sprintf("\n%s 与样本量损失率:\n", name))
      cat(sprintf("  相关系数: %.4f\n", correlation))
      cat(sprintf("  p值: %.4e\n", p_value))
      cat(sprintf("  显著性: %s\n", significance))
      
      correlation_results <- rbind(correlation_results, data.frame(
        预测性能指标 = name,
        相关系数 = round(correlation, 4),
        p值 = format(p_value, scientific = TRUE, digits = 4),
        显著性 = significance
      ))
    }
  }
  
  cat("\n显著性标注: *** p<0.001, ** p<0.01, * p<0.05, ns 不显著\n")
  
  return(correlation_results)
}

# ==================== 交互效应分析 ====================

interaction_analysis <- function(train_data) {
  cat("\n========================================\n")
  cat("2. 交互效应分析\n")
  cat("========================================\n")
  
  # 定义预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 定义其他因素（不包括matching_method）
  other_factors <- c("distance_method", "noise_level", "structure", "sample_size", "ratio_type")
  available_factors <- other_factors[other_factors %in% colnames(train_data)]
  
  cat("训练数据维度:", nrow(train_data), "行 ×", ncol(train_data), "列\n")
  cat("训练数据列名:", paste(colnames(train_data), collapse = ", "), "\n\n")
  cat("其他因素:", paste(available_factors, collapse = ", "), "\n")
  cat("注意：不包括 matching_method\n\n")
  
  # 检查预测性能指标是否存在
  cat("检查预测性能指标是否存在:\n")
  for (i in 1:length(performance_indicators)) {
    exists_flag <- performance_indicators[i] %in% colnames(train_data)
    cat(sprintf("  %s (%s): %s\n", indicator_names[i], performance_indicators[i], ifelse(exists_flag, "存在", "不存在")))
  }
  cat("\n")
  
  # 存储所有显著的交互项
  significant_interactions <- list()
  
  # 2.1 预测性能与其他因素的交互效应
  cat("\n--- 2.1 预测性能与其他因素的交互效应 ---\n")
  
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (!(indicator %in% colnames(train_data))) {
      cat(sprintf("\n【%s】: 变量不存在，跳过\n", name))
      next
    }
    
    cat(sprintf("\n【%s】: 开始分析...\n", name))
    
    for (factor in available_factors) {
      if (!(factor %in% colnames(train_data))) {
        cat(sprintf("  因素 %s 不存在，跳过\n", factor))
        next
      }
      
      # 构建包含交互项的模型
      formula_str <- paste("sample_loss_rate ~", indicator, "*", factor)
      cat(sprintf("  检验公式: %s\n", formula_str))
      
      tryCatch({
        formula <- as.formula(formula_str)
        model <- lm(formula, data = train_data)
        model_summary <- summary(model)
        
        # 提取交互项的p值
        coef_names <- rownames(model_summary$coefficients)
        
        cat(sprintf("    模型系数名: %s\n", paste(coef_names, collapse = ", ")))
        
        # 查找所有包含 "indicator:factor" 模式的交互项
        # 模式1: indicator:factorLevel (连续:分类)
        # 模式2: indicator:factor (连续:连续)
        interaction_pattern <- paste0("^", indicator, ":", factor)
        interaction_terms <- coef_names[grepl(interaction_pattern, coef_names)]
        
        cat(sprintf("    查找模式: %s\n", interaction_pattern))
        cat(sprintf("    找到交互项 (%d个): %s\n", length(interaction_terms), paste(interaction_terms, collapse = ", ")))
        
        # 检查是否有任何交互项显著
        found_significant <- FALSE
        for (interaction_term in interaction_terms) {
          p_value <- model_summary$coefficients[interaction_term, "Pr(>|t|)"]
          
          significance <- ifelse(p_value < 0.001, "***",
                                ifelse(p_value < 0.01, "**",
                                       ifelse(p_value < 0.05, "*", "ns")))
          
          cat(sprintf("    >>> %s: p = %.4e %s\n", interaction_term, p_value, significance))
          
          # 记录显著交互项（只要有一个水平显著就记录整个交互）
          if (p_value < 0.05 && !found_significant) {
            found_significant <- TRUE
            significant_interactions[[length(significant_interactions) + 1]] <- list(
              type = "性能×因素",
              var1 = indicator,
              var2 = factor,
              p_value = p_value,
              name1 = name,
              name2 = factor
            )
          }
        }
        
        if (length(interaction_terms) == 0) {
          cat(sprintf("    警告：未找到交互项 %s:%s\n", indicator, factor))
        }
      }, error = function(e) {
        cat(sprintf("    错误：%s × %s 分析失败 - %s\n", name, factor, e$message))
      })
    }
  }
  
  # 2.2 其他因素之间的交互效应
  cat("\n--- 2.2 其他因素之间的交互效应 ---\n")
  cat(sprintf("可用因素数量: %d\n", length(available_factors)))
  
  n_factors <- length(available_factors)
  if (n_factors >= 2) {
    for (i in 1:(n_factors - 1)) {
      for (j in (i + 1):n_factors) {
        factor1 <- available_factors[i]
        factor2 <- available_factors[j]
        
        formula_str <- paste("sample_loss_rate ~", factor1, "*", factor2)
        cat(sprintf("  检验公式: %s\n", formula_str))
        
        tryCatch({
          formula <- as.formula(formula_str)
          model <- lm(formula, data = train_data)
          model_summary <- summary(model)
          
          coef_names <- rownames(model_summary$coefficients)
          
          cat(sprintf("    模型系数名: %s\n", paste(coef_names, collapse = ", ")))
          
          # 查找所有包含 factor1 和 factor2 的交互项
          # 模式1: factor1:factor2Level (连续:分类)
          # 模式2: factor1Level:factor2Level (分类:分类)
          # 模式3: factor1Level:factor2 (分类:连续)
          interaction_pattern1 <- paste0("^", factor1, ":", factor2)  # 连续:分类
          interaction_pattern2 <- paste0("^", factor1, "[^:]*:", factor2)  # 分类:分类或分类:连续
          interaction_pattern3 <- paste0(":", factor2, "$")  # 以factor2结尾
          
          interaction_terms <- coef_names[
            grepl(interaction_pattern1, coef_names) | 
            grepl(interaction_pattern2, coef_names)
          ]
          
          cat(sprintf("    找到交互项: %s\n", paste(interaction_terms, collapse = ", ")))
          
          # 检查是否有任何交互项显著
          found_significant <- FALSE
          for (interaction_term in interaction_terms) {
            p_value <- model_summary$coefficients[interaction_term, "Pr(>|t|)"]
            
            significance <- ifelse(p_value < 0.001, "***",
                                  ifelse(p_value < 0.01, "**",
                                         ifelse(p_value < 0.05, "*", "ns")))
            
            cat(sprintf("    >>> %s: p = %.4e %s\n", interaction_term, p_value, significance))
            
            # 记录显著交互项（只要有一个水平显著就记录整个交互）
            if (p_value < 0.05 && !found_significant) {
              found_significant <- TRUE
              significant_interactions[[length(significant_interactions) + 1]] <- list(
                type = "因素×因素",
                var1 = factor1,
                var2 = factor2,
                p_value = p_value,
                name1 = factor1,
                name2 = factor2
              )
            }
          }
          
          if (length(interaction_terms) == 0) {
            cat(sprintf("    警告：未找到交互项 %s:%s\n", factor1, factor2))
          }
        }, error = function(e) {
          cat(sprintf("    错误：%s × %s 分析失败 - %s\n", factor1, factor2, e$message))
        })
      }
    }
  } else {
    cat("  可用因素少于2个，跳过因素间交互分析\n")
  }
  
  cat("\n显著性标注: *** p<0.001, ** p<0.01, * p<0.05, ns 不显著\n")
  
  # 汇总显著交互项
  cat(sprintf("\n共发现 %d 个显著交互项 (p < 0.05)\n", length(significant_interactions)))
  if (length(significant_interactions) > 0) {
    cat("\n显著交互项列表:\n")
    for (i in 1:length(significant_interactions)) {
      inter <- significant_interactions[[i]]
      cat(sprintf("  %d. %s × %s (p = %.4e) [%s]\n", 
                  i, inter$name1, inter$name2, inter$p_value, inter$type))
    }
  }
  
  return(significant_interactions)
}

# ==================== 5折交叉验证函数 ====================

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
  
  cat(sprintf("  CV训练集R²: %.4f (±%.4f)\n", cv_results$Train_R2, sd(fold_train_r2)))
  cat(sprintf("  CV验证集R²: %.4f (±%.4f)\n", cv_results$Val_R2, sd(fold_val_r2)))
  cat(sprintf("  CV R²: %.4f\n", cv_results$CV_R2))
  
  return(cv_results)
}

# ==================== 多元线性回归模型 ====================

build_lm_models <- function(train_data, test_data, significant_interactions) {
  cat("\n========================================\n")
  cat("3. 多元线性回归模型（含交互项和平方项）\n")
  cat("========================================\n")
  
  # 定义预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 定义其他因素（不包括matching_method）
  other_factors <- c("distance_method", "noise_level", "structure", "sample_size", "ratio_type")
  available_factors <- other_factors[other_factors %in% colnames(train_data)]
  
  # 存储所有模型结果
  lm_results <- list()
  
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (!(indicator %in% colnames(train_data))) next
    
    cat(sprintf("\n========================================\n"))
    cat(sprintf("【%s】多元线性回归模型\n", name))
    cat(sprintf("========================================\n"))
    
    # 构建模型公式
    # 基础项：预测性能 + 预测性能平方项 + 其他因素
    base_terms <- c(indicator, paste0("I(", indicator, "^2)"), available_factors)
    
    # 添加显著交互项（仅包含当前预测性能相关的交互）
    interaction_terms <- c()
    for (inter in significant_interactions) {
      if (inter$var1 == indicator || inter$var2 == indicator) {
        # 只纳入当前预测性能与其他因素的交互
        interaction_terms <- c(interaction_terms, paste(inter$var1, inter$var2, sep = ":"))
      }
      # 注意：不纳入其他因素之间的交互，避免混淆不同预测性能的模型
    }
    
    # 组合所有项
    all_terms <- c(base_terms, interaction_terms)
    formula_str <- paste("sample_loss_rate ~", paste(all_terms, collapse = " + "))
    formula <- as.formula(formula_str)
    
    cat(sprintf("模型公式: %s\n", formula_str))
    
    # 训练模型
    model <- lm(formula, data = train_data)
    model_summary <- summary(model)
    print(model_summary)
    
    # 计算训练集性能
    train_pred <- predict(model, train_data)
    train_actual <- train_data$sample_loss_rate
    n_train <- nrow(train_data)
    p <- length(coef(model)) - 1
    
    train_mean <- mean(train_actual)
    train_r2 <- 1 - sum((train_actual - train_pred)^2) / sum((train_actual - train_mean)^2)
    train_adj_r2 <- 1 - (1 - train_r2) * (n_train - 1) / (n_train - p - 1)
    train_rmse <- sqrt(mean((train_actual - train_pred)^2))
    train_mae <- mean(abs(train_actual - train_pred))
    
    # 测试集预测
    test_pred <- predict(model, test_data)
    test_actual <- test_data$sample_loss_rate
    n_test <- nrow(test_data)
    
    test_r2 <- 1 - sum((test_actual - test_pred)^2) / sum((test_actual - train_mean)^2)
    test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
    test_rmse <- sqrt(mean((test_actual - test_pred)^2))
    test_mae <- mean(abs(test_actual - test_pred))
    
    overfitting_degree <- train_r2 - test_r2
    
    cat(sprintf("\n模型性能:\n"))
    cat(sprintf("  训练集 R²: %.4f, 调整R²: %.4f, RMSE: %.4f, MAE: %.4f\n", 
                train_r2, train_adj_r2, train_rmse, train_mae))
    cat(sprintf("  测试集 R²: %.4f, 调整R²: %.4f, RMSE: %.4f, MAE: %.4f\n", 
                test_r2, test_adj_r2, test_rmse, test_mae))
    cat(sprintf("  过拟合度: %.4f\n", overfitting_degree))
    
    # 5折交叉验证
    cat("\n--- 5折交叉验证 ---\n")
    cv_results <- cross_validation_lm(formula, train_data, k = 5, seed = 123)
    
    # 存储结果
    lm_results[[indicator]] <- list(
      indicator = indicator,
      indicator_name = name,
      model = model,
      formula = formula_str,
      train_r2 = train_r2,
      train_adj_r2 = train_adj_r2,
      train_rmse = train_rmse,
      train_mae = train_mae,
      test_r2 = test_r2,
      test_adj_r2 = test_adj_r2,
      test_rmse = test_rmse,
      test_mae = test_mae,
      overfitting_degree = overfitting_degree,
      cv_r2 = cv_results$CV_R2,
      cv_train_r2 = cv_results$Train_R2,
      cv_val_r2 = cv_results$Val_R2,
      n_train = n_train,
      n_test = n_test,
      n_features = p
    )
    
    # 添加到汇总表
    add_model_to_comparison(
      Model_Type = "Linear_Regression_Interaction",
      Predictor = name,
      Sample_Condition = "Balanced_Train_Test",
      Train_R2 = train_r2,
      Test_R2 = test_r2,
      Train_AdjR2 = train_adj_r2,
      Test_AdjR2 = test_adj_r2,
      Train_RMSE = train_rmse,
      Test_RMSE = test_rmse,
      Train_MAE = train_mae,
      Test_MAE = test_mae,
      Overfitting_Degree = overfitting_degree,
      CV_R2 = cv_results$CV_R2
    )
  }
  
  return(lm_results)
}

# ==================== 随机森林模型 ====================

build_ranger_models <- function(train_data, test_data) {
  cat("\n========================================\n")
  cat("4. ranger随机森林模型\n")
  cat("========================================\n")
  
  # 检测CPU核心数
  n_cores <- detectCores()
  cat(sprintf("检测到CPU核心数: %d\n", n_cores))
  cat(sprintf("将使用 %d 个线程进行并行计算\n", n_cores - 1))
  
  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 定义其他因素（不包括matching_method）
  other_factors <- c("distance_method", "noise_level", "structure", "sample_size", "ratio_type")
  available_factors <- other_factors[other_factors %in% colnames(train_data)]
  
  # 存储所有随机森林模型结果
  rf_results <- list()
  
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (!(indicator %in% colnames(train_data))) {
      cat(sprintf("警告：%s 列不存在，跳过\n", name))
      next
    }
    
    cat(sprintf("\n========================================\n"))
    cat(sprintf("【%s】ranger随机森林模型\n", name))
    cat(sprintf("========================================\n"))
    
    # 构建模型公式
    formula_str <- paste("sample_loss_rate ~", indicator, "+", paste(available_factors, collapse = " + "))
    cat(sprintf("模型公式: %s\n", formula_str))
    
    # 筛选完整数据
    model_vars <- c("sample_loss_rate", indicator, available_factors)
    model_vars <- model_vars[model_vars %in% colnames(train_data)]
    
    complete_train <- train_data[complete.cases(train_data[, model_vars]), ]
    complete_test <- test_data[complete.cases(test_data[, model_vars]), ]
    
    cat(sprintf("训练集样本量: %d\n", nrow(complete_train)))
    cat(sprintf("测试集样本量: %d\n", nrow(complete_test)))
    cat(sprintf("预测变量数: %d\n", length(model_vars) - 1))
    
    # 计算训练集均值（作为R²计算的基准）
    train_mean <- mean(complete_train$sample_loss_rate)
    cat(sprintf("训练集样本量损失率均值: %.4f\n", train_mean))
    
    # mtry超参数调优（使用OOB）
    cat("\n--- mtry超参数调优（基于OOB） ---\n")
    set.seed(123)
    
    p <- length(model_vars) - 1
    mtry_candidates <- unique(c(2, 3, 4, floor(sqrt(p)), floor(p/3), p))
    mtry_candidates <- mtry_candidates[mtry_candidates >= 1 & mtry_candidates <= p]
    mtry_candidates <- sort(mtry_candidates)
    
    cat(sprintf("mtry候选值: %s\n", paste(mtry_candidates, collapse = ", ")))
    
    best_mtry <- mtry_candidates[1]
    best_oob_mse <- Inf
    
    for (mtry in mtry_candidates) {
      temp_model <- ranger(
        formula_str,
        data = complete_train,
        num.trees = 200,
        mtry = mtry,
        num.threads = n_cores - 1,
        importance = "none",
        write.forest = FALSE
      )
      
      oob_mse <- temp_model$prediction.error
      oob_r2 <- temp_model$r.squared
      
      cat(sprintf("  mtry=%2d: OOB MSE=%.4f, OOB R²=%.4f\n", mtry, oob_mse, oob_r2))
      
      if (oob_mse < best_oob_mse) {
        best_oob_mse <- oob_mse
        best_mtry <- mtry
      }
    }
    
    cat(sprintf("\n最优mtry: %d (OOB MSE=%.4f)\n", best_mtry, best_oob_mse))
    
    # 建立最终模型
    cat("\n--- 建立最终模型 ---\n")
    set.seed(123)
    
    rf_model <- ranger(
      formula_str,
      data = complete_train,
      num.trees = 500,
      mtry = best_mtry,
      importance = "permutation",
      num.threads = n_cores - 1,
      write.forest = TRUE
    )
    
    # 训练集性能评估（OOB）
    cat("\n--- 训练集性能评估（OOB） ---\n")
    
    train_r2_oob <- rf_model$r.squared
    train_rmse_oob <- sqrt(rf_model$prediction.error)
    train_mae_oob <- mean(abs(complete_train$sample_loss_rate - rf_model$predictions))
    
    n_train <- nrow(complete_train)
    p <- length(model_vars) - 1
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
    
    # 检查预测值长度是否与实际值一致
    if (length(test_pred) != length(test_actual)) {
      cat(sprintf("警告：预测值长度(%d)与实际值长度(%d)不一致\n", 
                  length(test_pred), length(test_actual)))
      cat("尝试重新对齐数据...\n")
      # 只保留有预测值的行
      complete_test <- complete_test[1:length(test_pred), ]
      test_actual <- complete_test$sample_loss_rate
      n_test <- nrow(complete_test)
    }
    
    test_r2 <- 1 - sum((test_actual - test_pred)^2) / sum((test_actual - train_mean)^2)
    test_rmse <- sqrt(mean((test_actual - test_pred)^2))
    test_mae <- mean(abs(test_actual - test_pred))
    test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
    
    cat(sprintf("测试集R²: %.4f\n", test_r2))
    cat(sprintf("测试集调整R²: %.4f\n", test_adj_r2))
    cat(sprintf("测试集RMSE: %.4f\n", test_rmse))
    cat(sprintf("测试集MAE: %.4f\n", test_mae))
    
    overfitting_degree <- train_r2_oob - test_r2
    cat(sprintf("过拟合度: %.4f\n", overfitting_degree))
    
    # 特征重要性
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
    
    # ========== SHAP分析（抽样1000次） ==========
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
    
    # 存储结果
    rf_results[[indicator]] <- list(
      indicator = indicator,
      indicator_name = name,
      model = rf_model,
      formula = formula_str,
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
      shap_result = shap_result,
      train_data = complete_train,
      test_data = complete_test,
      train_pred = rf_model$predictions,
      test_pred = test_pred,
      n_train = n_train,
      n_test = n_test,
      n_features = p
    )
    
    # 添加到汇总表
    add_model_to_comparison(
      Model_Type = "Random_Forest_Ranger",
      Predictor = name,
      Sample_Condition = "Balanced_Train_Test",
      Train_R2 = train_r2_oob,
      Test_R2 = test_r2,
      Train_AdjR2 = train_adj_r2_oob,
      Test_AdjR2 = test_adj_r2,
      Train_RMSE = train_rmse_oob,
      Test_RMSE = test_rmse,
      Train_MAE = train_mae_oob,
      Test_MAE = test_mae,
      Overfitting_Degree = overfitting_degree,
      OOB_R2 = train_r2_oob
    )
  }
  
  # 汇总所有模型
  cat("\n========================================\n")
  cat("ranger随机森林模型性能汇总\n")
  cat("========================================\n")
  
  summary_table <- data.frame(
    预测指标 = sapply(rf_results, function(x) x$indicator_name),
    训练集OOB_R2 = sapply(rf_results, function(x) round(x$train_r2_oob, 4)),
    测试集R2 = sapply(rf_results, function(x) round(x$test_r2, 4)),
    过拟合度 = sapply(rf_results, function(x) round(x$overfitting_degree, 4)),
    最优mtry = sapply(rf_results, function(x) x$best_mtry)
  )
  
  print(summary_table, row.names = FALSE)
  
  return(rf_results)
}

# ==================== LASSO模型 ====================

build_lasso_models <- function(train_data, test_data, lm_results) {
  cat("\n========================================\n")
  cat("5. LASSO回归模型\n")
  cat("========================================\n")
  
  # 检查glmnet包
  if (!require("glmnet", character.only = TRUE)) {
    install.packages("glmnet", repos = "https://cran.r-project.org")
    library(glmnet)
  }
  
  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 存储所有LASSO模型结果
  lasso_results <- list()
  
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (!(indicator %in% colnames(train_data))) {
      cat(sprintf("警告：%s 列不存在，跳过\n", name))
      next
    }
    
    # 获取对应的线性模型结果
    lm_result <- lm_results[[indicator]]
    if (is.null(lm_result)) {
      cat(sprintf("警告：未找到 %s 的线性模型结果，跳过LASSO建模\n", name))
      next
    }
    
    cat(sprintf("\n========================================\n"))
    cat(sprintf("【%s】LASSO回归模型\n", name))
    cat(sprintf("========================================\n"))
    
    # 计算训练集均值
    train_mean <- mean(train_data$sample_loss_rate)
    cat(sprintf("训练集样本量损失率均值: %.4f\n", train_mean))
    
    # 准备模型矩阵
    tryCatch({
      # 使用线性模型的公式
      formula_str <- lm_result$formula
      formula_obj <- as.formula(formula_str)
      
      cat(sprintf("基于线性模型公式: %s\n", formula_str))
      
      # 创建设计矩阵
      y_train <- train_data$sample_loss_rate
      X_train <- model.matrix(formula_obj, data = train_data)[, -1]
      
      y_test <- test_data$sample_loss_rate
      X_test <- model.matrix(formula_obj, data = test_data)[, -1]
      
      cat(sprintf("训练集设计矩阵: %d 行 × %d 列\n", nrow(X_train), ncol(X_train)))
      cat(sprintf("测试集设计矩阵: %d 行 × %d 列\n", nrow(X_test), ncol(X_test)))
      
      # 交叉验证选择lambda
      cat("\n进行10折交叉验证选择最优lambda...\n")
      set.seed(123)
      cv_fit <- cv.glmnet(X_train, y_train, alpha = 1, nfolds = 10)
      
      lambda_min <- cv_fit$lambda.min
      lambda_1se <- cv_fit$lambda.1se
      
      cat(sprintf("最优lambda (min): %.6f\n", lambda_min))
      cat(sprintf("最优lambda (1se): %.6f\n", lambda_1se))
      
      # 计算CV R²
      lambda_idx <- which(cv_fit$lambda == lambda_min)
      if (length(lambda_idx) == 0) {
        lambda_idx <- which.min(abs(cv_fit$lambda - lambda_min))
      }
      cv_mse <- cv_fit$cvm[lambda_idx]
      null_mse <- mean((y_train - train_mean)^2)
      cv_r2 <- 1 - cv_mse / null_mse
      
      cat(sprintf("CV R² (lambda.min): %.4f\n", cv_r2))
      
      # 拟合最终模型
      lasso_model <- glmnet(X_train, y_train, alpha = 1, lambda = lambda_min)
      
      # 提取系数
      coef_matrix <- as.matrix(coef(lasso_model))
      non_zero_coef <- coef_matrix[coef_matrix[, 1] != 0, , drop = FALSE]
      n_nonzero <- nrow(non_zero_coef) - 1
      
      cat(sprintf("\n非零系数个数: %d (含截距)\n", nrow(non_zero_coef)))
      
      # 输出所有非零系数到日志
      if (nrow(non_zero_coef) > 0) {
        cat("\n========================================\n")
        cat(sprintf("【%s】LASSO模型非零系数详情\n", name))
        cat("========================================\n")
        cat(sprintf("%-50s %12s\n", "变量名", "系数值"))
        cat(sprintf("%-50s %12s\n", "------", "------"))
        
        # 按系数绝对值降序排列（除截距外）
        if (nrow(non_zero_coef) > 1) {
          # 分离截距和其他系数
          intercept_idx <- which(rownames(non_zero_coef) == "(Intercept)")
          if (length(intercept_idx) > 0) {
            intercept_coef <- non_zero_coef[intercept_idx, , drop = FALSE]
            other_coef <- non_zero_coef[-intercept_idx, , drop = FALSE]
            
            # 其他系数按绝对值降序
            if (nrow(other_coef) > 0) {
              other_coef <- other_coef[order(abs(other_coef[, 1]), decreasing = TRUE), , drop = FALSE]
            }
            
            # 先输出截距
            cat(sprintf("%-50s %12.4f\n", rownames(intercept_coef), intercept_coef[1, 1]))
            
            # 再输出其他系数
            for (i in 1:nrow(other_coef)) {
              var_name <- rownames(other_coef)[i]
              coef_val <- other_coef[i, 1]
              cat(sprintf("%-50s %12.4f\n", var_name, coef_val))
            }
          } else {
            # 没有截距，全部按绝对值降序
            non_zero_coef_sorted <- non_zero_coef[order(abs(non_zero_coef[, 1]), decreasing = TRUE), , drop = FALSE]
            for (i in 1:nrow(non_zero_coef_sorted)) {
              var_name <- rownames(non_zero_coef_sorted)[i]
              coef_val <- non_zero_coef_sorted[i, 1]
              cat(sprintf("%-50s %12.4f\n", var_name, coef_val))
            }
          }
        } else {
          # 只有一个系数
          var_name <- rownames(non_zero_coef)[1]
          coef_val <- non_zero_coef[1, 1]
          cat(sprintf("%-50s %12.4f\n", var_name, coef_val))
        }
        cat("========================================\n")
      }
      
      # 训练集评估
      y_train_pred <- predict(lasso_model, newx = X_train)
      n_train <- length(y_train)
      p <- n_nonzero
      
      ss_res_train <- sum((y_train - y_train_pred)^2)
      ss_tot_train <- sum((y_train - train_mean)^2)
      train_r2 <- 1 - ss_res_train / ss_tot_train
      train_adj_r2 <- 1 - (1 - train_r2) * (n_train - 1) / (n_train - p - 1)
      train_rmse <- sqrt(mean((y_train - y_train_pred)^2))
      train_mae <- mean(abs(y_train - y_train_pred))
      
      # 测试集评估
      y_test_pred <- predict(lasso_model, newx = X_test)
      n_test <- length(y_test)
      
      ss_res_test <- sum((y_test - y_test_pred)^2)
      ss_tot_test <- sum((y_test - train_mean)^2)
      test_r2 <- 1 - ss_res_test / ss_tot_test
      test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
      test_rmse <- sqrt(mean((y_test - y_test_pred)^2))
      test_mae <- mean(abs(y_test - y_test_pred))
      
      overfitting_degree <- train_r2 - test_r2
      
      cat("\n模型性能:\n")
      cat(sprintf("  训练集 R²: %.4f, 调整R²: %.4f, RMSE: %.4f, MAE: %.4f\n", 
                  train_r2, train_adj_r2, train_rmse, train_mae))
      cat(sprintf("  测试集 R²: %.4f, 调整R²: %.4f, RMSE: %.4f, MAE: %.4f\n", 
                  test_r2, test_adj_r2, test_rmse, test_mae))
      cat(sprintf("  过拟合度: %.4f\n", overfitting_degree))
      
      # 存储结果
      lasso_results[[indicator]] <- list(
        indicator = indicator,
        indicator_name = name,
        model = lasso_model,
        cv_fit = cv_fit,
        lambda_min = lambda_min,
        lambda_1se = lambda_1se,
        cv_r2 = cv_r2,
        coefficients = coef_matrix,
        non_zero_coef = non_zero_coef,
        n_nonzero = n_nonzero,
        train_r2 = train_r2,
        train_adj_r2 = train_adj_r2,
        train_rmse = train_rmse,
        train_mae = train_mae,
        test_r2 = test_r2,
        test_adj_r2 = test_adj_r2,
        test_rmse = test_rmse,
        test_mae = test_mae,
        overfitting_degree = overfitting_degree,
        X_train = X_train,
        y_train = y_train,
        X_test = X_test,
        y_test = y_test
      )
      
      # 添加到汇总表
      add_model_to_comparison(
        Model_Type = "LASSO_Regression",
        Predictor = name,
        Sample_Condition = "Balanced_Train_Test",
        Train_R2 = train_r2,
        Test_R2 = test_r2,
        Train_AdjR2 = train_adj_r2,
        Test_AdjR2 = test_adj_r2,
        Train_RMSE = train_rmse,
        Test_RMSE = test_rmse,
        Train_MAE = train_mae,
        Test_MAE = test_mae,
        Overfitting_Degree = overfitting_degree,
        CV_R2 = cv_r2,
        OOB_R2 = NA
      )
      
    }, error = function(e) {
      cat(sprintf("错误：构建LASSO模型失败 - %s\n", e$message))
    })
  }
  
  # 汇总
  cat("\n========================================\n")
  cat("LASSO模型性能汇总\n")
  cat("========================================\n")
  
  summary_table <- data.frame(
    预测指标 = sapply(lasso_results, function(x) x$indicator_name),
    训练集R2 = sapply(lasso_results, function(x) round(x$train_r2, 4)),
    测试集R2 = sapply(lasso_results, function(x) round(x$test_r2, 4)),
    过拟合度 = sapply(lasso_results, function(x) round(x$overfitting_degree, 4)),
    非零系数 = sapply(lasso_results, function(x) x$n_nonzero),
    最优lambda = sapply(lasso_results, function(x) round(x$lambda_min, 6))
  )
  
  print(summary_table, row.names = FALSE)
  
  return(lasso_results)
}

# ==================== 绘图函数 ====================

# 绘制多元线性回归模型结果图
plot_lm_results <- function(lm_results, output_dir) {
  cat("\n========================================\n")
  cat("绘制多元线性回归模型结果图\n")
  cat("========================================\n")
  
  for (result in lm_results) {
    if (is.null(result)) next
    
    name <- result$indicator_name
    model <- result$model
    train_data <- result$train_data
    test_data <- result$test_data
    
    # 获取预测值和实际值
    train_pred <- predict(model, train_data)
    train_actual <- train_data$sample_loss_rate
    test_pred <- predict(model, test_data)
    test_actual <- test_data$sample_loss_rate
    
    # 检查长度一致性
    if (length(train_pred) != length(train_actual)) {
      cat(sprintf("  警告：%s 训练集预测值(%d)与实际值(%d)长度不一致，跳过绘图\n", 
                  name, length(train_pred), length(train_actual)))
      next
    }
    if (length(test_pred) != length(test_actual)) {
      cat(sprintf("  警告：%s 测试集预测值(%d)与实际值(%d)长度不一致，跳过绘图\n", 
                  name, length(test_pred), length(test_actual)))
      next
    }
    
    # 创建图形文件
    png(file.path(output_dir, sprintf("07_%s_平衡数据_线性回归模型图.png", name)), 
        width = 1400, height = 1000, res = 150)
    
    par(mfrow = c(2, 3))
    
    # 1. 实际值 vs 预测值（训练集）
    plot(train_actual, train_pred, 
         xlab = "实际值", ylab = "预测值",
         main = "实际值 vs 预测值（训练集）",
         pch = 20, col = rgb(0, 0, 0.8, 0.3))
    abline(0, 1, col = "red", lty = 2)
    legend("topleft", legend = sprintf("R² = %.3f", result$train_r2), 
           bty = "n", cex = 0.8)
    
    # 2. 实际值 vs 预测值（测试集）
    plot(test_actual, test_pred, 
         xlab = "实际值", ylab = "预测值",
         main = "实际值 vs 预测值（测试集）",
         pch = 20, col = rgb(0, 0.8, 0, 0.3))
    abline(0, 1, col = "red", lty = 2)
    legend("topleft", legend = sprintf("R² = %.3f", result$test_r2), 
           bty = "n", cex = 0.8)
    
    # 3. 残差分布（训练集）
    train_residuals <- train_actual - train_pred
    hist(train_residuals, breaks = 30, 
         main = "残差分布（训练集）",
         xlab = "残差", col = "lightblue", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
    
    # 4. 残差分布（测试集）
    test_residuals <- test_actual - test_pred
    hist(test_residuals, breaks = 30, 
         main = "残差分布（测试集）",
         xlab = "残差", col = "lightgreen", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
    
    # 5. 残差Q-Q图（训练集）
    qqnorm(train_residuals, main = "残差Q-Q图（训练集）")
    qqline(train_residuals, col = "red", lwd = 2)
    
    # 6. 残差 vs 拟合值（训练集）
    plot(train_pred, train_residuals,
         xlab = "拟合值", ylab = "残差",
         main = "残差 vs 拟合值",
         pch = 20, col = rgb(0, 0, 0.8, 0.3))
    abline(h = 0, col = "red", lty = 2)
    
    dev.off()
    cat(sprintf("  %s 线性回归模型图已保存\n", name))
  }
  
  cat("所有线性回归模型图绘制完成!\n")
}

# 绘制随机森林模型结果图（与06程序一致，包含SHAP分析）
plot_rf_results <- function(rf_results, output_dir) {
  cat("\n========================================\n")
  cat("绘制随机森林模型结果图\n")
  cat("========================================\n")
  
  for (result in rf_results) {
    if (is.null(result)) next
    
    name <- result$indicator_name
    cat(sprintf("\n绘制【%s】结果图...\n", name))
    
    # 检查数据长度一致性
    test_actual <- result$test_data$sample_loss_rate
    test_pred <- result$test_pred
    
    if (length(test_actual) != length(test_pred)) {
      cat(sprintf("  警告：测试集实际值(%d)与预测值(%d)长度不一致，跳过绘图\n", 
                  length(test_actual), length(test_pred)))
      next
    }
    
    # 创建大图（3行2列布局）
    png(file.path(output_dir, sprintf("07_%s_平衡数据_随机森林完整评估报告.png", name)), 
        width = 1600, height = 2000, res = 150)
    
    # 设置布局
    layout(matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, ncol = 2, byrow = TRUE))
    
    # 1. 预测值 vs 实际值（测试集）
    plot(test_actual, test_pred,
         xlab = "实际值", ylab = "预测值",
         main = sprintf("预测值 vs 实际值（测试集）\nR²=%.3f", result$test_r2),
         pch = 20, col = rgb(0, 0, 0.8, 0.3))
    abline(0, 1, col = "red", lty = 2, lwd = 2)
    
    # 2. 残差分布（测试集）
    test_residuals <- test_actual - test_pred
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
    cat(sprintf("  07_%s_平衡数据_随机森林完整评估报告.png 已保存\n", name))
  }
  
  cat("\n所有随机森林模型图绘制完成!\n")
}

# 绘制LASSO模型结果图
plot_lasso_results <- function(lasso_results, output_dir) {
  cat("\n========================================\n")
  cat("绘制LASSO模型结果图\n")
  cat("========================================\n")
  
  for (result in lasso_results) {
    if (is.null(result)) next
    
    name <- result$indicator_name
    
    # 获取预测值
    y_pred_train <- predict(result$model, newx = result$X_train)
    y_pred_test <- predict(result$model, newx = result$X_test)
    
    # 检查长度一致性
    if (length(y_pred_train) != length(result$y_train)) {
      cat(sprintf("  警告：%s LASSO训练集预测值(%d)与实际值(%d)长度不一致，跳过绘图\n", 
                  name, length(y_pred_train), length(result$y_train)))
      next
    }
    if (length(y_pred_test) != length(result$y_test)) {
      cat(sprintf("  警告：%s LASSO测试集预测值(%d)与实际值(%d)长度不一致，跳过绘图\n", 
                  name, length(y_pred_test), length(result$y_test)))
      next
    }
    
    # 创建图形文件
    png(file.path(output_dir, sprintf("07_%s_平衡数据_LASSO模型图.png", name)), 
        width = 1400, height = 1000, res = 150)
    
    par(mfrow = c(2, 3))
    
    # 1. 交叉验证曲线
    plot(result$cv_fit)
    title("交叉验证选择lambda", line = 2)
    
    # 2. 系数路径图
    plot(result$model, xvar = "lambda", label = TRUE)
    title("LASSO系数路径", line = 2)
    
    # 3. 实际值 vs 预测值（训练集）
    plot(result$y_train, y_pred_train, 
         xlab = "实际值", ylab = "预测值",
         main = "实际值 vs 预测值（训练集）",
         pch = 20, col = rgb(0, 0, 0.8, 0.3))
    abline(0, 1, col = "red", lty = 2)
    legend("topleft", legend = sprintf("R² = %.3f", result$train_r2), 
           bty = "n", cex = 0.8)
    
    # 4. 实际值 vs 预测值（测试集）
    plot(result$y_test, y_pred_test, 
         xlab = "实际值", ylab = "预测值",
         main = "实际值 vs 预测值（测试集）",
         pch = 20, col = rgb(0, 0.8, 0, 0.3))
    abline(0, 1, col = "red", lty = 2)
    legend("topleft", legend = sprintf("R² = %.3f", result$test_r2), 
           bty = "n", cex = 0.8)
    
    # 5. 残差分布（训练集）
    residuals_train <- result$y_train - y_pred_train
    hist(residuals_train, breaks = 30, 
         main = "残差分布（训练集）",
         xlab = "残差", col = "lightblue", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
    
    # 6. 残差分布（测试集）
    residuals_test <- result$y_test - y_pred_test
    hist(residuals_test, breaks = 30, 
         main = "残差分布（测试集）",
         xlab = "残差", col = "lightgreen", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
    
    dev.off()
    cat(sprintf("  %s LASSO模型图已保存\n", name))
  }
  
  cat("所有LASSO模型图绘制完成!\n")
}

# ==================== 主函数 ====================

main <- function() {
  cat("开始平衡数据建模分析...\n\n")
  
  # 1. 检查原始数据
  cat("========================================\n")
  cat("检查数据存在性\n")
  cat("========================================\n")
  
  if (!exists("psm_all_data")) {
    cat("错误：psm_all_data 不存在！\n")
    cat("请先运行PSM分析程序生成数据\n")
    return(NULL)
  }
  
  cat(sprintf("psm_all_data 存在: 是\n"))
  cat(sprintf("原始数据维度: %d 行 × %d 列\n", nrow(psm_all_data), ncol(psm_all_data)))
  
  # 2. 筛选平衡数据
  filter_result <- filter_balanced_data(psm_all_data)
  
  if (is.null(filter_result)) {
    cat("\n程序终止：未能筛选出符合标准的数据\n")
    return(NULL)
  }
  
  balanced_data <- filter_result$balanced_data
  
  # 3. 8:2分层划分训练集和测试集
  split_result <- split_train_test(balanced_data, train_ratio = 0.8, seed = 123)
  train_data <- split_result$train
  test_data <- split_result$test
  
  # 保存到全局环境
  assign("balanced_train_data", train_data, envir = .GlobalEnv)
  assign("balanced_test_data", test_data, envir = .GlobalEnv)
  assign("psm_balanced_data", balanced_data, envir = .GlobalEnv)
  
  # 4. 相关性分析
  correlation_results <- correlation_analysis(train_data)
  
  # 5. 交互效应分析
  significant_interactions <- interaction_analysis(train_data)
  
  # 6. 多元线性回归模型（含交互项和平方项）
  lm_results <- build_lm_models(train_data, test_data, significant_interactions)
  
  # 7. ranger随机森林模型
  rf_results <- build_ranger_models(train_data, test_data)
  
  # 8. LASSO回归模型
  lasso_results <- build_lasso_models(train_data, test_data, lm_results)
  
  # 9. 绘制模型结果图
  plot_lm_results(lm_results, output_dir)
  plot_rf_results(rf_results, output_dir)
  plot_lasso_results(lasso_results, output_dir)
  
  # 10. 保存结果到全局环境
  assign("balanced_lm_results", lm_results, envir = .GlobalEnv)
  assign("balanced_rf_results", rf_results, envir = .GlobalEnv)
  assign("balanced_lasso_results", lasso_results, envir = .GlobalEnv)
  assign("balanced_correlation_results", correlation_results, envir = .GlobalEnv)
  assign("balanced_significant_interactions", significant_interactions, envir = .GlobalEnv)
  
  # 9. 输出完成信息
  cat("\n\n========================================\n")
  cat("分析完成!\n")
  cat("========================================\n")
  cat(sprintf("平衡数据已保存到: psm_balanced_data (%d 行)\n", nrow(balanced_data)))
  cat(sprintf("训练集已保存到: balanced_train_data (%d 行)\n", nrow(train_data)))
  cat(sprintf("测试集已保存到: balanced_test_data (%d 行)\n", nrow(test_data)))
  cat(sprintf("线性回归结果已保存到: balanced_lm_results\n"))
  cat(sprintf("随机森林结果已保存到: balanced_rf_results\n"))
  cat(sprintf("LASSO结果已保存到: balanced_lasso_results\n"))
  cat(sprintf("相关性结果已保存到: balanced_correlation_results\n"))
  cat(sprintf("显著交互项已保存到: balanced_significant_interactions\n"))
  cat(sprintf("模型汇总表: model_comparison_table\n"))
  cat(sprintf("日志文件: %s\n", log_file))
  
  # 关闭日志
  sink()
  close(log_con)
  
  return(list(
    balanced_data = balanced_data,
    train_data = train_data,
    test_data = test_data,
    lm_results = lm_results,
    rf_results = rf_results,
    lasso_results = lasso_results,
    correlation_results = correlation_results,
    significant_interactions = significant_interactions
  ))
}

# 运行主程序
analysis_result <- main()
