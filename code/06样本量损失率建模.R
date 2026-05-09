# 样本量损失率建模分析
# 功能：建立含交互项的多元线性回归模型
# 模型：样本量损失率 ~ 预测指标 + 显著的其他因素 + 显著的交互项

# 设置输出目录
output_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/画图"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("创建输出目录:", output_dir, "\n")
}

# 设置日志文件路径
log_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/程序"
log_file <- file.path(log_dir, paste0("建模日志_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"))

# 重定向输出到日志文件
log_con <- file(log_file, open = "wt")
sink(log_con, split = TRUE)
cat("========================================\n")
cat("样本量损失率建模分析日志\n")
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

required_packages <- c("ggplot2", "dplyr", "broom", "car")
install_if_missing(required_packages)

# ==================== 清理本程序的模型记录（防止重复运行堆积数据）====================
cleanup_model_comparison <- function() {
  if (exists("model_comparison_table")) {
    cat("========================================\n")
    cat("清理模型参数汇总表中的旧记录\n")
    cat("========================================\n")
    
    # 本程序生成的模型类型
    model_types_to_remove <- c("Interaction_Linear_Regression", "LASSO_Regression")
    
    # 记录清理前的行数
    n_before <- nrow(model_comparison_table)
    
    # 删除本程序的模型记录
    model_comparison_table <<- model_comparison_table[
      !(model_comparison_table$Model_Type %in% model_types_to_remove), 
    ]
    
    n_after <- nrow(model_comparison_table)
    n_removed <- n_before - n_after
    
    if (n_removed > 0) {
      cat(sprintf("已清理 %d 条旧记录（%s）\n", 
                  n_removed, paste(model_types_to_remove, collapse = ", ")))
    } else {
      cat("未发现需要清理的旧记录\n")
    }
    cat(sprintf("当前汇总表记录数: %d\n\n", n_after))
  }
}

# 执行清理
cleanup_model_comparison()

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

# 从回归分析结果中提取显著的其他因素（p < 0.05）
get_significant_factors_from_results <- function(indicator, regression_results) {
  cat(sprintf("\n从回归分析结果中提取显著因素（%s）...\n", indicator))
  
  # 获取模型结果
  if (!indicator %in% names(regression_results)) {
    cat(sprintf("警告：未找到 %s 的回归结果\n", indicator))
    return(NULL)
  }
  
  model <- regression_results[[indicator]]$model
  if (is.null(model)) {
    cat(sprintf("警告：%s 的模型为空\n", indicator))
    return(NULL)
  }
  
  # 提取系数摘要
  coef_summary <- summary(model)$coefficients
  
  # 排除截距和预测指标本身
  all_vars <- rownames(coef_summary)
  other_vars <- all_vars[!all_vars %in% c("(Intercept)", indicator)]
  
  # 提取原始变量名（去掉因子水平后缀）
  extract_base_var <- function(var_name) {
    # 去掉常见的因子水平后缀
    base_var <- var_name
    base_var <- gsub("distance_method.*", "distance_method", base_var)
    base_var <- gsub("noise_level.*", "noise_level", base_var)
    base_var <- gsub("sample_size.*", "sample_size", base_var)
    base_var <- gsub("structure.*", "structure", base_var)
    base_var <- gsub("ratio_type.*", "ratio_type", base_var)
    base_var <- gsub("source.*", "source", base_var)
    return(base_var)
  }
  
  # 按原始变量分组，检查是否至少有一个水平显著
  var_groups <- list()
  for (var in other_vars) {
    base_var <- extract_base_var(var)
    if (is.null(var_groups[[base_var]])) {
      var_groups[[base_var]] <- list()
    }
    var_groups[[base_var]][[var]] <- coef_summary[var, "Pr(>|t|)"]
  }
  
  # 筛选显著的原始变量（至少一个水平p < 0.05就保留整个变量）
  significant_base_vars <- c()
  excluded_base_vars <- c()
  
  cat("\n变量显著性检验（规则：至少一个哑变量p < 0.05则保留整个变量）:\n")
  cat("----------------------------------------------------------------\n")
  
  for (base_var in names(var_groups)) {
    p_values <- unlist(var_groups[[base_var]])
    level_names <- names(var_groups[[base_var]])
    min_p <- min(p_values)
    is_significant <- min_p < 0.05
    
    # 统计显著和不显著的哑变量数量
    sig_count <- sum(p_values < 0.05)
    total_count <- length(p_values)
    
    if (is_significant) {
      significant_base_vars <- c(significant_base_vars, base_var)
      cat(sprintf("\n  ✓ %s [保留全部%d个哑变量]\n", base_var, total_count))
      cat(sprintf("    └─ 显著性：%d/%d个哑变量显著（最小p = %.4e）\n", 
                  sig_count, total_count, min_p))
      # 显示各水平详情
      for (i in 1:length(level_names)) {
        level_name <- level_names[i]
        p_val <- p_values[i]
        sig_mark <- ifelse(p_val < 0.05, "***", "")
        cat(sprintf("       %s: p = %.4e %s\n", level_name, p_val, sig_mark))
      }
    } else {
      excluded_base_vars <- c(excluded_base_vars, base_var)
      cat(sprintf("\n  ✗ %s [排除全部%d个哑变量]\n", base_var, total_count))
      cat(sprintf("    └─ 原因：所有哑变量均不显著（最小p = %.4f）\n", min_p))
      for (i in 1:length(level_names)) {
        level_name <- level_names[i]
        p_val <- p_values[i]
        cat(sprintf("       %s: p = %.4f\n", level_name, p_val))
      }
    }
  }
  
  # 汇总
  cat(sprintf("\n纳入模型的变量 (%d个): %s\n", 
              length(significant_base_vars), 
              ifelse(length(significant_base_vars) > 0, paste(significant_base_vars, collapse = ", "), "无")))
  cat(sprintf("排除的变量 (%d个): %s\n", 
              length(excluded_base_vars), 
              ifelse(length(excluded_base_vars) > 0, paste(excluded_base_vars, collapse = ", "), "无")))
  
  return(list(
    significant = significant_base_vars,
    excluded = excluded_base_vars,
    all_pvalues = coef_summary[other_vars, "Pr(>|t|)"]
  ))
}

# 从分组分析结果中提取显著的交互项（p < 0.05）
get_significant_interactions_from_results <- function(indicator, group_results) {
  cat(sprintf("\n从分组分析结果中提取显著交互项（%s）...\n", indicator))
  
  # 检查group_results的结构
  cat(sprintf("  group_results的结构: %s\n", paste(names(group_results), collapse = ", ")))
  
  # 尝试不同的结构访问方式
  indicator_groups <- NULL
  
  if (indicator %in% names(group_results)) {
    # 方式1：直接按指标名访问
    indicator_groups <- group_results[[indicator]]
  } else if (length(group_results) > 0 && is.list(group_results[[1]])) {
    # 方式2：尝试第一个元素看结构
    first_item <- group_results[[1]]
    if (indicator %in% names(first_item)) {
      # 可能是按因素-指标两级结构
      indicator_groups <- list()
      for (factor_name in names(group_results)) {
        if (indicator %in% names(group_results[[factor_name]])) {
          indicator_groups[[factor_name]] <- group_results[[factor_name]][[indicator]]
        }
      }
    }
  }
  
  if (is.null(indicator_groups) || length(indicator_groups) == 0) {
    cat(sprintf("警告：未找到 %s 的分组分析结果，使用默认所有交互项\n", indicator))
    # 返回默认的所有分组因素
    return(list(
      significant = c("distance_method", "noise_level", "structure", "sample_size", "ratio_type"),
      excluded = c()
    ))
  }
  
  significant_interactions <- c()
  excluded_interactions <- c()
  
  cat("\n交互作用显著性检验（p < 0.05）:\n")
  
  for (factor_name in names(indicator_groups)) {
    group_info <- indicator_groups[[factor_name]]
    
    if (!is.null(group_info$interaction_p)) {
      p_val <- group_info$interaction_p
      is_significant <- p_val < 0.05
      
      if (is_significant) {
        significant_interactions <- c(significant_interactions, factor_name)
        cat(sprintf("  ✓ %s: p = %.4e [纳入]\n", factor_name, p_val))
      } else {
        excluded_interactions <- c(excluded_interactions, factor_name)
        cat(sprintf("  ✗ %s: p = %.4f [排除]\n", factor_name, p_val))
      }
    } else {
      cat(sprintf("  ? %s: 无p值信息\n", factor_name))
    }
  }
  
  # 汇总
  cat(sprintf("\n纳入的交互项 (%d个): %s\n", 
              length(significant_interactions), 
              ifelse(length(significant_interactions) > 0, paste(significant_interactions, collapse = ", "), "无")))
  cat(sprintf("排除的交互项 (%d个): %s\n", 
              length(excluded_interactions), 
              ifelse(length(excluded_interactions) > 0, paste(excluded_interactions, collapse = ", "), "无")))
  
  return(list(
    significant = significant_interactions,
    excluded = excluded_interactions
  ))
}

# 从其他因素交互检验结果中提取显著且R²增加>0.002的交互项
get_high_r2_factor_interactions <- function() {
  cat("\n========================================\n")
  cat("提取其他因素间显著且R²增加>0.002的交互项\n")
  cat("纳入标准：交互效应显著(p<0.05) 且 R²增加>0.002\n")
  cat("========================================\n")
  
  # 基于05程序运行结果，显著且R²增加>0.002的交互项
  # 包括：评分方法×匹配比例(0.0149)、样本量×匹配比例(0.0087)、
  #       评分方法×样本量(0.0057)、噪声水平×混杂结构(0.0026)
  high_r2_interactions <- list()
  used_preset <- FALSE
  
  # 检查是否存在factor_interaction_results对象
  if (exists("factor_interaction_results")) {
    cat("检测到factor_interaction_results对象，从中提取显著且R²>0.002的交互项...\n")
    
    for (interaction_name in names(factor_interaction_results)) {
      interaction_info <- factor_interaction_results[[interaction_name]]
      
      # 检查是否有必要的字段
      has_r2 <- !is.null(interaction_info$r2_increase)
      has_p <- !is.null(interaction_info$interaction_p)
      
      if (has_r2 && has_p) {
        r2_inc <- interaction_info$r2_increase
        p_val <- interaction_info$interaction_p
        is_significant <- p_val < 0.05
        meets_r2_threshold <- r2_inc > 0.002
        
        if (is_significant && meets_r2_threshold) {
          high_r2_interactions[[interaction_name]] <- interaction_info
          cat(sprintf("  ✓ %s: R²增加 = %.4f, p = %.4f [纳入]\n", 
                      interaction_name, r2_inc, p_val))
        } else if (!is_significant) {
          cat(sprintf("  ✗ %s: R²增加 = %.4f, p = %.4f [排除-不显著]\n", 
                      interaction_name, r2_inc, p_val))
        } else {
          cat(sprintf("  ✗ %s: R²增加 = %.4f, p = %.4f [排除-R²≤0.002]\n", 
                      interaction_name, r2_inc, p_val))
        }
      }
    }
    
    # 如果从对象中没有提取到任何交互项，使用预设值
    if (length(high_r2_interactions) == 0) {
      cat("\n警告：factor_interaction_results对象中没有找到符合条件的交互项，使用预设值...\n")
      used_preset <- TRUE
    }
  } else {
    cat("未检测到factor_interaction_results对象，使用预设的显著且R²>0.002交互项...\n")
    used_preset <- TRUE
  }
  
  # 使用预设的交互项（当对象不存在或为空时）
  if (used_preset) {
    cat("基于05程序运行日志，显著且R²增加>0.002的其他因素交互项：\n")
    
    # 手动定义显著且R²>0.002的交互项（根据05程序运行结果）
    high_r2_interactions <- list(
      "distance_method:ratio_type" = list(
        r2_increase = 0.0149,
        interaction_p = 0.0000,
        factor1 = "distance_method",
        factor2 = "ratio_type"
      ),
      "sample_size:ratio_type" = list(
        r2_increase = 0.0087,
        interaction_p = 0.0000,
        factor1 = "sample_size",
        factor2 = "ratio_type"
      ),
      "distance_method:sample_size" = list(
        r2_increase = 0.0057,
        interaction_p = 0.0000,
        factor1 = "distance_method",
        factor2 = "sample_size"
      ),
      "noise_level:structure" = list(
        r2_increase = 0.0026,
        interaction_p = 0.0000,
        factor1 = "noise_level",
        factor2 = "structure"
      )
    )
    
    # 显示纳入的交互项
    for (name in names(high_r2_interactions)) {
      info <- high_r2_interactions[[name]]
      cat(sprintf("  ✓ %s: R²增加 = %.4f, p = %.4f [纳入]\n", 
                  gsub(":", " × ", name), 
                  info$r2_increase, info$interaction_p))
    }
  }
  
  # 提取交互项公式
  interaction_terms <- c()
  for (name in names(high_r2_interactions)) {
    info <- high_r2_interactions[[name]]
    if (!is.null(info$factor1) && !is.null(info$factor2)) {
      term <- paste(info$factor1, "*", info$factor2, sep = "")
      interaction_terms <- c(interaction_terms, term)
    }
  }
  
  cat(sprintf("\n共纳入 %d 个显著且R²>0.002的其他因素交互项\n", length(interaction_terms)))
  if (length(interaction_terms) > 0) {
    cat(sprintf("交互项: %s\n", paste(interaction_terms, collapse = ", ")))
  }
  
  return(list(
    interactions = high_r2_interactions,
    terms = interaction_terms
  ))
}

# 5折交叉验证函数（从05程序复制）
# 使用全局训练集均值作为R²计算基准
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

# 建立含交互项的多元线性回归模型
# 修改：添加test_data参数，在训练集训练，在测试集评估
build_interaction_model <- function(train_data, test_data, indicator, indicator_name, 
                                    regression_results, group_results) {
  cat(sprintf("\n========================================\n"))
  cat(sprintf("%s 的交互模型（训练集训练 + 测试集评估）\n", indicator_name))
  cat(sprintf("========================================\n"))
  
  # 计算训练集均值（作为R²计算的基准）
  train_mean <- mean(train_data$sample_loss_rate)
  cat(sprintf("训练集样本量损失率均值: %.4f\n", train_mean))
  
  # 从回归分析结果中提取显著的其他因素
  factors_info <- get_significant_factors_from_results(indicator, regression_results)
  sig_factors <- factors_info$significant
  
  # 从分组分析结果中提取显著的交互项（预测指标与其他因素）
  interactions_info <- get_significant_interactions_from_results(indicator, group_results)
  sig_interactions <- interactions_info$significant
  
  # 提取其他因素间显著且R²增加>0.002的交互项
  factor_interactions_info <- get_high_r2_factor_interactions()
  factor_interaction_terms <- factor_interactions_info$terms
  
  # 检查是否有足够的变量
  if (length(sig_factors) == 0) {
    cat("警告：没有显著的其他因素，仅使用预测指标\n")
    sig_factors <- c()
  }
  
  if (length(sig_interactions) == 0) {
    cat("警告：没有显著的交互项，仅建立主效应模型\n")
  }
  
  # 构建模型公式
  all_terms <- c()
  
  # 基础项：预测指标
  all_terms <- c(all_terms, indicator)
  
  # 主效应：其他显著因素
  if (length(sig_factors) > 0) {
    all_terms <- c(all_terms, sig_factors)
  }
  
  # 交互效应1：预测指标与其他因素的交互
  if (length(sig_interactions) > 0) {
    pred_interactions <- paste(indicator, "*", sig_interactions, sep = "")
    all_terms <- c(all_terms, pred_interactions)
  }
  
  # 交互效应2：其他因素间显著且R²>0.002的交互
  if (length(factor_interaction_terms) > 0) {
    cat(sprintf("\n加入其他因素间显著且R²>0.002的交互项: %s\n", 
                paste(factor_interaction_terms, collapse = ", ")))
    all_terms <- c(all_terms, factor_interaction_terms)
  }
  
  # 组合成最终公式
  formula_str <- paste("sample_loss_rate ~", paste(all_terms, collapse = " + "))
  
  cat(sprintf("\n最终模型公式: %s\n", formula_str))
  
  # 设置因子水平（确保参考组一致）
  # 将所有字符型分类变量转换为因子
  categorical_vars <- c("distance_method", "noise_level", "sample_size", 
                        "structure", "ratio_type", "source", "matching_method")
  
  for (var in categorical_vars) {
    if (var %in% colnames(train_data)) {
      # 获取实际存在的水平值
      train_levels <- unique(na.omit(train_data[[var]]))
      test_levels <- unique(na.omit(test_data[[var]]))
      all_levels <- union(train_levels, test_levels)
      
      # 转换为因子（使用所有水平，确保训练集和测试集一致）
      train_data[[var]] <- factor(train_data[[var]], levels = all_levels)
      test_data[[var]] <- factor(test_data[[var]], levels = all_levels)
      
      cat(sprintf("  %s: 转换为因子，%d 个水平\n", var, length(all_levels)))
    }
  }
  
  # 特别设置ratio_type的参考组
  if ("ratio_type" %in% colnames(train_data)) {
    train_data$ratio_type <- relevel(train_data$ratio_type, ref = "1:1匹配")
    test_data$ratio_type <- relevel(test_data$ratio_type, ref = "1:1匹配")
    cat("  ratio_type: 参考组设置为 '1:1匹配'\n")
  }
  
  # 检查模型公式中所有因子变量的水平数
  cat("\n检查模型公式中的因子变量...\n")
  formula_vars <- all.vars(as.formula(formula_str))
  single_level_vars <- c()
  
  for (var in formula_vars) {
    if (var %in% colnames(train_data) && is.factor(train_data[[var]])) {
      actual_levels <- length(unique(na.omit(train_data[[var]])))
      defined_levels <- length(levels(train_data[[var]]))
      cat(sprintf("  %s: 实际水平数=%d, 定义水平数=%d\n", var, actual_levels, defined_levels))
      if (actual_levels < 2) {
        cat(sprintf("  错误：%s 在训练集中只有 %d 个水平，无法拟合模型\n", var, actual_levels))
        single_level_vars <- c(single_level_vars, var)
      }
    }
  }
  
  # 如果有单水平因子，从公式中移除
  if (length(single_level_vars) > 0) {
    cat(sprintf("\n警告：以下变量只有1个水平，将从模型中移除: %s\n", 
                paste(single_level_vars, collapse = ", ")))
    
    # 移除包含这些变量的项
    for (var in single_level_vars) {
      # 移除主效应
      all_terms <- all_terms[!grepl(paste0("^", var, "$"), all_terms)]
      # 移除交互项
      all_terms <- all_terms[!grepl(var, all_terms)]
    }
    
    # 重新构建公式
    if (length(all_terms) == 0) {
      cat("错误：所有变量都被移除，无法拟合模型\n")
      return(NULL)
    }
    
    formula_str <- paste("sample_loss_rate ~", paste(all_terms, collapse = " + "))
    cat(sprintf("调整后模型公式: %s\n", formula_str))
  }
  
  # 拟合模型（使用训练集）
  formula <- as.formula(formula_str)
  cat("\n正在拟合模型...\n")
  model <- lm(formula, data = train_data)
  
  # 输出模型摘要
  cat("\n模型摘要（训练集）:\n")
  print(summary(model))
  
  # 方差分析（ANOVA）
  cat("\n方差分析（ANOVA）:\n")
  print(anova(model))
  
  # ==================== 5折交叉验证 ====================
  cat("\n========================================\n")
  cat("5折交叉验证\n")
  cat("========================================\n")
  
  cv_results <- cross_validation_lm(formula, train_data, k = 5, seed = 123)
  
  # ==================== 最终训练集评估 ====================
  cat("\n========================================\n")
  cat("最终训练集性能评估\n")
  cat("========================================\n")
  
  # 训练集预测
  train_pred <- predict(model, train_data)
  train_actual <- train_data$sample_loss_rate
  n_train <- nrow(train_data)
  p <- length(coef(model)) - 1
  
  # 训练集R²（使用训练集均值作为基准）
  train_r2 <- 1 - sum((train_actual - train_pred)^2) / sum((train_actual - train_mean)^2)
  train_adj_r2 <- 1 - (1 - train_r2) * (n_train - 1) / (n_train - p - 1)
  train_rmse <- sqrt(mean((train_actual - train_pred)^2))
  train_mae <- mean(abs(train_actual - train_pred))
  
  cat(sprintf("最终训练集R²: %.4f\n", train_r2))
  cat(sprintf("最终训练集调整R²: %.4f\n", train_adj_r2))
  cat(sprintf("最终训练集RMSE: %.4f\n", train_rmse))
  cat(sprintf("最终训练集MAE: %.4f\n", train_mae))
  cat(sprintf("CV验证集R²: %.4f\n", cv_results$CV_R2))
  
  # ==================== 测试集评估 ====================
  cat("\n========================================\n")
  cat("测试集性能评估\n")
  cat("========================================\n")
  
  # 测试集预测
  test_pred <- predict(model, test_data)
  test_actual <- test_data$sample_loss_rate
  n_test <- nrow(test_data)
  
  # 测试集R²（使用训练集均值作为基准）
  test_r2 <- 1 - sum((test_actual - test_pred)^2) / sum((test_actual - train_mean)^2)
  test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
  test_rmse <- sqrt(mean((test_actual - test_pred)^2))
  test_mae <- mean(abs(test_actual - test_pred))
  
  cat(sprintf("测试集R²: %.4f\n", test_r2))
  cat(sprintf("测试集调整R²: %.4f\n", test_adj_r2))
  cat(sprintf("测试集RMSE: %.4f\n", test_rmse))
  cat(sprintf("测试集MAE: %.4f\n", test_mae))
  
  # 计算过拟合度
  overfitting_degree <- train_r2 - test_r2
  cat(sprintf("\n过拟合度: %.4f\n", overfitting_degree))
  
  # 计算AIC和BIC（基于训练集）
  aic <- AIC(model)
  bic <- BIC(model)
  cat(sprintf("AIC: %.2f\n", aic))
  cat(sprintf("BIC: %.2f\n", bic))

  # 提取并报告显著的交互项
  coef_summary <- summary(model)$coefficients
  interaction_rows <- grep(":", rownames(coef_summary), value = TRUE)

  if (length(interaction_rows) > 0) {
    cat("\n显著的交互项（p < 0.05）:\n")
    for (term in interaction_rows) {
      p_val <- coef_summary[term, "Pr(>|t|)"]
      if (p_val < 0.05) {
        est <- coef_summary[term, "Estimate"]
        cat(sprintf("  %s: 系数 = %.4f, p = %.4e **\n", term, est, p_val))
      }
    }
  }

  # 保存模型结果（包含纳入/排除变量信息和训练/测试集性能）
  result <- list(
    indicator = indicator,
    indicator_name = indicator_name,
    model = model,
    formula = formula_str,
    significant_factors = sig_factors,
    excluded_factors = factors_info$excluded,
    significant_interactions = sig_interactions,
    excluded_interactions = interactions_info$excluded,
    train_r2 = train_r2,
    train_adj_r2 = train_adj_r2,
    train_rmse = train_rmse,
    train_mae = train_mae,
    test_r2 = test_r2,
    test_adj_r2 = test_adj_r2,
    test_rmse = test_rmse,
    test_mae = test_mae,
    cv_r2 = cv_results$CV_R2,
    overfitting_degree = overfitting_degree,
    aic = aic,
    bic = bic
  )

  # 添加到全局模型参数汇总表
  if (exists("add_model_to_comparison")) {
    add_model_to_comparison(
      Model_Type = "Interaction_Linear_Regression",
      Predictor = indicator_name,
      Sample_Condition = "Train_Test",
      Train_R2 = train_r2,
      Test_R2 = test_r2,
      Train_AdjR2 = train_adj_r2,
      Test_AdjR2 = test_adj_r2,
      Train_RMSE = train_rmse,
      Test_RMSE = test_rmse,
      Train_MAE = train_mae,
      Test_MAE = test_mae,
      Overfitting_Degree = overfitting_degree,
      CV_R2 = cv_results$CV_R2,
      OOB_R2 = NA
    )
  }

  return(result)
}

# 模型比较和汇总
summarize_models <- function(model_results) {
  cat("\n========================================\n")
  cat("模型比较汇总\n")
  cat("========================================\n")
  
  summary_table <- data.frame(
    预测指标 = sapply(model_results, function(x) x$indicator_name),
    训练集R方 = sapply(model_results, function(x) round(x$train_r2, 4)),
    测试集R方 = sapply(model_results, function(x) round(x$test_r2, 4)),
    训练集调整R方 = sapply(model_results, function(x) round(x$train_adj_r2, 4)),
    测试集调整R方 = sapply(model_results, function(x) round(x$test_adj_r2, 4)),
    CV_R方 = sapply(model_results, function(x) ifelse(is.null(x$cv_r2), NA, round(x$cv_r2, 4))),
    纳入因素数 = sapply(model_results, function(x) length(x$significant_factors)),
    排除因素数 = sapply(model_results, function(x) length(x$excluded_factors)),
    纳入交互项数 = sapply(model_results, function(x) length(x$significant_interactions)),
    排除交互项数 = sapply(model_results, function(x) length(x$excluded_interactions))
  )
  
  print(summary_table)
  
  # 详细列出每个模型的纳入和排除变量
  cat("\n========================================\n")
  cat("变量纳入/排除详情\n")
  cat("========================================\n")
  
  # 获取显著且R²>0.002的其他因素交互项信息
  factor_interactions_info <- get_high_r2_factor_interactions()
  
  for (indicator in names(model_results)) {
    result <- model_results[[indicator]]
    cat(sprintf("\n【%s】\n", result$indicator_name))
    
    cat(sprintf("  纳入的其他因素 (%d个): %s\n", 
                length(result$significant_factors),
                ifelse(length(result$significant_factors) > 0, 
                       paste(result$significant_factors, collapse = ", "), "无")))
    
    cat(sprintf("  排除的其他因素 (%d个): %s\n", 
                length(result$excluded_factors),
                ifelse(length(result$excluded_factors) > 0, 
                       paste(result$excluded_factors, collapse = ", "), "无")))
    
    cat(sprintf("  纳入的预测指标交互项 (%d个): %s\n", 
                length(result$significant_interactions),
                ifelse(length(result$significant_interactions) > 0, 
                       paste(result$significant_interactions, collapse = ", "), "无")))
    
    cat(sprintf("  排除的预测指标交互项 (%d个): %s\n", 
                length(result$excluded_interactions),
                ifelse(length(result$excluded_interactions) > 0, 
                       paste(result$excluded_interactions, collapse = ", "), "无")))
    
    # 显示其他因素间显著且R²>0.002的交互项
    if (length(factor_interactions_info$terms) > 0) {
      cat(sprintf("  纳入的其他因素交互项 (显著且R²>0.002, %d个): %s\n", 
                  length(factor_interactions_info$terms),
                  paste(factor_interactions_info$terms, collapse = ", ")))
    }
  }
  
  return(summary_table)
}

# 绘制模型诊断图
plot_model_diagnostics <- function(model_results) {
  cat("\n========================================\n")
  cat("绘制模型诊断图\n")
  cat("========================================\n")
  
  for (result in model_results) {
    model <- result$model
    name <- result$indicator_name
    
    # 创建诊断图
    png(file.path(output_dir, sprintf("06_%s模型诊断图.png", name)), 
        width = 1200, height = 1000, res = 150)
    
    par(mfrow = c(2, 2))
    plot(model)
    title(paste(name, "- 模型诊断"), line = 3, outer = TRUE)
    
    dev.off()
    cat(sprintf("%s模型诊断图已保存\n", name))
  }
}

# ==================== LASSO回归模型构建 ====================

# 构建LASSO回归模型
# 修改：添加test_data参数，在训练集训练，在测试集评估
build_lasso_model <- function(train_data, test_data, indicator, indicator_name, lm_model_result) {
  cat(sprintf("\n========================================\n"))
  cat(sprintf("%s 的LASSO回归模型（训练集训练 + 测试集评估）\n", indicator_name))
  cat(sprintf("========================================\n"))
  
  # 计算训练集均值（作为R²计算的基准）
  train_mean <- mean(train_data$sample_loss_rate)
  cat(sprintf("训练集样本量损失率均值: %.4f\n", train_mean))
  
  # 检查glmnet包
  if (!require("glmnet", character.only = TRUE)) {
    install.packages("glmnet", repos = "https://cran.r-project.org")
    library(glmnet)
  }
  
  # 获取原线性模型的公式和变量
  formula_str <- lm_model_result$formula
  cat(sprintf("基于线性模型变量构建LASSO模型\n"))
  cat(sprintf("原模型公式: %s\n", formula_str))
  
  # 将所有字符型分类变量转换为因子（确保与线性模型一致）
  cat("\n转换分类变量为因子...\n")
  categorical_vars <- c("distance_method", "noise_level", "sample_size", 
                        "structure", "ratio_type", "source", "matching_method")
  
  for (var in categorical_vars) {
    if (var %in% colnames(train_data)) {
      train_levels <- unique(na.omit(train_data[[var]]))
      test_levels <- unique(na.omit(test_data[[var]]))
      all_levels <- union(train_levels, test_levels)
      
      train_data[[var]] <- factor(train_data[[var]], levels = all_levels)
      test_data[[var]] <- factor(test_data[[var]], levels = all_levels)
      cat(sprintf("  %s: %d 个水平\n", var, length(all_levels)))
    }
  }
  
  # 准备模型矩阵
  tryCatch({
    # 使用原模型的公式创建模型矩阵
    formula_obj <- as.formula(formula_str)
    
    # ==================== 训练集 ====================
    # 创建设计矩阵（X）和响应变量（y）
    y_train <- train_data$sample_loss_rate
    
    # 检查模型公式中的因子变量水平数（避免单水平因子导致错误）
    cat("\n检查模型公式中的因子变量...\n")
    formula_vars_lasso <- all.vars(formula_obj)
    single_level_vars_lasso <- c()
    
    for (var in formula_vars_lasso) {
      if (var %in% colnames(train_data) && is.factor(train_data[[var]])) {
        actual_levels <- length(unique(na.omit(train_data[[var]])))
        defined_levels <- length(levels(train_data[[var]]))
        cat(sprintf("  %s: 实际水平数=%d, 定义水平数=%d\n", var, actual_levels, defined_levels))
        if (actual_levels < 2) {
          cat(sprintf("  错误：%s 在训练集中只有 %d 个水平\n", var, actual_levels))
          single_level_vars_lasso <- c(single_level_vars_lasso, var)
        }
      }
    }
    
    # 如果有单水平因子，调整公式
    if (length(single_level_vars_lasso) > 0) {
      cat(sprintf("\n警告：以下变量只有1个水平: %s\n", 
                  paste(single_level_vars_lasso, collapse = ", ")))
      cat("LASSO将自动处理这些变量（model.matrix会创建适当的哑变量）\n")
    }
    
    # 使用model.matrix创建设计矩阵（自动处理因子变量和交互项）
    X_train <- model.matrix(formula_obj, data = train_data)[, -1]  # 去掉截距列
    
    # 添加多次项（平方项）
    cat("\n添加预测指标的平方项（多次项）...\n")
    indicator <- lm_model_result$indicator
    
    if (indicator %in% colnames(train_data) && is.numeric(train_data[[indicator]])) {
      squared_term <- train_data[[indicator]]^2
      X_train <- cbind(X_train, squared_term)
      colnames(X_train)[ncol(X_train)] <- paste0(indicator, "_squared")
      cat(sprintf("  添加平方项: %s_squared\n", indicator))
    } else {
      cat(sprintf("  警告：预测指标 %s 不存在或非数值型，跳过添加多次项\n", indicator))
    }
    
    cat(sprintf("训练集设计矩阵维度: %d 行 × %d 列\n", nrow(X_train), ncol(X_train)))
    
    # ==================== 测试集 ====================
    # 创建测试集设计矩阵
    y_test <- test_data$sample_loss_rate
    X_test <- model.matrix(formula_obj, data = test_data)[, -1]
    
    # 添加平方项到测试集
    if (indicator %in% colnames(test_data) && is.numeric(test_data[[indicator]])) {
      squared_term_test <- test_data[[indicator]]^2
      X_test <- cbind(X_test, squared_term_test)
      colnames(X_test)[ncol(X_test)] <- paste0(indicator, "_squared")
    }
    
    cat(sprintf("测试集设计矩阵维度: %d 行 × %d 列\n", nrow(X_test), ncol(X_test)))
    
    # 使用交叉验证选择最优lambda（在训练集上进行）
    cat("\n进行交叉验证选择最优lambda...\n")
    set.seed(123)
    cv_fit <- cv.glmnet(X_train, y_train, alpha = 1, nfolds = 10)
    
    lambda_min <- cv_fit$lambda.min
    lambda_1se <- cv_fit$lambda.1se
    
    cat(sprintf("最优lambda (min): %.6f\n", lambda_min))
    cat(sprintf("最优lambda (1se): %.6f\n", lambda_1se))
    
    # 计算CV R²（从cv.glmnet的MSE转换）
    # cv_fit$cvm 是在每个lambda下的交叉验证平均MSE
    # 找到lambda_min对应的索引
    lambda_idx <- which(cv_fit$lambda == lambda_min)
    if (length(lambda_idx) == 0) {
      lambda_idx <- which.min(abs(cv_fit$lambda - lambda_min))
    }
    cv_mse <- cv_fit$cvm[lambda_idx]
    
    # 计算零模型（仅用截距）的MSE作为基准
    null_mse <- mean((y_train - mean(y_train))^2)
    
    # CV R² = 1 - CV_MSE / Null_MSE
    cv_r2_lasso <- 1 - cv_mse / null_mse
    cat(sprintf("交叉验证MSE (lambda.min): %.6f\n", cv_mse))
    cat(sprintf("零模型MSE: %.6f\n", null_mse))
    cat(sprintf("CV R² (lambda.min): %.4f\n", cv_r2_lasso))
    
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
    
    intercept <- non_zero_coef[1, 1]
    cat(sprintf("%-50s %12.4f\n", "(截距)", intercept))
    cat(sprintf("========================================\n"))
    
    # ==================== 训练集评估 ====================
    cat("\n========================================\n")
    cat("训练集性能评估\n")
    cat("========================================\n")
    
    y_train_pred <- predict(lasso_model, newx = X_train)
    n_train <- length(y_train)
    p <- n_nonzero
    
    # 训练集R²（使用训练集均值作为基准）
    ss_res_train <- sum((y_train - y_train_pred)^2)
    ss_tot_train <- sum((y_train - train_mean)^2)
    train_r2 <- 1 - ss_res_train / ss_tot_train
    train_adj_r2 <- 1 - (1 - train_r2) * (n_train - 1) / (n_train - p - 1)
    train_rmse <- sqrt(mean((y_train - y_train_pred)^2))
    train_mae <- mean(abs(y_train - y_train_pred))
    
    cat(sprintf("训练集R²: %.4f\n", train_r2))
    cat(sprintf("训练集调整R²: %.4f\n", train_adj_r2))
    cat(sprintf("训练集RMSE: %.4f\n", train_rmse))
    cat(sprintf("训练集MAE: %.4f\n", train_mae))
    
    # ==================== 测试集评估 ====================
    cat("\n========================================\n")
    cat("测试集性能评估\n")
    cat("========================================\n")
    
    y_test_pred <- predict(lasso_model, newx = X_test)
    n_test <- length(y_test)
    
    # 测试集R²（使用训练集均值作为基准）
    ss_res_test <- sum((y_test - y_test_pred)^2)
    ss_tot_test <- sum((y_test - train_mean)^2)
    test_r2 <- 1 - ss_res_test / ss_tot_test
    test_adj_r2 <- 1 - (1 - test_r2) * (n_test - 1) / (n_test - p - 1)
    test_rmse <- sqrt(mean((y_test - y_test_pred)^2))
    test_mae <- mean(abs(y_test - y_test_pred))
    
    cat(sprintf("测试集R²: %.4f\n", test_r2))
    cat(sprintf("测试集调整R²: %.4f\n", test_adj_r2))
    cat(sprintf("测试集RMSE: %.4f\n", test_rmse))
    cat(sprintf("测试集MAE: %.4f\n", test_mae))
    
    # 计算过拟合度
    overfitting_degree <- train_r2 - test_r2
    cat(sprintf("\n过拟合度: %.4f\n", overfitting_degree))
    
    # 与线性模型比较
    cat(sprintf("\n与线性模型比较:\n"))
    cat(sprintf("  线性模型 训练R²: %.4f, 测试R²: %.4f\n", lm_model_result$train_r2, lm_model_result$test_r2))
    cat(sprintf("  LASSO模型 训练R²: %.4f, 测试R²: %.4f\n", train_r2, test_r2))
    cat(sprintf("  训练R²变化: %+.4f\n", train_r2 - lm_model_result$train_r2))
    cat(sprintf("  测试R²变化: %+.4f\n", test_r2 - lm_model_result$test_r2))
    
    # 保存结果
    result <- list(
      indicator = indicator,
      indicator_name = indicator_name,
      model = lasso_model,
      cv_fit = cv_fit,
      lambda_min = lambda_min,
      lambda_1se = lambda_1se,
      cv_r2 = cv_r2_lasso,  # 添加LASSO交叉验证R²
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

    # 添加到全局模型参数汇总表
    if (exists("add_model_to_comparison")) {
      add_model_to_comparison(
        Model_Type = "LASSO_Regression",
        Predictor = indicator_name,
        Sample_Condition = "Train_Test",
        Train_R2 = train_r2,
        Test_R2 = test_r2,
        Train_AdjR2 = train_adj_r2,
        Test_AdjR2 = test_adj_r2,
        Train_RMSE = train_rmse,
        Test_RMSE = test_rmse,
        Train_MAE = train_mae,
        Test_MAE = test_mae,
        Overfitting_Degree = overfitting_degree,
        CV_R2 = cv_r2_lasso,  # LASSO交叉验证R²
        OOB_R2 = NA
      )
    }

    return(result)
    
  }, error = function(e) {
    cat(sprintf("错误：构建LASSO模型失败 - %s\n", e$message))
    return(NULL)
  })
}

# 绘制LASSO模型结果图
plot_lasso_results <- function(lasso_results) {
  cat("\n========================================\n")
  cat("绘制LASSO模型结果图\n")
  cat("========================================\n")
  
  for (result in lasso_results) {
    if (is.null(result)) next
    
    name <- result$indicator_name
    
    # 创建LASSO结果图
    png(file.path(output_dir, sprintf("06_%s_LASSO模型图.png", name)), 
        width = 1400, height = 1000, res = 150)
    
    par(mfrow = c(2, 2))
    
    # 1. 交叉验证曲线
    plot(result$cv_fit)
    title("交叉验证选择lambda", line = 2)
    
    # 2. 系数路径图
    plot(result$model, xvar = "lambda", label = TRUE)
    title("LASSO系数路径", line = 2)
    
    # 3. 实际值 vs 预测值（使用训练集）
    y_pred <- predict(result$model, newx = result$X_train)
    plot(result$y_train, y_pred, 
         xlab = "实际值", ylab = "预测值",
         main = "实际值 vs 预测值（训练集）",
         pch = 20, col = rgb(0, 0, 0.8, 0.3))
    abline(0, 1, col = "red", lty = 2)
    
    # 4. 残差分布
    residuals <- result$y_train - y_pred
    hist(residuals, breaks = 50, 
         main = "残差分布",
         xlab = "残差", col = "lightblue", border = "white")
    abline(v = 0, col = "red", lty = 2, lwd = 2)
    
    dev.off()
    cat(sprintf("%s LASSO模型图已保存\n", name))
  }
}

# 汇总LASSO模型结果
summarize_lasso_models <- function(lasso_results, lm_results) {
  cat("\n========================================\n")
  cat("LASSO模型汇总比较\n")
  cat("========================================\n")
  
  summary_table <- data.frame(
    预测指标 = character(),
    线性模型_训练R2 = numeric(),
    LASSO_训练R2 = numeric(),
    训练R2变化 = numeric(),
    线性模型_测试R2 = numeric(),
    LASSO_测试R2 = numeric(),
    测试R2变化 = numeric(),
    非零系数个数 = integer(),
    总系数个数 = integer(),
    最优lambda = numeric(),
    训练RMSE = numeric(),
    测试RMSE = numeric(),
    过拟合度 = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (i in 1:length(lasso_results)) {
    lasso_result <- lasso_results[[i]]
    lm_result <- lm_results[[i]]
    
    if (is.null(lasso_result)) next
    
    summary_table <- rbind(summary_table, data.frame(
      预测指标 = lasso_result$indicator_name,
      线性模型_训练R2 = round(lm_result$train_r2, 4),
      LASSO_训练R2 = round(lasso_result$train_r2, 4),
      训练R2变化 = round(lasso_result$train_r2 - lm_result$train_r2, 4),
      线性模型_测试R2 = round(lm_result$test_r2, 4),
      LASSO_测试R2 = round(lasso_result$test_r2, 4),
      测试R2变化 = round(lasso_result$test_r2 - lm_result$test_r2, 4),
      非零系数个数 = lasso_result$n_nonzero,
      总系数个数 = nrow(lasso_result$coefficients) - 1,
      最优lambda = round(lasso_result$lambda_min, 6),
      训练RMSE = round(lasso_result$train_rmse, 4),
      测试RMSE = round(lasso_result$test_rmse, 4),
      过拟合度 = round(lasso_result$overfitting_degree, 4)
    ))
  }
  
  print(summary_table)
  
  cat("\n说明:\n")
  cat("  - LASSO通过L1正则化进行变量选择，将不重要的系数压缩为0\n")
  cat("  - 非零系数个数反映模型复杂度（越小越简洁）\n")
  cat("  - 测试R²反映模型泛化能力\n")
  cat("  - 过拟合度 = 训练R² - 测试R²（越小越好）\n")
  
  return(summary_table)
}

# 输出所有LASSO模型的非零系数详情
print_lasso_coefficients <- function(lasso_results) {
  cat("\n========================================\n")
  cat("所有LASSO模型的非零系数详情\n")
  cat("========================================\n")
  
  for (lasso_result in lasso_results) {
    if (is.null(lasso_result)) next
    
    cat(sprintf("\n【%s】\n", lasso_result$indicator_name))
    cat(sprintf("非零系数个数: %d (含截距)\n", nrow(lasso_result$non_zero_coef)))
    cat(sprintf("最优lambda: %.6f\n", lasso_result$lambda_min))
    cat(sprintf("训练R²: %.4f, 训练调整R²: %.4f\n", lasso_result$train_r2, lasso_result$train_adj_r2))
    cat("\n")
    
    # 获取非零系数并排序
    non_zero_coef <- lasso_result$non_zero_coef
    coef_abs <- abs(non_zero_coef[-1, ])  # 去掉截距
    sorted_idx <- order(coef_abs, decreasing = TRUE)
    
    # 输出表头
    cat(sprintf("%-5s %-50s %12s %12s\n", "序号", "变量名", "系数值", "|系数|"))
    cat(sprintf("%-5s %-50s %12s %12s\n", "----", "------", "------", "------"))
    
    # 输出所有非零系数（按绝对值降序）
    for (i in 1:length(sorted_idx)) {
      idx <- sorted_idx[i]
      var_name <- rownames(non_zero_coef)[idx + 1]
      coef_val <- non_zero_coef[idx + 1, 1]
      cat(sprintf("%-5d %-50s %12.4f %12.4f\n", i, var_name, coef_val, abs(coef_val)))
    }
    
    # 输出截距
    intercept <- non_zero_coef[1, 1]
    cat(sprintf("%-5s %-50s %12.4f %12.4f\n", "-", "(截距)", intercept, abs(intercept)))
    cat("\n")
  }
}

# 主函数
main <- function() {
  cat("开始样本量损失率建模分析...\n\n")
  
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
  
  # 检查是否存在之前的分析结果
  # 注意：05程序返回的对象名是 performance_regression_results
  if (!exists("performance_regression_results")) {
    cat("警告：未找到 performance_regression_results 对象\n")
    cat("请先运行05分析预测性能与样本量损失率关系.R\n")
    return(NULL)
  }
  
  if (!exists("performance_group_results")) {
    cat("警告：未找到 performance_group_results 对象\n")
    cat("请先运行05分析预测性能与样本量损失率关系.R\n")
    return(NULL)
  }
  
  cat("检测到之前的分析结果：\n")
  cat(sprintf("  - performance_regression_results: %s\n", paste(names(performance_regression_results), collapse = ", ")))
  cat(sprintf("  - performance_group_results: %s\n", paste(names(performance_group_results), collapse = ", ")))
  cat("\n")
  
  # 定义四个预测性能指标
  performance_indicators <- c("c_statistic", "brier_score", "f1_score", "youden_index")
  indicator_names <- c("C统计量", "Brier得分", "F1得分", "Youden指数")
  
  # 存储所有模型结果
  all_models <- list()
  
  # 对每个指标建立交互模型（使用训练集）
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (indicator %in% colnames(train_data)) {
      model_result <- build_interaction_model(train_data, test_data, indicator, name, 
                                               performance_regression_results, 
                                               performance_group_results)
      all_models[[indicator]] <- model_result
    } else {
      cat(sprintf("警告：%s 列不存在\n", name))
    }
  }
  
  # 模型比较
  summary_table <- summarize_models(all_models)
  
  # 绘制诊断图
  plot_model_diagnostics(all_models)
  
  # ==================== 构建LASSO模型 ====================
  cat("\n========================================\n")
  cat("开始构建LASSO回归模型\n")
  cat("========================================\n")
  
  # 存储LASSO模型结果
  lasso_models <- list()
  
  # 对每个指标构建LASSO模型（使用训练集训练，测试集评估）
  for (i in 1:length(performance_indicators)) {
    indicator <- performance_indicators[i]
    name <- indicator_names[i]
    
    if (indicator %in% names(all_models)) {
      lasso_result <- build_lasso_model(train_data, test_data, indicator, name, all_models[[indicator]])
      lasso_models[[indicator]] <- lasso_result
    }
  }
  
  # 绘制LASSO结果图
  plot_lasso_results(lasso_models)
  
  # 汇总LASSO模型
  lasso_summary <- summarize_lasso_models(lasso_models, all_models)
  
  # 输出所有LASSO模型的非零系数详情
  print_lasso_coefficients(lasso_models)
  
  # 保存LASSO结果到全局环境
  assign("lasso_model_results", lasso_models, envir = .GlobalEnv)
  cat("\nLASSO模型结果已保存到 lasso_model_results\n")
  
  cat("\n========================================\n")
  cat("样本量损失率建模分析完成\n")
  cat("========================================\n")
  
  # 显示最终的模型参数汇总表
  if (exists("model_comparison_table") && nrow(model_comparison_table) > 0) {
    cat("\n========================================\n")
    cat("当前模型参数汇总表\n")
    cat("========================================\n")
    print(model_comparison_table, row.names = FALSE)
    cat(sprintf("\n汇总表共 %d 条记录\n", nrow(model_comparison_table)))
  }
  
  # 关闭日志
  sink()
  close(log_con)
  cat("\n日志文件已保存:", log_file, "\n")
  
  return(list(lm_models = all_models, lasso_models = lasso_models))
}

# 运行主函数
modeling_results <- main()
