# 倾向性评分匹配分析脚本（分类回归树，无匹配数据输出）
# 功能：对变量筛选分析生成的step_data和lasso_data进行PSM分析，使用分类回归树评分方法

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
required_packages <- c("MatchIt", "pROC", "rpart", "future", "furrr")

# 安装并加载包
install_if_missing(required_packages)

# PSM分析函数（单个匹配比例和单个评分方法）
perform_psm_single_method <- function(data, data_type, sample_size, noise_level, structure, ratio, ratio_type, distance_method_name, distance_method) {
  # 提取协变量
  covariates <- setdiff(names(data), c("Z", "Y"))
  
  if (length(covariates) == 0) {
    warning("没有协变量可用，跳过分析")
    return(list(result = NULL, matched_data = NULL, dataset_name = NULL))
  }
  
  # 构建公式
  formula <- as.formula(paste("Z ~", paste(covariates, collapse = " + ")))
  
  # 记录原始样本量
  original_n <- nrow(data)
  original_treatment <- sum(data$Z == 1)
  original_control <- sum(data$Z == 0)
  
  # 计算处理组与对照组的比例
  if (original_treatment > 0) {
    original_ratio <- original_control / original_treatment
    max_matching_ratio <- floor(original_ratio)
  } else {
    original_ratio <- 0
    max_matching_ratio <- 1
  }
  
  tryCatch({
    # 定义匹配参数
    matching_method <- "最近邻匹配"
    matching_ratio <- ratio
    
    # 手动拟合分类回归树模型
    rpart_model <- rpart::rpart(formula, data = data, method = "class")
    
    # 计算倾向评分（使用预测概率）
    ps <- predict(rpart_model, type = "prob")[, 2]  # 提取第二类（Z=1）的概率
    
    # 执行匹配
    m.out <- matchit(
      Z ~ .,  # 使用所有协变量
      data = data,
      method = "nearest",
      distance = ps,  # 使用手动计算的倾向评分
      ratio = matching_ratio,
      replace = FALSE,
      caliper = 0.2
    )
    
    # 获取匹配后的数据
    matched_data <- match.data(m.out)
    matched_n <- nrow(matched_data)
    matched_treatment <- sum(matched_data$Z == 1)
    matched_control <- sum(matched_data$Z == 0)
    
    # 计算样本量损失率
    loss_rate <- (original_n - matched_n) / original_n * 100
    
    # 计算C统计量
    c_statistic <- NA
    tryCatch({
      if (!is.null(ps)) {
        roc_obj <- roc(data$Z, ps, quiet = TRUE)
        c_statistic <- as.numeric(roc_obj$auc)
      }
    }, error = function(e) {
      warning("计算C统计量时出错: ", e$message)
    })
    
    # 计算平衡性指标
    bal_summary <- summary(m.out, standardize = TRUE)
    
    # 初始化向量
    smd_values <- c()
    variance_ratios <- c()
    
    # 尝试从bal_summary中提取SMD和方差比
    if (!is.null(bal_summary$sum.matched) && is.data.frame(bal_summary$sum.matched)) {
      if ("Std.Mean.Diff" %in% colnames(bal_summary$sum.matched)) {
        smd_values <- bal_summary$sum.matched$Std.Mean.Diff
      }
      if ("Variance.Ratio" %in% colnames(bal_summary$sum.matched)) {
        variance_ratios <- bal_summary$sum.matched$Variance.Ratio
      }
    }
    
    # 如果从summary中没有提取到，手动计算
    if (length(smd_values) == 0) {
      for (cov in covariates) {
        treat <- matched_data[matched_data$Z == 1, cov]
        control <- matched_data[matched_data$Z == 0, cov]
        
        mean_treat <- mean(treat, na.rm = TRUE)
        mean_control <- mean(control, na.rm = TRUE)
        sd_treat <- sd(treat, na.rm = TRUE)
        sd_control <- sd(control, na.rm = TRUE)
        pooled_sd <- sqrt((sd_treat^2 + sd_control^2) / 2)
        
        if (pooled_sd > 0) {
          smd <- (mean_treat - mean_control) / pooled_sd
          smd_values <- c(smd_values, smd)
        }
        
        var_treat <- var(treat, na.rm = TRUE)
        var_control <- var(control, na.rm = TRUE)
        if (var_control > 0) {
          vr <- var_treat / var_control
          variance_ratios <- c(variance_ratios, vr)
        }
      }
    }
    
    # 计算平均和最大SMD
    mean_smd <- if (length(smd_values) > 0) mean(abs(smd_values), na.rm = TRUE) else NA
    max_smd <- if (length(smd_values) > 0) max(abs(smd_values), na.rm = TRUE) else NA
    
    # 计算平均方差比
    mean_variance_ratio <- if (length(variance_ratios) > 0) mean(variance_ratios, na.rm = TRUE) else NA
    
    # 计算Brier得分
    brier_score <- NA
    tryCatch({
      if (!is.null(ps)) {
        brier_score <- mean((ps - data$Z)^2, na.rm = TRUE)
      }
    }, error = function(e) {
      warning("计算Brier得分时出错: ", e$message)
    })
    
    # 计算F1得分和Youden指数（需要分类阈值）
    f1_score <- NA
    youden_index <- NA
    tryCatch({
      if (!is.null(ps) && length(unique(data$Z)) == 2) {
        # 使用ROC曲线找最佳阈值（基于Youden指数）
        roc_obj <- roc(data$Z, ps, quiet = TRUE)
        
        # 尝试多种方式获取最佳阈值
        best_threshold <- NULL
        tryCatch({
          best_result <- coords(roc_obj, "best", ret = c("threshold", "sensitivity", "specificity"))
          # 处理不同版本的pROC返回格式
          if (is.data.frame(best_result)) {
            best_threshold <- best_result$threshold[1]
          } else if (is.vector(best_result)) {
            best_threshold <- best_result["threshold"]
          } else {
            best_threshold <- as.numeric(best_result[1])
          }
        }, error = function(e2) {
          # 如果coords失败，使用0.5作为默认阈值
          best_threshold <<- 0.5
        })
        
        if (is.null(best_threshold) || is.na(best_threshold)) {
          best_threshold <- 0.5
        }
        
        # 基于最佳阈值计算混淆矩阵
        pred_class <- ifelse(ps > best_threshold, 1, 0)
        TP <- sum(pred_class == 1 & data$Z == 1, na.rm = TRUE)
        FP <- sum(pred_class == 1 & data$Z == 0, na.rm = TRUE)
        FN <- sum(pred_class == 0 & data$Z == 1, na.rm = TRUE)
        TN <- sum(pred_class == 0 & data$Z == 0, na.rm = TRUE)
        
        # 计算F1得分
        precision <- if (TP + FP > 0) TP / (TP + FP) else 0
        recall <- if (TP + FN > 0) TP / (TP + FN) else 0
        f1_score <- if (precision + recall > 0) 2 * (precision * recall) / (precision + recall) else 0
        
        # 计算Youden指数
        sensitivity <- if (TP + FN > 0) TP / (TP + FN) else 0
        specificity <- if (TN + FP > 0) TN / (TN + FP) else 0
        youden_index <- sensitivity + specificity - 1
      }
    }, error = function(e) {
      warning("计算F1得分和Youden指数时出错: ", e$message)
    })
    
    # 创建结果
    result <- data.frame(
      data_type = data_type,
      sample_size = sample_size,
      noise_level = noise_level,
      structure = structure,
      matching_method = matching_method,
      distance_method = distance_method_name,
      matching_ratio = matching_ratio,
      ratio_type = ratio_type,
      original_ratio = original_ratio,
      max_matching_ratio = max_matching_ratio,
      mean_smd = mean_smd,
      max_smd = max_smd,
      mean_variance_ratio = mean_variance_ratio,
      sample_loss_rate = loss_rate,
      c_statistic = c_statistic,
      brier_score = brier_score,
      f1_score = f1_score,
      youden_index = youden_index,
      original_n = original_n,
      matched_n = matched_n,
      original_treatment = original_treatment,
      original_control = original_control,
      matched_treatment = matched_treatment,
      matched_control = matched_control,
      stringsAsFactors = FALSE
    )
    
    # 返回结果
    return(list(result = result, matched_data = NULL, dataset_name = NULL))
    
  }, error = function(e) {
    warning("PSM分析失败 (", data_type, "-", sample_size, "-", noise_level, "-", structure, ", 比例:", ratio, "): ", e$message)
    return(list(result = NULL, matched_data = NULL, dataset_name = NULL))
  })
}

# PSM分析函数（同时执行1:1和最大比例匹配，使用分类回归树评分方法）
perform_psm <- function(data, data_type, sample_size, noise_level, structure) {
  # 计算最大匹配比例
  original_treatment <- sum(data$Z == 1)
  original_control <- sum(data$Z == 0)
  
  if (original_treatment > 0) {
    original_ratio <- original_control / original_treatment
    max_matching_ratio <- floor(original_ratio)
  } else {
    max_matching_ratio <- 1
  }
  
  # 存储所有结果
  results <- list()
  result_index <- 1
  
  # 提取协变量
  covariates <- setdiff(names(data), c("Z", "Y"))
  
  if (length(covariates) == 0) {
    warning("没有协变量可用，跳过分析")
    return(list(result = NULL, matched_datasets = list()))
  }
  
  # 构建公式
  formula <- as.formula(paste("Z ~", paste(covariates, collapse = " + ")))
  
  # 记录原始样本量
  original_n <- nrow(data)
  
  # 执行1:1匹配
  tryCatch({
    # 手动拟合分类回归树模型
    rpart_model <- rpart::rpart(formula, data = data, method = "class")
    
    # 计算倾向评分（使用预测概率）
    ps <- predict(rpart_model, type = "prob")[, 2]  # 提取第二类（Z=1）的概率
    
    # 执行匹配
    m.out <- matchit(
      Z ~ .,  # 使用所有协变量
      data = data,
      method = "nearest",
      distance = ps,  # 使用手动计算的倾向评分
      ratio = 1,
      replace = FALSE,
      caliper = 0.2
    )
    
    # 获取匹配后的数据
    matched_data <- match.data(m.out)
    matched_n <- nrow(matched_data)
    matched_treatment <- sum(matched_data$Z == 1)
    matched_control <- sum(matched_data$Z == 0)
    
    # 计算样本量损失率
    loss_rate <- (original_n - matched_n) / original_n * 100
    
    # 计算C统计量
    c_statistic <- NA
    tryCatch({
      if (!is.null(ps)) {
        roc_obj <- roc(data$Z, ps, quiet = TRUE)
        c_statistic <- as.numeric(roc_obj$auc)
      }
    }, error = function(e) {
      warning("计算C统计量时出错: ", e$message)
    })
    
    # 计算平衡性指标
    bal_summary <- summary(m.out, standardize = TRUE)
    
    # 初始化向量
    smd_values <- c()
    variance_ratios <- c()
    
    # 尝试从bal_summary中提取SMD和方差比
    if (!is.null(bal_summary$sum.matched) && is.data.frame(bal_summary$sum.matched)) {
      if ("Std.Mean.Diff" %in% colnames(bal_summary$sum.matched)) {
        smd_values <- bal_summary$sum.matched$Std.Mean.Diff
      }
      if ("Variance.Ratio" %in% colnames(bal_summary$sum.matched)) {
        variance_ratios <- bal_summary$sum.matched$Variance.Ratio
      }
    }
    
    # 如果从summary中没有提取到，手动计算
    if (length(smd_values) == 0) {
      for (cov in covariates) {
        treat <- matched_data[matched_data$Z == 1, cov]
        control <- matched_data[matched_data$Z == 0, cov]
        
        mean_treat <- mean(treat, na.rm = TRUE)
        mean_control <- mean(control, na.rm = TRUE)
        sd_treat <- sd(treat, na.rm = TRUE)
        sd_control <- sd(control, na.rm = TRUE)
        pooled_sd <- sqrt((sd_treat^2 + sd_control^2) / 2)
        
        if (pooled_sd > 0) {
          smd <- (mean_treat - mean_control) / pooled_sd
          smd_values <- c(smd_values, smd)
        }
        
        var_treat <- var(treat, na.rm = TRUE)
        var_control <- var(control, na.rm = TRUE)
        if (var_control > 0) {
          vr <- var_treat / var_control
          variance_ratios <- c(variance_ratios, vr)
        }
      }
    }
    
    # 计算平均和最大SMD
    mean_smd <- if (length(smd_values) > 0) mean(abs(smd_values), na.rm = TRUE) else NA
    max_smd <- if (length(smd_values) > 0) max(abs(smd_values), na.rm = TRUE) else NA
    
    # 计算平均方差比
    mean_variance_ratio <- if (length(variance_ratios) > 0) mean(variance_ratios, na.rm = TRUE) else NA
    
    # 计算Brier得分
    brier_score <- NA
    tryCatch({
      if (!is.null(ps)) {
        brier_score <- mean((ps - data$Z)^2)
      }
    }, error = function(e) {
      warning("计算Brier得分时出错: ", e$message)
    })
    
    # 计算F1得分和Youden指数（需要分类阈值）
    f1_score <- NA
    youden_index <- NA
    tryCatch({
      if (!is.null(ps)) {
        # 使用ROC曲线找最佳阈值（基于Youden指数）
        roc_obj <- roc(data$Z, ps, quiet = TRUE)
        best_result <- coords(roc_obj, "best", ret = c("threshold", "sensitivity", "specificity"))
        best_threshold <- best_result$threshold
        
        # 基于最佳阈值计算混淆矩阵
        pred_class <- ifelse(ps > best_threshold, 1, 0)
        TP <- sum(pred_class == 1 & data$Z == 1)
        FP <- sum(pred_class == 1 & data$Z == 0)
        FN <- sum(pred_class == 0 & data$Z == 1)
        TN <- sum(pred_class == 0 & data$Z == 0)
        
        # 计算F1得分
        precision <- if (TP + FP > 0) TP / (TP + FP) else 0
        recall <- if (TP + FN > 0) TP / (TP + FN) else 0
        f1_score <- if (precision + recall > 0) 2 * (precision * recall) / (precision + recall) else 0
        
        # 计算Youden指数
        sensitivity <- if (TP + FN > 0) TP / (TP + FN) else 0
        specificity <- if (TN + FP > 0) TN / (TN + FP) else 0
        youden_index <- sensitivity + specificity - 1
      }
    }, error = function(e) {
      warning("计算F1得分和Youden指数时出错: ", e$message)
    })
    
    # 创建结果
    result_1_1 <- data.frame(
      data_type = data_type,
      sample_size = sample_size,
      noise_level = noise_level,
      structure = structure,
      matching_method = "最近邻匹配",
      distance_method = "分类回归树",
      matching_ratio = 1,
      ratio_type = "1:1匹配",
      original_ratio = original_ratio,
      max_matching_ratio = max_matching_ratio,
      mean_smd = mean_smd,
      max_smd = max_smd,
      mean_variance_ratio = mean_variance_ratio,
      sample_loss_rate = loss_rate,
      c_statistic = c_statistic,
      brier_score = brier_score,
      f1_score = f1_score,
      youden_index = youden_index,
      original_n = original_n,
      matched_n = matched_n,
      original_treatment = original_treatment,
      original_control = original_control,
      matched_treatment = matched_treatment,
      matched_control = matched_control,
      stringsAsFactors = FALSE
    )
    
    results[[result_index]] <- result_1_1
    result_index <- result_index + 1
    
  }, error = function(e) {
    warning("PSM分析失败 (", data_type, "-", sample_size, "-", noise_level, "-", structure, ", 比例:1): ", e$message)
  })
  
  # 执行最大比例匹配（只有当最大比例大于1时）
  if (max_matching_ratio > 1) {
    tryCatch({
      # 手动拟合分类回归树模型
      rpart_model <- rpart::rpart(formula, data = data, method = "class")
      
      # 计算倾向评分（使用预测概率）
      ps <- predict(rpart_model, type = "prob")[, 2]  # 提取第二类（Z=1）的概率
      
      # 执行匹配
      m.out <- matchit(
        Z ~ .,  # 使用所有协变量
        data = data,
        method = "nearest",
        distance = ps,  # 使用手动计算的倾向评分
        ratio = max_matching_ratio,
        replace = FALSE,
        caliper = 0.2
      )
      
      # 获取匹配后的数据
      matched_data <- match.data(m.out)
      matched_n <- nrow(matched_data)
      matched_treatment <- sum(matched_data$Z == 1)
      matched_control <- sum(matched_data$Z == 0)
      
      # 计算样本量损失率
      loss_rate <- (original_n - matched_n) / original_n * 100
      
      # 计算C统计量
      c_statistic <- NA
      tryCatch({
        if (!is.null(ps)) {
          roc_obj <- roc(data$Z, ps, quiet = TRUE)
          c_statistic <- as.numeric(roc_obj$auc)
        }
      }, error = function(e) {
        warning("计算C统计量时出错: ", e$message)
      })
      
      # 计算平衡性指标
      bal_summary <- summary(m.out, standardize = TRUE)
      
      # 初始化向量
      smd_values <- c()
      variance_ratios <- c()
      
      # 尝试从bal_summary中提取SMD和方差比
      if (!is.null(bal_summary$sum.matched) && is.data.frame(bal_summary$sum.matched)) {
        if ("Std.Mean.Diff" %in% colnames(bal_summary$sum.matched)) {
          smd_values <- bal_summary$sum.matched$Std.Mean.Diff
        }
        if ("Variance.Ratio" %in% colnames(bal_summary$sum.matched)) {
          variance_ratios <- bal_summary$sum.matched$Variance.Ratio
        }
      }
      
      # 如果从summary中没有提取到，手动计算
      if (length(smd_values) == 0) {
        for (cov in covariates) {
          treat <- matched_data[matched_data$Z == 1, cov]
          control <- matched_data[matched_data$Z == 0, cov]
          
          mean_treat <- mean(treat, na.rm = TRUE)
          mean_control <- mean(control, na.rm = TRUE)
          sd_treat <- sd(treat, na.rm = TRUE)
          sd_control <- sd(control, na.rm = TRUE)
          pooled_sd <- sqrt((sd_treat^2 + sd_control^2) / 2)
          
          if (pooled_sd > 0) {
            smd <- (mean_treat - mean_control) / pooled_sd
            smd_values <- c(smd_values, smd)
          }
          
          var_treat <- var(treat, na.rm = TRUE)
          var_control <- var(control, na.rm = TRUE)
          if (var_control > 0) {
            vr <- var_treat / var_control
            variance_ratios <- c(variance_ratios, vr)
          }
        }
      }
      
      # 计算平均和最大SMD
      mean_smd <- if (length(smd_values) > 0) mean(abs(smd_values), na.rm = TRUE) else NA
      max_smd <- if (length(smd_values) > 0) max(abs(smd_values), na.rm = TRUE) else NA
      
      # 计算平均方差比
      mean_variance_ratio <- if (length(variance_ratios) > 0) mean(variance_ratios, na.rm = TRUE) else NA
      
      # 计算Brier得分
      brier_score <- NA
      tryCatch({
        if (!is.null(ps)) {
          brier_score <- mean((ps - data$Z)^2, na.rm = TRUE)
        }
      }, error = function(e) {
        warning("计算Brier得分时出错: ", e$message)
      })
      
      # 计算F1得分和Youden指数（需要分类阈值）
      f1_score <- NA
      youden_index <- NA
      tryCatch({
        if (!is.null(ps) && length(unique(data$Z)) == 2) {
          # 使用ROC曲线找最佳阈值（基于Youden指数）
          roc_obj <- roc(data$Z, ps, quiet = TRUE)
          
          # 尝试多种方式获取最佳阈值
          best_threshold <- NULL
          tryCatch({
            best_result <- coords(roc_obj, "best", ret = c("threshold", "sensitivity", "specificity"))
            # 处理不同版本的pROC返回格式
            if (is.data.frame(best_result)) {
              best_threshold <- best_result$threshold[1]
            } else if (is.vector(best_result)) {
              best_threshold <- best_result["threshold"]
            } else {
              best_threshold <- as.numeric(best_result[1])
            }
          }, error = function(e2) {
            # 如果coords失败，使用0.5作为默认阈值
            best_threshold <<- 0.5
          })
          
          if (is.null(best_threshold) || is.na(best_threshold)) {
            best_threshold <- 0.5
          }
          
          # 基于最佳阈值计算混淆矩阵
          pred_class <- ifelse(ps > best_threshold, 1, 0)
          TP <- sum(pred_class == 1 & data$Z == 1, na.rm = TRUE)
          FP <- sum(pred_class == 1 & data$Z == 0, na.rm = TRUE)
          FN <- sum(pred_class == 0 & data$Z == 1, na.rm = TRUE)
          TN <- sum(pred_class == 0 & data$Z == 0, na.rm = TRUE)
          
          # 计算F1得分
          precision <- if (TP + FP > 0) TP / (TP + FP) else 0
          recall <- if (TP + FN > 0) TP / (TP + FN) else 0
          f1_score <- if (precision + recall > 0) 2 * (precision * recall) / (precision + recall) else 0
          
          # 计算Youden指数
          sensitivity <- if (TP + FN > 0) TP / (TP + FN) else 0
          specificity <- if (TN + FP > 0) TN / (TN + FP) else 0
          youden_index <- sensitivity + specificity - 1
        }
      }, error = function(e) {
        warning("计算F1得分和Youden指数时出错: ", e$message)
      })
      
      # 创建结果
      result_max <- data.frame(
        data_type = data_type,
        sample_size = sample_size,
        noise_level = noise_level,
        structure = structure,
        matching_method = "最近邻匹配",
        distance_method = "分类回归树",
        matching_ratio = max_matching_ratio,
        ratio_type = "最大比例匹配",
        original_ratio = original_ratio,
        max_matching_ratio = max_matching_ratio,
        mean_smd = mean_smd,
        max_smd = max_smd,
        mean_variance_ratio = mean_variance_ratio,
        sample_loss_rate = loss_rate,
        c_statistic = c_statistic,
        brier_score = brier_score,
        f1_score = f1_score,
        youden_index = youden_index,
        original_n = original_n,
        matched_n = matched_n,
        original_treatment = original_treatment,
        original_control = original_control,
        matched_treatment = matched_treatment,
        matched_control = matched_control,
        stringsAsFactors = FALSE
      )
      
      results[[result_index]] <- result_max
      result_index <- result_index + 1
      
    }, error = function(e) {
      warning("PSM分析失败 (", data_type, "-", sample_size, "-", noise_level, "-", structure, ", 比例:", max_matching_ratio, "): ", e$message)
    })
  }
  
  # 合并结果
  if (length(results) > 0) {
    final_results <- do.call(rbind, results)
    return(list(result = final_results, matched_datasets = list()))
  } else {
    return(list(result = NULL, matched_datasets = list()))
  }
}

# 兼容旧函数名
perform_psm_single <- perform_psm

# 分析函数（支持step_data和lasso_data）
analyze_data_source <- function(data_source, data_type) {
  # 检查数据是否存在
  if (!exists(data_source)) {
    warning(paste(data_source, "不存在，跳过分析"))
    return(list(result = NULL, matched_datasets = list()))
  }
  
  cat(sprintf("\n========================================\n"))
  cat(sprintf("分析数据源: %s, 数据类型: %s\n", data_source, data_type))
  cat(sprintf("========================================\n"))
  
  # 获取数据
  data_list <- get(data_source)
  
  # 准备任务列表
  tasks <- list()
  task_id <- 1
  
  # 遍历所有样本量
  for (sample_size in c("500", "1000", "5000")) {
    if (!sample_size %in% names(data_list[[data_type]])) {
      next
    }
    
    # 遍历所有噪声水平
    for (noise_level in c("noise0", "noise60", "noise100")) {
      if (!noise_level %in% names(data_list[[data_type]][[sample_size]])) {
        next
      }
      
      # 遍历所有结构
      for (structure in c("simple", "complex_I", "complex_II", "complex_III")) {
        if (!structure %in% names(data_list[[data_type]][[sample_size]][[noise_level]])) {
          next
        }
        
        # 获取数据
        data <- data_list[[data_type]][[sample_size]][[noise_level]][[structure]]
        
        if (is.null(data) || nrow(data) == 0) {
          cat(sprintf("\n处理: %s - %s - %s - %s - %s\n", data_source, data_type, sample_size, noise_level, structure))
          cat("  跳过(数据为空)\n")
          next
        }
        
        # 添加任务
        tasks[[task_id]] <- list(
          data = data,
          data_type = data_type,
          sample_size = sample_size,
          noise_level = noise_level,
          structure = structure,
          data_source = data_source
        )
        task_id <- task_id + 1
      }
    }
  }
  
  if (length(tasks) == 0) {
    warning("没有任务需要执行")
    return(list(result = NULL, matched_datasets = list()))
  }
  
  # 设置并行计算
  plan(multisession, workers = availableCores() - 1)  # 保留一个核心给系统
  
  cat(sprintf("\n启动并行计算，使用 %d 个核心\n", availableCores() - 1))
  
  # 执行并行任务
  results <- furrr::future_map(tasks, function(task) {
    cat(sprintf("\n处理: %s - %s - %s - %s - %s\n", 
                task$data_source, task$data_type, task$sample_size, task$noise_level, task$structure))
    
    # 执行PSM
    psm_result <- perform_psm(task$data, task$data_type, task$sample_size, task$noise_level, task$structure)
    
    if (!is.null(psm_result$result)) {
      # 添加数据源信息
      psm_result$result$source <- task$data_source
      cat("  完成！\n")
    }
    
    return(psm_result)
  }, .options = furrr::furrr_options(seed = TRUE))
  
  # 清理并行资源
  plan(sequential)
  
  # 过滤掉NULL结果并收集匹配后的数据
  valid_results <- list()
  result_index <- 1
  
  for (psm_result in results) {
    if (!is.null(psm_result$result)) {
      valid_results[[result_index]] <- psm_result$result
      result_index <- result_index + 1
    }
  }
  
  # 合并所有结果
  if (length(valid_results) > 0) {
    final_table <- do.call(rbind, valid_results)
    return(list(result = final_table, matched_datasets = list()))
  } else {
    warning("没有成功生成任何结果")
    return(list(result = NULL, matched_datasets = list()))
  }
}

# 运行分析
cat("倾向性评分匹配分析（分类回归树）
")
cat("=====================================
\n")

# 请先运行变量筛选分析程序生成step_data和lasso_data
# 然后运行以下代码：

# 分析所有数据源和数据类型
all_results <- list()
result_index <- 1

# 分析step_data的三个类型
for (data_type in c("type1", "type2", "type3")) {
  psm_result <- analyze_data_source("step_data", data_type)
  if (!is.null(psm_result$result)) {
    all_results[[result_index]] <- psm_result$result
    result_index <- result_index + 1
  }
}

# 分析lasso_data的三个类型
for (data_type in c("type1", "type2", "type3")) {
  psm_result <- analyze_data_source("lasso_data", data_type)
  if (!is.null(psm_result$result)) {
    all_results[[result_index]] <- psm_result$result
    result_index <- result_index + 1
  }
}

# 合并所有结果
if (length(all_results) > 0) {
  psm_results_table_ct <- do.call(rbind, all_results)
  
  # 显示结果
  cat("\n\n========================================\n")
  cat("倾向性评分匹配分析结果（分类回归树）\n")
  cat("========================================\n\n")
  
  # 显示主要结果
  main_columns <- c("source", "data_type", "sample_size", "noise_level", "structure", 
                    "matching_method", "distance_method", "matching_ratio",
                    "ratio_type", "original_ratio", "max_matching_ratio",
                    "mean_smd", "max_smd", "mean_variance_ratio", 
                    "sample_loss_rate", "c_statistic", "brier_score", "f1_score", "youden_index")
  print(psm_results_table_ct[, main_columns])
  
  # 保存结果到全局环境
  assign("psm_results_table_ct", psm_results_table_ct, envir = .GlobalEnv)
  
  cat("\n结果已保存到 psm_results_table_ct 变量中\n")
  
  # 显示摘要统计
  cat("\n========================================\n")
  cat("结果摘要\n")
  cat("========================================\n")
  cat(sprintf("总分析次数: %d\n", nrow(psm_results_table_ct)))
  cat(sprintf("平均SMD: %.4f\n", mean(psm_results_table_ct$mean_smd, na.rm = TRUE)))
  cat(sprintf("平均样本损失率: %.2f%%\n", mean(psm_results_table_ct$sample_loss_rate, na.rm = TRUE)))
  cat(sprintf("平均C统计量: %.4f\n", mean(psm_results_table_ct$c_statistic, na.rm = TRUE)))
  cat(sprintf("平均Brier得分: %.4f\n", mean(psm_results_table_ct$brier_score, na.rm = TRUE)))
  cat(sprintf("平均F1得分: %.4f\n", mean(psm_results_table_ct$f1_score, na.rm = TRUE)))
  cat(sprintf("平均Youden指数: %.4f\n", mean(psm_results_table_ct$youden_index, na.rm = TRUE)))
} else {
  cat("\n没有生成任何结果\n")
}
rm(all_results)
