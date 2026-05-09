# 变量筛选分析脚本
# 功能：对指定类型的数据进行逐步回归和LASSO回归变量筛选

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
required_packages <- c("MASS", "car", "glmnet", "future", "furrr")

# 安装并加载包
install_if_missing(required_packages)

# 加载数据生成函数
#source("倾向性评分匹配方法数据模拟.R")

# 逐步回归变量筛选函数
stepwise_selection <- function(data, target_var, k = 2) {
  # 构建完整模型公式
  all_vars <- setdiff(names(data), c(target_var))
  formula_str <- paste(target_var, "~", paste(all_vars, collapse = " + "))
  full_formula <- as.formula(formula_str)
  
  # 执行逐步回归（向后选择）
  if (target_var == "Z") {
    # 二分类变量使用logistic回归
    full_model <- glm(full_formula, data = data, family = binomial)
  } else {
    # 连续变量使用线性回归
    full_model <- lm(full_formula, data = data)
  }
  
  # 逐步回归（关闭输出）
  step_model <- step(full_model, direction = "backward", k = k, trace = 0)
  
  # 提取筛选后的变量
  selected_vars <- names(coef(step_model))[-1]  # 排除截距
  
  return(selected_vars)
}

# LASSO回归变量筛选函数
lasso_selection <- function(data, target_var, alpha = 1) {
  # 准备数据矩阵
  X <- model.matrix(as.formula(paste(target_var, "~ .")), data = data)[, -1]  # 排除截距
  y <- data[[target_var]]
  
  # 执行LASSO回归（关闭输出）
  if (target_var == "Z") {
    # 二分类变量
    cv_model <- cv.glmnet(X, y, family = "binomial", alpha = alpha, trace.it = 0)
  } else {
    # 连续变量
    cv_model <- cv.glmnet(X, y, family = "gaussian", alpha = alpha, trace.it = 0)
  }
  
  # 提取系数 - 使用lambda.1se使筛选更严格
  coef_lasso <- coef(cv_model, s = "lambda.1se")
  # 转换为矩阵并提取非零系数
  coef_matrix <- as.matrix(coef_lasso)
  selected_vars <- rownames(coef_matrix)[coef_matrix != 0][-1]  # 排除截距
  
  return(selected_vars)
}

# 单个数据集的分析函数
analyze_single_dataset <- function(task) {
  data_type <- task$data_type
  n <- task$sample_size
  noise <- task$noise_level
  structure <- task$structure
  data <- task$data
  k <- task$k
  alpha <- task$alpha
  
  # 1. 逐步回归筛选
  step_vars_z <- stepwise_selection(data, "Z", k = k)
  step_vars_y <- stepwise_selection(data, "Y", k = k)
  
  # 构建筛选后的数据
  step_selected_vars <- unique(c("Z", "Y", step_vars_z, step_vars_y))
  step_filtered_data <- data[, step_selected_vars]
  
  # 计算逐步回归筛选删失比例
  total_vars <- ncol(data) - 2  # 减去Z和Y
  step_retained_vars <- ncol(step_filtered_data) - 2  # 减去Z和Y
  step_removed_vars <- total_vars - step_retained_vars
  step_removal_ratio <- step_removed_vars / total_vars
  
  # 2. LASSO回归筛选
  lasso_vars_z <- lasso_selection(data, "Z", alpha = alpha)
  lasso_vars_y <- lasso_selection(data, "Y", alpha = alpha)
  
  # 构建筛选后的数据
  lasso_selected_vars <- unique(c("Z", "Y", lasso_vars_z, lasso_vars_y))
  lasso_filtered_data <- data[, lasso_selected_vars]
  
  # 计算LASSO回归筛选删失比例
  lasso_retained_vars <- ncol(lasso_filtered_data) - 2  # 减去Z和Y
  lasso_removed_vars <- total_vars - lasso_retained_vars
  lasso_removal_ratio <- lasso_removed_vars / total_vars
  
  # 返回结果
  return(list(
    sample_size = n,
    noise_level = noise,
    structure = structure,
    step_data = step_filtered_data,
    lasso_data = lasso_filtered_data,
    removal_ratio = list(
      stepwise_removal_ratio = step_removal_ratio,
      lasso_removal_ratio = lasso_removal_ratio,
      k = k,
      alpha = alpha
    )
  ))
}

# 主分析函数（使用多线程）
analyze_data_type <- function(data_type, k = 2, alpha = 1) {
  # 存储结果的list
  step_data <- list()
  lasso_data <- list()
  # 存储删失比例的list
  removal_ratios <- list()
  
  # 打印参数信息
  cat(sprintf("使用参数: k = %.2f, alpha = %.2f\n\n", k, alpha))
  
  # 获取数据类型对应的结果
  data_list <- get(paste0("result_", data_type))
  
  # 准备任务列表
  tasks <- list()
  task_id <- 1
  
  # 遍历所有样本量
  for (n in c("500", "1000", "5000")) {
    step_data[[n]] <- list()
    lasso_data[[n]] <- list()
    removal_ratios[[n]] <- list()
    
    # 遍历所有噪声水平
    for (noise in c("noise0", "noise60", "noise100")) {
      step_data[[n]][[noise]] <- list()
      lasso_data[[n]][[noise]] <- list()
      removal_ratios[[n]][[noise]] <- list()
      
      # 遍历所有结构
      for (structure in c("simple", "complex_I", "complex_II", "complex_III")) {
target_data_type <- "type1"  # 可以修改为 "type2" 或 "type3"
        data <- data_list[[n]][[noise]][[structure]]$data
        
        # 添加任务
        tasks[[task_id]] <- list(
          data_type = data_type,
          sample_size = n,
          noise_level = noise,
          structure = structure,
          data = data,
          k = k,
          alpha = alpha
        )
        task_id <- task_id + 1
      }
    }
  }
  
  # 设置并行计算，限制线程数
  plan(multisession, workers = min(6, availableCores() - 1))  # 最多使用12个核心
  
  # 执行并行任务，不输出详细日志
  results <- furrr::future_map(tasks, function(task) {
    result <- analyze_single_dataset(task)
    return(result)
  }, .options = furrr::furrr_options(seed = TRUE))
  
  # 清理并行资源
  plan(sequential)
  
  # 整理结果
  for (result in results) {
    n <- result$sample_size
    noise <- result$noise_level
    structure <- result$structure
    
    step_data[[n]][[noise]][[structure]] <- result$step_data
    lasso_data[[n]][[noise]][[structure]] <- result$lasso_data
    removal_ratios[[n]][[noise]][[structure]] <- result$removal_ratio
  }
  
  return(list(step_data = step_data, lasso_data = lasso_data, removal_ratios = removal_ratios))
}

# 运行分析
# 调整参数（可以根据需要修改）
k_value <- 2  # 逐步回归的k值，默认2（AIC），3.84对应BIC
alpha_value <- 1  # LASSO的alpha值，1表示纯LASSO，0表示纯岭回归，0.5表示弹性网络
# 注意：已将LASSO的lambda设置为lambda.1se以增强筛选严格性

# 处理所有三种类型的数据
all_results <- list()
all_removal_ratios <- data.frame(
  data_type = character(),
  sample_size = character(),
  noise_level = character(),
  structure = character(),
  stepwise_removal_ratio = numeric(),
  lasso_removal_ratio = numeric(),
  stringsAsFactors = FALSE
)

# 初始化存储所有类型数据的结构（type放在最外层）
step_data <- list()
lasso_data <- list()

# 遍历所有类型
for (target_data_type in c("type1", "type2", "type3")) {
  step_data[[target_data_type]] <- list()
  lasso_data[[target_data_type]] <- list()
  
  # 遍历所有样本量
  for (n in c("500", "1000", "5000")) {
    step_data[[target_data_type]][[n]] <- list()
    lasso_data[[target_data_type]][[n]] <- list()
    
    # 遍历所有噪声水平
    for (noise in c("noise0", "noise60", "noise100")) {
      step_data[[target_data_type]][[n]][[noise]] <- list()
      lasso_data[[target_data_type]][[n]][[noise]] <- list()
    }
  }
}

# 处理每种类型的数据
for (target_data_type in c("type1", "type2", "type3")) {
  cat(sprintf("\n========================================\n"))
  cat(sprintf("处理数据类型: %s\n", target_data_type))
  cat(sprintf("========================================\n"))
  
  result <- analyze_data_type(target_data_type, k = k_value, alpha = alpha_value)
  
  # 将当前类型的结果添加到总结构中
  for (n in c("500", "1000", "5000")) {
    for (noise in c("noise0", "noise60", "noise100")) {
      for (structure in c("simple", "complex_I", "complex_II", "complex_III")) {
        step_data[[target_data_type]][[n]][[noise]][[structure]] <- result$step_data[[n]][[noise]][[structure]]
        lasso_data[[target_data_type]][[n]][[noise]][[structure]] <- result$lasso_data[[n]][[noise]][[structure]]
      }
    }
  }
  
  # 收集删失比例数据
  for (n in c("500", "1000", "5000")) {
    for (noise in c("noise0", "noise60", "noise100")) {
      for (structure in c("simple", "complex_I", "complex_II", "complex_III")) {
        step_ratio <- result$removal_ratios[[n]][[noise]][[structure]]$stepwise_removal_ratio
        lasso_ratio <- result$removal_ratios[[n]][[noise]][[structure]]$lasso_removal_ratio
        
        all_removal_ratios <- rbind(all_removal_ratios, data.frame(
          data_type = target_data_type,
          sample_size = n,
          noise_level = noise,
          structure = structure,
          stepwise_removal_ratio = step_ratio,
          lasso_removal_ratio = lasso_ratio
        ))
      }
    }
  }
}

# 打印结果摘要
cat("\n分析完成！\n")
cat("逐步回归筛选结果存储在 step_data 中（包含所有三种类型）\n")
cat("LASSO回归筛选结果存储在 lasso_data 中（包含所有三种类型）\n")


# 将删失比例转换为百分比格式显示
all_removal_ratios_percent <- all_removal_ratios
all_removal_ratios_percent$stepwise_removal_ratio <- all_removal_ratios_percent$stepwise_removal_ratio * 100
all_removal_ratios_percent$lasso_removal_ratio <- all_removal_ratios_percent$lasso_removal_ratio * 100


# 清理临时变量
rm(all_results)
rm(all_removal_ratios)
rm(result)
