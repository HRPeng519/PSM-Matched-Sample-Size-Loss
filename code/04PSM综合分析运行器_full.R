# PSM综合分析运行器（完全匹配版本）
# 功能：实现两次循环，每次循环执行数据模拟、噪声筛查和各种完全匹配分析方法，最后合并结果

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
required_packages <- c("future", "furrr")
install_if_missing(required_packages)

# 设置内存限制和并行计算选项
options(java.parameters = "-Xmx8g")
options(future.globals.maxSize = 8 * 1024^3)  # 8GB内存限制

# 循环次数
run_times <- 10

# 存储所有循环的结果
all_cycles_results <- list()

# 开始循环
for (cycle in 1:run_times) {
  cat(sprintf("[循环 %d/%d] 开始...\n", cycle, run_times))
  
  # 1. 数据模拟
  source("c:/Users/93092/Desktop/毕设(1)(1)/程序/01倾向性评分匹配方法数据模拟.R")
  cat(sprintf("[循环 %d/%d] 数据模拟完成\n", cycle, run_times))
  
  # 2. 噪声筛查
  # 清理内存
  gc()
  # 运行变量筛选分析，增加错误处理
  tryCatch({
    source("c:/Users/93092/Desktop/毕设(1)(1)/程序/02变量筛选分析.r")
    cat(sprintf("[循环 %d/%d] 噪声变量筛查完成\n", cycle, run_times))
  }, error = function(e) {
    cat(sprintf("[循环 %d/%d] 噪声变量筛查出错: %s\n", cycle, run_times, e$message))
  })
  # 清理内存
  gc()
  
  # 3. 运行各个完全匹配分析方法
  cat(sprintf("[循环 %d/%d] 执行倾向性评分完全匹配分析...\n", cycle, run_times))
  
  # 存储本次循环的所有分析结果
  cycle_results <- list()
  
  # 定义分析方法列表
  analysis_methods <- list(
    list(name = "ClassificationTree_full", file = "c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_ClassificationTree_full_no_matched.R", var = "psm_results_table_ct_full"),
    list(name = "GAM_full", file = "c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_GAM_full_no_matched.R", var = "psm_results_table_gam_full"),
    list(name = "LogisticProbit_full", file = "c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_logistic+probit_full_no_matched.R", var = "psm_results_table_log_pob_full"),
    list(name = "NeuralNetwork_full", file = "c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_NeuralNetwork_full_no_matched.R", var = "psm_results_table_nn_full"),
    list(name = "RandomForest_full", file = "c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_RandomForest_full_no_matched.R", var = "psm_results_table_rf_full")
  )
  
  # 逐个运行分析方法，增加错误处理
  for (method in analysis_methods) {
    tryCatch({
      # 运行分析
      source(method$file)
      
      # 检查结果是否生成
      if (exists(method$var)) {
        cycle_results[[method$name]] <- get(method$var)
      }
      
      # 清理内存
      gc()
      
    }, error = function(e) {
      # 静默处理错误
    })
  }
  
  # 合并本次循环的所有结果
  if (length(cycle_results) > 0) {
    # 为每个结果添加方法名称列
    for (method_name in names(cycle_results)) {
      cycle_results[[method_name]]$method <- method_name
    }
    # 合并所有方法的结果
    psm_full_table <- do.call(rbind, cycle_results)
    # 添加循环次数列
    psm_full_table$cycle <- cycle
    # 存储本次循环的结果
    all_cycles_results[[cycle]] <- psm_full_table
    cat(sprintf("[循环 %d/%d] 完成，共生成 %d 条结果\n", cycle, run_times, nrow(psm_full_table)))
  }
  
  # 清理环境，避免变量冲突
  rm(list = ls(pattern = "psm_results_table_"), envir = .GlobalEnv)
}

# 合并所有循环的结果
if (length(all_cycles_results) > 0) {
  cat("\n合并所有循环的分析结果...\n")
  psm_full_data <- do.call(rbind, all_cycles_results)
  
  # 保存结果到全局环境
  assign("psm_full_data", psm_full_data, envir = .GlobalEnv)
  
  cat(sprintf("分析完成！共生成 %d 条结果，已保存到 psm_full_data 变量中\n", nrow(psm_full_data)))
} else {
  cat("\n没有生成任何结果\n")
}

# 清理临时变量
#rm(all_cycles_results)
rm(cycle_results, envir = if(exists("cycle_results")) .GlobalEnv else NULL)
rm(psm_full_table, envir = if(exists("psm_full_table")) .GlobalEnv else NULL)