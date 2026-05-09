# PSM综合分析运行器
# 功能：实现两次循环，每次循环执行数据模拟、噪声筛查和各种匹配分析方法，最后合并结果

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
  
  # 清理内存
  gc()
  
  # 2. 噪声筛查
  source("c:/Users/93092/Desktop/毕设(1)(1)/程序/02变量筛选分析.r")
  cat(sprintf("[循环 %d/%d] 噪声变量筛查完成\n", cycle, run_times))
  
  # 清理内存
  gc()
  
  # 3. 运行各个匹配分析方法
  cat(sprintf("[循环 %d/%d] 执行倾向性评分匹配分析...\n", cycle, run_times))
  
  # 存储本次循环的所有分析结果
  cycle_results <- list()
  
  # 运行分类回归树分析
  source("c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_ClassificationTree_no_matched.R")
  if (exists("psm_results_table_ct")) {
    cycle_results[["ClassificationTree"]] <- get("psm_results_table_ct")
  }
  
  # 清理内存
  gc()
  
  # 运行GAM分析
  source("c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_GAM_no_matched.R")
  if (exists("psm_results_table_gam")) {
    cycle_results[["GAM"]] <- get("psm_results_table_gam")
  }
  
  # 清理内存
  gc()
  
  # 运行Logistic+Probit分析
  source("c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_logistic+probit_no_matched.R")
  if (exists("psm_results_table_log_pob")) {
    cycle_results[["LogisticProbit"]] <- get("psm_results_table_log_pob")
  }
  
  # 清理内存
  gc()
  
  # 运行神经网络分析
  source("c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_NeuralNetwork_no_matched.R")
  if (exists("psm_results_table_nn")) {
    cycle_results[["NeuralNetwork"]] <- get("psm_results_table_nn")
  }
  
  # 清理内存
  gc()
  
  # 运行随机森林分析
  source("c:/Users/93092/Desktop/毕设(1)(1)/程序/03倾向性评分匹配分析_RandomForest_no_matched.R")
  if (exists("psm_results_table_rf")) {
    cycle_results[["RandomForest"]] <- get("psm_results_table_rf")
  }
  
  # 合并本次循环的所有结果
  if (length(cycle_results) > 0) {
    # 为每个结果添加方法名称列
    for (method_name in names(cycle_results)) {
      cycle_results[[method_name]]$method <- method_name
    }
    # 合并所有方法的结果
    psm_nofull_table <- do.call(rbind, cycle_results)
    # 添加循环次数列
    psm_nofull_table$cycle <- cycle
    # 存储本次循环的结果
    all_cycles_results[[cycle]] <- psm_nofull_table
    cat(sprintf("[循环 %d/%d] 完成，共生成 %d 条结果\n", cycle, run_times, nrow(psm_nofull_table)))
  }
  
  # 清理环境，避免变量冲突
  rm(list = ls(pattern = "psm_results_table_"), envir = .GlobalEnv)
}

# 合并所有循环的结果
if (length(all_cycles_results) > 0) {
  cat("\n合并所有循环的分析结果...\n")
  psm_nofull_data <- do.call(rbind, all_cycles_results)
  
  # 保存结果到全局环境
  assign("psm_nofull_data", psm_nofull_data, envir = .GlobalEnv)
  
  cat(sprintf("分析完成！共生成 %d 条结果，已保存到 psm_nofull_data 变量中\n", nrow(psm_nofull_data)))
} else {
  cat("\n没有生成任何结果\n")
}

# 清理临时变量
#rm(all_cycles_results)
rm(cycle_results, envir = if(exists("cycle_results")) .GlobalEnv else NULL)
rm(psm_nofull_table, envir = if(exists("psm_nofull_table")) .GlobalEnv else NULL)