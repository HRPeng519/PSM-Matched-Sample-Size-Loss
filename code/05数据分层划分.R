# 数据分层划分程序
# 功能：按匹配比例类型分层随机划分训练集(80%)和测试集(20%)
# 输出：添加dataset_type变量的新数据集，保存为RData文件

# 设置工作目录和输出路径
output_dir <- "c:/Users/93092/Desktop/毕设(1)(1)(1)(1)(1)/数据"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("创建输出目录:", output_dir, "\n")
}

# 检查数据是否存在
check_data_existence <- function() {
  if (!exists("psm_all_data")) {
    cat("错误：psm_all_data 不存在！\n")
    cat("请先运行数据合并程序加载数据\n")
    return(FALSE)
  }
  cat("数据检查通过: psm_all_data 存在\n")
  cat(sprintf("原始数据维度: %d 行 × %d 列\n", nrow(psm_all_data), ncol(psm_all_data)))
  return(TRUE)
}

# 分层随机划分函数
stratified_split <- function(data, train_ratio = 0.8, seed = 123) {
  cat("\n========================================\n")
  cat("开始分层随机划分数据集\n")
  cat("========================================\n")
  cat(sprintf("训练集比例: %.0f%%\n", train_ratio * 100))
  cat(sprintf("测试集比例: %.0f%%\n", (1 - train_ratio) * 100))
  cat(sprintf("随机种子: %d\n", seed))
  
  set.seed(seed)
  
  # 检查匹配比例类型变量
  if (!"ratio_type" %in% colnames(data)) {
    cat("错误：数据中不存在 ratio_type 变量\n")
    return(NULL)
  }
  
  # 获取匹配比例类型
  ratio_types <- unique(data$ratio_type)
  cat(sprintf("\n发现 %d 种匹配比例类型: %s\n", 
              length(ratio_types), paste(ratio_types, collapse = ", ")))
  
  # 初始化训练集和测试集索引
  train_idx <- c()
  test_idx <- c()
  
  # 按匹配比例类型分层抽样
  cat("\n各层抽样情况:\n")
  cat("----------------------------------------\n")
  
  for (rt in ratio_types) {
    # 获取该层的所有样本索引
    rt_idx <- which(data$ratio_type == rt)
    n_rt <- length(rt_idx)
    
    # 计算训练集和测试集数量
    n_train <- round(n_rt * train_ratio)
    n_test <- n_rt - n_train
    
    # 随机抽样
    train_rt <- sample(rt_idx, n_train)
    test_rt <- setdiff(rt_idx, train_rt)
    
    # 添加到总索引
    train_idx <- c(train_idx, train_rt)
    test_idx <- c(test_idx, test_rt)
    
    cat(sprintf("%-15s: 总样本=%6d, 训练集=%6d (%.1f%%), 测试集=%6d (%.1f%%)\n",
                rt, n_rt, n_train, n_train/n_rt*100, n_test, n_test/n_rt*100))
  }
  
  cat("----------------------------------------\n")
  cat(sprintf("%-15s: 总样本=%6d, 训练集=%6d (%.1f%%), 测试集=%6d (%.1f%%)\n",
              "合计", nrow(data), length(train_idx), length(train_idx)/nrow(data)*100,
              length(test_idx), length(test_idx)/nrow(data)*100))
  
  return(list(train_idx = train_idx, test_idx = test_idx))
}

# 创建带标识变量的数据集
create_labeled_dataset <- function(data, split_result) {
  cat("\n========================================\n")
  cat("创建带标识变量的数据集\n")
  cat("========================================\n")
  
  # 复制数据
  labeled_data <- data
  
  # 添加dataset_type变量
  labeled_data$dataset_type <- NA
  labeled_data$dataset_type[split_result$train_idx] <- "训练集"
  labeled_data$dataset_type[split_result$test_idx] <- "测试集"
  
  # 转换为因子（测试集在前，方便查看）
  labeled_data$dataset_type <- factor(labeled_data$dataset_type, 
                                       levels = c("训练集", "测试集"))
  
  cat(sprintf("新变量 'dataset_type' 已添加\n"))
  cat(sprintf("数据集维度: %d 行 × %d 列\n", nrow(labeled_data), ncol(labeled_data)))
  cat(sprintf("变量列表:\n"))
  cat(paste(colnames(labeled_data), collapse = ", "), "\n")
  
  return(labeled_data)
}

# 验证划分结果
verify_split <- function(labeled_data) {
  cat("\n========================================\n")
  cat("验证分层划分结果\n")
  cat("========================================\n")
  
  # 1. 总体分布
  cat("\n1. 总体分布:\n")
  overall_table <- table(labeled_data$dataset_type)
  print(overall_table)
  cat(sprintf("训练集占比: %.2f%%\n", overall_table["训练集"] / sum(overall_table) * 100))
  
  # 2. 各匹配比例类型内的分布
  cat("\n2. 各匹配比例类型内的训练/测试分布:\n")
  stratified_table <- table(labeled_data$ratio_type, labeled_data$dataset_type)
  print(stratified_table)
  
  # 3. 各层比例
  cat("\n3. 各层训练集比例:\n")
  for (rt in rownames(stratified_table)) {
    train_count <- stratified_table[rt, "训练集"]
    total_count <- sum(stratified_table[rt, ])
    ratio <- train_count / total_count
    cat(sprintf("%-15s: %.2f%% (%d/%d)\n", rt, ratio*100, train_count, total_count))
  }
  
  # 4. 样本量损失率分布对比
  cat("\n4. 训练集 vs 测试集的样本量损失率分布:\n")
  train_loss <- labeled_data$sample_loss_rate[labeled_data$dataset_type == "训练集"]
  test_loss <- labeled_data$sample_loss_rate[labeled_data$dataset_type == "测试集"]
  
  cat("训练集样本量损失率:\n")
  cat(sprintf("  均值: %.4f, 中位数: %.4f, 标准差: %.4f\n",
              mean(train_loss), median(train_loss), sd(train_loss)))
  
  cat("测试集样本量损失率:\n")
  cat(sprintf("  均值: %.4f, 中位数: %.4f, 标准差: %.4f\n",
              mean(test_loss), median(test_loss), sd(test_loss)))
  
  # t检验
  t_test_result <- t.test(train_loss, test_loss)
  cat(sprintf("\nt检验结果: p=%.4f %s\n", 
              t_test_result$p.value,
              ifelse(t_test_result$p.value > 0.05, "(分布无显著差异 ✓)", "(分布有显著差异)")))
}

# 保存数据集
save_dataset <- function(labeled_data, output_dir) {
  cat("\n========================================\n")
  cat("保存数据集\n")
  cat("========================================\n")
  
  # 保存为RData文件，使用psm_all_data_split作为变量名
  psm_all_data_split <- labeled_data
  output_file <- file.path(output_dir, "psm_all_data_split.RData")
  save(psm_all_data_split, file = output_file)
  cat(sprintf("数据集已保存: %s\n", output_file))
}

# 主程序
main <- function() {
  cat("========================================\n")
  cat("数据分层划分程序\n")
  cat("========================================\n")
  cat(sprintf("开始时间: %s\n\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  
  # 1. 检查数据
  if (!check_data_existence()) {
    return(NULL)
  }
  
  # 2. 分层划分（8:2）
  split_result <- stratified_split(psm_all_data, train_ratio = 0.8, seed = 123)
  if (is.null(split_result)) {
    return(NULL)
  }
  
  # 3. 创建带标识变量的数据集
  labeled_data <- create_labeled_dataset(psm_all_data, split_result)
  
  # 4. 验证划分结果
  verify_split(labeled_data)
  
  # 5. 保存数据集
  save_dataset(labeled_data, output_dir)
  
  # 6. 保存到全局环境
  assign("psm_all_data_split", labeled_data, envir = .GlobalEnv)
  cat("\n数据集已保存到全局变量: psm_all_data_split\n")
  
  cat("\n========================================\n")
  cat("程序运行完成\n")
  cat(sprintf("结束时间: %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
  cat("========================================\n")
  
  return(labeled_data)
}

# 运行主程序
psm_all_data_split <- main()
