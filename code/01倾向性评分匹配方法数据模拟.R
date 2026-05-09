# 检测并安装必要的包
packages <- c("MatchIt", "MASS")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

generate_confounders <- function(n = 1000, seed = 123, type = 1, noise_ratio = 0) {
  set.seed(seed)
  
  # 生成基础协变量
  if (type == 1) {
    X1 = rnorm(n, mean = 0, sd = 1)
    X2 = rnorm(n, mean = 0, sd = 1)
    X3 = rnorm(n, mean = 0, sd = 1)
    X4 = rnorm(n, mean = 0, sd = 1)
    X5 = rnorm(n, mean = 0, sd = 1)
  } else if (type == 2) {
    cor_matrix <- matrix(c(1, 0.2, 0, 0, 0,
                           0.2, 1, 0, 0, 0,
                           0, 0, 1, 0, 0,
                           0, 0, 0, 1, 0,
                           0, 0, 0, 0, 1), nrow = 5, byrow = TRUE)
    normal_vars <- mvrnorm(n, mu = rep(0, 5), Sigma = cor_matrix)
    X1 = normal_vars[, 1]
    X2 = normal_vars[, 2]
    X3 = normal_vars[, 3]
    X4 = normal_vars[, 4]
    X5 = normal_vars[, 5]
  } else if (type == 3) {
    cor_matrix <- matrix(c(1, 0.2, 0.3, 0, 0,
                           0.2, 1, 0, 0.4, 0,
                           0.3, 0, 1, 0, 0,
                           0, 0.4, 0, 1, 0,
                           0, 0, 0, 0, 1), nrow = 5, byrow = TRUE)
    normal_vars <- mvrnorm(n, mu = rep(0, 5), Sigma = cor_matrix)
    X1 = normal_vars[, 1]
    X2 = normal_vars[, 2]
    X3 = normal_vars[, 3]
    X4 = normal_vars[, 4]
    X5 = normal_vars[, 5]
  }
  
  # 基础协变量
  confounders <- data.frame(
    X1 = X1,
    X2 = X2,
    X3 = X3,
    X4 = X4,
    X5 = X5,
    X6 = rbinom(n, 1, 0.5),
    X7 = rbinom(n, 1, 0.5),
    X8 = rbinom(n, 1, 0.5),
    X9 = rbinom(n, 1, 0.5),
    X10 = rbinom(n, 1, 0.5)
  )
  
  # 根据噪声比例添加噪声协变量
  if (noise_ratio > 0) {
    total_vars <- ncol(confounders)
    noise_count <- round(total_vars * noise_ratio)
    
    # 一半噪声协变量服从标准正态分布，另一半服从Bern(0.5)分布
    normal_noise_count <- ceiling(noise_count / 2)
    bernoulli_noise_count <- floor(noise_count / 2)
    
    # 添加正态分布噪声协变量
    for (i in 1:normal_noise_count) {
      var_name <- paste0("Noise_N", i)
      confounders[[var_name]] <- rnorm(n, mean = 0, sd = 1)
    }
    
    # 添加伯努利分布噪声协变量
    for (i in 1:bernoulli_noise_count) {
      var_name <- paste0("Noise_B", i)
      confounders[[var_name]] <- rbinom(n, 1, 0.5)
    }
  }
  
  return(confounders)
}

# 生成不同样本量和噪声水平的数据集
# 设置随机种子
random_seed <- sample(1:100000, 1)
set.seed(random_seed)
# 生成随机种子序列
seeds <- sample(1:100000, 27)  # 为27个数据集生成随机种子
seed_idx <- 1

# 500样本
data_type1_n500_noise0 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 1, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type1_n500_noise60 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 1, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type1_n500_noise100 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 1, noise_ratio = 1)
seed_idx <- seed_idx + 1
# 1000样本
data_type1_n1000_noise0 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 1, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type1_n1000_noise60 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 1, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type1_n1000_noise100 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 1, noise_ratio = 1)
seed_idx <- seed_idx + 1
# 5000样本
data_type1_n5000_noise0 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 1, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type1_n5000_noise60 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 1, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type1_n5000_noise100 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 1, noise_ratio = 1)
seed_idx <- seed_idx + 1

# 类型2数据
# 500样本
data_type2_n500_noise0 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 2, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type2_n500_noise60 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 2, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type2_n500_noise100 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 2, noise_ratio = 1)
seed_idx <- seed_idx + 1
# 1000样本
data_type2_n1000_noise0 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 2, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type2_n1000_noise60 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 2, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type2_n1000_noise100 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 2, noise_ratio = 1)
seed_idx <- seed_idx + 1
# 5000样本
data_type2_n5000_noise0 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 2, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type2_n5000_noise60 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 2, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type2_n5000_noise100 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 2, noise_ratio = 1)
seed_idx <- seed_idx + 1

# 类型3数据
# 500样本
data_type3_n500_noise0 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 3, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type3_n500_noise60 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 3, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type3_n500_noise100 <- generate_confounders(n = 500, seed = seeds[seed_idx], type = 3, noise_ratio = 1)
seed_idx <- seed_idx + 1
# 1000样本
data_type3_n1000_noise0 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 3, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type3_n1000_noise60 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 3, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type3_n1000_noise100 <- generate_confounders(n = 1000, seed = seeds[seed_idx], type = 3, noise_ratio = 1)
seed_idx <- seed_idx + 1
# 5000样本
data_type3_n5000_noise0 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 3, noise_ratio = 0)
seed_idx <- seed_idx + 1
data_type3_n5000_noise60 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 3, noise_ratio = 0.6)
seed_idx <- seed_idx + 1
data_type3_n5000_noise100 <- generate_confounders(n = 5000, seed = seeds[seed_idx], type = 3, noise_ratio = 1)
seed_idx <- seed_idx + 1

# 生成处理变量和结局变量的函数
generate_treatment_outcome <- function(confounders, structure = "simple", seed = NULL) {
  if (!is.null(seed)) {
    set.seed(seed)
  }
  
  n <- nrow(confounders)
  X <- as.matrix(confounders)
  
  # 只选择真实变量（X1-X10）用于生成Z和Y，排除噪声变量
  real_var_indices <- grep("^X[0-9]+$", colnames(X))
  X_real <- X[, real_var_indices, drop = FALSE]
  p_real <- ncol(X_real)
  
  # 生成随机系数（服从-3到3的均匀分布），只针对真实变量
  beta <- runif(p_real + 1, -1, 1)  # 包括截距项
  alpha <- runif(p_real + 1, -1, 1)  # 包括截距项
  
  # 处理效应固定为0.5
  alpha_z <- 0.5
  
  # 生成处理变量Z
  if (structure == "simple" || structure == "complex_II") {
    # 简单结构或复杂结构II：线性处理模型
    logit_p <- beta[1] + X_real %*% beta[-1]
  } else if (structure == "complex_I" || structure == "complex_III") {
    # 复杂结构I或III：处理模型包含X2的二次项
    logit_p <- beta[1] + X_real %*% beta[-1] + runif(1, -1, 1) * (X_real[, 2]^2)
  }
  
  p <- 1 / (1 + exp(-logit_p))
  Z <- rbinom(n, 1, p)
  
  # 生成结局变量Y
  if (structure == "simple" || structure == "complex_I") {
    # 简单结构或复杂结构I：线性结局模型
    Y <- alpha_z * Z + X_real %*% alpha[-1] + rnorm(n, 0, 1)
  } else if (structure == "complex_II" || structure == "complex_III") {
    # 复杂结构II或III：结局模型包含X1的平方项
    Y <- alpha[1] + alpha_z * Z + alpha[2] * (X_real[, 1]^2) + X_real[, -1] %*% alpha[-(1:2)] + rnorm(n, 0, 1)
  }
  
  # 记录系数
  coefficients <- list(
    beta = beta,
    alpha = alpha,
    alpha_z = alpha_z
  )
  
  # 创建数据框
  data <- data.frame(
    Z = Z,
    Y = Y,
    confounders
  )
  
  return(list(data = data, coefficients = coefficients))
}

# 为三种类型的数据生成不同样本量和噪声水平的四种混杂结构
outcome_seed <- sample(1:100000, 1)
set.seed(outcome_seed)

# 类型1数据 - 500样本
data_type1_n500 <- list(
  noise0 = data_type1_n500_noise0,
  noise60 = data_type1_n500_noise60,
  noise100 = data_type1_n500_noise100
)

# 类型1数据 - 1000样本
data_type1_n1000 <- list(
  noise0 = data_type1_n1000_noise0,
  noise60 = data_type1_n1000_noise60,
  noise100 = data_type1_n1000_noise100
)

# 类型1数据 - 5000样本
data_type1_n5000 <- list(
  noise0 = data_type1_n5000_noise0,
  noise60 = data_type1_n5000_noise60,
  noise100 = data_type1_n5000_noise100
)

# 类型2数据 - 500样本
data_type2_n500 <- list(
  noise0 = data_type2_n500_noise0,
  noise60 = data_type2_n500_noise60,
  noise100 = data_type2_n500_noise100
)

# 类型2数据 - 1000样本
data_type2_n1000 <- list(
  noise0 = data_type2_n1000_noise0,
  noise60 = data_type2_n1000_noise60,
  noise100 = data_type2_n1000_noise100
)

# 类型2数据 - 5000样本
data_type2_n5000 <- list(
  noise0 = data_type2_n5000_noise0,
  noise60 = data_type2_n5000_noise60,
  noise100 = data_type2_n5000_noise100
)

# 类型3数据 - 500样本
data_type3_n500 <- list(
  noise0 = data_type3_n500_noise0,
  noise60 = data_type3_n500_noise60,
  noise100 = data_type3_n500_noise100
)

# 类型3数据 - 1000样本
data_type3_n1000 <- list(
  noise0 = data_type3_n1000_noise0,
  noise60 = data_type3_n1000_noise60,
  noise100 = data_type3_n1000_noise100
)

# 类型3数据 - 5000样本
data_type3_n5000 <- list(
  noise0 = data_type3_n5000_noise0,
  noise60 = data_type3_n5000_noise60,
  noise100 = data_type3_n5000_noise100
)

# 生成所有噪声水平的处理变量和结局变量
result_type1 <- list()
result_type2 <- list()
result_type3 <- list()

# 类型1数据
for (n in c(500, 1000, 5000)) {
  result_type1[[as.character(n)]] <- list()
  for (noise in c("noise0", "noise60", "noise100")) {
    result_type1[[as.character(n)]][[noise]] <- list()
    seed_offset <- ifelse(n == 500, 0, ifelse(n == 1000, 10, 20))
    noise_offset <- ifelse(noise == "noise0", 0, ifelse(noise == "noise60", 30, 60))
    
    result_type1[[as.character(n)]][[noise]]$simple <- generate_treatment_outcome(
      get(paste0("data_type1_n", n, "_", noise)), 
      structure = "simple", 
      seed = 201 + seed_offset + noise_offset
    )
    result_type1[[as.character(n)]][[noise]]$complex_I <- generate_treatment_outcome(
      get(paste0("data_type1_n", n, "_", noise)), 
      structure = "complex_I", 
      seed = 202 + seed_offset + noise_offset
    )
    result_type1[[as.character(n)]][[noise]]$complex_II <- generate_treatment_outcome(
      get(paste0("data_type1_n", n, "_", noise)), 
      structure = "complex_II", 
      seed = 203 + seed_offset + noise_offset
    )
    result_type1[[as.character(n)]][[noise]]$complex_III <- generate_treatment_outcome(
      get(paste0("data_type1_n", n, "_", noise)), 
      structure = "complex_III", 
      seed = 210 + seed_offset + noise_offset
    )
  }
}

# 类型2数据
for (n in c(500, 1000, 5000)) {
  result_type2[[as.character(n)]] <- list()
  for (noise in c("noise0", "noise60", "noise100")) {
    result_type2[[as.character(n)]][[noise]] <- list()
    seed_offset <- ifelse(n == 500, 0, ifelse(n == 1000, 10, 20))
    noise_offset <- ifelse(noise == "noise0", 0, ifelse(noise == "noise60", 30, 60))
    
    result_type2[[as.character(n)]][[noise]]$simple <- generate_treatment_outcome(
      get(paste0("data_type2_n", n, "_", noise)), 
      structure = "simple", 
      seed = 221 + seed_offset + noise_offset
    )
    result_type2[[as.character(n)]][[noise]]$complex_I <- generate_treatment_outcome(
      get(paste0("data_type2_n", n, "_", noise)), 
      structure = "complex_I", 
      seed = 222 + seed_offset + noise_offset
    )
    result_type2[[as.character(n)]][[noise]]$complex_II <- generate_treatment_outcome(
      get(paste0("data_type2_n", n, "_", noise)), 
      structure = "complex_II", 
      seed = 223 + seed_offset + noise_offset
    )
    result_type2[[as.character(n)]][[noise]]$complex_III <- generate_treatment_outcome(
      get(paste0("data_type2_n", n, "_", noise)), 
      structure = "complex_III", 
      seed = 224 + seed_offset + noise_offset
    )
  }
}

# 类型3数据
for (n in c(500, 1000, 5000)) {
  result_type3[[as.character(n)]] <- list()
  for (noise in c("noise0", "noise60", "noise100")) {
    result_type3[[as.character(n)]][[noise]] <- list()
    seed_offset <- ifelse(n == 500, 0, ifelse(n == 1000, 10, 20))
    noise_offset <- ifelse(noise == "noise0", 0, ifelse(noise == "noise60", 30, 60))
    
    result_type3[[as.character(n)]][[noise]]$simple <- generate_treatment_outcome(
      get(paste0("data_type3_n", n, "_", noise)), 
      structure = "simple", 
      seed = 233 + seed_offset + noise_offset
    )
    result_type3[[as.character(n)]][[noise]]$complex_I <- generate_treatment_outcome(
      get(paste0("data_type3_n", n, "_", noise)), 
      structure = "complex_I", 
      seed = 234 + seed_offset + noise_offset
    )
    result_type3[[as.character(n)]][[noise]]$complex_II <- generate_treatment_outcome(
      get(paste0("data_type3_n", n, "_", noise)), 
      structure = "complex_II", 
      seed = 235 + seed_offset + noise_offset
    )
    result_type3[[as.character(n)]][[noise]]$complex_III <- generate_treatment_outcome(
      get(paste0("data_type3_n", n, "_", noise)), 
      structure = "complex_III", 
      seed = 236 + seed_offset + noise_offset
    )
  }
}
# 将所有类型的数据统一到一个整体结构中
data_list <- list(
  type1 = result_type1,
  type2 = result_type2,
  type3 = result_type3
)

# 清理不需要的中间数据集
rm(list = grep("^data_type[123]_n", ls(), value = TRUE))
# 保留result_type1、result_type2和result_type3数据集
# rm(result_type1, result_type2, result_type3)

# 保存整体结果到全局环境
assign("data_list", data_list, envir = .GlobalEnv)

    