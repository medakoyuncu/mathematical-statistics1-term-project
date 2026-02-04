# STAT303 - Estimation Methods Project Code
# Dataset 1: Exponential Distribution
# Dataset 2: Normal Distribution
# Dataset 3: Gamma Distribution

# --- DATASET 1 (Exponential) ---
# Not: Dosya yolunu kendi bilgisayariniza gore guncelleyin
# dataset1 <- read.delim("path/to/data_set_1") 
# all_data1 <- unlist(dataset1)

# Histogram
# hist(all_data1, breaks=50, main="Histogram of Dataset1", xlab="all_data1", ylab="Frequency", col="pink")

# Kurtosis Calculation Function
calculate_kurtosis1 <- function(all_data1) {
  n1 <- length(all_data1)
  mean_data1 <- mean(all_data1)
  sd_data1 <- sd(all_data1)
  kurtosis1 <- ((n1*(n1+1))/((n1-1)*(n1-2)*(n1-3))) * sum(((all_data1 - mean_data1) / sd_data1)^4) - (3*(n1-1)^2)/((n1-2)*(n1-3))
  return(kurtosis1)
}

# Skewness Calculation Function
calculate_skewness1 <- function(all_data1) {
  n1 <- length(all_data1)
  mean_data1 <- mean(all_data1)
  sd_data1 <- sd(all_data1)
  skewness1 <- (n1/((n1-1)*(n1-2))) * sum(((all_data1 - mean_data1) / sd_data1)^3)
  return(skewness1)
}

# MME and MLE for Exponential Distribution
sample_size1 <- 100
set.seed(123)
# random_sample1 <- rexp(sample_size1, rate=3.168339) # Example generation
# sample_mean1 <- mean(random_sample1)
# lambda_mme1 <- 1 / sample_mean1
# lambda_mle1 <- lambda_mme1 # MLE and MME are same for Exponential

# UMVU Estimator
# umvu_estimator1 <- (sample_size1 - 1) / sum(all_data1)

# --- DATASET 2 (Normal) ---
# dataset2 <- read.delim("path/to/data_set_2")
# all_data2 <- unlist(dataset2)

# MME and MLE for Normal Distribution
set.seed(123)
# mean_data2 <- mean(all_data2)
# var_data2 <- var(all_data2)

# Confidence Intervals
# stderr_mu2 <- sqrt(var_data2 / length(all_data2))
# z_alpha2 <- qnorm(0.975)
# lower_mu2 <- mean_data2 - z_alpha2 * stderr_mu2
# upper_mu2 <- mean_data2 + z_alpha2 * stderr_mu2


# --- DATASET 3 (Gamma) ---
# dataset3 <- read.delim("path/to/data_set_3")
# all_data3 <- unlist(dataset3)

# MME for Gamma
alpha_true3 <- 4
beta_true3 <- 1
n3 <- 100
set.seed(123)
random_sample3 <- rgamma(n3, shape=alpha_true3, scale=beta_true3)
sample_mean3 <- mean(random_sample3)
sample_variance3 <- var(random_sample3)

alpha_MME3 <- sample_mean3^2 / sample_variance3
beta_MME3 <- sample_variance3 / sample_mean3

# MLE for Gamma (using fitdistrplus)
# library(fitdistrplus)
# fit3 <- fitdist(all_data3, "gamma", method="mle")
# print(fit3$estimate)

# Relative Efficiency
# var_MME3 <- (beta_MME3^2 * (2*alpha_MME3 + 3)) / (n3 * alpha_MME3) # Basic approx
# relative_efficiency <- var_MME3 / var_MLE3 # Requires MLE variance calculation