############################################
# SAMPLING 2 – CLUSTER SAMPLING (POPULATION MEAN)
############################################

# -----------------------------
# 1. GIVEN / ASSUMED PARAMETERS
# -----------------------------

set.seed(123)

N_clusters <- 50          # Total number of clusters in population
M <- 20                   # Units per cluster
sigma_b2 <- 25            # Between-cluster variance
sigma_w2 <- 40            # Within-cluster variance
d <- 2                    # Desired margin of error
alpha <- 0.05
z <- qnorm(1 - alpha/2)

cost_per_cluster <- 500   # Cost per cluster
time_per_cluster <- 2     # Time per cluster (hours)

# -----------------------------
# 2. REQUIRED NUMBER OF CLUSTERS
# -----------------------------

# Variance of sample mean under cluster sampling
var_cluster_mean <- function(nc) {
  (sigma_b2 / nc) + (sigma_w2 / (nc * M))
}

# Required number of clusters
n_clusters <- ceiling((z^2 * (sigma_b2 + sigma_w2/M)) / d^2)

cat("Required number of clusters:", n_clusters, "\n")

# -----------------------------
# 3. SAMPLING BIAS
# -----------------------------

# Assume unbiased estimator under random cluster sampling
sampling_bias <- 0

cat("Sampling Bias:", sampling_bias, "\n")

# -----------------------------
# 4. EXPECTED COST AND TIME
# -----------------------------

total_cost <- n_clusters * cost_per_cluster
total_time <- n_clusters * time_per_cluster

cat("Expected Survey Cost:", total_cost, "\n")
cat("Expected Survey Time (hours):", total_time, "\n")

# -----------------------------
# 5. SIMULATED POPULATION DATA
# -----------------------------

population <- data.frame(
  cluster = rep(1:N_clusters, each = M),
  value = rnorm(N_clusters * M, mean = 50, sd = 10)
)

# Sample clusters
sampled_clusters <- sample(1:N_clusters, n_clusters)
sample_data <- subset(population, cluster %in% sampled_clusters)

# Estimated population mean
estimated_mean <- mean(sample_data$value)
cat("Estimated Population Mean:", estimated_mean, "\n")

# -----------------------------
# 6. DESIGN OF EXPERIMENT PLOT
# -----------------------------

library(ggplot2)

population$sampled <- ifelse(population$cluster %in% sampled_clusters,
                             "Sampled Cluster", "Not Sampled")

ggplot(population, aes(x = cluster, y = value, color = sampled)) +
  geom_point(alpha = 0.6) +
  labs(
    title = "Cluster Sampling Design",
    x = "Cluster ID",
    y = "Observed Value"
  ) +
  theme_minimal()

# -----------------------------
# 7. GITHUB LINK (PLACEHOLDER)
# -----------------------------

github_link <- "https://www.linkedin.com/posts/YOUR_PROFILE_GITHUB_LINK"
cat("LinkedIn GitHub Repository Link:", github_link, "\n")
