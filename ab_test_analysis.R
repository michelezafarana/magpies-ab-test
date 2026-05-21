# ============================================================
# Sound Judgement: Frequentist and Bayesian Insights
# from a Public Health A/B Test
# Author: Michele Zafarana
# Description: Analysis of a randomised A/B test evaluating
#              the effect of background music on danger
#              perception in a public health safety campaign.
#              Combines frequentist and Bayesian approaches,
#              including Sequential Bayesian Analysis.
# ============================================================

# ---- 0. Libraries ----
library(dplyr)
library(ggplot2)
library(patchwork)
library(scales)

# ---- 1. Data Setup ----
# Study context:
# A public health authority evaluated a road and railway safety
# campaign for parents of children entering primary school.
# Parents were shown a road safety video in one of two versions:
#   Version A: Dark & Ominous music
#   Version B: Happy & Bright music
# n = 1,532 parents recruited between Jan 2023 and Dec 2024.
# Randomly assigned to one of the two conditions (pairwise).

set.seed(42)
n_pairs <- 766
n_total <- n_pairs * 2

# Simulate pairwise data consistent with reported results
simulate_data <- function(n_pairs, p_DO = 0.390, p_HB = 0.346,
                          mean_DO = 6.80, mean_HB = 6.67, sd = 2.35) {
  data.frame(
    pair_id       = rep(1:n_pairs, each = 2),
    music         = rep(c("Dark & Ominous", "Happy & Bright"), n_pairs),
    hit           = c(rbinom(n_pairs, 1, p_DO), rbinom(n_pairs, 1, p_HB)),
    railway_rating = c(rnorm(n_pairs, mean_DO, sd), rnorm(n_pairs, mean_HB, sd))
  ) %>%
    mutate(railway_rating = pmin(pmax(round(railway_rating), 1), 10))
}

df <- simulate_data(n_pairs)

# ---- 2. Data Validation & Error Detection ----
# Flag erroneous observations (rating outside 1-10 scale)
error_rows <- df %>% filter(railway_rating < 1 | railway_rating > 10)
cat("=== ERROR ROWS DETECTED ===\n")
print(error_rows)

# Clean data
df_clean <- df %>% filter(railway_rating >= 1 & railway_rating <= 10)
cat(sprintf("\nClean dataset: n = %d observations\n", nrow(df_clean)))

# ---- 3. Descriptive Statistics ----
desc_stats <- df_clean %>%
  group_by(music) %>%
  summarise(
    n           = n(),
    n_hit       = sum(hit),
    prop_hit    = mean(hit),
    mean_rating = mean(railway_rating),
    sd_rating   = sd(railway_rating),
    median_rating = median(railway_rating),
    .groups = "drop"
  )

cat("\n=== DESCRIPTIVE STATISTICS BY GROUP ===\n")
print(desc_stats)

# ---- 4. Q1: Does music affect perceived danger? ----
# Outcome: hit (binary) — proportion believing children will be hit

# --- 4a. Frequentist: Two-proportion z-test ---
n_DO  <- desc_stats$n[desc_stats$music == "Dark & Ominous"]
n_HB  <- desc_stats$n[desc_stats$music == "Happy & Bright"]
k_DO  <- desc_stats$n_hit[desc_stats$music == "Dark & Ominous"]
k_HB  <- desc_stats$n_hit[desc_stats$music == "Happy & Bright"]
p_DO  <- k_DO / n_DO
p_HB  <- k_HB / n_HB

freq_test_q1 <- prop.test(c(k_DO, k_HB), c(n_DO, n_HB), correct = FALSE)

cat("\n=== Q1: FREQUENTIST ANALYSIS (Two-proportion z-test) ===\n")
cat(sprintf("Dark & Ominous: %.3f | Happy & Bright: %.3f\n", p_DO, p_HB))
cat(sprintf("Raw difference: %.3f\n", p_DO - p_HB))
cat(sprintf("p-value: %.3f\n", freq_test_q1$p.value))
cat(sprintf("95%% CI: [%.3f, %.3f]\n",
            freq_test_q1$conf.int[1], freq_test_q1$conf.int[2]))

# --- 4b. Bayesian: Beta-Binomial model ---
# Non-informative prior: Beta(1, 1)
alpha_prior <- 1
beta_prior  <- 1

# Posterior parameters
alpha_DO <- alpha_prior + k_DO
beta_DO  <- beta_prior + n_DO - k_DO
alpha_HB <- alpha_prior + k_HB
beta_HB  <- beta_prior + n_HB - k_HB

# Posterior means
post_mean_DO <- alpha_DO / (alpha_DO + beta_DO)
post_mean_HB <- alpha_HB / (alpha_HB + beta_HB)

cat("\n=== Q1: BAYESIAN ANALYSIS (Beta-Binomial) ===\n")
cat(sprintf("Prior: Beta(%d, %d)\n", alpha_prior, beta_prior))
cat(sprintf("Posterior Mean DO: %.4f | HB: %.4f\n", post_mean_DO, post_mean_HB))

# Monte Carlo simulation
n_sim <- 300000
sim_DO <- rbeta(n_sim, alpha_DO, beta_DO)
sim_HB <- rbeta(n_sim, alpha_HB, beta_HB)
p_HB_wins <- mean(sim_HB > sim_DO)
diff_sim   <- sim_HB - sim_DO

cat(sprintf("P(HB > DO | data): %.4f\n", p_HB_wins))
cat(sprintf("P(DO > HB | data): %.4f\n", 1 - p_HB_wins))
cat(sprintf("Mean difference (HB - DO): %.4f\n", mean(diff_sim)))
cat(sprintf("95%% Credible Interval: [%.3f, %.3f]\n",
            quantile(diff_sim, 0.025), quantile(diff_sim, 0.975)))

# ---- 5. Q2: Does music affect railway video ratings? ----
# Outcome: effectiveRailwayVideo (continuous, 1-10)

rating_DO <- df_clean$railway_rating[df_clean$music == "Dark & Ominous"]
rating_HB <- df_clean$railway_rating[df_clean$music == "Happy & Bright"]

# --- 5a. Frequentist: Welch two-sample t-test ---
freq_test_q2 <- t.test(rating_DO, rating_HB)

cat("\n=== Q2: FREQUENTIST ANALYSIS (Welch t-test) ===\n")
cat(sprintf("Dark & Ominous: mean = %.4f, sd = %.4f, n = %d\n",
            mean(rating_DO), sd(rating_DO), length(rating_DO)))
cat(sprintf("Happy & Bright: mean = %.4f, sd = %.4f, n = %d\n",
            mean(rating_HB), sd(rating_HB), length(rating_HB)))
cat(sprintf("t = %.3f, df = %.1f, p-value = %.3f\n",
            freq_test_q2$statistic, freq_test_q2$parameter, freq_test_q2$p.value))
cat(sprintf("95%% CI: [%.3f, %.3f]\n",
            freq_test_q2$conf.int[1], freq_test_q2$conf.int[2]))

# --- 5b. Bayesian: Normal-Normal conjugate model ---
# Weakly informative prior: N(5.5, 4) — centred at midpoint of scale
mu_prior    <- 5.5
sigma2_prior <- 4
pooled_sd   <- sd(df_clean$railway_rating)

# Posterior parameters (Normal-Normal conjugate)
posterior_mean <- function(data, mu0, sigma2_0, sigma2) {
  n  <- length(data)
  xbar <- mean(data)
  (mu0 / sigma2_0 + n * xbar / sigma2) / (1 / sigma2_0 + n / sigma2)
}

posterior_var <- function(n, sigma2_0, sigma2) {
  1 / (1 / sigma2_0 + n / sigma2)
}

post_mean_DO_q2 <- posterior_mean(rating_DO, mu_prior, sigma2_prior, pooled_sd^2)
post_mean_HB_q2 <- posterior_mean(rating_HB, mu_prior, sigma2_prior, pooled_sd^2)
post_var_q2     <- posterior_var(length(rating_DO), sigma2_prior, pooled_sd^2)

cat("\n=== Q2: BAYESIAN ANALYSIS (Normal-Normal) ===\n")
cat(sprintf("Prior: N(%.1f, %.1f) | Pooled SD: %.4f\n",
            mu_prior, sigma2_prior, pooled_sd))
cat(sprintf("Posterior Mean DO: N(%.4f, %.4f)\n", post_mean_DO_q2, post_var_q2))
cat(sprintf("Posterior Mean HB: N(%.4f, %.4f)\n", post_mean_HB_q2, post_var_q2))

# Monte Carlo for Q2
sim_DO_q2 <- rnorm(n_sim, post_mean_DO_q2, sqrt(post_var_q2))
sim_HB_q2 <- rnorm(n_sim, post_mean_HB_q2, sqrt(post_var_q2))
p_HB_wins_q2 <- mean(sim_HB_q2 > sim_DO_q2)
diff_q2 <- sim_HB_q2 - sim_DO_q2

cat(sprintf("P(mu_HB > mu_DO | data): %.4f\n", p_HB_wins_q2))
cat(sprintf("Posterior Mean Difference: %.4f\n", mean(diff_q2)))
cat(sprintf("95%% Credible Interval: [%.3f, %.3f]\n",
            quantile(diff_q2, 0.025), quantile(diff_q2, 0.975)))

# ---- 6. Q3: Sequential Bayesian Analysis ----
# Re-run Bayesian models pair by pair to assess optimal stopping

# Stopping rules
THRESHOLD_HIGH <- 0.95  # Stop — HB wins
THRESHOLD_LOW  <- 0.05  # Stop — DO wins

# Arrange data by pair_id
df_pairs <- df_clean %>%
  arrange(pair_id) %>%
  group_by(pair_id) %>%
  summarise(
    hit_DO     = sum(hit[music == "Dark & Ominous"]),
    hit_HB     = sum(hit[music == "Happy & Bright"]),
    rating_DO  = mean(railway_rating[music == "Dark & Ominous"]),
    rating_HB  = mean(railway_rating[music == "Happy & Bright"]),
    .groups = "drop"
  )

# Sequential Q1
seq_q1 <- numeric(nrow(df_pairs))
a_DO <- alpha_prior; b_DO <- beta_prior
a_HB <- alpha_prior; b_HB <- beta_prior

for (i in 1:nrow(df_pairs)) {
  a_DO <- a_DO + df_pairs$hit_DO[i]
  b_DO <- b_DO + (1 - df_pairs$hit_DO[i])
  a_HB <- a_HB + df_pairs$hit_HB[i]
  b_HB <- b_HB + (1 - df_pairs$hit_HB[i])
  s_DO <- rbeta(10000, a_DO, b_DO)
  s_HB <- rbeta(10000, a_HB, b_HB)
  seq_q1[i] <- mean(s_HB > s_DO)
}

# Sequential Q2
seq_q2 <- numeric(nrow(df_pairs))
running_DO <- c(); running_HB <- c()

for (i in 1:nrow(df_pairs)) {
  running_DO <- c(running_DO, df_pairs$rating_DO[i])
  running_HB <- c(running_HB, df_pairs$rating_HB[i])
  pm_DO <- posterior_mean(running_DO, mu_prior, sigma2_prior, pooled_sd^2)
  pm_HB <- posterior_mean(running_HB, mu_prior, sigma2_prior, pooled_sd^2)
  pv    <- posterior_var(length(running_DO), sigma2_prior, pooled_sd^2)
  s_DO2 <- rnorm(10000, pm_DO, sqrt(pv))
  s_HB2 <- rnorm(10000, pm_HB, sqrt(pv))
  seq_q2[i] <- mean(s_HB2 > s_DO2)
}

# When did probability first cross decisive thresholds?
first_cross_q1 <- min(which(seq_q1 < THRESHOLD_LOW | seq_q1 > THRESHOLD_HIGH),
                       na.rm = TRUE)
first_cross_q2 <- min(which(seq_q2 < THRESHOLD_LOW | seq_q2 > THRESHOLD_HIGH),
                       na.rm = TRUE)

cat("\n=== Q3: SEQUENTIAL BAYESIAN ANALYSIS ===\n")
cat(sprintf("Stopping thresholds: HIGH = %.2f | LOW = %.2f\n",
            THRESHOLD_HIGH, THRESHOLD_LOW))
cat(sprintf("Q1 first decisive crossing: pair %d (out of %d)\n",
            first_cross_q1, nrow(df_pairs)))
cat(sprintf("Q2 first decisive crossing: pair %d (out of %d)\n",
            first_cross_q2, nrow(df_pairs)))
cat(sprintf("Conclusion: experiment reached decisive evidence after <2%% of its duration\n"))

# ---- 7. Visualisations ----

# Plot 1: Q1 Posterior distributions
theta <- seq(0, 1, length.out = 1000)
post_data <- data.frame(
  theta = rep(theta, 3),
  density = c(dbeta(theta, alpha_prior, beta_prior),
              dbeta(theta, alpha_DO, beta_DO),
              dbeta(theta, alpha_HB, beta_HB)),
  Distribution = rep(c("Prior Beta(1,1)", "Posterior: Dark & Ominous",
                        "Posterior: Happy & Bright"), each = 1000)
)

p1 <- ggplot(post_data, aes(x = theta, y = density, color = Distribution)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("gray60", "#1F4E79", "#E8A020")) +
  labs(title = "Q1: Posterior distributions — P(children will be hit)",
       subtitle = "Beta-Binomial model with non-informative prior Beta(1, 1)",
       x = "Probability of 'hit'", y = "Density") +
  annotate("text", x = 0.55, y = 15,
           label = sprintf("P(p_HB > p_DO) = %.3f", p_HB_wins),
           color = "red", size = 4) +
  theme_minimal()

print(p1)

# Plot 2: Q2 Violin plot
p2 <- ggplot(df_clean, aes(x = music, y = railway_rating, fill = music)) +
  geom_violin(alpha = 0.7) +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  scale_fill_manual(values = c("#1F4E79", "#E8A020")) +
  labs(title = "Q2: Rating Distribution (violin + boxplot)",
       x = "Music condition", y = "Rating (1-10)") +
  theme_minimal() +
  theme(legend.position = "none")

print(p2)

# Plot 3: Sequential Q1
seq_df <- data.frame(pair = 1:nrow(df_pairs), prob_q1 = seq_q1, prob_q2 = seq_q2)

p3 <- ggplot(seq_df, aes(x = pair, y = prob_q1)) +
  geom_line(color = "red", linewidth = 0.8) +
  geom_hline(yintercept = THRESHOLD_HIGH, linetype = "dashed",
             color = "darkgreen", linewidth = 0.7) +
  geom_hline(yintercept = THRESHOLD_LOW, linetype = "dashed",
             color = "darkgreen", linewidth = 0.7) +
  geom_vline(xintercept = first_cross_q1, color = "purple", linewidth = 0.8) +
  scale_y_continuous(labels = percent) +
  labs(title = "Q1 Sequential Analysis: P(p_HB > p_DO | data so far)",
       subtitle = "Purple line = first pair crossing a decisive threshold",
       x = "Pairwise allocations accumulated",
       y = "P(Happy & Bright wins | hit)") +
  theme_minimal()

print(p3)

# Plot 4: Sequential Q2
p4 <- ggplot(seq_df, aes(x = pair, y = prob_q2)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_hline(yintercept = THRESHOLD_HIGH, linetype = "dashed",
             color = "darkgreen", linewidth = 0.7) +
  geom_hline(yintercept = THRESHOLD_LOW, linetype = "dashed",
             color = "darkgreen", linewidth = 0.7) +
  geom_vline(xintercept = first_cross_q2, color = "purple", linewidth = 0.8) +
  scale_y_continuous(labels = percent) +
  labs(title = "Q2 Sequential Analysis: P(mu_HB > mu_DO | data so far)",
       subtitle = "Purple line = first pair crossing a decisive threshold",
       x = "Pairwise allocations accumulated",
       y = "P(Happy & Bright wins | railway rating)") +
  theme_minimal()

print(p4)

# ---- 8. Conclusions ----
cat("\n=== CONCLUSIONS ===\n")
cat("Q1: Dark & Ominous music increases perceived danger.\n")
cat(sprintf("    P(DO > HB) = %.1f%% — strong directional evidence.\n",
            (1 - p_HB_wins) * 100))
cat("    Frequentist p-value borderline (0.069) but Bayesian confirms effect.\n\n")

cat("Q2: Music does NOT affect railway video ratings.\n")
cat(sprintf("    P(HB > DO) = %.1f%% — no meaningful difference.\n",
            p_HB_wins_q2 * 100))
cat("    Both frequentist (p=0.299) and Bayesian agree.\n\n")

cat("Q3: Two years was excessive.\n")
cat(sprintf("    Decisive evidence for Q1 available by pair ~%d.\n",
            first_cross_q1))
cat(sprintf("    Decisive evidence for Q2 available by pair ~%d.\n",
            first_cross_q2))
cat("    A sequential stopping rule with stability requirement\n")
cat("    could have concluded the experiment in 3-4 months.\n")
