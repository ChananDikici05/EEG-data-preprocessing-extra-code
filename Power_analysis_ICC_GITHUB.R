############################################################
# Sample size calculation for test-retest reliability
# ICC(2,1) - Bonett precision-based approach
############################################################

library(presize)


# ----------------------------------------------------------
# Study settings
# ----------------------------------------------------------

# Expected ICC values for sensitivity analysis
ICC_values <- c(0.60, 0.70, 0.80)

# Two measurements per participant
k <- 2

# 95% confidence interval
confidence_level <- 0.95

# Desired TOTAL width of the 95% CI
# 0.20 = approximately +/- 0.10
CI_width <- 0.20

# Expected dropout
dropout_rate <- 0.15


# ----------------------------------------------------------
# Calculate required sample size for each ICC
# ----------------------------------------------------------

results <- data.frame(
  Expected_ICC = ICC_values,
  Required_N = sapply(
    ICC_values,
    function(x) {
      prec_icc(
        rho = x,
        k = k,
        conf.width = CI_width,
        conf.level = confidence_level
      )$n
    }
  )
)


# ----------------------------------------------------------
# Calculate recruitment N accounting for dropout
# ----------------------------------------------------------

results$Recruitment_N <- ceiling(
  results$Required_N / (1 - dropout_rate)
)


# ----------------------------------------------------------
# Add useful information
# ----------------------------------------------------------

results$CI_width <- CI_width
results$CI_half_width <- CI_width / 2
results$Dropout_rate <- dropout_rate


# Reorder columns
results <- results[, c(
  "Expected_ICC",
  "CI_width",
  "CI_half_width",
  "Required_N",
  "Dropout_rate",
  "Recruitment_N"
)]


# ----------------------------------------------------------
# Display results
# ----------------------------------------------------------

print(results)

