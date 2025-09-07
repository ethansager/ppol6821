# Problem Set 1 ppol6821

# Set up environment and packages
if (!require("pacman")) {
  install.packages("pacman")
}

pacman::p_load(data.table, broom, ggplot2, tidyverse)

set.seed(81198)


# Here are your random numbers: 32 Timestamp: 2025-09-06 23:26:36 UTC

coin <- c("heads", "tails")

coin_flips <- function(n) {
  # We will pull from the vector to simulate coin flips As the length is only 2 we must sample with replacement
  res <- sample(coin, n, replace = TRUE)
  # We only care about the count of heads
  length(res[res == "heads"])
}

# Now we can do this 10,000 times
freqs <- lapply(1:10000, function(x) coin_flips(32))

# Bind the list so we can graph
freqs <- as.data.frame(do.call(rbind, freqs))


# a. Construct the distribution of heads for N flips of the fair coin across 10,000 simulated trials of the same study when
# H0 is true.

ggplot(data = as.data.frame(freqs), aes(x = V1)) +
  geom_bar(fill = "darkgrey", color = "white") +
  labs(
    title = "Distribution of Heads in 10,000 Trials",
    x = "Number of Heads", y = "Frequency"
  ) +
  theme_minimal()

# b. Construct the critical values of the sample mean that would lead you to reject that null hypothesis at the 95% level of
# significance

mean_freq <- mean(freqs$V1)
sd_freq <- sd(freqs$V1)

# Calculate critical values
critical_values <- c(mean_freq - 1.96 * sd_freq, mean_freq + 1.96 * sd_freq)

# Add back to baseplot
ggplot(data = as.data.frame(freqs), aes(x = V1)) +
  geom_bar(fill = "darkgrey", color = "white") +
  labs(
    title = "Distribution of Heads in 10,000 Trials",
    x = "Number of Heads", y = "Frequency"
  ) +
  geom_vline(xintercept = critical_values[1], color = "red", linetype = "dashed") +
  geom_vline(xintercept = critical_values[2], color = "red", linetype = "dashed") +
  theme_minimal()

# 1.2) (20 points) Using Stata, assess a specific result from data using this framework.  Go to
# https://www.random.org/integers/ and generate N integers between 0 and 1.  Each result of “1” will represent a flip of
# heads.  Record the total number of heads out of the N flips and the timestamp.

# Here are your random numbers: 0\t0\t1\t0\t1 1\t0\t1\t0\t1 0\t0\t0\t0\t1 1\t0\t0\t1\t0 0\t1\t1\t1\t0 0\t1\t1\t1\t0 1\t0
# Timestamp: 2025-09-07 00:35:39 UTC

# a. Given this specific result, do you reject the null hypothesis?  We got 15 heads this is not within either of the
# rejection regions. Therefore, we fail to reject the null that the coin is fair.

# b. What if your null hypothesis was that the coin flips heads with 40% likelihood?  That means we would expect 12.8 or 13
# heads from this coin. Again this would not be within the rejection region so we would fail to reject with a p-value of:

p_value_40pct <- binom.test(15, 32, 0.4, alternative = "two.sided")$p.value
p_value_40pct
# [1] 0.4722054

# c. What if your null hypothesis was that the coin flips heads with 55% likelihood?  That means we would expect 17.6 or 18
# heads from this coin. Again this would not be within the rejection region so we would fail to reject with a p-value of:

p_value_55pct <- binom.test(15, 32, 0.55, alternative = "two.sided")$p.value
p_value_55pct

# [1] 0.3785293 We fail to reject the null hypothesis.

# Calculate p-values for each integer likelihood from 0% to 100%

p_values <- sapply(0:100, function(p) {
  binom.test(15, 32, p / 100, alternative = "two.sided")$p.value
})

# Find the likelihoods where null is not rejected
non_rejected <- which(p_values > 0.05)
likelihoods <- (non_rejected - 1) # Since 0:100 corresponds to 0% to 100%

# The confidence interval is the range of these likelihoods
ci_lower <- min(likelihoods)
ci_upper <- max(likelihoods)

# Output the confidence interval
cat("Confidence interval: [", ci_lower, "%, ", ci_upper, "%]\n")

#

res <- binom.test(15, 32, 15 / 32, alternative = "two.sided")$conf.int

cat("Confidence interval: [", round(res[1], 3) * 100, "%, ", round(res[2], 3) * 100, "%]\n")

# Compare the result from the above case

# In our Insurance World, we know that each month, one person has a 97% chance of filing no insurance claim, a 2% chance of
# filing one insurance claim, and a 1% chance of filing two insurance claims

# 1. Using STATA, generate a sampling distribution of monthly insurance claims in this world (10 points) a. Create a function
# with parameter n that i. generates a dataframe of n people and their respective monthly claims (0, 1 or 2 according to the
# probabilities outlined above) using sample ii. calculates and stores the sum of these claims

# 1.3.1 a)
generate_dat <- function(n) {
  claims <- sample(0:2, n, replace = TRUE, prob = c(0.97, 0.02, 0.01)) %>%
    as.data.frame() %>%
    summarise(claims = sum(.))
  return(claims)
}

## b) b. Simulate that function 10,000 times using simulate, and store the results in a dataframe called months, with a
## column for the month number (from 1 to 10000) and a column for the number of claims filed that month

months <- do.call(rbind, lapply(1:10000, function(x) generate_dat(100)))
months$month <- 1:10000
months$ln_claims <- log(months$claims)
# 1.3.2 a)

# 2. You work for a small insurance company with 100 clients. In July 2023, you have recorded 8 claims. Your boss thinks that
# the number of claims is very high for the size of the company and asks you to look into whether this could be due to
# fraudulent claims.  (10 points)

# a. What hypothesis test could you be using to answer this question? Explain the null hypothesis and the process you would
# go through.  So we want to think about what our average month is which should be just be the average of the 10,000
# simulated months.  The null hypothesis would be that the number of claims in July 2023 is not significantly different from
# this average.

mean_freq <- mean(months$claims)
sd_freq <- sd(months$claims)
critical_values <- c(mean_freq + 1.96 * sd_freq)

critical_df <- data.frame(xmin = round(critical_values[1], 0), xmax = 20, ymin = 0, ymax = 2000)

# Use Poisson test for count data
p_value <- pnorm(8, mean_freq, sd_freq, lower.tail = FALSE) # P(X >= 9) for one-tailed test if testing for higher claims

# Add back to baseplot
ggplot(data = as.data.frame(months), aes(x = claims)) +
  geom_rect(data = critical_df, aes(
    xmin = xmin, xmax = xmax, ymin = ymin,
    ymax = ymax
  ), inherit.aes = FALSE, alpha = 0.4, fill = "red") +
  geom_bar(fill = "darkgrey", color = "white") +
  labs(
    title = "Distribution of Claims in 10,000 Simulated Months",
    x = "Number of Claims", y = "Frequency"
  ) +
  geom_vline(
    xintercept = round(critical_values[1], 0), color = "red", linetype = "dashed",
    size = 2
  ) +
  theme_minimal()

# b. Calculate the critical values and the rejection region for your hypothesis test.  What is the p-value for your null
# hypothesis? (Remember that you can use your code and don’t need to solve this analytically!)  c. Do you reject the null
# hypothesis?  3. August 2023 has now closed, and 10 claims have been filed. Your boss is furious and is considering hiring
# private investigators to determine if any of the claims are fraudulent.  He asks you for your opinion. What tests do you
# run and what do you advise him? He lets you know that: (10 points) a. If you determine the claims are fraudulent, and the
# private investigator (who always uncovers the truth) determines they aren’t, you will be fired b. If you determine the
# claims are not fraudulent, and there are again 10 claims or more filed next month, you will lose your job then 4. Write a
# short paragraph explaining your methods and results for both questions to your boss in plain language (10 points)
