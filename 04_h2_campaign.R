# 04_h2_campaign.R
# Hypothesis 2: do clients who subscribe get a different number of calls
# than clients who do not subscribe?
#
# H0: the mean (log) number of calls is the same for "yes" and "no".
# H1: the mean (log) number of calls is different.
# alpha = 0.05
#
# Test: Welch two sample t-test on log(campaign).
# Backup test: Wilcoxon rank sum test.

data <- read.csv("data/bank_clean.csv", stringsAsFactors = TRUE)
data$y <- factor(data$y, levels = c("no", "yes"))

# ---- 1. Look at the groups ----

table(data$y)
tapply(data$campaign, data$y, mean)
tapply(data$campaign, data$y, median)
tapply(data$campaign, data$y, sd)

# ---- 2. Sampling for the normality check ----
# shapiro.test() accepts at most 5000 values, so we only use it on a
# random sample of 1000 clients from each group.
# The test itself (step 4) uses ALL clients.

set.seed(123)
rows_no <- sample(which(data$y == "no"), 1000)
rows_yes <- sample(which(data$y == "yes"), 1000)
sample_data <- data[c(rows_no, rows_yes), ]
table(sample_data$y)

# ---- 3. Check the assumptions ----

# Assumption 1: normality
shapiro.test(sample_data$campaign[sample_data$y == "no"])
shapiro.test(sample_data$campaign[sample_data$y == "yes"])
shapiro.test(log(sample_data$campaign[sample_data$y == "no"]))
shapiro.test(log(sample_data$campaign[sample_data$y == "yes"]))
# p is tiny also after the log. The number of calls is a whole number
# (1, 2, 3, ...), so it can never be perfectly normal.
# The groups are big (4,639 and 36,537), so the central limit theorem
# makes the t-test reliable. We also run a test without this assumption.

png("figures/h2_qqplots.png", width = 1200, height = 600, res = 120)
par(mfrow = c(1, 2))
qqnorm(sample_data$campaign, main = "Q-Q plot: number of calls")
qqline(sample_data$campaign)
qqnorm(log(sample_data$campaign), main = "Q-Q plot: log of number of calls")
qqline(log(sample_data$campaign))
dev.off()

# Assumption 2: equal variances
var.test(log(campaign) ~ y, data = data)
# p is very small, so the variances are not equal: we use the Welch test.

# Assumption 3: independence. Each row is a different client.

# ---- 4. Run the test on all clients ----

result <- t.test(log(campaign) ~ y, data = data, var.equal = FALSE)
result

# ratio of the typical number of calls: "no" divided by "yes"
exp(result$estimate[1] - result$estimate[2])
exp(result$conf.int)

# Effect size: Cohen's d = difference of the means / pooled standard deviation
m <- tapply(log(data$campaign), data$y, mean)
s <- tapply(log(data$campaign), data$y, sd)
n <- table(data$y)
pooled_sd <- sqrt(((n[1] - 1) * s[1]^2 + (n[2] - 1) * s[2]^2) / (n[1] + n[2] - 2))
(m[1] - m[2]) / pooled_sd

# ---- 5. Backup test ----

wilcox.test(campaign ~ y, data = data)

# ---- 6. Success rate for each number of calls ----

# 10 or more calls are put together in one group
calls <- pmin(data$campaign, 10)
table(calls)
rate_calls <- tapply(data$y == "yes", calls, mean)
round(rate_calls, 3)

png("figures/h2_rate_by_calls.png", width = 1000, height = 600, res = 120)
barplot(rate_calls * 100,
        col = "lightblue",
        main = "Success rate by number of calls (10 = 10 or more)",
        xlab = "Number of calls to the client",
        ylab = "Clients who said yes (%)")
dev.off()

png("figures/h2_boxplot_log_calls.png", width = 900, height = 600, res = 120)
boxplot(log(campaign) ~ y, data = data,
        names = c("no", "yes"),
        col = c("lightblue", "salmon"),
        main = "Log of the number of calls",
        xlab = "Subscribed", ylab = "Log of number of calls")
dev.off()

# end of script
