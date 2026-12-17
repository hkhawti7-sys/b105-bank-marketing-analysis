# 05_h3_job.R
# Hypothesis 3: does the success rate depend on the job of the client?
#
# H0: job and subscription are independent (same success rate in all jobs).
# H1: job and subscription are not independent.
# alpha = 0.05
#
# Test: chi-square test of independence (12 jobs x 2 answers).

data <- read.csv("data/bank_clean.csv", stringsAsFactors = TRUE)
data$y <- factor(data$y, levels = c("no", "yes"))

# ---- 1. Look at the groups ----

counts <- table(data$job, data$y)
counts
rates <- counts[, "yes"] / rowSums(counts)
round(sort(rates, decreasing = TRUE), 3)

# ---- 2. Check the assumptions ----

# Assumption 1: independent observations (each row is a different client).
# Assumption 2: all expected counts are at least 5.
test <- chisq.test(counts)
min(test$expected)

# ---- 3. Run the test ----

test

# Effect size: Cramer's V (0.1 small, 0.3 medium, 0.5 large)
cramers_v <- sqrt(test$statistic / (sum(counts) * (min(dim(counts)) - 1)))
cramers_v

# ---- 4. Which jobs are different? Standardised residuals ----
# A value above +3 or below -3 means that this job has clearly more
# (or fewer) "yes" answers than we expect if the job did not matter.

round(test$stdres[, "yes"], 1)

# ---- 5. Graph: success rate of each job ----

png("figures/h3_rate_by_job.png", width = 1000, height = 700, res = 120)
par(mar = c(5, 9, 4, 2))
barplot(sort(rates) * 100,
        horiz = TRUE, las = 1,
        col = "lightblue",
        main = "Success rate by job",
        xlab = "Clients who said yes (%)")
abline(v = mean(data$y == "yes") * 100, lty = 2)
dev.off()

# end of script
