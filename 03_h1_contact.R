# 03_h1_contact.R
# Hypothesis 1: is the share of clients who subscribe different for
# cellular and telephone contacts?
#
# H0: the success rate is the same for cellular and telephone contacts.
# H1: the success rates are different.
# alpha = 0.05
#
# Test: two-sample test for equal proportions (prop.test).
# This is the same as a chi-square test on a 2 x 2 table.

data <- read.csv("data/bank_clean.csv", stringsAsFactors = TRUE)
data$y <- factor(data$y, levels = c("no", "yes"))
data$month <- factor(data$month, levels = c("mar", "apr", "may", "jun", "jul",
                                            "aug", "sep", "oct", "nov", "dec"))

# ---- 1. Look at the groups ----

counts <- table(data$contact, data$y)
counts
round(prop.table(counts, 1), 4)    # success rate in each row

# ---- 2. Check the assumptions ----

# Assumption 1: the clients are independent. Each row is a different call
# to a different client, so this is fine (but see the report: calls in the
# same month are not completely independent).

# Assumption 2: the expected counts are big enough (at least 5).
chisq.test(counts)$expected

# ---- 3. Run the test ----

result <- prop.test(x = counts[, "yes"], n = rowSums(counts))
result

# Effect size: odds ratio with a confidence interval.
# We put "yes" first, so that we get the odds of "yes" for
# cellular divided by telephone.
fisher_result <- fisher.test(counts[, c("yes", "no")])
fisher_result$estimate      # about 3.1
fisher_result$conf.int

# Cramer's phi (0.1 small, 0.3 medium, 0.5 large)
sqrt(chisq.test(counts, correct = FALSE)$statistic / sum(counts))

# ---- 4. Is the result caused by something else? Time and economy ----

# Cellular contacts were used more in some months than in others.
round(prop.table(table(data$contact, data$month), 2), 2)

# Success rate for each month and contact type
round(tapply(data$y == "yes", list(data$contact, data$month), mean), 3)

# The euribor 3 month rate shows the state of the economy and the time.
# Telephone calls were made at higher rates (earlier in the period).
tapply(data$euribor3m, data$contact, mean)

# Hypothesis 4 controls for month and economy in a logistic regression.

# ---- 5. Graphs ----

rates <- counts[, "yes"] / rowSums(counts)
rates

png("figures/h1_rates.png", width = 900, height = 600, res = 120)
barplot(rates * 100,
        col = c("lightblue", "salmon"),
        ylim = c(0, 20),
        main = "Success rate by contact type",
        ylab = "Clients who said yes (%)")
dev.off()

# share of telephone contacts in each month
png("figures/h1_contact_by_month.png", width = 1000, height = 600, res = 120)
share_tel <- prop.table(table(data$month, data$contact), 1)[, "telephone"]
barplot(share_tel * 100,
        col = "lightblue",
        main = "Share of telephone contacts by month",
        xlab = "Month", ylab = "Telephone contacts (%)")
dev.off()

# end of script
