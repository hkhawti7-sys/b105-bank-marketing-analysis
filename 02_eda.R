# 02_eda.R
# Step 2: exploratory data analysis and descriptive statistics.

data <- read.csv("data/bank_clean.csv", stringsAsFactors = TRUE)
data$y <- factor(data$y, levels = c("no", "yes"))
data$month <- factor(data$month, levels = c("mar", "apr", "may", "jun", "jul",
                                            "aug", "sep", "oct", "nov", "dec"))

# ---- 1. Numbers for the numeric variables ----

summary(data[, c("age", "duration", "campaign", "previous",
                 "euribor3m", "emp.var.rate", "cons.conf.idx")])

sd(data$age)
sd(data$campaign)
sd(data$duration)

# campaign (number of calls) is skewed to the right: the mean is bigger
# than the median
mean(data$campaign)
median(data$campaign)

# ---- 2. The target variable ----

table(data$y)
round(prop.table(table(data$y)) * 100, 1)   # 11.3% yes

# ---- 3. Success rate for different groups (share of "yes") ----

round(prop.table(table(data$contact, data$y), 1), 3)
round(prop.table(table(data$poutcome, data$y), 1), 3)
round(prop.table(table(data$month, data$y), 1), 3)

# ---- 4. Mean of some numbers for "yes" and "no" ----

tapply(data$age, data$y, mean)
tapply(data$campaign, data$y, mean)
tapply(data$duration, data$y, mean)   # long calls end in "yes", see report
tapply(data$euribor3m, data$y, mean)

# ---- 5. Graphs ----
# Each graph is saved as a png file in the folder "figures".
# To only look at a graph in RStudio, run the plot lines without the
# png(...) line and the dev.off() line.


# how many clients said yes?
png("figures/eda_target.png", width = 800, height = 600, res = 120)
barplot(table(data$y),
        names.arg = c("no", "yes"),
        col = c("lightblue", "salmon"),
        main = "Did the client subscribe?",
        ylab = "Number of clients")
dev.off()

# number of calls: original and log
png("figures/eda_campaign_hist.png", width = 1200, height = 600, res = 120)
par(mfrow = c(1, 2))
hist(data$campaign, breaks = 50,
     main = "Calls per client",
     xlab = "Number of calls (campaign)", col = "lightblue")
hist(log(data$campaign), breaks = 30,
     main = "Log of calls per client",
     xlab = "Log of number of calls", col = "lightblue")
dev.off()

# success rate by month
rate_month <- tapply(data$y == "yes", data$month, mean)
png("figures/eda_rate_by_month.png", width = 1000, height = 600, res = 120)
barplot(rate_month * 100,
        col = "lightblue",
        main = "Success rate by month of the call",
        xlab = "Month", ylab = "Clients who said yes (%)")
dev.off()

# success rate by the economy: euribor 3 month rate
png("figures/eda_euribor_box.png", width = 900, height = 600, res = 120)
boxplot(euribor3m ~ y, data = data,
        names = c("no", "yes"),
        col = c("lightblue", "salmon"),
        main = "Euribor 3 month rate and subscription",
        xlab = "Subscribed", ylab = "Euribor 3 month rate")
dev.off()

# end of script
