# 06_h4_logistic.R
# Hypothesis 4: does the contact type still matter when we control for the
# other variables (client, call, previous campaign and economy)?
#
# We use logistic regression: it predicts the chance that a client says yes.
#
# H0: the coefficient of "contact = telephone" is 0 (no effect, when all
#     other variables stay the same).
# H1: the coefficient is not 0.
# alpha = 0.05
#
# The call duration is NOT used. It is only known after the call, and a
# call that ends in "yes" is longer. A model with duration would look good
# but could not be used before the call.

library(car)    # for vif(). Install once with install.packages("car")

data <- read.csv("data/bank_clean.csv", stringsAsFactors = TRUE)
data$y <- factor(data$y, levels = c("no", "yes"))
data$month <- factor(data$month, levels = c("mar", "apr", "may", "jun", "jul",
                                            "aug", "sep", "oct", "nov", "dec"))

# ---- 1. How does the effect of contact change when we add variables? ----

# contact alone (the same result as in hypothesis 1)
m1 <- glm(y ~ contact, data = data, family = binomial)
# contact and month
m2 <- glm(y ~ contact + month, data = data, family = binomial)
# contact and the euribor 3 month rate
m3 <- glm(y ~ contact + euribor3m, data = data, family = binomial)

# odds ratio of cellular compared with telephone (the sign is turned around)
exp(-coef(m1)["contacttelephone"])
exp(-coef(m2)["contacttelephone"])
exp(-coef(m3)["contacttelephone"])

# ---- 2. Split the data: 80% to build the model, 20% to test it ----

set.seed(123)
train_rows <- sample(nrow(data), round(0.8 * nrow(data)))
train <- data[train_rows, ]
test <- data[-train_rows, ]

nrow(train)   # 32941
nrow(test)    # 8235

# only 11.3% of the clients say yes, in both parts
round(prop.table(table(train$y)), 3)
round(prop.table(table(test$y)), 3)

# a model that always says "no" is right this often (the baseline)
mean(test$y == "no")

# ---- 3. Two models. Which one is better? ----

# Model 1: client, call and previous campaign variables and ALL 5 economy
# variables
model_1 <- glm(y ~ age + job + marital + education + default + housing +
                 contact + month + day_of_week + campaign + previous +
                 poutcome + emp.var.rate + cons.price.idx + cons.conf.idx +
                 euribor3m + nr.employed,
               data = train, family = binomial)

# The 5 economy variables are very similar to each other (multicollinearity).
# Look at the last column (GVIF^(1/(2*Df))): above about 2.2 is a problem.
vif(model_1)

# Model 2: only one economy variable (euribor3m)
model_2 <- glm(y ~ age + job + marital + education + default + housing +
                 contact + month + day_of_week + campaign + previous +
                 poutcome + euribor3m,
               data = train, family = binomial)
vif(model_2)

# Compare the models on the test data
prob_1 <- predict(model_1, test, type = "response")
prob_2 <- predict(model_2, test, type = "response")

AIC(model_1, model_2)

# AUC = the chance that a random "yes" client gets a higher score than a
# random "no" client (0.5 = guessing, 1 = perfect).
n_yes <- sum(test$y == "yes")
n_no <- sum(test$y == "no")

rank_1 <- rank(prob_1)
auc_1 <- (sum(rank_1[test$y == "yes"]) - n_yes * (n_yes + 1) / 2) / (n_yes * n_no)
auc_1

rank_2 <- rank(prob_2)
auc_2 <- (sum(rank_2[test$y == "yes"]) - n_yes * (n_yes + 1) / 2) / (n_yes * n_no)
auc_2

# Model 2 is almost as good as model 1, and it has no multicollinearity
# problem. We use model 2.

# ---- 4. Test the hypothesis (model 2 on all the data) ----

final_model <- glm(y ~ age + job + marital + education + default + housing +
                     contact + month + day_of_week + campaign + previous +
                     poutcome + euribor3m,
                   data = data, family = binomial)
summary(final_model)

# The line "contacttelephone" is the test of H0 for hypothesis 4.
# Likelihood ratio test: does contact improve the model?
model_without_contact <- update(final_model, . ~ . - contact)
anova(model_without_contact, final_model, test = "Chisq")

# Odds ratios with 95% confidence intervals
odds <- exp(cbind(OR = coef(final_model), confint.default(final_model)))
round(odds[c("contacttelephone", "poutcomesuccess", "campaign",
             "euribor3m", "previous"), ], 3)

# For "cellular compared with telephone" we turn the odds ratio around
1 / odds["contacttelephone", ]

# Pseudo R-squared (McFadden)
1 - final_model$deviance / final_model$null.deviance

# ---- 5. Performance on the test data (model 2) ----

# Threshold 0.5: "yes" when the chance is above 50%
predicted_05 <- factor(ifelse(prob_2 > 0.5, "yes", "no"), levels = c("no", "yes"))
cm_05 <- table(Predicted = predicted_05, Actual = test$y)
cm_05

TP <- cm_05["yes", "yes"]
FP <- cm_05["yes", "no"]
FN <- cm_05["no", "yes"]
TN <- cm_05["no", "no"]
(TP + TN) / sum(cm_05)   # accuracy
TP / (TP + FP)           # precision
TP / (TP + FN)           # recall
2 * TP / (2 * TP + FP + FN)   # F1 score

# Only 11% say yes, so 0.5 is too high: we find too few of them.
# Threshold 0.2: "yes" when the chance is above 20%
predicted_02 <- factor(ifelse(prob_2 > 0.2, "yes", "no"), levels = c("no", "yes"))
cm_02 <- table(Predicted = predicted_02, Actual = test$y)
cm_02

TP <- cm_02["yes", "yes"]
FP <- cm_02["yes", "no"]
FN <- cm_02["no", "yes"]
TN <- cm_02["no", "no"]
(TP + TN) / sum(cm_02)   # accuracy
TP / (TP + FP)           # precision
TP / (TP + FN)           # recall
2 * TP / (2 * TP + FP + FN)   # F1 score

# ROC curve: sort the clients from the highest to the lowest score, then
# count how many "yes" (true positives) and "no" (false positives) we have
# found so far.
ordered_y <- test$y[order(prob_2, decreasing = TRUE)]
true_positive_rate <- cumsum(ordered_y == "yes") / n_yes
false_positive_rate <- cumsum(ordered_y == "no") / n_no

png("figures/h4_roc.png", width = 800, height = 800, res = 120)
plot(false_positive_rate, true_positive_rate, type = "l", lwd = 2, col = "blue",
     main = "ROC curve (test data)",
     xlab = "False positive rate", ylab = "True positive rate")
abline(0, 1, lty = 2)
text(0.7, 0.2, paste("AUC =", round(auc_2, 3)))
dev.off()

# ---- 6. What does it mean for the bank? The 20% best clients ----
# We sort the clients by their chance of "yes" and call only the top 20%.

ordered_test <- test[order(prob_2, decreasing = TRUE), ]
top_20 <- ordered_test[1:round(0.2 * nrow(ordered_test)), ]

mean(top_20$y == "yes")                        # success rate in the top 20%
sum(top_20$y == "yes") / sum(test$y == "yes")  # share of all "yes" we find

# end of script
