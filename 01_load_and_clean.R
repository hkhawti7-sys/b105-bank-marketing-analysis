# 01_load_and_clean.R
# Step 1: load the data, check it, clean it.
# Run this script first. The other scripts need the file it creates.
#
# How to run: set the working directory to this folder
# (RStudio: Session > Set Working Directory > To Source File Location)
# and run the lines one by one with the Run button.

# ---- 1. Load the data ----

# The file uses ";" between the columns
data <- read.csv("data/bank-additional-full.csv", sep = ";", stringsAsFactors = TRUE)

head(data)
str(data)
nrow(data)   # 41188
ncol(data)   # 21

# ---- 2. Check for missing values ----

sum(is.na(data))   # 0

# In this data, missing values are written as the word "unknown".
sum(data$job == "unknown")
sum(data$marital == "unknown")
sum(data$education == "unknown")
sum(data$default == "unknown")
sum(data$housing == "unknown")
sum(data$loan == "unknown")

# How many clients have at least one "unknown"?
any_unknown <- data$job == "unknown" | data$marital == "unknown" |
  data$education == "unknown" | data$default == "unknown" |
  data$housing == "unknown" | data$loan == "unknown"
sum(any_unknown)
mean(any_unknown)

# If we deleted all these rows, we would lose about a quarter of the data.
# So we keep "unknown" as its own category. It can also carry information
# (for example, clients who do not answer a question).

# ---- 3. Check for duplicate rows ----

sum(duplicated(data))   # 12
# The 12 rows are identical in all 21 columns (also the call duration in
# seconds). They look like double entries, so we remove them.
data <- data[!duplicated(data), ]
nrow(data)   # 41176

# ---- 4. Check the numbers for impossible values ----

summary(data$age)        # 17 to 98, possible
summary(data$campaign)   # 1 to 56 calls, high but possible
sum(data$duration == 0)  # 4 calls of 0 seconds, we keep them
sum(data$pdays == 999)   # 999 means "not contacted before", not a real number

# We keep the extreme values. They are real clients and calls.

# ---- 5. Prepare the variables ----

# "no" first, so that "yes" is the event we model
data$y <- factor(data$y, levels = c("no", "yes"))

# "default = yes" has only 3 clients, which is too few for a model.
# We only keep: is the answer known or unknown?
table(data$default)
data$default <- factor(ifelse(data$default == "unknown", "unknown", "known"))

# "loan" and "housing" both have 990 unknown values (see step 2). They are
# the same clients, so we only use "housing" in the model.
table(data$loan, data$housing)

# Put the months in the right order
data$month <- factor(data$month,
                     levels = c("mar", "apr", "may", "jun", "jul",
                                "aug", "sep", "oct", "nov", "dec"))

table(data$y)
round(prop.table(table(data$y)), 4)   # only 11.3% say yes

# ---- 6. Save the clean data ----

write.csv(data, "data/bank_clean.csv", row.names = FALSE)

# end of script
