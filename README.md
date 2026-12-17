# B105 Applied Statistical Modeling: Bank Marketing Analysis

Author: Hamza Khawti, GISMA University of Applied Sciences, December 2026

## Project description
A Portuguese bank called its clients by phone to sell a term deposit. This project uses the real data of these
campaigns to find out which factors are linked to a successful call (the client says "yes").
Four hypotheses are tested in R. The code uses base R and two packages: `car` and `pROC`.

## Data
- File: `data/bank-additional-full.csv` (41,188 calls, 21 columns, separator ";").
- Source: UCI Machine Learning Repository, "Bank Marketing" (ID 222), https://archive.ics.uci.edu/dataset/222/bank+marketing
- Citation: Moro, S., Cortez, P. and Rita, P. (2014) A Data-Driven Approach to Predict the Success of Bank Telemarketing.
  Decision Support Systems, 62, 22-31. doi:10.1016/j.dss.2014.03.001
- The data are real calls made between May 2008 and November 2010. Five economic indicators from Banco de Portugal are included.
- Column descriptions: `data/bank-additional-names.txt`.

## Hypotheses
| No. | Question | Test |
|-----|----------|------|
| H1 | Does the contact type (cellular or telephone) change the success rate? | Two-proportion test (chi-square), odds ratio |
| H2 | Do subscribers get a different number of calls than non-subscribers? | Welch t-test on log(calls), Wilcoxon test |
| H3 | Does the job of the client change the success rate? | Chi-square test of independence, Cramer's V |
| H4 | Does the contact type still matter after controlling for the other variables? | Logistic regression, likelihood ratio test, confusion matrix, ROC and AUC |

## Main results
- H1: cellular 14.74% vs telephone 5.23% success; chi-square = 862.08, p < 0.001; odds ratio 3.13.
- H2: non-subscribers received more calls (ratio 1.165, 95% CI 1.144-1.187; t = 16.22; Cohen's d = 0.22).
- H3: success rates differ strongly by job (chi-square = 961.74, df = 11; Cramer's V = 0.153).
- H4: after control, the odds ratio of cellular vs telephone is 1.19 (95% CI 1.07-1.32; LR chi-square = 11.37, p = 0.00075). Test AUC = 0.779.

## Folder structure
```
data/      bank-additional-full.csv, bank-additional-names.txt  (bank_clean.csv is created by script 01)
figures/   graphs saved by the scripts (PNG)
output/    console output of each script
01_load_and_clean.R   loading, checks, cleaning
02_eda.R              descriptive statistics and graphs
03_h1_contact.R       hypothesis 1
04_h2_campaign.R      hypothesis 2
05_h3_job.R           hypothesis 3
06_h4_logistic.R      hypothesis 4
```

## How to run
1. Install R and RStudio. Install the packages once: `install.packages(c("car", "pROC"))`.
2. Set the working directory to the project folder: `setwd("path/to/b105-bank-marketing-analysis")`.
3. Run the scripts in order, 01 first (it creates `data/bank_clean.csv`), then 02 to 06.
4. The graphs are saved with `png()` and `dev.off()`. To see a graph in RStudio, run the plot lines without these two lines.
- Tested with R 4.3.3. A random seed (`set.seed(123)`) is used, so the sample and the train/test split are repeatable.

## Main design decisions
- All 41,176 rows (after removing 12 exact duplicates) are used for the tests, because the sample is large. A random sample of 1,000 per group is used only for the Shapiro-Wilk test (limit of 5,000 values).
- "unknown" is kept as its own category. Deleting these rows would remove 26% of the data.
- `duration` is not used in the prediction model: it is known only after the call (data leakage).
- `loan` is dropped (same 990 unknown values as `housing`); `default` is recoded to known/unknown (only 3 "yes"); `pdays` is not used (96% have the code 999).
- Model 2 (with euribor3m only) is chosen over model 1 (all 5 economy variables) because the economy variables are strongly correlated (VIF above 8).

## Limitations
Observational data from 2008-2010 (financial crisis); only 11.3% successes; the contact type is not randomly assigned.
