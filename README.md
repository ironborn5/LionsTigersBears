# Lions, Tigers & Bears - Donor Segmentation Model

This repository contains an R-based donor segmentation and mail targeting tool developed as part of a Social Impact Consulting engagement for Lions, Tigers & Bears (LTB), an exotic animal sanctuary located in Alpine, California. The model uses regression analysis to identify the key variables that predict donor behavior, score each donor by their likelihood to give, and generate data-driven direct mail recommendations — enabling LTB to prioritize outreach toward the highest-probability donor segments and reduce wasted spend on low-probability contacts.

---

## Requirements

Before running the scripts, install the following:

- **R**: [cran.r-project.org](https://cran.r-project.org)
- **RStudio**: [posit.co/download/rstudio-desktop](https://posit.co/download/rstudio-desktop)
- **Git**: [git-scm.com/download/win](https://git-scm.com/download/win)

---

## Installation

**Step 1: Clone the repository**

Open terminal and run:
```
git clone https://github.com/yourusername/LionsTigersBears.git
```

**Step 2: Navigate to the folder**
```
cd LionsTigersBears
```

**Step 3: Open RStudio and install required packages**

In the RStudio console, run:
```r
install.packages(c("tidyverse", "readxl", "janitor", "ggthemes", 
                   "tseries", "psych", "corrplot", "broom", "writexl"))
```

**Step 4: Set your working directory**

In the RStudio console, run:
```r
setwd("C:/Users/YourName/Documents/LionsTigersBears")
```

**Step 5: Place your donor data file**

Make sure your Excel donor dataset is saved as:
```
LTB_Sample_Donor_Dataset.xlsx
```
in the `Downloads` folder, or update the file path in `01_data_prep.R` to match where your file lives.

---

## Running the Model

Run the scripts **in order** — each file builds on the previous one.

| Order | File | Description |
|---|---|---|
| 1 | `01_data_prep.R` | Loads and cleans the donor dataset |
| 2 | `02_linear_regression.R` | Predicts lifetime donation amount |
| 3 | `03_logistic_regression.R` | Predicts probability of donating |
| 4 | `04_donor_scoring.R` | Generates composite donor scores and tiers |
| 5 | `05_mail_decision.R` | Produces mail targeting recommendations |

---

## File Descriptions & Output Guide

### 01_data_prep.R — Data Cleaning & Preparation
Loads the raw donor Excel file and prepares it for analysis. Converts columns to the correct data types (numeric, factor), cleans column names, and produces a standardized dataframe used by all subsequent scripts.

**Key outputs:**
- A clean donor dataframe (`df`) with 50 donor records
- Confirmation message: `Data loaded successfully: 50 donors`
- Scatterplot matrix and correlation heatmap showing relationships between age, lifetime donation, average gift size, and number of gifts

**What the correlation matrix tells you:**
- `lifetime_donation` and `avg_gift_size` have a very strong positive correlation (0.91), meaning donors who give larger gifts tend to have higher lifetime totals
- `age` has a slight negative correlation with giving (-0.23), suggesting younger donors in this sample give somewhat more over time
- `number_of_gifts` has a moderate positive relationship with lifetime donation (0.31), meaning frequency of giving matters

---

### 02_linear_regression.R — Linear Regression (Lifetime Donation Amount)
Builds a linear regression model to identify which donor variables most influence the total dollar amount a donor gives over their lifetime.

**Model:** `lifetime_donation ~ age + acquisition_channel + number_of_gifts + subscription + sponsorship`

**Key outputs:**
- Regression summary table with coefficient estimates, standard errors, and p-values
- Residual distribution histogram and Jarque-Bera normality test
- Log-transformed model (`MODEL_LTB2`) for improved normality
- Boxplot of lifetime donation by acquisition channel
- Coefficient plot showing which variables drive donations up or down

**What the results tell you:**
- `number_of_gifts` is the strongest statistically significant predictor — each additional gift is associated with ~$249 more in lifetime donations
- `Referral` and `Mail-In` acquisition channels are associated with lower lifetime donations compared to the baseline (Event channel)
- The model explains ~28% of variation in lifetime donations (R-squared = 0.28), which is reasonable for a small sample of 50 donors
- The log-transformed model improves fit (R-squared = 0.38) and passes the normality test, making it more statistically reliable

---

### 03_logistic_regression.R — Logistic Regression (Probability of Donating)
Builds a logistic regression model to predict whether a donor will donate (yes/no) and assigns each donor a probability score between 0 and 1.

**Model:** `donated ~ age + acquisition_channel + number_of_gifts + subscription + sponsorship`

**Key outputs:**
- Predicted probability of donating for each donor (`prob_donate`)
- Donor classification: "Likely Donor" (probability >= 50%) or "Unlikely Donor"
- Confusion matrix showing model accuracy
- Boxplot of donation probability by acquisition channel
- Histogram of probability distribution across all donors

**What the results tell you:**
- With the current sample data, all 50 donors have a lifetime donation greater than $0, meaning the binary outcome has no variation — every donor has given. This causes the logistic model to classify everyone as "Unlikely Donor" at the 50% threshold, which is a data limitation rather than a model failure
- When real LTB donor data is loaded (including non-donors), this model will produce meaningful probability scores that differentiate active from lapsed or inactive donors
- The `Phone` acquisition channel shows the highest predicted donation probability, though this is based on a small sub-sample

---

### 04_donor_scoring.R — Composite Donor Score & Ask Amount
Combines the outputs of the linear and logistic models into a single composite score for each donor, then assigns each donor to a tier and calculates a suggested ask amount.

**Scoring formula:**
```
Donor Score = (60% x probability of donating) + (40% x normalized predicted amount) x 100
```

**Donor tiers:**
| Score | Tier |
|---|---|
| 75 - 100 | Premier |
| 50 - 74 | High |
| 25 - 49 | Medium |
| 0 - 24 | Low |

**Suggested ask:** 1.25x the donor's average gift size, rounded to the nearest $5

**Key outputs:**
- Donor score (0-100) for every donor
- Donor tier assignment (Low, Medium, High, Premier)
- Suggested ask amount per donor
- Ask bucket grouping ($25, $50, $100, $250, $500, $500+)
- Score distribution histogram by tier
- Boxplot of suggested ask amount by tier

**What the results tell you:**
- With the current sample data, 45 donors score in the Low tier and 5 in Medium, reflecting the logistic model limitation described above
- Once real non-donor data is included, scores will distribute more meaningfully across all four tiers
- The suggested ask amounts are individualized — rather than sending every donor the same appeal, LTB can tailor the dollar amount to each person's giving history

---

### 05_mail_decision.R — Mail Targeting & ROI Decision Engine
Uses each donor's expected value to decide whether sending them a direct mail piece is financially worthwhile, given a cost of $5 per mailer and a target return of $25.

**Decision logic:**
```
Expected Value = probability of donating x suggested ask amount
Expected Net   = expected value - $5 mail cost
Mail Priority  = Send if expected value > $5, Do Not Send otherwise
```

**Key outputs:**
- Mail priority flag for every donor (Send / Do Not Send)
- Expected value and expected net return per donor
- Full donor decision table exportable to Excel (`LTB_Mail_Decision_Report.xlsx`)
- Campaign summary: total donors to mail, total cost, projected return, projected net profit

**What the results tell you:**
- The break-even probability threshold is 20% — any donor with less than a 20% chance of giving does not justify the cost of a mailer
- This tool allows LTB to stop broadcasting to all 35,000 subscribers and instead target only those donors whose expected return exceeds the cost of outreach
- As LTB loads real donor data with historical non-donors, the mail decision engine will produce a prioritized send list that can directly reduce direct mail costs and improve overall campaign ROI

---

## Important Note on Sample Data

The current model is built on a sample dataset of 50 donors, all of whom have a recorded lifetime donation greater than $0. This means the logistic regression cannot differentiate donors from non-donors in this sample, which affects the scoring and mail decision outputs. **When LTB provides access to their full historical donor database — including lapsed donors and non-donors — all five scripts should be re-run from the top.** The model architecture is designed to handle this and will produce fully meaningful scores, tiers, and mail recommendations at that point.

---

## About

Developed by: Kailey Barnes, Bryan Leonor, Tammy Hong, Randy Sanchez, Aziz Alrashid, Nicole Arreaga
University of San Diego MBA | Social Impact Consulting | April 2026
Client: Lions, Tigers & Bears | Alpine, California
