#######################################
## 01_data_prep.R                     ##
## Load and clean donor data          ##
#######################################

# Install packages if needed
# install.packages("readxl")
# install.packages("janitor")
install.packages("psych")
install.packages("corrplot")

library(tidyverse)
library(readxl)
library(janitor)
library(ggthemes)
library(tseries)

# Set working directory to where your Excel file lives
setwd("C:/Users/btleo/Downloads")

# Load data (skip=1 because row 1 is not the header)
df <- read_excel("LTB_Sample_Donor_Dataset.xlsx", sheet = "Donor Data", skip = 1)

# Clean column names
df <- clean_names(df)

# Convert variables to correct types
df$age               <- as.numeric(df$age)
df$lifetime_donation <- as.numeric(df$lifetime_donation)
df$avg_gift_size     <- as.numeric(df$avg_gift_size)
df$number_of_gifts   <- as.numeric(df$number_of_gifts)
df$acquisition_channel <- as.factor(df$acquisition_channel)
df$subscription      <- as.factor(df$subscription)
df$sponsorship       <- as.factor(df$sponsorship)

cat("Data loaded successfully:", nrow(df), "donors\n")
View(df)


# ── SCATTERPLOT MATRIX ──────────────────────────────────────────
pairs(df[, c("age","lifetime_donation","avg_gift_size","number_of_gifts")])

# ── CORRELATION MATRIX ──────────────────────────────────────────
cor(df[, c("age","lifetime_donation","avg_gift_size","number_of_gifts")], use = "complete.obs")

# ── ENHANCED: pairs with correlation coefficients ───────────────
library(psych)
pairs.panels(df[, c("age","lifetime_donation","avg_gift_size","number_of_gifts")],
             method  = "pearson",
             hist.col = "steelblue",
             density  = TRUE,
             ellipses = TRUE)

# ── ENHANCED: correlation heatmap ───────────────────────────────
library(corrplot)
corrMatrix <- cor(df[, c("age","lifetime_donation","avg_gift_size","number_of_gifts")], use = "complete.obs")
corrplot(corrMatrix, method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black")


git add .
git commit -m "your message"
git push origin main
