#######################################
## 04_donor_scoring.R                 ##
## Composite donor score + ask amount ##
#######################################
setwd("C:/Users/btleo/Documents/LionsTigersBears")
source("01_data_prep.R")
source("02_linear_regression.R")
source("03_logistic_regression.R")

# ── COMPOSITE SCORE ──────────────────────────────────────────
# Weighted: 60% probability of giving + 40% predicted amount (normalized)

# Predicted dollar amount from linear model (floor at $0)
df$predicted_amount <- predict(MODEL_LTB, newdata = df)
df$predicted_amount <- pmax(df$predicted_amount, 0)

# Normalize predicted amount to 0-1 scale
df$amount_score <- (df$predicted_amount - min(df$predicted_amount)) /
                   (max(df$predicted_amount) - min(df$predicted_amount))

# Final donor score (0-100)
df$donor_score <- round((0.6 * df$prob_donate + 0.4 * df$amount_score) * 100, 1)

# ── DONOR TIERS ──────────────────────────────────────────────
df$donor_tier <- cut(df$donor_score,
                     breaks = c(0, 25, 50, 75, 100),
                     labels = c("Low", "Medium", "High", "Premier"),
                     include.lowest = TRUE)

# ── SUGGESTED ASK AMOUNT ─────────────────────────────────────
# Ask 1.25x their average gift, rounded to nearest $5
df$suggested_ask <- round(df$avg_gift_size * 1.25 / 5) * 5

# ── ASK BUCKETS ──────────────────────────────────────────────
df$ask_bucket <- cut(df$suggested_ask,
                     breaks = c(0, 25, 50, 100, 250, 500, Inf),
                     labels = c("$25", "$50", "$100", "$250", "$500", "$500+"),
                     include.lowest = TRUE)

# ── SUMMARY TABLE ────────────────────────────────────────────
donor_summary <- df %>%
  select(donor_score, donor_tier, prob_donate,
         avg_gift_size, suggested_ask, ask_bucket,
         acquisition_channel, subscription, sponsorship) %>%
  arrange(desc(donor_score)) %>%
  mutate(
    prob_donate   = scales::percent(prob_donate, accuracy = 1),
    avg_gift_size = scales::dollar(avg_gift_size),
    suggested_ask = scales::dollar(suggested_ask)
  )

View(donor_summary)

# ── VISUALIZATIONS ───────────────────────────────────────────
# Score distribution by tier
ggplot(df, aes(x = donor_score, fill = donor_tier)) +
  geom_histogram(bins = 30, alpha = 0.85, color = "white") +
  theme_tufte() +
  scale_fill_manual(values = c("Low"    = "#BFCAE0", "Medium" = "#7A9CC2",
                               "High"   = "#2E5FA3", "Premier" = "#1B2A4A")) +
  ggtitle("Donor Score Distribution at Lions, Tigers & Bears") +
  xlab("Donor Score (0-100)") +
  ylab("Number of Donors") +
  labs(fill = "Tier", caption = "Score: 60% likelihood to give + 40% predicted amount") +
  theme(plot.title   = element_text(size = 13, face = "bold"),
        plot.caption = element_text(color = "gray50", size = 8))

# Suggested ask by tier
ggplot(df, aes(x = donor_tier, y = suggested_ask, fill = donor_tier)) +
  geom_boxplot(alpha = 0.85) +
  theme_tufte() +
  scale_fill_manual(values = c("Low"    = "#BFCAE0", "Medium" = "#7A9CC2",
                               "High"   = "#2E5FA3", "Premier" = "#1B2A4A")) +
  scale_y_continuous(labels = scales::dollar) +
  ggtitle("Suggested Ask Amount by Donor Tier") +
  xlab("Donor Tier") +
  ylab("Suggested Ask ($)") +
  theme(legend.position = "none",
        plot.title = element_text(size = 13, face = "bold"))

cat("Donor scoring complete\n")
cat("Premier donors:", sum(df$donor_tier == "Premier", na.rm = TRUE), "\n")
cat("High donors:   ", sum(df$donor_tier == "High", na.rm = TRUE), "\n")
cat("Medium donors: ", sum(df$donor_tier == "Medium", na.rm = TRUE), "\n")
cat("Low donors:    ", sum(df$donor_tier == "Low", na.rm = TRUE), "\n")
