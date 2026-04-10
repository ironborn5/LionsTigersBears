#######################################
## 03_logistic_regression.R           ##
## Probability of donating model      ##
#######################################

source("01_data_prep.R")

# ── CREATE BINARY OUTCOME ────────────────────────────────────
# 1 = has donated, 0 = has not donated
df$donated <- as.factor(ifelse(df$lifetime_donation > 0, 1, 0))

# ── BUILD LOGISTIC MODEL ─────────────────────────────────────
MODEL_LOGIT <- glm(donated ~ age + acquisition_channel +
                     number_of_gifts + subscription + sponsorship,
                   data = df, family = binomial)

summary(MODEL_LOGIT)

# ── PREDICTED PROBABILITIES ──────────────────────────────────
# Each donor gets a score between 0 and 1
df$prob_donate <- predict(MODEL_LOGIT, type = "response")

# ── CLASSIFY DONORS ──────────────────────────────────────────
df$predicted_donor <- ifelse(df$prob_donate >= 0.5, "Likely Donor", "Unlikely Donor")

# ── MODEL ACCURACY ───────────────────────────────────────────
# Confusion matrix
conf_matrix <- table(Predicted = df$predicted_donor, Actual = df$donated)
print(conf_matrix)

# Overall accuracy
accuracy <- mean(df$predicted_donor == ifelse(df$donated == 1, "Likely Donor", "Unlikely Donor"))
cat("Model Accuracy:", scales::percent(accuracy, accuracy = 0.1), "\n")

# ── VISUALIZATIONS ───────────────────────────────────────────
# Probability of donating by acquisition channel
ggplot(df, aes(x = acquisition_channel, y = prob_donate, fill = acquisition_channel)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.4, size = 1.2) +
  theme_tufte() +
  ggtitle("Predicted Donation Probability by Acquisition Channel") +
  xlab("Acquisition Channel") +
  ylab("Probability of Donating") +
  scale_y_continuous(labels = scales::percent) +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

# Probability distribution by predicted class
ggplot(df, aes(x = prob_donate, fill = predicted_donor)) +
  geom_histogram(bins = 30, alpha = 0.85, color = "white") +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "red") +
  theme_tufte() +
  scale_fill_manual(values = c("Likely Donor" = "#1B2A4A", "Unlikely Donor" = "#BFCAE0")) +
  scale_x_continuous(labels = scales::percent) +
  ggtitle("Distribution of Donation Probability") +
  xlab("Probability of Donating") +
  ylab("Number of Donors") +
  labs(fill = "", caption = "Red line = 50% classification threshold") +
  theme(plot.title   = element_text(size = 13, face = "bold"),
        plot.caption = element_text(color = "gray50", size = 8))

cat("Logistic regression complete\n")
cat("Likely donors:", sum(df$predicted_donor == "Likely Donor"), "\n")
cat("Unlikely donors:", sum(df$predicted_donor == "Unlikely Donor"), "\n")
