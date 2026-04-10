#######################################
## 02_linear_regression.R             ##
## Lifetime donation linear model     ##
#######################################

source("01_data_prep.R")

library(broom)

# ── BUILD MODEL ──────────────────────────────────────────────
# lifetime_donation = B0 + B1*age + B2*acquisition_channel + ...
MODEL_LTB <- lm(lifetime_donation ~ age + acquisition_channel +
                  number_of_gifts + subscription + sponsorship, df)

summary(MODEL_LTB)

# Pull individual elements
MODEL_LTB$coefficients   # beta estimates
MODEL_LTB$residuals      # residuals
MODEL_LTB$fitted.values  # predicted values

# ── RESIDUAL DIAGNOSTICS ─────────────────────────────────────
# Are the residuals normally distributed?
ggplot(data.frame(MODEL_LTB$residuals), aes(x = MODEL_LTB.residuals)) +
  geom_histogram(aes(y = ..density..)) +
  geom_density(col = "red") +
  geom_vline(aes(xintercept = 0)) +
  theme_void() +
  ggtitle("Residual Distribution - Linear Model")

# Jarque-Bera normality test
jarque.bera.test(MODEL_LTB$residuals)
# X-squared = 608.5, p < 2.2e-16 → residuals are NOT normal
# This means we should try a log transformation

# ── LOG TRANSFORMATION ───────────────────────────────────────
df$log_lifetime <- log(df$lifetime_donation)

MODEL_LTB2 <- lm(log_lifetime ~ age + acquisition_channel +
                   number_of_gifts + subscription + sponsorship, df)

summary(MODEL_LTB2)
jarque.bera.test(MODEL_LTB2$residuals)

# ── VISUALIZATIONS ───────────────────────────────────────────
# Boxplot: lifetime donation by acquisition channel
ggplot(df, aes(x = acquisition_channel, y = lifetime_donation, fill = acquisition_channel)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.5, color = "black", size = 1.5) +
  theme_tufte() +
  ggtitle("Lifetime Donation by Acquisition Channel") +
  xlab("Acquisition Channel") +
  ylab("Lifetime Donation ($)") +
  scale_y_continuous(labels = scales::dollar) +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))

# Coefficient plot: what drives donations?
model_coefs <- tidy(MODEL_LTB, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(significant = ifelse(p.value < 0.05, "Significant", "Not Significant"))

# Dot plot version
ggplot(model_coefs, aes(x = reorder(term, estimate), y = estimate, color = significant)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  coord_flip() +
  theme_tufte() +
  scale_color_manual(values = c("Significant" = "darkgreen", "Not Significant" = "gray60")) +
  ggtitle("Factors Affecting Lifetime Donations at LTB") +
  xlab("") +
  ylab("Effect on Lifetime Donation ($)") +
  labs(color = "")

# Bar chart version
ggplot(model_coefs, aes(x = reorder(term, estimate), y = estimate, fill = significant)) +
  geom_col(alpha = 0.85) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.3, color = "gray30") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  coord_flip() +
  theme_tufte() +
  scale_fill_manual(values = c("Significant" = "#1B2A4A", "Not Significant" = "#BFCAE0")) +
  ggtitle("What Drives Lifetime Donations at Lions, Tigers & Bears?") +
  xlab("") +
  ylab("Estimated Effect on Lifetime Donation ($)") +
  labs(fill = "", caption = "Dark bars = statistically significant at 95% confidence level") +
  theme(
    plot.title    = element_text(size = 13, face = "bold"),
    axis.text.y   = element_text(size = 10),
    legend.position = "bottom",
    plot.caption  = element_text(color = "gray50", size = 8)
  )

cat("Linear regression complete\n")
