#######################################
## 05_mail_decision.R                 ##
## Mail-in ROI decision engine        ##
## Cost: $5/mail | Target return: $25 ##
#######################################

source("01_data_prep.R")
source("02_linear_regression.R")
source("03_logistic_regression.R")
source("04_donor_scoring.R")

# install.packages("writexl")
library(writexl)

# ── PARAMETERS (adjust anytime) ──────────────────────────────
COST_PER_MAIL  <- 5     # cost to send one mailer ($)
TARGET_RETURN  <- 25    # desired return per mailer ($)
BREAKEVEN_PROB <- COST_PER_MAIL / TARGET_RETURN  # 20% threshold

cat("Break-even probability:", scales::percent(BREAKEVEN_PROB), "\n")

# ── EXPECTED VALUE ───────────────────────────────────────────
# Expected Value = probability of donating x suggested ask
df$expected_value <- df$prob_donate * df$suggested_ask
df$expected_net   <- df$expected_value - COST_PER_MAIL

# ── MAIL DECISION ────────────────────────────────────────────
df$mail_priority <- case_when(
  df$prob_donate >= 0.50 & df$expected_net >= 20 ~ "Priority Send",
  df$prob_donate >= BREAKEVEN_PROB & df$expected_net >= 0 ~ "Send",
  TRUE ~ "Do Not Send"
)

# ── SUMMARY TABLE ────────────────────────────────────────────
mail_summary <- df %>%
  group_by(mail_priority) %>%
  summarise(
    count             = n(),
    avg_prob          = scales::percent(mean(prob_donate), accuracy = 1),
    avg_suggested_ask = scales::dollar(mean(suggested_ask)),
    avg_expected_net  = scales::dollar(mean(expected_net)),
    total_mail_cost   = scales::dollar(n() * COST_PER_MAIL),
    projected_return  = scales::dollar(sum(expected_value))
  ) %>%
  arrange(desc(count))

View(mail_summary)

# ── FULL DONOR DECISION TABLE ────────────────────────────────
mail_decisions <- df %>%
  select(donor_score, donor_tier, mail_priority,
         prob_donate, suggested_ask,
         expected_value, expected_net,
         acquisition_channel, subscription, sponsorship) %>%
  arrange(desc(expected_net)) %>%
  mutate(
    prob_donate    = scales::percent(prob_donate, accuracy = 1),
    suggested_ask  = scales::dollar(suggested_ask),
    expected_value = scales::dollar(expected_value),
    expected_net   = scales::dollar(expected_net)
  )

View(mail_decisions)

# ── VISUALIZATIONS ───────────────────────────────────────────
# Count of donors by mail decision
ggplot(df, aes(x = mail_priority, fill = mail_priority)) +
  geom_bar(alpha = 0.85) +
  geom_text(stat = "count", aes(label = ..count..),
            vjust = -0.5, size = 4) +
  theme_tufte() +
  scale_fill_manual(values = c(
    "Priority Send" = "#1B2A4A",
    "Send"          = "#2E5FA3",
    "Do Not Send"   = "#BFCAE0"
  )) +
  ggtitle("Mail Decision Distribution — Lions, Tigers & Bears") +
  xlab("") +
  ylab("Number of Donors") +
  theme(legend.position = "none",
        plot.title = element_text(size = 13, face = "bold"))

# Expected net return for send candidates only
df %>%
  filter(mail_priority != "Do Not Send") %>%
  ggplot(aes(x = expected_net, fill = mail_priority)) +
  geom_histogram(bins = 25, alpha = 0.85, color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  theme_tufte() +
  scale_fill_manual(values = c(
    "Priority Send" = "#1B2A4A",
    "Send"          = "#2E5FA3"
  )) +
  scale_x_continuous(labels = scales::dollar) +
  ggtitle("Expected Net Return for Mail Candidates") +
  xlab("Expected Net Return ($)") +
  ylab("Number of Donors") +
  labs(fill = "", caption = "Red line = break-even point") +
  theme(plot.title   = element_text(size = 13, face = "bold"),
        plot.caption = element_text(color = "gray50", size = 8))

# ── EXPORT TO EXCEL ──────────────────────────────────────────
write_xlsx(
  list(
    "Mail Decisions" = mail_decisions,
    "Summary"        = mail_summary
  ),
  path = "LTB_Mail_Decision_Report.xlsx"
)

# ── CONSOLE SUMMARY ──────────────────────────────────────────
total_send      <- sum(df$mail_priority != "Do Not Send")
total_cost      <- total_send * COST_PER_MAIL
projected_rev   <- sum(df$expected_value[df$mail_priority != "Do Not Send"])
projected_profit <- projected_rev - total_cost

cat("\n── MAIL CAMPAIGN SUMMARY ──────────────────\n")
cat("Total donors to mail:  ", total_send, "\n")
cat("Total mail cost:       ", scales::dollar(total_cost), "\n")
cat("Projected return:      ", scales::dollar(projected_rev), "\n")
cat("Projected net profit:  ", scales::dollar(projected_profit), "\n")
cat("Report saved to: LTB_Mail_Decision_Report.xlsx\n")

