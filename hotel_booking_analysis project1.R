# importing pakages
pkgs <- c("tidyverse", "janitor", "lubridate", "scales",
          "rpart", "rpart.plot", "randomForest", "pROC")
new <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new) > 0) install.packages(new)
invisible(lapply(pkgs, library, character.only = TRUE))

# CHANGE THIS PATH if your folder is different
setwd("C:/Users/USER/Downloads/archive (1)/hotel_project")
dir.create("plots", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)

theme_set(theme_minimal(base_size = 12))
save_plot <- function(p, name, w = 8, h = 5) {
  ggsave(file.path("plots", name), p, width = w, height = h, dpi = 300)
}

#  DATA CLEANING 
raw <- read.csv("hotel_bookings.csv", stringsAsFactors = FALSE)
cat("Raw data:", nrow(raw), "rows,", ncol(raw), "columns\n")

df <- raw %>% clean_names()

#  Missing values: "NULL" text -> NA, children NA -> 0
df <- df %>%
  mutate(children = replace_na(children, 0),
         across(c(agent, company, country), ~ na_if(.x, "NULL")))

missing_report <- df %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(everything(), names_to = "column", values_to = "missing") %>%
  filter(missing > 0) %>%
  arrange(desc(missing))
print(missing_report)

#  Remove duplicates, zero-guest bookings, invalid prices
n0 <- nrow(df)
df <- df %>% distinct()
n1 <- nrow(df)
df <- df %>% filter(adults + children + babies > 0)
n2 <- nrow(df)
df <- df %>% filter(adr >= 0, adr < 5000)
n3 <- nrow(df)
cat("Duplicates removed:", n0 - n1,
    "| Zero-guest removed:", n1 - n2,
    "| Invalid ADR removed:", n2 - n3,
    "| Final rows:", n3, "\n")

#  New columns
df <- df %>%
  mutate(
    arrival_month_num = match(arrival_date_month, month.name),
    arrival_date = make_date(arrival_date_year, arrival_month_num,
                             arrival_date_day_of_month),
    total_nights = stays_in_weekend_nights + stays_in_week_nights,
    total_guests = adults + children + babies,
    revenue = adr * total_nights,
    is_canceled = as.integer(is_canceled),
    cancel_label = ifelse(is_canceled == 1, "Canceled", "Not Canceled"),
    room_changed = as.integer(reserved_room_type != assigned_room_type),
    arrival_date_month = factor(arrival_date_month, levels = month.name)
  )

glimpse(df)
write.csv(df, "hotel_bookings_clean_r.csv", row.names = FALSE)

# ---------------- 2. SUMMARY TABLES ----------------
tbl_hotel <- df %>%
  group_by(hotel) %>%
  summarise(bookings = n(),
            cancel_rate = round(mean(is_canceled), 3),
            avg_adr = round(mean(adr), 1),
            avg_lead_time = round(mean(lead_time), 1),
            avg_nights = round(mean(total_nights), 2),
            revenue = sum(revenue))
print(tbl_hotel)

tbl_segment <- df %>%
  group_by(market_segment) %>%
  summarise(bookings = n(),
            cancel_rate = round(mean(is_canceled), 3),
            revenue = sum(revenue)) %>%
  arrange(desc(revenue))
print(tbl_segment)

tbl_deposit <- df %>%
  group_by(deposit_type) %>%
  summarise(bookings = n(), cancel_rate = round(mean(is_canceled), 3))
print(tbl_deposit)

write.csv(tbl_hotel, "tables/summary_by_hotel.csv", row.names = FALSE)
write.csv(tbl_segment, "tables/summary_by_segment.csv", row.names = FALSE)
write.csv(tbl_deposit, "tables/summary_by_deposit.csv", row.names = FALSE)

# ---------------- 3. EXPLORATORY CHARTS ----------------
# 1. Cancellation rate by hotel
p1 <- df %>%
  group_by(hotel) %>% summarise(rate = mean(is_canceled)) %>%
  ggplot(aes(hotel, rate, fill = hotel)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(rate, 0.1)), vjust = -0.4) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.4)) +
  labs(title = "Cancellation Rate by Hotel", x = NULL, y = "Cancellation rate") +
  theme(legend.position = "none")
print(p1); save_plot(p1, "01_cancel_by_hotel.png")

# 2. Monthly bookings timeline


p_monthly <- df %>%
  mutate(ym = floor_date(arrival_date, "month"),
         status = ifelse(is_canceled == 1, "Canceled", "Actual stay")) %>%
  count(ym, hotel, status) %>%
  ggplot(aes(ym, n, fill = status)) +
  geom_col(width = 25) +
  facet_wrap(~hotel, ncol = 1) +
  scale_fill_manual(values = c("Actual stay" = "#2166AC", "Canceled" = "#B2182B")) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
  labs(title = "Monthly Bookings by Hotel: Actual Stays vs Canceled",
       subtitle = "Jul 2015 - Aug 2017 (bookings counted by arrival month)",
       x = "Arrival month", y = "Number of bookings", fill = NULL,
       caption = "Counts are reservations, not rooms. Room capacity is not in the dataset.") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "top")

print(p_monthly)
ggsave("plots/02_monthly_bookings_fixed.png", p_monthly, width = 9, height = 7, dpi = 300)

# 3. ADR by month
p3_fixed <- df %>%
  filter(arrival_date_year == 2016, is_canceled == 0, adr > 0) %>%
  group_by(arrival_date_month, hotel) %>%
  summarise(avg_adr = mean(adr), .groups = "drop") %>%
  ggplot(aes(arrival_date_month, avg_adr, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(title = "Average Daily Rate by Month (2016)",
       x = "Month", y = "Average daily rate", colour = "Hotel") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "top")

print(p3_fixed)
ggsave("plots/03_adr_by_month_fixed.png", p3_fixed, width = 9, height = 5.5, dpi = 300)

# 4. Cancellation rate by lead time (bins up to 450 days)
overall <- mean(df$is_canceled)

lead_tbl <- df %>%
  filter(lead_time <= 450) %>%
  mutate(bin = cut(lead_time, c(-1, 30, 60, 90, 180, 270, 365, 450),
                   labels = c("0-30", "31-60", "61-90", "91-180",
                              "181-270", "271-365", "366-450"))) %>%
  group_by(bin) %>%
  summarise(bookings = n(), rate = mean(is_canceled), .groups = "drop") %>%
  mutate(risk = case_when(rate < overall ~ "Low",
                          rate < 0.40 ~ "Medium",
                          TRUE ~ "High"),
         risk = factor(risk, levels = c("Low", "Medium", "High")))
print(lead_tbl)

p4_practical <- ggplot(lead_tbl, aes(bin, rate, fill = risk)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = overall, linetype = "dashed") +
  annotate("text", x = 0.55, y = overall + 0.02, hjust = 0, size = 3.5,
           label = paste0("Overall average: ", scales::percent(overall, 0.1))) +
  geom_text(aes(label = paste0(scales::percent(rate, 1), "\n(n=",
                               scales::comma(bookings), ")")),
            vjust = -0.3, size = 3.3, lineheight = 0.9) +
  scale_fill_manual(values = c("Low" = "#1B9E77", "Medium" = "#E6AB02",
                               "High" = "#B2182B")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.55)) +
  labs(title = "Cancellation Risk by Booking Lead Time",
       x = "Days between booking and arrival", y = "Cancellation rate",
       fill = "Risk level") +
  theme(legend.position = "top")

print(p4_practical)
ggsave("plots/04_cancel_by_leadtime_practical.png", p4_practical,
       width = 9, height = 5.5, dpi = 300)

# 5. Cancellation by deposit type and hotel
p5 <- df %>%
  group_by(deposit_type, hotel) %>%
  summarise(rate = mean(is_canceled), .groups = "drop") %>%
  ggplot(aes(deposit_type, rate, fill = hotel)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Cancellation Rate by Deposit Type", x = "Deposit type",
       y = "Cancellation rate", fill = "Hotel")
print(p5); save_plot(p5, "05_cancel_by_deposit.png")

# 6. Cancellation by market segment (segments with 200+ bookings)
overall <- mean(df$is_canceled)

seg <- df %>%
  group_by(market_segment) %>%
  summarise(bookings = n(),
            canceled = sum(is_canceled),
            rate = mean(is_canceled),
            lost_revenue = sum(revenue[is_canceled == 1]),
            .groups = "drop") %>%
  filter(bookings >= 200) %>%
  mutate(segment = recode(market_segment,
                          "Online TA" = "Online travel agent",
                          "Offline TA/TO" = "Offline agent / tour operator"),
         share_of_cancellations = canceled / sum(canceled),
         risk = case_when(rate >= 0.30 ~ "High",
                          rate >= 0.20 ~ "Medium",
                          TRUE ~ "Low"),
         risk = factor(risk, levels = c("Low", "Medium", "High")))

print(seg %>% select(segment, bookings, canceled, rate, share_of_cancellations, lost_revenue))
write.csv(seg, "tables/segment_risk.csv", row.names = FALSE)

risk_cols <- c("Low" = "#1B9E77", "Medium" = "#E6AB02", "High" = "#B2182B")

# Chart A: how likely is each segment to cancel?
p6_rate <- ggplot(seg, aes(reorder(segment, rate), rate, fill = risk)) +
  geom_col(width = 0.7) +
  coord_flip() +
  geom_hline(yintercept = overall, linetype = "dashed") +
  geom_text(aes(label = paste0(scales::percent(rate, 1), "  (",
                               scales::comma(canceled), " of ",
                               scales::comma(bookings), ")")),
            hjust = -0.05, size = 3.5) +
  scale_fill_manual(values = risk_cols) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.7)) +
  labs(title = "Cancellation rate by market segment ",
      x = NULL, y = "Cancellation rate", fill = "Risk") +
  theme(legend.position = "top")
print(p6_rate)
ggsave("plots/06_segment_cancel_rate.png", p6_rate, width = 9, height = 5, dpi = 300)
# 7. Cancellation by special requests (0-3 requests)
overall <- mean(df$is_canceled)

req <- df %>%
  filter(total_of_special_requests <= 3) %>%
  mutate(requests = case_when(total_of_special_requests == 0 ~ "No request",
                              total_of_special_requests == 1 ~ "1 request",
                              TRUE ~ paste(total_of_special_requests, "requests")),
         requests = factor(requests,
                           levels = c("No request", "1 request", "2 requests", "3 requests"))) %>%
  group_by(requests) %>%
  summarise(bookings = n(), canceled = sum(is_canceled),
            rate = mean(is_canceled), .groups = "drop") %>%
  mutate(risk = case_when(rate >= 0.30 ~ "High",
                          rate >= 0.20 ~ "Medium",
                          TRUE ~ "Low"),
         risk = factor(risk, levels = c("Low", "Medium", "High")))

print(req)
write.csv(req, "tables/special_requests_risk.csv", row.names = FALSE)

p7_practical <- ggplot(req, aes(requests, rate, fill = risk)) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = overall, linetype = "dashed") +
  geom_text(aes(label = paste0(scales::percent(rate, 1), "\n(",
                               scales::comma(bookings), " bookings)")),
            vjust = -0.3, size = 3.5, lineheight = 0.9) +
  scale_fill_manual(values = c("Low" = "#1B9E77", "Medium" = "#E6AB02",
                               "High" = "#B2182B")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.45)) +
  labs(title = "Do Guests Who Make Special Requests Cancel Less?",
       subtitle = paste0("Dashed line = overall average (",
                         scales::percent(overall, 0.1), ")"),
       x = "Special requests made with the booking",
       y = "Cancellation rate", fill = "Risk") +
  theme(legend.position = "top")

print(p7_practical)
ggsave("plots/07_cancel_by_requests_practical.png", p7_practical,
       width = 9, height = 5.5, dpi = 300)

# 8. Top 10 countries
p8 <- df %>%
  filter(!is.na(country)) %>%
  count(country, sort = TRUE) %>% slice_head(n = 10) %>%
  ggplot(aes(reorder(country, n), n)) +
  geom_col(fill = "#D95F02") +
  coord_flip() +
  labs(title = "Top 10 Guest Countries", x = NULL, y = "Bookings")
print(p8); save_plot(p8, "08_top_countries.png")
# 10. Correlation heatmap
num <- df %>%
  select(is_canceled, lead_time, adr, total_nights, total_guests,
         previous_cancellations, booking_changes,
         total_of_special_requests, required_car_parking_spaces,
         is_repeated_guest)
cm <- round(cor(num), 2)
p10 <- as.data.frame(as.table(cm)) %>%
  ggplot(aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = Freq), size = 3) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       limits = c(-1, 1)) +
  labs(title = "Correlation Matrix", x = NULL, y = NULL, fill = "r") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p10); save_plot(p10, "10_correlation.png", 9, 7)

# ---------------- 4. STATISTICAL TESTS ----------------
cat("\n--- Chi-square: hotel vs cancellation ---\n")
print(stats::chisq.test(table(df$hotel, df$is_canceled)))

cat("\n--- Chi-square: deposit type vs cancellation ---\n")
print(stats::chisq.test(table(df$deposit_type, df$is_canceled)))

cat("\n--- Wilcoxon: lead time by cancellation ---\n")
print(wilcox.test(lead_time ~ is_canceled, data = df, exact = FALSE))

cat("\n--- Wilcoxon: ADR by hotel ---\n")
print(wilcox.test(adr ~ hotel, data = df, exact = FALSE))

# ---------------- 5. PREDICTIVE MODELS ----------------
# NOTE: reservation_status and reservation_status_date are NOT used,
# because they reveal the answer (data leakage).
model_df <- df %>%
  select(is_canceled, hotel, lead_time, arrival_date_month,
         stays_in_weekend_nights, stays_in_week_nights, adults, children,
         babies, meal, market_segment, distribution_channel,
         is_repeated_guest, previous_cancellations,
         previous_bookings_not_canceled, reserved_room_type,
         booking_changes, deposit_type, days_in_waiting_list,
         customer_type, adr, required_car_parking_spaces,
         total_of_special_requests) %>%
  mutate(across(where(is.character), as.factor))

set.seed(123)
idx <- sample(nrow(model_df), 0.8 * nrow(model_df))
train <- model_df[idx, ]
test <- model_df[-idx, ]
train_f <- train %>% mutate(is_canceled = factor(is_canceled, levels = c(0, 1),
                                                 labels = c("No", "Yes")))
test_f <- test %>% mutate(is_canceled = factor(is_canceled, levels = c(0, 1),
                                               labels = c("No", "Yes")))
actual <- test$is_canceled
cat("Train rows:", nrow(train), "| Test rows:", nrow(test), "\n")

# Helper: evaluation metrics
evaluate <- function(actual, prob, cutoff = 0.5, name = "model") {
  pred <- ifelse(prob > cutoff, 1, 0)
  tp <- sum(pred == 1 & actual == 1); tn <- sum(pred == 0 & actual == 0)
  fp <- sum(pred == 1 & actual == 0); fn <- sum(pred == 0 & actual == 1)
  precision <- tp / (tp + fp); recall <- tp / (tp + fn)
  tibble(model = name, cutoff = cutoff,
         accuracy = round((tp + tn) / length(actual), 3),
         precision = round(precision, 3),
         recall = round(recall, 3),
         f1 = round(2 * precision * recall / (precision + recall), 3),
         auc = round(as.numeric(auc(roc(actual, prob, quiet = TRUE))), 3))
}

# 5a. Logistic regression
log_model <- glm(is_canceled ~ ., data = train, family = binomial)
log_prob <- predict(log_model, test, type = "response")

coefs <- summary(log_model)$coefficients
or_tbl <- data.frame(term = rownames(coefs),
                     odds_ratio = round(exp(coefs[, 1]), 3),
                     p_value = signif(coefs[, 4], 3)) %>%
  arrange(desc(odds_ratio))
rownames(or_tbl) <- NULL
print(head(or_tbl, 15))
write.csv(or_tbl, "tables/logistic_odds_ratios.csv", row.names = FALSE)

# 5b. Decision tree
tree <- rpart(is_canceled ~ ., data = train_f, method = "class",
              control = rpart.control(cp = 0.002, maxdepth = 5))
tree_prob <- predict(tree, test_f, type = "prob")[, "Yes"]
png("plots/11_decision_tree.png", width = 1600, height = 900, res = 150)
rpart.plot(tree, type = 4, extra = 104, under = TRUE, cex = 0.7)
dev.off()

# 5c. Random forest (may take 3-8 minutes)
set.seed(123)
rf <- randomForest(is_canceled ~ ., data = train_f, ntree = 100,
                   importance = TRUE)
rf_prob <- predict(rf, test_f, type = "prob")[, "Yes"]

# 5d. Compare models
results <- bind_rows(
  evaluate(actual, log_prob, 0.5, "Logistic regression"),
  evaluate(actual, tree_prob, 0.5, "Decision tree"),
  evaluate(actual, rf_prob, 0.5, "Random forest"),
  evaluate(actual, log_prob, 0.35, "Logistic regression"),
  evaluate(actual, rf_prob, 0.35, "Random forest")
)
print(results)
write.csv(results, "tables/model_comparison.csv", row.names = FALSE)

cat("\nConfusion matrix - Random forest (cutoff 0.5)\n")
print(table(Actual = actual, Predicted = ifelse(rf_prob > 0.5, 1, 0)))

# 5e. ROC curves
roc_list <- list("Logistic regression" = roc(actual, log_prob, quiet = TRUE),
                 "Decision tree" = roc(actual, tree_prob, quiet = TRUE),
                 "Random forest" = roc(actual, rf_prob, quiet = TRUE))
p_roc <- ggroc(roc_list, legacy.axes = TRUE, linewidth = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "grey50") +
  labs(title = "ROC Curves", x = "False positive rate",
       y = "True positive rate (recall)", colour = "Model")
print(p_roc); save_plot(p_roc, "12_roc_curves.png")

# 5f. Feature importance (random forest)
imp <- as.data.frame(importance(rf))
imp$feature <- rownames(imp)
p_imp <- imp %>%
  arrange(desc(MeanDecreaseGini)) %>% slice_head(n = 15) %>%
  ggplot(aes(reorder(feature, MeanDecreaseGini), MeanDecreaseGini)) +
  geom_col(fill = "#2166AC")+
  coord_flip() +
  labs(title = "Top 15 Factors Predicting Cancellation (Random Forest)",
       x = NULL, y = "Importance (Mean Decrease Gini)")
print(p_imp); save_plot(p_imp, "13_feature_importance.png")

# ---------------- 6. DONE ----------------
cat("\nAll done. Check the 'plots' and 'tables' folders in:\n", getwd(), "\n")

