library(tidyverse)
library(lubridate)
library(scales)

apd <- read_csv("austin_apd_crime_reports_2025.csv", show_col_types = FALSE)

apd_clean <- apd %>%
  mutate(
    occ_date = as.Date(occ_date),
    occ_date_time = ymd_hms(occ_date_time, quiet = TRUE),
    family_violence = case_when(
      tolower(family_violence) %in% c("y", "yes", "true") ~ "Yes",
      tolower(family_violence) %in% c("n", "no", "false") ~ "No",
      TRUE ~ NA_character_
    ),
    day_name = wday(occ_date, label = TRUE, abbr = FALSE),
    weekend = if_else(day_name %in% c("Saturday", "Sunday"), "Weekend", "Weekday")
  ) %>%
  filter(!is.na(family_violence), !is.na(weekend))

cat("\nTOTAL CLEANED SAMPLE SIZE:\n")
cat(nrow(apd_clean), "\n")

cat("\nCOUNTS BY DAY TYPE:\n")
print(table(apd_clean$weekend))

cat("\nCOUNTS BY FAMILY VIOLENCE:\n")
print(table(apd_clean$family_violence))

tab <- table(apd_clean$weekend, apd_clean$family_violence)

cat("\nTWO-WAY TABLE:\n")
print(tab)

cat("\nROW PROPORTIONS:\n")
print(prop.table(tab, 1))

weekend_yes <- sum(apd_clean$weekend == "Weekend" & apd_clean$family_violence == "Yes")
weekend_no  <- sum(apd_clean$weekend == "Weekend" & apd_clean$family_violence == "No")
weekend_n   <- sum(apd_clean$weekend == "Weekend")

weekday_yes <- sum(apd_clean$weekend == "Weekday" & apd_clean$family_violence == "Yes")
weekday_no  <- sum(apd_clean$weekend == "Weekday" & apd_clean$family_violence == "No")
weekday_n   <- sum(apd_clean$weekend == "Weekday")

cat("\nKEY COUNTS:\n")
cat("Weekend Yes =", weekend_yes, "\n")
cat("Weekend No  =", weekend_no, "\n")
cat("Weekend n   =", weekend_n, "\n")
cat("Weekday Yes =", weekday_yes, "\n")
cat("Weekday No  =", weekday_no, "\n")
cat("Weekday n   =", weekday_n, "\n")

p_weekend <- weekend_yes / weekend_n
p_weekday <- weekday_yes / weekday_n
diff_hat <- p_weekend - p_weekday

cat("\nSAMPLE PROPORTIONS:\n")
cat("p_weekend =", p_weekend, "\n")
cat("p_weekday =", p_weekday, "\n")
cat("difference =", diff_hat, "\n")

prop_result <- prop.test(
  x = c(weekend_yes, weekday_yes),
  n = c(weekend_n, weekday_n),
  alternative = "two.sided",
  correct = FALSE
)

cat("\nPROP.TEST OUTPUT:\n")
print(prop_result)

# 95% CI manually too
se <- sqrt(
  p_weekend * (1 - p_weekend) / weekend_n +
  p_weekday * (1 - p_weekday) / weekday_n
)

zstar <- 1.96
ci_low <- diff_hat - zstar * se
ci_high <- diff_hat + zstar * se

cat("\nMANUAL 95% CI FOR p_weekend - p_weekday:\n")
cat(ci_low, ci_high, "\n")

# Summary by day of week
dow_tab <- apd_clean %>%
  group_by(day_name) %>%
  summarize(
    n = n(),
    family_violence_yes = sum(family_violence == "Yes"),
    proportion_yes = family_violence_yes / n
  )

cat("\nDAY OF WEEK SUMMARY:\n")
print(dow_tab)

# Plot 1: counts
p1 <- ggplot(apd_clean, aes(x = weekend, fill = family_violence)) +
  geom_bar(position = "dodge") +
  labs(
    title = "APD Crime Reports in 2025: Family Violence by Weekend vs Weekday",
    x = "Day Type",
    y = "Count",
    fill = "Family Violence"
  ) +
  theme_minimal()

ggsave("plot_counts.png", p1, width = 8, height = 5, dpi = 300)

# Plot 2: proportions
p2 <- ggplot(apd_clean, aes(x = weekend, fill = family_violence)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Proportion of Incidents Marked Family Violence",
    x = "Day Type",
    y = "Proportion",
    fill = "Family Violence"
  ) +
  theme_minimal()

ggsave("plot_proportions.png", p2, width = 8, height = 5, dpi = 300)

# Plot 3: day of week
p3 <- ggplot(dow_tab, aes(x = day_name, y = proportion_yes)) +
  geom_col() +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Proportion of Family Violence Incidents by Day of Week",
    x = "Day of Week",
    y = "Proportion Family Violence"
  ) +
  theme_minimal()

ggsave("plot_dayofweek.png", p3, width = 8, height = 5, dpi = 300)

# Optional table export you can inspect
write.csv(as.data.frame(tab), "two_way_table.csv", row.names = FALSE)
write.csv(dow_tab, "day_of_week_summary.csv", row.names = FALSE)
