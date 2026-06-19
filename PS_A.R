# Social Media Platform Popularity and Usage Patterns Analysis
# R Script for Probability and Statistics Project

# Load required libraries
library(dplyr)
library(ggplot2)
library(readr)
library(tidyr)
library(stringr)
library(scales)
library(lubridate)

# Read the CSV file
social_media_data <- read_csv("Untitled spreadsheet - Form responses 1.csv")
# HISTOGRAMS FOR NUMERICAL VARIABLES

# 1. Histogram for Daily Time Spent on Social Media
ggplot(clean_data, aes(x = hours_clean)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Daily Social Media Usage",
       x = "Hours per Day", y = "Number of Respondents") +
  theme_minimal()

# 2. Histogram for Number of Active Accounts
ggplot(clean_data, aes(x = accounts_clean)) +
  geom_histogram(binwidth = 1, fill = "lightgreen", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Active Social Media Accounts",
       x = "Number of Active Accounts", y = "Number of Respondents") +
  theme_minimal()

# 3. Histogram for Satisfaction Ratings
ggplot(clean_data, aes(x = satisfaction_clean)) +
  geom_histogram(binwidth = 1, fill = "orange", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Satisfaction Ratings (1-10 Scale)",
       x = "Satisfaction Rating", y = "Number of Respondents") +
  scale_x_continuous(breaks = 1:10) +
  theme_minimal()

# PIE CHARTS FOR CATEGORICAL VARIABLES

# 1. Pie Chart for Program Year Distribution
year_summary <- clean_data %>%
  count(program_year_clean) %>%
  mutate(percentage = round(n / sum(n) * 100, 1))

ggplot(year_summary, aes(x = "", y = n, fill = program_year_clean)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  labs(title = "Program Year Distribution") +
  theme_void() +
  geom_text(aes(label = paste0(program_year_clean, "\n", n, " (", percentage, "%)")), 
            position = position_stack(vjust = 0.5))

# 2. Pie Chart for Platform Preference
platform_summary <- clean_data %>%
  count(platform_clean) %>%
  mutate(percentage = round(n / sum(n) * 100, 1))

ggplot(platform_summary, aes(x = "", y = n, fill = platform_clean)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  labs(title = "Social Media Platform Preference") +
  theme_void() +
  geom_text(aes(label = paste0(platform_clean, "\n", n, " (", percentage, "%)")), 
            position = position_stack(vjust = 0.5))

# 3. Pie Chart for Usage Frequency
frequency_summary <- clean_data %>%
  count(check_frequency) %>%
  mutate(percentage = round(n / sum(n) * 100, 1))

ggplot(frequency_summary, aes(x = "", y = n, fill = check_frequency)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  labs(title = "Frequency of Checking Social Media") +
  theme_void() +
  geom_text(aes(label = paste0(check_frequency, "\n", n, " (", percentage, "%)")), 
            position = position_stack(vjust = 0.5))

# 4. Pie Chart for Primary Usage Reasons
reason_summary <- clean_data %>%
  count(primary_reason) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  filter(!is.na(primary_reason))

ggplot(reason_summary, aes(x = "", y = n, fill = primary_reason)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  labs(title = "Primary Reasons for Using Social Media") +
  theme_void() +
  geom_text(aes(label = paste0(primary_reason, "\n", n, " (", percentage, "%)")), 
            position = position_stack(vjust = 0.5), size = 3)

# BAR CHARTS (Alternative to Pie Charts for better readability)

# 1. Bar Chart for Platform Preference
ggplot(platform_summary, aes(x = reorder(platform_clean, n), y = n, fill = platform_clean)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(n, " (", percentage, "%)")), hjust = -0.1, size = 3) +
  labs(title = "Most Used Social Media Platforms",
       x = "Platform", y = "Number of Respondents") +
  coord_flip() +
  theme_minimal() +
  theme(legend.position = "none")

# 2. Bar Chart for Usage Frequency
ggplot(frequency_summary, aes(x = check_frequency, y = n, fill = check_frequency)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(n, " (", percentage, "%)")), vjust = -0.5, size = 3) +
  labs(title = "Frequency of Checking Social Media",
       x = "Frequency", y = "Number of Respondents") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# 3. Bar Chart for Program Year Distribution
ggplot(year_summary, aes(x = program_year_clean, y = n, fill = program_year_clean)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(n, " (", percentage, "%)")), vjust = -0.5, size = 3) +
  labs(title = "Distribution by Program Year",
       x = "Program Year", y = "Number of Respondents") +
  theme_minimal() +
  theme(legend.position = "none")

# 4. Platform Satisfaction Bar Chart
platform_satisfaction <- clean_data %>%
  group_by(platform_clean) %>%
  summarise(
    avg_satisfaction = round(mean(satisfaction_clean, na.rm = TRUE), 2),
    n = n()
  ) %>%
  filter(n >= 2)

ggplot(platform_satisfaction, aes(x = reorder(platform_clean, avg_satisfaction), 
                                  y = avg_satisfaction, fill = platform_clean)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(avg_satisfaction, "/10")), vjust = -0.5, size = 3) +
  labs(title = "Average Satisfaction Rating by Platform",
       x = "Platform", y = "Average Satisfaction (1-10)") +
  ylim(0, 10) +
  theme_minimal() +
  theme(legend.position = "none")

cat("All charts and histograms generated successfully!\n")
# Clean column names
colnames(social_media_data) <- c("timestamp", "program_year", "platform_most_used", 
                                 "check_frequency", "primary_reason", "favorite_feature",
                                 "desired_feature", "hours_per_day", "active_accounts", 
                                 "satisfaction_rating")

# Data cleaning and preprocessing
clean_data <- social_media_data %>%
  mutate(
    hours_clean = str_extract(hours_per_day, "\\d+(\\.\\d+)?") %>% as.numeric(),
    satisfaction_clean = str_extract(satisfaction_rating, "\\d+(\\.\\d+)?") %>% as.numeric(),
    platform_clean = str_trim(platform_most_used),
    program_year_clean = str_trim(program_year),
    accounts_clean = str_extract(active_accounts, "\\d+") %>% as.numeric()
  )

# ANALYSIS SCRIPT
cat("SOCIAL MEDIA PLATFORM POPULARITY AND USAGE PATTERNS\n")
cat("===================================================\n")
cat("Total responses:", nrow(clean_data), "\n\n")

# 1. Program Year Distribution
cat("1. PROGRAM YEAR DISTRIBUTION:\n")
year_summary <- clean_data %>%
  count(program_year_clean) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  arrange(factor(program_year_clean, levels = c("1st year", "2nd year", "3rd year", "4th year")))
print(year_summary)

# 2. Most Used Social Media Platforms
cat("\n2. MOST USED SOCIAL MEDIA PLATFORMS:\n")
platform_summary <- clean_data %>%
  count(platform_clean) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(n))
print(platform_summary)

# 3. Frequency of Checking Social Media
cat("\n3. FREQUENCY OF CHECKING SOCIAL MEDIA:\n")
frequency_levels <- c("Every few minutes", "Every hour", "A few times a day", "once a day", "less than once a day")
frequency_summary <- clean_data %>%
  mutate(check_frequency = factor(check_frequency, levels = frequency_levels)) %>%
  count(check_frequency) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  arrange(check_frequency)
print(frequency_summary)

# 4. Primary Reasons for Using Social Media
cat("\n4. PRIMARY REASONS FOR USING SOCIAL MEDIA:\n")
reason_summary <- clean_data %>%
  count(primary_reason) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(n))
print(reason_summary)

# 5. Daily Time Spent on Social Media
cat("\n5. DAILY TIME SPENT ON SOCIAL MEDIA:\n")
time_stats <- clean_data %>%
  summarise(
    mean_hours = round(mean(hours_clean, na.rm = TRUE), 2),
    median_hours = round(median(hours_clean, na.rm = TRUE), 2),
    min_hours = min(hours_clean, na.rm = TRUE),
    max_hours = max(hours_clean, na.rm = TRUE),
    sd_hours = round(sd(hours_clean, na.rm = TRUE), 2)
  )
print(time_stats)

# 6. Number of Active Accounts
cat("\n6. NUMBER OF ACTIVE SOCIAL MEDIA ACCOUNTS:\n")
accounts_stats <- clean_data %>%
  summarise(
    mean_accounts = round(mean(accounts_clean, na.rm = TRUE), 2),
    median_accounts = round(median(accounts_clean, na.rm = TRUE), 2),
    min_accounts = min(accounts_clean, na.rm = TRUE),
    max_accounts = max(accounts_clean, na.rm = TRUE)
  )
print(accounts_stats)

# 7. Satisfaction Ratings
cat("\n7. SATISFACTION RATINGS WITH FAVORITE PLATFORM:\n")
satisfaction_stats <- clean_data %>%
  summarise(
    mean_rating = round(mean(satisfaction_clean, na.rm = TRUE), 2),
    median_rating = round(median(satisfaction_clean, na.rm = TRUE), 2),
    min_rating = min(satisfaction_clean, na.rm = TRUE),
    max_rating = max(satisfaction_clean, na.rm = TRUE),
    sd_rating = round(sd(satisfaction_clean, na.rm = TRUE), 2)
  )
print(satisfaction_stats)

# 8. Platform vs Satisfaction Analysis
cat("\n8. SATISFACTION BY PLATFORM:\n")
platform_satisfaction <- clean_data %>%
  group_by(platform_clean) %>%
  summarise(
    avg_satisfaction = round(mean(satisfaction_clean, na.rm = TRUE), 2),
    n = n(),
    avg_hours = round(mean(hours_clean, na.rm = TRUE), 2)
  ) %>%
  filter(n >= 2) %>%
  arrange(desc(avg_satisfaction))
print(platform_satisfaction)

# 9. Correlation Analysis
cat("\n9. CORRELATION ANALYSIS:\n")
correlations <- clean_data %>%
  select(hours_clean, accounts_clean, satisfaction_clean) %>%
  cor(use = "complete.obs")
print(correlations)

# 10. Platform Usage by Program Year
cat("\n10. PLATFORM PREFERENCE BY PROGRAM YEAR:\n")
platform_by_year <- clean_data %>%
  count(program_year_clean, platform_clean) %>%
  group_by(program_year_clean) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  arrange(program_year_clean, desc(n))
print(platform_by_year)

# HYPOTHESIS TESTING

# Test 1: Are students spending more than 3 hours daily on social media?
cat("\n\nHYPOTHESIS TEST 1: Daily Usage Time\n")
cat("Null hypothesis: Students spend 3 hours or less on social media daily\n")
cat("Alternative hypothesis: Students spend more than 3 hours on social media daily\n")
result_time <- t.test(clean_data$hours_clean, mu=3, conf.level=0.95, alternative='greater')
print(result_time)

# Test 2: Is student satisfaction above neutral (5/10)?
cat("\nHYPOTHESIS TEST 2: Satisfaction Levels\n")
cat("Null hypothesis: Student satisfaction is neutral or below (≤5/10)\n")
cat("Alternative hypothesis: Student satisfaction is above neutral (>5/10)\n")
result_satisfaction <- t.test(clean_data$satisfaction_clean, mu=5, conf.level=0.95, alternative='greater')
print(result_satisfaction)

# CHI-SQUARE TESTS FOR INDEPENDENCE

# Test 1: Program Year vs Platform Preference
cat("\nCHI-SQUARE TEST 1: Program Year vs Platform Preference\n")
cat("Null hypothesis: There is no association between program year and platform preference\n")
cat("Alternative hypothesis: There is an association between program year and platform preference\n")
contingency_table1 <- table(clean_data$program_year_clean, clean_data$platform_clean)
print("Contingency Table:")
print(contingency_table1)
result_chi1 <- chisq.test(contingency_table1)
print(result_chi1)

# Test 2: Platform Preference vs Usage Frequency
cat("\nCHI-SQUARE TEST 2: Platform vs Usage Frequency\n")
cat("Null hypothesis: There is no association between platform preference and usage frequency\n")
cat("Alternative hypothesis: There is an association between platform preference and usage frequency\n")
contingency_table2 <- table(clean_data$platform_clean, clean_data$check_frequency)
print("Contingency Table:")
print(contingency_table2)
result_chi2 <- chisq.test(contingency_table2)
print(result_chi2)

# Test 3: Program Year vs Primary Usage Reason
cat("\nCHI-SQUARE TEST 3: Program Year vs Usage Reason\n")
cat("Null hypothesis: There is no association between program year and primary usage reason\n")
cat("Alternative hypothesis: There is an association between program year and primary usage reason\n")
contingency_table3 <- table(clean_data$program_year_clean, clean_data$primary_reason)
print("Contingency Table:")
print(contingency_table3)
result_chi3 <- chisq.test(contingency_table3)
print(result_chi3)

# Generate summary report
cat("\n\nSUMMARY REPORT")
cat("\n==============\n")
cat("Most popular platform:", platform_summary$platform_clean[1], "(", platform_summary$percentage[1], "%)\n")
cat("Average daily usage:", time_stats$mean_hours, "hours\n")
cat("Average satisfaction:", satisfaction_stats$mean_rating, "/10\n")
cat("Most common reason:", reason_summary$primary_reason[1], "(", reason_summary$percentage[1], "%)\n")
cat("Average active accounts:", accounts_stats$mean_accounts, "\n")

cat("\nANALYSIS COMPLETED SUCCESSFULLY!\n")

