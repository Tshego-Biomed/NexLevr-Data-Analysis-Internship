library(tidyverse)
library(lubridate) 

instagram_data<- read.csv(file.choose(), stringsAsFactors = FALSE) 

dim(instagram_data)
names(instagram_data) 
str(instagram_data) 
head(instagram_data)


# Convert post_date into a proper date format
instagram_data$post_date <- as.Date(instagram_data$post_date)

# 1. Overall date range
range(instagram_data$post_date, na.rm = TRUE)

# 2. Number of unique accounts
n_distinct(instagram_data$account_id)

# 3. Number of posts per account
account_summary <- instagram_data %>%
  group_by(account_id, account_type) %>%
  summarise(
    total_posts = n(),
    first_post = min(post_date, na.rm = TRUE),
    last_post = max(post_date, na.rm = TRUE),
    months_covered = n_distinct(format(post_date, "%Y-%m")),
    .groups = "drop"
  ) %>%
  arrange(desc(total_posts))

print(account_summary)

# 4. Overall number of posts per month
monthly_summary <- instagram_data %>%
  mutate(month = format(post_date, "%Y-%m")) %>%
  count(month, name = "total_posts") %>%
  arrange(month)

print(monthly_summary)

# Check the number of posts by account ID and account type
instagram_data %>%
  count(account_id, account_type) %>%
  arrange(account_id, account_type) %>%
  print(n = 40)

# Check how many different account types each ID has
instagram_data %>%
  group_by(account_id) %>%
  summarise(
    number_of_account_types = n_distinct(account_type),
    account_types = paste(unique(account_type), collapse = ", "),
    total_posts = n(),
    .groups = "drop"
  ) %>%
  arrange(account_id) %>%
  print(n = 20)


# 1. Account type distribution
type_distribution <- instagram_data %>%
  count(account_id, account_type) %>%
  arrange(account_id, account_type)

print(as.data.frame(type_distribution))

# 2. Check follower count consistency per account
follower_check <- instagram_data %>%
  group_by(account_id) %>%
  summarise(
    min_followers = min(follower_count, na.rm = TRUE),
    max_followers = max(follower_count, na.rm = TRUE),
    unique_follower_counts = n_distinct(follower_count),
    .groups = "drop"
  )

print(as.data.frame(follower_check))

# 3. Check account types across the whole dataset
instagram_data %>%
  count(account_type)


# Filter records labelled as brand
brand_posts <- instagram_data %>%
  filter(account_type == "brand") %>%
  mutate(month = format(post_date, "%Y-%m"))

# Count brand posts per account for March-May 2025
brand_monthly <- brand_posts %>%
  filter(month %in% c("2025-03", "2025-04", "2025-05")) %>%
  count(account_id, month, name = "total_posts") %>%
  arrange(account_id, month)

print(as.data.frame(brand_monthly))

# Summarise total posts across the three months
brand_account_summary <- brand_monthly %>%
  group_by(account_id) %>%
  summarise(
    total_posts = sum(total_posts),
    months_present = n_distinct(month),
    average_posts_per_month = round(mean(total_posts), 1),
    .groups = "drop"
  ) %>%
  filter(months_present == 3) %>%
  arrange(desc(total_posts))

print(as.data.frame(brand_account_summary))

# Compare performance of Accounts 13 and 15
candidate_comparison <- brand_posts %>%
  filter(
    account_id %in% c(13, 15),
    month %in% c("2025-03", "2025-04", "2025-05")
  ) %>%
  group_by(account_id) %>%
  summarise(
    total_posts = n(),
    avg_engagement_rate = mean(engagement_rate, na.rm = TRUE),
    median_engagement_rate = median(engagement_rate, na.rm = TRUE),
    avg_likes = mean(likes, na.rm = TRUE),
    avg_comments = mean(comments, na.rm = TRUE),
    avg_shares = mean(shares, na.rm = TRUE),
    avg_saves = mean(saves, na.rm = TRUE),
    avg_reach = mean(reach, na.rm = TRUE),
    avg_impressions = mean(impressions, na.rm = TRUE),
    avg_followers_gained = mean(followers_gained, na.rm = TRUE),
    media_types = n_distinct(media_type),
    content_categories = n_distinct(content_category),
    .groups = "drop"
  )

print(as.data.frame(candidate_comparison))

# Media type distribution
brand_posts %>%
  filter(
    account_id %in% c(13, 15),
    month %in% c("2025-03", "2025-04", "2025-05")
  ) %>%
  count(account_id, media_type) %>%
  arrange(account_id, desc(n)) %>%
  print()

# Content category distribution
brand_posts %>%
  filter(
    account_id %in% c(13, 15),
    month %in% c("2025-03", "2025-04", "2025-05")
  ) %>%
  count(account_id, content_category) %>%
  arrange(account_id, desc(n)) %>%
  print()

# Create the Account 15 analysis dataset
account15_data <- instagram_data %>%
  filter(
    account_id == 15,
    post_date >= as.Date("2025-03-01"),
    post_date < as.Date("2025-06-01")
  ) %>%
  arrange(post_date)

# Check dataset dimensions
dim(account15_data)

# Check monthly post distribution
account15_data %>%
  mutate(month = format(post_date, "%Y-%m")) %>%
  count(month, name = "total_posts")

# Check account type distribution
account15_data %>%
  count(account_type)

# Preview the dataset
head(account15_data)

# Create monthly performance summary
monthly_performance <- account15_data %>%
  mutate(month = format(post_date, "%B %Y")) %>%
  group_by(month) %>%
  summarise(
    total_posts = n(),
    
    avg_engagement_rate =
      mean(engagement_rate, na.rm = TRUE),
    
    median_engagement_rate =
      median(engagement_rate, na.rm = TRUE),
    
    avg_likes = mean(likes, na.rm = TRUE),
    avg_comments = mean(comments, na.rm = TRUE),
    avg_shares = mean(shares, na.rm = TRUE),
    avg_saves = mean(saves, na.rm = TRUE),
    
    avg_reach = mean(reach, na.rm = TRUE),
    avg_impressions = mean(impressions, na.rm = TRUE),
    
    total_followers_gained =
      sum(followers_gained, na.rm = TRUE),
    
    total_engagement =
      sum(likes + comments + shares + saves, na.rm = TRUE),
    
    .groups = "drop"
  )

# Display results
print(as.data.frame(monthly_performance))

# Analyse performance by media type
media_performance <- account15_data %>%
  group_by(media_type) %>%
  summarise(
    total_posts = n(),
    
    avg_engagement_rate =
      mean(engagement_rate, na.rm = TRUE),
    
    median_engagement_rate =
      median(engagement_rate, na.rm = TRUE),
    
    avg_likes = mean(likes, na.rm = TRUE),
    avg_comments = mean(comments, na.rm = TRUE),
    avg_shares = mean(shares, na.rm = TRUE),
    avg_saves = mean(saves, na.rm = TRUE),
    
    avg_reach = mean(reach, na.rm = TRUE),
    avg_impressions = mean(impressions, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  arrange(desc(avg_engagement_rate))

print(as.data.frame(media_performance))

# Analyse performance by content category
category_performance <- account15_data %>%
  group_by(content_category) %>%
  summarise(
    total_posts = n(),
    
    avg_engagement_rate =
      mean(engagement_rate, na.rm = TRUE),
    
    median_engagement_rate =
      median(engagement_rate, na.rm = TRUE),
    
    avg_likes = mean(likes, na.rm = TRUE),
    avg_comments = mean(comments, na.rm = TRUE),
    avg_shares = mean(shares, na.rm = TRUE),
    avg_saves = mean(saves, na.rm = TRUE),
    
    avg_reach = mean(reach, na.rm = TRUE),
    avg_impressions = mean(impressions, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  arrange(desc(avg_engagement_rate))

print(as.data.frame(category_performance))

# Analyse performance by call-to-action status
cta_performance <- account15_data %>%
  group_by(has_call_to_action) %>%
  summarise(
    total_posts = n(),
    
    avg_engagement_rate =
      mean(engagement_rate, na.rm = TRUE),
    
    median_engagement_rate =
      median(engagement_rate, na.rm = TRUE),
    
    avg_likes = mean(likes, na.rm = TRUE),
    avg_comments = mean(comments, na.rm = TRUE),
    avg_shares = mean(shares, na.rm = TRUE),
    avg_saves = mean(saves, na.rm = TRUE),
    
    avg_reach = mean(reach, na.rm = TRUE),
    
    .groups = "drop"
  )

print(as.data.frame(cta_performance))

# DATA QUALITY CHECKS

# 1. Check dataset dimensions
dim(account15_data)

# 2. Check for missing values in each column
colSums(is.na(account15_data))

# 3. Check for duplicate post IDs
sum(duplicated(account15_data$post_id))

# 4. Check for duplicate rows
sum(duplicated(account15_data))

# 5. Check for unique account IDs
n_distinct(account15_data$account_id)

# 6. Check date range
range(account15_data$post_date)

# 7. Check account type distribution
table(account15_data$account_type)

# 8. Check for negative engagement metrics
account15_data %>%
  summarise(
    negative_likes = sum(likes < 0, na.rm = TRUE),
    negative_comments = sum(comments < 0, na.rm = TRUE),
    negative_shares = sum(shares < 0, na.rm = TRUE),
    negative_saves = sum(saves < 0, na.rm = TRUE),
    negative_reach = sum(reach < 0, na.rm = TRUE),
    negative_impressions = sum(impressions < 0, na.rm = TRUE)
  )

# Monthly engagement rate chart
ggplot(
  monthly_performance,
  aes(
    x = factor(month, levels = c(
      "March 2025",
      "April 2025",
      "May 2025"
    )),
    y = avg_engagement_rate * 100,
    group = 1
  )
) +
  geom_line(linewidth = 1, colour = "#2878B5") +
  geom_point(size = 3, colour = "#2878B5") +
  geom_text(
    aes(label = sprintf("%.2f%%", avg_engagement_rate * 100)),
    vjust = -1,
    size = 4
  ) +
  labs(
    title = "Monthly Average Engagement Rate",
    subtitle = "Account 15 | March–May 2025",
    x = "Month",
    y = "Average Engagement Rate (%)"
  ) +
  theme_minimal()
ggsave(
  "monthly_engagement_rate.png",
  width = 10,
  height = 6,
  dpi = 300
)

# Average engagement rate by media format
ggplot(
  media_performance,
  aes(
    x = reorder(media_type, avg_engagement_rate),
    y = avg_engagement_rate * 100
  )
) +
  geom_col(fill = "#2878B5", width = 0.65) +
  geom_text(
    aes(label = sprintf("%.2f%%", avg_engagement_rate * 100)),
    hjust = -0.2,
    size = 4
  ) +
  coord_flip() +
  labs(
    title = "Average Engagement Rate by Media Format",
    subtitle = "Account 15 | March–May 2025",
    x = "Media Format",
    y = "Average Engagement Rate (%)"
  ) +
  expand_limits(y = 5.5) +
  theme_minimal()

ggsave(
  "engagement_by_media_format.png",
  width = 10,
  height = 6,
  dpi = 300
)

# Average engagement rate by content category
ggplot(
  category_performance,
  aes(
    x = reorder(content_category, avg_engagement_rate),
    y = avg_engagement_rate * 100
  )
) +
  geom_col(fill = "#2878B5", width = 0.7) +
  geom_text(
    aes(label = sprintf("%.2f%%", avg_engagement_rate * 100)),
    hjust = -0.2,
    size = 3.5
  ) +
  coord_flip() +
  labs(
    title = "Average Engagement Rate by Content Category",
    subtitle = "Account 15 | March–May 2025",
    x = "Content Category",
    y = "Average Engagement Rate (%)"
  ) +
  expand_limits(y = 5.8) +
  theme_minimal()
ggsave(
  "engagement_by_content_category.png",
  width = 10,
  height = 7,
  dpi = 300
)

# Create the Account 15 analysis dataset
account15_data <- instagram_data %>%
  filter(
    account_id == 15,
    post_date >= as.Date("2025-03-01"),
    post_date < as.Date("2025-06-01")
  ) %>%
  arrange(post_date)

# Export cleaned Instagram dataset to Excel

library(openxlsx)

write.xlsx(
  as.data.frame(account15_data),
  file = "NextLevr_Task_2_Cleaned_Instagram_Data.xlsx",
  sheetName = "Cleaned Data",
  rowNames = FALSE,
  overwrite = TRUE
)

# Confirm export
file.exists("NextLevr_Task_2_Cleaned_Instagram_Data.xlsx")
