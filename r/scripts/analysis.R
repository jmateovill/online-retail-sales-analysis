library(tidyverse)
library(lubridate)
library(readxl)
library(dplyr)
library(ggplot2)

sales <- read_excel("data/online_retail.xlsx")

glimpse(sales)
summary(sales)
colSums(is.na(sales)) # checking missing values in each columns

# Checks total number of negative quantity (returns)
sales %>%
  filter(Quantity < 0) %>%
  nrow()

# DATA CLEANING
sales_clean <- sales %>%
  filter(!is.na(CustomerID)) %>%            # remove missing customers
  filter(Quantity > 0) %>%                  # remove returns
  filter(UnitPrice > 0) %>%                 # remove invalid prices
  mutate(
    InvoiceDate = as_datetime(InvoiceDate),
    Revenue = Quantity * UnitPrice
  )

summary(sales_clean)          # validating the clean sales data
glimpse(sales_clean)
summary(sales_clean$Revenue)

# Export clean sales data into csv file
write.csv(
  sales_clean,
  "data/online_retail_clean.csv",
  row.names = FALSE
)

# Key Metrics

total_revenue <- sales_clean %>%
  summarise(total_revenue = sum(Revenue))

total_revenue

monthly_revenue <- sales_clean %>%
  mutate(month = floor_date(InvoiceDate, "month")) %>%
  group_by(month) %>%
  summarise(monthly_revenue = sum(Revenue))

# Data Visualization

ggplot(monthly_revenue, aes(x = month, y = monthly_revenue)) +
  geom_line() +
  labs(
    title = "Monthly Revenue Trend",
    x = "Month",
    y = "Revenue"
  ) +
  theme_minimal()

# Top Products

top_products <- sales_clean %>%
  group_by(Description) %>%
  summarise(
    total_revenue = sum(Revenue),
    total_quantity = sum(Quantity),
    revenue_per_quantity = sum(Revenue) / sum(Quantity)
  ) %>%
  arrange(desc(total_revenue)) %>%
  slice_head(n = 10)

top_products

ggplot(top_products, aes(x = reorder(Description, total_revenue), y = total_revenue)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 10 Products by Revenue",
    x = "Product",
    y = "Revenue"
  ) +
  theme_minimal()

# Revenue by Country (Geographic Insight)
country_revenue <- sales_clean %>%
  group_by(Country) %>%
  summarise(total_revenue = sum(Revenue)) %>%
  arrange(desc(total_revenue))

country_revenue

# RFM Analysis Customer Segmentation
rfm_data <- sales_clean %>%                       # prepare customer-level data
  group_by(CustomerID) %>%
  summarise(
    last_purchase = max(InvoiceDate),
    frequency = n_distinct(InvoiceNo),
    monetary = sum(Revenue),
    .groups = "drop"
  )

analysis_date <- max(sales_clean$InvoiceDate)     # use most recent date as reference

rfm_data <- rfm_data %>%                          # calculate recency
  mutate(
    recency = as.numeric(difftime(analysis_date, last_purchase, units = "days"))
  )

rfm_scores <- rfm_data %>%                        # rfm quartile scores
  mutate(
    r_score = ntile(-recency, 4),                 # lower recency = better
    f_score = ntile(frequency, 4),
    m_score = ntile(monetary, 4)
  )

rfm_scores <- rfm_scores %>%                      # 444 - best customers, 111 - lowest engagement
  mutate(
    rfm_segment = paste(r_score, f_score, m_score, sep = "")
  )

rfm_summary <- rfm_scores %>%
  group_by(rfm_segment) %>%
  summarise(
    customers = n(),
    avg_revenue = mean(monetary),
    est_total_revenue = sum(monetary),
    .groups = "drop"
  ) %>%
  arrange(desc(est_total_revenue))

rfm_summary %>%                                   # Top Customer Segments by Average Revenue
  slice_head(n = 10) %>%
  mutate(
    `Average Revenue` = scales::comma(avg_revenue, accuracy = 1),
    `Calculated Total Revenue` = scales::comma(est_total_revenue, accuracy = 1)
  ) %>%
  select(
    Segment = rfm_segment,
    Customers = customers,
    `Average Revenue`,
    `Calculated Total Revenue`
  ) %>%
  knitr::kable(
    align = "lll",
    caption = "Top Customer Segments by Calculated Total Revenue (RFM Analysis)"
  )

ggplot(rfm_scores, aes(x = frequency, y = monetary)) +
  geom_point(alpha = 0.4) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Customer Frequency vs Monetary Value",
    x = "Number of Purchases",
    y = "Total Revenue"
  ) +
  theme_minimal()
