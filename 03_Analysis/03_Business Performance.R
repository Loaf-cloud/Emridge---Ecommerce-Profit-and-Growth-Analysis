# ============================================================ 
# E-Commerce Profitability & Growth Analysis 
# Phase 3: Exploratory Data Analysis (EDA) 
# ============================================================ 
# Analyst: Lote 
# Date: 12 September 2026 
# Purpose: Explore the cleaned analytical datasets to identify 
#          patterns, relationships, anomalies, and business 
#          opportunities that will guide the statistical 
#          analysis and modelling phases. 
#  Key Business Questions: 
#     1. Discount & Promotion Strategy 
#     2. Marketing Effectiveness 
#     3. Customer Profitability & Retention 
#     4. Demand & Inventory Planning

# ============================================================
# ANALYTICAL DEFINITIONS
# ============================================================
#
# Establish the definitions that will be used consistently
# throughout the project.
#
# Revenue
#   → Analytical revenue measure used in the project
#
# Profit
#   → Net Sales - Product Cost - Shipping Cost
#
# Profit Margin
#   → Profit / Revenue × 100
#
# Average Order Value (AOV)
#   → Revenue / Number of Orders
#
# Average Profit per Order
#   → Profit / Number of Orders
#
# Return Rate
#   → Returned Orders / Total Orders × 100
#
# Cancellation Rate
#   → Cancelled Orders / Total Orders × 100
#
# Repeat-Customer Rate
#   → Customers with >1 order / Total Customers × 100

# ============================================================ 
# 1. Load Packages 
# ============================================================ 
library(tidyverse)
library(readxl)
library(lubridate)

# ============================================================ 
# 2. Load Clean Analytical Datasets 
# ============================================================ 
orders <- read_csv("02_Clean_Data/orders.csv",
                  show_col_types = FALSE)  #1 row is 1 order

order_items_analysis <- read_csv("02_Clean_Data/order_items_analysis.csv",
                                 show_col_types = FALSE) #Whats in a single order

customer_analysis <- read_csv("02_Clean_Data/customer_analysis.csv",
                              show_col_types = FALSE) #1 row is 1 customer

product_analysis <- read_csv("02_Clean_Data/product_analysis.csv",
                             show_col_types = FALSE) #1 row is 1 product

monthly_demand <- read_csv("02_Clean_Data/monthly_demand.csv",
                           show_col_types = FALSE) #1 row is 1 month

# ============================================================ 
# 3. Confirm Dataset Structure 
# ============================================================ 
#Lets look at the datasets first. Make sure they imported properly
#Check number of rows and columns
dim(orders)
dim(order_items_analysis)
dim(customer_analysis)
dim(product_analysis)
dim(monthly_demand)

#Check col names
names(orders)
names(order_items_analysis)
names(customer_analysis)
names(product_analysis)
names(monthly_demand)

#Check data types
str(orders)
str(order_items_analysis)
str(product_analysis)
str(monthly_demand)

#Look at the first few observations
orders%>%
  head(5)%>%
  print(width = Inf)

#Look at the last few observations
orders%>%
  tail(5)%>%
  print(width = Inf)

#Summary
summary(orders)
summary(order_items_analysis)
summary(product_analysis)
summary(monthly_demand)
# ============================================================ 
# 4. Overall Business Performance 
# ============================================================
# Examine overall revenue, profit, orders, units sold, 
# average order value, and profit margin. 

# Purpose: 
# Establish a baseline understanding of the business 
# before investigating individual drivers.

#Overall revenue of the business
orders%>%
  summarise(
    total_orders       = n_distinct(order_id),
    total_customers    = n_distinct(customer_id),
    total_units        = sum(quantity),
    total_revenue      = sum(net_sales),
    total_profit       = sum(profit),
    profit_margin_pct  = total_profit / total_revenue * 100,
    avg_order_value    = mean(net_sales),
    avg_profit_per_order = mean(profit),
    avg_units_per_order  = mean(quantity),
  ) %>%
  print(width = Inf)

#Customer Profitability 
orders%>%
  group_by(customer_id)%>%
  select(customer_id,
         order_id,
         net_sales,
         profit)%>%
  summarise(
    total_customer_orders = n_distinct(order_id),
    total_customer_revenue = sum(net_sales),
    total_customer_profit      = sum(profit),
    customer_profit_margin_pct  = total_customer_profit / total_customer_revenue * 100,
    customer_avg_order_value    = mean(net_sales),
    customer_avg_profit_per_order = mean(profit)
  )%>%
  print(width =Inf)

#Operational KPIs
orders %>%
  summarise(
    return_rate               = mean(was_returned) * 100,
    cancellation_rate         = mean(order_status == "Cancelled") * 100,
    avg_delivery_days         = mean(delivery_days, na.rm = TRUE),
    on_time_delivery_rate     = mean(delivery_status == "On Time") * 100,
    avg_customer_rating       = mean(customer_rating, na.rm = TRUE),
    review_rate               = mean(review_provided) * 100,
    coupon_usage_rate         = mean(used_coupon) * 100,
    campaign_attribution_rate = mean(has_campaign) * 100
  ) %>%
  print(width = Inf)

# ============================================================ 
# 5. Time-Based Performance 
# ============================================================ 
# Examine trends in revenue, profit, orders, and units over time. 
# Questions: 
#   - Is the business growing? 
#   - Is growth consistent or volatile? 
#   - Are there seasonal patterns? 
#   - Are revenue and profit moving together?

# Key analytical idea:
# Revenue growth does not necessarily imply improved
# profitability.

#Yearly summary
monthly_demand%>%
  group_by(order_year)%>%
  summarise(
    yearly_profit = sum(profit),
    yearly_orders = sum(orders),
    yearly_revenue = sum(revenue),
    yearly_units = sum(units),
    yearly_margins = yearly_profit/yearly_revenue *100,
    aov = yearly_revenue / yearly_orders,
    .groups = "drop"
  ) 

#Monthly summary
monthly_demand%>%
  group_by(order_year, order_month)%>%
  summarise(
    monthly_profit = sum(profit),
    monthly_orders = sum(orders),
    monthly_revenue = sum(revenue),
    .groups = "drop"
    
  )%>%
  print(width = Inf, n = Inf)

#Seasonal patterns 
monthly_demand %>%
  group_by(order_month) %>%
  summarise(
    avg_orders = mean(orders),
    min_orders = min(orders),
    max_orders = max(orders),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_orders))

#Profit margin across different months
monthly_demand %>%
  mutate(margin = profit / revenue * 100) %>%
  group_by(order_month) %>%
  summarise(
    avg_margin = mean(margin),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_margin))

#Year over year growth rate
monthly_demand %>%
  group_by(order_year) %>%
  summarise(
    revenue = sum(revenue),
    profit  = sum(profit),
    orders  = sum(orders),
    units   = sum(units),
    .groups = "drop"
  ) %>%
  mutate(
    revenue_yoy = (revenue / lag(revenue) - 1) * 100,
    profit_yoy  = (profit  / lag(profit)  - 1) * 100,
    orders_yoy  = (orders  / lag(orders)  - 1) * 100,
    units_yoy   = (units   / lag(units)   - 1) * 100
  ) %>%
  print(width = Inf)
  

#Look for outliers in revenue
monthly_demand%>%
  mutate(
    revenue_z = (revenue - mean(revenue))/sd(revenue)
  )%>%
  arrange(desc(revenue_z))%>%
  head(10)%>%
  print(width = Inf)

#Monthly comparisons with other months
monthly_demand%>%
  select(order_year, order_month, orders)%>%
  pivot_wider( #Turns rows into columns
    names_from =order_year,
    values_from = orders)%>%
  arrange(order_month)

# For orders
monthly_demand %>%
  group_by(order_month) %>%
  summarise(
    min_orders = min(orders),
    max_orders = max(orders),
    avg_orders = mean(orders),
    range_pct  = (max_orders - min_orders) / avg_orders * 100,
    .groups = "drop"
  ) %>%
  arrange(order_month)

#For margin
monthly_demand%>%
  mutate(
    margin_percentage = profit/revenue*100
  )%>%
  select(order_year, order_month, margin_percentage)%>%
  pivot_wider(
    names_from = order_year,
    values_from = margin_percentage
  )%>%
  arrange(order_month)

# - Revenue flat across 5 years (±2%)
# - No YoY growth
# - Seasonal: Nov/Dec = 2.2× Feb volume
# - Margins stable at ~43% yearly
# - Two low-margin periods: Nov/Dec (~34%) and July (~40%)
# - Seasonality is structurally stable — same pattern every year


# ============================================================ 
# 6. Discount & Promotion Exploration 
# ============================================================ 
# Examine the relationship between discount levels, 
# sales volume, revenue, and profitability. 

# Questions: 
# - Which discount levels generate the most sales? 
#So which band has the most orders
order_items_analysis%>%
  count(discount_band)%>%
  mutate(
    pct = n / sum(n) *100
  )%>%
  arrange(discount_band)

# - Which discount levels generate the most profit? 
order_items_analysis %>%
  group_by(discount_band) %>%
  summarise(
    items_sold   = n(),
    total_units  = sum(quantity),
    avg_units    = mean(quantity),
    total_revenue = sum(gross_sales),
    .groups = "drop"
  ) %>%
  arrange(discount_band)

# - Does increasing the discount appear to increase demand? 
order_items_analysis %>%
  group_by(discount_band) %>%
  summarise(
    total_profit   = sum(profit),
    total_revenue  = sum(net_sales),
    total_cost     = sum(product_cost),
    .groups = "drop"
  ) %>%
  mutate(
    profit_margin = total_profit / total_revenue * 100,
    profit_per_item = total_profit / n()
  ) %>%
  arrange(discount_band)
#- At what discount levels does profitability deteriorate? 
order_items_analysis %>%
  group_by(discount_band) %>%
  summarise(
    avg_margin     = mean(profit_margin, na.rm = TRUE),
    median_margin  = median(profit_margin, na.rm = TRUE),
    avg_discount   = mean(discount_percent_num, na.rm = TRUE),
    item_count     = n(),
    .groups = "drop"
  ) %>%
  arrange(discount_band)

#Are discounts higher in December and November
orders%>%
  group_by(order_month)%>%
  summarise(
    avg_discount_amount = mean(discount_amount/gross_sales * 100, na.rm = TRUE),
    avg_margin = mean(profit/net_sales * 100, na.rm = TRUE),
    .groups = "drop"
  )%>%
  arrange(order_month)%>%
  print(width = Inf)

#Discount by Category
order_items_analysis%>%
  group_by(product_category, discount_band)%>%
  summarise(
    avg_margin = mean(profit_margin, na.rm = TRUE),
    .groups = "drop"
  )%>%
  pivot_wider(
    names_from = discount_band,
    values_from = avg_margin
  )%>%
  arrange(product_category)%>%
  print(width = Inf)

#Discount concentration
order_items_analysis %>%
  left_join(
    orders %>% select(order_id, order_month),
    by = "order_id"
  ) %>%
  mutate(q4 = order_month %in% c(11, 12)) %>%
  group_by(product_category, q4) %>%
  summarise(
    avg_discount = mean(discount_percent_num, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from  = q4,
    values_from = avg_discount
  ) %>%
  arrange(product_category) %>%
  print(width = Inf)

# NOTE: # Exploratory relationships do not establish causation. 
# Statistical testing/modelling will be used later where appropriate. 

# - 87% of items sold with a discount
# - 10–20% band = 33% of items (default)
# - Basket size flat below 20% discount (1.88 units)
# - Margin cliff at 30%+ (42% → 24%)
# - Q4 discount avg = 27% vs 10% baseline
# - Category tolerance varies: Grocery holds 37% at 30%+, Electronics collapses to 5%

#=============================================================
# 7. Marketing Effectiveness 
# ============================================================ 
# Compare marketing channels and campaigns. 
# Questions: 

# - Number of orders from each channel 
orders%>%
  count(marketing_channel, sort = TRUE)%>%
  mutate(percentage = n/sum(n)*100)

# - Which channels generate the most revenue? 
orders%>%
  group_by(marketing_channel)%>%
  summarise(
    total_orders    = n(),
    total_revenue   = sum(net_sales),
    total_profit    = sum(profit),
    avg_order_value = mean(net_sales),
    avg_profit      = mean(profit),
    margin_pct      = total_profit / total_revenue * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(total_revenue))

# - Are some channels associated with higher-value customers? 
# -- See the channel  loyalty 
orders%>%
  group_by(marketing_channel)%>%
  summarise(
    avg_CLT = mean(customer_lifetime_value, na.rm = TRUE),
    avg_actual_value = mean(net_sales * actual_order_count, na.rm = TRUE),
    .groups = "drop"
  )%>%
  arrange(desc(avg_CLT))

# -- customer frequency
orders%>%
  select(customer_id,marketing_channel,actual_order_count)%>%
  group_by(marketing_channel)%>%
  summarise(
    number_customers = n_distinct(customer_id),
    repeat_rate = mean(actual_order_count>1) *100,
    avg_orders_per_customer = mean(actual_order_count),
    .groups = "drop"
  )%>%
  arrange(desc(repeat_rate))

## -- Do differeent marketing channels bring different types of customers
orders%>%
 count(marketing_channel, customer_segment)%>%
  pivot_wider(
    names_from = customer_segment,
    values_from = n
  )%>%
  arrange(marketing_channel)

# - Does campaign participation appear to affect performance? 
orders%>%
  filter(has_campaign)%>%
  group_by(marketing_channel, campaign_name)%>%
  summarise(
    orders = n(),
    revenue = sum(net_sales),
    profit = sum(profit),
    aov = mean(net_sales),
    margin = sum(profit) / sum(net_sales) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(profit))

#Is there correlation between coupons and a discovery channel
orders%>%
  group_by(marketing_channel)%>%
  summarise(
    did_use_coupon = sum(used_coupon == TRUE),
    didnt_use_coupon = sum(used_coupon == FALSE),
    coupon_usage_rate = mean(used_coupon) * 100,
    avg_discount = mean(discount_amount / gross_sales * 100, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(coupon_usage_rate))

#Does order value differ by channel
orders %>%
  group_by(marketing_channel) %>%
  summarise(
    p25 = quantile(net_sales, 0.25),
    p50 = quantile(net_sales, 0.50),
    p75 = quantile(net_sales, 0.75),
    .groups = "drop"
  )
  

# NOTE: 
# Channel performance should be interpreted carefully because 
# observed differences may be influenced by customer mix, 
# product mix, discounts, or other factors. 

## Section 7 — Marketing Effectiveness

# ### 7.1 Channel Volume
# Ten marketing channels were identified, ranging from 4,080 orders 
# (YouTube) to 27,742 orders (Organic Search). Organic Search alone 
# accounts for 20.1% of all orders.
# 
# ### 7.2 Channel Quality
# Channels were compared on seven quality dimensions:
#   - Average order value
# - Profit margin
# - Customer lifetime value
# - Repeat rate
# - Orders per customer
# - Customer segment mix
# - Coupon dependency
# - Order value distribution (quartiles)
# 
# **All ten channels were statistically indistinguishable on every 
# quality metric.**
#   
#   | Metric | Range Across Channels |
#   |--------|----------------------|
#   | AOV | R1,386 – R1,401 |
#   | Margin | 42.8% – 43.2% |
#   | CLV | R8,947 – R9,030 |
#   | Repeat rate | 99.4% – 99.9% |
#   | Orders per customer | 6.47 – 6.54 |
#   | Coupon usage | 19.8% – 20.3% |
#   | Segment mix | ~10% Business / 55% Consumer / 25% Premium / 10% VIP (across all) |
#   | Median order value | R1,018 – R1,049 |
#   
#   ### 7.3 Campaign-Level Analysis
#   The same pattern holds at campaign level. Campaigns differ in 
# volume but not in quality metrics.
# 
# ### 7.4 Finding
# The dataset does not contain meaningful channel-attribution signal.
# Channel appears as a label rather than a driver of value.
# 
# ### 7.5 Interpretation
# This is unusual for real-world e-commerce data. In authentic 
# datasets, marketing channels reliably produce distinguishable 
# customer profiles:
#   - Paid search attracts price-sensitive shoppers
# - Referral brings high-trust customers
# - Affiliates bring discount-hunters
# - Organic search brings researchers
# 
# The absence of any such differentiation here is consistent with 
# the dataset's other synthetic characteristics (uniform yearly 
# totals, 99% repeat rates, etc.).

# ### 7.6 Implication
# Marketing channel analysis is documented as a dataset limitation 
# rather than presented as a business finding. The absence of 
# channel signal means that no channel-investment recommendation 
# can be supported by this dataset.

# ============================================================ 
# 8. Customer Profitability & Retention 
# ============================================================ 
# Examine customer-level revenue, profit, order frequency, 
# customer segments, and repeat behaviour. 

# Questions: 
# - Customer summary
customer_analysis%>%
  summarise(
    total_customers         = n(),
    total_orders            = sum(orders),
    total_revenue           = sum(revenue),
    total_profit            = sum(profit),
    avg_orders_per_customer = mean(orders),
    median_orders_per_customer = median(orders),
    avg_revenue_per_customer = mean(revenue),
    median_revenue_per_customer = median(revenue),
    avg_profit_per_customer = mean(profit),
    median_profit_per_customer = median(profit),
    avg_aov                 = mean(average_order_value)
  ) %>%
  print(width = Inf)


# - Which customer segments generate the most profit? 
orders%>%
  group_by(customer_segment)%>%
  summarise(
    total_orders = n(),
    total_customers = n_distinct(customer_id),
    
    total_revenue = sum(net_sales),
    total_profit = sum(profit),
    profit_margin = total_profit/total_revenue *100,
    
    .groups = "drop"
  )

customer_analysis%>%
  group_by(customer_segment)%>%
  summarise(
    customers          = n(),
    total_revenue      = sum(revenue),
    total_profit       = sum(profit),
    avg_revenue        = mean(revenue),
    median_revenue     = median(revenue),
    avg_profit         = mean(profit),
    median_profit      = median(profit),
    avg_orders         = mean(orders),
    avg_aov            = mean(average_order_value),
    margin_pct         = total_profit / total_revenue * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(total_profit)) %>%
  print(width = Inf)
  
# - Are repeat customers more profitable? 
customer_analysis%>%
  mutate(
    customer_type = if_else(orders>1, "Repeat", "One-time")
  )%>%
  group_by(customer_type)%>%
  summarise(
    customers       = n(),
    total_revenue   = sum(revenue),
    total_profit    = sum(profit),
    avg_revenue     = mean(revenue),
    median_revenue  = median(revenue),
    avg_profit      = mean(profit),
    median_profit   = median(profit),
    avg_orders      = mean(orders),
    avg_aov         = mean(average_order_value),
    margin_pct      = total_profit / total_revenue * 100,
    .groups = "drop"
  ) %>%
  print(width = Inf)

# - How does order frequency relate to customer profitability? 
customer_analysis%>%
  mutate(
    order_bucket = case_when(
      orders == 1 ~ "1 order",
      orders <= 3 ~ "2-3 orders",
      orders <= 5 ~ "4-5 orders",
      orders <= 10 ~ "6-10 orders",
      TRUE ~ "10+ orders"
    )
  )%>%
  group_by(order_bucket)%>%
  summarise(
    customers      = n(),
    total_revenue  = sum(revenue),
    total_profit   = sum(profit),
    avg_revenue    = mean(revenue),
    avg_profit     = mean(profit),
    avg_aov        = mean(average_order_value),
    margin_pct     = total_profit / total_revenue * 100,
    .groups = "drop"
  ) %>%
  arrange(order_bucket) %>%
  print(width = Inf)
  
# - Are there high-revenue but low-profit customers? 
# Top 100 by revenue
top_rev <- customer_analysis %>%
  arrange(desc(revenue)) %>%
  slice(1:100) %>%
  summarise(
    group = "Top 100 by Revenue",
    avg_revenue = mean(revenue),
    avg_profit  = mean(profit),
    avg_margin  = mean(profit / revenue * 100),
    avg_orders  = mean(orders)
  )

# Top 100 by profit
top_prof <- customer_analysis %>%
  arrange(desc(profit)) %>%
  slice(1:100) %>%
  summarise(
    group = "Top 100 by Profit",
    avg_revenue = mean(revenue),
    avg_profit  = mean(profit),
    avg_margin  = mean(profit / revenue * 100),
    avg_orders  = mean(orders)
  )

bind_rows(top_rev, top_prof) %>% print(width = Inf)

# - Are there high-profit customer groups worth targeting?
# Cumulative share of profit by customer rank
pareto <- customer_analysis %>%
  arrange(desc(profit)) %>%
  mutate(
    rank             = row_number(),
    pct_customers    = rank / n() * 100,
    cumulative_profit = cumsum(profit),
    total_profit     = sum(profit),
    pct_profit       = cumulative_profit / total_profit * 100
  )

# What % of profit comes from top 10%, 20%, 50% of customers?
pareto %>%
  slice(round(c(0.10, 0.20, 0.50, 0.80, 1.00) * n())) %>%
  select(pct_customers, pct_profit) %>%
  print(width = Inf)

# Analyse:
#   - Active customers
#   - Orders per customer
#   - Revenue per customer
#   - Profit per customer
#   - AOV
#   - Repeat purchasing
#   - Customer concentration

# Investigate the distribution of customer economic value.

# Potential analysis:
#   - Top 10% of customers
#   - Top 20% of customers
#   - Bottom 20% of customers
#   - Cumulative percentage of profit
#   - Pareto-style concentration

# IMPORTANT:
# Averages may hide substantial differences between customers.
# Distributional analysis is therefore important.



# ============================================================
# 9.ORDER & PURCHASING BEHAVIOUR
# ============================================================

# BUSINESS QUESTION:
# Order level summary
orders %>%
  summarise(
    total_orders          = n(),
    total_units           = sum(quantity),
    total_revenue         = sum(net_sales),
    total_profit          = sum(profit),
    avg_order_value       = mean(net_sales),
    median_order_value    = median(net_sales),
    avg_order_profit      = mean(profit),
    median_order_profit   = median(profit),
    avg_units_per_order   = mean(quantity),
    median_units_per_order = median(quantity),
    margin_pct            = total_profit / total_revenue * 100
  ) %>%
  print(width = Inf)

# Order value distribution
orders %>%
  summarise(
    p10 = quantile(net_sales, 0.10),
    p25 = quantile(net_sales, 0.25),
    p50 = quantile(net_sales, 0.50),
    p75 = quantile(net_sales, 0.75),
    p90 = quantile(net_sales, 0.90),
    p99 = quantile(net_sales, 0.99)
  ) %>%
  print(width = Inf)

# Units per order distribution
orders %>%
  summarise(
    p10 = quantile(quantity, 0.10),
    p25 = quantile(quantity, 0.25),
    p50 = quantile(quantity, 0.50),
    p75 = quantile(quantity, 0.75),
    p90 = quantile(quantity, 0.90),
    p99 = quantile(quantity, 0.99)
  ) %>%
  print(width = Inf)

# Average order value over time 
orders %>%
  group_by(order_year) %>%
  summarise(
    orders    = n(),
    revenue   = sum(net_sales),
    avg_order = mean(net_sales),
    avg_units = mean(quantity),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Purchase behaviour by month
orders %>%
  group_by(order_month) %>%
  summarise(
    orders    = n(),
    aov       = mean(net_sales),
    avg_units = mean(quantity),
    .groups = "drop"
  ) %>%
  arrange(order_month) %>%
  print(width = Inf)

# Analyse:
#   - Order value distribution
#   - Profit per order distribution
#   - Units per order
#   - Orders per customer
#   - Purchase frequency
#   - AOV over time
#   - Units per order over time

# Investigate whether growth is associated with:
#   - More customers
#   - More purchases from existing customers
#   - Larger orders
#   - More units per order

# - Orders are right-skewed (mean R1,393 vs median R1,028)
# - Basket sizes are unusually high (P50 = 5 units, P10 = 2)
# - AOV slowly declining (-1.8% over 5 years)
# - Basket size slowly declining (6.14 → 6.07 units)
# 
# - Q4 and July show a distinct pattern:
#   - Basket size rises (5.5 → 7.4 units, +35%)
# - AOV rises slightly (+6%)
# - Margin collapses (-13 pp)
# 
# - Interpretation: Q4 volume is discount-driven, not value-driven
# - This confirms the Section 6 finding and adds a behavioural dimension
# 
# - The mechanism: customers buy MORE units, but at LOWER margin,
# meaning extra volume is bought with discounts

# ============================================================
# 10. GEOGRAPHIC Performance
# ============================================================
#
# BUSINESS QUESTION:
# "Where is the business performing?"

# --Performance by Country
orders %>%
  group_by(customer_country) %>%
  summarise(
    orders       = n(),
    customers    = n_distinct(customer_id),
    revenue      = sum(net_sales),
    profit       = sum(profit),
    margin_pct   = profit / revenue * 100,
    aov          = mean(net_sales),
    avg_units    = mean(quantity),
    return_rate  = mean(was_returned) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(revenue)) %>%
  print(width = Inf)

#Performance by Region
orders %>%
  group_by(region) %>%
  summarise(
    orders       = n(),
    customers    = n_distinct(customer_id),
    revenue      = sum(net_sales),
    profit       = sum(profit),
    margin_pct   = profit / revenue * 100,
    aov          = mean(net_sales),
    avg_units    = mean(quantity),
    return_rate  = mean(was_returned) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(revenue)) %>%
  print(width = Inf)

#Performance by state only top 15 states
orders%>%
  group_by(customer_state)%>%
  summarise(
    orders     = n(),
    revenue    = sum(net_sales),
    profit     = sum(profit),
    margin_pct = profit / revenue * 100,
    aov        = mean(net_sales),
    .groups = "drop"
  )%>%
  arrange(desc(revenue))%>%
  slice(1:15)%>%
  print(width = Inf)

#Performance by sales channel
orders %>%
  group_by(sales_channel) %>%
  summarise(
    orders       = n(),
    customers    = n_distinct(customer_id),
    revenue      = sum(net_sales),
    profit       = sum(profit),
    margin_pct   = profit / revenue * 100,
    aov          = mean(net_sales),
    avg_units    = mean(quantity),
    return_rate  = mean(was_returned) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(revenue)) %>%
  print(width = Inf)

#Is geographical differences influenced by discounting
orders %>%
  group_by(customer_country) %>%
  summarise(
    avg_discount = mean(discount_amount / gross_sales * 100, na.rm = TRUE),
    margin       = mean(profit / net_sales * 100, na.rm = TRUE),
    .groups = "drop"
  )
# IMPORTANT:
# Observed differences do not automatically imply causation.
#
# Example:
# If Channel A has higher profit than Channel B, this does
# not prove that Channel A causes higher profitability.
#
# Differences may be associated with:
#   - Customer mix
#   - Product mix
#   - Discounts
#   - Order size
#   - Geography
#   - Other factors
#
# Deeper modelling will be considered in later phases.

# ============================================================ 
# 11. Product Performance 
# ============================================================ 
# Examine product-level sales, units, revenue, profit, 
# and profitability. 

# Questions: 
# - Which products drive revenue? 
# - Which products drive profit? 
# - Which products sell frequently but generate little profit? 
# - Which products have high margins but low demand? 
# - Are certain categories or brands consistently stronger? 

#Product catalogue summary
product_analysis %>%
  summarise(
    total_products         = n(),
    total_revenue          = sum(revenue),
    total_profit           = sum(profit),
    total_units            = sum(units_sold),
    avg_revenue_per_product = mean(revenue),
    median_revenue_per_product = median(revenue),
    avg_profit_per_product  = mean(profit),
    median_profit_per_product = median(profit),
    avg_margin              = mean(profit_margin),
    median_margin           = median(profit_margin),
    min_margin              = min(profit_margin),
    max_margin              = max(profit_margin)
  ) %>%
  print(width = Inf)

#Top 15 products by revenue
product_analysis%>%
  arrange(desc(revenue)) %>%
  slice(1:15) %>%
  select(product_name, product_category, brand,
         units_sold, revenue, profit, profit_margin) %>%
  print(width = Inf)

#Top 15 products by profit
product_analysis%>%
  arrange(desc(profit))%>%
  slice(1:15)%>%
  select(product_name, product_category,brand,
         units_sold, revenue, profit, profit_margin) %>%
  print(width = Inf)

#Bottom products
# Products with lowest profit
product_analysis %>%
  arrange(profit) %>%
  slice(1:15) %>%
  select(product_name, product_category, brand,
         units_sold, revenue, profit, profit_margin) %>%
  print(width = Inf)

# How many products have negative profit?
product_analysis %>%
  summarise(
    profitable_products   = sum(profit > 0),
    unprofitable_products = sum(profit <= 0),
    pct_unprofitable      = mean(profit <= 0) * 100
  )

#Product concentration
product_pareto <- product_analysis%>%
  arrange(desc(profit))%>%
  mutate(
    rank = row_number(),
    percentage_product = rank/n()*100,
    cum_profit = cumsum(profit),
    total_profit = sum(profit),
    pentage_profit = cum_profit/total_profit*100
  )

product_pareto %>%
  slice(round(c(0.10, 0.20, 0.50, 0.80, 1.00) * n())) %>%
  select(percentage_product, pentage_profit) %>%
  print(width = Inf)

# Revenue and profit by category (already done in Section 6.7, but here at product level)
product_analysis %>%
  group_by(product_category) %>%
  summarise(
    products  = n_distinct(product_id),
    revenue   = sum(revenue),
    profit    = sum(profit),
    units     = sum(units_sold),
    margin    = profit / revenue * 100,
    avg_margin_per_product = mean(profit_margin),
    .groups = "drop"
  ) %>%
  arrange(desc(profit)) %>%
  print(width = Inf)

# Top 10 brands by profit
product_analysis %>%
  group_by(brand) %>%
  summarise(
    products = n(),
    revenue  = sum(revenue),
    profit   = sum(profit),
    margin   = profit / revenue * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(profit)) %>%
  slice(1:10) %>%
  print(width = Inf)

# Top 5 suppliers by profit
order_items_analysis %>%
  group_by(supplier) %>%
  summarise(
    actual_products = n_distinct(product_id),
    orders          = n_distinct(order_id),
    revenue  = sum(net_sales),
    profit   = sum(profit),
    margin   = profit / revenue * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(profit)) %>%
  print(width = Inf)

#Why do some products have lower profit margins
order_items_analysis %>%
  group_by(product_id, product_name, product_category) %>%
  summarise(
    avg_discount = mean(discount_percent_num, na.rm = TRUE),
    avg_margin   = mean(profit_margin, na.rm = TRUE),
    avg_price    = mean(unit_price, na.rm = TRUE),
    total_units  = sum(quantity),
    .groups = "drop"
  ) %>%
  summarise(
    correlation_discount_margin = cor(avg_discount, avg_margin, use = "complete.obs"),
    correlation_price_margin    = cor(avg_price, avg_margin, use = "complete.obs"),
    correlation_units_margin    = cor(total_units, avg_margin, use = "complete.obs")
  )
# ============================================================ 
# 12. Demand & Inventory Exploration 
# ============================================================ 
# Examine demand patterns across time, products, 
# categories, and other relevant dimensions. 

# Questions: 
# - What does demand look like over time?
# - Are there seasonal patterns? 
# - Which products/categories show the strongest demand? 
# - Which products show volatile demand? 
# - Are there potential forecasting opportunities? 

# What does demand look like every month
monthly_demand%>%
  summarise(
    n_months = n(),
    total_orders = sum(orders),
    total_units = sum(units),
    total_profit = sum(profit),
    total_revenue = sum(revenue),
    
    avg_monthly_orders  = mean(orders),
    avg_monthly_units   = mean(units),
    min_monthly_orders  = min(orders),
    max_monthly_orders  = max(orders),
    sd_monthly_orders   = sd(orders),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Demand by catagory
category_seasonality <- order_items_analysis %>%
  left_join(
    orders %>% select(order_id, order_month),
    by = "order_id"
  ) %>%
  group_by(product_category, order_month) %>%
  summarise(units = sum(quantity), .groups = "drop") %>%
  group_by(product_category) %>%
  mutate(pct_of_annual = units / sum(units) * 100) %>%
  ungroup() %>%
  filter(order_month %in% c(1, 6, 11, 12)) %>%
  select(product_category, order_month, pct_of_annual) %>%
  pivot_wider(
    names_from  = order_month,
    values_from = pct_of_annual,
    names_prefix = "month_"
  ) %>%
  arrange(desc(month_12))

print(category_seasonality, width = Inf)

#Demand concentration
monthly_demand %>%
  group_by(order_month) %>%
  summarise(
    avg_monthly_units = mean(units),
    pct_of_annual     = sum(units) / sum(monthly_demand$units) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(pct_of_annual)) %>%
  print(width = Inf)

#Inventory Implications
# What capacity buffer would be needed for Q4?
monthly_demand %>%
  mutate(
    month_type = if_else(order_month %in% c(11, 12), "Q4", "Baseline")
  ) %>%
  group_by(month_type) %>%
  summarise(
    avg_units = mean(units),
    max_units = max(units),
    .groups = "drop"
  ) %>%
  mutate(
    uplift_pct = (avg_units / lag(avg_units) - 1) * 100
  ) %>%
  print(width = Inf)

#Do some products have unstable demand


# 12.6 (CORRECTED) — Product demand volatility over time
# Step 1: Aggregate units sold per product per month
product_monthly <- order_items_analysis %>%
  left_join(
    orders %>% select(order_id, order_year, order_month),
    by = "order_id"
  ) %>%
  group_by(product_id, product_name, product_category, order_year, order_month) %>%
  summarise(
    monthly_units = sum(quantity),
    .groups = "drop"
  )

# Step 2: Build a complete product × month grid
all_products <- product_monthly %>%
  distinct(product_id, product_name, product_category)

all_months <- product_monthly %>%
  distinct(order_year, order_month)

product_month_grid <- all_products %>%
  crossing(all_months) %>%
  left_join(
    product_monthly %>%
      select(product_id, order_year, order_month, monthly_units),
    by = c("product_id", "order_year", "order_month")
  ) %>%
  mutate(
    monthly_units = replace_na(monthly_units, 0)
  )

# Step 3: Compute volatility metrics per product
product_demand_volatility <- product_month_grid %>%
  group_by(product_id, product_name, product_category) %>%
  summarise(
    total_units   = sum(monthly_units),
    avg_monthly   = mean(monthly_units),
    sd_monthly    = sd(monthly_units),
    cv_monthly    = sd_monthly / avg_monthly,
    min_monthly   = min(monthly_units),
    max_monthly   = max(monthly_units),
    zero_months   = sum(monthly_units == 0),
    active_months = sum(monthly_units > 0),
    .groups = "drop"
  )

# 1. Highest-volume products
product_demand_volatility %>%
  arrange(desc(total_units)) %>%
  slice(1:15) %>%
  print(width = Inf)

# 2. Most volatile products (high CV)
product_demand_volatility %>%
  filter(total_units > 100) %>%
  arrange(desc(cv_monthly)) %>%
  slice(1:15) %>%
  print(width = Inf)

# 3. Most stable products (low CV)
product_demand_volatility %>%
  filter(total_units > 100) %>%
  arrange(cv_monthly) %>%
  slice(1:15) %>%
  print(width = Inf)

# 4. High-volume AND high-volatility (hard to forecast)
product_demand_volatility %>%
  filter(total_units > median(total_units)) %>%
  arrange(desc(cv_monthly)) %>%
  slice(1:15) %>%
  print(width = Inf)

# 5. High-volume AND stable (easy to forecast)
product_demand_volatility %>%
  filter(total_units > median(total_units)) %>%
  arrange(cv_monthly) %>%
  slice(1:15) %>%
  print(width = Inf)

# Product demand trends over time
product_demand_trends <- product_month_grid %>%
  # Create a time index (1 through 60)
  mutate(time_index = (order_year - 2021) * 12 + order_month) %>%
  group_by(product_id, product_name, product_category) %>%
  summarise(
    total_units = sum(monthly_units),
    trend_slope = coef(lm(monthly_units ~ time_index))[2],
    .groups = "drop"
  ) %>%
  mutate(
    trend_pct_annual = (trend_slope * 12) / (total_units / 60) * 100
  )

# Fastest growing
product_demand_trends %>%
  filter(total_units > 100) %>%
  arrange(desc(trend_slope)) %>%
  slice(1:15) %>%
  print(width = Inf)

# Fastest declining
product_demand_trends %>%
  filter(total_units > 100) %>%
  arrange(trend_slope) %>%
  slice(1:15) %>%
  print(width = Inf)

#Category Level Demand
category_volatility <- product_month_grid %>%
  group_by(product_category, order_year, order_month) %>%
  summarise(category_monthly_units = sum(monthly_units), .groups = "drop") %>%
  group_by(product_category) %>%
  summarise(
    avg_monthly    = mean(category_monthly_units),
    sd_monthly     = sd(category_monthly_units),
    cv_monthly     = sd_monthly / avg_monthly,
    .groups = "drop"
  ) %>%
  arrange(desc(cv_monthly))

print(category_volatility, width = Inf)

# ============================================================ 
# 13. Relationships Between Key Variables 
# ============================================================ 
# Explore relationships between variables that may explain 
# business performance. 

# Examples: 
# - Discount vs quantity 
order_items_analysis%>%
  summarise(
    correlation_discount_quantity = cor(discount_percent_num, quantity,
                                        use = "complete.obs")
  )%>%
  print(width = Inf)

# - Discount vs profit margin 
order_items_analysis%>%
  summarise(
    correlation_discount_margin = cor(discount_percent_num, profit_margin,
                                        use = "complete.obs")
  )%>%
  print(width = Inf)

# - Marketing channel vs profit 
orders %>%
  group_by(marketing_channel) %>%
  summarise(
    avg_profit_per_order = mean(profit),
    avg_margin           = mean(profit / net_sales) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(avg_profit_per_order)) %>%
  print(width = Inf)

# - Customer frequency vs profit 
customer_analysis %>%
  summarise(
    cor_orders_profit = cor(orders, profit, use = "complete.obs"),
    cor_orders_revenue = cor(orders, revenue, use = "complete.obs"),
    cor_orders_aov = cor(orders, average_order_value,
                         use = "complete.obs")
  ) %>%
  print(width = Inf)

# - Product rating vs sales
order_items_analysis %>%
  group_by(product_id) %>%
  summarise(
    avg_rating = mean(product_rating, na.rm = TRUE),
    revenue    = sum(net_sales),
    profit     = sum(profit),
    units_sold = sum(quantity),
    .groups = "drop"
  ) %>%
  summarise(
    cor_rating_revenue = cor(avg_rating, revenue, use = "complete.obs"),
    cor_rating_profit  = cor(avg_rating, profit,  use = "complete.obs"),
    cor_rating_units   = cor(avg_rating, units_sold, use = "complete.obs")
  )


# - Delivery performance vs customer rating 
orders %>%
  group_by(delivery_status) %>%
  summarise(
    avg_customer_rating = mean(customer_rating, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_customer_rating)) %>%
  print(width = Inf)

# Price vs margin
order_items_analysis %>%
  summarise(
    cor_price_margin = cor(unit_price, profit_margin,
                           use = "complete.obs")
  ) %>%
  print(width = Inf)

# Shipping cost vs order value
orders %>%
  summarise(
    cor_shipping_order_value = cor(shipping_cost, net_sales,
                                   use = "complete.obs")
  ) %>%
  print(width = Inf)
# NOTE: 
# Correlation/association does not imply causation. 


# 13.x — Additional relationships
# --- Discount relationships ---
order_items_analysis %>%
  summarise(
    cor_discount_revenue = cor(discount_percent_num, net_sales, use = "complete.obs"),
    cor_discount_profit  = cor(discount_percent_num, profit,    use = "complete.obs")
  )

# --- Shipping relationships ---
orders %>%
  summarise(
    cor_shipping_margin = cor(shipping_cost, profit / net_sales, use = "complete.obs")
  )

# --- Order size relationships ---
orders %>%
  summarise(
    cor_units_profit  = cor(quantity, profit,             use = "complete.obs"),
    cor_units_aov     = cor(quantity, net_sales,          use = "complete.obs"),
    cor_units_margin  = cor(quantity, profit / net_sales, use = "complete.obs")
  )

# --- Customer-level relationships ---
customer_analysis %>%
  summarise(
    cor_age_profit       = cor(customer_age, profit, use = "complete.obs"),
    cor_age_orders       = cor(customer_age, orders, use = "complete.obs"),
    cor_acqcost_profit   = cor(customer_acquisition_cost, profit, use = "complete.obs")
  )

# --- Returns relationships ---
orders %>%
  group_by(was_returned) %>%
  summarise(
    orders      = n(),
    avg_profit  = mean(profit),
    avg_margin  = mean(profit / net_sales * 100),
    avg_aov     = mean(net_sales),
    avg_rating  = mean(customer_rating, na.rm = TRUE),
    avg_discount = mean(discount_amount / gross_sales * 100, na.rm = TRUE),
    .groups = "drop"
  )

# --- Coupon relationships ---
orders %>%
  group_by(used_coupon) %>%
  summarise(
    orders     = n(),
    avg_units  = mean(quantity),
    avg_aov    = mean(net_sales),
    avg_margin = mean(profit / net_sales * 100),
    return_rate = mean(was_returned) * 100,
    .groups = "drop"
  )

# --- Campaign relationships ---
orders %>%
  group_by(has_campaign) %>%
  summarise(
    orders     = n(),
    avg_aov    = mean(net_sales),
    avg_margin = mean(profit / net_sales * 100),
    .groups = "drop"
  )

# --- Demand relationships ---
monthly_demand %>%
  summarise(
    cor_units_revenue = cor(units, revenue, use = "complete.obs"),
    cor_units_profit  = cor(units, profit,  use = "complete.obs"),
    cor_units_margin  = cor(units, profit / revenue, use = "complete.obs")
  )


# ============================================================ 
# 14. Investigate Anomalies & Outliers 
# ============================================================ 
# Identify unusual observations that may materially affect 
# conclusions. 

# Examples: 
# - Extremely high-value orders 
# - Extremely high/low discounts
# - Negative-profit orders 
# - Unusually high quantities 
# - Unusual customer behaviour 

# Determine whether observations represent: 
# 1. Genuine business behaviour 
# 2. Data quality issues 
# 3. Legitimate but influential observations 

# Order value outliers
orders %>%
  summarise(
    min_order = min(net_sales),
    p01       = quantile(net_sales, 0.01),
    p99       = quantile(net_sales, 0.99),
    max_order = max(net_sales),
    n_above_p99_5 = sum(net_sales > quantile(net_sales, 0.995)),
    .groups = "drop"
  ) %>%
  print(width = Inf)

#Profit outliers (negative and extreme positive)
orders %>%
  summarise(
    min_profit    = min(profit),
    p01           = quantile(profit, 0.01),
    p99           = quantile(profit, 0.99),
    max_profit    = max(profit),
    loss_orders   = sum(profit < 0),
    pct_loss      = mean(profit < 0) * 100,
    .groups = "drop"
  ) %>%
  print(width = Inf)

#Customer revenue outliers
customer_analysis %>%
  summarise(
    min_revenue = min(revenue),
    p01         = quantile(revenue, 0.01),
    p99         = quantile(revenue, 0.99),
    max_revenue = max(revenue),
    n_above_p99 = sum(revenue > quantile(revenue, 0.99)),
    .groups = "drop"
  ) %>%
  print(width = Inf)

#Discount extremes
order_items_analysis %>%
  summarise(
    max_discount      = max(discount_percent_num),
    n_above_50        = sum(discount_percent_num > 50),
    pct_above_50      = mean(discount_percent_num > 50) * 100,
    max_discount_amt  = max(discount_amount),
    .groups = "drop"
  ) %>%
  print(width = Inf)

#Negative-profit orders x discount
orders %>%
  mutate(
    discount_pct = if_else(
      gross_sales > 0,
      discount_amount / gross_sales * 100,
      NA_real_
    ),
    discount_bracket = case_when(
      discount_pct == 0   ~ "No discount",
      discount_pct < 10   ~ "0-10%",
      discount_pct < 20   ~ "10-20%",
      discount_pct < 30   ~ "20-30%",
      TRUE                ~ "30%+"
    )
  ) %>%
  group_by(discount_bracket) %>%
  summarise(
    orders      = n(),
    loss_orders = sum(profit < 0),
    loss_rate   = mean(profit < 0) * 100,
    avg_profit  = mean(profit),
    .groups = "drop"
  ) %>%
  print(width = Inf)


#Extreme discounts by category
order_items_analysis %>%
  group_by(product_category) %>%
  summarise(
    lines                  = n(),
    extreme_discount_lines = sum(discount_percent_num > 50),
    extreme_discount_rate  = mean(discount_percent_num > 50) * 100,
    avg_margin             = mean(profit_margin, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(extreme_discount_rate)) %>%
  print(width = Inf)

#Extreme discounts by month
  order_items_analysis %>%
    left_join(
      orders %>% select(order_id, order_month),
      by = "order_id"
    ) %>%
    group_by(order_month) %>%
    summarise(
      lines                  = n(),
      extreme_discount_lines = sum(discount_percent_num > 50),
      extreme_discount_rate  = mean(discount_percent_num > 50) * 100,
      avg_discount           = mean(discount_percent_num, na.rm = TRUE),
      avg_margin             = mean(profit_margin, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(order_month) %>%
    print(width = Inf)

# ============================================================
# Return anomaly investigation
# ============================================================

# Basic check
orders %>%
  group_by(was_returned) %>%
  summarise(
    orders          = n(),
    avg_discount    = mean(discount_amount / gross_sales * 100, na.rm = TRUE),
    median_discount = median(discount_amount / gross_sales * 100, na.rm = TRUE),
    p90_discount    = quantile(discount_amount / gross_sales * 100, 0.90, na.rm = TRUE),
    avg_profit      = mean(profit),
    avg_margin      = mean(profit / net_sales * 100),
    avg_aov         = mean(net_sales),
    avg_units       = mean(quantity),
    .groups = "drop"
  ) %>%
  print(width = Inf)

# Distribution of discount for returned orders
orders %>%
  filter(was_returned) %>%
  summarise(
    min_discount   = min(discount_amount / gross_sales * 100, na.rm = TRUE),
    p25            = quantile(discount_amount / gross_sales * 100, 0.25, na.rm = TRUE),
    p50            = quantile(discount_amount / gross_sales * 100, 0.50, na.rm = TRUE),
    p75            = quantile(discount_amount / gross_sales * 100, 0.75, na.rm = TRUE),
    p90            = quantile(discount_amount / gross_sales * 100, 0.90, na.rm = TRUE),
    max_discount   = max(discount_amount / gross_sales * 100, na.rm = TRUE),
    .groups = "drop"
  )

# Discount bracket × return rate
orders %>%
  mutate(
    discount_bracket = case_when(
      discount_amount == 0        ~ "No discount",
      discount_amount / gross_sales < 0.10 ~ "0-10%",
      discount_amount / gross_sales < 0.20 ~ "10-20%",
      discount_amount / gross_sales < 0.30 ~ "20-30%",
      TRUE                        ~ "30%+"
    )
  ) %>%
  group_by(discount_bracket) %>%
  summarise(
    orders      = n(),
    return_rate = mean(was_returned) * 100,
    avg_profit  = mean(profit),
    .groups = "drop"
  ) %>%
  arrange(discount_bracket) %>%
  print(width = Inf)

# ============================================================
# Return status structure
# ============================================================

orders %>%
  count(was_returned, return_status, sort = TRUE) %>%
  print(width = Inf)

# ============================================================
# Return status × discount
# ============================================================

orders %>%
  mutate(
    discount_pct = if_else(
      gross_sales > 0,
      discount_amount / gross_sales * 100,
      NA_real_
    )
  ) %>%
  group_by(return_status) %>%
  summarise(
    orders = n(),
    return_flag_rate = mean(was_returned) * 100,
    avg_discount = mean(discount_pct, na.rm = TRUE),
    median_discount = median(discount_pct, na.rm = TRUE),
    avg_profit = mean(profit),
    avg_margin = mean(profit / net_sales * 100, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(orders)) %>%
  print(width = Inf)

# ============================================================
# Returned orders by year
# ============================================================

orders %>%
  group_by(order_year) %>%
  summarise(
    orders = n(),
    return_rate = mean(was_returned) * 100,
    no_discount_rate = mean(discount_amount == 0) * 100,
    .groups = "drop"
  )


#============================================================ 
# 15. Business Questions for Statistical Analysis 
# ===========================================================
# Convert important exploratory findings into specific, 
# testable questions for Phase 4. 
# Question 1: 

# Question 2: 

# Question 3: 

# Question 4: 

# Question 5: 


# ============================================================ 
# STATUS 
# ============================================================ 
# Phase 3 is complete when: 
#- Major business performance patterns have been explored 
# - Important relationships have been identified 
# - Major anomalies/outliers have been investigated 
# - Potential confounding factors have been considered 
# - Statistical/modeling opportunities have been identified 
# - Findings have been translated into specific business questions 
# ============================================================
# END OF PHASE 3
# ============================================================