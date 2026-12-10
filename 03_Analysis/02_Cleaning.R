# ============================================================
# E-Commerce Profitability & Growth Analysis
# Phase 2: Data Cleaning
# ============================================================

# Analyst: Lote
# Date: 8 September 2026
# Purpose: Transform audited raw data into reliable,
#          analysis-ready datasets.

# ============================================================
# 1. Load Packages
# ============================================================
library(tidyverse)
library(lubridate) #used for date and time handling
library(janitor) #For data cleaning
library(readxl)


# ============================================================
# 2. Load Raw Data
# ============================================================
customers <- read_xlsx("01_Raw_Data/customer_master.xlsx")
sales <- read_xlsx("01_Raw_Data/ecommerce_sales_customer_analytics.xlsx")
products <- read_xlsx("01_Raw_Data/product_catalog.xlsx")
order_items <- read_xlsx("01_Raw_Data/order_items.xlsx")

#Create duplicates of the data. We dont want to work on the raw data
customers_clean <-  customers
sales_clean <- sales
products_clean <- products 
order_items_clean <- order_items


# ============================================================
# 3. Standardise Column Names
# ============================================================
sales_clean <- sales_clean %>%
  clean_names()

customers_clean <- customers_clean %>%
  clean_names()

products_clean <- products_clean %>%
  clean_names()

order_items_clean <- order_items_clean %>%
  clean_names()

#check the names to see if it worked
names(sales_clean)
names(customers_clean)
names(products_clean)
names(order_items_clean)



# ============================================================
# 4. Fix Data Types
# ============================================================
#Lets fix the data types in sales
sales_clean <- sales_clean %>%
  mutate(
    gross_sales = as.numeric(gross_sales),
    discount_amount = as.numeric(discount_amount),
    tax_amount = as.numeric(tax_amount),
    shipping_cost = as.numeric(shipping_cost),
    net_sales = as.numeric(net_sales),
    product_cost = as.numeric(product_cost),
    profit = as.numeric(profit),
    profit_margin_percentage = as.numeric(profit_margin_percentage),
    
    customer_lifetime_value = as.numeric(customer_lifetime_value),
    customer_rating = as.numeric(customer_rating),
    
    delivery_days = as.numeric(delivery_days),
    estimated_delivery_days = as.numeric(estimated_delivery_days)
    
  )

str(sales_clean)

#Fix data types in product
products_clean <- products_clean %>%
  mutate(
    unit_price = as.numeric(unit_price),
    product_cost = as.numeric(product_cost),
    product_rating = as.numeric(product_rating)
  )
  
str(products_clean)


#Fix types in Customers
customers_clean <- customers_clean%>%
  mutate(
    customer_acquisition_cost = as.numeric(customer_acquisition_cost)
  )
str(customers_clean)

# ============================================================
# 5. Fix Encoding Issues
# ============================================================
#Products - Brand names
products_clean <- products_clean %>%
  mutate(
    brand = str_replace_all(brand, "Ã©", "é"),
    brand = str_replace_all(brand, "Ã¼", "ü")
  )

#Sales - State names
sales_clean <- sales_clean %>%
  mutate(
    customer_state = str_replace_all(customer_state, "Ã¼", "ü")
  )

# ============================================================
# 6. Remove Useless Columns
# ============================================================

# The audit identified two useless trailing columns in the
# original order_items dataset.
#
# After import + clean_names(), order_items_clean contains
# 12 columns, meaning those columns are no longer present.
#
# Therefore, no removal is required here.



# ============================================================
# 7. Investigate Financial Reconciliation
# ============================================================
#Lets aggregate every single order
order_financials <- order_items_clean%>%
  group_by(order_id)%>%
  summarise(
    item_gross_sales = sum(gross_sales, na.rm = TRUE),
    item_discount = sum(discount_amount, na.rm = TRUE),
    item_tax = sum(tax_amount, na.rm = TRUE),
    item_shipping = sum(shipping_cost, na.rm = TRUE),
    item_net_sales = sum(net_sales, na.rm = TRUE),
    item_product_cost = sum(product_cost, na.rm = TRUE),
    item_profit = sum(profit, na.rm = TRUE),
    item_quantity = sum(quantity, na.rm = TRUE),
    .groups = "drop"
  )
  
#Lets compare them to the values in the sales coloumn
financial_reconciliation <- sales_clean%>%
  select(
    order_id,
    gross_sales,
    discount_amount,
    tax_amount,
    shipping_cost,
    net_sales,
    product_cost,
    profit,
    quantity
  )%>%
  left_join(
    order_financials,
    by = "order_id"
  )%>%
  mutate(
    gross_sales_difference = gross_sales - item_gross_sales,
    discount_difference    = discount_amount - item_discount,
    tax_difference         = tax_amount - item_tax,
    shipping_difference    = shipping_cost - item_shipping,
    net_sales_difference   = net_sales - item_net_sales,
    product_cost_difference = product_cost - item_product_cost,
    profit_difference      = profit - item_profit,
    quantity_difference    = quantity - item_quantity
  )

#Lets see how many values are different
financial_reconciliation%>%
  summarise(
    total_orders = n(),
    gross_sales_mismatches = sum(abs(gross_sales_difference) >0.01),
    discount_mismatches = sum(abs(discount_difference) >0.01),
    tax_mismatches = sum(abs(tax_difference) >0.01),
    shipping_mismatches = sum(abs(shipping_difference) > 0.01),
    net_sales_mismatches = sum(abs(net_sales_difference) > 0.01),
    
    profit_mismatches = sum(abs(profit_difference) > 0.01),
    quantity_mismatches = sum(quantity_difference != 0)
  )%>%
  print(width = Inf)


#Lets inspect where the differences lie
#Lets see if the problem lies in the order status
financial_reconciliation%>%
  mutate(
    mismatch = 
      abs(gross_sales_difference) >0.01 | #This returns true if anyone are true
      abs(net_sales_difference) > 0.01 |
      abs(profit_difference) >0.01 
  )%>% #Join them to the sales col
  left_join(
    sales_clean %>%
      select(order_id, order_status),
    by = "order_id"
  )%>%
  group_by(order_status)%>%
  summarise(
    orders        = n(),
    mismatches    = sum(mismatch),
    mismatch_rate = mean(mismatch),
    .groups = "drop"
  ) %>%
  print(width = Inf)

#Seems like its not related to the order status
#Lets check if its by year
financial_reconciliation %>%
  mutate(
    year = year(sales_clean$order_date[match(order_id, sales_clean$order_id)]),
    mismatch =
      abs(gross_sales_difference) > 0.01 |
      abs(net_sales_difference) > 0.01 |
      abs(profit_difference) > 0.01
  ) %>%
  group_by(year) %>%
  summarise(
    orders        = n(),
    mismatches    = sum(mismatch),
    mismatch_rate = mean(mismatch),
    .groups = "drop"
  ) %>%
  print(width = Inf)
  
#Also not influenced by the year


#Lets look at the largest mismatches
financial_reconciliation %>%
  arrange(desc(abs(profit_difference))) %>%
  select(
    order_id,
    gross_sales_difference,
    discount_difference,
    tax_difference,
    shipping_difference,
    net_sales_difference,
    product_cost_difference,
    profit_difference
  ) %>%
  head(20) %>%
  print(width = Inf)


#Investigate the largest order
sales_clean%>%
  filter(order_id == "ORD-301238") %>%
  select(
    order_id,
    quantity,
    gross_sales,
    discount_amount,
    tax_amount,
    shipping_cost,
    net_sales,
    product_cost,
    profit
  )%>%
  print(width = Inf)

order_items_clean %>%
  filter(order_id == "ORD-301238") %>%
  select(
    order_id,
    product_id,
    quantity,
    unit_price,
    gross_sales,
    discount_amount,
    tax_amount,
    shipping_cost,
    net_sales,
    product_cost,
    profit
  ) %>%
  print(width = Inf)

# FINDING: Financial Reconciliation Failure
# 
# EVIDENCE:
#   - 11,226 of 138,116 orders (8.1%) have mismatched financial values
# between sales and order_items.
# - Mismatch rate is uniform across order statuses (7.8%–8.2%)
# and years (8.0%–8.3%).
# - Quantity mismatch count (11,226) equals gross_sales mismatch
# count exactly, indicating quantities are the root difference.
# - Inspection of ORD-301238: sales reports 8 units / R2,620 gross;
# order_items reports 20 units / R13,126 gross across 9 product lines.
# - No arithmetic relationship exists between the two tables for
# mismatched orders.
# 
# INTERPRETATION:
#   - sales and order_items were generated independently, not derived
# from one another.
# - This is a data generation artefact, not a fixable business issue.
# 
# DECISION:
#   - Adopt order_items as the source of truth for all financial metrics.
# - Use sales for order metadata (dates, status, channel, delivery,
#                                 returns, ratings).
# - Document reconciliation failure as a known limitation of the dataset.


# ============================================================
# 8. Recalculate Customer Order Counts
# ============================================================
#Quick check to determine if the problem is still there
sales_clean %>%
  group_by(customer_id)%>%
  summarise(
    calc_customer_order_count = n(),
    table_customer_order = first(customer_order_count)
  )%>%
  mutate(
    difference = table_customer_order - calc_customer_order_count
  )%>%
  summarise(
    numdiffernces = sum(abs(difference)!= 0),
    maxdifference = max(difference)
  )

#Get actual counts
actual_customer_orders <- sales_clean%>%
  group_by(customer_id)%>%
  summarise(
    actual_order_count = n_distinct(order_id),
    .groups = "drop"
  )

#Replace them
sales_clean <- sales_clean %>%
  #delete the previous customer sales
  select(-customer_order_count)%>%
  #add the new sales
  left_join(
    actual_customer_orders,
    by = "customer_id"
  )
# ============================================================
# 9. Handle Missing Values
# ============================================================
#Make no return as false
#Count number of no returns
  table(is.na(sales_clean$return_status))

#Make a coloumn to determine if returned
sales_clean <- sales_clean%>%
  mutate(
    was_returned = 
      if_else(
        return_status == "Returned",
        TRUE, 
        FALSE, 
        missing = FALSE
      )
    
  )
  
table(sales_clean$was_returned)

#Same thing for coupons
#First just do a count to see if we used a coupon
table(is.na(sales_clean$coupon_code))

#Make a coloumn for if we used a coupon
sales_clean <- sales_clean%>%
  mutate(
    used_coupon = 
      if_else(
        is.na(coupon_code),
        FALSE,
        TRUE,
      )
  )

#Check if it worked
table(sales_clean$used_coupon)

#Campaign Attribution
#Check how many customers actually have campaigns
table(is.na(sales_clean$campaign_name))

sales_clean <- sales_clean%>%
  mutate(
    has_campaign = 
      if_else(
        is.na(campaign_name),
        FALSE,
        TRUE,
        missing = FALSE
      )
  )

#Check if it worked
table(sales_clean$has_campaign)



#Did they leave a review
sales_clean <- sales_clean %>%
  mutate(
    review_provided =
      if_else(
        is.na(customer_rating),
        FALSE,
        TRUE
      )
  )

# ============================================================
# 10. Standardise Categorical Variables
# ============================================================
#Clean that right quick
sales_clean <- sales_clean%>%
  mutate(
    across(
      where(is.character),
      ~ str_squish(.x)
    )
  )

customers_clean <- customers_clean %>%
  mutate(
    across(
      where(is.character),
      ~ str_squish(.x)
    )
  )

products_clean <- products_clean %>%
  mutate(
    across(
      where(is.character),
      ~ str_squish(.x)
    )
  )

order_items_clean <- order_items_clean %>%
  mutate(
    across(
      where(is.character),
      ~ str_squish(.x)
    )
  )


# ============================================================
# 11. Investigate Suspicious Records
# ============================================================
#Investigate negative profit
summary(sales_clean$profit)

sales_clean%>%
  filter(profit < 0)%>%
  summarise(
    loss_making_orders = n(),
    minimum_profit = min(profit)
  )

#Investigate the discounts
summary(order_items_clean$discount_percentage)
range(order_items_clean$discount_percentage, na.rm = TRUE)

#Investigate quantities
summary(sales_clean$quantity)
summary(order_items_clean$quantity)

#Investigate Delivery
summary(sales_clean$delivery_days)
summary(sales_clean$estimated_delivery_days)


#Investigate financial values
summary(sales_clean$gross_sales)
summary(sales_clean$net_sales)
summary(sales_clean$profit)

# ============================================================
# 12. Create Analytical Variables
# ============================================================
#Create time variable 
sales_clean <- sales_clean%>%
  mutate(
    order_year = year(order_date),
    order_month = month(order_date),
    order_month_name = month(order_date, label = TRUE, abbr = FALSE),
    order_week= week(order_date),
    order_day = day(order_date),
    day_of_week = wday(order_date, label = TRUE, abbr = FALSE)
  )

#Create Discount Bands
order_items_clean <- order_items_clean %>%
  mutate(
    discount_percent_num = discount_percentage * 100,   # Convert 0.15 → 15
    discount_band = case_when(
      discount_percent_num == 0 ~ "0%",
      discount_percent_num > 0 & discount_percent_num < 5 ~ "0–5%",
      discount_percent_num >= 5 & discount_percent_num < 10 ~ "5–10%",
      discount_percent_num >= 10 & discount_percent_num < 20 ~ "10–20%",
      discount_percent_num >= 20 & discount_percent_num < 30 ~ "20–30%",
      discount_percent_num >= 30 ~ "30%+",
      TRUE ~ NA_character_
    )
  )

#Create profit margins
order_items_clean <- order_items_clean%>%
  mutate(
    profit_margin = 
      if_else(
      net_sales != 0,
      profit / net_sales *100,
      NA_real_
    )
  )

# Check time variables
sales_clean %>%
  select(order_date, order_year, order_month, order_month_name,
         order_week, order_day, day_of_week) %>%
  head(10) %>%
  print(width = Inf)

# Check discount bands
order_items_clean %>%
  count(discount_band)

# Check profit margin
summary(order_items_clean$profit_margin)

# ============================================================
# 13. Build Analytical Datasets
# ============================================================

#Orders
#Has a grain of 1 row per order
orders <- sales_clean %>%
  # Drop the unreliable sales financial columns
  select(
    -gross_sales,
    -discount_amount,
    -tax_amount,
    -shipping_cost,
    -net_sales,
    -product_cost,
    -profit,
    -profit_margin_percentage,
    -quantity
  ) %>%
  # Add in the correct item-level aggregates
  left_join(
    order_financials %>%
      rename(
        gross_sales    = item_gross_sales,
        discount_amount = item_discount,
        tax_amount      = item_tax,
        shipping_cost   = item_shipping,
        net_sales       = item_net_sales,
        product_cost    = item_product_cost,
        profit          = item_profit,
        quantity        = item_quantity
      ),
    by = "order_id"
  )

#Items in the order
#Has a grain of 1 row is 1 product
order_items_analysis <- order_items_clean%>%
  #add along the details from the products
  left_join(
    products_clean,
    by = "product_id"
  )

# Check for column name collisions
names(order_items_analysis)

# Drop redundant and garbage columns
order_items_analysis <- order_items_analysis %>%
  select(
    -unit_price.y,
    -product_cost.y,
    #-`if_else(net_sales != 0, profit/net_sales * 100, NA_real_)`
  ) %>%
  rename(
    unit_price   = unit_price.x,
    product_cost = product_cost.x
  )

 # order_items_clean <- order_items_clean %>%
 #   select(
 #     -`if_else(net_sales != 0, profit/net_sales * 100, NA_real_)`
 #  )


names(order_items_analysis)
str(order_items_analysis)

#Customer-level databset
customer_analysis <- orders%>%
  group_by(customer_id)%>%
  summarise(
    orders = n_distinct(order_id),
    revenue = sum(net_sales, na.rm = TRUE),
    profit = sum(profit, na.rm = TRUE),
    average_order_value = mean(net_sales, na.rm = TRUE),
    average_profit_per_order = mean(profit, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(customers_clean, by = "customer_id")

#Product level dataset
product_analysis <- order_items_analysis%>%
  group_by(product_id,
           product_name,
           product_category,
           product_subcategory,
           brand
  ) %>%
  summarise(
    units_sold = sum(quantity, na.rm = TRUE),
    revenue    = sum(net_sales, na.rm = TRUE),
    profit     = sum(profit, na.rm = TRUE),
    average_selling_price =
      weighted.mean(unit_price, quantity, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    profit_margin =
      if_else(
        revenue != 0,
        profit / revenue * 100,
        NA_real_
      )
  )

#Monthly Demand dataset
monthly_demand <- orders%>%
  group_by(order_year, order_month) %>%
  summarise(
    orders  = n_distinct(order_id),
    units   = sum(quantity, na.rm = TRUE),
    revenue = sum(net_sales, na.rm = TRUE),
    profit  = sum(profit, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    date = make_date(order_year, order_month, 1)
  ) %>%
  arrange(date)


# Row counts
nrow(orders)               # expect 138,116
nrow(order_items_analysis) # expect 397,569
nrow(customer_analysis)    # expect 24,911
nrow(product_analysis)     # expect 1,175
nrow(monthly_demand)       # expect 60 (5 years × 12 months)

# Check grain (each row is unique at its level)
orders             %>% summarise(rows = n(), unique = n_distinct(order_id))
customer_analysis  %>% summarise(rows = n(), unique = n_distinct(customer_id))
product_analysis   %>% summarise(rows = n(), unique = n_distinct(product_id))
monthly_demand     %>% summarise(rows = n(), unique = n_distinct(date))

# Preview monthly_demand
head(monthly_demand)
tail(monthly_demand)
# ============================================================
# 14. Validate Cleaned Data
# ============================================================
#Count the rows
dim(sales_clean)
dim(customers_clean)
dim(products_clean)
dim(order_items_clean)


#Look at the unique identifiers
sales_clean %>%
  summarise(
    rows = n(),
    unique_orders = n_distinct(order_id)
  )

customers_clean %>%
  summarise(
    rows = n(),
    unique_customers = n_distinct(customer_id)
  )

products_clean %>%
  summarise(
    rows = n(),
    unique_products = n_distinct(product_id)
  )


#Make sure the tables are still aligned
#All orders in sales appear in order items
sales_clean%>%
  anti_join(
    order_items_clean,
    by = "order_id"
  )%>%
  nrow()


#All customers appear in customer manager
sales_clean%>%
  anti_join(
    customers_clean,
    by = "customer_id"
  )%>%
  nrow()

#items in the order sheets appears in the products sheet
order_items_clean%>%
  anti_join(
    products_clean,
    by = "product_id"
    )%>%
  nrow()



#Check financial formulas
order_items_clean %>%
  summarise(
    gross_sales_error =
      max(
        abs(quantity * unit_price - gross_sales),
        na.rm = TRUE
      ),
    profit_error =
      max(
        abs(net_sales - product_cost - shipping_cost - profit),
        na.rm = TRUE
      )
  )

#Customer order count validation
sales_clean %>%
  group_by(customer_id) %>%
  summarise(
    reported = first(actual_order_count),
    computed = n_distinct(order_id),
    matches  = reported == computed,
    .groups = "drop"
  ) %>%
  summarise(
    total_customers = n(),
    mismatches = sum(!matches)
  )

#Look for duplicate analytical records
orders %>%
  summarise(
    rows = n(),
    unique_orders = n_distinct(order_id)
  )


customer_analysis %>%
  summarise(
    rows = n(),
    unique_customers = n_distinct(customer_id)
  )


product_analysis %>%
  summarise(
    rows = n(),
    unique_products = n_distinct(product_id)
  )


"actual_order_count" %in% names(orders)

orders %>%
  summarise(
    orders_revenue      = sum(net_sales, na.rm = TRUE),
    orders_profit       = sum(profit, na.rm = TRUE),
    orders_product_cost = sum(product_cost, na.rm = TRUE),
    orders_quantity     = sum(quantity, na.rm = TRUE)
  )

order_items_clean %>%
  summarise(
    items_revenue      = sum(net_sales, na.rm = TRUE),
    items_profit       = sum(profit, na.rm = TRUE),
    items_product_cost = sum(product_cost, na.rm = TRUE),
    items_quantity     = sum(quantity, na.rm = TRUE)
  )


orders %>%
  summarise(
    revenue_difference =
      sum(net_sales, na.rm = TRUE) -
      sum(order_items_clean$net_sales, na.rm = TRUE),
    
    profit_difference =
      sum(profit, na.rm = TRUE) -
      sum(order_items_clean$profit, na.rm = TRUE),
    
    product_cost_difference =
      sum(product_cost, na.rm = TRUE) -
      sum(order_items_clean$product_cost, na.rm = TRUE),
    
    quantity_difference =
      sum(quantity, na.rm = TRUE) -
      sum(order_items_clean$quantity, na.rm = TRUE)
  )


# STATUS: COMPLETE
#
# Validation confirmed:
# - Row counts preserved
# - Primary identifiers remain unique
# - Referential integrity intact
# - Financial formulas remain valid
# - Customer order counts correctly recalculated
# - Analytical dataset grains are correct
# - Financial totals preserved during aggregation
# - No evidence of accidental duplication or data loss
#
# Data is ready for export and analysis.
# ============================================================

# ============================================================
# 15. Export Clean Data
# ============================================================

# Export cleaned source tables
write_csv(sales_clean,          "02_Clean_Data/sales_clean.csv")
write_csv(customers_clean,      "02_Clean_Data/customers_clean.csv")
write_csv(products_clean,       "02_Clean_Data/products_clean.csv")
write_csv(order_items_clean,    "02_Clean_Data/order_items_clean.csv")

# Export analytical datasets
write_csv(orders,               "02_Clean_Data/orders.csv")
write_csv(order_items_analysis, "02_Clean_Data/order_items_analysis.csv")
write_csv(customer_analysis,    "02_Clean_Data/customer_analysis.csv")
write_csv(product_analysis,     "02_Clean_Data/product_analysis.csv")
write_csv(monthly_demand,       "02_Clean_Data/monthly_demand.csv")

# Save analytical datasets as RDS
saveRDS(
  list(
    orders = orders,
    order_items_analysis = order_items_analysis,
    customer_analysis = customer_analysis,
    product_analysis = product_analysis,
    monthly_demand = monthly_demand
  ),
  "02_Clean_Data/analytical_datasets.rds"
)

# Verify
list.files("02_Clean_Data")

# Read exported orders back in
orders_test <- read_csv("02_Clean_Data/orders.csv", show_col_types = FALSE)

# Compare to in-memory version
orders_test %>%
  summarise(
    rows = n(),
    unique_orders = n_distinct(order_id),
    revenue = sum(net_sales, na.rm = TRUE),
    profit = sum(profit, na.rm = TRUE)
  )

orders %>%
  summarise(
    rows = n(),
    unique_orders = n_distinct(order_id),
    revenue = sum(net_sales, na.rm = TRUE),
    profit = sum(profit, na.rm = TRUE)
  )