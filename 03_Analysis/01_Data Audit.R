#Inspect the data 


#Load the libraries we need
library(tidyverse)
library(readr)
library(lubridate)
library(readxl)


#Import my data
customers <- read_xlsx("01_Raw_Data/customer_master.xlsx")
sales <- read_xlsx("01_Raw_Data/ecommerce_sales_customer_analytics.xlsx")
products <- read_xlsx("01_Raw_Data/product_catalog.xlsx")
order_items <- read_xlsx("01_Raw_Data/order_items.xlsx")

#==============================================
#Auditing the Data
#==============================================
#Sales
dim(sales)
names(sales)
str(sales)
summary(sales)

#Customers
dim(customers)
names(customers)
str(customers)
summary(customers)

#Products
dim(products)
names(products)
str(products)
summary(products)

#order_items
dim(order_items)
names(order_items)
str(order_items)
summary(order_items)

#============================================
#Audting Data Part 2
#============================================
#What are the unique values in each Sheet
unique(sales$order_status)
unique(sales$sales_channel)
unique(sales$gender)
unique(sales$customer_segment)
unique(sales$customer_type)
unique(sales$payment_status)
unique(sales$delivery_status)
unique(sales$return_status)

unique(products$product_rating)
unique(products$supplier)
unique(products$brand)
unique(products$product_subcategory)
unique(products$product_category)


#Check suspicious numeric/text columns 
unique(sales$delivery_days) 
unique(sales$estimated_delivery_days) 
unique(sales$customer_rating) 

#Check order_items suspicious columns 
table(is.na(order_items$...13)) 
table(is.na(order_items$...14)) 

unique(order_items$...14)

#Does every customer in the sales sheet exist in the customer master?
#Count number of unique customer in sales and customer master
n_distinct(sales$customer_id)
n_distinct(customers$customer_id)


#Show me the customers in sales that aren't in the customer master
sales %>%
  anti_join(customers, by = "customer_id") %>%
  select(customer_id) %>%
  distinct()

#Show me products in the sales which aren't in the product catalog
order_items %>%
  anti_join(products, by = "product_id") %>%
  select(product_id) %>%
  distinct()

#Is every order inside of sales, appearing in the order_items
sales %>%
  anti_join(order_items,by = "order_id") %>%
  select(order_id) %>%
  distinct()


#Have a look at the is_repeat_customer tab
#Count how many repeat customers we have
table(sales$is_repeat_customer)

#FALSE   TRUE 
#334     137782 

#Lets group the sales based on the customers who made them
sales %>%
  group_by(customer_id) %>%
  summarise(
    orders = n(),
    repeat_flag = first(is_repeat_customer),
    customer_order_count = first(customer_order_count)
  ) %>%
  count(repeat_flag)

#Does the financial info in order_items mathematically agree with the underlying quantities and prices
order_items %>%
  mutate(
    calculated_gross = unit_price * quantity,
    gross_difference = gross_sales - calculated_gross
  ) %>%
  summarise(
    total_rows = n(),
    max_difference = max(abs(gross_difference), na.rm = TRUE),
    mean_difference = mean(abs(gross_difference), na.rm = TRUE),
    rows_with_difference = sum(abs(gross_difference) > 0.01, na.rm = TRUE)
  )

#Does the record discount agree with the stated discount percentage?
order_items %>%
  mutate(
    calculated_discount = gross_sales * discount_percentage,
    discount_difference = calculated_discount - discount_amount
  )%>%
  summarise(
    max_difference = max(abs(discount_difference), na.rm = TRUE),
    mean_difference = mean(abs(discount_difference), na.rm = TRUE),
    rows_with_difference = sum(abs(discount_difference) > 0.01, na.rm = TRUE)
  )

#When the data set contains NA, does it meaning no input or is there a broken value
table(is.na(sales$return_status)) #True would mean empty. Meaning it wasnt returned
table(is.na(sales$coupon_code)) #True would mean no coupon code
table(is.na(sales$campaign_name))
table(is.na(sales$customer_rating))
table(is.na(sales$review_sentiment))



#Do returns line up with order items
table(sales$order_status, is.na(sales$return_status))
table(sales$order_status, sales$return_status, useNA = "ifany")


#===============================================================================
#Auditing the Data Part 3
#===============================================================================
#Is Each row in sales a unique order
nrow(sales)
n_distinct(sales$order_id)

#How many times does each Order Id appear in Sales. (Should be one)
sales %>%
  count(order_id)%>% #Keep rows where the count is greater than one
  filter(n>1)


#Does each Product ID associate with one Product
products %>%
  count(product_id) %>%
  filter(n>1)

#Are Customer IDs unique to one customer
customers %>%
  count(customer_id) %>%
  filter(n>1)

#Does Customer order count agree with actual number of orders
sales %>%
  group_by(customer_id)%>%
  summarise(
    actual_orders = n(),
    recorded_orders = first(customer_order_count)
  ) %>%
  mutate(
    difference = recorded_orders - actual_orders
  )%>%
  summarise(
    max_difference = max(abs(difference)),
    average_difference = mean(abs(difference)),
    min_difference = min(abs(difference)),
    total_difference = sum(abs(difference)),
    customers_with_difference = sum(abs(difference)!= 0)
  )

#Upon inspection, the customer order count is very wrong


#Does the recorded profit agree with revenue and cost info
order_items %>%
  mutate(
    calculated_profit = net_sales - product_cost - shipping_cost,
    profit_difference = calculated_profit - profit
  )%>%
  summarise(
    max_difference = max(abs(profit_difference)),
    mean_difference = mean(abs(profit_difference)),
    total_difference = sum(abs(profit_difference)),
    rows_with_difference = sum(abs(profit_difference) > 0.01, na.rm = TRUE)
    
  )

#Do the gross sales in the Sales sheet match the gross sales in the order sheet
#First group the values in the order_items by order id
#Seems like they dont match so lets check why
reconciliation <- order_items %>%
  group_by(order_id) %>%
  summarise(
    items_gross_sales = sum(gross_sales),
    items_net_sales = sum(net_sales),
    items_profit = sum(profit),
    .groups = "drop"
  ) %>%
  #So we have basically compressed the entire order_items with all its different orders into 1 row
  #So lets combine the one order with its respective order in the sales tap
  left_join(
    sales%>%
      select(order_id, gross_sales, net_sales, profit),
    by = "order_id"
  ) %>%
  
  #Cool, now we have a single table that has both the order_item totals and sales totals
  #Calculate the differences
  mutate(
    sales_gross = as.numeric(gross_sales),
    gross_difference = items_gross_sales - sales_gross,#as.numeric converts it to numbers
    
    sales_net = as.numeric(net_sales),
    net_difference = items_net_sales - sales_net,
    
    sales_profit = as.numeric(profit),
    profit_difference = items_profit - sales_profit
  )
  #now we gotta summaries all that info
  # summarise(
  #   max_gross_difference = max(abs(gross_difference)),
  #   num_orders_with_gross_diff = sum(abs(gross_difference)>0.01, na.rm = TRUE),
  #   total_gross_difference = sum(abs(gross_difference)),
  #   
  #   max_net_sales = max(abs(net_difference)),
  #   orders_net_difference = sum(abs(net_difference) > 0.01, na.rm = TRUE),
  #   
  #   max_profit_difference = max(abs(profit_difference), na.rm = TRUE),
  #   orders_profit_difference = sum(abs(profit_difference) > 0.01, na.rm = TRUE)
  # )

reconciliation %>%
  arrange(desc(abs(gross_difference))) %>%
  select(
    order_id,
    items_gross_sales,
    sales_gross,
    gross_difference,
    items_net_sales,
    sales_net,
    net_difference,
    items_profit,
    sales_profit,
    profit_difference
  ) %>%
  head(10)
View(reconciliation)

#So there is a problem but only 8% percent of orders have this issue
#Therefore lets see if its the discounts that is cause this error
# Check if errors are related to order-level discounts
reconciliation %>%
  left_join(sales %>% select(order_id, discount_amount), by = "order_id") %>%
  mutate(
    has_error = abs(gross_difference) > 0.01,
    has_discount = discount_amount > 0
  ) %>%
  group_by(has_error, has_discount) %>%
  summarise(count = n())

#Seems like its the discounts which are causing errors. We need to understand why

#Test 1
#Are the discounted amounts different between the two tables
#Create a table so we can compare the discounts from the two different tables
discount_check <- 
  order_items %>%
  group_by(order_id)%>%
  summarise(
    items_gross_sales = sum(gross_sales),
    items_discount = sum(discount_amount),
    .groups = "drop"
  )%>%
  left_join(
    sales %>%
      #Convert the strings into numbers
      mutate(
       sales_gross = as.numeric(gross_sales),
       sales_discount = as.numeric(discount_amount)
      )%>%
      select(
        order_id,
        sales_gross,
        sales_discount
      ),
    by = "order_id"
  )%>%
  mutate(
    gross_difference = items_gross_sales - sales_gross,
    discount_difference = items_discount - sales_discount
  )

#Lets see if the discounts are the problems for the tables that have different gross difference
discount_check %>%
  arrange(desc(abs(gross_difference))) %>%
  select(
    order_id,
    items_gross_sales,
    sales_gross,
    gross_difference,
    items_discount,
    sales_discount,
    discount_difference
  ) %>%
  head(10)

#Cool we can see that discount are a problem, and tere is a problem between the gross difference and discounts
#But that isnt the only problem


#Are there any nonsensical values
summary(sales$customer_age)
summary(order_items$quantity)
summary(order_items$discount_percentage)
summary(products$product_rating)

#Any invalid Financial values
summary(order_items$gross_sales)
summary(order_items$net_sales)
summary(order_items$product_cost)
summary(order_items$profit)


#Do we actually have data of 5 Years
sales %>%
  mutate(year = lubridate::year(order_date)) %>%
  count(year)

sales %>%
  mutate(month = lubridate::month(order_date)) %>%
  count(month)

#Lastly understand the Order_Items structure
order_items %>%
  group_by(order_id) %>%
  summarise(
    number_of_items = n(),
    .groups = "drop"
  ) %>%
  summarise(
    total_orders = n(),
    orders_with_multiple_items = sum(number_of_items > 1),
    max_items_in_order = max(number_of_items),
    average_items_per_order = mean(number_of_items)
  )
