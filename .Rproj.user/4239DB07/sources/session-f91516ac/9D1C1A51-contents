# ============================================================ 
# E-Commerce Profitability & Growth Analysis 
# PHASE 4 — MODEL 1
# DISCOUNT OPTIMISATION BY PRODUCT CATEGORY
# ============================================================ 
# Analyst: Lote 
# Date: 3 Novemeber 2026

# CENTRAL BUSINESS QUESTION:
# What discount level maximises expected profit for each
# product category?
#
# PRIMARY OBJECTIVE:
# Estimate how different discount strategies affect expected
# profitability, accounting for the relationship between
# discounts and observed purchasing quantities.
#
# SECONDARY OBJECTIVES:
# 1. Understand historical discount patterns.
# 2. Examine the relationship between discounts and profit.
# 3. Establish whether sufficient discount variation exists.
# 4. Estimate quantity response to discount.
# 5. Estimate expected profit under alternative discount levels.
# 6. Compare optimal discount strategies across categories.
# 7. Quantify uncertainty and assess model reliability.
#
# IMPORTANT ANALYTICAL LIMITATIONS:
# - The dataset is observational, not experimental.
# - Observed quantities are conditional on completed purchases.
# - Discount associations are not automatically causal.
# - One base price per product limits pure price-elasticity
#   analysis.
#

# ----------------------------------------------------------

# 0. SETUP AND CONFIGURATION
# Load packages.
install.packages(c("broom", "lmtest", "sandwich"))
install.packages("MASS")
install.packages("ordinal")

library(tidyverse) #Used for data manipulation
library(lubridate) #Dates and time handling
library(broom) #Converts statistical model outputs into dataframes
library(lmtest) #Test for liner regression models
library(sandwich) #Provides standard errors for regression models
library(MASS) #Used for ordinal reg
library(ordinal)
library(dplyr)


# 0.1 DATA SOURCE
# Grain:
# One observation represents one product line within an order.
data <- read_csv("02_Clean_Data/order_items_analysis.csv",
                 show_col_types = FALSE) #Whats in a single order

orders <- read_csv("02_Clean_Data/orders.csv",
                   show_col_types = FALSE)  #1 row is 1 order
# ----------------------------------------------------------
# 2. Discount variation

# Objective:
# Establish whether products have experienced different
# discount levels over the observation period.


# 2.1 Discount distribution between categories
#Just want to see if variation in the discounts by category 
data%>%
  group_by(product_category, discount_band)%>%
  summarise(
    numLines = n(),
  )%>%
  group_by(product_category)%>%
  mutate(
    numLines_Cat = sum(numLines),
    percentage = numLines/numLines_Cat * 100
  )%>%
  print(n = Inf)
  

# 2.2 Discount distribution within products
data%>%
  group_by(product_id)%>%
  summarise(
    avgDiscountPer = mean(discount_percent_num),
    minDiscountPerc = min(discount_percent_num),
    MaxDiscountPerc = max(discount_percent_num),
    sdDiscountPerc = sd(discount_percent_num)
    )%>%
  summary()

#2.3 Look at discount variation across time
#First we are going to add time to the data so we can make comparisions
data_time <-
  data%>%
  left_join(
    orders%>%
      select(order_id, order_date),
    by = "order_id"
  )

#Now we will look at how variation differes based on the month
data_time%>%
  group_by(floor_date(order_date, "month"))%>%
  summarise(
    avgDiscountPer = mean(discount_percent_num),
    minDiscountPerc = min(discount_percent_num),
    MaxDiscountPerc = max(discount_percent_num),
    sdDiscountPerc = sd(discount_percent_num)
  )%>%summary()
#The median < mean which means there are values pulling up the average
#so lets look into that

data_time%>%
  group_by(floor_date(order_date, "month"))%>%
  summarise(
    avgDiscountPer = mean(discount_percent_num),
    minDiscountPerc = min(discount_percent_num),
    MaxDiscountPerc = max(discount_percent_num),
    sdDiscountPerc = sd(discount_percent_num)
  )%>%
arrange(desc(avgDiscountPer))
#Seems to be novemeber and december months so we shall have to keep that 
#in mind when modeling

#Lastly lets make sure whether all products experience change in discounting
#based on the month 
data_time%>%
  group_by(product_id, floor_date(order_date, "month"))%>%
  summarise(
    avgDiscountPer = mean(discount_percent_num),
    minDiscountPerc = min(discount_percent_num),
    MaxDiscountPerc = max(discount_percent_num),
    sdDiscountPerc = sd(discount_percent_num)
  )%>%
  group_by(product_id)%>%
  summarise(
    min_avgMonthlyDiscount = min(avgDiscountPer),
    max_avgMonthlyDiscount = max(avgDiscountPer), 
    sd_avgMonthlyDiscount = sd(avgDiscountPer)
  )%>%summary()

# ----------------------------------------------------------
# 3. QUANTITY RESPONSE MODEL

# Objective:
# Estimate how observed product-line quantity changes
# with discount level.
#
# This is important because a discount reduces the profit
# earned per unit, but may increase the number of units sold.
#
# The model should account for:
#
# 1. Product differences.
# 2. Category-specific discount responses.
# 3. Seasonal differences.
# 4. Potential nonlinear discount relationships.


# 3.1 Quantity VS discount
# Going to compare whether or not the discount changes how much people buy

data%>%
  group_by(discount_band)%>%
  summarise(
    avgQuantity = mean(quantity),
    minQuantity = min(quantity),
    maxQuantity = max(quantity),
    sdQuantity = sd(quantity)
    
  )

#Seems like discounts dont really change quantity up until 20% +


# Check whether the quantity purchased per line changes as
# the discount level increases. This tells us whether discount
# is associated with larger basket sizes.
data%>%
  group_by(discount_band, quantity)%>%
  count(discount_band, quantity)%>%
  print(n = Inf)


#Seems like when discount is 30%+ people dont just buy 1 product anymore.
#Lets investigate
data %>%
  filter(discount_band == "30%+") %>%        # ← filter first
  group_by(product_category, quantity) %>%
  summarise(numLines = n(), .groups = "drop") %>%
  print(n = Inf)

# ----------------------------------------------------------
# 4.1 Candidate model specification
# ----------------------------------------------------------

# The proposed model is:
#
# Model	What it assumes
# Linear regression	Quantity can be modelled through a linear conditional mean
# Poisson / Negative Binomial	Quantity behaves like count data
# Ordinal logistic regression	Quantities 1–5 are ordered outcome

#Overall distribution of quantity
data %>%
  summarise(
    observations = n(),
    mean_quantity = mean(quantity),
    variance_quantity = var(quantity),
    sd_quantity = sd(quantity),
    minimum = min(quantity),
    maximum = max(quantity)
  )

#Frequency of different quantities
data %>%
  count(quantity) %>%
  mutate(
    percentage = n / sum(n) * 100
  )
str(orders)


#Creating the data for the model
model_data <- data%>%
  dplyr::select(product_id, discount_percent_num, order_id, quantity)%>%
  mutate(
    centered_discount = discount_percent_num - mean(discount_percent_num),
    product_cat = factor(
                          data$product_category ))

#Adding order time to the data
model_data<- left_join(model_data,
                       orders%>%
                         dplyr::select(order_id, order_year, order_month),
                       by = "order_id")

#Turing order month, year and quantity into categories
model_data$order_month = factor(
                                  model_data$order_month,
                                  levels = c(1,2,3,4,5,6,7,8,9,10,11,12))

model_data$order_year = factor(
                                  model_data$order_year,
                                  levels = c(2021,2022,2023,2024,2025))

model_data$quantity = factor(
                                  model_data$quantity,
                                  levels =c(1,
                                            2,
                                            3,
                                            4,
                                            5),
                                  ordered = TRUE)


summary(model_data)
str(model_data)
unique(model_data$order_year)
# ----------------------------------------------------------
# 4.2 Fit the candidate model
# ----------------------------------------------------------

# We will fit this only after confirming:
# - The date variable is valid.
# - Products have sufficient discount variation.
# - Each category has adequate discount support.
#
# The model is a candidate, not yet a validated final model.


# quantity_model <- lm(
#
#   log1p(quantity) ~
#     discount_rate * factor(product_category) +
#     I(discount_rate^2) * factor(product_category) +
#     factor(product_id) +
#     analysis_month +
#     analysis_year,
#
#   data = promotion_data
#
# )

#Model 1
clm_model <- clmm(quantity ~ centered_discount * product_cat + 
                             order_month + order_year +
                             (1|product_id),
                 data = model_data, 
                 Hess = TRUE)

summary(clm_model)

#Striped down model
str_clmModel <- MASS::polr(quantity ~ centered_discount + product_cat + 
                                order_year + order_month,
                                data = model_data,
                                Hess = TRUE)

summary(str_clmModel)

#Model but with interaction
int_clmModel <- MASS::polr(quantity ~ centered_discount * product_cat + 
                             order_year + order_month,
                           data = model_data,
                           Hess = TRUE)
summary(int_clmModel)


# Fit the simpler ordinal model using ordinal
ppo_model <- ordinal::clm(
  quantity ~ centered_discount + product_cat +
    order_year + order_month,
  nominal = ~ centered_discount + order_month,
  data = model_data
)

summary(ppo_model)

# ----------------------------------------------------------
# 4.3 Examine model output
# ----------------------------------------------------------

# summary(quantity_model)
#
# broom::tidy(quantity_model)
#
# We will interpret the coefficients and calculate
# category-specific marginal effects after fitting.


############################################################
# 5. PROFITABILITY CALCULATIONS
############################################################

# Objective:
# Translate the estimated quantity response into expected
# profit under alternative discount strategies.
#
# This is the core economic component of the investigation.
#
# The basic relationship is:
#
# Expected profit =
#   Expected quantity * Profit per unit
#
# Profit per unit depends on:
#
#   Selling price after discount - Unit cost
#
# Therefore, a discount can increase quantity while
# simultaneously reducing the profit earned per unit.
#
# The best strategy depends on the balance between these
# two effects.


# ----------------------------------------------------------
# 5.1 Confirm financial variables
# ----------------------------------------------------------

# Before calculating hypothetical profits, we must identify
# the correct base selling price and unit cost variables.
#
# Do not assume that net_revenue or profit can simply be
# multiplied by a discount adjustment.
#
# We need the actual financial definitions established
# during Phase 3.


# Once the exact variable names have been confirmed,
# configure price_col and cost_col in Section 0.


# ----------------------------------------------------------
# 5.2 Calculate profit per unit
# ----------------------------------------------------------

# Conceptual calculation:
#
# selling_price_after_discount =
#   base_price * (1 - discount_rate)
#
# unit_profit =
#   selling_price_after_discount - unit_cost
#
# expected_total_profit =
#   expected_quantity * unit_profit
#
# The actual implementation will depend on the exact
# price and cost fields available in the dataset.


############################################################
# 6. CATEGORY-SPECIFIC DISCOUNT OPTIMISATION
############################################################

# Objective:
# Estimate which discount levels produce the highest
# expected profit within each category.
#
# We will generate a sequence of potential discount levels.
#
# For each category and discount level, we will:
#
# 1. Predict quantity using the fitted quantity model.
# 2. Calculate selling price after discount.
# 3. Calculate profit per unit.
# 4. Calculate expected total profit.
#
# We will then compare the results.
#
# IMPORTANT:
# Predictions must be made over a consistent product mix.
# Otherwise, differences between scenarios may reflect
# changes in which products are represented rather than
# the discount strategy itself.


# ----------------------------------------------------------
# 6.1 Create discount scenarios
# ----------------------------------------------------------

# ----------------------------------------------------------
# 6.2 Predict quantity under each scenario
# ----------------------------------------------------------

# The prediction process will:
#
# - Retain the same underlying products.
# - Retain a consistent time reference or seasonal mix.
# - Change the discount level.
# - Predict the resulting quantity.
#
# We must avoid comparing predictions based on different
# product or seasonal compositions.


# SCENARIO PREDICTIONS TO BE IMPLEMENTED AFTER MODEL VALIDATION.


# ----------------------------------------------------------
# 6.3 Calculate expected profit
# ----------------------------------------------------------

# For every scenario:
#
# Expected profit =
#   Predicted quantity *
#   (Base price * (1 - scenario discount) - unit cost)
#
# This produces a profit estimate for each product.
#
# We can then aggregate the estimates within categories.


# SCENARIO PROFIT CALCULATIONS TO BE IMPLEMENTED.


# ----------------------------------------------------------
# 6.4 Identify the estimated optimum
# ----------------------------------------------------------

# The optimal discount is the scenario with the highest
# estimated expected total profit.
#
# We will also examine:
# - Whether the optimum is at the edge of the observed range.
# - Whether nearby discount levels produce similar profit.
# - Whether the optimum is sensitive to model assumptions.
#
# OPTIMISATION TO BE IMPLEMENTED AFTER VALIDATION.


############################################################
# 7. UNCERTAINTY AND ROBUSTNESS
############################################################

# Objective:
# Determine how reliable the estimated optimal discount is.
#
# A model may estimate that 23% is optimal, but this does
# not necessarily mean that 23% is meaningfully better
# than 20% or 25%.
#
# We therefore need to investigate uncertainty.


# ----------------------------------------------------------
# 7.1 Confidence intervals
# ----------------------------------------------------------

# We will estimate uncertainty around:
#
# - Quantity response.
# - Expected profit.
# - Category-specific optimal discount.
#
# Confidence intervals for regression coefficients alone
# do not automatically provide confidence intervals for
# the optimal discount.
#
# We will use an appropriate bootstrap or simulation
# procedure for the optimisation results.


# ----------------------------------------------------------
# 7.2 Sensitivity analysis
# ----------------------------------------------------------

# We will investigate whether recommendations change when:
#
# - Extreme discount observations are excluded.
# - Alternative model specifications are used.
# - The discount range is restricted to better-supported
#   regions.
# - Seasonal controls are changed.
# - Product mix assumptions are adjusted.


# ----------------------------------------------------------
# 7.3 Model diagnostics
# ----------------------------------------------------------

# Planned diagnostics:
#
# 1. Residual patterns.
# 2. Functional-form adequacy.
# 3. Heteroskedasticity.
# 4. Influential observations.
# 5. Dependence between product lines in the same order.
# 6. Out-of-sample predictive performance.
#
# Standard errors may need to account for clustering
# within orders or products, depending on the final model.


############################################################
# 8. FINAL RESULTS AND COMMERCIAL INTERPRETATION
############################################################

# The final output should contain:
#
# 1. Historical discount economics.
# 2. Discount support and within-product variation.
# 3. Quantity response estimates.
# 4. Expected profitability under alternative scenarios.
# 5. Category-specific estimated optimal discounts.
# 6. Uncertainty around the estimated optima.
# 7. Sensitivity and robustness findings.
#
#
# COMMERCIAL QUESTIONS:
#
# - Which categories appear to benefit from discounting?
# - Which categories experience substantial margin erosion?
# - Are category-specific strategies preferable to a
#   uniform discount policy?
# - How much profit might be sacrificed by discounting
#   beyond the estimated optimum?
# - Which recommendations are sufficiently supported
#   to justify a controlled business experiment?
#
#
# FINAL REPORTING PRINCIPLE:
#
# Clearly distinguish:
#
# A. Historical observations.
# B. Statistical estimates.
# C. Model-based scenario projections.
# D. Causal claims, which require stronger identification
#    or experimental evidence.
#
############################################################



#Analysis of variables
#Data
#Number of unique brands 144

#Determine whether each product is sold by multiple brands
brands <- data%>%
  group_by(product_id)%>%
  mutate(
    num_brands = n_distinct(brand),
    .groups = "drop"
  )%>%
  select(product_id, num_brands)

summary(brands)

#Doesnt seem like each product has variation in brands. Limitation from synthethic data
#Therefore cant use brands as exploratory stats

#Is the unit price of a product constant
unit_price <- data%>%
  group_by(product_id, unit_price)%>%
  summarise(
    avg_unitPrice = mean(unit_price),
    sd_unitPrice = sd(unit_price),
    min_unitPrice = min(unit_price),
    max_unitPrice = max(unit_price),
    range = max_unitPrice - min_unitPrice
  )
  
  print(unit_price)

#product cat and sub
  print(n_distinct(data$product_category))
  print(n_distinct(data$product_subcategory))
  print(n_distinct(data$product_id))
  
  price <- data%>%
    group_by(product_id)%>%
    select(product_id, product_cost)%>%
    summarise(
      avg_productcost = mean(product_cost),
      sd_productcost = sd(product_cost),
      min_productcost = min(product_cost),
      max_productcost = max(product_cost),
      ranger = max_productcost - min_productcost
    )
  view(price)
  print(price)
  
  product_analysis<- data%>%
    group_by(product_id)%>%
    mutate(
      n_observations = n(),
      .groups = "drop"
    )%>%
    select(product_id, n_observations)
  summary(product_analysis)
  
str(orders)
  