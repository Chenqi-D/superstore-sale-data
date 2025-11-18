# case study--superstore_sale_data

# Title: Data analysis
# Author: Chen
# Date: 2025-11-10
# Description: Analysis financial related data

## install the packages needed
install.packages("tidyverse")
install.packages("lubridate")
install.packages("ggplot2")
install.packages("skimr")

## library all packages
library(tidyverse)
library(lubridate)
library(ggplot2)
library(skimr)

## read the datset
superstore_raw_data <- read_csv("Sample - Superstore.csv")

head(superstore_raw_data)

## clean the raw data

### check profit discount sale quantity are numeric and if there are N/A or contains $ and , 
class(superstore_raw_data$Sales)
class(superstore_raw_data$Discount)
class(superstore_raw_data$Profit)
class(superstore_raw_data$Quantity)

superstore_raw_data$Sales <- as.numeric(superstore_raw_data$Sales)
superstore_raw_data$Discount <- as.numeric(superstore_raw_data$Discount)
superstore_raw_data$Profit <- as.numeric(superstore_raw_data$Profit)
superstore_raw_data$Quantity <- as.numeric(superstore_raw_data$Quantity)

superstore_raw_data$Sales <- as.numeric(gsub("//$|,","", superstore_raw_data$Sales))
superstore_raw_data$Discount <- as.numeric(gsub("//$|,","", superstore_raw_data$Discount))
superstore_raw_data$Profit <- as.numeric(gsub("//$|,","", superstore_raw_data$Profit))
superstore_raw_data$Quantity <- as.numeric(gsub("//$|,","", superstore_raw_data$Quantity))

superstore_raw_data$Sales <- as.numeric(gsub(",","", superstore_raw_data$Sales))
superstore_raw_data$Discount <- as.numeric(gsub(",","", superstore_raw_data$Discount))
superstore_raw_data$Profit <- as.numeric(gsub(",","", superstore_raw_data$Profit))
superstore_raw_data$Quantity <- as.numeric(gsub(",","", superstore_raw_data$Quantity))

superstore_numeric_clean_data <- superstore_raw_data %>%
  filter(!is.na(Sales)&!is.na(Profit)&!is.na(Quantity))
  filter(Sales<0)

### check outliers of sales and profits 
ggplot(superstore_numeric_clean_data, aes(y=Profit))+geom_boxplot()+ggtitle("Box plot for Profit")
ggplot(superstore_numeric_clean_data, aes(y=Sales))+geom_boxplot()+ggtitle("Box plot for Sales")

###  check if sales and quantity match and remove outliers
ggplot(superstore_numeric_clean_data, aes(x=Quantity,y=Sales))+geom_point(alpha=0.5)+geom_smooth(method="lm",se=FALSE)+ggtitle("Sales vs. Quantity")

superstore_numeric_check_data <- superstore_numeric_clean_data %>%
 mutate(Effective_Unit_Price=Sales/Quantity)

superstore_sanity_check_data <- superstore_numeric_check_data %>%
  filter((Quantity<100 & Effective_Unit_Price>1))

### clean order dates and ship dates
superstore_date_check_data <- superstore_sanity_check_data %>%
  mutate(OrderDate=mdy(str_trim(`Order Date`)),
         ShipDate=mdy(str_trim(`Ship Date`)))

head(superstore_date_check_data %>% select(`Order Date`,OrderDate))
head(superstore_date_check_data %>% select(`Ship Date`,ShipDate))

superstore_date_clean_data <- superstore_date_check_data %>%
  filter(ShipDate>OrderDate)

superstore_cleaned_data <- superstore_date_clean_data

## Analysis 

### Average time from order to ship 
average_shipping_time <- superstore_cleaned_data %>%
  mutate(
    OrderDate=mdy(str_trim(`Order Date`)),
         ShipDate=mdy(str_trim(`Ship Date`)),
  ShippingDuration=as.numeric(ShipDate-OrderDate,units="days")) %>%
  summarise(AvgShippingDuration=mean(ShippingDuration,na.rm=TRUE))

print(average_shipping_time)

### calculate customers repurchase rate--how much % customers have more than one purchase

customer_order_summary <- superstore_cleaned_data %>%
  group_by(`Customer ID`) %>%
  summarise(TotalOrders=n_distinct(`Order ID`),.groups = "drop")

print(customer_order_summary)

multi_order_percentage <- customer_order_summary %>%
  mutate(IsMultiOrder=if_else(TotalOrders>1,1,0))%>%
  summarise(
    TotalCustomers=n(),
    MultiOrderCustomer=sum(IsMultiOrder),
    multi_order_percentage=(MultiOrderCustomer/TotalCustomers)*100)

head(multi_order_percentage)

### see if repurchase realted to average discount offered 

customer_repchase_data <- superstore_cleaned_data %>%
  group_by(`Customer ID`)%>%
  summarise(
    TotalOrders=n_distinct(`Order ID`),
    AvgDiscount=mean(Discount,na.rm=TRUE),
    .groups = "drop") %>%
  mutate(IsRepurchaser=if_else(TotalOrders>1,1,0))

correlation_result <-customer_repchase_data %>%
  summarise(
    Repurchase_Discount_Correlation=cor(IsRepurchaser,AvgDiscount,use = "complete.obs")
  )

print(correlation_result)

####Correlation graph
repurchase_correlation_plot <- ggplot(customer_repchase_data,aes(x=AvgDiscount,y=IsRepurchaser))+
  geom_point(alpha=0.1)+
  geom_smooth(method = "lm",color="darkred",se=FALSE)+
  labs(title="Correlation:Average Discount vs Repurchase Likelihood",
       x="Average Discount Received by Customers",
       y="Is Repurchaser(1=Yes, 0=No)")+theme_minimal()
repurchase_correlation_plot

### see if repurchase realted to discount offered or not

customer_offer_data <- superstore_cleaned_data %>%
  group_by(`Customer ID`) %>%
  summarise(
    TotalOrders = n_distinct(`Order ID`),
    HasOffer = max(Discount, na.rm = TRUE) > 0, 
    .groups = "drop"
  ) %>%
  mutate(
    IsRepurchaser = if_else(TotalOrders > 1, 1, 0),
    HasOffer_Binary = as.numeric(HasOffer) 
  )

correlation_offer_result <- customer_offer_data %>%
  summarise(
    Offer_Repurchase_Correlation = cor(
      IsRepurchaser, 
      HasOffer_Binary, 
      use = "complete.obs"
    )
  )

print(correlation_offer_result)

####Correlation graph

customer_offer_data <- superstore_cleaned_data %>%
  group_by(`Customer ID`) %>%
  summarise(
    TotalOrders = n_distinct(`Order ID`),
    HasOffer = max(Discount, na.rm = TRUE) > 0, 
    .groups = "drop"
  ) %>%
  mutate(
    IsRepurchaser = if_else(TotalOrders > 1, 1, 0)
  )

repurchase_rate_by_offer <- customer_offer_data %>%
  group_by(HasOffer) %>%
  summarise(
    RepurchaseRate = mean(IsRepurchaser, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(OfferLabel = if_else(HasOffer, "Received Offer (Discount > 0)", "No Offer (Discount = 0)"))

offer_rate_plot <- ggplot(repurchase_rate_by_offer, 
                          aes(x = OfferLabel, y = RepurchaseRate, fill = OfferLabel)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = paste0(round(RepurchaseRate * 100, 1), "%")), 
            vjust = -0.5, size = 5) +
  scale_y_continuous(labels = scales::percent) + 
  labs(
    title = "Repurchase Rate: Offer vs. No Offer Customers",
    subtitle = paste("Correlation (r) = 0.319"),
    x = "Customer Discount Status",
    y = "Percentage of Customers Who Repurchased"
  ) +
  theme_minimal() +
  theme(legend.position = "none") 

offer_rate_plot



### Data duration 
dataset_duration <-superstore_cleaned_data %>%
  mutate(
    OrderDate=mdy(str_trim(`Order Date`))) %>%
  summarise(StartDate=min(OrderDate,na.rm=TRUE),
            EndDate=max(OrderDate,na.rm = TRUE),
            .groups = "drop")%>%
  mutate(DurationDays=as.numeric(EndDate-StartDate, unites="Days"),
         DurationYears=round(DurationDays/365,2))
print(dataset_duration)
           