#Package Loading
library(tidyverse) 
library(lubridate)
library(openxlsx) 

#Data Inspection
superstore_data<- read.csv(choose.files()) 

view(superstore_data)
head(superstore_data)
dim(superstore_data)
names(superstore_data)
str(superstore_data)
summary(superstore_data)
colSums(is.na(superstore_data))  

superstore_data$Order.Date<- dmy(superstore_data$Order.Date)
superstore_data$Ship.Date<- dmy(superstore_data$Ship.Date) 
superstore_data$Month<- month(superstore_data$Order.Date, label = TRUE) 
superstore_data$Year<- year(superstore_data$Order.Date)
str(superstore_data) 
head(superstore_data) 

n_distinct(superstore_data$Customer.ID) 
n_distinct(superstore_data$Order.ID) 
n_distinct(superstore_data$Product.Name) 
unique(superstore_data$Region) 

names(superstore_data) 
str(superstore_data) 
summary(superstore_data$Sales) 
range(as.Date(superstore_data$Order.Date)) 

customer_orders <- superstore_data %>% 
  distinct(Customer.ID, Order.ID) %>%
  count(Customer.ID, name = "Number_of_Orders") 
  
repeat_buyers<- customer_orders %>%
  filter(Number_of_Orders>1) 

nrow(repeat_buyers) 

(nrow(repeat_buyers)/ nrow(customer_orders)) * 100

product_sales<- superstore_data %>%
  group_by(Product.Name) %>% 
  summarise(
    Total_Sales = sum(Sales, na.rm = TRUE),
    Number_of_Orders = n_distinct(Order.ID) 
  ) %>%
  arrange(desc(Total_Sales)) 

head(product_sales, 10) 

monthly_sales<- superstore_data%>%
  group_by(Month) %>%
  summarise(
    Total_Sales= sum(Sales, na.rm= TRUE),
    Number_of_Orders= n_distinct(Order.ID) 
  ) %>%
  arrange(desc(Total_Sales))
monthly_sales

yearly_monthly_sales<- superstore_data %>%
  group_by(Year, Month) %>%
  summarise(
    Total_Sales= sum(Sales, na.rm = TRUE),
    .groups= "drop"
  ) %>%
  arrange(Year, desc(Total_Sales)) 
yearly_monthly_sales

regional_sales<- superstore_data%>%
  group_by(Region)%>%
  summarise(
    Total_Sales= sum(Sales, na.rm=TRUE),
    NUmber_of_Orders=n_distinct(Order.ID),
    Number_of_Customers= n_distinct(Customer.ID),
    .groups= "drop"
  ) %>%
  arrange(desc(Total_Sales))
regional_sales

total_revenue<- sum(superstore_data$Sales, na.rm = TRUE) 
total_orders<- n_distinct(superstore_data$Order.ID) 
average_order_value<- total_revenue/total_orders

total_revenue
total_orders
average_order_value


final_results <- data.frame(
  
  Business_Question = c(
    "Best-selling product",
    "Best-performing month",
    "Top-performing region",
    "Average order value",
    "Repeat buyers"
  ),
  
  Answer = c(
    product_sales$Product.Name[1],
    as.character(monthly_sales$Month[1]),
    regional_sales$Region[1],
    paste0("$", round(average_order_value, 2)),
    paste0(nrow(repeat_buyers), " customers")
  ),
  
  Working = c(
    paste("Highest total product sales: $",
          round(product_sales$Total_Sales[1], 2)),
    
    paste("Highest monthly sales: $",
          round(monthly_sales$Total_Sales[1], 2)),
    
    paste("Highest regional sales: $",
          round(regional_sales$Total_Sales[1], 2)),
    
    paste("$", format(round(total_revenue, 2),
                      big.mark = ","),
          "/", total_orders, " unique orders"),
    
    paste(nrow(repeat_buyers), "/",
          nrow(customer_orders), " customers x 100")
  )
)

View(final_results)

write.xlsx(
  final_results,
  "NEXLEVR_Superstore_Analysis.xlsx",
  rowNames = FALSE,
  overwrite = TRUE
)
