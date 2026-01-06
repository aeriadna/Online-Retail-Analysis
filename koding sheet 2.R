# Extract data from Excel File SHEET 2
library(readxl)
online_retail_II_2 <- read_excel("C:/Users/Hp/OneDrive/Documents/SEMESTER 4/KAPSEL STATISTIKA/uts/online_retail_II.xlsx", sheet=2)
View(online_retail_II_2)
attach(online_retail_II_2)

#Cleaning the data (removing any quantity below zero)
online_retail_II_2 <- online_retail_II_2[!(online_retail_II_2$Quantity > 0 & grepl('C', online_retail_II_2$Invoice)), ]
online_retail_II_2 <- online_retail_II_2[!(online_retail_II_2$Quantity < 0 & grepl('C', online_retail_II_2$Invoice)), ]
online_retail_II_2 <- online_retail_II_2[!(online_retail_II_2$Quantity > 0 & grepl('A', online_retail_II_2$Invoice)), ]
online_retail_II_2 <- online_retail_II_2[!(online_retail_II_2$Quantity < 0 & grepl('A', online_retail_II_2$Invoice)), ]
online_retail_II_2 <- online_retail_II_2[!grepl('\\?', online_retail_II_2$Description), ]
online_retail_II_2 <- online_retail_II_2[online_retail_II_2$Price != 0, ]
cat("Total number of transactions with negative quantity:", sum(online_retail_II_2$Quantity <= 0), "\n")

#Best selling products
library(dplyr)
candidate_sales_2 <- select(online_retail_II_2, Description, Quantity, Price)
sales_2 <- mutate(candidate_sales_2, Income = Quantity * Price)
list_of_products <- unique(sales_2$Description) ## if you want to check what kind of products that sold in this data
# list_df <- data.frame(list_of_products)
sales_by_product_2 <- sales_2 %>%
  group_by(Description) %>%
  summarize(total_sales = sum(Income))
top_selling_product_2 <- sales_by_product_2 %>%
  arrange(desc(total_sales)) %>%
  slice(1) %>%
  pull(Description)
cat("The best selling product is", top_selling_product_2)
#Suppose you want to know the top 10 best selling products then
top_selling_product_2 <- sales_by_product_2 %>%
  arrange(desc(total_sales))
top_10_product_2 <- top_selling_product_2 %>%
  slice(1:10)
# Create plot for best selling products
library(ggplot2)
ggplot(data = top_10_product_2, aes(x = Description, y = total_sales)) +
  geom_col(fill = "magenta", color = "darkblue") + labs(x = "List of Products", y = "Sales", title = "Top 10 Best Selling Products") + 
  guides(x=guide_axis(n.dodge=3)) 

#Segmentasi Customer
`Customer ID`
candidate_segment_2 <- select(online_retail_II_2, `Customer ID`, Quantity, Price)
sales_customer_2 <- mutate(candidate_segment_2, Spend = Quantity * Price)
list_of_customers_2 <- unique(online_retail_II_2$`Customer ID`)
#Drop rows with NA in Customer ID column
sales_customer_2 <- sales_customer_2[grepl('', sales_customer_2$`Customer ID`), ]
sales_by_customers_2 <- sales_customer_2 %>%
  group_by(`Customer ID`) %>%
  summarize(total_spend = sum(Spend))
summary(sales_by_customers_2)
sales_by_customers_2$spending_level <- cut(sales_by_customers_2$total_spend, 
                                         breaks = c(-Inf, 307.42, 1661.74, Inf), 
                                         labels = c("low", "mid", "high"))
spending_summary_2 <- sales_by_customers_2 %>%
  group_by(spending_level) %>%
  summarize(count = n(), 
            avg_spending = mean(total_spend), 
            max_spending = max(total_spend))

#Trend every season
candidate_trend_2 <- select(online_retail_II_2, Description, InvoiceDate, Quantity, Price)
trend_table_2 <- mutate(candidate_trend_2, Income = Quantity * Price)
library(lubridate)
trend_table_2$month <- month(trend_table_2$InvoiceDate, label = TRUE)
trend_table_2$month <- as.numeric(trend_table_2$month)
trend_table_2$Season <- cut(trend_table_2$month, 
                          breaks = c(0, 2, 5, 8, 11, 13), 
                          labels = c("Winter", "Spring", "Summer", "Fall", "Winter"))
sales_by_season_2 <- trend_table_2 %>%
  group_by(Description, Season) %>%
  summarize(total_sales = sum(Income))
winter_products_2 <- filter(sales_by_season_2, Season == "Winter")
winter_products_2 <- winter_products_2 %>%
  arrange(desc(total_sales))
top_winter_products_2 <- winter_products_2 %>%
  group_by(Season) %>%
  slice(1)
spring_products_2 <- filter(sales_by_season_2, Season == "Spring")
spring_products_2 <- spring_products_2 %>%
  arrange(desc(total_sales))
top_spring_products_2 <- spring_products_2 %>%
  group_by(Season) %>%
  slice(1)
fall_products_2 <- filter(sales_by_season_2, Season == "Fall")
fall_products_2 <- fall_products_2 %>%
  arrange(desc(total_sales))
top_fall_products_2 <- fall_products_2 %>%
  group_by(Season) %>%
  slice(1)
summer_products_2 <- filter(sales_by_season_2, Season == "Summer")
summer_products_2 <- summer_products_2 %>%
  arrange(desc(total_sales))
top_summer_products_2 <- summer_products_2 %>%
  group_by(Season) %>%
  slice(1)

#Exporting the data to excel
library(openxlsx)
write.xlsx(top_selling_product_2, file = "Best to Worst Selling Products 2010-2011.xlsx", sheetName = "Sheet 1")
write.xlsx(sales_by_customers_2, file = "Divide Customers by Their Spending 2010-2011.xlsx", sheetName = "Sheet 1")
write.xlsx(spending_summary_2, file = "Spending Summary of Customers 2010-2011.xlsx", sheetName = "Sheet 1")
write.xlsx(sales_by_season_2, file = "Sales Every Seasons 2010-2011.xlsx", sheetName = "Sheet 1")
write.xlsx(winter_products_2, file = "Winter Best to Worst Selling Products 2010-2011.xlsx", sheetName = "Sheet 1")
write.xlsx(spring_products_2, file = "Spring Best to Worst Selling Products 2010-2011.xlsx", sheetName = "Sheet 1")
write.xlsx(fall_products_2, file = "Fall Best to Worst Selling Products 2010-2011.xlsx", sheetName = "Sheet 1")
write.xlsx(summer_products_2, file = "Summer Best to Worst Selling Products 2010-2011.xlsx", sheetName = "Sheet 1")