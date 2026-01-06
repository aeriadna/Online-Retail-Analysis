# Extract data from Excel File SHEET 1
library(readxl)
online_retail_II <- read_excel("C:/Users/Hp/OneDrive/Documents/SEMESTER 4/KAPSEL STATISTIKA/uts/online_retail_II.xlsx")
View(online_retail_II)
attach(online_retail_II)

#Cleaning the data (removing any quantity below zero)
online_retail_II <- online_retail_II[!(online_retail_II$Quantity > 0 & grepl('C', online_retail_II$Invoice)), ]
online_retail_II <- online_retail_II[!(online_retail_II$Quantity < 0 & grepl('C', online_retail_II$Invoice)), ]
online_retail_II <- online_retail_II[!(online_retail_II$Quantity > 0 & grepl('A', online_retail_II$Invoice)), ]
online_retail_II <- online_retail_II[!(online_retail_II$Quantity < 0 & grepl('A', online_retail_II$Invoice)), ]
online_retail_II <- online_retail_II[!grepl('\\?', online_retail_II$Description), ]
online_retail_II <- online_retail_II[online_retail_II$Price != 0, ]
cat("Total number of transactions with negative quantity:", sum(online_retail_II$Quantity <= 0), "\n")

#Best selling products
library(dplyr)
candidate_sales <- select(online_retail_II, Description, Quantity, Price)
sales <- mutate(candidate_sales, Income = Quantity * Price)
list_of_products <- unique(sales$Description) ## if you want to check what kind of products that sold in this data
# list_df <- data.frame(list_of_products)
sales_by_product <- sales %>%
  group_by(Description) %>%
  summarize(total_sales = sum(Income))
top_selling_product <- sales_by_product %>%
  arrange(desc(total_sales)) %>%
  slice(1) %>%
  pull(Description)
cat("The best selling product is", top_selling_product)
#Suppose you want to know the top 10 best selling products then
top_selling_product <- sales_by_product %>%
  arrange(desc(total_sales))
top_10_product <- top_selling_product %>%
  slice(1:10)
# Create plot for best selling products
library(ggplot2)
ggplot(data = top_10_product, aes(x = Description, y = total_sales)) +
  geom_col(fill = "pink", color = "darkblue") + labs(x = "List of Products", y = "Sales", title = "Top 10 Best Selling Products") + 
  guides(x=guide_axis(n.dodge=3)) 
  
#Segmentasi Customer
`Customer ID`
candidate_segment <- select(online_retail_II, `Customer ID`, Quantity, Price)
sales_customer <- mutate(candidate_segment, Spend = Quantity * Price)
list_of_customers <- unique(online_retail_II$`Customer ID`)
#Drop rows with NA in Customer ID column
sales_customer <- sales_customer[grepl('', sales_customer$`Customer ID`), ]
sales_by_customers <- sales_customer %>%
  group_by(`Customer ID`) %>%
  summarize(total_spend = sum(Spend))
summary(sales_by_customers)
sales_by_customers$spending_level <- cut(sales_by_customers$total_spend, 
                              breaks = c(-Inf, 308, 1723, Inf), 
                              labels = c("low", "mid", "high"))
spending_summary <- sales_by_customers %>%
  group_by(spending_level) %>%
  summarize(count = n(), 
            avg_spending = mean(total_spend), 
            max_spending = max(total_spend))

#Trend every season
candidate_trend <- select(online_retail_II, Description, InvoiceDate, Quantity, Price)
trend_table <- mutate(candidate_trend, Income = Quantity * Price)
library(lubridate)
trend_table$month <- month(trend_table$InvoiceDate, label = TRUE)
trend_table$month <- as.numeric(trend_table$month)
trend_table$Season <- cut(trend_table$month, 
                          breaks = c(0, 2, 5, 8, 11, 13), 
                          labels = c("Winter", "Spring", "Summer", "Fall", "Winter"))
sales_by_season <- trend_table %>%
  group_by(Description, Season) %>%
  summarize(total_sales = sum(Income))
winter_products <- filter(sales_by_season, Season == "Winter")
winter_products <- winter_products %>%
  arrange(desc(total_sales))
top_winter_products <- winter_products %>%
  group_by(Season) %>%
  slice(1)
spring_products <- filter(sales_by_season, Season == "Spring")
spring_products <- spring_products %>%
  arrange(desc(total_sales))
top_spring_products <- spring_products %>%
  group_by(Season) %>%
  slice(1)
fall_products <- filter(sales_by_season, Season == "Fall")
fall_products <- fall_products %>%
  arrange(desc(total_sales))
top_fall_products <- fall_products %>%
  group_by(Season) %>%
  slice(1)
summer_products <- filter(sales_by_season, Season == "Summer")
summer_products <- summer_products %>%
  arrange(desc(total_sales))
top_summer_products <- summer_products %>%
  group_by(Season) %>%
  slice(1)

#Exporting the data to excel
library(openxlsx)
write.xlsx(top_selling_product, file = "Best to Worst Selling Products (2009-2010).xlsx", sheetName = "Sheet 1")
write.xlsx(sales_by_customers, file = "Divide Customers by Their Spending 2009-2010.xlsx", sheetName = "Sheet 1")
write.xlsx(spending_summary, file = "Spending Summary of Customers 2009-2010.xlsx", sheetName = "Sheet 1")
write.xlsx(sales_by_season, file = "Sales Every Seasons 2009-2010.xlsx", sheetName = "Sheet 1")
write.xlsx(winter_products, file = "Winter Best to Worst Selling Products 2009-2010.xlsx", sheetName = "Sheet 1")
write.xlsx(spring_products, file = "Spring Best to Worst Selling Products 2009-2010.xlsx", sheetName = "Sheet 1")
write.xlsx(fall_products, file = "Fall Best to Worst Selling Products 2009-2010.xlsx", sheetName = "Sheet 1")
write.xlsx(summer_products, file = "Summer Best to Worst Selling Products 2009-2010.xlsx", sheetName = "Sheet 1")