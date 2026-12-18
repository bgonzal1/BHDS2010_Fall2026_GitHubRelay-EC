# Brown University | BHDS 2010 | GitHub Collaboration Exercise
# One shared R script, 17 sequential student contributions.
# Keep this script in GitHub. Distribute the 1.2-million-row CSV separately.
# Run commands in RStudio Cloud / Posit Cloud. Do not remove prior contributions.
# CSV required: BHDS2010_Retail_Transactions_1200000.csv
# Expected variables: TransactionID, Date, Month, Year, Category, Region,
# Channel, Quantity, UnitPrice, DiscountPct, Sales, Profit, CustomerID

# Each student: add code BELOW your assigned label, preserving previous work.

# Student 01: Load ggplot2

#install.packages("ggplot2") ##Uncomment if package has not been previously downloaded
library(ggplot2)

# Student 02: Load dplyr
#install.packages("dplyr") ##Uncomment if package has not been previously downloaded
library(dplyr)

# Student 03: Import the full retail CSV as sales
# Hint: sales <- readr::read_csv("BHDS2010_Retail_Transactions_1200000.csv", show_col_types = FALSE)
#after running the install for dplyr and using setwd() in console, the following data should now be loaded to sales
sales<- readr::read_csv("BHDS2010_Retail_Transactions_1200000.csv", show_col_types = FALSE)
   
# Student 04: Display the first six rows
#Using the head() function to display the first six rows of the sales dataset.
#This function allows us to preview the data

head(sales, 6)

# Student 05: Display dataset dimensions


dim(sales)


# Student 06: Display column names
#Display all column names in the sales dataset
names(sales)

# Student 07: Calculate total Sales
sum(sales$Sales, na.rm = TRUE)


# Student 08: Calculate average Sales
mean(sales$Sales, na.rm = TRUE)


# Student 09: Calculate maximum Sales
max(sales$Sales, na.rm = TRUE)

# Student 10: Calculate minimum Sales
min(sales$Sales, na.rm = TRUE)

# Student 11: Count transactions by Category
sales %>% count(Category, name = "n_transactions")

# Student 12: Calculate total Sales by Category
sales %>% 
  group_by(Category) %>%
  summarise(total_sales = sum(Sales, na.rm=TRUE))
  #na.rm=TRUE so that R ignores missing values

# Student 13: Create a Sales histogram
library(scales) # needed for the y axis scaling
ggplot(sales, aes(x = Sales)) +                                                                                                                                                                                                                                                                                               
  geom_histogram(fill="lightpink", color = "white") + # using default number of bins
  scale_y_continuous(labels = comma) + # to remove the scientific notation and use a more readable count notation 
  labs(title = "Distribution of Sales", x = "Sales", y = "Count/Frequency")                                                                                                                                                                                                                                                

# Student 14: Create a boxplot of Sales by Category
ggplot(sales, aes(x = Category, y = Sales, fill = Category)) +
  #To help with visibility for the outliers
  geom_boxplot(
    outlier.size = 0.7,
    outlier.alpha = 0.6,
    outlier.shape = 20,
    outlier.color = "blue"
  ) +
  labs(
    title = "Distribution of Sales by Category",
    x = "Product Category",
    y = "Sales"
  ) + 
  theme_minimal() +
  theme(legend.position = "none")

# Student 15: Create a bar chart of total Sales by Category
sales %>% 
  group_by(Category) %>%
  summarise(total_sales = sum(Sales, na.rm=TRUE)) %>%
ggplot(aes(x = Category, y= total_sales)) + geom_col(fill ="red") +
  scale_y_continuous(labels = comma)

# Student 16: Create a scatterplot of Quantity vs Sales (sample rows)
# Hint: use set.seed(2026) and sample_n() to plot a manageable subset

set.seed(2026) #the random sample will be the same every time script is run

sales_sample <- sales %>% 
  sample_n(5000) #plotting all rows (1.2 million) would be slow and crowded

ggplot(sales_sample, aes(x = Quantity, y = Sales)) +
  geom_point(color = "darkgreen", alpha = 0.3, size = 1) + 
  scale_y_continuous(breaks = seq(0, 1500, by = 250)) + 
  scale_x_continuous(breaks = seq(0, 8, by = 1)) +
  labs(
    title = "Quantity vs Sales",
    subtitle = "(Random Sample of 5,000 Transactions)",
    x = "Quantity",
    y = "Sales"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5), #center the title
        plot.subtitle = element_text(hjust = 0.5)) #center the subtitle

# Student 17: Add chart labels, write business insights, and run the entire script
# Add labels to an existing plot, then write 2-3 business insights as comments.
# Check that all previous code runs; notify the instructor if an earlier section fails.
