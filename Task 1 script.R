#opening a csv file
data = read.csv(file.choose())
View(data)



#Inspecting the data set's structure and quality
# Number of rows and columns
dim(data)
# Column names
names(data)
# Data types and a preview of values
str(data)
# Summary of every column
summary(data)
# Count missing values in each column
colSums(is.na(data))
# Count exact duplicate rows
sum(duplicated(data))



#Cleaning the data.
# Remove columns that are completely blank.
blank_columns = sapply(data, function(column) {
  all(is.na(column) | trimws(as.character(column)) == "")
})
data = data[, !blank_columns, drop = FALSE]
#making changes to the column names
names(data) <- tolower(names(data))
names(data) <- gsub("[ .]+", "_", names(data))
names(data) <- gsub("_$", "", names(data))
# Converting the ID to text (it identifies a customer not a measurement).
data$customer_id= as.character(data$customer_id)
# Approximate days for each purchase frequency
days = c(
  "Weekly" = 7,
  "Fortnightly" = 14,
  "Bi-Weekly" = 14,
  "Monthly" = 30,
  "Every 3 Months" = 90,
  "Quarterly" = 90,
  "Annually" = 365)
# Add the numeric column
data$frequency_days = days[data[["frequency_of_purchases"]]]
#Checking for new column names
names(data)
# This file has 37 missing Review Rating values. 
# Fill them with the median rating so those rows can be kept. 
data$review_rating [is.na(data$review_rating)] = median(data$review_rating, na.rm = TRUE)
colSums(is.na(data))



#Prepare variables for analysis
#Convert measurement columns to numeric values.
data$age = as.numeric(data$age)
data$purchase_amount_usd= as.numeric(data$purchase_amount_usd)
data$review_rating =  as.numeric(data$review_rating)
data$previous_purchases = as.numeric(data$previous_purchases)
# Data types and a preview of values
str(data)



#Check for unusual values
# Review numeric values for possible outliers. 
boxplot(data$age, main = "Age of customers", ylab = "Age", col = "lightblue")
boxplot(data$purchase_amount_usd, main = "Purchase Amount of customers", ylab = "USD", col = "lightgreen")
boxplot(data$review_rating, main = "Review Rating of customers", ylab = "Rating", col = "pink")
boxplot(data$previous_purchases, main = "Previous Purchases of customers", ylab = "Number of purchases", col = "skyblue")


#Counts and percentages for categorical columns
categorical_columns = c(
  "gender", "category", "season", "subscription_status",
  "shipping_type", "discount_applied", "promo_code_used",
  "payment_method", "frequency_of_purchases", "item_purchased", "location")

for (column_name in categorical_columns) {
  cat("\nCounts for", column_name, ":")
  counts = table(data[[column_name]], useNA = "ifany")
  print(counts)
  cat("\nPercentages:")
  print(round(prop.table(counts) * 100, 1))}


#Compare average purchase amount across groups
cat("\nAverage purchase amount by category:\n")
print(aggregate(purchase_amount_usd ~ category, data = data, mean))
cat("\nAverage purchase amount by season:\n")
print(aggregate(purchase_amount_usd ~ season, data = data, mean))
cat("\nAverage purchase amount by gender:\n")
print(aggregate(purchase_amount_usd ~ gender, data = data, mean))
cat("\nAverage purchase amount by subscription status:\n")
print(aggregate(purchase_amount_usd ~ subscription_status, data = data, mean))


# Median purchase amount by group 
cat("\nMedian purchase amount by category:\n")
print(aggregate(purchase_amount_usd ~ category, data = data, median))
cat("\nMedian purchase amount by season:\n")
print(aggregate(purchase_amount_usd ~ season, data = data, median))


#Standard deviation for numerical columns
numeric_columns = c(
  "age",
  "purchase_amount_usd",
  "review_rating",
  "previous_purchases")
numeric_data = data[numeric_columns]
standard_deviations = sapply(numeric_data, sd, na.rm = TRUE)
print(standard_deviations)



# Histograms for numeric variable distributions
hist(data$age, main = "Age distribution", xlab = "Age", col = "lightblue" , border ="black", ylim = c(0,400))
# For purchase Amount
hist(data$purchase_amount_usd,
     main = "Purchase amount distribution",
     xlab = "Purchase amount (USD)", 
     ylab = "frequency",
     col = "lightblue" , border ="black")
#For review rating
hist(data$review_rating,
     main = "Review rating",
     xlab = "Rating",
     ylab = "frequency",
     col = "lightblue" , border ="black")
# For previous purchases
hist(data$previous_purchases,
     ylim = c(0,500),
     main = "Previous purchases distribution",
     xlab = "Number of previous purchases", 
     col = "lightblue",  border ="black")



#Bar plots for categorical count
#For gender
barplot(table(data$gender),
        main = "Purchases by gender",
        xlab = "Gender",
        ylab = "Frequency",
        col = "lightblue")
#For item purchases
barplot(sort(table(data$item_purchased)),
        ylim = c(0,200),
        las = 2,
        main = "purchases by items",
        xlab = "Items",
        ylab = "Number of items",
        col = "lightblue",
        cex.names = 0.6)
#For category
barplot(sort(table(data$category)),
        main = "Purchases by category",
        xlab = "categories",
        col = "lightblue",
        ylim = c(0,2000),
        cex.names = 0.8)
#For sizes
barplot(sort(table(data$size)),
        main = "purchases by sizes",
        ylim = c(0,2000),
        xlab = "sizes",
        ylab = "Number of items",
        col = "lightblue")
#For season
barplot(sort(table(data$season)),
        main = "purchases by seasons",
        xlab = "seasons",
        ylab = "Count",
        ylim = c(0,1000),
        col = "lightblue")
#For subscription status
barplot(table(data$subscription_status),
        main = "Subscription status",
        ylab = "frequency",
        ylim = c(0,3000),
        col = "lightblue")
#For frequency of purchases
barplot(sort(table(data$frequency_of_purchases)),
        main = "Frequency of purchases",
        ylim = c(0,600),
        cex.names = 0.8,
        col = "lightblue",
        las = 2)
#For promo codes used
barplot(sort(table(data$promo_code_used)),
        main = "Promo codes used",
        ylim = c(0,2500),
        col = "lightblue")
#For payment method
barplot(sort(table(data$payment_method)),
        main = "Payment method",
        col = "lightblue",
        ylim = c(0,700), 
        las = 2,
        cex.names = 0.8)


#Boxplots to compare numeric values across groups and inspect potential outliers.
boxplot(purchase_amount_usd ~ category, data = data,
        main = "Purchase amount by category", xlab = "Category",
        ylab = "Amount (USD)", las = 2, col = "lightgreen")
boxplot(purchase_amount_usd ~ season, data = data,
        main = "Purchase amount by season", xlab = "Season",
        ylab = "Amount (USD)", col = "lightgreen")
boxplot(review_rating ~ category, data = data,
        main = "Review rating by category", xlab = "Category",
        ylab = "Rating", las = 2, col = "lightgreen")



# Relationship between variables 
# numerical vs numerical 
numeric_data = data[c(
  "age",
  "purchase_amount_usd",
  "review_rating",
  "previous_purchases")]
round(cor(numeric_data, use = "pairwise.complete.obs"), 2)



# categorical vs categorical
# contingency table
#Subscription status and gender
table(data$gender, data$subscription_status)
# Percentages within each gender
round(
  prop.table(table(data$gender, data$subscription_status), margin = 1) * 100,1)
#Subscription status and discount use
table(data$subscription_status, data$discount_applied)
round(
  prop.table(table(data$subscription_status, data$discount_applied), margin = 1) *100,1)
#Discount applied and promo code used
table(data$promo_code_used, data$discount_applied)
round(
  prop.table(table(data$promo_code_used, data$discount_applied), margin = 1) *100,1)
#Category and season
table(data$season, data$category)
round(
  prop.table(table(data$season, data$category), margin = 1) *100,1)

#chi square test 
chisq.test(table(data$gender, data$subscription_status))
chisq.test(table(data$subscription_status, data$discount_applied))
chisq.test(table(data$discount_applied, data$promo_code_used))
chisq.test(table(data$category, data$season))






