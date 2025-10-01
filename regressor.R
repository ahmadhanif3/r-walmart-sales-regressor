set.seed(123)
sales <- read.csv('simpleRegressor/Walmart_Sales.csv')

# As seen, this is a time series data. We will manipulate the data
# to be a normal data where every row is an individual sales. This would
# make column 'Store' and 'Date' to not be taken into account

sales <- subset(sales, select = -c(Store, Date))
print(head(sales))
print(summary(sales))

boxplot(sales$Weekly_Sales)
