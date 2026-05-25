# import data
my_data <- read.csv('2026FTdata_short.csv')

my_data$FTr <- (my_data$FTA)/(my_data$FGA)

print(mean(my_data$FTr))
print(sd(my_data$FTr))





hist(my_data$FTr, 
     main = "Free Throw Rate Distribution among top USG% Players",   # Title
     xlab = "Values",             # X-axis label
     col = "steelblue",           # Bar color
     border = "white",            # Border color
     breaks = 10)                  # Number of bins (approximate)


