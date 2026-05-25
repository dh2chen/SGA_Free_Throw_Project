# import data
advanced_data <- read.csv('NBA_advanced_2026.csv')

perGame_data <- read.csv('NBA_perGame_2026.csv')

combined_data <- merge(advanced_data, perGame_data, by='Player')

combined_data$FTr <- (combined_data$FTA)/(combined_data$FGA)

combined_data = combined_data[combined_data$MP.x > 1500,]

x <- combined_data$FGA

y <- combined_data$FTA


plot(x, y,
     main = "FTAs per 100 vs. FGA 2026 Season",  #*
     xlab = 'FGA per 100', #*
     ylab = "FTAs per 100", #*
     col = 'darkblue',

     cex = .7
     
     #xlim = c(8,16)
     

)

SGAindex = which(combined_data$Player == 'Shai Gilgeous-Alexander')

LukaIndex = which(combined_data$Player == 'Luka Dončić')

text(combined_data$FGA[SGAindex], combined_data$FTA[SGAindex], labels = 'SGA', data = combined_data, cex = .8, col = 'red', font = 2)
text(combined_data$FGA[LukaIndex], combined_data$FTA[LukaIndex], labels = 'Luka', data = combined_data, cex = .8, col = 'red', font = 2)

abline(lm(y~x),
       col="darkred",
       lwd='3' )

RegModel <- lm(y~x)
summary(RegModel)

topUSG_data <- combined_data[combined_data$USG > 18.0 & combined_data$MP.x > 1500,]



hist(topUSG_data$FTr, 
     main = "Free Throw Rate Distribution among top USG% Players",   # Title
     xlab = "Values",             # X-axis label
     col = "steelblue",           # Bar color
     border = "white",            # Border color
     breaks = 15)                  # Number of bins (approximate)

print(mean(topUSG_data$FTr))
print(sd(topUSG_data$FTr))