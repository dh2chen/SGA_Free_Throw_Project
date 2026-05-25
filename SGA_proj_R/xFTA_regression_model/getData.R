#load packages
library(lubridate)
library(dplyr)
library(rstatix)
library(car)

#import data

# PlayerData <- read.csv('NBA_DATA_BIG/PlayerStatistics.csv')
#ExtendedPlayerData <- read.csv('NBA_DATA_BIG/PlayerStatisticsExtended.csv')

yr_start = 2022
yr_end = 2026

ExtendedPlayerDataSZN <- ExtendedPlayerData[between(year(ymd_hms(ExtendedPlayerData$gameDateTimeEst)),yr_start, yr_end),]


 getGameLogsPlayer <-function(player_id){
  df <- ExtendedPlayerDataSZN[ExtendedPlayerDataSZN$personId == player_id,]
  return(df)
 }
 
# SGAindex1 = which(ExtendedPlayerDataSZN$firstName == 'Shai' & ExtendedPlayerDataSZN$lastName == 'Gilgeous-Alexander')[1]
# SGAid = ExtendedPlayerDataSZN$personId[SGAindex1]
 
 getPlayerID <- function(first_name, last_name){
   index = which(ExtendedPlayerDataSZN$firstName == first_name & ExtendedPlayerDataSZN$lastName == last_name)[1]
   PlayerID = ExtendedPlayerDataSZN$personId[index]
   return(PlayerID)
 }

ShaiID = 1628983
LukaID = 1629029

# TraeID = getPlayerID('Trae','Young')

# JaMorantID = getPlayerID('Ja','Morant')

StephCastleID = getPlayerID('Stephon','Castle')

LaMeloID = getPlayerID('LaMelo','Ball')

LeBronID = getPlayerID('LeBron','James')

AR_ID = getPlayerID('Austin','Reaves')

DMitchID = getPlayerID('Donovan', 'Mitchell')

HardenID = getPlayerID('James','Harden')

BookerID = getPlayerID('Devin','Booker')

BrunsonID = getPlayerID('Jalen','Brunson')

AntEdwardsID = getPlayerID('Anthony', 'Edwards')

StephID = getPlayerID('Stephen','Curry')

KD_ID = getPlayerID('Kevin','Durant')

KawhiID = getPlayerID('Kawhi','Leonard')

JayBrownID = getPlayerID('Jaylen','Brown')

ID_list = c(LukaID, JayBrownID, KawhiID, KD_ID, StephCastleID, StephID, AntEdwardsID, BrunsonID, BookerID, HardenID, DMitchID, LeBronID, AR_ID, LaMeloID, ShaiID)
Drives_list <- c(13.4, 19.1, 10.3, 8.7, 12.9, 7.8, 11.1, 14.8, 15.7, 13.6, 14.1, 6.9, 11.7, 10.9, 18.8)


data_list = vector('list', length = 15)



for (i in 1:15){
  id <- ID_list[i]
  df <- getGameLogsPlayer(id)
  
  df$RimPressure <- (df$pointsInPaint*(0.2) + Drives_list[i]*(0.8))
  
  df$estimatedUsagePercentage <- df$estimatedUsagePercentage * (100)
  
  df <- select(df, firstName, lastName, personId, gameId, freeThrowsAttempted, fieldGoalsAttempted, RimPressure, estimatedUsagePercentage, numMinutes)
  
  df$numMinutes <- as.numeric(df$numMinutes)
  data_list[[i]] <- df
  
}

StarsGameLogs2 <- bind_rows(data_list)
StarsGameLogs2 <- na.omit(StarsGameLogs2)


RegVars <- select(StarsGameLogs2, freeThrowsAttempted, fieldGoalsAttempted, RimPressure, estimatedUsagePercentage, numMinutes)

plot(RegVars)



multiple.regression2 <- lm(freeThrowsAttempted~RimPressure+estimatedUsagePercentage+numMinutes+fieldGoalsAttempted, data=StarsGameLogs2)
summary(multiple.regression2)

vif_results <- vif(multiple.regression2)
print(vif_results)

StarsGameLogs2$residuals <- residuals(multiple.regression2)

aggregate(residuals ~ lastName, data = StarsGameLogs2, mean)




#RegVariates <- select(StarsGameLogs, freeThrowsAttempted , pointsInPaint, fieldGoalsAttempted, estimatedUsagePercentage, numMinutes)

#RegVariates$numMinutes <- as.numeric(RegVariates$numMinutes)


#plot(RegVariates)

#multiple.regression <- lm(freeThrowsAttempted~pointsInPaint+fieldGoalsAttempted+estimatedUsagePercentage+numMinutes, data=RegVariates)

#summary(multiple.regression)



 
 
 
 
 