#BEPP 280, Class Demo Stock Market Event Study

library(tidyverse)
library(foreign)
library(lubridate)
library(plyr)

# Import stock.csv file
#install.packages("readr")
library(readr)
stock <- read_csv("/Users/yisroelcahn/Documents/BEPP 2800/R Demos/Lec18/stock.csv")

# Format the date variable
stock$Date <- mdy(stock$Date)

# Create alpha and beta parameters for each stock
# Create a function that runs a linear regression and outputs the 
# coefficients. Note, we are going to do this by creating a 
# function just because this is best practice. 

myLm <- function( formula, df ){
  lmList <- lm(formula, data=df)
  lmOut <- data.frame(t(lmList$coefficients))
  names(lmOut) <- c("alpha","beta")
  return(lmOut)
}

# Now use function ddply command which automatically can 
# apply our function to the different stocks in our data. 
result <- ddply(stock[which(stock$estimation_window==1), ], "Stock", function(df)  myLm(Daily_Return ~ SP_Daily_Return, df))

# Merge on the alpha and beta estimate to the main data
stock2 <- merge(stock,result,by=c("Stock"))

## Create abnormal returns in the stock2 data
stock2$Daily_Abn_Return = stock2$Daily_Return - 
  (stock2$alpha + stock2$beta*stock2$SP_Daily_Return)

# Create a subset of data called "event_window" 
# that is just in the event-window
event_window<-stock2[which(stock$estimation_window==0), ]

# Generate event-time variable
event_window$num <- ave(event_window$Adj.Close, event_window$Stock, FUN = seq_along)
event_window$event_time<-event_window$num-11

# CAR
event_window$CAR <- ave(event_window$Daily_Abn_Return, event_window$Stock, FUN=cumsum)

# Calculate means across stocks
mean_returns<-ddply(event_window,~event_time,summarise,
      mean_ABR=mean(Daily_Abn_Return),mean_CAR=mean(CAR))

## Plot our abnormal returns and CARs

plot(mean_returns$event_time,mean_returns$mean_ABR,xlab="Day in Event-Time", ylab="Mean
     Abnormal Return")

plot(mean_returns$event_time,mean_returns$mean_CAR,xlab="Day in Event-Time", ylab="Mean
     CAR")


