#Truth Social Event Study: Effect of Trump posts about a company on its stock
#Adapted from BEPP 280, Class 18 Stock Market Event Study Demo

library(tidyverse)
library(lubridate)
library(plyr)
library(readr)
library(quantmod)

# Import our events file
events <- read_csv("/Users/jackdiskin/Documents/truth_study/trump_truth_company_events.csv")

# Keep US-listed stocks, and one event per stock per event day
events <- events[which(events$us_listed == "Yes"), ]
events$event_day_t0 <- ymd(events$event_day_t0)
events <- events[!duplicated(events[, c("ticker", "event_day_t0")]), ]

# Window lengths (in trading days)
est_start <- -250   # estimation window: day -250 to day -11
est_end   <- -11
win       <- 10     # event window: day -10 to day +10

# Download daily prices for the S&P 500 and each stock
getReturns <- function(ticker){
  px <- getSymbols(ticker, src = "yahoo", from = "2021-01-01", auto.assign = FALSE)
  data.frame(Date = index(px), Adj.Close = as.numeric(Ad(px))) %>%
    mutate(Daily_Return = Adj.Close / lag(Adj.Close) - 1)
}
sp <- getReturns("^GSPC") %>% select(Date, SP_Daily_Return = Daily_Return)

prices <- list()
for (tk in unique(events$ticker)) {
  prices[[tk]] <- tryCatch(getReturns(tk), error = function(e) NULL)
}

# Build the stock data: one block of rows (day -250 to +10) per event
stock <- list()
for (i in 1:nrow(events)) {
  px <- prices[[events$ticker[i]]]
  if (is.null(px)) next
  px <- merge(px, sp, by = "Date")
  t0 <- which(px$Date >= events$event_day_t0[i])[1]
  if (is.na(t0) || t0 + est_start < 2 || t0 + win > nrow(px)) next
  rows <- px[(t0 + est_start):(t0 + win), ]
  rows$event_time <- est_start:win
  rows$Stock <- events$event_id[i]
  rows$ticker <- events$ticker[i]
  rows$sentiment <- events$sentiment[i]
  stock[[i]] <- rows
}
stock <- bind_rows(stock)
stock$estimation_window <- ifelse(stock$event_time >= est_start & stock$event_time <= est_end, 1, 0)

# Create alpha and beta parameters for each event (market model)
myLm <- function( formula, df ){
  lmList <- lm(formula, data=df)
  lmOut <- data.frame(t(lmList$coefficients))
  names(lmOut) <- c("alpha","beta")
  return(lmOut)
}

result <- ddply(stock[which(stock$estimation_window==1), ], "Stock", function(df)  myLm(Daily_Return ~ SP_Daily_Return, df))

# Merge on the alpha and beta estimate to the main data
stock2 <- merge(stock,result,by=c("Stock"))

## Create abnormal returns in the stock2 data
stock2$Daily_Abn_Return = stock2$Daily_Return -
  (stock2$alpha + stock2$beta*stock2$SP_Daily_Return)

# Create a subset of data called "event_window"
event_window <- stock2[which(stock2$event_time >= -win), ]
event_window <- event_window[order(event_window$Stock, event_window$event_time), ]

# CAR
event_window$CAR <- ave(event_window$Daily_Abn_Return, event_window$Stock, FUN=cumsum)

# Calculate means across events, separately for positive and negative posts
mean_returns <- ddply(event_window, ~sentiment+event_time, summarise,
      mean_ABR=mean(Daily_Abn_Return), mean_CAR=mean(CAR), n=length(CAR))

## Plot our abnormal returns and CARs
pos <- mean_returns[which(mean_returns$sentiment=="Positive"), ]
neg <- mean_returns[which(mean_returns$sentiment=="Negative"), ]

plot(pos$event_time, pos$mean_ABR, xlab="Day in Event-Time", ylab="Mean Abnormal Return",
     main="Positive Posts")
plot(neg$event_time, neg$mean_ABR, xlab="Day in Event-Time", ylab="Mean Abnormal Return",
     main="Negative Posts")

plot(pos$event_time, pos$mean_CAR, xlab="Day in Event-Time", ylab="Mean CAR",
     main="Positive Posts")
plot(neg$event_time, neg$mean_CAR, xlab="Day in Event-Time", ylab="Mean CAR",
     main="Negative Posts")

# Is the day-0 abnormal return different from zero?
t.test(event_window$Daily_Abn_Return[event_window$event_time==0 & event_window$sentiment=="Positive"])
t.test(event_window$Daily_Abn_Return[event_window$event_time==0 & event_window$sentiment=="Negative"])

# Post-event CAR: cumulate abnormal returns starting on the event day (day 0 to +10)
post <- event_window[which(event_window$event_time >= 0), ]
post$post_CAR <- ave(post$Daily_Abn_Return, post$Stock, FUN=cumsum)

mean_post <- ddply(post, ~sentiment+event_time, summarise, mean_post_CAR=mean(post_CAR))
mean_post

pos_post <- mean_post[which(mean_post$sentiment=="Positive"), ]
neg_post <- mean_post[which(mean_post$sentiment=="Negative"), ]
plot(pos_post$event_time, pos_post$mean_post_CAR, xlab="Days After Post", ylab="Mean CAR (from day 0)",
     main="Positive Posts")
plot(neg_post$event_time, neg_post$mean_post_CAR, xlab="Days After Post", ylab="Mean CAR (from day 0)",
     main="Negative Posts")

# Is the CAR from day 0 to day +10 different from zero?
t.test(post$post_CAR[post$event_time==win & post$sentiment=="Positive"])
t.test(post$post_CAR[post$event_time==win & post$sentiment=="Negative"])
