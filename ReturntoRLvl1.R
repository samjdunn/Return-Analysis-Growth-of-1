# GOAL : DOWNLOADN MRKT DATA, CLEAN THE DATA, ENSURE ITS TRUSTWORTHY ####

### install packages ####

libs <- c('quantmod', 'xts', 'dplyr', 'tibble', 'lubridate','tidyr','timeSeries')
lapply(libs, library, character.only = TRUE)

#PROJECT CODE ####

## Step One : Select Tickers and Download Data ####

Tickers<- c('AAPL', 'SMPL','EDV','CLOZ')

StartDate <-as.Date('2015-01-01')
EndDate <- Sys.Date()

getSymbols(
  Tickers,
  from = StartDate,
  to = EndDate,
  periodicity = 'daily',
  src = 'yahoo'
)

## Step Two : Define  Rules & Targets ####

  # Data for returns will be calculated using adjusted values.
  # We will analyze returns and volume. 
  # Rows will be dates chronologically top to bottom, column that is still needed is returns.
  # Data the flags errors will be invalid, for now we will assume data in is clean and correct
  # As >=1 Ticker has a shorter history, we will list returns as NA until it begins trading, we may conduct secondary analysis for shorter date range
  # Is a Ticker does not have Adjusted then the close px will be used


## Step Three : Convert Raw Data Into A Workable and Consistend Data Table ####

adjustedlist <-list()
volumelist <- list()

for (tick in Tickers) {
  stockdata <- get(tick)
  adjusted <- stockdata[,paste0(tick,'.Adjusted')]
  adjustedlist[[tick]] <-adjusted
}

adjustedmat <- matrix(data = NA, nrow = nrow(AAPL),ncol = length(Tickers))
adjustedmat

adjustedmat <- do.call(cbind, adjustedlist)
retmat <- diff(log(adjustedmat))

for (tick in Tickers) {
  stockdata <- get(tick)
  Volume <- stockdata[,paste0(tick,'.Volume')]
  volumelist[[tick]] <- Volume
}

volumemat <-matrix(data = NA, nrow = nrow(AAPL),ncol = length(Tickers))
volumemat <- do.call(cbind, volumelist)

nrow(retmat)==nrow(volumemat)
ncol(retmat)==ncol(volumemat)

volvect <- as.vector(volumemat)
retvect <- as.vector(retmat)

dates<- as.Date(index(AAPL))

datecol <-rep(dates, times = length(Tickers))
tickercol <- rep(Tickers, each = length(dates))

Compdf <- data.frame(
  date = datecol,
  ticker = tickercol,
  ret = retvect,
  volume = volvect,
  row.names = NULL
)


## Step Four : Quick QC & Data Coverage ####


tickersum <- Compdf %>% 
  group_by(ticker) %>%
  summarise(
    firstdate = min(date,na.rm = TRUE),
    lastdate = max(date,na.rm = TRUE),
    missingrets = sum(is.na(ret))
  )
tickersum


## Step Five : Begin to Analyze Performance, Growth of $1 ####

trimeddf <- Compdf %>%
  select(date,ticker,ret)

widedf <- pivot_wider(
  trimeddf,
  names_from = ticker,
  values_from = ret
  )



RetDol <- function(vect){
  #create temporary vector
  rollvect <- na.omit(as.timeSeries(vect)+1)
  #size temporary vector 
  tempvect <-numeric(length(rollvect))
  tempvect[1] <- rollvect[1]
  for (t in 2:length(rollvect)) {
    tempvect[t] <-  tempvect[t-1]*rollvect[t]  
  }
  return(tempvect)
}

dolgro <- widedf
                 
for (tick in Tickers) {
  dolgro[[tick]] <- NA
}

for (tick in Tickers) {
  holdvect <- RetDol(widedf[[tick]])
  indexrow <- nrow(dolgro)-length(holdvect)+1
  dolgro[indexrow:nrow(dolgro), tick] <- holdvect
  }


nadf<- dolgro[1,-1]
for (tick in Tickers) {
  x <- sum(is.na(dolgro[tick]))
  nadf[1,tick]<- x
  }

initiallocsdf<- nadf +1
multretdf <- initiallocsdf*0

for (tick in Tickers) {
  num <- initiallocsdf[[tick]]
  multretdf[tick]<- dolgro[nrow(dolgro),tick] / dolgro[num,tick]
  }
blankdf <- nadf *0
retdf <- blankdf

rate <- function(GM,n){
  y <- n/252
  r <- (GM^(1/y)-1)
  return(r)
}

for (tick in Tickers) {
  retdf[tick] <- rate(multretdf[tick],(nrow(dolgro[tick])-nadf[tick]))
  
}  

sumdf <- blankdf
sumdf <- rbind(sumdf, rep(0, ncol(sumdf)))

namvect <- c('Total Ret','Annualized Ret')
rownames(sumdf)<- namvect

for (tick in Tickers) {
  sumdf[1,tick] <- multretdf[tick]-1
  sumdf[2,tick] <- retdf[tick]
  
}
sumdf


for (tick in Tickers) {
  plot(y = dolgro[tick],
       x = dolgro$date[sum(is.na(dolgro[[tick]]),1):,]
    )
}

