source("~/Documents/R/libraries.R")
library(dplyr)
library(lubridate)

path <- "~/Documents/My Working Papers/2026-05 Paper Rochon et al/"

# Source: https://www.kaggle.com/datasets/piterfm/massive-missile-attacks-on-ukraine
df <- read.csv("~/Downloads/missile_attacks_daily.csv")

df$date <- as.Date(df$time_start)
nrow(df)

df <- df[is.na(df$launched)==FALSE,] # ... remove NAs from the data
nrow(df)

df.d <- # DAILY data on missiles launched
  df[,c("time_start","date","launched")] %>% 
  group_by(date) %>% 
  summarise(QTY=sum(launched)) %>% 
  mutate(YEAR=year(date), MONTH=month(date)) %>% 
  mutate(PERIOD=as.Date(paste0(YEAR,"-",MONTH,"-01")))

df.m <- # MONTHLY data on missiles launched
  df.d %>% 
  group_by(YEAR, MONTH) %>% 
  summarise(QTY=sum(QTY)) %>%
  mutate(PERIOD=as.Date(paste0(YEAR,"-",MONTH,"-01")))

df.mtd <- # calculating month-to-date quantities for most recent and past years
  rbind(
    df.d[df.d$YEAR==(year(max(df.m$PERIOD))-1) & 
       df.d$MONTH==month(max(df.m$PERIOD)) & 
       df.d$date<=as.Date(paste0(year(max(df.m$PERIOD))-1,"-",
                          month(max(df.m$PERIOD)),"-",
                          day(max(df.d$date)))),] %>%
    group_by(YEAR,MONTH) %>% summarise(QTY=sum(QTY)),
    df.d[df.d$YEAR==year(max(df.m$PERIOD)) & 
         df.d$MONTH==month(max(df.m$PERIOD)),] %>%
      group_by(YEAR,MONTH) %>% summarise(QTY=sum(QTY))
    ) %>% 
  mutate(PERIOD=as.Date(paste0(YEAR,"-",MONTH,"-01")))

actual <- df.m[df.m$PERIOD==max(df.m$PERIOD),]$QTY
ttl_days <- days_in_month(max(df.m$PERIOD))
curr_days <- day(max(df.d$date))
df.m[df.m$PERIOD==max(df.m$PERIOD),]$QTY <- round(actual/curr_days*ttl_days)
df.m_ <- df.m

df.m <- df.m[df.m$PERIOD!=max(df.m_$PERIOD),]
df.m_$AVG <- df.m_$QTY/days_in_month(df.m_$PERIOD)
df.bxp <- boxplot(QTY ~ PERIOD, data=df.d)
df.m_$MDN <- df.bxp$stats[3,] 

dev.off() 
par(mar = c(3.5, 3.5, 3.5, 3.5) + 0.1) # Add extra margin to the right

plot(x=df.m$PERIOD, y=df.m$QTY, type="o", bty="n",
     xlab="", ylab="", xlim=c(min(df.m_$PERIOD),max(df.m_$PERIOD)),
     main="Missile and drone launches by Russia at Ukraine",
     #sub=paste("History from",format(min(df.d$date),"%B %d, %Y"),
     #           "through",format(max(df.d$date),"%B %d, %Y"))
     )
points(x=df.mtd$PERIOD, y=df.mtd$QTY, col="black", pch=15)
legend(x=as.Date("2022-09-01"), y=6750, 
       legend=c(paste0("Monthly total of launches, \ndata from ",
                       format(min(df.d$date),"%b %d, %Y")," thru ",
                       format(max(df.d$date),"%b %d, %Y")),"",
                           "Daily median per month (right axis)","",
                           paste0("Month-to-date lanches in ",
                                  format(max(df.d$date),"%B \n%Y")," and similarly for ",
                                  year(max(df.d$date))-1)),
       col=c("black",NA,"red",NA,"black"), pch=c(1,NA,1,NA,15), lty=c(1,NA,1,NA,NA), 
       cex=.85, bty="n")
par(new = TRUE) 
#plot(x=df.m_$PERIOD, y=df.m_$AVG, col="red", type="o", xlab="", ylab="", axes=FALSE)
plot(x=df.m_$PERIOD, y=df.m_$MDN, col="red", type="o", xlab="", ylab="", axes=FALSE)
axis(side=4, at=pretty(range(df.m_$AVG)), col="red", col.axis="red")  
# Trump–Putin Summit in Alaska. It was held on August 15, 2025
abline(v=as.Date("2025-08-15"), col="darkgray", lty=1, lwd=1)
text(x=as.Date("2025-08-15")+10, y=15, labels="Alaska\nMtg", col="dimgray", cex=0.7, adj=0)

# Building a boxplot

boxplot(QTY ~ PERIOD, data=df.d, xaxt="n",
        outline=FALSE, frame=FALSE, # or frame.plot = FALSE
        xlab="", ylab="", main="Variations of daily launchers, per month")
k <- nrow(df.d %>% group_by(PERIOD) %>% summarise()) # ... number of rows
lb <- df.d %>% group_by(YEAR,MONTH) %>% summarise(n=n()) %>% 
  mutate(LABELS = if_else(MONTH==1, as.character(YEAR), NA_character_))
pos <- which(lb$LABELS != "" & !is.na(lb$LABELS))
axis(side=1, at=pos, labels=lb$LABELS[pos], las=1)
mdn.max <- max(df.bxp$stats[3,]) # ... max median
mdn.rct <- df.bxp$stats[3,ncol(df.bxp$stats)] # ... most-recent median
if (mdn.max==mdn.rct) {h=2} else {h=0}
abline(h=mdn.rct, col="red", lty=2, lwd=1) # most recent median
abline(h=mdn.max+h, col="blue", lty=1, lwd=1) # max median
text(x=1, y=max(mdn.max)-15, labels=paste("Most-recent median =",mdn.rct), col="red", cex=0.7, adj=0)
text(x=15, y=max(mdn.max)+h+15, labels=paste("Max median =",mdn.max), col="blue", cex=0.7, adj=0)
#legend(x=2,y=500,legend=c("Daily history from ", format(min(df.d$date),"%b %d, %Y"),
#                          " thru ",format(max(df.d$date),"%b %d, %Y")), cex=.85, bty="n")

################################################################################
####                              ##############################################
### --- Making a COMBINED plot --- #############################################
####                              ##############################################
################################################################################

png(paste0(path,"plot_combined_highres.png"), 
    width=6, height=8, units="in", res=300)

par(mar=c(3, 3.2, 3, 3.2)+0.1)  # bottom, left, top, right
par(cex.main=1, cex.axis=.85)
par(mfrow=c(2, 1))  # 2 rows, 1 column

# Plot 1 code ------------------------------------------------------------------+
plot(x=df.m$PERIOD, y=df.m$QTY, type="o", bty="n",
     xlab="", ylab="", xlim=c(min(df.m_$PERIOD),max(df.m_$PERIOD)),
     main="Missile and drone launches by Russia at Ukraine",
     #sub=paste("History from",format(min(df.d$date),"%B %d, %Y"),
     #           "through",format(max(df.d$date),"%B %d, %Y"))
)
points(x=df.mtd$PERIOD, y=df.mtd$QTY, col="black", pch=15)
legend(x=as.Date("2022-09-01"), y=6750, 
       legend=c(paste0("Monthly total of launches, \ndata from ",
                       format(min(df.d$date),"%b %d, %Y")," thru ",
                       format(max(df.d$date),"%b %d, %Y")),"",
                "Daily median per month (right axis)","",
                paste0("Month-to-date lanches in ",
                       format(max(df.d$date),"%B \n%Y")," and similarly for ",
                       year(max(df.d$date))-1)),
       col=c("black",NA,"red",NA,"black"), pch=c(1,NA,1,NA,15), lty=c(1,NA,1,NA,NA), 
       cex=.8, bty="n")
par(new = TRUE) 
#plot(x=df.m_$PERIOD, y=df.m_$AVG, col="red", type="o", xlab="", ylab="", axes=FALSE)
plot(x=df.m_$PERIOD, y=df.m_$MDN, col="red", type="o", xlab="", ylab="", axes=FALSE)
axis(side=4, at=pretty(range(df.m_$AVG)), col="red", col.axis="red")  
# Trump–Putin Summit in Alaska. It was held on August 15, 2025
abline(v=as.Date("2025-08-15"), col="darkgray", lty=1, lwd=1)
text(x=as.Date("2025-08-15")+10, y=15, labels="Alaska\nMtg", col="dimgray", cex=0.7, adj=0)

# Plot 2 code ------------------------------------------------------------------+

boxplot(QTY ~ PERIOD, data=df.d, xaxt="n",
        outline=FALSE, frame=FALSE, # or frame.plot = FALSE
        xlab="", ylab="", main="Variations of daily launchers, per month")
k <- nrow(df.d %>% group_by(PERIOD) %>% summarise()) # ... number of rows
lb <- df.d %>% group_by(YEAR,MONTH) %>% summarise(n=n()) %>% 
  mutate(LABELS = if_else(MONTH==1, as.character(YEAR), NA_character_))
pos <- which(lb$LABELS != "" & !is.na(lb$LABELS))
axis(side=1, at=pos, labels=lb$LABELS[pos], las=1)
mdn.max <- max(df.bxp$stats[3,]) # ... max median
mdn.rct <- df.bxp$stats[3,ncol(df.bxp$stats)] # ... most-recent median
if (mdn.max==mdn.rct) {h=2} else {h=0}
abline(h=mdn.rct, col="red", lty=2, lwd=1) # most recent median
abline(h=mdn.max+h, col="blue", lty=1, lwd=1) # max median
text(x=1, y=max(mdn.max)-15, labels=paste("Most-recent median =",mdn.rct), col="red", cex=0.7, adj=0)
text(x=15, y=max(mdn.max)+h+15, labels=paste("Max median =",mdn.max), col="blue", cex=0.7, adj=0)
#legend(x=2,y=500,legend=c("Daily history from ", format(min(df.d$date),"%b %d, %Y"),
#                          " thru ",format(max(df.d$date),"%b %d, %Y")), cex=.85, bty="n")

dev.off() # --------------------------------------------------------------------+
