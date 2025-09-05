library(raster)
library(lubridate)
#library(terra)
#library(tidyverse)
library(akima)
library(zoo)
library(xts)
library(stringr)


river <- read.table("C:\\Users\\skati\\OneDrive - Montana State University\\BoxMigratedData\\Floodplain_Shade_inputDocs\\Boundary_Conditions\\new_bcs_dec_3_2021\\river.txt",
                    skip = 1,
                    col.names = c("s", "e", "temp"))
shady <- read.table("C:\\Users\\skati\\OneDrive - Montana State University\\BoxMigratedData\\Floodplain_Shade_inputDocs\\Boundary_Conditions\\new_bcs_dec_3_2021\\shady.txt",
                    skip = 1,
                    col.names = c("s", "e", "temp"))
sunny <- read.table("C:\\Users\\skati\\OneDrive - Montana State University\\BoxMigratedData\\Floodplain_Shade_inputDocs\\Boundary_Conditions\\new_bcs_dec_3_2021\\sunny.txt",
                    skip = 1,
                    col.names = c("s", "e", "temp"))

riverx <- xts(zoo(river$temp, order.by = ymd_hms("2020-01-01 00:00:00")+river$s))
riveramp <- (max(apply.daily(riverx["2020"], mean)) - min(apply.daily(riverx["2020"], mean)))/2

shadyx <- xts(zoo(shady$temp, order.by = ymd_hms("2020-01-01 00:00:00")+shady$s))
shadyamp <- (max(apply.daily(shadyx["2020"], mean)) - min(apply.daily(shadyx["2020"], mean)))/2

sunnyx <- xts(zoo(sunny$temp, order.by = ymd_hms("2020-01-01 00:00:00")+sunny$s))
sunnyamp <- (max(apply.daily(sunnyx["2020"], mean)) - min(apply.daily(sunnyx["2020"], mean)))/2


dd_river <- riveramp*exp(-1)
dd_shady <- shadyamp*exp(-1)
dd_sunny <- sunnyamp*exp(-1)


####------ READ IN ALL DATA ------####
box_directory <- "C:/Users/skati/OneDrive - Montana State University/BoxMigratedData/Floodplain_Shade_Box/meacham_updated_results/"
#"C:/Users/skati/Box/Floodplain_Shade_Box/meacham_updated_results/"

kvals <- rep(c("100", "400"), each = 12)
bcvals <- rep(rep(c("sunny", "shady", "riveronly"), each = 4), times = 2)
soilvals <- rep(c("0.5", "1.0", "2.0", "3.0"), times = 6)

eachfolder <- numeric(24)
for (i in 1:24){
  eachfolder[i] <- paste0(box_directory, "K_", kvals[i], "m_day/", bcvals[i], "/", "soil_", soilvals[i], "m")
}

eachmodel <- numeric(24)
for (i in 1:24){
  eachmodel[i] <- paste0("k", kvals[i], "_", soilvals[i], "_", bcvals[i])
}


for (i in 1:24){
  #assign(eachmodel[i], readRDS(paste0(eachfolder[i], "/", eachmodel[i], "_dailymeans.RData")))
  #assign(paste0(eachmodel[i], "_s"), readRDS(paste0(eachfolder[i], "/", eachmodel[i], "_modelstructure.RData")))
  assign(paste0(eachmodel[i], "_100m"), readRDS(paste0(eachfolder[i], "/", eachmodel[i], "_first100m.RData")))
}

dielList_shady_100 <- list(k100_0.5_shady_100m, k100_1.0_shady_100m, k100_2.0_shady_100m, k100_3.0_shady_100m)
dielList_sunny_100 <- list(k100_0.5_sunny_100m, k100_1.0_sunny_100m, k100_2.0_sunny_100m, k100_3.0_sunny_100m)
dielList_riveronly_100 <- list(k100_0.5_riveronly_100m, k100_1.0_riveronly_100m, k100_2.0_riveronly_100m, k100_3.0_riveronly_100m)

dielList_shady_400 <- list(k400_0.5_shady_100m, k400_1.0_shady_100m, k400_2.0_shady_100m, k400_3.0_shady_100m)
dielList_sunny_400 <- list(k400_0.5_sunny_100m, k400_1.0_sunny_100m, k400_2.0_sunny_100m, k400_3.0_sunny_100m)
dielList_riveronly_400 <- list(k400_0.5_riveronly_100m, k400_1.0_riveronly_100m, k400_2.0_riveronly_100m, k400_3.0_riveronly_100m)

localbox <- "C:/Users/skati/OneDrive - Montana State University/BoxMigratedData/"
outtimes <- read.table(paste0(localbox, "HGSwork/outputTimes_inputTemps/OutputTimesYr7_fulldays.txt"))
days <- ymd_hms("2021-01-01 00:00:00") + (outtimes$V1[seq(1,by = 23, length.out = 24)]-(365*86400*7))
alltimes <- ymd_hms("2021-01-01 00:00:00") + (outtimes$V1-(365*86400*7))
thickness <- c("Soil 0.5m", "Soil 1.0m", "Soil 2.0m", "Soil 3.0m")


#################
t_idx <- seq(2,24,5)
days_id <- t_idx
starttimes <- days_id*24 - 23
daytimes <- mapply(function(s) seq(s, s+23, by = 5),
                  starttimes)
daytimesvector <- c(daytimes[,1], daytimes[,2], daytimes[,3], daytimes[,4], daytimes[,5])
lubridays <- ymd_hms("2021-01-01 00:00:00") + (outtimes$V1[seq(1,by = 23, length.out = 24)]-(365*86400*7))
#################

time_idx <- seq(1,24, by = 4)+1

day_starts <- seq(1,by = 24, length.out = 24)
day_ends <- seq(24, by = 24, length.out = 24)

x_idx = 2:95
time_idx <- c(1,5,9,13,17,21)
day_starts_2 <- seq(1,by = 24, length.out = 24)[time_idx]
day_ends_2 <- seq(24, by = 24, length.out = 24)[time_idx]
hours_idx <- seq(0, 23, by = 4)+1
aquifer_z_idx <- 18:47 

daily_time_idx <- rep(day_starts_2, each = 6) + rep(hours_idx, times = 6) 

daily_time_idx <- daytimesvector
plotlwd <- 3

x = k400_0.5_riveronly_100m
modelrun = thickness[1]



plot(x[x_idx,2,30,1,"X"], rowMeans(x[x_idx,2,aquifer_z_idx, 25, "temp"]), lwd = plotlwd)
mapply(function(t,c) lines(x[x_idx,2,30,1,"X"], rowMeans(x[x_idx,2,aquifer_z_idx, t, "temp"]), col = c, lwd = plotlwd),
       daily_time_idx,
       rep(hcl.colors(24,"Fall")[t_idx], each = 5))

theseDays <- c("2021-01-16", "2021-04-01",
               "2021-06-15", "2021-08-29",
               "2021-11-12")

riveramps <- numeric(5)
for(i in 1:5){
  riveramps[i] <- (max(riverx[theseDays[i]]) - 
                  min(riverx[theseDays[i]]))/2
}

dim(x)

starts <- seq(25,525,by = 120)
ends <- starts+23

riveramps * exp(-1)

i=1

x_amp_loc

x_amps <- numeric(50)
x_amp_loc <- data.frame(day_index = numeric(5), 
                        e1_amp_loc = numeric(5),
                        e2_amp_loc = numeric(5),
                        e3_amp_loc = numeric(5),
                        e4_amp_loc = numeric(5),
                        e5_amp_loc = numeric(5))

plotacrosstime_daily <- function(x, modelrun) {
   for(j in 1:5){
    for(i in 1:50){
      x_amps[i] <- (max(colMeans(x[i,1,18:47,starts[j]:ends[j],"temp"]))-
                      min(colMeans(x[i,1,18:47,starts[j]:ends[j],"temp"])))/2
    }
    x_amp_df <- data.frame(amps = x_amps, 
                           idx = x[1:50,2,30,1,"X"], 
                           e1 = abs(x_amps - riveramps[j]*exp(-1)),
                           e2 = abs(x_amps - riveramps[j]*exp(-2)),
                           e3 = abs(x_amps - riveramps[j]*exp(-3)),
                           e4 = abs(x_amps - riveramps[j]*exp(-4)),
                           e5 = abs(x_amps - riveramps[j]*exp(-5)))
    x_amp_loc$e1_amp_loc[j] <- x_amp_df[x_amp_df$e1 == min(abs(x_amps - (riveramps[j]*exp(-1)))), "idx"]
    x_amp_loc$e2_amp_loc[j] <- x_amp_df[x_amp_df$e2 == min(abs(x_amps - (riveramps[j]*exp(-2)))), "idx"]
    x_amp_loc$e3_amp_loc[j] <- x_amp_df[x_amp_df$e3 == min(abs(x_amps - (riveramps[j]*exp(-3)))), "idx"]
    x_amp_loc$e4_amp_loc[j] <- x_amp_df[x_amp_df$e4 == min(abs(x_amps - (riveramps[j]*exp(-4)))), "idx"]
    x_amp_loc$e5_amp_loc[j] <- x_amp_df[x_amp_df$e5 == min(abs(x_amps - (riveramps[j]*exp(-5)))), "idx"]
    x_amp_loc$day_index[j] <- j
  }
  
  plot(x[x_idx,2,30,1,"X"], 
       rowMeans(x[x_idx,2,aquifer_z_idx, daily_time_idx[1], "temp"]),
       # colMeans(temp[aquifer_z_idx,x_idx,daily_time_idx[1]]),
       type = "l",
       col = "white",
       ylim = c(0,22),
       lwd = plotlwd,
       ylab = expression(paste("Temperature (", degree, "C)")),
       xlab = "Flow Path Length (m)",
       # main = modelrun,
       xlim = c(0,10))
  
  
  mapply(function(t,c) lines(x[x_idx,2,30,1,"X"], rowMeans(x[x_idx,2,aquifer_z_idx, t, "temp"]), col = c, lwd = plotlwd),
         daily_time_idx,
         rep(hcl.colors(24,"Fall")[t_idx], each = 5)
  )
  # mapply(function(t, xl, el) points(el, rowMeans(x[x_idx,2,aquifer_z_idx, t, "temp"])[xl], col = "black"),
  #        t = daily_time_idx,
  #        xl = rep(x_amp_loc$x_id, each = 5),
  #        el = rep(x_amp_loc$e1_amp_loc, each = 5))
  abline(v = mean(x_amp_loc$e1_amp_loc), col = "gray45", lwd = 2)
  abline(v = mean(x_amp_loc$e2_amp_loc), col = "gray45", lwd = 2)
  abline(v = mean(x_amp_loc$e3_amp_loc), col = "gray45", lwd = 2)
  
  text(mean(x_amp_loc$e1_amp_loc)-0.2, 19.6, labels = paste(round(exp(-1)*100,1), "%"), srt = 90, adj = 0)
  text(mean(x_amp_loc$e2_amp_loc)-0.2, 19.6, labels = paste(round(exp(-2)*100,1), "%"), srt = 90, adj = 0)
  text(mean(x_amp_loc$e3_amp_loc)-0.2, 19.6, labels = paste(round(exp(-3)*100,1), "%"), srt = 90, adj = 0)
  
}

# plotacrosstime_daily(k400_0.5_riveronly_100m, thickness[1])
# abline(v = mean(x_amp_loc$e1_amp_loc), col = "gray45", lwd = 2)
# abline(v = mean(x_amp_loc$e2_amp_loc), col = "gray45", lwd = 2)
# abline(v = mean(x_amp_loc$e3_amp_loc), col = "gray45", lwd = 2)
# abline(v = mean(x_amp_loc$e4_amp_loc), col = "gray45", lwd = 2)

thickness <- c("Soil 0.5m", "Soil 1.0m", "Soil 2.0m", "Soil 3.0m")

#### --- K100 --- ####
png("plots/compare_diel_thickness_and_shade_k_100_2.png",
    height = 1000*5,
    width = 900*5,
    res = 72*5)
par(mfcol = c(4,3),
    oma = c(4,4,4,0),
    mar = c(2,2,2,1),
    cex.main = 2,
    cex.axis = 1.8)

## RIVER ONLY ##
mapply(plotacrosstime_daily,
       dielList_riveronly_100,
       thickness)

## SHADY ##
mapply(plotacrosstime_daily,
       dielList_shady_100,
       thickness)

## SUNNY ##
mapply(plotacrosstime_daily,
       dielList_sunny_100,
       thickness)
mtext(expression(paste("Temperature (", degree, " C)")), side = 2,
      line = 1, outer = T,
      cex = 2)
mtext("Flow Path Length (m)", side = 1, line = 2, outer = T,
      cex = 2)
dev.off()

#### --- K400 --- ####
png("plots/compare_diel_thickness_and_shade_k_400_2.png",
    height = 1000*5,
    width = 900*5,
    res = 72*5)
par(mfcol = c(4,3),
    oma = c(4,4,4,0),
    mar = c(2,2,2,1),
    cex.main = 2,
    cex.axis = 1.8)

## RIVER ONLY ##
mapply(plotacrosstime_daily,
       dielList_riveronly_400,
       thickness)

## SHADY ##
mapply(plotacrosstime_daily,
       dielList_shady_400,
       thickness)

## SUNNY ##
mapply(plotacrosstime_daily,
       dielList_sunny_400,
       thickness)
mtext(expression(paste("Temperature (", degree, " C)")), side = 2,
      line = 1, outer = T,
      cex = 2)
mtext("Flow Path Length (m)", side = 1, line = 2, outer = T,
      cex = 2)
dev.off()



### Reduced to singal plot per K val:
png("plots/diel_damp_depth.png",
    height = 1000*5,
    width = 600*5,
    res = 72*5)
par(mfrow = c(2,1),
    oma = c(4,4,0,0),
    mar = c(2,2,2,1),
    cex.main = 2,
    cex.axis = 1.8)

plotacrosstime_daily(dielList_riveronly_100[[2]], thickness[2])
plotacrosstime_daily(dielList_riveronly_400[[2]], thickness[2])
mtext(expression(paste("Temperature (", degree, " C)")), side = 2,
      line = 1, outer = T,
      cex = 2)
mtext("Flow Path Length (m)", side = 1, line = 2, outer = T,
      cex = 2)

dev.off()