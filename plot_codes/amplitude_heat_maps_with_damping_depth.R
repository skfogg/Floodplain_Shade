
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

save(riveramp, file = "riveramp.RData")
save(shadyamp, file = "shadyamp.RData")
save(sunnyamp, file = "sunnyamp.RData")

load("riveramp.RData")
load("shadyamp.RData")
load("sunnyamp.RData")

####------ READ IN ALL DATA ------####
box_directory <- "C:/Users/skati/OneDrive - Montana State University/BoxMigratedData/Floodplain_Shade_Box/meacham_updated_results/"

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

just1_13 <- c(1,13)
for (i in c(1,13)){
  assign(eachmodel[i], readRDS(paste0(eachfolder[i], "/", eachmodel[i], "_dailymeans.RData")))
  assign(paste0(eachmodel[i], "_s"), readRDS(paste0(eachfolder[i], "/", eachmodel[i], "_modelstructure.RData")))
  # assign(paste0(eachmodel[i], "_100m"), readRDS(paste0(eachfolder[i], "/", eachmodel[i], "_first100m.RData")))
}


all_amplitudes <- function(x, x_structure){
  # amps <- matrix(NA, nrow = dim(x)["Z"], ncol = 413, byrow = T, dimnames = list(c(round(rev(x_structure[1,1,,"Z"])-48.5,2)),                                                                              c(x_structure[,1,1,"X"])))
  ampsdf <- data.frame(x = rep(x_structure[,1,1,"X"], times = dim(x_structure)["Z"]), 
                       y = rep(round(rev(x_structure[1,1,,"Z"])-rev(x_structure[1,1,,"Z"])[1],2), each = 413), 
                       z_amps = NA)
  for(i in 1:dim(x)["Z"]){
    for(j in 1:413){
      # amps[i,j] <- (max(x[i,j,1:24]) - min(x[i,j,1:24]))/2
      ampsdf$z_amps[j+(413*(i-1))] <- (max(x[i,j,1:24]) - min(x[i,j,1:24]))/2
    }
  }
  return(ampsdf)
}

allmodels <- lapply(eachmodel, get)
allmodels_s <- lapply(eachmodel, function(x) get(paste0(eachmodel, "_s")))

allamps <- list(24L)
for(i in 1:24){
  allamps[[i]] <- all_amplitudes(x = get(eachmodel[i]), 
                                 x_structure = get(paste0(eachmodel[i], "_s")))
}

interpolate_amps <- function(df){
  vi <- interp(x = df$x,
               y = df$y,
               z = df$z_amps,
               xo = seq(0,2000,by = 0.1),
               yo = seq(min(df$y),0, by = 0.1))
  return(raster(vi))
}

## THIS TAKE A WHILE TO RUN
## Load the "amplitude_rasters.RData file below: called "t" in the environment
#interped_rasters <- lapply(allamps, interpolate_amps)
#t <- interped_rasters
#save(t, file = "amplitude_rasters.RData")

load("amplitude_rasters.RData")

for(i in seq(24,1,by = -1)){
  png(paste0("plots/amp_heat_map_", i,".png"),
      width = 800*5,
      height = 500*5,
      res=72*5)
  par(cex.lab = 4,
      cex.axis = 1.5,
      mar = c(3,3,3,6))
  vadose_line <- as.numeric(str_split(eachmodel[i], "_")[[1]][2])
  plot(t[[i]], ylim = c(-15,0), 
       main = paste0("Model Scenario: K = ",
                     str_remove(str_split(eachmodel[i], "_")[[1]][1], "k"),
                     "; vadose = ",
                     str_split(eachmodel[i], "_")[[1]][2],
                     "m; floodplain = ",
                     ifelse(str_split(eachmodel[i], "_")[[1]][3] == "riveronly", 
                            "Control",
                            ifelse(str_split(eachmodel[i], "_")[[1]][3] == "sunny", 
                                   "Unshaded",
                                   ifelse(str_split(eachmodel[i], "_")[[1]][3] == "shady", 
                                          "Shaded")
                                   )
                            )
                     ), 
       col = hcl.colors(15,"Plasma"),
       asp = NA,
       breaks = c(0:14))
  abline(h = vadose_line*(-1), lty = 2, col = "white", lwd = 2)
  abline(h = (vadose_line+3)*(-1), lty = 2, col = "white", lwd = 2)
  
  contour(t[[i]], add = T, levels = c(round(riveramp*exp(-5:-1),2)), col = "white", lwd = 2, cex = 4,
          labels = paste0(round(exp(-5:-1),3)*100,"%"))
  
  if(str_split(eachmodel[i], "_")[[1]][3] == "sunny"){
    contour(t[[i]], 
            add = T, 
            levels = c(round(sunnyamp*exp(-5:-1),2)), 
            col = "greenyellow", lwd = 3, cex = 4, lty = 1,
            labels = paste0(round(exp(-5:-1),3)*100,"%"))
  }
  if(str_split(eachmodel[i], "_")[[1]][3] == "shady"){
    contour(t[[i]], add = T, levels = c(round(shadyamp*exp(-5:-1),2)), 
            col = "greenyellow", lwd = 3, cex = 4, lty = 1,
            labels = paste0(round(exp(-5:-1),3)*100,"%"))
  }
  
  dev.off()
  }


eachmodel
k1 <- t[[1]]
k4 <- t[[13]]
# hz_bottom <- 34

# k1 <- k100_0.5_sunny
# k4 <- k400_0.5_sunny
# 
# dim(k1)
# plot(k1[32,,1])

k1_con <- rasterToContour(k1, levels = c(round(sunnyamp*exp(-1),2)))
k4_con <- rasterToContour(k4, levels = c(round(sunnyamp*exp(-1),2)))
plot(k1, asp = "NA")
plot(k1_con, asp = "NA", add = T)

plot(k4, asp = "NA")
plot(k4_con, asp = "NA", add = T)

plot(k4_con, asp="NA", xlim = c(1,500), ylim = c(-6,-4))
plot(k1_con, asp="NA", col = "blue", add = T)



k1_con
