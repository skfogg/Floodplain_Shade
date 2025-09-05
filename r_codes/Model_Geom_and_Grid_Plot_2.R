plotfolderpath <- "C:\\Users\\Katie Fogg\\Desktop\\HGSwork\\pretty_plots\\"
source("C:\\Users\\Katie Fogg\\Desktop\\HGSwork\\r_codes\\functions\\loadStructureData.R")

soil_2.0m_structure_shady_100 <- loadStructureData("soil_2.0m", "shady", "100")

xs <- soil_2.0m_structure_shady_100[,2,,"X"]
zs <- soil_2.0m_structure_shady_100[,2,,"Z"]

xs <- k100_2.0_shady_s[,2,,"X"]
zs <- k100_2.0_shady_s[,2,,"Z"]



png("plots/ModelGeomAndGrid_2.png",
    width = 1000*5,
    height = 500*5,
    res=72*5)
par(bty = "l",
    mar = c(5,5,4,1),
    oma = c(0,0,0,0),
    yaxt = "s",
    cex.axis = 1.5,
    cex.lab = 1.5,
    cex.main= 2,
    mfrow = c(1,1))
plot(c(-300,2110), c(-1,51), 
     type ="n",
     xlab = "x-dimension (m)",
     ylab = "z-dimension (m)",
     main = "Model Geometry")
segments(0,20,2000,0, lwd = 2)
segments(0,19.5,2000,-0.5, lwd = 2, col = "red")
segments(0,45,2000,25, lwd = 2)
segments(0,48,2000,28, lwd = 2)
segments(0,50,2000,30, lty= 2, lwd = 2)

segments(0,48,0,20, lwd = 2)
segments(-10,45,-10,20, lwd = 2, col = "red")
segments(-10,45,-10,48, lwd = 3, col = "dodgerblue")

segments(2000,28,2000,0, lwd = 2)
segments(2010,25,2010,0, lwd = 2, col = "red")
segments(2010,25,2010,28, lwd = 3, col = "dodgerblue")

segments(0,48,0,50, lwd = 2, lty= 2)
segments(-10,48,-10,50, lwd = 2, col = "red")

segments(2000,28,2000,30, lwd = 2, lty = 2)
segments(2010,28,2010,30, lwd = 2, col = "red")

points(200,46.8, pch = 6, cex = 1.3, lwd = 2)

# 340, 339
text(1000,25,"Bedrock", srt = 350, cex = 1.5)
text(1000,36.5,"Gravel Aquifer", srt = 350, cex = 1.4)
text(1000,39.1,"Vadose Zone", srt = 350, cex = 0.9)
#text(6,36.6,"{", pos= 2, srt = 359, cex = 2.3)

segments(-60, 48.6, -60, 45.5, lwd = 3, lend = 2, col = "darkorange")
segments(-80, 47.3, -60, 47.0, lwd = 3, lend = 2, col = "darkorange")

segments(0,52,2000,32, lty= 1, lwd = 3, lend = 2, col = "darkorange")
segments(1000,42,1000,45, lty= 1, lwd = 3, lend = 2, col = "darkorange")


# segments(-20, 36.8, 30, 36.3, lwd =3, lend = 2, col = "gray45")
# segments(30, 36.3, 20,37, lwd = 3, lend = 2, col = "gray45")
# segments(30, 36.3, 20,35.6, lwd = 3, lend = 2, col = "gray45")
# 
# segments(1980, 26.8, 1030, 26.3, lwd = 3, lend = 2, col = "gray45")
# segments(2030, 26.3, 1020, 27, lwd =3, lend = 2, col = "gray45")
# segments(2030, 26.3, 1020, 25.6, lwd = 3, lend = 2, col = "gray45")

text(-200,47,
     "Specified\nTemperature", cex = 1.3, 
     col = "darkorange",
     font = 3)
text(1000,48,
     "Specified\nTemperature", cex = 1.3, 
     col = "darkorange",
     font = 3)
# text(2080,25.4, "Constant\nHead", cex = 1.3, col = "gray45",
#      font = 3)

legend("bottomleft", c("No-flow Boundary", "Constant Head Boundary"), 
       col = c("red", "dodgerblue"),
       lwd = c(2,3),
       bty = "n",
       cex = 1.3)

dev.off()