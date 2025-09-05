



xs <- k100_2.0_shady_s[,2,,"X"]
zs <- k100_2.0_shady_s[,2,,"Z"]

xdist <- numeric(412)
for(i in 1:412){
  xdist[i] <- k100_2.0_shady_s[,2,1,"X"][i+1] - k100_2.0_shady_s[,2,1,"X"][i]
}

xdens <- 1/xdist

zdist <- numeric(66)
for(i in 1:66){
  zdist[i] <- rev(k100_2.0_shady_s[1,2,,"Z"])[i] - rev(k100_2.0_shady_s[1,2,,"Z"])[i+1]
}

zdens <- 1/zdist

xden_matrix <- matrix(xdens, nrow = 50, ncol = 413, byrow = T)
zden_matrix <- matrix(zdens, nrow = 50, ncol = 413)

density <- xden_matrix * zden_matrix

# nodesdf <- data.frame(x = rep(x_structure[,1,1,"X"], times = dim(x_structure)["Z"]), 
#                       y = rep(round(rev(x_structure[1,1,,"Z"])-rev(x_structure[1,1,,"Z"])[1],2), each = 413), 
#                       d = NA)
zvals <- rev(k100_2.0_shady_s[1,1,,"Z"]) - rev(k100_2.0_shady_s[1,1,,"Z"])[1]
zvals <- zvals[-1]

nodesdf <- data.frame(x = k100_2.0_shady_s[,1,1,"X"][-1],
                      y = rep(zvals[1], 
                              times = 412),
                      density = xdens * zdens[1])

for(i in 2:66){
  perz <- data.frame(x = k100_2.0_shady_s[,1,1,"X"][-1],
             y = rep(zvals[i], 
                     times = 412),
             density = xdens * zdens[i])
  nodesdf <- rbind(nodesdf, perz)
}

head(nodesdf)
length(nodesdf[is.na(nodesdf$d),3])
anyNA(nodesdf)


nodesinterp <- interp(x = nodesdf$x,
             y = nodesdf$y,
             z = nodesdf$density,
             xo = seq(0,2000,by = 0.1),
             yo = seq(-30,0, by = 0.1))
ni <- raster(nodesinterp)
ni
plot(ni, asp = NA)
plot(ni, asp = NA, ylim = c(-15,-0.1), xlim = c(0.1,15))

summary(ni)


linew <- 2
png("plots/modelGeom.png",
       width = 1000*5,
       height = 500*5,
       res=72*5)
par(bty = "n",
    cex.axis = 1.5,
    cex.lab = 1.5,
    cex.main= 2,
    mar = c(5,5,3,5))
plot(ni, asp = NA, ylim = c(-30,0), xlim = c(0,2000),
     xaxt = "n", yaxt= "n")
abline(h = -5, lwd = linew)
abline(h = -2, lwd = linew)
abline(h = -0, lty = 2, lwd = linew)
abline(h = -29.9, lwd = linew)
segments(2000,-30,2000, -2, lty = 1, lwd = linew)
segments(0,-30,0, -2, lty = 1, lwd = linew)
segments(2000,-2,2000, 0, lty = 2, lwd = linew)
segments(0,-2,0, 0, lty = 2, lwd = linew)
axis(1, at = seq(0,2000,by = 500), line = 1)
axis(2, at = seq(-30,0,by = 10), line = 1)

dev.off()


png("plots/modelGeom_zoomed.png",
    width = 600*5,
    height = 500*5,
    res=72*5)
par(bty = "n",
    cex.axis = 1.5,
    cex.lab = 1.5,
    cex.main= 2,
    mar = c(5,5,3,5))
plot(ni, asp = NA, ylim = c(-15.1,-0.1), xlim = c(0,15),
     xaxt = "n", yaxt= "n")
abline(h = -5, lwd = linew)
abline(h = -2, lwd = linew)
abline(h = -0.2, lty = 2, lwd = linew)
abline(h = -29.9, lwd = linew)
segments(0.1,-30,0.1, -2, lty = 1, lwd = linew)
segments(0.1,-2,0.1, 0, lty = 2, lwd = linew)
axis(1, at = c(0.1, seq(3,15,by=3)), line = 1, labels = c("0", "3", "6", "9", "12", "15"))
axis(2, at = c(-0.2, seq(-3,-15,by=-3)), line = 1, labels = c("0", "-3","-6", "-9", "-12", "-15"))
dev.off()

drast <- raster(density)
plot(drast, col = hcl.colors(20, "YlOrBr", rev = T))

image(drast)

 # png(paste0(plotfolderpath, "ModelGeomAndGrid.png"),
 #    width = 1000*5,
 #    height = 900*5,
 #    res=72*5)
par(bty = "l",
    mar = c(2,5,4,1),
    oma = c(5,0,0,0),
    yaxt = "s",
    cex.axis = 1.5,
    cex.lab = 1.5,
    cex.main= 2,
    mfrow = c(2,1))
plot(c(-110,1110), c(-1,41), 
     type ="n",
     xlab = "",
     ylab = "Z dimension (m)",
     main = "Model Geometry")
segments(0,10,1000,0, lwd = 2)
segments(0,35,1000,25, lwd = 2)
segments(0,38,1000,28, lwd = 2)
segments(0,40,1000,30, lty= 2, lwd = 2)
segments(0,40,0,10, lwd = 2)
segments(1000,30,1000,0, lwd = 2)
points(200,36.8, pch = 6, cex = 1.3, lwd = 2)
text(500,20,"Bedrock", srt = 353.5, cex = 1.5)
text(500,31.5,"Hyporheic Zone", srt = 353.5, cex = 1.5)
text(500,34,"Unsaturated Sediment", srt = 353.5, cex = 0.9)
#text(6,36.6,"{", pos= 2, srt = 359, cex = 2.3)
segments(-20, 36.8, 30, 36.3, lwd =3, lend = 2, col = "gray45")
segments(30, 36.3, 20,37, lwd = 3, lend = 2, col = "gray45")
segments(30, 36.3, 20,35.6, lwd = 3, lend = 2, col = "gray45")

segments(980, 26.8, 1030, 26.3, lwd = 3, lend = 2, col = "gray45")
segments(1030, 26.3, 1020, 27, lwd =3, lend = 2, col = "gray45")
segments(1030, 26.3, 1020, 25.6, lwd = 3, lend = 2, col = "gray45")

text(-70,36.8, "River\nDown-\nwelling", cex = 1.3, col = "gray45",
     font = 3)
text(1080,25.4, "Free\nDrainage", cex = 1.3, col = "gray45",
     font = 3)

plot(as.vector(xs),
     as.vector(zs),
     pch = ".",
     xlim = c(-110,1110),
     ylim = c(-1,41),
     bty = "L",
     ylab = "Z-Dimension (m)",
     xlab = "",
     main = "Model Nodes",
     col = "black")

mtext("X-Dimension (m)",
      side = 1,
      outer = T,
      line = 2, cex = 1.5)

dev.off()