#### CANOPY PHOTOS----
library(raster)
library(stringr)
library(hemispheR)
library(ggplot2)
library(hrbrthemes)

#Get list of files
date <- "6-28-2023"
trt <- "Unurned"
path <- paste("Photos", date, trt, "TIFF", sep = "/")

file.list <- list.files(path = path, pattern = "Canopy")

####Load in canopy tiff files----
for(i in 1:length(file.list)){
 quad <- str_sub(file.list[i], start = 1, end = 4)
 
 assign(paste("Can", quad, sep = "_"), stack(paste(path, file.list[i], sep = "/")))
}

####Binarize----
bin.images <- list()
for(i in 1:length(file.list)){
  quad <- str_sub(file.list[i], start = 1, end = 4)
  fish <- import_fisheye(filename = paste(path, file.list[i], sep = "/"),
                         channel = 3,
                         circ.mask = list(xc = 1936, yc = 1296, rc = 1300),
                         circular = FALSE)
  bin <- binarize_fisheye(img = fish)
  bin.images[i] <- bin
}

####GapFrac----
gap <- list()
for(i in 1:length(file.list)){
 gap[[i]] <- gapfrac_fisheye(img.bw = bin.images[[i]])
}

####Data sheet----
gap.data <- rbind.data.frame(gap[[1]], gap[[2]], gap[[3]], gap[[4]], gap[[5]], gap[[6]])
gap.data$date <- as.factor(date)
gap.data$Treatment <- trt

##write.csv(gap.data, file = "Data/GapFrac.csv", row.names = F)
prev.data <- read.csv("Data/GapFrac.csv")
new.data <- rbind.data.frame(prev.data, gap.data)
write.csv(new.data, file = "Data/GapFrac.csv", row.names = F)
prev.data <- read.csv("Data/GapFrac.csv")


####Plots----

new.data <- read.csv("Data/GapFrac.csv")
new.data$date <- as.factor(new.data$date)
#Image examples
quartz()
par(mfrow = c(1,3))
plot(`Can_B1-6`@layers[[3]], main = "Photo Ex. 1")
draw.circle(x = 1936,
            y = 1296,
            radius = 1300,
            border="yellow",
            lwd = 3)
plot(bin[[1]], main = "Binary Ex. 1")
gapfrac_fisheye(img.bw = bin.images[[1]], display = T)

#gap vs zenith degrees
unique(new.data$id)

quartz()
par(mfrow = c(2,3))
#B1-1
plot(x = new.data[new.data$id == "B1.1_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "B1.1_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "B1.1_Canopy.tif", 19],
     main = "Burned 1.1",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#B1-2
plot(x = new.data[new.data$id == "B1.2_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "B1.2_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "B1.2_Canopy.tif", 19],
     main = "Burned 1.2",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#B1-3
plot(x = new.data[new.data$id == "B1.3_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "B1.3_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "B1.3_Canopy.tif", 19],
     main = "Burned 1.3",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#B1-4
plot(x = new.data[new.data$id == "B1.4_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "B1.4_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "B1.4_Canopy.tif", 19],
     main = "Burned 1.4",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#B1-5
plot(x = new.data[new.data$id == "B1.5_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "B1.5_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "B1.5_Canopy.tif", 19],
     main = "Burned 1.5",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#B1-6
plot(x = new.data[new.data$id == "B1.6_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "B1.6_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "B1.6_Canopy.tif", 19],
     main = "Burned 1.6",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#U1-1
plot(x = new.data[new.data$id == "U1.1_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "U1.1_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "U1.1_Canopy.tif", 19],
     main = "Unburned 1.1",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#U1-2
plot(x = new.data[new.data$id == "U1.2_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "U1.2_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "U1.2_Canopy.tif", 19],
     main = "Unburned 1.2",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#U1-3
plot(x = new.data[new.data$id == "U1.3_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "U1.3_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "U1.3_Canopy.tif", 19],
     main = "Unburned 1.3",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#U1-4
plot(x = new.data[new.data$id == "U1.4_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "U1.4_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "U1.4_Canopy.tif", 19],
     main = "Unburned 1.4",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#U1-5
plot(x = new.data[new.data$id == "U1.5_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "U1.2_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "U1.5_Canopy.tif", 19],
     main = "Unburned 1.5",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

#U1-6
plot(x = new.data[new.data$id == "U1.6_Canopy.tif", 2],
     y = rowSums(new.data[new.data$id == "U1.6_Canopy.tif",c(3:10)]),
     pch = 20,
     col = new.data[new.data$id == "U1.6_Canopy.tif", 19],
     main = "Unburned 1.6",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")


#### Cumulative Plots----
new.data <- read.csv("Data/GapFrac.csv")
new.data$date <- as.factor(new.data$date)
new.data$Treatment <- as.factor(new.data$Treatment)
quartz()
par(mfrow = c(1,2))
plot(x = new.data[new.data$Treatment == "Burned", 2],
     y = rowSums(new.data[new.data$Treatment == "Burned", c(3,10)]),
     pch = 20,
     col = new.data[new.data$Treatment == "Burned", 19],
     main = "Burned Canopy Cover",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

plot(x = new.data[new.data$Treatment == "Unburned", 2],
     y = rowSums(new.data[new.data$Treatment == "Unburned", c(3,10)]),
     pch = 20,
     col = new.data[new.data$Treatment == "Burned", 19],
     main = "Unburned Canopy Cover",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")

par(mfrow = c(1,1))
plot(x = new.data[ , 2],
     y = rowSums(new.data[ , c(3,10)]),
     pch = 20,
     col = new.data[ , 20],
     main = "Canopy Cover",
     xlab = "Zenith Ring",
     ylab = "Gap Fraction")
legend(x = "right",
       legend = c("Burned", "Unburned"),
       pch = 20,
       col = c("black", "red"))


#### Cumulative Calculations----
new.data <- read.csv("Data/GapFrac.csv")
new.data$id <- as.factor(new.data$id)
new.data$date <- as.factor(new.data$date)
new.data$Treatment <- as.factor(new.data$Treatment)
ag.data <- aggregate(cbind(GF0_45, GF45_90, GF90_135, GF135_180, GF180_225, GF225_270, GF315_360) ~ id + date + Treatment, data = new.data, FUN = mean)

angle.mean <- NULL
for( i in 1:length(ag.data$id)){
  angle.mean[i] <- sum(ag.data[i, 4:10])/7
}
ag.data$angle.mean <- angle.mean

#write.csv(ag.data, "Data/AgGapFrac.csv", row.names = F)

plot.data <- ag.data[ag.data$date == "5-24-2023" | ag.data$date == "6-28-2023",]

quartz()
ggplot(data = plot.data, aes(x = date, y = angle.mean, fill = Treatment)) +
  geom_boxplot() +
  theme_ipsum() +
  ggtitle("Gap Fraction Analysis") +
  xlab("Date") +
  ylab("Proportion of Open Canopy")
