library(readxl)
library(ggplot2)
library(dplyr)
library(mgcv)



points <- read_excel("Data/lat-long_BS.xlsx")
# hybr$region <- factor(hybr$region)


rivers <- read_excel("Data/rivers_BS.xlsx")
rivers$Drainage_Area <- as.numeric(rivers$Drainage_Area)
rivers$Lat <- as.numeric(rivers$Lat)
rivers$Lon <- as.numeric(rivers$Lon)



nearest_dist <- function(XY, objects = river, x.name = "Lon", y.name = "Lat"){
  
  XY1 <-as.numeric(XY[,1])
  XY2 <- as.numeric(XY[,2])
  dist <- (acos(sin(XY1*pi/180)*sin(objects[ ,y.name]*pi/180) + cos(XY1*pi/180)*cos(objects[ ,y.name]*pi/180)*cos(XY2*pi/180 - objects[ ,x.name]*pi/180)) * 6371)
  
  MD <- data.frame(Min_dist = min(dist))
  cbind(objects[which(dist == min(dist)), ], MD)
  
}


# The distance to mouth of the neares river 

df_river <- nearest_dist(XY = points[1, c("lat", "long")], objects = rivers)

df_river[1,] <- NA

for(i in 1:nrow(points)) {
  df_river[i,] <- nearest_dist(XY = points[i, c("lat", "long")], objects = rivers)
  df_river$site[i] <- as.character(points$site)[i]
}


write.table(x = df_river, file = "clipboard", sep = "\t", row.names = F)

