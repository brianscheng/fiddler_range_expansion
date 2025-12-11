##Uca Map

require(here)
require(dplyr)
require(usmap)
require(raster)
require(maps)
require(mapdata)
require(ggplot2)


sites<-read.csv(here('PLD','Data','uca_collection_sites.csv'))
sites
str(sites)

#Before####
sites19<-filter(sites, years=='2019')
sites04<-filter(sites, years=='2004')
sites.all<-filter(sites, years=='all')

us<-getData('GADM',country='US',level=1)
plot(us,xlim=c(-71,-69.5), ylim=c(41.2, 42.7), col='gray80',border='gray40',axes=T,las=1)
points(sites$lon, sites$lat, col='blue', cex=1, pch=16)




#PADI Grant Proposal Map####
us<-getData('GADM',country='US',level=1)
sites.old<-filter(sites, years=='old')
sites.new<-filter(sites, years=='new')
plot(us,xlim=c(-71,-69.5), ylim=c(41.2, 43.7), col='gray80',border='gray40',axes=T,las=1)
points(sites.old$lon, sites.old$lat, col='black', cex=1.5, pch=15)
points(sites.new$lon, sites.new$lat, col='red', cex=1.5, pch=15)
legend(x='topright', legend = c('Expanded Range Sites', 'Sanford et al. Sites'), col=c('red','black'), cex = 1, pch =15, text.font = 1)

jpeg('Uca_map_ecogss.jpeg', width = 1000, height = 1000)
plot(us,xlim=c(-71,-69.5), ylim=c(41.2, 43.7), col='gray80',border='gray40',axes=T,las=1, cex.axis=1.2)
dev.off()

#Spatial Stats Map####
setwd('~/Documents/spatial stats/main_project/Figures/')
ppi=300
png("Uca_map_spatial_stats.png",width=12*ppi, height=9*ppi, res=ppi)
us<-getData('GADM',country='US',level=1)
plot(us,xlim=c(-71,-69.5), ylim=c(41.2, 44.9), col='gray80',border='gray40',axes=T,las=1)
points(sites$lon, sites$lat, col='blue', cex=1, pch=16)
dev.off()



