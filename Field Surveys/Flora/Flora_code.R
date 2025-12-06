
## Mean richness per quadrat ##

north_rich <- aggregate(scientificName ~ eventID, data = North, FUN = function(x) length(unique(x)))
names(north_rich)[2] <- "Richness"
names(north_rich)[1] <- "Quadrat"

north_mean <- mean(north_rich$Richness)
# = 4.53

south_rich <- aggregate(scientificName ~ eventID, data = South, FUN = function(x) length(unique(x)))
names(south_rich)[2] <- "Richness"
names(south_rich)[1] <- "Quadrat"

south_mean <- mean(south_rich$Richness)
# = 3.61

north_rich$Site <- "North"
south_rich$Site <- "South"

rich_all <- rbind(north_rich, south_rich)

## boxplot because I think better representation - can visualize the variation in data. 
par(mfrow = c(1, 2))
boxplot(Richness ~ Site, data = rich_all, ylab = "Species richness per quadrat", xlab = "Proposed Site", col = "lightgrey", border = "black", ylim = c(0, 10))

median(north_rich$Richness)
median(south_rich$Richness)

## total species richness for the north and south plot (i.e. number of distinct species)

total_rich_north <- length(unique(North$scientificName))
total_rich_south <- length(unique(South$scientificName))

total_richness <- c(North = total_rich_north, South = total_rich_south)

barplot(total_richness, ylab = 'Total Species Richness', xlab = 'Proposed Site', ylim = c(0,25))


## similarity in species composition between hills ##
north_species <- unique(North$scientificName)
south_species <- unique(South$scientificName)

shared <- intersect(north_species, south_species)
north_only <- setdiff(north_species, south_species)
south_only <- setdiff(south_species, north_species)

length(shared)
length(north_only)
length(south_only)

install.packages('ggVennDiagram')
library(ggVennDiagram)
library(ggplot2)

species <- list(North = north_species, South = south_species)

par(mfrow = c(1,1))

ggVennDiagram(species, label_alpha = 0) + scale_fill_gradient(low  = "#aed6f1", high = "#fadbd8") + theme_void() + theme(legend.position = "none", text = element_text(size = 14))

### pie charts of total percentage cover of each species to show dominant species and overall composition ##
total_cover_n <- aggregate(North$organismQuantity ~ North$scientificName, FUN = sum)
total_cover_s <- aggregate(South$organismQuantity ~ South$scientificName, FUN = sum)
par(mfrow=c(1,2))
pie(total_cover_n$`North$organismQuantity`, labels=total_cover_n$`North$scientificName`, main="North")
pie(total_cover_s$`South$organismQuantity`, labels=total_cover_s$`South$scientificName`, main="South")

# calculating dominance percentages ##
sum(total_cover_n$`North$organismQuantity`)
# 5775

#Avenella_flexuosa
#548
#548/5775*100 = 9.5%
#Calluna_vulgaris
#605
#605/5775*100 = 10.5%
#Galium_mollugo
#1045
#1045/5775*100 = 18.1%
#Pteridium_aquilinum
#1050
#1050/5775*100 = 18.18%
#Rhytidadelphus_triquetrus
#1270 
#1270/5775*100 = 22.0%

sum(total_cover_s$`South$organismQuantity`)
#3472
#Nardus stricta
#2150/3472*100 = 61.9%
