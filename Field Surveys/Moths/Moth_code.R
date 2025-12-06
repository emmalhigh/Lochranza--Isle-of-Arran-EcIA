### total richness ##

# north plot 
total_rich_north <- length(unique(North$scientificName))
# south plot
total_rich_south <- length(unique(South$scientificName))
# plotting 
total_richness <- c(North = total_rich_north, South = total_rich_south)
barplot(total_richness, ylab = 'Total species richness', xlab = 'Proposed Sites')

### richness by moth trap :) ###
# north plot
north_moth_rich <- aggregate(scientificName ~ eventID,
                             data = North,
                             FUN = function(x) length(unique(x)))

names(north_moth_rich)[2] <- "Richness"
# south plot 
south_moth_rich <- aggregate(scientificName ~ eventID,
                             data = South,
                             FUN = function(x) length(unique(x)))

names(south_moth_rich)[2] <- "Richness"

# plotting
north_moth_rich$Site <- 'North'
south_moth_rich$Site <- 'South'
trap_richness <- rbind(north_moth_rich, south_moth_rich)
barplot(trap_richness$Richness,names.arg = paste(trap_richness$Site, trap_richness$eventID, sep = " "), ylab = 'Species richness', xlab = 'Moth trap')



### species abundance by moth trap ##

north_abundance <- aggregate(organismQuantity ~ eventID, data = North, sum)
south_abundance <- aggregate(organismQuantity ~ eventID, data = South, sum)

sum(north_abundance$organismQuantity)
sum(south_abundance$organismQuantity)

trap_abundance <- rbind(north_abundance, south_abundance)

### species abundance total ##
north_abund <- aggregate(individualCount ~ scientificName, data = North, sum)
south_abund <- aggregate(individualCount ~ scientificName, data = South, sum)

scientificName <- union(north_abund$scientificName, south_abund$scientificName)

north_counts <- north_abund$individualCount[match(scientificName, north_abund$scientificName)]
south_counts <- south_abund$individualCount[match(scientificName, south_abund$scientificName)]
north_counts[is.na(north_counts)] <- 0
south_counts[is.na(south_counts)] <- 0
combined_counts <- rbind(North = north_counts, South = south_counts)
colnames(combined_counts) <- scientificName

totals <- colSums(combined_counts)
combined_counts <- combined_counts[, totals >= 2, drop = FALSE]

barplot(combined_counts, beside = TRUE, col = c("blue", "grey"), xlab = "Species", ylab = "Abundance", ylim = c(0, 15), cex.names = 0.8)
legend("topright", legend = c("North", "South"), fill = c("blue", "grey"))
