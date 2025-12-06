
# how many unique species identified on each hill - species richness:
North_richness <- length(unique(North$scientificName))
# = 14 on the north hill 
South_richness <- length(unique(South$scientificName))
# = 11 on the south hill 
# visualizing 
richness <- c(North = North_richness, South = South_richness)
barplot(richness, ylab = 'Species richness', xlab = 'Proposed Site')

# total abundance 

north_abundance <- sum(North$individualCount, na.rm = TRUE)
# = 57
south_abundance <- sum(South$individualCount, na.rm = TRUE)
# = 33
total_abundance <- c(North = north_abundance, South = south_abundance)

par(mfrow = c(1, 2))   # 1 row, 2 columns
barplot(total_abundance, ylab = 'Total abundance', xlab = 'Proposed Site', ylim = c(0, 60))
barplot(richness, ylab = 'Species richness', xlab = 'Proposed Site')

#### abundance graphs #####


north_abund <- aggregate(individualCount ~ scientificName, data = North, sum)
south_abund <- aggregate(individualCount ~ scientificName, data = South, sum)

scientificName <- union(north_abund$scientificName, south_abund$scientificName)

north_counts <- north_abund$individualCount[match(scientificName, north_abund$scientificName)]
south_counts <- south_abund$individualCount[match(scientificName, south_abund$scientificName)]
north_counts[is.na(north_counts)] <- 0
south_counts[is.na(south_counts)] <- 0
counts_combined <- rbind(North = north_counts, South = south_counts)
colnames(counts_combined) <- scientificName
totals <- colSums(counts_combined)
counts_combined <- counts_combined[, totals >= 2, drop = FALSE]


barplot(counts_combined, beside = TRUE, col = c("blue", "grey"), xlab = "Species", ylab = "Abundance", ylim = c(0, 20))
legend("topright", legend = c("North", "South"), fill = c("blue", "grey"))


#### please note in the report, the following code was used to generate slanted x axis labels but due to time constraints and the fact i couldnt get the code to work, i manually copy pasted a snapshot of the axis labels and placed this over the figure. 
par(mar = c(10, 5, 2, 1))
bp <- barplot(counts_combined, beside = TRUE, col = c("blue", "grey"), xlab = "Species", ylab = "Abundance", names.arg = FALSE, yaxt = "s")
axis(1, at = apply(bp, 2, mean), labels = FALSE)
text(x = apply(bp, 2, mean),y = par("usr")[3] - 0.5, labels = colnames(counts_combined),srt = 45, adj = 1,xpd = TRUE, cex = 0.8) 
