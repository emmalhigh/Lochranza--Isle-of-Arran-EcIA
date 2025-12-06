
## species richness total ##
# north site
north_rich <- length(unique(North$scientificName))
# south site
south_rich <- length(unique(South$scientificName))
# plotting
richness <- c(North = north_rich, South = south_rich)
barplot(richness, ylab = 'Total Species Richness', xlab = 'Proposed Site')

## species richness per audiomoth ##
# north
richness_audiomoth <- tapply(North$scientificName,
                             North$eventID,
                             function(x) length(unique(x)))
barplot(richness_audiomoth, ylab = 'Species Richness Per Audiomoth', xlab = 'North Proposed Site')
# south
richness_audiomoth_s <- tapply(South$scientificName,
                             South$eventID,
                             function(x) length(unique(x)))
barplot(richness_audiomoth_s, ylab = 'Species Richness Per Audiomoth', xlab = 'South Proposed Site')


## combined plot ## 
richness_both <- c(North = richness_audiomoth, South = richness_audiomoth_s)

cols <- ifelse(grepl("North", names(richness_both)), "blue", "grey")
names(richness_both) <- sub("^North\\.|^South\\.", "", names(richness_both))
barplot(richness_both, ylab = 'Species Richness Per Audiomoth', xlab = 'Audiomoth Site Code', col = cols, beside = TRUE)
legend("topright", legend = c("North", "South"), fill = c("blue", "grey"))
