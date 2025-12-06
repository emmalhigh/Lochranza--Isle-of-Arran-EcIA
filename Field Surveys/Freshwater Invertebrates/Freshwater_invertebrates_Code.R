
## richness by order ##
north_richness <- length(unique(North$Order))
south_richness <- length(unique(South$Order))
order_richness <- c(North = north_richness, South = south_richness)
barplot(order_richness, xlab = 'Proposed Site', ylab = 'Total Richness by Order', ylim = c(0, 9))

## abundance by order ##
north_order_abund <- aggregate(individualCount ~ Order, data = North, sum)
south_order_abund <- aggregate(individualCount ~ Order, data = South, sum)


pie(north_order_abund$individualCount, labels = north_order_abund$Order, main = 'North Proposed Site')
pie(south_order_abund$individualCount, labels = south_order_abund$Order, main = 'South Proposed Site')

south_props <- round(south_order_abund$individualCount / sum(south_order_abund$individualCount) * 100, 1)
south_labels <- paste0(south_order_abund$Order, " (", south_props, "%)")
pie(south_order_abund$individualCount,
    labels = south_labels,
    main = "South – Order Abundance (%)")

n_props <- round(north_order_abund$individualCount / sum(north_order_abund$individualCount) * 100, 1)
n_labels <- paste0(north_order_abund$Order, " (", n_props, "%)")
pie(north_order_abund$individualCount,
    labels = n_labels,
    main = "North – Order Abundance (%)")

## abundance graph ## 

orders <- union(north_order_abund$Order, south_order_abund$Order)

north_counts <- north_order_abund$individualCount[match(orders, north_order_abund$Order)]
south_counts <- south_order_abund$individualCount[match(orders, south_order_abund$Order)]
north_counts[is.na(north_counts)] <- 0
south_counts[is.na(south_counts)] <- 0
mat <- rbind(North = north_counts, South = south_counts)
colnames(mat) <- orders

barplot(mat[, colnames(mat) != "Ixodida"], beside = TRUE, col = c("blue", "grey"), xlab = "Order", ylab = "Abundance", cex.names = 0.8)
legend("topright", legend = c("North", "South"), fill   = c("blue", "grey"))

## BMWP and ASPT graphs ##
b_scores <- c(North = 41, South = 68)
a_scores <- c(North = 6.83, South = 6.18)

scores <- c(b_scores, a_scores)

barplot(scores, ylab = 'Score', xlab = 'Proposed Site')

total_abund_north <- sum(north_order_abund$individualCount)
total_abund_south <- sum(south_order_abund$individualCount)

total_abund <- c(North = total_abund_north, South = total_abund_south)
barplot(total_abund, ylab = 'Total Order Abundance', xlab = 'Proposed Site', ylim = c(0, 40))


## richness per event id ##
richness_id_n <- aggregate(Order ~ eventID, data = North, FUN = function(x) length(unique(x)))
colnames(richness_id_n)[2] <- "Richness"
richness_id_s <- aggregate(Order ~ eventID, data = South, FUN = function(x) length(unique(x)))
colnames(richness_id_s)[2] <- "Richness"

#adding column for site and combining
richness_id_n$Site <- "North"
richness_id_s$Site <- "South"
richness_all <- rbind(richness_id_n, richness_id_s)
cols <- c("North" = "blue", "South" = "grey")
barplot(richness_all$Richness, names.arg = richness_all$eventID, col = cols[richness_all$Site], ylab = "Order Richness", xlab = "Sampling Site ID")

