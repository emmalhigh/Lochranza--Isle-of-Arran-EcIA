## order richness total for ter inverts ##
north_rich_total <- length(unique(North$Order))
south_rich_total <- length(unique(South$Order))

rich_total <- c(North = north_rich_total, South = south_rich_total)

barplot(rich_total, ylab = 'Total Order Richness', xlab = 'Proposed Site', ylim = c(0, 10))

## order richness total for pitfall ##
north_rich_pitfall <- length(unique(Pitfall_north$Order))
south_rich_pitfall <- length(unique(Pitfall_south$Order))

rich_pitfall_total <- c(North = north_rich_pitfall, South = south_rich_pitfall)

barplot(rich_pitfall_total, ylab = 'Total Order Richness for Pitfall Traps', xlab = 'Proposed Site')

## order richness total for sweep net ##
north_rich_net <- length(unique(Sweepnet_north$Order))
south_rich_net <- length(unique(Sweepnet_south$Order))

rich_net_total <- c(North = north_rich_net, South = south_rich_net)

barplot(rich_net_total, ylab = 'Total Order Richness for Sweepnets', xlab = 'Proposed Site', ylim = c(0, 10))

## order abundance for both sampling types ##


north_order_abund <- aggregate(individualCount ~ Order, data = North, sum)
south_order_abund <- aggregate(individualCount ~ Order, data = South, sum)

orders <- union(north_order_abund$Order, south_order_abund$Order)

north_counts <- north_order_abund$individualCount[match(orders, north_order_abund$Order)]
south_counts <- south_order_abund$individualCount[match(orders, south_order_abund$Order)]
north_counts[is.na(north_counts)] <- 0
south_counts[is.na(south_counts)] <- 0
mat <- rbind(North = north_counts, South = south_counts)
colnames(mat) <- orders

barplot(mat[, colnames(mat) != "Ixodida"], beside = TRUE, col = c("blue", "grey"), xlab = "Order", ylab = "Abundance", cex.names = 0.8)
legend("topright", legend = c("North", "South"), fill   = c("blue", "grey"))

