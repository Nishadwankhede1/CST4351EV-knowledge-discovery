setwd("C:/Users/nisha/Downloads/Coursework")
library(cluster)

evdata <- readRDS("ev-clean.rds")
dir.create("figures", showWarnings = FALSE)
sink("results_section2.txt", split = TRUE)
cat("CST4351 Section 2 results -", format(Sys.time()), "\n")
cat("Models:", nrow(evdata), "\n")

K <- 3
tech_vars <- c("Battery", "To100sec", "TopSpeed", "Range",
               "WhperKm", "FastChargeSpeed", "NumberofSeats")
drive_col <- c(FWD = "#1b9e77", RWD = "#d95f02", AWD = "#7570b3")
drive_pch <- c(FWD = 16, RWD = 17, AWD = 15)
band_col  <- c(low = "#9ecae1", medium = "#3182bd", high = "#08306b")
band_pch  <- c(low = 16, medium = 17, high = 15)
clus_col  <- c("#e41a1c", "#377eb8", "#4daf4a", "#984ea3", "#ff7f00")
gbp  <- function(x) paste0("£", trimws(format(x / 1000, big.mark = ",")), "k")
price_ticks <- c(25000, 50000, 100000, 200000, 350000)

br <- quantile(evdata$Price, c(0, 1/3, 2/3, 1))
evdata$PriceBand <- cut(evdata$Price, br, include.lowest = TRUE,
                        labels = c("low", "medium", "high"))
cat("\nPrice band limits (£):\n"); print(round(br))
print(table(evdata$PriceBand))

png("figures/fig1_distributions.png", width = 2400, height = 1800, res = 220)
par(mfrow = c(3, 3), mar = c(4.2, 4, 2.2, 1))
units <- c(Battery = "kWh", To100sec = "seconds", TopSpeed = "km/h",
           Range = "km", WhperKm = "Wh/km", FastChargeSpeed = "km/h")
for (v in names(units)) {
  hist(evdata[[v]], breaks = 15, col = "#9ecae1", border = "white",
       main = v, xlab = units[v], ylab = "Number of models")
}
hist(evdata$Price, breaks = 30, col = "#9ecae1", border = "white", xaxt = "n",
     main = "Price", xlab = "List price", ylab = "Number of models")
axis(1, at = seq(0, 350000, 50000), labels = gbp(seq(0, 350000, 50000)))
barplot(table(evdata$NumberofSeats), col = "#9ecae1", border = "white", ylim = c(0, 150),
        main = "NumberofSeats", xlab = "Seats", ylab = "Number of models")
barplot(table(evdata$Drive), col = drive_col, border = "white", ylim = c(0, 100),
        main = "Drive", xlab = "Drive type", ylab = "Number of models")
dev.off()

cat("\n===== FIGURE 1 key facts =====\n")
cat("Cheapest model:", rownames(evdata)[which.min(evdata$Price)], "£", min(evdata$Price), "\n")
cat("Median price: £", median(evdata$Price), "\n")
cat("Share priced £30,000-£75,000:", round(100 * mean(evdata$Price >= 30000 & evdata$Price <= 75000)), "%\n")
cat("Models over £100,000:", sum(evdata$Price > 100000), "\n")
cat("Share with five seats:", round(100 * mean(evdata$NumberofSeats == 5)), "%\n\n")

cat("\n===== FIGURE 2: PCA (7 technical attributes, price not used) =====\n")
Xc <- scale(evdata[, tech_vars])
pc <- prcomp(Xc)

if (pc$rotation["Battery", 1] < 0)       { pc$rotation[, 1] <- -pc$rotation[, 1]; pc$x[, 1] <- -pc$x[, 1] }
if (pc$rotation["NumberofSeats", 2] < 0) { pc$rotation[, 2] <- -pc$rotation[, 2]; pc$x[, 2] <- -pc$x[, 2] }
ve <- 100 * pc$sdev^2 / sum(pc$sdev^2)
cat("Variance explained (%):\n"); print(round(ve, 1))
cat("PC1 + PC2:", round(sum(ve[1:2]), 1), "%\n")
cat("Loadings:\n"); print(round(pc$rotation[, 1:2], 2))
cat("Correlation of price with PC1 and PC2 (price used only afterwards):\n")
print(round(c(PC1 = cor(pc$x[, 1], evdata$Price),
              PC2 = cor(pc$x[, 2], evdata$Price)), 2))
cat("Median PC1 score by price band:\n")
print(round(tapply(pc$x[, 1], evdata$PriceBand, median), 2))
ext <- c(rownames(evdata)[which.max(pc$x[, 1])], rownames(evdata)[which.min(pc$x[, 1])],
         rownames(evdata)[which.max(pc$x[, 2])])
cat("Furthest right / left on PC1, highest on PC2:", paste(ext, collapse = " | "), "\n")

evdata$Area <- factor(paste(ifelse(pc$x[, 1] > 0, "Higher capability", "Lower capability"),
                            ifelse(pc$x[, 2] > 0, "large", "compact"), sep = ", "))
brand2 <- sub(" .*", "", rownames(evdata))
area_tab <- do.call(rbind, lapply(split(seq_len(nrow(evdata)), evdata$Area), function(i)
  data.frame(Models = length(i), SharePct = round(100 * length(i) / nrow(evdata)),
             MedianPrice = median(evdata$Price[i]), Brands = length(unique(brand2[i])),
             AtOrBelow37k = sum(evdata$Price[i] <= 37000))))
cat("\nFour areas of the market map:\n"); print(area_tab)
cat("Price band mix by area:\n"); print(table(evdata$Area, evdata$PriceBand))
hi_cap <- pc$x[, 1] > 0
cat("Above-average-capability models at or below £37,000:",
    sum(hi_cap & evdata$Price <= 37000), "\n")
cat("Cheapest above-average-capability model:", rownames(evdata)[hi_cap][which.min(evdata$Price[hi_cap])],
    "£", min(evdata$Price[hi_cap]), "\n")
big7 <- hi_cap & pc$x[, 2] > 0 & evdata$NumberofSeats == 7
cat("Cheapest large, higher-capability 7-seater:", rownames(evdata)[big7][which.min(evdata$Price[big7])],
    "£", min(evdata$Price[big7]), "\n")
ex_cars <- c("Fiat 500e Hatchback 42", "MG MG4 Electric 51", "Volkswagen ID.3 Pro",
             "Tesla Model 3", "BMW i4 eDrive40", "Porsche Taycan Turbo S",
             "Kia EV9 99.8 AWD", "Volvo EX90 Twin Motor", "Tesla Model X Dual Motor",
             "Mercedes EQV 300 Long", "Peugeot e-Traveller Long 50", "Volkswagen ID. Buzz Pro")
cat("Example cars and their area:\n"); print(data.frame(Area = evdata[ex_cars, "Area"], row.names = ex_cars))

cat("Models on the 'more capable' side (PC1 > 0), by price band:\n")
print(table(Side = ifelse(pc$x[, 1] > 0, "more capable", "less capable"),
            Band = evdata$PriceBand))
Dm <- as.matrix(dist(scale(evdata[, tech_vars])))
ex <- "Tesla Model 3"
nn <- order(Dm[ex, ])[2:11]
cat("\n10 closest competitors of", ex, "(list price £", evdata[ex, "Price"], "):\n")
print(evdata[nn, "Price", drop = FALSE])
cat("Median price of these neighbours: £", median(evdata$Price[nn]), "\n")
cat("Gap to", ex, ": £", median(evdata$Price[nn]) - evdata[ex, "Price"], "\n\n")

png("figures/fig2_pca.png", width = 2700, height = 1250, res = 220)
layout(matrix(1:2, 1), widths = c(1.75, 1))

par(mar = c(4.8, 4.8, 2.5, 1))
b <- as.character(evdata$PriceBand)
plot(pc$x[, 1], pc$x[, 2], col = band_col[b], pch = band_pch[b],
     xlab = "", ylab = "", main = "(a) The EV market map", las = 1,
     xlim = c(-5, 4.6), ylim = c(-3.1, 4.9))
abline(h = 0, v = 0, col = "grey85")
mtext("\u2190 less capable          Capability (battery, range, speed, charging)          more capable \u2192",
      side = 1, line = 3, cex = 0.8)
mtext("\u2190 smaller          Size (seats, energy use)          bigger \u2192",
      side = 2, line = 3, cex = 0.8)
show_cars <- c("Fiat 500e Hatchback 42" = 4, "MG MG4 Electric 51" = 1,
               "Tesla Model 3" = 1, "Kia EV9 99.8 AWD" = 4,
               "Porsche Taycan Turbo S" = 1, "Rolls-Royce Spectre" = 3,
               "Mercedes EQV 300 Long" = 4, "Peugeot e-Traveller Long 50" = 4)
show_cars <- show_cars[names(show_cars) %in% rownames(evdata)]
idx <- match(names(show_cars), rownames(evdata))
points(pc$x[idx, 1], pc$x[idx, 2], pch = 1, cex = 1.8, lwd = 1.2)
halo <- function(x, y, lab, ...) {
  for (dx in c(-1, 0, 1)) for (dy in c(-1, 0, 1))
    text(x + dx * 0.025, y + dy * 0.035, lab, col = "white", ...)
  text(x, y, lab, ...)
}
halo(pc$x[idx, 1], pc$x[idx, 2], names(show_cars), pos = show_cars,
     cex = 0.62, offset = 0.6)
legend("bottomright", legend = paste(levels(evdata$PriceBand), "price"),
       col = band_col, pch = band_pch, bty = "n", title = "Price band", cex = 0.85)

par(mar = c(4.8, 1, 2.5, 1))
L <- pc$rotation[, 1:2]
nice <- c(Battery = "Bigger battery", To100sec = "Slower 0-100 km/h",
          TopSpeed = "Higher top speed", Range = "Longer range",
          WhperKm = "Higher energy use", FastChargeSpeed = "Faster charging",
          NumberofSeats = "More seats")
plot(NA, xlim = c(-1.1, 1.05), ylim = c(-0.45, 0.85), axes = FALSE, asp = 1,
     xlab = "", ylab = "", main = "(b) What the directions mean")
abline(h = 0, v = 0, col = "grey85")
arrows(0, 0, L[, 1], L[, 2], length = 0.08, col = "grey30", lwd = 1.3)
lab_pos <- ifelse(L[, 1] >= 0, 4, 2)
nudge_y <- c(Battery = 0, To100sec = 0, TopSpeed = 0.03, Range = 0.07,
             WhperKm = 0, FastChargeSpeed = -0.06, NumberofSeats = 0)
text(L[, 1], L[, 2] + nudge_y[rownames(L)], nice[rownames(L)],
     pos = lab_pos, cex = 0.7, col = "grey15")
dev.off()

cat("\n===== FIGURE 3: distances (standardised technical attributes) =====\n")
D  <- dist(Xc)
hc <- hclust(D, method = "ward.D2")
cat("Distance min / median / max:",
    round(c(min(D), median(D), max(D)), 2), "\n")
cat("Pairs at distance 0 (identical specifications):", sum(D == 0), "\n")

ord <- hc$order
M <- as.matrix(D)[ord, ord]
png("figures/fig3_distance_matrix.png", width = 1700, height = 1600, res = 220)
par(mar = c(2, 2, 1.5, 5.5))
pal <- colorRampPalette(c("#08306b", "#6baed6", "#f7fbff"))(60)
image(1:nrow(M), 1:ncol(M), M, col = pal, axes = FALSE, xlab = "", ylab = "")
ward <- cutree(hc, K)[ord]
cuts <- which(diff(ward) != 0) + 0.5
abline(v = cuts, h = cuts, col = "red", lwd = 1.2)
box()
mtext("Cars, ordered by hierarchical clustering", side = 1, line = 0.7, cex = 0.8)
mtext("Cars, ordered by hierarchical clustering", side = 2, line = 0.7, cex = 0.8)

par(xpd = TRUE)
key_y <- seq(1, ncol(M), length.out = 61)
for (i in 1:60) rect(ncol(M) + 6, key_y[i], ncol(M) + 14, key_y[i + 1],
                     col = pal[i], border = NA)
text(ncol(M) + 16, c(1, ncol(M)), c("similar", "different"), adj = 0, cex = 0.75)
dev.off()

med_d <- apply(as.matrix(D), 1, median)
cat("Most typical cars (smallest median distance to all others):\n"); print(round(head(sort(med_d), 3), 2))
cat("Most unusual cars (largest median distance to all others):\n"); print(round(tail(sort(med_d), 4), 2))

cat("\n===== FIGURE 4: choosing k =====\n")
ks <- 1:10
set.seed(1)
fits <- lapply(ks, function(k) kmeans(Xc, k, nstart = 50))
wss  <- sapply(fits, function(f) f$tot.withinss)
sil  <- sapply(fits[-1], function(f) mean(silhouette(f$cluster, D)[, "sil_width"]))
names(sil) <- ks[-1]
cat("Within-cluster sum of squares:\n"); print(round(wss, 1))
cat("Average silhouette width:\n"); print(round(sil, 3))
cat("k with highest silhouette:", names(which.max(sil)), " | k used:", K, "\n")

png("figures/fig4_choosing_k.png", width = 2800, height = 1000, res = 220)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 2.5, 1))
plot(ks, wss, type = "b", pch = 16, las = 1, xlab = "Number of clusters k",
     ylab = "Within-cluster sum of squares", main = "(a) Elbow method")
points(K, wss[K], cex = 2.2, col = "red", lwd = 1.5)
plot(ks[-1], sil, type = "b", pch = 16, las = 1, xlab = "Number of clusters k",
     ylab = "Average silhouette width", main = "(b) Silhouette method")
points(K, sil[as.character(K)], cex = 2.2, col = "red", lwd = 1.5)
plot(hc, labels = FALSE, hang = -1, main = "(c) Hierarchical clustering (Ward)",
     xlab = "", sub = "", ylab = "Merge height")
rect.hclust(hc, k = K, border = "red")
dev.off()

cat("Share of all differences explained by", K, "groups:",
    round(100 * (1 - wss[K] / wss[1]), 1), "%\n")

cat("\n===== FIGURE 5: k-means with k =", K, "=====\n")
set.seed(1)
km <- kmeans(Xc, K, nstart = 50)

rank_k <- rank(tapply(evdata$Price, km$cluster, median))
evdata$Cluster <- factor(rank_k[km$cluster])
cat("Cluster sizes:\n"); print(table(evdata$Cluster))
cat("Median profile of each cluster (price shown for later use, not used to cluster):\n")
print(aggregate(evdata[, c(tech_vars, "Price")], list(Cluster = evdata$Cluster), median))
cat("Drive mix by cluster:\n"); print(table(evdata$Cluster, evdata$Drive))
cat("Price band by cluster:\n"); print(table(evdata$Cluster, evdata$PriceBand))
sil_k <- silhouette(as.integer(evdata$Cluster), D)
cat("Average silhouette width (k =", K, "):", round(mean(sil_k[, "sil_width"]), 3), "\n")

perms <- function(v) if (length(v) <= 1) list(v) else
  do.call(c, lapply(seq_along(v), function(i) lapply(perms(v[-i]), function(p) c(v[i], p))))
tab <- table(evdata$Cluster, cutree(hc, K))
agree <- max(sapply(perms(1:K), function(p) sum(tab[cbind(1:K, p)])))
cat("k-means vs Ward table:\n"); print(tab)
cat("Agreement:", agree, "of", nrow(evdata),
    sprintf("(%.1f%%)", 100 * agree / nrow(evdata)), "\n")

png("figures/fig5_segments.png", width = 1900, height = 1400, res = 220)
par(mar = c(4.5, 4.5, 1.5, 1))
cl <- as.integer(evdata$Cluster)
plot(pc$x[, 1], pc$x[, 2], col = clus_col[cl], pch = c(16, 17, 15, 18, 8)[cl],
     xlab = sprintf("PC1: capability - battery, range, speed (%.1f%%)", ve[1]),
     ylab = sprintf("PC2: seats and energy use (%.1f%%)", ve[2]), las = 1)
abline(h = 0, v = 0, col = "grey85")
for (k in 1:K) {
  s <- cl == k
  if (sum(s) > 2) {
    hull <- chull(pc$x[s, 1], pc$x[s, 2])
    polygon(pc$x[s, 1][hull], pc$x[s, 2][hull],
            border = clus_col[k], col = adjustcolor(clus_col[k], 0.08))
  }
}
seg_name <- paste("Segment", 1:K)
if (K == 3) {
  seats_med <- tapply(evdata$NumberofSeats, cl, median)
  pc1_med   <- tapply(pc$x[, 1], cl, median)
  pc_id  <- which.max(seats_med); prem_id <- which.max(pc1_med)
  seg_name[pc_id]   <- "People carriers"
  seg_name[prem_id] <- "Premium performance"
  seg_name[setdiff(1:K, c(pc_id, prem_id))] <- "Mainstream"
}
cat("Segment names:", paste(1:K, seg_name, sep = " = ", collapse = "; "), "\n")
legend("bottomright", bty = "n", title = "Segment",
       legend = paste0(seg_name, " (n = ", table(cl), ")"),
       col = clus_col[1:K], pch = c(16, 17, 15, 18, 8)[1:K])
dev.off()

evdata$Segment <- factor(seg_name[as.integer(evdata$Cluster)])
seg_prof <- aggregate(evdata[, c("Battery", "To100sec", "TopSpeed", "Range",
                                 "FastChargeSpeed", "NumberofSeats", "Price")],
                      list(Segment = evdata$Segment), median)
seg_prof$Models <- as.vector(table(evdata$Segment)[seg_prof$Segment])
seg_prof$Brands <- tapply(sub(" .*", "", rownames(evdata)), evdata$Segment,
                          function(b) length(unique(b)))[seg_prof$Segment]
cat("\nSegment profile (medians):\n"); print(seg_prof)
cat("Drive mix by segment:\n"); print(table(evdata$Segment, evdata$Drive))
best_p <- perms(1:K)[[which.max(sapply(perms(1:K), function(p) sum(tab[cbind(1:K, p)])))]]
border <- cutree(hc, K) != best_p[as.integer(evdata$Cluster)]
cat("Border cars (k-means and Ward disagree):", sum(border), "\n")
print(evdata[border, c("Segment", "Price")][order(evdata$Price[border]), ])

cat("\n===== FIGURE 6 (and 7a) =====\n")
cat("r(Battery, Range):", round(cor(evdata$Battery, evdata$Range), 2), "\n")
slopes <- sapply(levels(evdata$Drive), function(g)
  coef(lm(Range ~ Battery, data = evdata[evdata$Drive == g, ]))[2])
cat("Extra km of range per extra kWh, by drive:\n"); print(round(slopes, 2))

cat("r(TopSpeed, Price):", round(cor(evdata$TopSpeed, evdata$Price), 2), "\n")
cat("r(TopSpeed, log Price):", round(cor(evdata$TopSpeed, log(evdata$Price)), 2), "\n")

spec_vars <- setdiff(names(evdata), c("Price", "PriceBand"))
key <- do.call(paste, c(evdata[, spec_vars], sep = "|"))
gap <- tapply(evdata$Price, key, function(p) max(p) - min(p))
big_keys <- names(gap)[gap > 10000]
twin <- key %in% big_keys
cat("Identical-spec models highlighted:", sum(twin), "\n")
print(evdata[twin, c("TopSpeed", "Price")])

png("figures/fig6_range_vs_battery.png", width = 1700, height = 1300, res = 220)
par(mar = c(4.5, 4.8, 1.5, 1))
d <- as.character(evdata$Drive)
plot(evdata$Battery, evdata$Range, col = drive_col[d], pch = drive_pch[d],
     xlab = "Battery capacity (kWh)", ylab = "Range (km)",
     las = 1)
for (g in levels(evdata$Drive)) {
  s <- evdata$Drive == g
  abline(lm(Range ~ Battery, data = evdata[s, ]), col = drive_col[g], lwd = 1.5)
}
legend("topleft", legend = levels(evdata$Drive), col = drive_col,
       pch = drive_pch, lwd = 1.5, bty = "n", title = "Drive")
dev.off()

cat("\n===== FIGURE 7b =====\n")
print(aggregate(Price ~ Drive, data = evdata,
                FUN = function(x) c(median = median(x), IQR = IQR(x))))

png("figures/fig7_price_drivers.png", width = 2600, height = 1150, res = 220)
par(mfrow = c(1, 2), mar = c(4.5, 4.8, 2.5, 1))

plot(evdata$TopSpeed, evdata$Price, log = "y", yaxt = "n",
     col = drive_col[d], pch = drive_pch[d],
     xlab = "Top speed (km/h)", ylab = "", main = "(a) Price against top speed")
axis(2, at = price_ticks, labels = gbp(price_ticks), las = 1)
mtext("List price (log scale)", side = 2, line = 3.6)
points(evdata$TopSpeed[twin], evdata$Price[twin], cex = 2.2, lwd = 1.3)

rr <- which.max(evdata$Price)
text(evdata$TopSpeed[rr], evdata$Price[rr], rownames(evdata)[rr], pos = 2, cex = 0.7)
legend("bottomright", legend = levels(evdata$Drive), col = drive_col,
       pch = drive_pch, bty = "n", title = "Drive")
par(mar = c(4.5, 4.8, 2.5, 1))
n_drive <- table(evdata$Drive)
boxplot(Price ~ Drive, data = evdata, log = "y", yaxt = "n", outline = FALSE,
        ylim = range(evdata$Price),
        col = adjustcolor(drive_col, 0.35), border = drive_col,
        names = paste0(names(n_drive), "\n(n = ", n_drive, ")"),
        xlab = "", ylab = "", main = "(b) Price by drive type")
stripchart(Price ~ Drive, data = evdata, vertical = TRUE, method = "jitter",
           jitter = 0.15, pch = 16, cex = 0.6, add = TRUE,
           col = adjustcolor(drive_col, 0.8))
axis(2, at = price_ticks, labels = gbp(price_ticks), las = 1)
mtext("List price (log scale)", side = 2, line = 3.6)
mtext("Drive type", side = 1, line = 3)
dev.off()

base <- sapply(strsplit(rownames(evdata), " "), function(w) paste(w[1:2], collapse = " "))
pairs <- do.call(rbind, lapply(split(seq_len(nrow(evdata)), paste(base, evdata$Battery)), function(i) {
  r <- i[evdata$Drive[i] == "RWD"]; a <- i[evdata$Drive[i] == "AWD"]
  if (!length(r) || !length(a)) return(NULL)
  r <- r[which.min(evdata$Price[r])]; a <- a[which.min(evdata$Price[a])]
  data.frame(RWD = rownames(evdata)[r], AWD = rownames(evdata)[a], Battery = evdata$Battery[r],
             PriceRWD = evdata$Price[r], PriceAWD = evdata$Price[a],
             RangeRWD = evdata$Range[r], RangeAWD = evdata$Range[a],
             AccelRWD = evdata$To100sec[r], AccelAWD = evdata$To100sec[a])
}))
cat("\nMatched RWD vs AWD pairs (same model, same battery):", nrow(pairs), "\n"); print(pairs, row.names = FALSE)
cat("AWD costs more in", sum(pairs$PriceAWD > pairs$PriceRWD), "pairs; median extra £",
    median(pairs$PriceAWD - pairs$PriceRWD), "\n")
cat("AWD goes less far in", sum(pairs$RangeAWD < pairs$RangeRWD), "pairs; median change",
    median(pairs$RangeAWD - pairs$RangeRWD), "km\n")
cat("AWD median change in 0-100 time:", median(pairs$AccelAWD - pairs$AccelRWD), "s\n\n")

raw <- read.csv("ev-data.csv", row.names = 1)
set.seed(1)
km_dup <- kmeans(scale(raw[, tech_vars]), K, nstart = 50)
cat("\nRobustness - cluster sizes WITH the duplicate (198 rows):",
    sort(table(km_dup$cluster)), "\n")
cat("Robustness - cluster sizes WITHOUT it (197 rows):",
    sort(table(evdata$Cluster)), "\n")

saveRDS(evdata, "ev-section2.rds")
cat("\nSaved: ev-section2.rds (adds PriceBand and Cluster)\n")
sink()
cat("Done. Figures in 'figures', results in results_section2.txt\n")
