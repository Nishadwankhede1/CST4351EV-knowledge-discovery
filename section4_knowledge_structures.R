setwd("C:/Users/nisha/Downloads/Coursework")
for (p in c("infotheo", "arules", "fcaR")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
suppressPackageStartupMessages({
  library(infotheo); library(arules); library(fcaR)
})

evdata <- readRDS("ev-section2.rds")
dir.create("figures", showWarnings = FALSE)
sink("results_section4.txt", split = TRUE)
cat("CST4351 Section 4 results -", format(Sys.time()), "\n")
cat("Models:", nrow(evdata), "\n")

num_vars <- c("Battery", "To100sec", "TopSpeed", "Range",
              "WhperKm", "FastChargeSpeed", "Price")
gbp <- function(x) paste0("£", format(round(x), big.mark = ",", trim = TRUE))
brand <- sub(" .*", "", rownames(evdata))

evbin <- data.frame(row.names = rownames(evdata))
cat("\n===== 4.2 DISCRETISATION =====\n")
for (v in num_vars) {
  br <- quantile(evdata[[v]], c(0, 1/3, 2/3, 1))
  evbin[[v]] <- cut(evdata[[v]], breaks = br, include.lowest = TRUE,
                    labels = c("low", "medium", "high"))
  cat(sprintf("%-16s cut-points: %s | sizes: %s\n", v,
              paste(round(br, 1), collapse = " / "),
              paste(table(evbin[[v]]), collapse = " / ")))
}
evbin$Drive <- evdata$Drive
evbin$NumberofSeats <- factor(evdata$NumberofSeats)
cat("Drive sizes:", paste(names(table(evbin$Drive)), table(evbin$Drive), collapse = ", "), "\n")
cat("Seats sizes:", paste(names(table(evbin$NumberofSeats)), table(evbin$NumberofSeats), collapse = ", "), "\n")
cat("Price bands identical to Section 2:", all(evbin$Price == evdata$PriceBand), "\n")
cat("Cars with top speed exactly 160 km/h:", sum(evdata$TopSpeed == 160), "\n")

cat("\n===== 4.1 INFORMATION ABOUT PRICE =====\n")
H_price <- natstobits(entropy(evbin$Price))
cat("Entropy of price band (bits):", round(H_price, 3), "\n")
rmse0 <- sqrt(mean((evdata$Price - mean(evdata$Price))^2))
cat("RMSE0 (predict every car at the mean price):", gbp(rmse0), "\n")

attrs <- c("Battery", "To100sec", "TopSpeed", "Range", "WhperKm",
           "FastChargeSpeed", "Drive", "NumberofSeats")
info <- data.frame(Attribute = attrs, stringsAsFactors = FALSE)
info$r <- sapply(attrs, function(v)
  if (v == "Drive") NA else cor(evdata[[v]], evdata$Price))
info$MI <- sapply(attrs, function(v)
  natstobits(mutinformation(evbin[[v]], evbin$Price)))
info$SharePct <- 100 * info$MI / H_price
info$RMSE1 <- sapply(attrs, function(v) {
  g <- ave(evdata$Price, evbin[[v]])
  sqrt(mean((evdata$Price - g)^2))
})
info$ErrorRemovedPct <- 100 * (rmse0 - info$RMSE1) / rmse0
info$ErrorRemovedGBP <- rmse0 - info$RMSE1
info <- info[order(-info$MI), ]
print(data.frame(Attribute = info$Attribute, r = round(info$r, 2),
                 MI = round(info$MI, 3), Share = round(info$SharePct),
                 RMSE1 = round(info$RMSE1), Removed = round(info$ErrorRemovedPct, 1),
                 RemovedGBP = round(info$ErrorRemovedGBP)), row.names = FALSE)

info$BoundPct <- 100 * (1 - exp(-info$MI * log(2)))
cat("\nBest possible error reduction (VoI bound) vs achieved by group means:\n")
print(data.frame(Attribute = info$Attribute, MI_nats = round(info$MI * log(2), 3),
                 BoundPct = round(info$BoundPct, 1),
                 AchievedPct = round(info$ErrorRemovedPct, 1)), row.names = FALSE)
cat("Rank by |r| :", paste(info$Attribute[order(-abs(info$r))][1:7], collapse = " > "), "\n")
cat("Rank by MI  :", paste(info$Attribute, collapse = " > "), "\n")
cat("Rank by VoI :", paste(info$Attribute[order(-info$ErrorRemovedPct)], collapse = " > "), "\n")

mi_seg <- natstobits(mutinformation(evdata$Segment, evbin$Price))
g <- ave(evdata$Price, evdata$Segment)
rmse_seg <- sqrt(mean((evdata$Price - g)^2))
cat(sprintf("Segment (k-means, price not used): MI = %.3f bits (%.0f%%), error removed = %.1f%% (%s)\n",
            mi_seg, 100 * mi_seg / H_price, 100 * (rmse0 - rmse_seg) / rmse0, gbp(rmse0 - rmse_seg)))

bt <- interaction(evbin$Battery, evbin$TopSpeed, drop = TRUE)
mi_bt <- natstobits(mutinformation(bt, evbin$Price))
g <- ave(evdata$Price, bt); rmse_bt <- sqrt(mean((evdata$Price - g)^2))
cat(sprintf("Battery + TopSpeed together: MI = %.3f bits (%.0f%%), error removed = %.1f%%\n",
            mi_bt, 100 * mi_bt / H_price, 100 * (rmse0 - rmse_bt) / rmse0))

cat("\nSensitivity of the MI ranking to the number of bins:\n")
for (nb in c(3, 4, 5)) {
  pb <- cut(evdata$Price, quantile(evdata$Price, seq(0, 1, length.out = nb + 1)),
            include.lowest = TRUE)
  mi_nb <- sapply(attrs, function(v) {
    x <- if (v %in% c("Drive", "NumberofSeats")) evbin[[v]] else
      cut(evdata[[v]], unique(quantile(evdata[[v]], seq(0, 1, length.out = nb + 1))),
          include.lowest = TRUE)
    natstobits(mutinformation(x, pb))
  })
  cat(nb, "bins:", paste(names(sort(mi_nb, decreasing = TRUE)),
                         round(sort(mi_nb, decreasing = TRUE), 2), collapse = " > "), "\n")
}

png("figures/fig8_information.png", width = 2400, height = 1150, res = 220)
par(mfrow = c(1, 2), mar = c(4.5, 9.5, 3, 1.5))
lab <- c(Battery = "Battery size", To100sec = "Acceleration", TopSpeed = "Top speed",
         Range = "Range", WhperKm = "Energy use", FastChargeSpeed = "Fast charging",
         Drive = "Drive type", NumberofSeats = "Seats")
o <- rev(seq_len(nrow(info)))
b1 <- barplot(info$SharePct[o], horiz = TRUE, names.arg = lab[info$Attribute[o]], las = 1,
              col = "#3182bd", border = NA, xlim = c(0, 60),
              xlab = "Share of price-band uncertainty removed (%)",
              main = "(a) Mutual information with price")
text(info$SharePct[o], b1, paste0(round(info$SharePct[o]), "%"), pos = 4, cex = 0.85)
rr <- abs(info$r[o]); rr[is.na(rr)] <- 0
b2 <- barplot(rr, horiz = TRUE, names.arg = lab[info$Attribute[o]], las = 1,
              col = "#bdbdbd", border = NA, xlim = c(0, 1),
              xlab = "Strength of straight-line link with price, |r|",
              main = "(b) Correlation with price")
text(rr, b2, ifelse(rr == 0, "cannot be measured", sprintf("%.2f", rr)), pos = 4, cex = 0.85)
dev.off()

cat("\n===== 4.3 FORMAL CONTEXT AND CONCEPTS =====\n")
trans <- as(evbin, "transactions")
I <- as(trans, "matrix"); storage.mode(I) <- "numeric"
rownames(I) <- rownames(evdata)
cat("Formal context:", nrow(I), "cars x", ncol(I), "attributes\n")
fc <- FormalContext$new(I)
fc$find_implications()
cat("Number of formal concepts:", fc$concepts$size(), "\n")
cat("Duquenne-Guigues basis (implications):", fc$implications$cardinality(), "\n")
imp_sup <- tryCatch(fc$implications$support(), error = function(e) NULL)
if (!is.null(imp_sup)) cat("Implications that apply to at least one car:", sum(imp_sup > 0), "\n")

intent_of <- function(cars) colnames(I)[colSums(I[cars, , drop = FALSE]) == length(cars)]
extent_of <- function(att) rownames(I)[rowSums(I[, att, drop = FALSE]) == length(att)]

for (s in levels(evdata$Segment)) {
  cars <- rownames(evdata)[evdata$Segment == s]
  int  <- intent_of(cars); ext <- extent_of(int)
  cat(sprintf("%-20s %d cars | shared attributes: %s | cars with all of them: %d | exact concept: %s\n",
              s, length(cars), paste(int, collapse = ", "), length(ext),
              setequal(ext, cars)))
}

sub_att <- c("Drive=AWD", "To100sec=low", "Battery=high", "Price=high")
subsets <- unlist(lapply(0:4, function(k) combn(sub_att, k, simplify = FALSE)), recursive = FALSE)
closed <- list()
for (s in subsets) {
  ext <- if (length(s) == 0) rownames(I) else extent_of(s)
  int <- if (length(ext) == 0) sub_att else sub_att[colSums(I[ext, sub_att, drop = FALSE]) == length(ext)]
  key <- paste(sort(int), collapse = "+")
  closed[[key]] <- list(intent = int, n = length(ext),
                        high = if (length(ext)) mean(I[ext, "Price=high"]) else NA)
}
cat("\nSub-lattice concepts (AWD, fast, big battery, high price):\n")
sl <- do.call(rbind, lapply(closed, function(c)
  data.frame(Intent = ifelse(length(c$intent), paste(c$intent, collapse = " + "), "(all cars)"),
             Attributes = length(c$intent), Cars = c$n,
             HighPricePct = round(100 * c$high))))
sl <- sl[order(sl$Attributes, -sl$Cars), ]
print(sl, row.names = FALSE)

nice <- c("Drive=AWD" = "AWD", "To100sec=low" = "Fast", "Battery=high" = "Big battery",
          "Price=high" = "High price")
nodes <- closed[order(sapply(closed, function(c) length(c$intent)))]
lev <- sapply(nodes, function(c) length(c$intent))
xpos <- numeric(length(nodes)); ypos <- -lev
for (l in unique(lev)) { i <- which(lev == l); xpos[i] <- seq_along(i) - (length(i) + 1) / 2 }
xpos <- xpos * 2.6
png("figures/fig9_sublattice.png", width = 2400, height = 1700, res = 220)
par(mar = c(0.5, 0.5, 2.5, 0.5))
plot(NA, xlim = range(xpos) + c(-1.4, 1.4), ylim = c(min(ypos) - 0.45, 0.45),
     axes = FALSE, xlab = "", ylab = "",
     main = "Groups of cars sharing AWD, fast acceleration, a big battery and a high price")
for (i in seq_along(nodes)) for (j in seq_along(nodes)) {
  a <- nodes[[i]]$intent; b <- nodes[[j]]$intent
  if (length(b) > length(a) && all(a %in% b)) {
    between <- sapply(nodes, function(c) length(c$intent) > length(a) &&
                        length(c$intent) < length(b) && all(a %in% c$intent) && all(c$intent %in% b))
    if (!any(between)) segments(xpos[i], ypos[i], xpos[j], ypos[j], col = "grey60")
  }
}
for (i in seq_along(nodes)) {
  c <- nodes[[i]]; hp <- "Price=high" %in% c$intent
  bg <- if (hp) "#08306b" else gray(1 - 0.5 * ifelse(is.na(c$high), 0, c$high))
  tc <- if (hp) "white" else "black"
  if (setequal(c$intent, c("Drive=AWD", "To100sec=low"))) bg <- "#e41a1c"
  rect(xpos[i] - 1.2, ypos[i] - 0.34, xpos[i] + 1.2, ypos[i] + 0.34, col = bg, border = "grey30")
  nm <- nice[c$intent]
  ttl <- if (length(nm) == 0) "All cars" else if (length(nm) <= 2) paste(nm, collapse = " + ") else
    paste0(paste(nm[1:2], collapse = " + "), " +\n", paste(nm[-(1:2)], collapse = " + "))
  text(xpos[i], ypos[i] + 0.1, ttl, col = tc, cex = 0.66, font = 2)
  text(xpos[i], ypos[i] - 0.2, sprintf("%d cars, %s%% high price", c$n,
                                       ifelse(is.na(c$high), "-", round(100 * c$high))),
       col = tc, cex = 0.64)
}
dev.off()

cat("\n===== 4.4 EXACT IMPLICATIONS (confidence = 100%) =====\n")
price_items <- c("Price=low", "Price=medium", "Price=high")
exact <- apriori(trans, parameter = list(supp = 10 / nrow(I), conf = 1, minlen = 2, maxlen = 4),
                 appearance = list(rhs = price_items, default = "lhs"), control = list(verbose = FALSE))
exact <- exact[!is.redundant(exact)]
cat("Non-redundant exact price rules covering at least 10 cars:", length(exact), "\n")
print(table(labels(rhs(exact))))
for (pb in price_items) {
  r <- subset(exact, rhs %in% pb)
  if (length(r)) { cat("\nTop exact rules ->", pb, "\n")
    inspect(head(sort(r, by = "support"), 5)) }
}

chk <- function(lhs, rhs = "Price=high") {
  has <- rowSums(I[, lhs, drop = FALSE]) == length(lhs)
  cat(sprintf("%-55s cars = %3d | %s in %d (%.1f%%)\n", paste(lhs, collapse = " + "),
              sum(has), rhs, sum(I[has, rhs]), 100 * mean(I[has, rhs])))
  invisible(rownames(I)[has])
}
bt_cars <- chk(c("Battery=high", "TopSpeed=high"))
chk(c("Drive=AWD", "NumberofSeats=4"))
s4 <- chk(c("NumberofSeats=4", "To100sec=low"))
cat("Four-seat fast cars by brand:\n"); print(sort(table(brand[rownames(I) %in% s4]), decreasing = TRUE))
low1 <- chk(c("Battery=low", "WhperKm=low", "NumberofSeats=5"), "Price=low")
low2 <- chk(c("Battery=low", "Drive=RWD"), "Price=low")
cat("Battery low + RWD cars:\n"); print(rownames(I)[rownames(I) %in% low2])
cat("Cheapest Battery=high + TopSpeed=high car:",
    rownames(evdata)[rownames(evdata) %in% bt_cars][which.min(evdata[bt_cars, "Price"])],
    gbp(min(evdata[bt_cars, "Price"])), "\n")

cat("\n===== 4.5 ASSOCIATION RULES =====\n")
rules <- apriori(trans,
  parameter  = list(supp = 0.05, conf = 0.8, minlen = 2, maxlen = 5),
  appearance = list(rhs = price_items, default = "lhs"), control = list(verbose = FALSE))
cat("Rules (support >= 5%, confidence >= 80%):", length(rules), "\n")
rules_nr <- rules[!is.redundant(rules)]
cat("Non-redundant rules:", length(rules_nr), "\n")
print(table(labels(rhs(rules_nr))))
for (pb in price_items) {
  r <- subset(rules_nr, rhs %in% pb)
  cat("\nStrongest rules ->", pb, "(", length(r), "rules )\n")
  if (length(r)) inspect(head(sort(r, by = c("confidence", "support")), 4))
}
mid <- subset(rules_nr, rhs %in% "Price=medium")
if (length(mid)) cat("Best confidence for medium price:", round(max(quality(mid)$confidence), 3), "\n")

cat("\n----- Testing 'AWD + fast -> high price' -----\n")
hp <- evbin$Price == "high"
test_rule <- function(lhs) c(cars = sum(lhs), support = mean(lhs & hp),
                             confidence = mean(hp[lhs]), lift = mean(hp[lhs]) / mean(hp))
awd  <- evbin$Drive == "AWD"; fast <- evbin$To100sec == "low"
bigb <- evbin$Battery == "high"; tops <- evbin$TopSpeed == "high"
print(round(rbind(AWD = test_rule(awd), Fast = test_rule(fast),
                  AWD_Fast = test_rule(awd & fast),
                  AWD_Fast_BigBattery = test_rule(awd & fast & bigb),
                  BigBattery_TopSpeed = test_rule(bigb & tops)), 3))
exc <- awd & fast & !hp
cat("\nExceptions (fast AWD, not high price):", sum(exc), "\n")
ex <- data.frame(Price = evdata$Price[exc], Band = evbin$Price[exc],
                 Segment = evdata$Segment[exc], row.names = rownames(evdata)[exc])
print(ex[order(ex$Price), ])
cat("Exception price range:", gbp(min(ex$Price)), "to", gbp(max(ex$Price)), "\n")
cat("Exceptions by brand:\n"); print(sort(table(sub(" .*", "", rownames(ex))), decreasing = TRUE))

cat("\n===== 4.6 SEGMENTS AND PRICE BANDS =====\n")
print(addmargins(table(evdata$Segment, evbin$Price)))
cat("Cars of the low-price rule {Battery low, WhperKm low, 5 seats} by segment:\n")
print(table(evdata[low1, "Segment"]))
cat("Cars of the rule {Battery high, TopSpeed high} by segment:\n")
print(table(evdata[bt_cars, "Segment"]))

pc <- evdata$Segment == "People carriers"
cat("\nPeople carriers price range:", gbp(min(evdata$Price[pc])), "to", gbp(max(evdata$Price[pc])), "\n")
cat("High-price people carriers:", paste(rownames(evdata)[pc & hp], collapse = "; "), "\n")
cat("People carriers by brand:\n"); print(table(brand[pc]))

prem  <- evdata$Segment == "Premium performance"
value <- prem & !hp; core <- prem & hp
cat("\nPremium segment: value (not high price) =", sum(value), "| core (high price) =", sum(core), "\n")
prof_vars <- c("Battery", "To100sec", "TopSpeed", "Range", "FastChargeSpeed", "Price")
prof <- rbind(value = sapply(evdata[value, prof_vars], median),
              core  = sapply(evdata[core,  prof_vars], median))
print(round(prof, 1))
cat("Value as % of core (range, fast charge, price):",
    round(100 * prof["value", c("Range", "FastChargeSpeed", "Price")] /
            prof["core", c("Range", "FastChargeSpeed", "Price")]), "\n")
cat("Core minus value (battery, top speed, 0-100, price):",
    round(prof["core", c("Battery", "TopSpeed", "To100sec", "Price")] -
            prof["value", c("Battery", "TopSpeed", "To100sec", "Price")], 1), "\n")
cat("Value group brands:\n"); print(sort(table(brand[value]), decreasing = TRUE))
cat("Core group brands:\n");  print(sort(table(brand[core]), decreasing = TRUE))
cat("Value group price range:", gbp(min(evdata$Price[value])), "to", gbp(max(evdata$Price[value])), "\n")
cat("Exceptions to AWD+fast inside the value group:", sum(exc & value), "of", sum(exc), "\n")

cat("\n===== SECTION 5 SUPPORT =====\n")
cat("Top brands by number of models:\n"); print(head(sort(table(brand), decreasing = TRUE), 6))
pol <- cut(evdata$Price, c(0, 37000, 50000, Inf),
           labels = c("<=£37k (grant)", "£37k-£50k", ">£50k (supplement)"))
cat("Segments by policy price band:\n"); print(table(evdata$Segment, pol))
main <- evdata$Segment == "Mainstream"
cat("Mainstream median price:", gbp(median(evdata$Price[main])),
    "| share of mainstream at or below £37,000:", round(100 * mean(evdata$Price[main] <= 37000)), "%\n")
cat("Mainstream cars at or below £37,000 - median range:",
    median(evdata$Range[main & evdata$Price <= 37000]), "km; median fast charge:",
    median(evdata$FastChargeSpeed[main & evdata$Price <= 37000]), "km/h\n")
cat("Value-premium cars at or below £50,000:", sum(value & evdata$Price <= 50000), "\n")
print(evdata[value & evdata$Price <= 50000, c("Price", "Range", "To100sec")])

saveRDS(evbin, "ev-section4.rds")
cat("\nSaved: ev-section4.rds\n")
sink()
