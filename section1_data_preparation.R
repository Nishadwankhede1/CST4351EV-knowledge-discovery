setwd("C:/Users/nisha/Downloads/Coursework")

sink("results_section1.txt", split = TRUE)
cat("CST4351 Section 1 results -", format(Sys.time()), "\n")

raw <- read.csv("ev-data.csv", row.names = 1)

num_vars <- c("Battery", "To100sec", "TopSpeed", "Range",
              "WhperKm", "FastChargeSpeed", "Price")
spec_vars <- setdiff(names(raw), "Price")

cat("\n===== TABLE 2: DATA QUALITY CHECKS =====\n")

cat("\nStep 1 - Dimensions:", dim(raw), "\n")
cat("Step 1 - Missing values:", sum(is.na(raw)), "\n")

cat("Step 2 - Unique model names:", length(unique(rownames(raw))),
    "of", nrow(raw), "\n")

cat("\nStep 3 - Value ranges:\n")
print(t(sapply(raw, range)))
cat("Any negative values:", any(raw < 0), "\n")

dup_rows <- rownames(raw)[duplicated(raw) | duplicated(raw, fromLast = TRUE)]
cat("\nStep 4 - Exact duplicate rows:", dup_rows, "\n")

evdata <- raw[!duplicated(raw), ]
cat("Rows after removing duplicate:", nrow(evdata), "\n")
cat("Removed:", setdiff(rownames(raw), rownames(evdata)), "\n")

cat("\nStep 5 - Drive before conversion:", class(evdata$Drive), "\n")
evdata$Drive <- factor(evdata$Drive, levels = c(0, 1, 2),
                       labels = c("FWD", "RWD", "AWD"))
cat("Step 5 - Drive after conversion:", class(evdata$Drive), "\n")
print(table(evdata$Drive))

implied <- evdata$Battery * 1000 / evdata$WhperKm
pct_gap <- 100 * abs(evdata$Range - implied) / implied
cat("\nStep 6 - Correlation of Range with Battery*1000/WhperKm:",
    round(cor(evdata$Range, implied), 4), "\n")
cat("Step 6 - Largest gap (%):", round(max(pct_gap), 2), "\n")

q <- quantile(evdata$Price, c(0.25, 0.75))
upper <- q[2] + 1.5 * (q[2] - q[1])
cat("\nStep 7 - IQR upper limit for Price: £", round(upper, 1), "\n")
cat("Step 7 - Models above the limit:", sum(evdata$Price > upper), "\n")
print(sort(evdata$Price[evdata$Price > upper], decreasing = TRUE))
names_out <- rownames(evdata)[evdata$Price > upper]
print(names_out)

key <- do.call(paste, c(evdata[, spec_vars], sep = "|"))
shared <- key %in% key[duplicated(key)]
cat("\nStep 8 - Models sharing identical specifications:", sum(shared),
    "in", length(unique(key[shared])), "groups\n")
groups <- split(evdata[shared, "Price", drop = FALSE], key[shared])
for (g in groups) {
  p <- setNames(g$Price, rownames(g))
  cat("  ", paste(names(p), "£", p, collapse = " | "),
      "  -> gap £", max(p) - min(p),
      sprintf("(%.0f%%)", 100 * (max(p) / min(p) - 1)), "\n")
}

cat("\n===== TABLE 1: VARIABLES, TYPES AND DISTRIBUTIONS (n = 197) =====\n")
num_all <- c(num_vars, "NumberofSeats")
table1 <- data.frame(
  Distinct = sapply(evdata[, num_all], function(x) length(unique(x))),
  Min      = sapply(evdata[, num_all], min),
  Median   = sapply(evdata[, num_all], median),
  Max      = sapply(evdata[, num_all], max))
print(table1)
cat("\nDrive distinct values:", nlevels(evdata$Drive), "\n")
cat("Seat counts:\n"); print(table(evdata$NumberofSeats))

cat("\n===== OBSERVATIONS =====\n")

skew <- function(x) {
  n <- length(x); z <- (x - mean(x)) / sd(x)
  n / ((n - 1) * (n - 2)) * sum(z^3)
}
cat("Obs 1 - Mean price: £", round(mean(evdata$Price)), "\n")
cat("Obs 1 - Median price: £", median(evdata$Price), "\n")
cat("Obs 1 - Mean minus median: £",
    round(mean(evdata$Price) - median(evdata$Price)), "\n")
cat("Obs 1 - Skewness:", round(skew(evdata$Price), 2), "\n")
cat("Obs 1 - Models over £100,000:", sum(evdata$Price > 100000), "\n")
cat("Obs 1 - Most expensive:", rownames(evdata)[which.max(evdata$Price)],
    "£", max(evdata$Price), "\n")

cat("\nObs 2 - Fastest 0-100:", rownames(evdata)[which.min(evdata$To100sec)],
    min(evdata$To100sec), "s\n")
cat("Obs 2 - Slowest 0-100:", rownames(evdata)[which.max(evdata$To100sec)],
    max(evdata$To100sec), "s\n")
cat("Obs 2 - Shortest range:", rownames(evdata)[which.min(evdata$Range)],
    min(evdata$Range), "km\n")
cat("Obs 2 - Longest range:", rownames(evdata)[which.max(evdata$Range)],
    max(evdata$Range), "km\n")

brand <- sub(" .*", "", rownames(evdata))
cat("\nObs 4 - Number of brands:", length(unique(brand)), "\n")
print(head(sort(table(brand), decreasing = TRUE), 5))
cat("Obs 4 - Mercedes + Porsche share:",
    round(100 * mean(brand %in% c("Mercedes", "Porsche")), 1), "%\n")

fisker <- evdata[grepl("^Fisker", rownames(evdata)), "Price", drop = FALSE]
cat("\nObs 5 - Fisker models in cleaned data:", nrow(fisker), "\n")
print(fisker)
cat("Obs 5 - Cheapest Fisker: £", min(fisker$Price),
    "(post-April-2024 cheapest was £32,170)\n")

cat("\n===== TABLE 3: BUSINESS-ORIENTED STATISTICS =====\n")

cv <- 100 * sapply(evdata[, num_vars], sd) / sapply(evdata[, num_vars], mean)
cat("\nCoefficient of variation (%):\n"); print(round(sort(cv, decreasing = TRUE), 1))

band <- cut(evdata$Price, breaks = c(0, 37000, 50000, Inf),
            labels = c("<= £37,000", "£37,001-£50,000", "> £50,000"))
cat("\nPrice policy bands:\n"); print(table(band))
print(round(100 * prop.table(table(band)), 1))

ppk <- evdata$Price / evdata$Range
names(ppk) <- rownames(evdata)
cat("\nPrice per km - median: £", round(median(ppk), 1), "\n")
cat("Best value:\n");  print(round(head(sort(ppk), 3), 1))
cat("Worst value:\n"); print(round(tail(sort(ppk), 3), 1))

cat("\nMedian price and range by drive type:\n")
print(aggregate(cbind(Price, Range) ~ Drive, data = evdata, FUN = median))

saveRDS(evdata, "ev-clean.rds")
cat("\nSaved cleaned data: ev-clean.rds (", nrow(evdata), "models )\n")

sink()
cat("Done. Results written to results_section1.txt\n")
