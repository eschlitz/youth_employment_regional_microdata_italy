# Creates `lfs` (the four quarters of 2025), used by the analyses of
# unemployment duration and employment by sector.
# Run from the project root folder.
source("R/functions.R")

data_folder <- "data"   # folder with the ISTAT microdata

variables_2025 <- c("CLETAS", "COND3", "REGMCR", "COEF_CCP", "DURAD", "CAT12")

meta_2025 <- find_files(data_folder, 2025L)
lfs <- rbindlist(lapply(seq_len(nrow(meta_2025)), function(i) {
  x <- read_variables(meta_2025$File[i], variables_2025)
  x[, `:=`(CLETAS = as.integer(CLETAS), COND3 = as.integer(COND3),
           REGMCR = as.integer(REGMCR), COEF_CCP = to_number(COEF_CCP),
           DURAD = to_number(DURAD), CAT12 = as.integer(CAT12))]
  x[, `:=`(Year = meta_2025$Year[i], Quarter = meta_2025$Quarter[i])]
}), use.names = TRUE)

# Check: weights must be on the same scale in every quarter.
weights_2025 <- lfs[, .(N = .N, Weights = sum(COEF_CCP, na.rm = TRUE)), by = Quarter]
print(weights_2025)
if (any(abs(weights_2025$Weights / median(weights_2025$Weights) - 1) > 0.2))
  stop("2025 quarterly weights are on different scales: check the files.")
