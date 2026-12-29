# Unemployment duration in 2025, Italy and selected region.
# Main group: ages 25-34. Comparison group: ages 20-64.
# Run from the project root folder.
source("R/01_load_data_2025.R")

compute_duration <- function(age_classes, max_age, label) {
  d <- lfs[CLETAS %in% age_classes & COND3 == 2 &
             !is.na(COEF_CCP) & COEF_CCP > 0]
  # 997-999 = duration not available. Impossible durations, longer than the
  # maximum age of the group in months, are also discarded.
  d[, months := DURAD]
  d[months < 0 | months >= 997 | months > max_age * 12, months := NA_real_]
  both <- rbindlist(list(
    copy(d)[, Area := "Italy"],
    d[REGMCR == region_code][, Area := region_name]
  ))
  both[, {
    ok <- !is.na(months)
    m <- months[ok]
    w <- COEF_CCP[ok]
    share <- function(threshold) round(100 * sum(w[m >= threshold]) / sum(w), 1)
    .(Age = label, N_unemployed = .N, N_valid = sum(ok),
      Coverage_pct = round(100 * sum(w) / sum(COEF_CCP), 1),
      Mean_duration_months = round(weighted.mean(m, w), 1),
      Mean_if_12_months_or_more =
        round(weighted.mean(m[m >= 12], w[m >= 12]), 1),
      Share_12_months_pct = share(12), Share_24_months_pct = share(24),
      Share_36_months_pct = share(36), Share_60_months_pct = share(60))
  }, by = Area]
}

duration <- rbindlist(list(
  compute_duration(7:8, 34, "25-34"),
  compute_duration(6:14, 64, "20-64")
))
print(duration)

dir.create("output", showWarnings = FALSE)
fwrite(duration, "output/unemployment_duration_2025.csv", bom = TRUE)
