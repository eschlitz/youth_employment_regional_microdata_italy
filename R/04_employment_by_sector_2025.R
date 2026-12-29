# Employed residents of the selected region by sector (CAT12), 2025.
# Youth_distribution_pct: where people aged 15-34 work (sums to 100).
# Youth_share_pct: share of people aged 15-34 among each sector's employed.
# Run from the project root folder.
source("R/01_load_data_2025.R")

d <- lfs[REGMCR == region_code & COND3 == 1 & !is.na(CLETAS) &
           !is.na(COEF_CCP) & COEF_CCP > 0]

# Ateco 2007 in 12 classes: the order matches CAT12 codes 1-12.
sector_names <- c(
  "Agriculture, forestry and fishing",
  "Industry excluding construction",
  "Construction",
  "Trade",
  "Accommodation and food services",
  "Transport and storage",
  "Information and communication",
  "Finance and insurance",
  "Real estate, professional and business services",
  "Public administration and defence",
  "Education, health and social work",
  "Other community and personal services"
)
d[, Sector := sector_names[CAT12]]
d[is.na(Sector), Sector := "Not specified"]
d[, young := CLETAS %in% 5:8]

sectors <- d[, .(
  N_total = .N,
  N_youth = sum(young),
  Weight_total = sum(COEF_CCP),
  Weight_youth = sum(COEF_CCP[young])
), by = Sector]
sectors[, `:=`(
  Youth_distribution_pct = round(100 * Weight_youth / sum(Weight_youth), 1),
  Youth_share_pct = round(100 * Weight_youth / Weight_total, 1)
)]
sectors[, c("Weight_total", "Weight_youth") := NULL]
setorder(sectors, -Youth_distribution_pct)
print(sectors)

dir.create("output", showWarnings = FALSE)
fwrite(sectors, paste0("output/employment_by_sector_", region_file, "_2025.csv"),
       bom = TRUE)
