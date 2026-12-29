# Youth labour status, 2018-2025: employed, unemployed, inactive in education
# or training, inactive not in education or training.
# Groups: Italy 15-34; selected region 15-34, 15-24, 25-34.
# 2018-2020 variables: REG, COEFMI, EDUCST, COURAT
# 2021-2025 variables: REGMCR, COEF_CCP, EDUCFED4, EDUCNFE4
# Percentages refer to the classifiable population: inactive people with
# unknown education status are excluded (max 0.5% per group and quarter).
# CORRECTION: in 2021 Q1, COEF_CCP is on a 1/10 scale: weight *= 10.
# Run from the project root folder.
source("R/functions.R")

data_folder <- "data"
output_folder <- "output"
dir.create(output_folder, showWarnings = FALSE)

group_names <- c("Italy 15-34", paste(region_name, c("15-34", "15-24", "25-34")))
status_names <- c("Employed", "Unemployed",
                  "Inactive in education or training",
                  "Inactive not in education or training")

# 1. One file for each of the 32 quarters.
meta <- find_files(data_folder, 2018:2025)
cat("Found 32 quarters from 2018 to 2025.\n")

# 2. Variable names change in 2021.
variables_for <- function(year) {
  if (year <= 2020L) {
    c("CLETAS", "COND3", "REG", "COEFMI", "EDUCST", "COURAT")
  } else {
    c("CLETAS", "COND3", "REGMCR", "COEF_CCP", "EDUCFED4", "EDUCNFE4")
  }
}

# Splits the data into the four groups.
split_groups <- function(x) {
  setNames(list(
    x,
    x[region == region_code],
    x[region == region_code & CLETAS %in% 5:6],
    x[region == region_code & CLETAS %in% 7:8]
  ), group_names)
}

# 3. Recoding and aggregation of one quarter.
process_quarter <- function(file, year, quarter) {
  x <- read_variables(file, variables_for(year), optional = "NEET")
  x[, `:=`(CLETAS = as.integer(CLETAS), COND3 = as.integer(COND3))]
  x <- x[CLETAS %in% 5:8]
  if (!nrow(x)) stop("No people aged 15-34 in ", basename(file))
  if (anyNA(x$COND3) || any(!x$COND3 %in% 1:3))
    stop("Unclassifiable COND3 in ", basename(file))

  if (year <= 2020L) {
    x[, `:=`(region = as.integer(REG), weight = to_number(COEFMI),
             formal = as.integer(EDUCST), nonformal = as.integer(COURAT))]
    # EDUCST: 1 = in education, 2 = not in education, 3 = in education (on holiday)
    # COURAT: 1 = non-formal training, 2 = no non-formal training
    # One positive answer is enough to be "in education or training";
    # a single negative answer does NOT rule out the other activity.
    x[, in_education := fcase(
      formal %in% c(1L, 3L) | nonformal %in% 1L, TRUE,
      formal %in% 2L & nonformal %in% 2L, FALSE,
      default = NA
    )]
  } else {
    x[, `:=`(region = as.integer(REGMCR), weight = to_number(COEF_CCP),
             formal = as.integer(EDUCFED4), nonformal = as.integer(EDUCNFE4))]
    # Recoding checked below against the original NEET variable (ages 15-29).
    x[, in_education := fcase(
      formal %in% 1L | nonformal %in% 1:2, TRUE,
      formal %in% 2L & nonformal %in% 3L, FALSE,
      default = NA
    )]
  }
  if (anyNA(x$region) || any(!is.finite(x$weight) | x$weight <= 0))
    stop("Invalid region or weights in ", basename(file))

  # Original weights are kept for the checks.
  x[, original_weight := weight]
  correction <- if (year == 2021L && quarter == 1L) 10 else 1
  if (correction == 10) {
    x[, weight := weight * 10]
    cat("  Weight correction: 2021 Q1, COEF_CCP multiplied by 10.\n")
  }

  x[, Status := fcase(
    COND3 == 1L, status_names[1],
    COND3 == 2L, status_names[2],
    COND3 == 3L & in_education %in% TRUE, status_names[3],
    COND3 == 3L & in_education %in% FALSE, status_names[4],
    default = NA_character_
  )]

  # Checks on the whole population, before excluding ambiguous cases.
  groups <- split_groups(x)
  weights <- rbindlist(lapply(names(groups), function(g) {
    z <- groups[[g]]
    data.table(Year = year, Quarter = quarter, Group = g,
               Weight_variable = if (year <= 2020L) "COEFMI" else "COEF_CCP",
               N = nrow(z),
               Original_weights = sum(z$original_weight),
               Corrected_weights = sum(z$weight),
               Correction_factor = correction)
  }))
  audit <- rbindlist(lapply(names(groups), function(g) {
    z <- groups[[g]]
    ina <- z[COND3 == 3L]
    data.table(Year = year, Quarter = quarter, Group = g,
               N_inactive = nrow(ina),
               N_unclassifiable = sum(is.na(ina$Status)),
               Unclassifiable_pct_of_inactive =
                 if (nrow(ina)) 100 * sum(ina$weight[is.na(ina$Status)]) /
                   sum(ina$weight) else NA_real_,
               Unclassifiable_pct_of_population =
                 100 * sum(z$weight[is.na(z$Status)]) / sum(z$weight))
  }))
  if (any(audit$Unclassifiable_pct_of_population > 0.5, na.rm = TRUE)) {
    print(audit[Unclassifiable_pct_of_population > 0.5])
    stop("More than 0.5% of the population is unclassifiable: check the codes in ",
         basename(file))
  }
  excluded <- x[is.na(Status)]
  if (nrow(excluded)) {
    cat("  Warning:", nrow(excluded),
        "inactive people with unknown education status excluded.\n")
    print(excluded[, .N, by = .(formal, nonformal)][order(-N)])
  }
  x <- x[!is.na(Status)]

  # Where NEET is available, compare it with the recoded status.
  if ("NEET" %in% names(x)) {
    v <- x[CLETAS %in% 5:7 & NEET %in% 0:1 &
             (COND3 == 1L | !is.na(in_education))]
    if (nrow(v)) {
      errors <- v[, sum(as.integer(COND3 != 1L & !in_education) !=
                          as.integer(NEET))]
      if (errors > 0L)
        stop("NEET check failed (", errors, " cases): ", year, " Q", quarter)
    }
  }

  groups <- split_groups(x)
  stats <- rbindlist(lapply(names(groups), function(g) {
    z <- groups[[g]]
    if (!nrow(z)) stop("Empty group: ", g, ", ", year, " Q", quarter)
    z[, .(Weight = sum(weight), N = .N), by = Status][
      , `:=`(Group = g, Year = year, Quarter = quarter)]
  }))
  list(stats = stats, audit = audit, weights = weights)
}

quarters <- vector("list", nrow(meta))
for (i in seq_len(nrow(meta))) {
  cat("Processing", meta$Year[i], "quarter", meta$Quarter[i], "\n")
  quarters[[i]] <- process_quarter(meta$File[i], meta$Year[i], meta$Quarter[i])
}

# 4. Annual series: quarterly weights are summed.
audit_all <- rbindlist(lapply(quarters, `[[`, "audit"))
fwrite(audit_all, file.path(output_folder,
       "education_classification_check_2018_2025.csv"), bom = TRUE)
cat("\nUnclassifiable cases (if any):\n")
print(audit_all[N_unclassifiable > 0L])

annual <- rbindlist(lapply(quarters, `[[`, "stats"))[
  , .(Weight = sum(Weight), N = sum(N)), by = .(Year, Group, Status)]
annual[, Percentage := 100 * Weight / sum(Weight), by = .(Year, Group)]

# Check: 100% for each year and group, BEFORE rounding.
totals <- annual[, .(Total = sum(Percentage)), by = .(Year, Group)]
stopifnot(nrow(totals) == 32L, all(abs(totals$Total - 100) < 1e-8))

# 5. Weight consistency in every quarter: deviations above 20% from the
# median of the year need checking. This detects scale errors (1/10 or 10x);
# it does not prove that every individual weight is correct.
weight_check <- rbindlist(lapply(quarters, `[[`, "weights"))
weight_check[, Year_median := median(Corrected_weights), by = .(Year, Group)]
weight_check[, Deviation_pct := 100 * (Corrected_weights / Year_median - 1)]
weight_check[, Result := fifelse(abs(Deviation_pct) > 20, "CHECK", "OK")]
weight_check[, Group := factor(Group, levels = group_names)]
setorder(weight_check, Group, Year, Quarter)
weight_check[, Group := as.character(Group)]
stopifnot(nrow(weight_check) == 128L,
          all(weight_check$Corrected_weights > 0),
          all(is.finite(weight_check$Deviation_pct)))

# 2021 Q1: original weights must be about 1/10 of the other quarters.
correction_check <- weight_check[
  Year == 2021L & Group %in% group_names[1:2],
  .(Original_ratio_Q1_others =
      Original_weights[Quarter == 1L] / median(Original_weights[Quarter != 1L]),
    Corrected_ratio_Q1_others =
      Corrected_weights[Quarter == 1L] / median(Corrected_weights[Quarter != 1L])),
  by = Group]
cat("\n2021 Q1 correction:\n")
print(correction_check)
if (any(!(correction_check$Original_ratio_Q1_others %between% c(0.07, 0.15))) ||
    any(!(correction_check$Corrected_ratio_Q1_others %between% c(0.7, 1.3))))
  stop("The 2021 Q1 correction is not consistent with the other quarters. ",
       "Check the original files before exporting.")

if (any(weight_check$Result == "CHECK")) {
  print(weight_check[Result == "CHECK"])
  stop("Other anomalies in the sums of weights. ",
       "Export stopped to avoid producing incorrect series.")
}

# 6. CSV files ready for Flourish / Datawrapper.
series_long <- annual[, .(
  Year,
  Group = factor(Group, levels = group_names),
  Status = factor(Status, levels = status_names),
  Percentage = round(Percentage, 1), N)]
setorder(series_long, Group, Year, Status)

series_wide <- dcast(series_long, Group + Year ~ Status,
                     value.var = "Percentage", fill = 0)
setcolorder(series_wide, c("Year", "Group", status_names))
series_region <- series_wide[Group == group_names[2],
                             c("Year", status_names), with = FALSE]

fwrite(series_wide, file.path(output_folder,
       "youth_labour_status_2018_2025_wide_all_groups.csv"), bom = TRUE)
fwrite(series_region, file.path(output_folder,
       paste0("youth_labour_status_2018_2025_wide_", region_file, "_15_34.csv")),
       bom = TRUE)
fwrite(series_long, file.path(output_folder,
       "youth_labour_status_2018_2025_long_all_groups.csv"), bom = TRUE)
fwrite(weight_check, file.path(output_folder,
       "quarterly_weights_check_2018_2025.csv"), bom = TRUE)

cat("\nFULL SERIES (8 years x 4 groups):\n")
print(series_wide)
cat("\nFiles saved in: ", output_folder, "\n", sep = "")
cat("NOTE: definitions change in 2021; compare 2018-2020 with later years",
    "with caution.\n")
