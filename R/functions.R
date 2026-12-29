# Shared settings and functions: finding and reading the quarterly LFS files.
library(data.table)

# REGION TO ANALYSE: to change it, see README_other_regions.md
region_code <- 17L
region_name <- "Basilicata"
region_file <- gsub("[^A-Za-z0-9]+", "_", region_name)  # used in CSV names

get_year <- function(f) {
  m <- regmatches(basename(f), gregexpr("20(1[89]|2[0-5])", basename(f)))[[1L]]
  if (length(m) == 1L) as.integer(m) else NA_integer_
}

# The year is removed from the file name before looking for the quarter:
# otherwise "2021_trimestre_3" would be read as Q1 (the "1" in 2021).
# File names are in Italian: primo = Q1, secondo = Q2, terzo = Q3, quarto = Q4.
get_quarter <- function(f) {
  n <- tolower(basename(f))
  n <- gsub("20(1[89]|2[0-5])", " ", n)
  words <- c("primo", "secondo", "terzo", "quarto")
  for (k in 1:4) {
    pattern <- paste0(words[k],
      "|(^|[_ -])[tq]", k, "([_. -]|$)",
      "|", k, "[^0-9a-z]*trim",
      "|trim(estre)?[_ -]?", k, "([^0-9]|$)")
    if (grepl(pattern, n)) return(k)
  }
  NA_integer_
}

# Returns one file per quarter for the requested years, or stops.
find_files <- function(folder, years) {
  files <- list.files(folder, full.names = TRUE,
                      pattern = "\\.(txt|csv|tsv)$", ignore.case = TRUE)
  meta <- data.table(File = files,
                     Year = vapply(files, get_year, integer(1)),
                     Quarter = vapply(files, get_quarter, integer(1)))
  meta <- meta[!is.na(Year) & !is.na(Quarter) & Year %in% years]
  counts <- merge(CJ(Year = as.integer(years), Quarter = 1:4),
                  meta[, .N, by = .(Year, Quarter)],
                  by = c("Year", "Quarter"), all.x = TRUE)
  counts[is.na(N), N := 0L]
  if (any(counts$N != 1L)) {
    print(counts[N != 1L])
    stop("Exactly one file per quarter is required in: ", folder)
  }
  setorder(meta, Year, Quarter)
  meta[]
}

# Reads only the requested variables, with upper-case names.
# Optional variables are read when available.
read_variables <- function(file, variables, optional = character()) {
  h <- names(fread(file, nrows = 0L, showProgress = FALSE))
  missing_vars <- setdiff(variables, toupper(trimws(h)))
  if (length(missing_vars))
    stop("Missing variables in ", basename(file), ": ",
         paste(missing_vars, collapse = ", "))
  x <- fread(file, select = h[toupper(trimws(h)) %in% c(variables, optional)],
             showProgress = FALSE)
  setnames(x, toupper(trimws(names(x))))
  x[]
}

# Converts to numeric, also when the decimal separator is a comma.
to_number <- function(v) {
  if (is.numeric(v)) as.numeric(v) else as.numeric(sub(",", ".", trimws(v), fixed = TRUE))
}
