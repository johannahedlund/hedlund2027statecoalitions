# ============================================
# MERGE GATT/WTO MEMBERSHIP AND MATCH IT TO THE NETWORK COUNTRIES
# ============================================
# Run once, in 03_Data. Reads two files -- one with WTO members, one with GATT
# contracting parties -- and produces wto_gatt_members.csv (one row per
# country: ISO code, gatt_year, wto_year), which the preprocessing script
# reads (FIX 11). Countries are matched through ISO codes, so the names in the
# two files need not be identical.
#
# Each file needs a column 'country' and a year column ('wto_year' / 'gatt_year').
# Accepted formats: .csv (comma or semicolon separated), .txt, .xls, .xlsx.
# Dates written as text ("1 January 1995") are fine: the year is extracted.
# ============================================

# ---------- SETTINGS ----------
wto_file  <- "wto.xlsx"    # <-- your WTO file in 03_Data (with its extension)
gatt_file <- "gatt.xlsx"   # <-- your GATT file in 03_Data
skip_wto  <- 0            # rows ABOVE the header row in the WTO file (e.g. a title line)
skip_gatt <- 0            # rows ABOVE the header row in the GATT file

library(tidyverse)
library(readxl)
library(countrycode)

setwd("C:/Users/JohannaHedlund/OneDrive - SEI/02_Active_Projects/01_100593_FormasFood/03_Data/")

# WTO names that countrycode does not recognise -> ISO code.
# Add more here if check 1 below lists them.
custom <- c("Chinese Taipei"                = "TWN",
            "Hong Kong, China"              = "HKG",
            "Macao, China"                  = "MAC",
            "European Union"                = "EU",
            "European Union (formerly EC)"  = "EU",
            "European Communities"          = "EU",
            "Czechoslovakia"                = "CZE",   # successor, as in the IEA data
            "Yugoslavia"                    = "SRB",
            "Serbia and Montenegro"         = "SRB")

to_iso <- function(x) countrycode(as.character(x), "country.name", "iso3c",
                                  custom_match = custom, warn = FALSE)

# ---------- READ ONE FILE, WHATEVER ITS FORMAT ----------
read_any <- function(file, skip) {
  if (!file.exists(file)) stop(sprintf("File '%s' not found in %s", file, getwd()))
  ext <- str_to_lower(tools::file_ext(file))
  if (ext %in% c("xls", "xlsx")) return(read_excel(file, skip = skip))
  # Text file: detect separator (Swedish Excel saves CSV with ';') and encoding
  first <- readLines(file, n = skip + 1, warn = FALSE)[skip + 1]
  delim <- if (str_count(first, ";") > str_count(first, ",")) ";" else
    if (str_count(first, "\t") > str_count(first, ",")) "\t" else ","
  enc   <- readr::guess_encoding(file)$encoding[1]
  if (is.na(enc) || enc == "ASCII") enc <- "UTF-8"
  read_delim(file, delim = delim, skip = skip, col_types = cols(.default = "c"),
             locale = locale(encoding = enc), show_col_types = FALSE)
}

read_members <- function(file, year_col, skip) {
  d <- read_any(file, skip)
  names(d) <- str_trim(str_to_lower(names(d)))          # "Country " -> "country"
  cat(sprintf("\n--- File '%s': %d rows; columns: %s ---\n",
              file, nrow(d), paste(names(d), collapse = ", ")))
  print(head(d, 3))
  if (!"country" %in% names(d))
    stop(sprintf("'%s' has no column named 'country'. Rename the header.", file))
  if (!year_col %in% names(d))
    stop(sprintf("'%s' has no column named '%s'. Rename the header.", file, year_col))
  if (all(is.na(d$country)))
    stop(sprintf("'%s': the 'country' column is empty. If there are title rows above the header, set skip.", file))
  d %>%
    filter(!is.na(country), str_trim(country) != "") %>%
    mutate(country = str_trim(as.character(country)),
           !!year_col := suppressWarnings(as.numeric(str_extract(as.character(.data[[year_col]]), "\\d{4}"))),
           iso3c = to_iso(country))
}

wto  <- read_members(wto_file,  "wto_year",  skip_wto)
gatt <- read_members(gatt_file, "gatt_year", skip_gatt)

cat(sprintf("\nRows read: WTO %d (with a year: %d) | GATT %d (with a year: %d)\n",
            nrow(wto), sum(!is.na(wto$wto_year)), nrow(gatt), sum(!is.na(gatt$gatt_year))))

# ---------- MERGE BY ISO CODE ----------
unmatched <- bind_rows(wto  %>% filter(is.na(iso3c)) %>% transmute(file = wto_file,  country),
                       gatt %>% filter(is.na(iso3c)) %>% transmute(file = gatt_file, country))

members <- full_join(
  wto  %>% filter(!is.na(iso3c), !is.na(wto_year)) %>% group_by(iso3c) %>%
    summarise(wto_country = first(country), wto_year = min(wto_year), .groups = "drop"),
  gatt %>% filter(!is.na(iso3c), !is.na(gatt_year)) %>% group_by(iso3c) %>%
    summarise(gatt_country = first(country), gatt_year = min(gatt_year), .groups = "drop"),
  by = "iso3c")

if (nrow(members) == 0)
  stop("No members were read. Check the printout of each file above (columns, first rows, years).")

members <- members %>%
  mutate(country = countrycode(iso3c, "iso3c", "country.name",
                               custom_match = c(EU = "European Union"), warn = FALSE)) %>%
  select(iso3c, country, gatt_year, wto_year, wto_country, gatt_country) %>%
  arrange(country)

# ---------- CHECKS ----------
cat("\n=== Check 1: names that could not be converted (fix these, then re-run) ===\n")
if (nrow(unmatched) == 0) cat("✓ none\n") else print(unmatched, n = Inf)

panel <- readRDS("Hedlund_NS_output_data/panel_data_main.rds")
nodes <- unique(c(panel$country1, panel$country2))

cat("\n=== Check 2: GATT/WTO members that are not nodes in the networks (information only) ===\n")
print(members %>% filter(!iso3c %in% nodes) %>% select(iso3c, country, gatt_year, wto_year), n = Inf)

cat("\n=== Check 3: network nodes that were never in GATT or WTO (information only) ===\n")
never <- tibble(iso3c = setdiff(nodes, members$iso3c)) %>%
  mutate(country = countrycode(iso3c, "iso3c", "country.name",
                               custom_match = c(EU = "European Union", XKX = "Kosovo"), warn = FALSE))
print(never, n = Inf)

cat(sprintf("\nMembers: %d | GATT only: %d | WTO only: %d | both: %d\n",
            nrow(members),
            sum(!is.na(members$gatt_year) & is.na(members$wto_year)),
            sum(is.na(members$gatt_year) & !is.na(members$wto_year)),
            sum(!is.na(members$gatt_year) & !is.na(members$wto_year))))

write_csv(members, "wto_gatt_members.csv")
cat("\n✓ Saved wto_gatt_members.csv in 03_Data\n")