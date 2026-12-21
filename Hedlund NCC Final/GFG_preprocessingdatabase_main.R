# ============================================
# FOOD SECURITY GOVERNANCE: TREND & IEA DATA PROCESSING
# ============================================

setwd("C:/Users/JohannaHedlund/OneDrive - SEI/02_Active_Projects/01_100593_FormasFood/03_Data/")
rm(list=ls())

# Load necessary libraries
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(ggplot2)
library(countrycode)

# ---------- OUTPUT FOLDERS ----------
# Relative to the working directory (the folder that holds iea_climate_decisions.csv,
# i.e. 03_Data). Change these two lines if your folders move.
data_out <- "Hedlund_NS_output_data"     # all CSV outputs
fig_out  <- "Hedlund_NS_figures_vs1"     # all figures
dir.create(data_out, showWarnings = FALSE)
dir.create(fig_out,  showWarnings = FALSE)

# ---------- IEA MEMBERSHIP RULE (FIX 10) ----------
# TRUE  = main analysis: an IEA membership ends when the state withdraws or the
#         agreement is terminated (the year before).
# FALSE = robustness check: IEA memberships never end, as for PTAs, for which
#         TREND records no end dates. Terminated agreements and tacit-acceptance
#         entries are kept in both cases.
# With FALSE, the divergence script adds "_noend" to its output file names,
# so the main results are not overwritten.
# Set by GFG_run_all.R through options(); TRUE when this script is run on its own.
iea_end_membership <- getOption("gfg.iea_end_membership", TRUE)

# ---------- PTA SELECTION (robustness check, 25 Nov 2026) ----------
# "food" = main analysis: PTAs with at least one of the six food-related
#          provisions coded in TREND (Step 7).
# "all"  = robustness check: all PTAs in TREND, whatever their provisions.
#          The columns keep their names (IsFoodRelated_trend, n_pta_agreements),
#          so the other scripts run unchanged; the divergence script adds
#          "_allpta" to its output file names.
# Set by GFG_run_all.R through options(); "food" when this script is run on its own.
pta_selection <- getOption("gfg.pta_selection", "food")
stopifnot(pta_selection %in% c("food", "all"))
cat(sprintf("PTA selection: %s\n",
            if (pta_selection == "food") "food PTAs (main analysis)" else "ALL PTAs (robustness check)"))

# ============================================
# PART 1: TREND DATA PROCESSING
# ============================================

cat("\n========== PROCESSING TREND DATA ==========\n")

# Step 1: Import TREND Dataset
trend_file <- "TREND/trenddyadic2022.csv"
trend_data <- read_delim(trend_file, delim = ";", col_types = cols(.default = "c"), 
                         locale = locale(encoding = "UTF-8"))

cat(sprintf("Loaded TREND data: %d rows\n", nrow(trend_data)))

# ============================================
# STEP 2: DEFINE FILTERING RULES FOR TREND
# ============================================

# Regional blocs WITHOUT supranational authority (EXCLUDE)
trend_blocs_exclude <- c(
  "ACP", "Andean Community", "ASEAN", "CARICOM", 
  "EAC", "EFTA", "GCC", "MERCOSUR", "SACU"
)

# Supranational entity to KEEP
trend_entities_keep <- data.frame(
  country_name = c(
    "European Union",
    "EU",  # In case already coded as EU
    "EC"   # TREND uses EC for EU
  ),
  iso_code = c("EU", "EU", "EU")
)

# Historical states to KEEP
trend_historical <- data.frame(
  country_name = c("Czechoslovakia", "Yugoslavia"),
  # FIX 3: map to successor states, consistent with the IEA dictionary
  # and the Methods (previously "CSK", "YUG", so these countries never
  # matched across the PTA and IEA networks before 1993)
  iso_code = c("CZE", "SRB")
)

# Special entities to KEEP
trend_special <- data.frame(
  country_name = c("Kosovo", "Sahrawi Arab Democratic Republic"),
  iso_code = c("XKX", "ESH")
)

# Combine all entities to keep
trend_custom_dict <- bind_rows(
  trend_entities_keep,
  trend_historical,
  trend_special
)

# ============================================
# STEP 3: CLEAN ENCODING ISSUES
# ============================================

trend_data <- trend_data %>%
  mutate(
    country1 = str_replace_all(country1, "C\u00f4te D'Ivoire", "Côte D'Ivoire"),
    country2 = str_replace_all(country2, "C\u00f4te D'Ivoire", "Côte D'Ivoire"),
    country1 = iconv(country1, from = "UTF-8", to = "UTF-8"),
    country2 = iconv(country2, from = "UTF-8", to = "UTF-8")
  )

trend_custom_dict <- trend_custom_dict %>%
  mutate(
    country_name = str_trim(country_name),
    country_name = iconv(country_name, from = "UTF-8", to = "UTF-8")
  )

# ============================================
# STEP 4: FILTER OUT REGIONAL BLOCS
# ============================================

# Remove self-agreements
trend_data <- trend_data %>%
  filter(country1 != country2)

n_trend_before <- nrow(trend_data)

trend_data <- trend_data %>%
  mutate(
    involves_excluded_bloc = country1 %in% trend_blocs_exclude | 
      country2 %in% trend_blocs_exclude
  )

trend_bloc_summary <- trend_data %>%
  count(involves_excluded_bloc) %>%
  mutate(pct = n / sum(n) * 100)

cat("\nTREND: Rows involving regional blocs to exclude:\n")
print(trend_bloc_summary)

if (any(trend_data$involves_excluded_bloc)) {
  trend_bloc_freq <- trend_data %>%
    filter(involves_excluded_bloc) %>%
    pivot_longer(cols = c(country1, country2), values_to = "entity") %>%
    filter(entity %in% trend_blocs_exclude) %>%
    count(entity, sort = TRUE)
  
  cat("\nFrequency of excluded blocs in TREND:\n")
  print(trend_bloc_freq)
}

trend_data_clean <- trend_data %>%
  filter(!involves_excluded_bloc) %>%
  select(-involves_excluded_bloc)

n_trend_after <- nrow(trend_data_clean)
cat(sprintf("\nTREND after filtering: %d rows (removed %d rows, %.2f%%)\n", 
            n_trend_after, 
            n_trend_before - n_trend_after,
            (n_trend_before - n_trend_after) / n_trend_before * 100))

# ============================================
# STEP 5: ISO CONVERSION FOR TREND
# ============================================

trend_data_clean <- trend_data_clean %>%
  left_join(trend_custom_dict, by = c("country1" = "country_name")) %>%
  mutate(country1 = ifelse(!is.na(iso_code), iso_code, country1)) %>%
  select(-iso_code) %>%
  left_join(trend_custom_dict, by = c("country2" = "country_name")) %>%
  mutate(country2 = ifelse(!is.na(iso_code), iso_code, country2)) %>%
  select(-iso_code)

trend_data_clean <- trend_data_clean %>%
  mutate(
    country1 = ifelse(country1 %in% trend_custom_dict$iso_code, country1,
                      countrycode(country1, "country.name", "iso3c")),
    country2 = ifelse(country2 %in% trend_custom_dict$iso_code, country2,
                      countrycode(country2, "country.name", "iso3c"))
  )

# ============================================
# STEP 6: VALIDATE TREND DATA
# ============================================

missing_trend <- trend_data_clean %>%
  filter(is.na(country1) | is.na(country2))

if (nrow(missing_trend) > 0) {
  cat(sprintf("\nWarning: %d TREND rows have NA after conversion\n", nrow(missing_trend)))
  print(head(missing_trend, 10))
}

# FIX 4: drop rows where ISO conversion failed (previously only reported,
# so unconverted names could enter the network as NA nodes)
n_trend_na <- nrow(missing_trend)
trend_data_clean <- trend_data_clean %>%
  filter(!is.na(country1) & !is.na(country2))
cat(sprintf("FIX 4: dropped %d TREND rows with failed ISO conversion\n", n_trend_na))

all_trend_entities <- unique(c(trend_data_clean$country1, trend_data_clean$country2))
all_trend_entities <- all_trend_entities[!is.na(all_trend_entities)]

trend_entity_types <- data.frame(entity = all_trend_entities) %>%
  mutate(
    entity_type = case_when(
      entity == "EU" ~ "Supranational (EU)",
      # FIX 3: Czechoslovakia/Yugoslavia now mapped to CZE/SRB (successor states)
      entity %in% c("XKX", "ESH") ~ "Special Entity",
      TRUE ~ "Current State"
    )
  ) %>%
  count(entity_type)

cat("\nTREND entity types:\n")
print(trend_entity_types)

cat(sprintf("\n✓ TREND cleaning complete: %d rows, %d unique entities\n", 
            nrow(trend_data_clean), length(all_trend_entities)))

# ============================================
# STEP 7: FOOD-RELATED CODING (TREND)
# ============================================

food_columns <- c(
  'X4.12.Interaction.between.agriculture.and.the.environment',
  'X8.06.01.01.Exceptions.allowing.agricultural.subsidies',
  'X10.04.01.Conservation.of.fishery.resources',
  'X10.25.Pesticides..fertilizers..toxic.products..chemicals',
  'X10.26.Organic.foods',
  'X10.27.Food.waste'
)

trend_data_clean <- trend_data_clean %>%
  mutate(IsFoodRelated = rowSums(select(., all_of(food_columns)) == "1", na.rm = TRUE) > 0)

trend_dyadic <- trend_data_clean %>%
  select(Trade.Agreement, country1, country2, Year, IsFoodRelated)

trend_food_summary <- trend_dyadic %>%
  group_by(IsFoodRelated) %>%
  summarise(
    n_rows = n(),
    n_agreements = n_distinct(Trade.Agreement),
    .groups = 'drop'
  ) %>%
  mutate(pct_rows = n_rows / sum(n_rows) * 100)

cat("\nTREND food-related summary:\n")
print(trend_food_summary)

# ============================================
# PART 2: IEA DATA PROCESSING
# ============================================

cat("\n\n========== PROCESSING IEA DATA ==========\n")

iea_file <- "IEAD/iea_members_new.csv"
iea_data <- read_delim(iea_file, delim = ";", col_types = cols(.default = "c"), 
                       locale = locale(encoding = "ISO-8859-1"))

cat(sprintf("Loaded IEA data: %d rows\n", nrow(iea_data)))

# FIX 10 (6 Nov 2026): membership over time.
# Previously (a) every agreement with a termination date was dropped for ALL
# years, (b) only rows coded exactly "Entry into force" were kept, so entries by
# tacit acceptance (common for amendments) were lost, and (c) withdrawals were
# ignored, so a state stayed a party until 2022. Now:
#   - entry rows include tacit acceptance, re-entries and removed objections;
#   - a state that objected to a tacitly accepted amendment is not bound by it
#     (unless it later removed the objection, which is itself an entry row);
#   - a state's membership ends at its withdrawal or denunciation (effective
#     date preferred), unless it re-entered later; an agreement's membership
#     ends at its termination date;
#   - End_Year = last year a state counts as a party (the year before it left).
entry_types <- c("Entry into force",
                 "Entry Into Force (Tacit Acceptance)",
                 "Entry Into Force (Tacit Acceptance) - Removal of Objection",
                 "Entry Into Force 2", "Entry Into Force 3")
exit_types  <- c("Withdrawal", "Withdrawal 2",
                 "Denunciation", "Denunciation (effective date)")
objection_type <- "Entry Into Force (Tacit Acceptance) - Objection"

iea_data <- iea_data %>% mutate(Year_int = suppressWarnings(as.integer(Year)))

iea_objections <- iea_data %>%
  filter(`Action Type` == objection_type) %>%
  distinct(`Treaty Name from Treaty Table`, `Country (official name)`) %>%
  mutate(`Action Type` = "Entry Into Force (Tacit Acceptance)")

iea_exits <- iea_data %>%
  filter(`Action Type` %in% exit_types, !is.na(Year_int)) %>%
  group_by(`Treaty Name from Treaty Table`, `Country (official name)`) %>%
  summarise(
    Exit_Year = if (any(`Action Type` == "Denunciation (effective date)"))
                  min(Year_int[`Action Type` == "Denunciation (effective date)"])
                else min(Year_int),
    .groups = "drop")

n_before_types <- iea_data %>% filter(`Action Type` %in% entry_types) %>% count(`Action Type`)

iea_data <- iea_data %>%
  filter(`Action Type` %in% entry_types) %>%
  anti_join(iea_objections,
            by = c("Treaty Name from Treaty Table", "Country (official name)", "Action Type")) %>%
  filter(Year >= 1947 & Year <= 2024) %>%
  left_join(iea_exits, by = c("Treaty Name from Treaty Table", "Country (official name)")) %>%
  group_by(`Treaty Name from Treaty Table`, `Country (official name)`) %>%
  mutate(Exit_Year = if_else(!is.na(Exit_Year) & max(Year_int) > Exit_Year,
                             NA_integer_, Exit_Year)) %>%      # re-entered after leaving
  ungroup() %>%
  mutate(Term_Year = as.integer(str_extract(`IEA Termination date`, "\\d{4}")),
         End_Year  = if (iea_end_membership)
                       pmin(Exit_Year, Term_Year, na.rm = TRUE) - 1L
                     else NA_integer_) %>%                   # robustness: never end
  select(-Year_int)

cat(sprintf("\nFIX 10: IEA memberships %s\n",
            if (iea_end_membership) "END at withdrawal or termination (main analysis)"
            else "NEVER END (robustness check, as for PTAs)"))
cat("FIX 10: entry rows by type (before objections and year filter):\n")
print(n_before_types)
cat(sprintf("FIX 10: %d tacit entries dropped because the state objected\n", nrow(iea_objections)))
cat(sprintf("FIX 10: %d agreements with a termination date kept (active until terminated)\n",
            n_distinct(iea_data$`Treaty Name from Treaty Table`[!is.na(iea_data$Term_Year)])))
cat(sprintf("FIX 10: %d state-agreement memberships end with a withdrawal or denunciation\n",
            nrow(distinct(filter(iea_data, !is.na(Exit_Year)),
                          `Treaty Name from Treaty Table`, `Country (official name)`))))

cat(sprintf("After filtering: %d rows\n", nrow(iea_data)))

iea_data <- iea_data %>%
  rename(
    country1 = `Country (official name)`,
    country2 = `Country (as entered)`,
    IEA_agreement = `Treaty Name from Treaty Table`
  )

# ============================================
# STEP 2: DEFINE FILTERING RULES FOR IEA
# ============================================

iea_entities_exclude <- c(
  "Organisation of Eastern Caribbean States",
  "COMESA EAC SADC",
  "IAEA", "IO-IAEA",
  "World Health Organization", "IO-World Health Organization",
  "World Meteorological Organization", "IO-World Meteorological Organization",
  "Food and Agriculture Organization of the United Nations", 
  "IO-UN Food and Agriculture Organization",
  "IO-European Atomic Energy Community",
  "African Intellectual Property Organization", 
  "IO-African Intellectual Property Organization",
  "European Bank for Reconstruction and Development (EBRD)", 
  "IO-European Bank for Reconstruction and Development (EBRD)",
  "Nordic Environment Finance Corporation (NEFCO)", 
  "IO-Nordic Environment Finance Corporation (NEFCO)",
  "IO-Comprehensive Nuclear-Test-Ban Treaty Organisation",
  "IO-International Epizootic Bureau",
  "International Bank for Reconstruction and Development", 
  "IO-International Bank for Reconstruction and Development",
  "Abkhazia", "South Ossetia", "Austria-Hungary", "Prussia",
  "Transkei", "Bophutatswana", "Venda", "Ciskei",
  "Brussels Region", "Walloon Region", "Flemish Region",
  "Bavaria", "Baden-Württemberg",
  "Pacific Trust Territories", "Pacific Islands, Trust Territory",
  "Agreement"
)

# ============================================
# STEP 3: CUSTOM DICTIONARY FOR IEA
# ============================================

iea_custom_dict <- data.frame(
  country_name = c(
    "European Union", "European Community", "European Communities",
    "European Economic Community", "European Commission",
    "EURATOM", "European Atomic Energy Community",
    "Union of Soviet Socialist Republics", "USSR", "Soviet Union",
    "\u0420\u043e\u0441\u0441\u0438\u0439\u0441\u043a\u0430\u044f \u0424\u0435\u0434\u0435\u0440\u0430\u0446\u0438\u044f",
    "Yugoslavia", "Socialist Federal Republic of Yugoslavia",
    "Federal Republic of Yugoslavia",
    "Serbia & Montenegro", "Serbia and Montenegro",
    "Czechoslovakia",
    "East Germany", "German Democratic Republic", "Germany, Former GDR",
    "Netherlands Antilles", 
    "Yemen, Democratic", "South Yemen", "People's Democratic Republic of Yemen",
    "Yemen Arab Republic", "North Yemen", "Yemen, Arab Republic",
    "Vietnam, South", "Republic of Vietnam",
    "Tanganyika", "Federation of Malaya",
    "Kosovo", "Sahrawi Arab Democratic Republic",
    "Cook Islands (New Zealand)", "Niue (New Zealand)",
    "Micronesia", "Micronesia (F.S.)", "Micronesia (pre-1986)",
    "Denmark (for Faroe Islands)",
    "St. Martin", "Saint Martin",
    "France in respect of French Guiana, Guadeloupe and Martinique",
    "Royaume-Uni-Iles Vierges britanniques",
    "Roumanie", "Danemark", "Australie", "Belgique", "Afrique du Sud", 
    "Espagne", "Chine", "Autriche", "Colombie", "Pays-Bas", "Italie", 
    "Estonie", "Royaume-Uni", "Bulgarie", "Turquie", "Etats-Unis", "Japon",
    "Mongolie", "Arabie Saoudite", "Lettonie", "Jamaique", "Cambodge", "Fidji",
    "Islande", "Croatie", "Lithuanie", "Koweit", "Palaos", "Iles Salomon",
    "Tadjikistan", "Barbade", "Suisse", "Dominique", "Comores", "Maurice",
    "Tchad", "Ethiopie", "Malte", "Emirats arabes unis", "Namibie", "Mexique",
    "Sainte-Lucie", "Irlande", "Bhoutan", "Libye", "Albanie", "Saint-Marin",
    "Cap Vert", "Cap-Vert", "Allemagne", "Tanzanie", "Grenade", "Salomon, Iles",
    "Singapour", "Serbie", "Andorre", "Somalie", "Lituanie", "Liban", "Zambie",
    "Gambie",
    "Türkiye", "T\u00c3\u00bcrkiye",
    "\u0420\u0435\u0441\u043f\u0443\u0431\u043b\u0438\u043a\u0430 \u0411\u0435\u043b\u0430\u0440\u0443\u0441\u044c",
    "\u0420\u0435\u0441\u043f\u0443\u0431\u043b\u0438\u043a\u0430 \u041c\u043e\u043b\u0434\u043e\u0432\u0430",
    "\u0420\u0435\u0441\u043f\u0443\u0431\u043b\u0438\u043a\u0430 \u0422\u0430\u0434\u0436\u0438\u043a\u0438\u0441\u0442\u0430\u043d",
    "\u041a\u044b\u0440\u0433\u044b\u0437\u0441\u043a\u0430\u044f \u0420\u0435\u0441\u043f\u0443\u0431\u043b\u0438\u043a\u0430",
    "\u0420\u0435\u0441\u043f\u0443\u0431\u043b\u0438\u043a\u0430 \u0410\u0440\u043c\u0435\u043d\u0438\u044f",
    "\u0420\u0435\u0441\u043f\u0443\u0431\u043b\u0438\u043a\u0430 \u041a\u0430\u0437\u0430\u0445\u0441\u0442\u0430\u043d",
    "\u0410\u0437\u0435\u0440\u0431\u0430\u0439\u0434\u0436\u0430\u043d\u0441\u043a\u0430\u044f \u0420\u0435\u0441\u043f\u0443\u0431\u043b\u0438\u043a\u0430",
    "Russie", "Inde", "Bolivie", "Chili", "Hongrie", "Syrie", "Chypre",
    "Cameroun", "Pologne", "Equateur", "Mauritanie", "Slovaquie", "Soudan",
    "Tunisie", "Malaisie"
  ),
  iso_code = c(
    "EU", "EU", "EU", "EU", "EU", "EU", "EU",
    "RUS", "RUS", "RUS", "RUS",
    "SRB", "SRB", "SRB", "SRB", "SRB",
    "CZE",
    "DEU", "DEU", "DEU",
    "ANT", "YEM", "YEM", "YEM", "YEM", "YEM", "YEM",
    "VNM", "VNM",
    "TZA", "MYS",
    "XKX", "ESH",
    "COK", "NIU", "FSM", "FSM", "FSM", "DNK", "MAF", "MAF", "FRA", "VGB",
    "ROU", "DNK", "AUS", "BEL", "ZAF", "ESP", "CHN", "AUT", "COL", "NLD",
    "ITA", "EST", "GBR", "BGR", "TUR", "USA", "JPN", "MNG", "SAU", "LVA",
    "JAM", "KHM", "FJI", "ISL", "HRV", "LTU", "KWT", "PLW", "SLB", "TJK",
    "BRB", "CHE", "DMA", "COM", "MUS", "TCD", "ETH", "MLT", "ARE", "NAM",
    "MEX", "LCA", "IRL", "BTN", "LBY", "ALB", "SMR", "CPV", "CPV", "DEU",
    "TZA", "GRD", "SLB", "SGP", "SRB", "AND", "SOM", "LTU", "LBN", "ZMB", "GMB",
    "TUR", "TUR",
    "BLR", "MDA", "TJK", "KGZ", "ARM", "KAZ", "AZE",
    "RUS", "IND", "BOL", "CHL", "HUN", "SYR", "CYP", "CMR", "POL", "ECU",
    "MRT", "SVK", "SDN", "TUN", "MYS"
  )
)

# ============================================
# STEP 4: FILTER OUT EXCLUDED ENTITIES (IEA)
# ============================================

n_iea_before <- nrow(iea_data)

iea_data <- iea_data %>%
  mutate(
    involves_excluded_entity = country1 %in% iea_entities_exclude | 
      country2 %in% iea_entities_exclude
  )

iea_exclude_summary <- iea_data %>%
  count(involves_excluded_entity) %>%
  mutate(pct = n / sum(n) * 100)

cat("\nIEA: Rows involving excluded entities:\n")
print(iea_exclude_summary)

if (any(iea_data$involves_excluded_entity)) {
  iea_entity_freq <- iea_data %>%
    filter(involves_excluded_entity) %>%
    pivot_longer(cols = c(country1, country2), values_to = "entity") %>%
    filter(entity %in% iea_entities_exclude) %>%
    count(entity, sort = TRUE)
  
  cat("\nTop excluded entities in IEA:\n")
  print(head(iea_entity_freq, 10))
}

iea_data_clean <- iea_data %>%
  filter(!involves_excluded_entity) %>%
  select(-involves_excluded_entity)

n_iea_after <- nrow(iea_data_clean)
cat(sprintf("\nIEA after filtering: %d rows (removed %d rows, %.2f%%)\n", 
            n_iea_after,
            n_iea_before - n_iea_after,
            (n_iea_before - n_iea_after) / n_iea_before * 100))

# ============================================
# STEP 5: ISO CONVERSION FOR IEA
# ============================================

iea_data_clean <- iea_data_clean %>%
  mutate(
    country1_iso = countrycode(country1, "country.name", "iso3c"),
    country2_iso = countrycode(country2, "country.name", "iso3c")
  )

iea_data_clean <- iea_data_clean %>%
  left_join(iea_custom_dict, by = c("country1" = "country_name")) %>%
  mutate(country1_iso = ifelse(is.na(country1_iso), iso_code, country1_iso)) %>%
  select(-iso_code) %>%
  left_join(iea_custom_dict, by = c("country2" = "country_name")) %>%
  mutate(country2_iso = ifelse(is.na(country2_iso), iso_code, country2_iso)) %>%
  select(-iso_code)

# ============================================
# FIX 1: Add "EU" to IEA custom dictionary
# ============================================
# (add this line to iea_custom_dict before it is used, or patch here)
iea_data_clean <- iea_data_clean %>%
  mutate(
    country2_iso = ifelse(country2 == "EU" & is.na(country2_iso), "EU", country2_iso)
  )

# ============================================
# FIX 2: Cyrillic fallback
# Covers: Belarus, Moldova, Tajikistan, Kyrgyzstan, Armenia, Kazakhstan,
#         Azerbaijan, Russian Federation
# Since country1 and country2 always refer to the same state in IEA data,
# use country1_iso as fallback when country2_iso failed to convert
# ============================================
iea_data_clean <- iea_data_clean %>%
  mutate(
    country2_iso = ifelse(is.na(country2_iso) & !is.na(country1_iso), 
                          country1_iso, 
                          country2_iso)
  )

# ============================================
# FIX 3: Add garbled encoding variants to exclusion
# Baden-Württemberg and French Saint Helena territory
# These are sub-national/territorial entries that should be excluded
# ============================================
iea_data_clean <- iea_data_clean %>%
  filter(
    !str_detect(country2, "Baden-W"),           # catches garbled Baden-Württemberg
    !str_detect(country2, "Sainte-H")           # catches garbled Saint Helena French name
  )

# ============================================
# STEP 6: VALIDATE SUCCESSOR STATE MAPPING
# ============================================

# FIX 5 (22 Oct 2026): one IEADB row (2014) lists "Bolivia" as official name
# but "Bolivarian Republic of Venezuela" as entered name. Checked by hand:
# the parties are Bolivia AND Venezuela, so this row is Venezuela's membership.
# Without the fix it was coded as a second Bolivia entry and Venezuela was lost.
iea_data_clean <- iea_data_clean %>%
  mutate(
    country1_iso = if_else(country1 == "Bolivia" &
                             country2 == "Bolivarian Republic of Venezuela",
                           "VEN", country1_iso)
  )

cat("\n--- VALIDATING SUCCESSOR STATE MAPPING ---\n")

iea_validation <- iea_data_clean %>%
  filter(!is.na(country1_iso) & !is.na(country2_iso)) %>%
  filter(country1_iso != country2_iso) %>%
  select(country1, country2, country1_iso, country2_iso, Year) %>%
  distinct() %>%
  arrange(Year)

if (nrow(iea_validation) > 0) {
  cat(sprintf("\n⚠️ WARNING: %d cases where official and entered names map to DIFFERENT successors:\n", 
              nrow(iea_validation)))
  print(iea_validation)
} else {
  cat("\n✓ All official/entered name pairs map to the same successor state\n")
}

iea_succession_summary <- iea_data_clean %>%
  filter(country1 != country2) %>%
  select(
    official = country1, 
    entered = country2, 
    successor_iso = country1_iso,
    Year
  ) %>%
  distinct() %>%
  count(entered, successor_iso, sort = TRUE)

if (nrow(iea_succession_summary) > 0) {
  cat("\nHistorical signatories mapped to successors:\n")
  print(head(iea_succession_summary, 15))
}

# ============================================
# STEP 7: VALIDATE IEA DATA
# ============================================

missing_iea <- iea_data_clean %>%
  filter(is.na(country1_iso) | is.na(country2_iso))

if (nrow(missing_iea) > 0) {
  cat(sprintf("\n⚠️ WARNING: %d IEA rows have NA after conversion\n", nrow(missing_iea)))
  problematic <- missing_iea %>%
    select(country1, country2, country1_iso, country2_iso) %>%
    distinct() %>%
    head(10)
  cat("\nProblematic conversions (sample):\n")
  print(problematic)
}

all_iea_entities <- unique(c(iea_data_clean$country1_iso, iea_data_clean$country2_iso))
all_iea_entities <- all_iea_entities[!is.na(all_iea_entities)]

iea_entity_types <- data.frame(entity = all_iea_entities) %>%
  mutate(
    entity_type = case_when(
      entity == "EU" ~ "Supranational (EU)",
      entity %in% c("CZE", "SRB", "RUS", "DEU", "YEM", "VNM") ~ "Successor State",
      entity %in% c("XKX", "ESH", "COK", "NIU", "FSM") ~ "Special Entity/Territory",
      TRUE ~ "Current State"
    )
  ) %>%
  count(entity_type)

cat("\nIEA entity types:\n")
print(iea_entity_types)

cat(sprintf("\n✓ IEA cleaning complete: %d rows, %d unique entities\n", 
            nrow(iea_data_clean), length(all_iea_entities)))

# ============================================
# STEP 8: CREATE IEA DYADIC DATASET
# ============================================

# FIX 2: a dyad becomes active only when BOTH countries are parties, i.e.
# from the LATER of the two countries' entry-into-force years.
# (Previously Year = Year_1 took one country's year only, and distinct()
# kept whichever copy of the pair came first, so many dyads started too early.)
# Assumes Year in the IEADB membership file is each country's own
# entry-into-force year.

# FIX 9 (27 Oct 2026): two IEADB parties are not separate entities at the date
# they are recorded. The Netherlands Antilles was dissolved in 2010 but appears
# from 2014, and French Guiana is part of France. Both are merged into the state
# they belong to. Where that state is already a party to the same agreement,
# the pair-building step below keeps one entry (no self-pairs, earliest year).
iea_data_clean <- iea_data_clean %>%
  mutate(country1_iso = recode(country1_iso, ANT = "NLD", GUF = "FRA"))
cat(sprintf("FIX 9: Netherlands Antilles -> NLD, French Guiana -> FRA (remaining ANT/GUF rows: %d)\n",
            sum(iea_data_clean$country1_iso %in% c("ANT", "GUF"))))

# One row per party per agreement
iea_parties <- iea_data_clean %>%
  filter(!is.na(country1_iso)) %>%
  transmute(IEA_agreement, iso = country1_iso, Year = as.integer(Year),
            End_Year = as.integer(End_Year)) %>%                     # FIX 10
  filter(!is.na(Year)) %>%
  distinct()

iea_dyadic <- iea_parties %>%
  inner_join(iea_parties, by = "IEA_agreement", suffix = c("_1", "_2"),
             relationship = "many-to-many") %>%
  filter(iso_1 < iso_2) %>%                       # each pair once, alphabetical, no self-pairs
  mutate(
    dyad_year     = pmax(Year_1, Year_2),         # both countries are parties
    dyad_year_old = pmin(Year_1, Year_2),         # earliest possible under old logic (diagnostic only)
    pair_end      = pmin(End_Year_1, End_Year_2, na.rm = TRUE)  # FIX 10: ends when the first of the two leaves
  ) %>%
  group_by(IEA_agreement, country1 = iso_1, country2 = iso_2) %>%
  summarise(
    Year     = min(dyad_year),                    # if a country has several entries (e.g. USSR/Russia), take the earliest valid one
    Year_old = min(dyad_year_old),
    End_Year = if (any(is.na(pair_end))) NA_integer_ else max(pair_end),  # FIX 10
    .groups  = "drop"
  )

# Diagnostic: how many agreement-dyads start later than under the old logic
n_shifted <- sum(iea_dyadic$Year > iea_dyadic$Year_old)
cat(sprintf("\nFIX 2: %d of %d agreement-dyads (%.1f%%) involve countries that joined in different years\n",
            n_shifted, nrow(iea_dyadic), 100 * n_shifted / nrow(iea_dyadic)))
cat("       (these now start when the LATER country joined)\n")

iea_dyadic <- iea_dyadic %>% select(-Year_old)

cat(sprintf("\nIEA dyadic dataset: %d rows\n", nrow(iea_dyadic)))

# ============================================
# STEP 9: FOOD-RELATED CODING (IEA)
# ============================================

food_keywords <- c("agriculture", "food", "fish", "fisheries", "pesticides", 
                   "fertilizer", "organic", "nutrition", "nutrients", "crop", 
                   "crops", "meat", "vegetables", "fruit", "fruits", "tuna")

iea_dyadic <- iea_dyadic %>%
  mutate(IsFoodRelated = str_detect(str_to_lower(IEA_agreement), 
                                    str_c(food_keywords, collapse = "|")))

iea_food_summary <- iea_dyadic %>%
  group_by(IsFoodRelated) %>%
  summarise(
    n_rows = n(),
    n_agreements = n_distinct(IEA_agreement),
    .groups = 'drop'
  ) %>%
  mutate(pct_rows = n_rows / sum(n_rows) * 100)

cat("\nIEA food-related summary:\n")
print(iea_food_summary)

# ============================================
# STEP 9b (v5, PHASE 2): CLIMATE-RELATED CODING (IEA) + REVIEW EXPORT
# ============================================
# Flags climate-related IEAs by keyword match on treaty titles and exports
# all food- and/or climate-related treaties to a CSV for manual review.
# Downstream steps are NOT changed yet: the panel is still built from
# food-related IEAs only. The climate network is added after the review.
#
# Keyword choices (whole-word matching on titles, case-insensitive).
# The network represents cooperation on the CLIMATE HAZARD in the
# transboundary climate risk framework (Carter et al. 2021): rapid- and
# slow-onset hazards, plus the climate regime, which covers adaptation.
# (decision 21 Oct 2026)
#  1. Climate regime: "climat*" (UNFCCC and other climate-titled treaties),
#     "kyoto" (catches amendments such as Doha whose titles lack "climate"),
#     "paris agreement" (its IEADB title does not contain "climate"),
#     "adaptation"
#  2. Rapid-onset hazards: drought, flood, storm, cyclone, hurricane, typhoon,
#     extreme weather, heat wave, wildfire, forest fire, (natural) disaster
#  3. Slow-onset events: sea level, acidification, glacier/glacial,
#     salinisation, desertification, land degradation
#     (slow-onset events as listed in the UNFCCC Cancun Adaptation Framework)
#  - EXCLUDED on purpose: "greenhouse", "global warming", "emissions",
#    "carbon" (mitigation-only, not the hazard; "carbon" also catches
#    "hydrocarbons"), "ozone" (not GHGs; consistent with the TREND coding),
#    geophysical hazards (earthquake, tsunami: not climate-related)
# ============================================

cat("\n========== CODING CLIMATE-RELATED IEAs ==========\n")

climate_pattern <- regex(
  paste0("\\b(",
    # 1. Climate regime
    "climat\\w*|kyoto|paris agreement|adaptation|",
    # 2. Rapid-onset hazards
    "droughts?|floods?|flooding|storms?|cyclones?|hurricanes?|typhoons?|",
    "extreme weather|heat ?waves?|wildfires?|forest fires?|(natural )?disasters?|",
    # 3. Slow-onset events
    # "ocean acidification" only: plain "acidification" matched the air-pollution
    # (acid rain) protocol under LRTAP (decision 21 Oct 2026)
    "sea[- ]level|ocean acidification|glaciers?|glacial|salini[sz]ation|",
    "desertification|land degradation",
  ")\\b"),
  ignore_case = TRUE
)

iea_dyadic <- iea_dyadic %>%
  mutate(
    IsClimateKeyword   = str_detect(IEA_agreement, climate_pattern)
  )

# --------------------------------------------
# Apply the manual review (iea_climate_decisions.csv, 21 Oct 2026)
# Review rules:
#  - removed: mitigation-only agreements (Kyoto Art. 6 / Joint Implementation,
#    Clean Development Mechanism, avoided deforestation, energy and climate
#    fund measures without adaptation)
#  - removed: nuclear/radiation-only disasters; false keyword matches
#  - kept: agreements mentioning climate adaptation; UNFCCC, Kyoto (incl. Doha
#    amendment) and Paris; agreements covering natural disasters, including
#    those that also cover technological disasters
# Titles are matched on a normalised key (lower case, letters and digits only)
# so differences in punctuation or encoding do not break the match.
# --------------------------------------------

make_key <- function(x) str_replace_all(str_to_lower(x), "[^a-z0-9]", "")

climate_decisions <- read_csv("iea_climate_decisions.csv", show_col_types = FALSE) %>%
  select(match_key, keep)

iea_dyadic <- iea_dyadic %>%
  mutate(match_key = make_key(IEA_agreement)) %>%
  left_join(climate_decisions, by = "match_key") %>%
  mutate(
    IsClimateRelated  = IsClimateKeyword & !is.na(keep) & keep == "Y",
    IsFoodClimateBoth = IsFoodRelated & IsClimateRelated
  )

# Check: keyword matches without a review decision (should be none)
unreviewed <- iea_dyadic %>%
  filter(IsClimateKeyword & is.na(keep)) %>%
  distinct(IEA_agreement)

if (nrow(unreviewed) > 0) {
  cat(sprintf("\n⚠️ WARNING: %d climate keyword matches have no review decision:\n", nrow(unreviewed)))
  print(unreviewed, n = Inf)
} else {
  cat("\n✓ All climate keyword matches have a review decision\n")
}

cat(sprintf("Climate IEAs after review: %d kept, %d removed\n",
            n_distinct(iea_dyadic$IEA_agreement[iea_dyadic$IsClimateKeyword & iea_dyadic$IsClimateRelated]),
            n_distinct(iea_dyadic$IEA_agreement[iea_dyadic$IsClimateKeyword & !iea_dyadic$IsClimateRelated])))

iea_dyadic <- iea_dyadic %>% select(-match_key, -keep)

# Treaty-level overview for manual review
universal_threshold <- 100   # treaties with at least this many parties flagged as near-universal
                             # (lowered from 150 on 22 Oct 2026 so the Doha Amendment,
                             # 148 parties, counts as near-universal like Kyoto)

iea_treaty_review <- iea_parties %>%
  group_by(IEA_agreement) %>%
  summarise(
    n_parties  = n_distinct(iso),
    first_year = min(Year),
    .groups = "drop"
  ) %>%
  mutate(
    is_food      = str_detect(str_to_lower(IEA_agreement),
                              str_c(food_keywords, collapse = "|")),
    is_climate   = str_detect(IEA_agreement, climate_pattern),
    is_universal = n_parties >= universal_threshold,
    # Rule A (decision 21 Oct 2026): the "without_regime" variant of the
    # climate network leaves out the UNFCCC family (UNFCCC, Kyoto, Paris,
    # and their amendments, e.g. Doha). Check this flag during the review.
    is_unfccc_family = str_detect(
      IEA_agreement,
      regex("framework convention on climate change|kyoto|paris agreement",
            ignore_case = TRUE)
    ),
    # Information only: protocols and amendments are kept as SEPARATE
    # agreements, following the IEADB (decision 21 Oct 2026). Edge weights
    # therefore count legal instruments shared (depth of cooperation).
    looks_like_protocol_or_amendment = str_detect(
      IEA_agreement, regex("protocol|amendment|adjustment|annex", ignore_case = TRUE)
    ),
    # TO FILL IN BY HAND:
    keep = NA_character_   # "Y" / "N" (false positives -> "N")
  ) %>%
  filter(is_food | is_climate) %>%
  arrange(desc(is_climate), desc(n_parties))

write_csv(iea_treaty_review, file.path(data_out, "iea_treaty_review.csv"))

cat(sprintf("Climate-related IEAs: %d | Food-related IEAs: %d | Both: %d\n",
            sum(iea_treaty_review$is_climate),
            sum(iea_treaty_review$is_food),
            sum(iea_treaty_review$is_food & iea_treaty_review$is_climate)))
cat(sprintf("Near-universal (>= %d parties) among climate IEAs: %d\n",
            universal_threshold,
            sum(iea_treaty_review$is_climate & iea_treaty_review$is_universal)))
cat(sprintf("Look like protocols/amendments: %d\n",
            sum(iea_treaty_review$looks_like_protocol_or_amendment)))
cat("✓ Exported iea_treaty_review.csv for manual review\n")

# ============================================
# PART 3: HANDLE EU DOUBLE COUNTING
# ============================================

cat("\n\n========== HANDLING EU DOUBLE COUNTING ==========\n")

# EU member states: all current members (as of 2024) plus the UK (member 1973-2020)
# FIX 4: GBR added
eu_members <- c("AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST",
                "FIN", "FRA", "DEU", "GRC", "HUN", "IRL", "ITA", "LVA",
                "LTU", "LUX", "MLT", "NLD", "POL", "PRT", "ROU", "SVK",
                "SVN", "ESP", "SWE", "GBR")

# EU accession years (founding members BEL, FRA, DEU, ITA, LUX, NLD need none)
# FIX 4: added DNK, IRL, GBR (1973), GRC (1981), ESP, PRT (1986)
eu_accession <- data.frame(
  country = c("DNK", "IRL", "GBR", "GRC", "ESP", "PRT",
              "AUT", "FIN", "SWE", "CZE", "EST", "CYP", "LVA", "LTU",
              "HUN", "MLT", "POL", "SVK", "SVN", "BGR", "ROU", "HRV"),
  accession_year = c(1973, 1973, 1973, 1981, 1986, 1986,
                     1995, 1995, 1995, 2004, 2004, 2004, 2004, 2004,
                     2004, 2004, 2004, 2004, 2004, 2007, 2007, 2013)
)

# FIX 4: EU exit years (UK left on 31 January 2020)
eu_exit <- data.frame(
  country   = c("GBR"),
  exit_year = c(2020)
)

# ============================================
# STRATEGY FOR PTAs: REMOVE INTRA-EU DYADS ONLY
# ============================================

cat("\n--- Processing PTAs (EU Primacy) ---\n")
cat("Approach: Remove intra-EU dyads from EU/EC agreements.\n")
cat("Member-third country dyads (e.g. AUT-GEO) are kept as-is,\n")
cat("reflecting that TREND encodes EU external agreements this way.\n")
cat("This asymmetry with IEAs is substantively meaningful:\n")
cat("- PTAs: EU has exclusive competence (but encoded at member level in TREND)\n")
cat("- IEAs: EU has shared competence (member states sign independently)\n\n")

# FIX 8 (22 Oct 2026): PTAs excluded because they have not entered into force.
# TREND dates agreements by signature/text, not by entry into force.
#  - EU-West Africa EPA (2014): not signed by all parties, never entered into force
#  - EU-Armenia 2013: association agreement never signed (Armenia withdrew in
#    2013); the later CEPA (signed 2017, in force 2021) is kept as
#    "867_Armenia EC_2018", dated by signature like all other PTAs
#  - Trans-Pacific Partnership (2016): never entered into force (US withdrew);
#    its successor CPTPP (in force 2018) is kept
#  - EU-EAC EPA (2016): signed only by Kenya and Rwanda, never entered into force
# Rule: PTAs that never entered into force are excluded; all others are dated
# by signature (TREND), whereas IEAs are dated by entry into force (IEADB).
# Add further agreements here if checked and found never to have entered into force.
trend_exclude_agreements <- c(
  "980_EC West African states_2014",
  "867_Armenia EC_2013",
  "899_Transpacific Partnership_2016",
  "977_EC EAC_2016"
)

# FIX 12 (27 Nov 2026): TREND also lists six multilateral GATT/WTO agreements
# (numbers 9000-9005: GATT 1947, Kennedy Protocols, Tokyo Codes, WTO Agreements
# 1994, Revised GPA 2012, Trade Facilitation Agreement 2014). They are not PTAs.
# "9003_WTO Agreements_1994" is coded as food-related (7,626 pairs), so the WTO
# was in the food-PTA network without near-universal agreements from 1994.
# All six are excluded; GATT/WTO membership enters only the full trade layer,
# from wto_gatt_members.csv (FIX 11).
trend_wto_agreements <- unique(trend_dyadic$Trade.Agreement[
  str_detect(trend_dyadic$Trade.Agreement, "^900[0-5]_")])
cat(sprintf("FIX 12: excluded %d multilateral GATT/WTO agreements: %s\n",
            length(trend_wto_agreements), paste(trend_wto_agreements, collapse = "; ")))

trend_dyadic_clean <- trend_dyadic %>%
  filter(pta_selection == "all" | IsFoodRelated == TRUE,   # food PTAs, or all PTAs (robustness)
         Trade.Agreement != "No Agreement",
         !is.na(Trade.Agreement),
         !Trade.Agreement %in% trend_exclude_agreements,
         !Trade.Agreement %in% trend_wto_agreements)       # FIX 12

cat(sprintf("FIX 8: excluded %d PTA(s) not in force: %s\n",
            length(trend_exclude_agreements),
            paste(trend_exclude_agreements, collapse = "; ")))

# Add accession years for both countries
trend_dyadic_clean <- trend_dyadic_clean %>%
  left_join(eu_accession, by = c("country1" = "country")) %>%
  rename(accession_year1 = accession_year) %>%
  left_join(eu_accession, by = c("country2" = "country")) %>%
  rename(accession_year2 = accession_year) %>%
  mutate(Year = as.integer(Year))

# Identify agreements where both EU entity and members appear
trend_agreements_with_eu <- trend_dyadic_clean %>%
  pivot_longer(cols = c(country1, country2), values_to = "country") %>%
  group_by(Trade.Agreement) %>%
  summarise(
    has_eu      = any(country == "EU"),
    has_members = any(country %in% eu_members),
    .groups = "drop"
  ) %>%
  filter(has_eu & has_members) %>%
  pull(Trade.Agreement)

cat(sprintf("PTAs with both EU entity and member states: %d\n",
            length(trend_agreements_with_eu)))

# FIX 6 (22 Oct 2026): EU EXTERNAL agreements identified by name, not only by
# an "EU" party. TREND encodes most EU external agreements at member-state
# level WITHOUT an "EU" party, and also records all pairs AMONG the member
# states (e.g. 867_Armenia EC_2013: 406 pairs = 28 with Armenia + 378 intra-EU).
# The previous rule only fired when "EU" was a party, so it removed nothing.
# EU external agreement = name contains "EC" or "EU" as a separate word
# (space or underscore around it) AND at least one party outside the EU.
# Intra-EU pairs in these agreements are removed (Methods 4.3); intra-EU pairs
# in the EU's own internal treaties (no outside party) are kept.
trend_eu_external <- trend_dyadic_clean %>%
  filter(str_detect(Trade.Agreement, "(^|[ _])(EC|EU)([ _]|$)")) %>%
  pivot_longer(cols = c(country1, country2), values_to = "country") %>%
  group_by(Trade.Agreement) %>%
  summarise(has_outside_party = any(!country %in% c(eu_members, "EU")),
            .groups = "drop") %>%
  filter(has_outside_party) %>%
  pull(Trade.Agreement)

# FIX 7 (22 Oct 2026): the 1972 enlargement treaty (accession of DNK, IRL, GBR)
# is an internal EU treaty, not an external agreement. It is caught by the rule
# above only because Norway (which did not join) is also a party. Excluded so
# that its pairs among the founding members are kept, like other internal treaties.
trend_eu_external <- setdiff(trend_eu_external,
                             "293+1_EC (9) Enlargement Conditions_1972")

trend_agreements_with_eu <- union(trend_agreements_with_eu, trend_eu_external)

cat(sprintf("FIX 6: EU external agreements identified by name: %d (total incl. EU-party rule: %d)\n",
            length(trend_eu_external), length(trend_agreements_with_eu)))

# Flag and remove intra-EU dyads, except pre-accession
trend_dyadic_clean <- trend_dyadic_clean %>%
  mutate(
    is_pre_accession = (
      (country1 %in% eu_accession$country & Year < accession_year1) |
        (country2 %in% eu_accession$country & Year < accession_year2)
    ),
    is_pre_accession = replace_na(is_pre_accession, FALSE),

    # FIX 4: dyads dated after a member's exit are not intra-EU
    is_post_exit = (
      (country1 %in% eu_exit$country &
         Year >= eu_exit$exit_year[match(country1, eu_exit$country)]) |
        (country2 %in% eu_exit$country &
           Year >= eu_exit$exit_year[match(country2, eu_exit$country)])
    ),
    is_post_exit = replace_na(is_post_exit, FALSE),

    remove_intra_eu = (
      Trade.Agreement %in% trend_agreements_with_eu &
        country1 %in% eu_members &
        country2 %in% eu_members &
        !(country1 == "EU" | country2 == "EU") &
        !is_pre_accession &
        !is_post_exit
    )
  )

removal_summary <- trend_dyadic_clean %>%
  count(remove_intra_eu) %>%
  mutate(pct = n / sum(n) * 100)

cat("\nPTA intra-EU dyads flagged for removal:\n")
print(removal_summary)

trend_dyadic_final <- trend_dyadic_clean %>%
  filter(!remove_intra_eu) %>%
  select(Trade.Agreement, country1, country2, Year, IsFoodRelated) %>%
  rename(IsFoodRelated_trend = IsFoodRelated)

cat(sprintf("\nPTAs after EU primacy filter: %d rows\n", nrow(trend_dyadic_final)))

# ============================================
# STRATEGY FOR IEAs: KEEP BOTH (SHARED COMPETENCE)
# ============================================

cat("\n--- Processing IEAs (Keep Both - Shared Competence) ---\n")

# PHASE 2: keep food-related OR climate-related IEAs (climate = after review),
# and flag near-universal treaties (>= universal_threshold parties) for the
# "without_universal" climate variant (rule B, decision 22 Oct 2026; replaces
# the earlier "without_regime" variant, which was dominated by the UNCCD).
# Among climate IEAs this removes UNFCCC, Kyoto, Paris and the UNCCD.
universal_treaties <- iea_parties %>%
  group_by(IEA_agreement) %>%
  summarise(n_parties = n_distinct(iso), .groups = "drop") %>%
  filter(n_parties >= universal_threshold) %>%
  pull(IEA_agreement)

iea_dyadic_clean <- iea_dyadic %>%
  filter(IsFoodRelated == TRUE | IsClimateRelated == TRUE,
         IEA_agreement != "No Agreement",
         !is.na(IEA_agreement)) %>%
  mutate(is_universal = IEA_agreement %in% universal_treaties)

cat("Near-universal CLIMATE IEAs (left out of the 'nonuniversal' layer):\n")
print(unique(iea_dyadic_clean$IEA_agreement[iea_dyadic_clean$IsClimateRelated &
                                              iea_dyadic_clean$is_universal]))
cat("Near-universal FOOD IEAs (left out of the 'nonuniversal' layer):\n")
print(unique(iea_dyadic_clean$IEA_agreement[iea_dyadic_clean$IsFoodRelated &
                                              iea_dyadic_clean$is_universal]))

iea_agreements_with_both <- iea_dyadic_clean %>%
  pivot_longer(cols = c(country1, country2), values_to = "country") %>%
  group_by(IEA_agreement) %>%
  summarise(
    has_eu      = any(country == "EU"),
    has_members = any(country %in% eu_members),
    .groups = "drop"
  ) %>%
  filter(has_eu & has_members) %>%
  pull(IEA_agreement)

cat(sprintf("IEAs with both EU and member states: %d\n", 
            length(iea_agreements_with_both)))

iea_dyadic_final <- iea_dyadic_clean %>%
  mutate(
    eu_and_members_present = IEA_agreement %in% iea_agreements_with_both
  ) %>%
  select(IEA_agreement, country1, country2, Year, End_Year,   # FIX 10
         IsFoodRelated, IsClimateRelated, is_universal,
         eu_and_members_present)

cat(sprintf("IEAs retained (no filtering): %d rows\n", nrow(iea_dyadic_final)))
cat(sprintf("Of which %d rows are in agreements with both EU and members\n",
            sum(iea_dyadic_final$eu_and_members_present)))

cat("\n--- EU Treatment Summary ---\n")
cat("PTAs: Removed intra-EU member dyads where EU entity is present\n")
cat("      Member-third country dyads retained (TREND data structure)\n")
cat("IEAs: Kept both EU and member state dyads (shared competence)\n")
cat("Note: Asymmetry between networks is substantively meaningful\n")
cat("      and should be discussed in the paper\n")

cat("\n✓ EU double counting addressed\n")

# ============================================
# PART 4: CREATE PANEL DATASET
# ============================================

cat("\n\n========== CREATING PANEL DATASET ==========\n")

trend_dyadic_final <- trend_dyadic_final %>% mutate(Year = as.integer(Year))
iea_dyadic_final   <- iea_dyadic_final   %>% mutate(Year = as.integer(Year))

cat("Approach:\n")
cat("- Standardize dyad direction (alphabetical ordering)\n")
cat("- Extend each agreement-dyad from first appearance to 2022 (IEAs: until a party leaves or the agreement ends)\n")
cat("- Collapse to one row per dyad-year with agreement counts as weights\n\n")

# ============================================
# DYAD STANDARDIZATION AND TIME EXTENSION
# ============================================

cat("--- Standardizing dyad direction and extending over time ---\n")

# PTAs
pta_extended <- trend_dyadic_final %>%
  # FIX 1: compute both from the ORIGINAL columns via temporaries.
  # (Previously country2 = pmax(country1, country2) saw the already-updated
  # country1, turning every reverse-ordered pair into a self-loop.)
  mutate(
    c1 = pmin(country1, country2),
    c2 = pmax(country1, country2)
  ) %>%
  select(-country1, -country2) %>%
  rename(country1 = c1, country2 = c2) %>%
  group_by(country1, country2, Trade.Agreement) %>%
  summarise(First_Year = min(Year), .groups = "drop") %>%
  tidyr::crossing(Year = 1947:2022) %>%
  filter(Year >= First_Year) %>%
  mutate(IsFoodRelated_trend = TRUE)

cat(sprintf("PTA extended: %d rows\n", nrow(pta_extended)))

# IEAs
iea_extended <- iea_dyadic_final %>%
  select(-eu_and_members_present) %>%
  # FIX 1: same fix as for PTAs
  mutate(
    c1 = pmin(country1, country2),
    c2 = pmax(country1, country2)
  ) %>%
  select(-country1, -country2) %>%
  rename(country1 = c1, country2 = c2) %>%
  group_by(country1, country2, IEA_agreement) %>%
  summarise(
    First_Year = min(Year),
    End_Year   = if (any(is.na(End_Year))) NA_integer_ else max(End_Year),  # FIX 10
    # PHASE 2: carry agreement type through the time extension
    is_food    = any(IsFoodRelated),
    is_climate = any(IsClimateRelated),
    is_univ    = any(is_universal),
    .groups = "drop"
  ) %>%
  tidyr::crossing(Year = 1947:2022) %>%
  filter(Year >= First_Year,
         is.na(End_Year) | Year <= End_Year)     # FIX 10: inactive after a party leaves or the agreement ends

cat(sprintf("IEA extended: %d rows\n", nrow(iea_extended)))

# ============================================
# COLLAPSE TO ONE ROW PER DYAD-YEAR WITH WEIGHTS
# ============================================

cat("\n--- Collapsing to one row per dyad-year ---\n")

# PTAs: count distinct agreements per dyad-year as weight
pta_collapsed <- pta_extended %>%
  group_by(country1, country2, Year) %>%
  summarise(
    IsFoodRelated_trend = TRUE,
    n_pta_agreements    = n_distinct(Trade.Agreement),
    Trade.Agreement     = first(Trade.Agreement),
    .groups = "drop"
  )

# IEAs: count distinct agreements per dyad-year as weight, separately for
# PHASE 2 networks:
#  - n_iea_agreements                  : food-related IEAs (name unchanged, so
#                                        existing scripts keep working)
#  - n_iea_food_nouniversal_agreements    : food IEAs WITHOUT near-universal treaties
#  - n_iea_climate_agreements             : climate IEAs, all (incl. near-universal)
#  - n_iea_climate_nouniversal_agreements : climate IEAs WITHOUT near-universal
#                                           treaties (UNFCCC, Kyoto + Doha, Paris, UNCCD)
# The SAME near-universal rule is applied to both IEA networks (decision 22 Oct 2026):
# "nonuniversal" layer = main divergence analysis (RQ2); full layer = RQ1 and supplement.
# NA (not 0) when a dyad-year has no agreement of that type, as before.
iea_collapsed <- iea_extended %>%
  group_by(country1, country2, Year) %>%
  summarise(
    n_iea_agreements                     = n_distinct(IEA_agreement[is_food]),
    n_iea_food_nouniversal_agreements    = n_distinct(IEA_agreement[is_food & !is_univ]),
    n_iea_climate_agreements             = n_distinct(IEA_agreement[is_climate]),
    n_iea_climate_nouniversal_agreements = n_distinct(IEA_agreement[is_climate & !is_univ]),
    IEA_agreement                        = first(IEA_agreement[is_food]),   # food, as before
    .groups = "drop"
  ) %>%
  mutate(
    across(c(n_iea_agreements, n_iea_food_nouniversal_agreements,
             n_iea_climate_agreements, n_iea_climate_nouniversal_agreements),
           ~ na_if(.x, 0L)),
    IsFoodRelated_iea        = !is.na(n_iea_agreements),
    IsFoodNoUniversal_iea    = !is.na(n_iea_food_nouniversal_agreements),
    IsClimateRelated_iea     = !is.na(n_iea_climate_agreements),
    IsClimateNoUniversal_iea = !is.na(n_iea_climate_nouniversal_agreements)
  )

cat(sprintf("PTA collapsed: %d rows\n", nrow(pta_collapsed)))
cat(sprintf("IEA collapsed: %d rows\n", nrow(iea_collapsed)))

# ============================================
# MERGE
# ============================================

panel_data <- pta_collapsed %>%
  full_join(iea_collapsed, by = c("country1", "country2", "Year"))

cat(sprintf("\nPanel dataset: %d rows\n", nrow(panel_data)))

# ============================================
# FIX 11 (20 Nov 2026): GATT/WTO AS THE NEAR-UNIVERSAL TRADE AGREEMENT
# ============================================
# TREND covers preferential trade agreements only. The multilateral trade
# agreement -- the GATT 1947 (1948-1994) and the WTO (from 1995) -- is the trade
# counterpart of the near-universal IEAs (UNFCCC, FAO Constitution, ...). It is
# added as ONE near-universal agreement to a FULL trade layer:
#   n_trade_full_agreements = food PTAs shared + 1 if both are GATT/WTO members
#   IsTradeFull             = pair tied in the full trade layer
# The PTA-only columns (n_pta_agreements, IsFoodRelated_trend) are unchanged and
# form the trade network WITHOUT near-universal agreements (main analysis).
#
# Membership (wto_gatt_members.csv, built by GFG_wto_merge.R from the WTO's
# lists of members and of GATT contracting parties; observers excluded):
#   GATT: from gatt_year up to 1994 (the GATT 1947 was replaced by the WTO);
#   WTO : from wto_year.
# A pair is tied in a year when both states are members that year (from the
# later of the two joining years, as for IEAs).
# EU: as for PTAs, pairs between two EU member states are removed (trade is an
# exclusive EU competence; the EU is a WTO member in its own right). Pairs with
# non-EU members and the EU's own pairs are kept. Set FALSE to keep them.
wto_remove_intra_eu <- TRUE

wto_members <- read_csv("wto_gatt_members.csv", show_col_types = FALSE) %>%
  select(iso3c, gatt_year, wto_year)

wto_member_years <- wto_members %>%
  tidyr::crossing(Year = 1947:2022) %>%
  filter((!is.na(gatt_year) & Year >= gatt_year & Year <= 1994) |
         (!is.na(wto_year)  & Year >= wto_year)) %>%
  select(iso3c, Year)

wto_pairs <- wto_member_years %>%
  inner_join(wto_member_years, by = "Year", suffix = c("_1", "_2"),
             relationship = "many-to-many") %>%
  filter(iso3c_1 < iso3c_2) %>%                    # each pair once, alphabetical, as in the panel
  transmute(country1 = iso3c_1, country2 = iso3c_2, Year = as.integer(Year))

# EU membership by year (founding members from 1958; UK until 2019)
eu_years <- tibble(iso = eu_members) %>%
  left_join(eu_accession, by = c("iso" = "country")) %>%
  left_join(eu_exit, by = c("iso" = "country")) %>%
  mutate(join  = coalesce(as.numeric(accession_year), 1958),
         leave = coalesce(as.numeric(exit_year), Inf))
in_eu <- function(iso, yr) {
  i <- match(iso, eu_years$iso)
  !is.na(i) & yr >= eu_years$join[i] & yr < eu_years$leave[i]
}

wto_pairs <- wto_pairs %>% mutate(intra_eu = in_eu(country1, Year) & in_eu(country2, Year))
cat(sprintf("\nFIX 11: GATT/WTO pair-years: %d (of which intra-EU: %d, %s)\n",
            nrow(wto_pairs), sum(wto_pairs$intra_eu),
            if (wto_remove_intra_eu) "removed" else "kept"))
if (wto_remove_intra_eu) wto_pairs <- wto_pairs %>% filter(!intra_eu)

panel_data <- panel_data %>%
  full_join(wto_pairs %>% transmute(country1, country2, Year, n_wto = 1L),
            by = c("country1", "country2", "Year")) %>%
  mutate(
    n_trade_full_agreements = na_if(coalesce(as.integer(n_pta_agreements), 0L) +
                                    coalesce(n_wto, 0L), 0L),
    IsTradeFull = !is.na(n_trade_full_agreements)
  ) %>%
  select(-n_wto)

cat(sprintf("FIX 11: GATT/WTO members in 2022: %d | panel with GATT/WTO pairs: %d rows\n",
            n_distinct(wto_member_years$iso3c[wto_member_years$Year == 2022]), nrow(panel_data)))

# ============================================
# VALIDATION
# ============================================

cat("\n--- Validation ---\n")

# Check for duplicate dyad-years
n_dupes <- panel_data %>%
  count(country1, country2, Year) %>%
  filter(n > 1) %>%
  nrow()

if (n_dupes > 0) {
  cat(sprintf("⚠️  WARNING: %d duplicate dyad-years found\n", n_dupes))
} else {
  cat("✓ No duplicate dyad-years\n")
}

# Check dyad direction
n_reversed <- panel_data %>%
  filter(country1 > country2) %>%
  nrow()

if (n_reversed > 0) {
  cat(sprintf("⚠️  WARNING: %d dyads with non-alphabetical ordering\n", n_reversed))
} else {
  cat("✓ All dyads correctly ordered alphabetically\n")
}

# FIX 1 check: self-loops (country paired with itself) -- should be 0
n_selfloops <- panel_data %>%
  filter(country1 == country2) %>%
  nrow()

if (n_selfloops > 0) {
  cat(sprintf("⚠️  WARNING: %d self-loop dyad-years (country1 == country2)\n", n_selfloops))
} else {
  cat("✓ No self-loops\n")
}

# Weight distribution
cat("\nPTA agreement weight distribution:\n")
print(table(panel_data$n_pta_agreements, useNA = "always"))

cat("\nIEA (food) agreement weight distribution:\n")
print(table(panel_data$n_iea_agreements, useNA = "always"))

cat("\nIEA climate (all) agreement weight distribution:\n")
print(table(panel_data$n_iea_climate_agreements, useNA = "always"))

cat("\nIEA food (without near-universal treaties) agreement weight distribution:\n")
print(table(panel_data$n_iea_food_nouniversal_agreements, useNA = "always"))

cat("\nIEA climate (without near-universal treaties) agreement weight distribution:\n")
print(table(panel_data$n_iea_climate_nouniversal_agreements, useNA = "always"))

# Year coverage
cat(sprintf("\nYear range: %d to %d\n", min(panel_data$Year), max(panel_data$Year)))
cat(sprintf("Unique dyads: %d\n", 
            n_distinct(paste(panel_data$country1, panel_data$country2))))

# Pattern check 2003-2007
validation <- panel_data %>%
  filter(Year >= 2003 & Year <= 2007) %>%
  group_by(Year) %>%
  summarise(
    PTA_dyads      = n_distinct(paste(country1, country2)[!is.na(Trade.Agreement)]),
    PTA_agreements = sum(n_pta_agreements, na.rm = TRUE),
    IEA_dyads      = n_distinct(paste(country1, country2)[!is.na(IEA_agreement)]),
    IEA_agreements = sum(n_iea_agreements, na.rm = TRUE),
    CLIM_dyads     = sum(IsClimateRelated_iea  %in% TRUE),
    FOOD_nouniv_dyads = sum(IsFoodNoUniversal_iea    %in% TRUE),
    CLIM_nouniv_dyads = sum(IsClimateNoUniversal_iea %in% TRUE),
    .groups = "drop"
  )

cat("\nPattern 2003-2007 (should be smooth/cumulative):\n")
print(validation, width = Inf)

cat("\n✓ Panel dataset creation complete!\n")
cat("\n========== PROCESSING COMPLETE ==========\n")

# ============================================
# AGREEMENT MEMBERSHIP PER STATE (for the supplementary tables, 11 Dec 2026)
# ============================================
# One row per agreement and state, after all filters above (FIX 1-12, EU rule):
# the first year the state is tied to another party through that agreement and,
# for IEAs, the last year (NA = still a party in 2022). Read by
# GFG_supp_membership.R. Written only under the main settings, so the
# robustness runs do not overwrite it.
if (iea_end_membership && pta_selection == "food") {
  state_rows <- function(d) {
    bind_rows(d %>% rename(iso = country1) %>% select(-country2),
              d %>% rename(iso = country2) %>% select(-country1))
  }
  membership_pta <- trend_dyadic_final %>%
    transmute(agreement = Trade.Agreement, country1, country2, Year = as.integer(Year)) %>%
    state_rows() %>%
    group_by(agreement, iso) %>%
    summarise(first_year = min(Year), .groups = "drop") %>%
    mutate(network = "Food PTAs", near_universal = FALSE, last_year = NA_integer_)

  membership_iea <- iea_dyadic_final %>%
    transmute(agreement = IEA_agreement, country1, country2, Year = as.integer(Year),
              End_Year, IsFoodRelated, IsClimateRelated, is_universal) %>%
    state_rows() %>%
    group_by(agreement, iso) %>%
    summarise(first_year = min(Year),
              last_year  = if (any(is.na(End_Year))) NA_integer_ else as.integer(max(End_Year)),
              is_food = any(IsFoodRelated), is_climate = any(IsClimateRelated),
              near_universal = any(is_universal), .groups = "drop") %>%
    filter(is_food | is_climate) %>%
    mutate(network = if_else(is_food, "Food-production IEAs", "Climate-hazard IEAs")) %>%
    select(-is_food, -is_climate)

  agreement_membership <- bind_rows(membership_pta, membership_iea) %>%
    filter(first_year <= 2022) %>%
    select(network, agreement, near_universal, iso, first_year, last_year) %>%
    arrange(network, agreement, iso)
  write_csv(agreement_membership, file.path(data_out, "agreement_membership.csv"))
  cat(sprintf("\nSaved agreement_membership.csv: %d agreement-state rows, %d agreements\n",
              nrow(agreement_membership), n_distinct(agreement_membership$agreement)))
}
