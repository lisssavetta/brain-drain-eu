# =====================================================================
# 01_download.R
# Stiahnutie dát z Eurostat API a spojenie do jednej tabuľky (master)
# Téma: Únik mozgov – prečo ľudia odchádzajú pracovať do zahraničia?
#
# Výstup (priečinok data/):
#   data/<dataset>_filtered.csv   - vyfiltrované tabuľky zo zdroja
#   data/master.csv               - spojená tabuľka (1 riadok = krajina + rok)
#   data/download_date.txt        - dátum stiahnutia
#
# POZOR: skript je napísaný podľa dokumentácie Eurostatu a NEBOL
# spustený na skutočných dátach. Názvy dimenzií a ich hodnoty (sekcia 0)
# si overte podľa výpisu, ktorý skript vytlačí po stiahnutí.
#
# Jednorazová inštalácia balíkov (v konzole, nie v tomto skripte):
#   install.packages(c("eurostat", "dplyr", "tidyr", "readr"))
# =====================================================================

library(eurostat)
library(dplyr)
library(tidyr)
library(readr)

# ---------------------------------------------------------------------
# 0. NASTAVENIA (tu meníte filtre, ak výpis ukáže iné hodnoty)
# ---------------------------------------------------------------------
DATA_DIR <- "data"                      # priečinok pre výstupy
YEARS    <- 2010:2024                   # sledované obdobie

AGEDEF_EMI <- "COMPLET"                 # migr_emi2: definícia veku
AGES_EMI   <- paste0("Y", 20:34)        # migr_emi2: veky 20-34 (15 hodnôt)
UNEMP_AGE  <- "Y15-24"                  # une_rt_a: nezamestnanosť mladých
UNEMP_UNIT <- "PC_ACT"                  # une_rt_a: % aktívneho obyvateľstva
TAX_ECASE  <- "P1_NCH_AW100"            # earn_nt_taxrate: slobodný, bez detí, priemerná mzda
GDP_ITEM   <- "B1GQ"                    # nama_10_gdp: HDP
GDP_UNIT   <- "CLV15_MEUR"              # nama_10_gdp: bežné ceny, EUR na obyvateľa
AGE_ABROAD <- "Y15-64"                  # lfst_lmbpcited: veková skupina
DEST_GEO   <- "EU27_2020"                      # lfst_lmbpcited: cieľová oblasť; NULL = ak je len jedna

dir.create(DATA_DIR, showWarnings = FALSE)

# ---------------------------------------------------------------------
# 1. POMOCNÉ FUNKCIE
# ---------------------------------------------------------------------

# Zjednotí stĺpec s časom (nové verzie balíka: TIME_PERIOD, staré: time)
# a vytvorí číselný stĺpec year
std_time <- function(df) {
  if ("TIME_PERIOD" %in% names(df)) df <- rename(df, time = TIME_PERIOD)
  df$year <- if (inherits(df$time, "Date")) {
    as.integer(format(df$time, "%Y"))
  } else {
    as.integer(df$time)
  }
  df
}

# Stiahne dataset cez API a zjednotí čas; filters znižujú objem dát
dl <- function(id, filters = NULL) {
  message("Sťahujem: ", id)
  df <- if (is.null(filters)) {
    get_eurostat(id, time_format = "num", cache = TRUE)
  } else {
    get_eurostat(id, time_format = "num", cache = TRUE, filters = filters)
  }
  std_time(df)
}

# Vypíše dimenzie tabuľky a ich hodnoty (prvých 12), aby bolo vidieť, čo filtrovať
show_dims <- function(df, id = "") {
  cat("\n---", id, "---  riadkov:", nrow(df), "\n")
  skip <- c("geo", "time", "year", "values", "TIME_PERIOD")
  for (col in setdiff(names(df), skip)) {
    vals <- unique(df[[col]])
    cat(sprintf("  %-10s (%d): %s\n", col, length(vals),
                paste(head(vals, 12), collapse = ", ")))
  }
}

# Filter s kontrolou: ak nevráti nič, vypíše dostupné hodnoty a zastaví skript
safe_filter <- function(df, id, ...) {
  out <- filter(df, ...)
  if (nrow(out) == 0) {
    cat("\n!!! Filter pre", id, "nevrátil žiadne riadky. Dostupné hodnoty:\n")
    show_dims(df, id)
    stop("Uprav filter v sekcii 0 (NASTAVENIA) pre dataset ", id, call. = FALSE)
  }
  out
}

# Kontrola, že v tabuľke je jeden riadok na krajinu a rok (inak by sa riadky pri spájaní duplikovali)
assert_unique <- function(df, id) {
  dup <- count(df, geo, year) %>% filter(n > 1)
  if (nrow(dup) > 0) {
    show_dims(df, id)
    stop("Dataset ", id, " má viac riadkov na krajinu a rok. ",
         "Zúž filter (pozri výpis dimenzií vyššie).", call. = FALSE)
  }
  df
}

# Ponechá len krajiny (2-písmenové kódy), nie agregáty ako EU27_2020 alebo EA20
only_countries <- function(df) filter(df, nchar(geo) == 2)

# ---------------------------------------------------------------------
# 2. SŤAHOVANIE A ČISTENIE JEDNOTLIVÝCH DATASETOV
# ---------------------------------------------------------------------

# --- 2.1 migr_emi2: emigrácia podľa veku (záv. premenná) -------------
emi_raw <- dl("migr_emi2")
show_dims(emi_raw, "migr_emi2")

emi_young <- emi_raw %>%
  safe_filter("migr_emi2", agedef == AGEDEF_EMI, sex == "T", age %in% AGES_EMI) %>%
  only_countries() %>%
  filter(!is.na(values)) %>%
  group_by(geo, year) %>%
  summarise(n_ages = n_distinct(age),            # koľko vekov máme k dispozícii
            emigrants_20_34 = sum(values),       # súčet emigrantov vo veku 20-34
            .groups = "drop") %>%
  filter(n_ages == length(AGES_EMI)) %>%         # len ak sú všetkých 15 vekov
  select(-n_ages)

# --- 2.2 demo_gind: priemerná populácia (menovateľ) -------------------
pop_raw <- dl("demo_gind")
show_dims(pop_raw, "demo_gind")

pop <- pop_raw %>%
  safe_filter("demo_gind", indic_de == "AVG") %>%   # AVG = priemerná populácia
  only_countries() %>%
  select(geo, year, pop = values) %>%
  assert_unique("demo_gind")

# --- 2.3 earn_nt_netft: čistá mzda (v PPS) ----------------------------
wage_raw <- dl("earn_nt_netft")
show_dims(wage_raw, "earn_nt_netft")

# jednotku PPS hľadáme v stĺpci unit alebo currency (podľa verzie tabuľky)
unit_cols <- intersect(c("unit", "currency"), names(wage_raw))
wage_f <- wage_raw %>%
  safe_filter("earn_nt_netft", if_any(all_of(unit_cols), ~ .x == "PPS"))
# ak je k dispozícii viac štatistík, vyhodíme 3-ročné priemery (AVG)
if ("statinfo" %in% names(wage_f) && n_distinct(wage_f$statinfo) > 1) {
  wage_f <- filter(wage_f, !grepl("AVG", statinfo))
}
wage <- wage_f %>%
  only_countries() %>%
  select(geo, year, wage_pps = values) %>%
  assert_unique("earn_nt_netft")

# --- 2.4 une_rt_a: nezamestnanosť mladých -----------------------------
une_raw <- dl("une_rt_a")
show_dims(une_raw, "une_rt_a")

unemp <- une_raw %>%
  safe_filter("une_rt_a", age == UNEMP_AGE, unit == UNEMP_UNIT, sex == "T") %>%
  only_countries() %>%
  select(geo, year, youth_unemp = values) %>%
  assert_unique("une_rt_a")

# --- 2.5 earn_nt_taxrate: zdanenie práce ------------------------------
tax_raw <- dl("earn_nt_taxrate")
show_dims(tax_raw, "earn_nt_taxrate")

tax <- tax_raw %>%
  safe_filter("earn_nt_taxrate", ecase == TAX_ECASE) %>%
  only_countries() %>%
  select(geo, year, tax_rate = values) %>%
  assert_unique("earn_nt_taxrate")

# --- 2.6 nama_10_gdp: HDP na obyvateľa (na rozdelenie na skupiny) -----
gdp_raw <- dl("nama_10_gdp")
show_dims(gdp_raw, "nama_10_gdp")

gdp <- gdp_raw %>%
  safe_filter("nama_10_gdp", na_item == GDP_ITEM, unit == GDP_UNIT) %>%
  only_countries() %>%
  select(geo, year, gdp_pc = values) %>%
  assert_unique("nama_10_gdp")

# --- 2.7 migr_pop1ctz: cudzinci v populácii (H2) ----------------------
# Dataset je veľký, preto filtrujeme už pri sťahovaní (API). Ak zlyhá,
# skript pokračuje bez premennej for_share (H2 sa potom musí upraviť).
foreign <- tryCatch({
  fr <- dl("migr_pop1ctz",
           filters = list(citizen = c("FOR", "TOTAL"), age = "TOTAL", sex = "T"))
  show_dims(fr, "migr_pop1ctz")
  fr %>%
    only_countries() %>%
    select(geo, year, citizen, values) %>%
    pivot_wider(names_from = citizen, values_from = values) %>%
    mutate(for_share = FOR / TOTAL * 100) %>%      # podiel cudzincov v %
    select(geo, year, for_share) %>%
    assert_unique("migr_pop1ctz")
}, error = function(e) {
  warning("migr_pop1ctz sa nepodarilo stiahnuť: ", conditionMessage(e),
          "\nPokračujem bez podielu cudzincov.", call. = FALSE)
  NULL
})

# --- 2.8 lfst_lmbpcited: vysokoškoláci žijúci v inej krajine EÚ/EFTA ---
abr_raw <- dl("lfst_lmbpcited")
show_dims(abr_raw, "lfst_lmbpcited")

if (!"citizen" %in% names(abr_raw)) {
  show_dims(abr_raw, "lfst_lmbpcited")
  stop("lfst_lmbpcited: chýba stĺpec 'citizen' (krajina pôvodu). Pozri výpis.", call. = FALSE)
}
abr_f <- safe_filter(abr_raw, "lfst_lmbpcited",
                     age == AGE_ABROAD, isced11 %in% c("TOTAL", "ED5-8"))
# geo = krajina bydliska (cieľ), citizen = krajina pôvodu; potrebujeme len jednu cieľovú oblasť

if (!is.null(DEST_GEO)) abr_f <- filter(abr_f, c_resid == DEST_GEO)

if (n_distinct(abr_f$geo) > 1) {
  cat("\nViac cieľových oblastí v lfst_lmbpcited:", paste(unique(abr_f$geo), collapse = ", "), "\n")
  stop("Nastav DEST_GEO v sekcii 0 na jednu z hodnôt vyššie.", call. = FALSE)
}
abroad <- abr_f %>%
  select(geo = citizen, year, isced11, values) %>%   # krajina pôvodu premenujeme na geo
  only_countries() %>%
  pivot_wider(names_from = isced11, values_from = values) %>%
  rename(tert_abroad_ths = `ED5-8`, total_abroad_ths = TOTAL) %>%
  mutate(brain_share = tert_abroad_ths / total_abroad_ths * 100) %>%   # % vysokoškolákov
  assert_unique("lfst_lmbpcited")

# ---------------------------------------------------------------------
# 3. ULOŽENIE VYFILTROVANÝCH TABULIEK (snapshot dát)
# ---------------------------------------------------------------------
tables <- list(migr_emi2 = emi_young, demo_gind = pop, earn_nt_netft = wage,
               une_rt_a = unemp, earn_nt_taxrate = tax, nama_10_gdp = gdp,
               lfst_lmbpcited = abroad)
if (!is.null(foreign)) tables$migr_pop1ctz <- foreign
for (nm in names(tables)) {
  write_csv(tables[[nm]], file.path(DATA_DIR, paste0(nm, "_filtered.csv")))
}
writeLines(as.character(Sys.Date()), file.path(DATA_DIR, "download_date.txt"))

# ---------------------------------------------------------------------
# 4. KONTROLA KĽÚČOV PRED SPOJENÍM (krajiny, ktoré nesedia)
# ---------------------------------------------------------------------
cat("\n=== Krajiny v emigrácii, ktoré chýbajú v ostatných tabuľkách ===\n")
for (nm in setdiff(names(tables), "migr_emi2")) {
  miss <- setdiff(unique(emi_young$geo), unique(tables[[nm]]$geo))
  cat(sprintf("  %-17s: %s\n", nm, if (length(miss)) paste(miss, collapse = ", ") else "-"))
}

# ---------------------------------------------------------------------
# 5. SPOJENIE DO JEDNEJ TABUĽKY (kľúč: geo + year)
# ---------------------------------------------------------------------
master <- emi_young %>%
  left_join(pop,    by = c("geo", "year")) %>%
  left_join(wage,   by = c("geo", "year")) %>%
  left_join(unemp,  by = c("geo", "year")) %>%
  left_join(tax,    by = c("geo", "year")) %>%
  left_join(gdp,    by = c("geo", "year")) %>%
  left_join(abroad, by = c("geo", "year"))
if (!is.null(foreign)) master <- left_join(master, foreign, by = c("geo", "year"))

master <- master %>%
  filter(year %in% YEARS) %>%
  mutate(emig_rate = emigrants_20_34 / pop * 1000,                     # emigranti 20-34 na 1000 obyvateľov
         brain_rate = tert_abroad_ths * 1e6 / pop)                     # vysokoškoláci v zahraničí na 1000 obyvateľov

# Skupiny krajín: medián priemerného HDP na obyvateľa za obdobie
country_gdp <- master %>%
  group_by(geo) %>%
  summarise(gdp_mean = mean(gdp_pc, na.rm = TRUE), .groups = "drop") %>%
  mutate(group = if_else(gdp_mean > median(gdp_mean, na.rm = TRUE),
                         "bohatšie", "chudobnejšie"))
master <- left_join(master, country_gdp, by = "geo")

write_csv(master, file.path(DATA_DIR, "master.csv"))

# ---------------------------------------------------------------------
# 6. DIAGNOSTIKA: koľko dát reálne máme
# ---------------------------------------------------------------------
cat("\n=== MASTER ===\n")
cat("Riadkov:", nrow(master), " | krajín:", n_distinct(master$geo),
    " | roky:", min(master$year), "-", max(master$year), "\n")

cat("\nPočet chýbajúcich hodnôt podľa premennej:\n")
print(colSums(is.na(master)))

model_vars <- intersect(c("emig_rate", "wage_pps", "youth_unemp", "tax_rate", "for_share"),
                        names(master))
complete <- master[complete.cases(master[, model_vars]), ]
cat("\nÚplných riadkov (", paste(model_vars, collapse = ", "), "): ", nrow(complete), "\n", sep = "")
cat("Podľa skupiny:\n")
print(count(complete, group))
cat("\nKrajín v skupinách (úplné riadky):\n")
print(complete %>% distinct(geo, group) %>% count(group))