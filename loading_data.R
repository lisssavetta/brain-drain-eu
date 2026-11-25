library(eurostat)
library(dplyr)
library(tidyr)
library(readr)

dir.create("data", showWarnings = FALSE)

# 1. Універсальна функція завантаження та базового очищення
get_var <- function(id, ..., col_name = "val", geo_col = "geo") {
  d <- get_eurostat(id, time_format = "num")
  if ("TIME_PERIOD" %in% names(d)) d <- rename(d, time = TIME_PERIOD)
  d %>%
    rename(year = time, geo = all_of(geo_col)) %>%
    filter(..., nchar(geo) == 2) %>%
    select(geo, year, !!col_name := values)
}

# 2. Завантаження основних показників
emi <- get_var("migr_emi2", agedef == "COMPLET", sex == "T", age %in% paste0("Y", 20:34), !is.na(values), col_name = "emi") %>%
  group_by(geo, year) %>%
  summarise(n = n(), emigranti = sum(emi), .groups = "drop") %>%
  filter(n == 15) %>% select(-n)

pop   <- get_var("demo_gind", indic_de == "AVG", col_name = "pop")
mzda  <- get_var("earn_nt_netft", unit == "PPS", !grepl("AVG", statinfo), col_name = "mzda")
nezam <- get_var("une_rt_a", age == "Y15-24", unit == "PC_ACT", sex == "T", col_name = "nezam")
dan   <- get_var("earn_nt_taxrate", ecase == "P1_NCH_AW100", col_name = "dan")
hdp   <- get_var("nama_10_pc", na_item == "B1GQ", unit == "CP_EUR_HAB", col_name = "hdp")

# 3. Завантаження показників якості життя (злочинність, бідність, житло)
kriminalita <- get_var("ilc_mddw03", hhcomp == "TOTAL", rskpovth == "TOTAL", unit == "PC", col_name = "crime_perception_pct")
chudoba     <- get_var("ilc_peps01n", age == "TOTAL", sex == "T", unit == "PC", col_name = "poverty_risk_pct")
byvanie     <- get_var("ilc_lvho07a", rskpovth == "TOTAL", age == "TOTAL", sex == "T", unit == "PC", col_name = "housing_burden_pct")

# 4. Завантаження складних таблиць (іноземці та фахівці за кордоном)
cudzinci <- get_eurostat("migr_pop1ctz", time_format = "num", filters = list(citizen = c("FOR_STLS", "TOTAL"), age = "TOTAL", sex = "T")) %>%
  rename(year = any_of(c("TIME_PERIOD", "time"))) %>%
  filter(nchar(geo) == 2) %>%
  pivot_wider(id_cols = c(geo, year), names_from = citizen, values_from = values) %>%
  transmute(geo, year, foreigners_pct = FOR_STLS / TOTAL * 100)

zahranicie <- get_eurostat("lfst_lmbpcited", time_format = "num") %>%
  rename(year = any_of(c("TIME_PERIOD", "time"))) %>%
  filter(age == "Y15-64", isced11 %in% c("TOTAL", "ED5-8"), c_resid == "EU27_2020", nchar(citizen) == 2) %>%
  pivot_wider(id_cols = c(citizen, year), names_from = isced11, values_from = values) %>%
  transmute(geo = citizen, year, educated_abroad_ths = `ED5-8`, total_abroad = TOTAL,
            educated_abroad_pct = educated_abroad_ths / total_abroad * 100)

# 5. Об'єднання, розрахунок індикаторів, групування та додавання назв країн
master <- Reduce(function(a, b) left_join(a, b, by = c("geo", "year")),
                 list(emi, pop, mzda, nezam, dan, hdp, cudzinci, zahranicie, kriminalita, chudoba, byvanie)) %>%
  filter(year %in% 2010:2024) %>%
  group_by(geo) %>%
  mutate(
    emig_rate              = emigranti / pop * 1000,
    educated_abroad_per_1k = educated_abroad_ths * 1e6 / pop,
    hdp_priemer            = mean(hdp, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    skupina      = if_else(hdp_priemer > median(hdp_priemer, na.rm = TRUE), "bohatšie", "chudobnejšie"),
    country_name = label_eurostat(geo, dic = "geo")
  ) %>%
  relocate(country_name, .after = geo)

# 6. Збереження та швидка перевірка
write_csv(master, "data/master.csv")
writeLines(as.character(Sys.Date()), "data/download_date.txt")

colSums(is.na(master))
