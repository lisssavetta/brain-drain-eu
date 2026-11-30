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
# Додаємо unit = "NR" та time = 2010:2024 у filters, щоб зменшити розмір запиту
# Очищаємо пошкоджений кеш і качаємо заново з update_cache = TRUE
clean_eurostat_cache()
emi_real <- get_eurostat("migr_imm1ctz", time_format = "num") %>%
  rename(year = any_of(c("TIME_PERIOD", "time"))) %>%
  filter(sex == "T", age %in% c("Y20-24", "Y25-29", "Y30-34"), year %in% 2010:2024,
         nchar(geo) == 2, nchar(citizen) == 2, geo != citizen, !is.na(values)) %>%
  group_by(geo = citizen, year) %>%
  summarise(emigranti_real = sum(values), .groups = "drop")



# така категорія вікова бо "мозги"(код вище) це молоді люди зазвичай(20-34),беробіття(nezam)(15-24) 
# офіційний(єс) індикатор старту карєри і офіціний показник бещроіття молоді
# освічені закороном(15-64) бо працездатна частина населення 
pop   <- get_var("demo_gind", indic_de == "AVG", col_name = "pop")
mzda  <- get_var("earn_nt_netft", unit == "PPS", !grepl("AVG", statinfo), col_name = "mzda")
nezam <- get_var("une_rt_a", age == "Y15-24", unit == "PC_ACT", sex == "T", col_name = "nezam")
nezam_edu <- get_var("lfsa_urgaed", age %in% c("Y20-24", "Y25-29", "Y30-34"),
                     isced11 == "ED5-8", unit == "PC", sex == "T", col_name = "val") %>%
  group_by(geo, year) %>%
  summarise(nezam_edu = mean(val, na.rm = TRUE), .groups = "drop")
dan   <- get_var("earn_nt_taxrate", ecase == "P1_NCH_AW100", col_name = "dan")
hdp   <- get_var("nama_10_pc", na_item == "B1GQ", unit == "CP_EUR_HAB", col_name = "hdp")

# 3. Завантаження показників якості життя (злочинність, бідність, житло)
kriminalita <- get_var("ilc_mddw03", hhcomp == "TOTAL", rskpovth == "TOTAL", unit == "PC", col_name = "crime_perception_pct")
chudoba_new <- get_var("ilc_peps01n", age == "TOTAL", sex == "T", unit == "PC", col_name = "pov_new")
chudoba_old <- get_var("ilc_peps01",  age == "TOTAL", sex == "T", unit == "PC", col_name = "pov_old")

chudoba <- full_join(chudoba_new, chudoba_old, by = c("geo", "year")) %>%
  transmute(geo, year, poverty_risk_pct = coalesce(pov_new, pov_old))
byvanie     <- get_var("ilc_lvho07a", rskpovth == "TOTAL", age == "TOTAL", sex == "T", unit == "PC", col_name = "housing_burden_pct")

# 4. Завантаження складних таблиць (іноземці та фахівці за кордоном)
cudzinci <- get_eurostat("migr_pop1ctz", time_format = "num", filters = list(citizen = c("FOR_STLS", "TOTAL"), age = "TOTAL", sex = "T")) %>%
  rename(year = any_of(c("TIME_PERIOD", "time"))) %>%
  filter(nchar(geo) == 2) %>%
  pivot_wider(id_cols = c(geo, year), names_from = citizen, values_from = values) %>%
  transmute(geo, year)

zahranicie <- get_eurostat("lfst_lmbpcited", time_format = "num") %>%
  rename(year = any_of(c("TIME_PERIOD", "time"))) %>%
  filter(age == "Y15-64", isced11 %in% c("TOTAL", "ED5-8"), c_resid == "EU27_2020", nchar(citizen) == 2) %>%
  pivot_wider(id_cols = c(citizen, year), names_from = isced11, values_from = values) %>%
  transmute(geo = citizen, year, educated_abroad_ths = `ED5-8`, total_abroad = TOTAL,
  educated_abroad_pct = educated_abroad_ths / total_abroad * 100)


# 5. Об'єднання, фільтрація країн, заповнення пропусків та розрахунок індикаторів
master <- Reduce(function(a, b) left_join(a, b, by = c("geo", "year")),
                 list(emi, emi_real, pop, mzda, nezam, nezam_edu, dan, hdp, cudzinci, zahranicie, kriminalita, chudoba, byvanie)) %>%
  filter(
    year %in% 2010:2024,
    # Естонія була видалена через то що був лище 1 запис, Молдова, Україна, Македонія, Північна Ірландія не в єс,
    # Мальта немає багато даних і немає тотал еброад, Ліхтенштейн 1 запис(2020 вроді), 
    #Люксембург і Мальта немають проблем з міграцією 
    !geo %in% c("EE","MD", "UK", "UA", "MT", "MK", "LI", "LU", "SI") # Видаляємо вибрані країни
  ) %>%
  group_by(geo) %>%
  arrange(year) %>%
  mutate(
    # Плавно заповнюємо розриви у 1-2 роки через пряму яка проводиться між точками 
    mzda                   = zoo::na.approx(mzda, maxgap = 2, na.rm = FALSE),
    nezam_edu              = zoo::na.approx(nezam_edu, maxgap = 2, na.rm = FALSE),
    dan                    = zoo::na.approx(dan, maxgap = 2, na.rm = FALSE),
    total_abroad           = zoo::na.approx(total_abroad, maxgap = 2, na.rm = FALSE),
    educated_abroad_ths    = zoo::na.approx(educated_abroad_ths, maxgap = 2, na.rm = FALSE),
    educated_abroad_pct    = zoo::na.approx(educated_abroad_pct, maxgap = 2, na.rm = FALSE),
    crime_perception_pct   = zoo::na.approx(crime_perception_pct, maxgap = 2, na.rm = FALSE),
    housing_burden_pct     = zoo::na.approx(housing_burden_pct, maxgap = 2, na.rm = FALSE),
    
    # Розраховуємо відносні індикатори та середній ВВП
    emig_real_rate_per1k = emigranti_real / pop * 1000,
    emig_rate_per1k             = emigranti / pop * 1000,
    educated_abroad_per_1k = educated_abroad_ths * 1e6 / pop,
    hdp_priemer            = mean(hdp, na.rm = TRUE)
  ) %>%
  # Якщо пропущені останні роки або перші, підтягуємо останнє відоме значення цієї країни
  fill(educated_abroad_per_1k, nezam_edu, educated_abroad_ths, total_abroad, educated_abroad_pct, dan, mzda, crime_perception_pct, housing_burden_pct, .direction = "downup") %>%
  ungroup() %>%
  mutate(
    # ВИПРАВЛЕННЯ: відсоток і показник на 1000 перераховуємо ПІСЛЯ заповнення, щоб вони збігалися з ths і total
    educated_abroad_pct    = educated_abroad_ths / total_abroad * 100,
    educated_abroad_per_1k = educated_abroad_ths * 1e6 / pop,
    country_name           = label_eurostat(geo, dic = "geo")
  ) %>%
  relocate(country_name, .after = geo)

# ВИПРАВЛЕННЯ: групи країн — медіана рахується по країнах (один рядок = одна країна), а не по рядках
skupiny <- master %>%
  distinct(geo, hdp_priemer) %>%
  mutate(skupina = if_else(hdp_priemer > median(hdp_priemer, na.rm = TRUE), "bohatšie", "chudobnejšie")) %>%
  select(geo, skupina)

master <- left_join(master, skupiny, by = "geo")

# 6. Збереження та швидка перевірка
write_csv(master, "data/master.csv")
writeLines(as.character(Sys.Date()), "data/download_date.txt")

colSums(is.na(master))

# відсоток вищоосвічених має збігатися з ths / total (очікується 0)
master %>% filter(abs(educated_abroad_pct - educated_abroad_ths / total_abroad * 100) > 0.01) %>% nrow()

# скільки країн у кожній групі
master %>% distinct(geo, skupina) %>% count(skupina)

#emigranti - ті які виїхали за той рік з 20-34, це не лише австрійці ай і ті зто там жив(студенти з україни ітд коли закінчилось навчання)
#emigranti_real реальні емігранти з країни(люди з паспортом країни виїхавші 20-34)
#educated_abroad_ths освічені громадяни за кордоном 15–64 роки
#educated_abroad_pct — частка освічених серед громадян за кордоном
#educated_abroad_per_1k — освічені громадяни за кордоном на 1000 жителів
# 1. Фільтрація: залишаємо 2010-2024 рр. та виключаємо країни з критичною 
#    нестачею даних (MD, UK, UA, MT, LI).
# 2. Ризик бідності (poverty_risk_pct): об'єднання двох офіційних таблиць 
#    Eurostat через coalesce() — беремо свіжі дані (ilc_peps01n, 2015+), 
#    а для ранніх років (2010-2014) підставляємо попередній ряд (ilc_peps01).
# 3. Злочинність та житло (crime_perception_pct, housing_burden_pct):
#    - na.approx(maxgap = 2): плавна лінійна інтерполяція розривів до 2 років 
#      між відомими спостереженнями всередині кожної окремої країни;
#    - fill(.direction = "downup"): заповнення початкових (2010-2011) та 
#      кінцевих (2023-2024) пропусків найближчим відомим роком цієї ж країни.
# 4. Вищоосвічені за кордоном: після заповнення educated_abroad_pct і educated_abroad_per_1k
#    перераховуються з educated_abroad_ths і total_abroad, щоб усі показники були узгоджені.
# 5. Групи bohatšie / chudobnejšie: медіана середнього ВВП на душу рахується по країнах,
#    а не по рядках, тому кожна країна має вагу 1.
# ---------------------------------------------------------------------