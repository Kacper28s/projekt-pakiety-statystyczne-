library(tidyverse)
library(janitor)

# 1. Wczytanie pełnego zbioru ze strony HealthData.gov
dane_pelne <- read_csv(
  "dane_szpitalne.csv",
  na = c("", "NA")
) %>%
  clean_names()

# 2. Sprawdzenie liczby przypadków w poszczególnych REGIONACH (bez względu na hrabstwo)
rozklad_regiony <- dane_pelne %>%
  count(hospital_service_area, sort = TRUE, name = "liczba_przypadkow") %>%
  mutate(udzial_proc = round(liczba_przypadkow / sum(liczba_przypadkow) * 100, 2))

View(rozklad_regiony)

# 3. Sprawdzenie liczby przypadków w poszczególnych HRABSTWACH (bez względu na region)
rozklad_hrabstwa <- dane_pelne %>%
  count(hospital_county, sort = TRUE, name = "liczba_przypadkow") %>%
  mutate(udzial_proc = round(liczba_przypadkow / sum(liczba_przypadkow) * 100, 2))

View(rozklad_hrabstwa)

# 4. Zawężenie zbioru do wybranego hrabstwa (podmień "Bronx" po obejrzeniu tabel)
dane_wybrane <- dane_pelne %>%
  filter(hospital_county == "Bronx")

# Zapisanie mniejszego pliku, który dołączysz do raportu i wyślesz prowadzącemu
write_csv(dane_wybrane, "dane_wybrane.csv")


dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley") %>%
  count(hospital_county, sort = TRUE)


# Krok 1: Zawężenie zbioru do regionu Hudson Valley
dane_hv <- dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley")

# Sprawdzenie wymiarów (liczba wierszy i kolumn)
dim(dane_hv)






# Krok 2: Usunięcie zbędnych, zduplikowanych i technicznych kolumn
dane_hv_czysta <- dane_hv %>%
  select(
    -hospital_service_area,              # stała wartość po filtrowaniu ("Hudson Valley")
    -operating_certificate_number,       # dubluje identyfikator placówki
    -facility_name,                      # zostawiamy permanent_facility_id
    -zip_code_3_digits,                  # zbędne dla pytań badawczych
    -discharge_year,                     # stała wartość (2023)
    -birth_weight,                       # dotyczy tylko noworodków (>90% braków NA)
    -ccsr_diagnosis_description,         # zostawiamy ccsr_diagnosis_code
    -ccsr_procedure_description,         # zostawiamy ccsr_procedure_code
    -apr_drg_code,                       # zbyt szczegółowa klasyfikacja rozliczeniowa
    -apr_drg_description,                # zbyt szczegółowa klasyfikacja rozliczeniowa
    -apr_mdc_description,                # zostawiamy apr_mdc_code
    -apr_severity_of_illness_description,# zostawiamy apr_severity_of_illness_code (1-4)
    -payment_typology_2,                 # bardzo duży odsetek braków NA
    -payment_typology_3                  # bardzo duży odsetek braków NA
  )

# Sprawdzenie wymiarów i nazw pozostałych 19 kolumn
dim(dane_hv_czysta)
names(dane_hv_czysta)



# Krok 3a: Diagnostyka braków danych (NA) w 19 kolumnach
braki_danych <- dane_hv_czysta %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "kolumna", values_to = "liczba_na") %>%
  mutate(procent_na = round(liczba_na / nrow(dane_hv_czysta) * 100, 2)) %>%
  arrange(desc(liczba_na))

print(braki_danych, n = Inf)







# --- AUDIT 1: Wszystkie kolumny kategoryczne (value_counts dla każdej kolumny) ---

# Kolumny o małej/średniej liczbie kategorii — wypisujemy WSZYSTKIE wartości
kolumny_kat_pelne <- c(
  "hospital_county", "permanent_facility_id", "age_group", "gender",
  "race", "ethnicity", "type_of_admission", "patient_disposition",
  "apr_mdc_code", "apr_severity_of_illness_code", "apr_risk_of_mortality",
  "apr_medical_surgical_description", "payment_typology_1",
  "emergency_department_indicator"
)

for (kol in kolumny_kat_pelne) {
  cat("\n========================================\n")
  cat("KOLUMNA:", kol, "\n")
  cat("========================================\n")
  dane_hv_czysta %>%
    count(.data[[kol]], sort = TRUE, name = "n") %>%
    mutate(procent = round(n / sum(n) * 100, 2)) %>%
    print(n = Inf)
}

# Kolumny o bardzo dużej liczbie kodów (diagnozy i procedury) — liczba unikalnych + TOP 10
cat("\nLiczba unikalnych kodów diagnoz:", n_distinct(dane_hv_czysta$ccsr_diagnosis_code, na.rm = TRUE), "\n")
dane_hv_czysta %>% count(ccsr_diagnosis_code, sort = TRUE) %>% head(10)

cat("\nLiczba unikalnych kodów procedur:", n_distinct(dane_hv_czysta$ccsr_procedure_code, na.rm = TRUE), "\n")
dane_hv_czysta %>% count(ccsr_procedure_code, sort = TRUE) %>% head(10)



# --- AUDIT 2: Diagnostyka kolumn liczbowych (<= 0, ekstrema, kwantyle) ---

dane_liczbowe_check <- dane_hv_czysta %>%
  mutate(
    num_los = parse_number(as.character(length_of_stay)),
    num_charges = parse_number(as.character(total_charges)),
    num_costs = parse_number(as.character(total_costs))
  )

# Podsumowanie rozkładu, zer/ujemnych i skrajnych maksimów
dane_liczbowe_check %>%
  summarise(
    across(
      c(num_los, num_charges, num_costs),
      list(
        braki_na = ~ sum(is.na(.)),
        mniejsze_rowne_0 = ~ sum(. <= 0, na.rm = TRUE),
        min = ~ min(., na.rm = TRUE),
        mediana = ~ median(., na.rm = TRUE),
        p99 = ~ quantile(., 0.99, na.rm = TRUE),
        p99_9 = ~ quantile(., 0.999, na.rm = TRUE),
        max = ~ max(., na.rm = TRUE)
      ),
      .names = "{.col}__{.fn}"
    )
  ) %>%
  pivot_longer(everything(), names_to = c("zmienna", "statystyka"), names_sep = "__") %>%
  pivot_wider(names_from = zmienna, values_from = value)

# Podejrzenie wierszy podejrzanych (koszty/opłaty <= 0 lub skrajnie wysokie > 1 mln USD)
View(
  dane_liczbowe_check %>%
    filter(num_costs <= 0 | num_charges <= 0 | num_costs > 1000000 | num_charges > 2000000)
)



dane_liczbowe_check %>%
  mutate(czy_brak_los = is.na(num_los)) %>%
  group_by(czy_brak_los) %>%
  summarise(
    liczba = n(),
    mediana_kosztu = median(num_costs),
    sredni_koszt = mean(num_costs)
  )





problems(dane_pelne) %>%
  filter(col == 11) %>% # 11. kolumna w surowym pliku to Length of Stay
  count(actual)



dane_hv_final <- dane_hv_czysta %>%
  filter(
    !is.na(apr_risk_of_mortality),
    apr_severity_of_illness_code != 0,
    apr_medical_surgical_description != "Not Applicable"
  ) %>%
  mutate(
    ccsr_procedure_code = replace_na(ccsr_procedure_code, "None"),
    gender = if_else(gender == "U", "Unknown", gender),
    type_of_admission = if_else(type_of_admission == "Not Available", "Unknown", type_of_admission),
    length_of_stay = replace_na(parse_number(as.character(length_of_stay)), 120),
    total_charges = parse_number(as.character(total_charges)),
    total_costs = parse_number(as.character(total_costs))
  )

sum(is.na(dane_hv_final))
dim(dane_hv_final)

write_csv(dane_hv_final, "dane_hudson_valley.csv")

