# Przygotowanie danych do raportu:
# "Analiza kosztów i czasu hospitalizacji w regionie Hudson Valley (2023)"
#
# Wejście:  dane_szpitalne.csv - pełny zbiór SPARCS De-Identified 2023 (HealthData.gov)
# Wyjście:  dane_hudson_valley.csv - oczyszczony zbiór dla regionu Hudson Valley

library(tidyverse)
library(janitor)

# 1. Wczytanie pełnego zbioru i ujednolicenie nazw kolumn ----------------------
dane_pelne <- read_csv("dane_szpitalne.csv", na = c("", "NA")) %>%
  clean_names()

# Liczba hospitalizacji w obszarach szpitalnych i hrabstwach regionu Hudson Valley
dane_pelne %>% count(hospital_service_area, sort = TRUE)
dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley") %>%
  count(hospital_county, sort = TRUE)

# 2. Zawężenie zbioru do regionu Hudson Valley ---------------------------------
dane_hv <- dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley")

dim(dane_hv)

# 3. Usunięcie zbędnych, zduplikowanych i technicznych kolumn -------------------
dane_hv_czysta <- dane_hv %>%
  select(
    -hospital_service_area,               # stała wartość po filtrowaniu ("Hudson Valley")
    -operating_certificate_number,        # dubluje identyfikator placówki
    -facility_name,                       # zostawiamy permanent_facility_id
    -zip_code_3_digits,                   # zbędne dla pytań badawczych
    -discharge_year,                      # stała wartość (2023)
    -birth_weight,                        # dotyczy tylko noworodków (>90% braków NA)
    -ccsr_diagnosis_description,          # zostawiamy ccsr_diagnosis_code
    -ccsr_procedure_description,          # zostawiamy ccsr_procedure_code
    -apr_drg_code,                        # zbyt szczegółowa klasyfikacja rozliczeniowa
    -apr_drg_description,                 # zbyt szczegółowa klasyfikacja rozliczeniowa
    -apr_mdc_description,                 # zostawiamy apr_mdc_code (nazwy dodawane w raporcie)
    -apr_severity_of_illness_description, # zostawiamy apr_severity_of_illness_code (1-4)
    -payment_typology_2,                  # bardzo duży odsetek braków NA
    -payment_typology_3                   # bardzo duży odsetek braków NA
  )

dim(dane_hv_czysta)

# 4. Diagnostyka braków danych --------------------------------------------------
dane_hv_czysta %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "kolumna", values_to = "liczba_na") %>%
  mutate(procent_na = round(liczba_na / nrow(dane_hv_czysta) * 100, 2)) %>%
  arrange(desc(liczba_na)) %>%
  print(n = Inf)

# 5. Diagnostyka zmiennych liczbowych (wartości <= 0, ekstrema, kwantyle) -------
dane_hv_czysta %>%
  mutate(
    num_los = parse_number(as.character(length_of_stay)),
    num_charges = parse_number(as.character(total_charges)),
    num_costs = parse_number(as.character(total_costs))
  ) %>%
  summarise(
    across(
      c(num_los, num_charges, num_costs),
      list(
        braki_na = ~ sum(is.na(.)),
        mniejsze_rowne_0 = ~ sum(. <= 0, na.rm = TRUE),
        min = ~ min(., na.rm = TRUE),
        mediana = ~ median(., na.rm = TRUE),
        p99 = ~ quantile(., 0.99, na.rm = TRUE),
        max = ~ max(., na.rm = TRUE)
      ),
      .names = "{.col}__{.fn}"
    )
  ) %>%
  pivot_longer(everything(), names_to = c("zmienna", "statystyka"), names_sep = "__") %>%
  pivot_wider(names_from = zmienna, values_from = value)

# 6. Czyszczenie i zapis --------------------------------------------------------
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
    # pobyty "120 +" po konwersji dają NA - przypisujemy im 120 dni
    length_of_stay = replace_na(parse_number(as.character(length_of_stay)), 120),
    total_charges = parse_number(as.character(total_charges)),
    total_costs = parse_number(as.character(total_costs))
  )

sum(is.na(dane_hv_final))
dim(dane_hv_final)

write_csv(dane_hv_final, "dane_hudson_valley.csv")
