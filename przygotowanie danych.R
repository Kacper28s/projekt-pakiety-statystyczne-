library(tidyverse)
library(janitor)

dane_pelne <- read_csv(
  "dane_szpitalne.csv",
  na = c("", "NA")
) %>%
  clean_names()

rozklad_regiony <- dane_pelne %>%
  count(hospital_service_area, sort = TRUE, name = "liczba_przypadkow") %>%
  mutate(udzial_proc = round(liczba_przypadkow / sum(liczba_przypadkow) * 100, 2))

print(rozklad_regiony, n = Inf)

dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley") %>%
  count(hospital_county, sort = TRUE) %>%
  print()

kolumny_wstepne <- c(
  "hospital_county", "permanent_facility_id", "age_group", "gender",
  "race", "ethnicity", "length_of_stay", "type_of_admission",
  "patient_disposition", "ccsr_diagnosis_code", "ccsr_procedure_code",
  "apr_mdc_code", "apr_severity_of_illness_code", "apr_risk_of_mortality",
  "apr_medical_surgical_description", "payment_typology_1",
  "emergency_department_indicator", "total_charges", "total_costs"
)

braki_danych <- dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley") %>%
  select(all_of(kolumny_wstepne)) %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "kolumna", values_to = "liczba_na") %>%
  mutate(procent_na = round(liczba_na / sum(dane_pelne$hospital_service_area == "Hudson Valley", na.rm = TRUE) * 100, 2)) %>%
  arrange(desc(liczba_na))

print(braki_danych, n = Inf)

dane_audyt <- dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley") %>%
  select(all_of(kolumny_wstepne))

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
  dane_audyt %>%
    count(.data[[kol]], sort = TRUE, name = "n") %>%
    mutate(procent = round(n / sum(n) * 100, 2)) %>%
    print(n = Inf)
}

cat("\nLiczba unikalnych kodów diagnoz:", n_distinct(dane_audyt$ccsr_diagnosis_code, na.rm = TRUE), "\n")
dane_audyt %>% count(ccsr_diagnosis_code, sort = TRUE) %>% head(10) %>% print()

cat("\nLiczba unikalnych kodów procedur:", n_distinct(dane_audyt$ccsr_procedure_code, na.rm = TRUE), "\n")
dane_audyt %>% count(ccsr_procedure_code, sort = TRUE) %>% head(10) %>% print()

dane_liczbowe_check <- dane_audyt %>%
  mutate(
    num_los = parse_number(as.character(length_of_stay)),
    num_charges = parse_number(as.character(total_charges)),
    num_costs = parse_number(as.character(total_costs))
  )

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
  pivot_wider(names_from = zmienna, values_from = value) %>%
  print()

dane_liczbowe_check %>%
  mutate(czy_brak_los = is.na(num_los)) %>%
  group_by(czy_brak_los) %>%
  summarise(
    liczba = n(),
    mediana_kosztu = median(num_costs),
    sredni_koszt = mean(num_costs)
  ) %>%
  print()

problems(dane_pelne) %>%
  filter(col == 11) %>%
  count(actual) %>%
  print()

dane_hv_czysta <- dane_pelne %>%
  filter(hospital_service_area == "Hudson Valley") %>%
  select(
    -hospital_service_area,
    -operating_certificate_number,
    -facility_name,
    -zip_code_3_digits,
    -discharge_year,
    -birth_weight,
    -ccsr_diagnosis_description,
    -ccsr_procedure_description,
    -apr_drg_code,
    -apr_drg_description,
    -apr_mdc_description,
    -apr_severity_of_illness_description,
    -payment_typology_2,
    -payment_typology_3
  )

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