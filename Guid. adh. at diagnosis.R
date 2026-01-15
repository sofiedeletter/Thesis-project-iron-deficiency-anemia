#Patient characteristics
#Per gender 
uniquepatients |>
  dplyr::count(gender) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

#Per leeftijd 
uniquepatients |>
  dplyr::count(age_group) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

uniquepatients |>
  dplyr::summarise(
    median = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE)
  )

#Per kankertype
uniquepatients |>
  dplyr::count(cancer_type) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))


#Prevalentie van anemie bij diagnose
#nieuwe variabele met Hb-waarde
anemia_at_diagnosis <- uniquepatients |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type) |>
  dplyr::mutate(condition_start_date = as.Date(condition_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(labo == "Hb") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(in_window = !is.na(labo_datum) & labo_datum >= condition_start_date - 30 & labo_datum <= condition_start_date) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(dplyr::if_else(in_window, labo_datum, as.Date(NA)), n = 1, with_ties = FALSE, na_rm = FALSE) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Aantal anemie, geen anemie en missing 
anemia_at_diagnosis |>
  dplyr::mutate(
    anemia_status = dplyr::case_when(
      is.na(labo_result)        ~ "Missing",
      labo_result <= 11         ~ "Anemia",
      labo_result > 11          ~ "No anemia"
    )
  ) |>
  dplyr::count(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

anemia_at_diagnosis <- anemia_at_diagnosis |>
  dplyr::mutate(
    anemia_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 11  ~ "Anemia",
      labo_result > 11   ~ "No anemia"
    )
  )

#Per gender
anemia_at_diagnosis |>
  dplyr::count(anemia_status, gender) |>
  dplyr::group_by(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

#Per leeftijd
anemia_at_diagnosis |>
  dplyr::count(anemia_status, age_group) |>
  dplyr::group_by(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

anemia_at_diagnosis |>
  dplyr::group_by(anemia_status) |>
  dplyr::summarise(
    median_age = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE)
  )

#Per kankertype
anemia_at_diagnosis |>
  dplyr::count(anemia_status, cancer_type) |>
  dplyr::group_by(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)


#Prevalentie van ID
#Nieuwe variabele met tsat-waarde
ID_at_diagnosis <- uniquepatients |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type) |>
  dplyr::mutate(condition_start_date = as.Date(condition_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "tsat") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(in_window = !is.na(labo_datum) & labo_datum >= condition_start_date - 30 & labo_datum <= condition_start_date) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(dplyr::if_else(in_window, labo_datum, as.Date(NA)), n = 1, with_ties = FALSE, na_rm = FALSE) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Hoeveel ID, geen ID en missing
ID_at_diagnosis |>
  dplyr::mutate(
    ID_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result < 20   ~ "ID",
      labo_result >= 20  ~ "No ID"
    )
  ) |>
  dplyr::count(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

ID_at_diagnosis <- ID_at_diagnosis |>
  dplyr::mutate(
    ID_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result < 20   ~ "ID",
      labo_result >= 20  ~ "No ID"
    )
  )

#Per gender
#Per gender
ID_at_diagnosis |>
  dplyr::count(ID_status, gender) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

#Per leeftijd
ID_at_diagnosis |>
  dplyr::count(ID_status, age_group) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

ID_at_diagnosis |>
  dplyr::group_by(ID_status) |>
  dplyr::summarise(
    median_age = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE)
  )

#Per kankertype
ID_at_diagnosis |>
  dplyr::count(ID_status, cancer_type) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)

#FID and AID among patients with TSAT
ID_at_diagnosis |>
  dplyr::filter(ID_status %in% c("ID", "No ID")) |>
  dplyr::mutate(condition_start_date = as.Date(condition_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(!is.na(labo), tolower(labo) == "sf") |>
      dplyr::mutate(sf_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, sf_datum, sf_value = labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(sf_datum) &
      sf_datum >= condition_start_date - 30 &
      sf_datum <= condition_start_date
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(
    dplyr::if_else(in_window, sf_datum, as.Date(NA)),
    n = 1, with_ties = FALSE, na_rm = FALSE
  ) |>
  dplyr::mutate(
    sf_datum = dplyr::if_else(in_window, sf_datum, as.Date(NA)),
    sf_value = dplyr::if_else(in_window, sf_value, NA_real_),
    ID_subtype = dplyr::case_when(
      ID_status == "No ID"                ~ "No ID",
      ID_status == "ID" & is.na(sf_value) ~ "Missing SF",
      ID_status == "ID" & sf_value < 100  ~ "AID",
      ID_status == "ID" & sf_value >= 100 ~ "FID"
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::count(ID_subtype) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))


#Prevalentie van FD
#Nieuwe variabele met folate-waarde
FD_at_diagnosis <- uniquepatients |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type) |>
  dplyr::mutate(condition_start_date = as.Date(condition_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "folate in serum") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(in_window = !is.na(labo_datum) & labo_datum >= condition_start_date - 30 & labo_datum <= condition_start_date) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(dplyr::if_else(in_window, labo_datum, as.Date(NA)), n = 1, with_ties = FALSE, na_rm = FALSE) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Hoeveel FD, geen FD en missing
FD_at_diagnosis |>
  dplyr::mutate(
    FD_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 3   ~ "FD",
      labo_result > 3    ~ "No FD"
    )
  ) |>
  dplyr::count(FD_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

FD_at_diagnosis <- FD_at_diagnosis |>
  dplyr::mutate(
    FD_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 3   ~ "FD",
      labo_result > 3    ~ "No FD"
    )
  )


#Prevalentie van VD
#Nieuwe variabele met B12-waarde
VD_at_diagnosis <- uniquepatients |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type) |>
  dplyr::mutate(condition_start_date = as.Date(condition_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "b12") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(in_window = !is.na(labo_datum) & labo_datum >= condition_start_date - 30 & labo_datum <= condition_start_date) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(dplyr::if_else(in_window, labo_datum, as.Date(NA)), n = 1, with_ties = FALSE, na_rm = FALSE) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Hoeveel VD, geen VD en missing
VD_at_diagnosis |>
  dplyr::mutate(
    VD_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 200 ~ "VD",
      labo_result > 200  ~ "No VD"
    )
  ) |>
  dplyr::count(VD_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))
