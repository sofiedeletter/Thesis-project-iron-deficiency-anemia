#Patient characteristics
#Per gender
L01patients |>
  dplyr::distinct(person_id, gender) |>
  dplyr::count(gender) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

#Per leeftijd
L01patients |>
  dplyr::distinct(person_id, age_group) |>
  dplyr::count(age_group) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

L01patients |>
  dplyr::distinct(person_id, age_at_diagnosis) |>
  dplyr::summarise(
    median_age = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE)
  )

#Per kankertype
L01patients |>
  dplyr::distinct(person_id, cancer_type) |>
  dplyr::count(cancer_type) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))


#Prevalentie van anemie bij L01 treatment initiation 
#Nieuwe variabele met unique patients 
L01_unique <- L01patients |>
  dplyr::mutate(cycle_start_date = as.Date(cycle_start_date)) |>
  dplyr::arrange(person_id, cycle_start_date) |>
  dplyr::distinct(person_id, .keep_all = TRUE)

#Nieuwe variabele met Hb-waarde 
anemia_at_L01start <- L01_unique |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type,
                cycle_start_date, cycle_end_date_plus_3months) |>
  dplyr::mutate(cycle_start_date = as.Date(cycle_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(labo == "Hb") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(in_window = !is.na(labo_datum) & labo_datum >= cycle_start_date - 30 & labo_datum <= cycle_start_date) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(dplyr::if_else(in_window, labo_datum, as.Date(NA)), n = 1, with_ties = FALSE, na_rm = FALSE) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Aantal anemia, geen anemie en missing 
anemia_at_L01start |>
  dplyr::mutate(
    anemia_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 11  ~ "Anemia",
      labo_result > 11   ~ "No anemia"
    )
  ) |>
  dplyr::count(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

anemia_at_L01start <- anemia_at_L01start |>
  dplyr::mutate(
    anemia_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 11  ~ "Anemia",
      labo_result > 11   ~ "No anemia"
    )
  )

#Per gender
anemia_at_L01start |>
  dplyr::count(anemia_status, gender) |>
  dplyr::group_by(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

#Per leeftijd 
anemia_at_L01start |>
  dplyr::count(anemia_status, age_group) |>
  dplyr::group_by(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

anemia_at_L01start |>
  dplyr::group_by(anemia_status) |>
  dplyr::summarise(
    median_age = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE)
  )

#Per kankertype
anemia_at_L01start |>
  dplyr::count(anemia_status, cancer_type) |>
  dplyr::group_by(anemia_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)


#Prevalentie van ID bij L01start
#Nieuwe variabele met tsat-waarde
ID_at_L01start <- L01_unique |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type,
                cycle_start_date, cycle_end_date_plus_3months) |>
  dplyr::mutate(cycle_start_date = as.Date(cycle_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "tsat") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(in_window = !is.na(labo_datum) & labo_datum >= cycle_start_date - 30 & labo_datum <= cycle_start_date) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(dplyr::if_else(in_window, labo_datum, as.Date(NA)), n = 1, with_ties = FALSE, na_rm = FALSE) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Hoeveel ID, no ID en missing
ID_at_L01start |>
  dplyr::mutate(
    ID_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result < 20   ~ "ID",
      labo_result >= 20  ~ "No ID"
    )
  ) |>
  dplyr::count(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

ID_at_L01start <- ID_at_L01start |>
  dplyr::mutate(
    ID_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result < 20   ~ "ID",
      labo_result >= 20  ~ "No ID"
    )
  )

#FID and AID among patients with TSAT
ID_at_L01start |>
  dplyr::filter(ID_status %in% c("ID", "No ID")) |>
  dplyr::mutate(cycle_start_date = as.Date(cycle_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(!is.na(labo), tolower(labo) == "sf") |>
      dplyr::mutate(sf_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, sf_datum, sf_value = labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(sf_datum) &
      sf_datum >= cycle_start_date - 30 &
      sf_datum <= cycle_start_date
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


#Per gender
ID_at_L01start |>
  dplyr::count(ID_status, gender) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

#Per leeftijd
ID_at_L01start |>
  dplyr::count(ID_status, age_group) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

ID_at_L01start |>
  dplyr::group_by(ID_status) |>
  dplyr::summarise(
    median_age = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE)
  )

#Per kankertype
ID_at_L01start |>
  dplyr::count(ID_status, cancer_type) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)


#Prevalentie van FD 
#Nieuwe variabele met folate-waarde
FD_at_L01start <- L01_unique |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type,
                cycle_start_date, cycle_end_date_plus_3months) |>
  dplyr::mutate(cycle_start_date = as.Date(cycle_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "folate in serum") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(in_window = !is.na(labo_datum) & labo_datum >= cycle_start_date - 30 & labo_datum <= cycle_start_date) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(dplyr::if_else(in_window, labo_datum, as.Date(NA)), n = 1, with_ties = FALSE, na_rm = FALSE) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Hoeveel FD, no FD en missing
FD_at_L01start |>
  dplyr::mutate(
    FD_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 3   ~ "FD",
      labo_result > 3    ~ "No FD"
    )
  ) |>
  dplyr::count(FD_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

FD_at_L01start <- FD_at_L01start |>
  dplyr::mutate(
    FD_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 3   ~ "FD",
      labo_result > 3    ~ "No FD"
    )
  )


#Prevalentie van VD 
#Nieuwe variabele met vitB12-waarde
VD_at_L01start <- L01_unique |>
  dplyr::select(person_id, condition_start_date, age_at_diagnosis, age_group, gender, cancer_type,
                cycle_start_date, cycle_end_date_plus_3months) |>
  dplyr::mutate(cycle_start_date = as.Date(cycle_start_date)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "b12") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(labo_datum) &
      labo_datum >= cycle_start_date - 30 &
      labo_datum <= cycle_start_date
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_max(
    dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    n = 1, with_ties = FALSE, na_rm = FALSE
  ) |>
  dplyr::mutate(
    labo_datum  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-in_window) |>
  dplyr::ungroup()

#Hoeveel VD, no VD en missing
VD_at_L01start |>
  dplyr::mutate(
    VD_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 200 ~ "VD",
      labo_result > 200  ~ "No VD"
    )
  ) |>
  dplyr::count(VD_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

VD_at_L01start <- VD_at_L01start |>
  dplyr::mutate(
    VD_status = dplyr::case_when(
      is.na(labo_result) ~ "Missing",
      labo_result <= 200 ~ "VD",
      labo_result > 200  ~ "No VD"
    )
  )


#Prevalentie van anemie en ID (barplot) 
#Nieuwe variabele met de prevalenties
Prevalence_anemia_ID_L01start <- anemia_at_L01start |>
  dplyr::select(person_id, cancer_type, anemia_status) |>
  dplyr::left_join(
    ID_at_L01start |> dplyr::select(person_id, ID_status),
    by = "person_id"
  ) |>
  dplyr::group_by(cancer_type) |>
  dplyr::summarise(
    n_anemia_tested = sum(anemia_status %in% c("Anemia", "No anemia"), na.rm = TRUE),
    anemia_prev = round(100 * sum(anemia_status == "Anemia", na.rm = TRUE) / n_anemia_tested, 1),
    n_ID_tested = sum(ID_status %in% c("ID", "No ID"), na.rm = TRUE),
    ID_prev = round(100 * sum(ID_status == "ID", na.rm = TRUE) / n_ID_tested, 1)
  ) |>
  dplyr::ungroup()


#Barplot prevalentie anemie 



#Incidence of anemia during L01 treatment 
#Nieuwe variabele met enkel patients met no anemia at L01start
anemia_during_L01 <- anemia_at_L01start |>
  dplyr::filter(anemia_status == "No anemia") |>
  dplyr::select(-anemia_status)

anemia_during_L01 <- anemia_during_L01 |>
  dplyr::rename(
    labo_datum_L01start = labo_datum,
    Labo_results_L01start = labo_result
  )

#Toevoegen aan deze nieuwe variabele: Hb 
anemia_during_L01 <- anemia_during_L01 |>
  dplyr::mutate(
    cycle_start_date = as.Date(cycle_start_date),
    cycle_end_date_plus_3months = as.Date(cycle_end_date_plus_3months)
  ) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(labo == "Hb") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_period   = !is.na(labo_datum) & labo_datum >= cycle_start_date & labo_datum <= cycle_end_date_plus_3months,
    anemia_hit  = in_period & labo_result <= 11,
    pick_key    = dplyr::if_else(in_period,
                                 (dplyr::if_else(anemia_hit, 0, 1) * 1e6) + as.numeric(labo_datum),
                                 Inf)
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_min(pick_key, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    labo_datum_duringL01  = dplyr::if_else(in_period, labo_datum, as.Date(NA)),
    labo_result_duringL01 = dplyr::if_else(in_period, labo_result, NA_real_)
  ) |>
  dplyr::select(-labo_datum, -labo_result, -in_period, -anemia_hit, -pick_key)

anemia_during_L01 |>
  dplyr::mutate(
    anemia_status_duringL01 = dplyr::case_when(
      is.na(labo_result_duringL01) ~ "Missing",
      labo_result_duringL01 <= 11  ~ "Anemia",
      labo_result_duringL01 > 11   ~ "No anemia"
    )
  ) |>
  dplyr::count(anemia_status_duringL01) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

anemia_during_L01 <- anemia_during_L01 |>
  dplyr::mutate(
    anemia_status = dplyr::case_when(
      is.na(labo_result_duringL01) ~ "Missing",
      labo_result_duringL01 <= 11  ~ "Anemia",
      labo_result_duringL01 > 11   ~ "No anemia"
    )
  )

#Per gender
anemia_during_L01 |>
  dplyr::count(gender, anemia_status) |>
  dplyr::group_by(gender) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

#Per leeftijd 
anemia_during_L01 |>
  dplyr::count(age_group, anemia_status) |>
  dplyr::group_by(age_group) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

#Per cancer type
anemia_during_L01 |>
  dplyr::count(cancer_type, anemia_status) |>
  tidyr::complete(cancer_type, anemia_status, fill = list(n = 0)) |>
  dplyr::group_by(cancer_type) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)

#Median age
anemia_during_L01 |>
  dplyr::group_by(anemia_status) |>
  dplyr::summarise(
    median_age = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

#Incidence rate 
anemia_during_L01 |>
  dplyr::mutate(
    start = as.Date(cycle_start_date),
    end = dplyr::if_else(
      anemia_status == "Anemia",
      as.Date(labo_datum_duringL01),
      as.Date(cycle_end_date_plus_3months)
    ),
    person_days = as.numeric(end - start)
  ) |>
  dplyr::summarise(
    events = sum(anemia_status == "Anemia"),
    person_time_days = sum(person_days, na.rm = TRUE),
    IR_per_100_py = round(100 * events / (person_time_days / 365.25), 2)
  )






#Proportion testing + prevalence ID, FD en VD
#Nieuwe variabele voor ID 
ID_during_L01 <- anemia_during_L01 |>
  dplyr::filter(anemia_status == "Anemia")

#Tsat toevoegen
ID_during_L01 <- ID_during_L01 |>
  dplyr::mutate(labo_datum_duringL01 = as.Date(labo_datum_duringL01)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "tsat") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(labo_datum) &
      labo_datum >= labo_datum_duringL01 - 30 &
      labo_datum <= labo_datum_duringL01 + 42,
    ID_hit   = in_window & labo_result < 20,
    pick_key = dplyr::if_else(in_window,
                              (dplyr::if_else(ID_hit, 0, 1) * 1e6) + as.numeric(labo_datum),
                              Inf)
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_min(pick_key, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    labo_datum_tsat_L01  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result_tsat_L01 = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-labo_datum, -labo_result, -in_window, -ID_hit, -pick_key)

#ID, no ID en missing
ID_during_L01 |>
  dplyr::mutate(
    ID_status = dplyr::case_when(
      is.na(labo_result_tsat_L01) ~ "Missing",
      labo_result_tsat_L01 < 20   ~ "ID",
      labo_result_tsat_L01 >= 20  ~ "No ID"
    )
  ) |>
  dplyr::count(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

ID_during_L01 <- ID_during_L01 |>
  dplyr::mutate(
    ID_status = dplyr::case_when(
      is.na(labo_result_tsat_L01) ~ "Missing",
      labo_result_tsat_L01 < 20   ~ "ID",
      labo_result_tsat_L01 >= 20  ~ "No ID"
    )
  )

#Per gender
ID_during_L01 |>
  dplyr::count(ID_status, gender) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

#Per leeftijd
ID_during_L01 |>
  dplyr::count(ID_status, age_group) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup()

ID_during_L01 |>
  dplyr::group_by(ID_status) |>
  dplyr::summarise(
    median_age = median(age_at_diagnosis, na.rm = TRUE),
    Q1 = quantile(age_at_diagnosis, 0.25, na.rm = TRUE),
    Q3 = quantile(age_at_diagnosis, 0.75, na.rm = TRUE)
  )

#Per kankertype
ID_during_L01 |>
  dplyr::count(ID_status, cancer_type) |>
  dplyr::group_by(ID_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)



#Proportion tested ID
ID_during_L01 |>
  dplyr::summarise(
    tested = sum(!is.na(labo_result_tsat_L01)),
    total  = dplyr::n(),
    perc_tested = round(100 * tested / total, 1)
  )

#Prevalence of ID
ID_during_L01 |>
  dplyr::filter(ID_status %in% c("ID", "No ID")) |>
  dplyr::summarise(
    n_tested = dplyr::n(),
    n_ID = sum(ID_status == "ID"),
    ID_prevalence = round(100 * n_ID / n_tested, 1)
  )

#FID and AID among patients with TSAT 
ID_during_L01 |>
  dplyr::filter(ID_status %in% c("ID", "No ID")) |>
  dplyr::mutate(hb_anemia_date = as.Date(labo_datum_duringL01)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(!is.na(labo), tolower(labo) == "sf") |>
      dplyr::mutate(sf_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, sf_datum, sf_value = labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(sf_datum) &
      sf_datum >= hb_anemia_date - 30 &
      sf_datum <= hb_anemia_date + 42
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_min(
    dplyr::if_else(in_window, sf_datum, as.Date(Inf)),
    n = 1, with_ties = FALSE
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

#Cumulatieve percentages voor grafiek van dag -30 tot +42
ID_during_L01 |>
  dplyr::mutate(
    anemia_date = as.Date(labo_datum_duringL01),
    tsat_date   = as.Date(labo_datum_tsat_L01),
    day_offset  = as.integer(tsat_date - anemia_date)
  ) |>
  dplyr::filter(!is.na(day_offset), day_offset >= -30, day_offset <= 42) |>
  dplyr::count(day_offset) |>
  tidyr::complete(day_offset = -30:42, fill = list(n = 0)) |>
  dplyr::arrange(day_offset) |>
  dplyr::mutate(
    cumulative_n = cumsum(n),
    cumulative_perc = round(
      100 * cumulative_n / nrow(ID_during_L01),
      1
    )
  ) |>
  print(n = Inf)



#Nieuwe variabele voor FD
FD_during_L01 <- anemia_during_L01 |>
  dplyr::filter(anemia_status == "Anemia")

#Folate toevoegen 
FD_during_L01 <- FD_during_L01 |>
  dplyr::mutate(labo_datum_duringL01 = as.Date(labo_datum_duringL01)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(labo == "Folate in serum") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(labo_datum) &
      labo_datum >= labo_datum_duringL01 - 30 &
      labo_datum <= labo_datum_duringL01 + 42,
    FD_hit   = in_window & labo_result <= 3,
    pick_key = dplyr::if_else(in_window,
                              (dplyr::if_else(FD_hit, 0, 1) * 1e6) + as.numeric(labo_datum),
                              Inf)
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_min(pick_key, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    labo_datum_folate_L01  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result_folate_L01 = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-labo_datum, -labo_result, -in_window, -FD_hit, -pick_key)

#Hoeveel FD, no FD en missing
FD_during_L01 |>
  dplyr::mutate(
    FD_status = dplyr::case_when(
      is.na(labo_result_folate_L01) ~ "Missing",
      labo_result_folate_L01 <= 3   ~ "FD",
      labo_result_folate_L01 > 3    ~ "No FD"
    )
  ) |>
  dplyr::count(FD_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

FD_during_L01 <- FD_during_L01 |>
  dplyr::mutate(
    FD_status = dplyr::case_when(
      is.na(labo_result_folate_L01) ~ "Missing",
      labo_result_folate_L01 <= 3   ~ "FD",
      labo_result_folate_L01 > 3    ~ "No FD"
    )
  )

#Proportion tested
FD_during_L01 |>
  dplyr::summarise(
    tested = sum(!is.na(labo_result_folate_L01)),
    total  = dplyr::n(),
    perc_tested = round(100 * tested / total, 1)
  )

#Prevalence of FD
FD_during_L01 |>
  dplyr::filter(FD_status %in% c("FD", "No FD")) |>
  dplyr::summarise(
    n_tested = dplyr::n(),
    n_FD = sum(FD_status == "FD"),
    FD_prevalence = round(100 * n_FD / n_tested, 1)
  )


#Cumulatieve percentages voor grafiek dag -30 tot +42
FD_during_L01 |>
  dplyr::mutate(
    anemia_date  = as.Date(labo_datum_duringL01),
    folate_date  = as.Date(labo_datum_folate_L01),
    day_offset   = as.integer(folate_date - anemia_date)
  ) |>
  dplyr::filter(!is.na(day_offset), day_offset >= -30, day_offset <= 42) |>
  dplyr::count(day_offset) |>
  tidyr::complete(day_offset = -30:42, fill = list(n = 0)) |>
  dplyr::arrange(day_offset) |>
  dplyr::mutate(
    cumulative_n = cumsum(n),
    cumulative_perc = round(
      100 * cumulative_n / nrow(FD_during_L01),
      1
    )
  ) |>
  print(n = Inf)



#Nieuwe variabele voor VD 
VD_during_L01 <- anemia_during_L01 |>
  dplyr::filter(anemia_status == "Anemia") |>
  dplyr::mutate(labo_datum_duringL01 = as.Date(labo_datum_duringL01)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(tolower(labo) == "b12") |>
      dplyr::mutate(labo_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, labo_datum, labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(labo_datum) &
      labo_datum >= labo_datum_duringL01 - 30 &
      labo_datum <= labo_datum_duringL01 + 42,
    VD_hit   = in_window & labo_result <= 200,
    pick_key = dplyr::if_else(
      in_window,
      (dplyr::if_else(VD_hit, 0, 1) * 1e6) + as.numeric(labo_datum),
      Inf
    )
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_min(pick_key, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    labo_datum_B12_L01  = dplyr::if_else(in_window, labo_datum, as.Date(NA)),
    labo_result_B12_L01 = dplyr::if_else(in_window, labo_result, NA_real_)
  ) |>
  dplyr::select(-labo_datum, -labo_result, -in_window, -VD_hit, -pick_key)

#Hoeveel VD, no VD en missing
VD_during_L01 |>
  dplyr::mutate(
    VD_status = dplyr::case_when(
      is.na(labo_result_B12_L01) ~ "Missing",
      labo_result_B12_L01 <= 200 ~ "VD",
      labo_result_B12_L01 > 200  ~ "No VD"
    )
  ) |>
  dplyr::count(VD_status) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1))

VD_during_L01 <- VD_during_L01 |>
  dplyr::mutate(
    VD_status = dplyr::case_when(
      is.na(labo_result_B12_L01) ~ "Missing",
      labo_result_B12_L01 <= 200 ~ "VD",
      labo_result_B12_L01 > 200  ~ "No VD"
    )
  )

#Proportion tested VD
VD_during_L01 |>
  dplyr::summarise(
    tested = sum(!is.na(labo_result_B12_L01)),
    total  = dplyr::n(),
    perc_tested = round(100 * tested / total, 1)
  )

#Prevalence VD 
VD_during_L01 |>
  dplyr::filter(VD_status %in% c("VD", "No VD")) |>
  dplyr::summarise(
    n_tested = dplyr::n(),
    n_VD = sum(VD_status == "VD"),
    VD_prevalence = round(100 * n_VD / n_tested, 1)
  )

#Cumulatieve percentages voor grafiek dag -30 tot +42
VD_during_L01 |>
  dplyr::mutate(
    anemia_date = as.Date(labo_datum_duringL01),
    b12_date    = as.Date(labo_datum_B12_L01),
    day_offset  = as.integer(b12_date - anemia_date)
  ) |>
  dplyr::filter(!is.na(day_offset), day_offset >= -30, day_offset <= 42) |>
  dplyr::count(day_offset) |>
  tidyr::complete(day_offset = -30:42, fill = list(n = 0)) |>
  dplyr::arrange(day_offset) |>
  dplyr::mutate(
    cumulative_n = cumsum(n),
    cumulative_perc = round(100 * cumulative_n / nrow(VD_during_L01), 1)
  ) |>
  print(n = Inf)



#Proportion of patients receiving iron therapy 
#Nieuwe variabele 
ID_anemia_all_iron_therapy <- ID_during_L01 |>
  dplyr::filter(ID_status == "ID") |>
  dplyr::mutate(ID_date = as.Date(labo_datum_tsat_L01)) |>
  dplyr::left_join(
    iron_therapy |>
      dplyr::filter(iron_therapy_category %in% c("B03AA", "B03AB", "B03AC", "B03XA")) |>
      dplyr::mutate(drug_exposure_start_date = as.Date(drug_exposure_start_date)) |>
      dplyr::inner_join(
        ID_during_L01 |>
          dplyr::filter(ID_status == "ID") |>
          dplyr::transmute(person_id, ID_date = as.Date(labo_datum_tsat_L01)),
        by = "person_id"
      ) |>
      dplyr::filter(
        drug_exposure_start_date >= ID_date,
        drug_exposure_start_date <= ID_date + 90
      ) |>
      dplyr::group_by(person_id, iron_therapy_category) |>
      dplyr::summarise(first_date = min(drug_exposure_start_date), .groups = "drop") |>
      tidyr::pivot_wider(
        names_from = iron_therapy_category,
        values_from = first_date,
        values_fill = NA,
        names_expand = TRUE
      ),
    by = "person_id"
  ) |>
  dplyr::select(-ID_date)

ID_anemia_all_iron_therapy <- ID_anemia_all_iron_therapy |>
  dplyr::mutate(ID_date = as.Date(labo_datum_tsat_L01)) |>
  dplyr::left_join(
    RBC_transfusion |>
      dplyr::mutate(procedure_date = as.Date(procedure_date)) |>
      dplyr::inner_join(
        ID_anemia_all_iron_therapy |>
          dplyr::transmute(person_id, ID_date = as.Date(labo_datum_tsat_L01)),
        by = "person_id"
      ) |>
      dplyr::filter(procedure_date >= ID_date, procedure_date <= ID_date + 90) |>
      dplyr::group_by(person_id) |>
      dplyr::summarise(RBC_transfusion = min(procedure_date), .groups = "drop"),
    by = "person_id"
  ) |>
  dplyr::select(-ID_date)

#Proportie van therapies
ID_anemia_all_iron_therapy |>
  dplyr::summarise(
    n_total   = dplyr::n(),
    n_IV_iron = sum(!is.na(B03AC)),
    n_ESA     = sum(!is.na(B03XA)),
    n_RBC     = sum(!is.na(RBC_transfusion))
  )

#According to ESMO flowchart 
#Nieuwe variabele 
patients_iron_therapy_flowchart_ESMO <- ID_anemia_all_iron_therapy |>
  dplyr::select(person_id, labo_result_duringL01, labo_result_tsat_L01, labo_datum_duringL01) |>
  dplyr::mutate(hb_anemia_date = as.Date(labo_datum_duringL01)) |>
  dplyr::left_join(
    lab_patients |>
      dplyr::filter(!is.na(labo), tolower(labo) == "sf") |>
      dplyr::mutate(sf_datum = as.Date(labo_datum)) |>
      dplyr::select(person_id, sf_datum, sf_value = labo_result),
    by = "person_id"
  ) |>
  dplyr::mutate(
    in_window = !is.na(sf_datum) &
      sf_datum >= hb_anemia_date - 30 &
      sf_datum <= hb_anemia_date + 40
  ) |>
  dplyr::group_by(person_id) |>
  dplyr::slice_min(
    dplyr::if_else(in_window, sf_datum, as.Date(Inf)),
    n = 1, with_ties = FALSE
  ) |>
  dplyr::ungroup() |>
  dplyr::mutate(sf_value = dplyr::if_else(in_window, sf_value, NA_real_)) |>
  dplyr::select(person_id, labo_result_duringL01, labo_result_tsat_L01, sf_value)

patients_iron_therapy_flowchart_ESMO <- patients_iron_therapy_flowchart_ESMO |>
  dplyr::mutate(
    ID_subtype = dplyr::case_when(
      is.na(sf_value)                ~ "Missing",
      labo_result_tsat_L01 < 20 & sf_value < 100  ~ "AID",
      labo_result_tsat_L01 < 20 & sf_value >= 100 ~ "FID"
    )
  )

patients_iron_therapy_flowchart_ESMO <- patients_iron_therapy_flowchart_ESMO |>
  dplyr::left_join(
    ID_anemia_all_iron_therapy |>
      dplyr::select(person_id, B03AC, B03XA, RBC_transfusion),
    by = "person_id"
  ) |>
  dplyr::mutate(
    d_B03AC = as.Date(B03AC),
    d_B03XA = as.Date(B03XA),
    d_RBC   = as.Date(RBC_transfusion),
    therapy = dplyr::case_when(
      !is.na(d_B03AC) & (is.na(d_B03XA) | d_B03AC <= d_B03XA) & (is.na(d_RBC) | d_B03AC <= d_RBC) ~ "B03AC",
      !is.na(d_B03XA) & (is.na(d_B03AC) | d_B03XA <  d_B03AC) & (is.na(d_RBC) | d_B03XA <= d_RBC) ~ "B03XA",
      !is.na(d_RBC)   & (is.na(d_B03AC) | d_RBC   <  d_B03AC) & (is.na(d_B03XA) | d_RBC   <  d_B03XA) ~ "RBC_transfusion",
      TRUE ~ NA_character_
    )
  ) |>
  dplyr::select(-d_B03AC, -d_B03XA, -d_RBC)


#Patients with Hb 11-10.1
patients_iron_therapy_flowchart_ESMO |>
  dplyr::filter(labo_result_duringL01 <= 11, labo_result_duringL01 >= 10.1) |>
  dplyr::mutate(therapy = dplyr::coalesce(therapy, "No therapy")) |>
  dplyr::count(therapy) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  print(n = Inf)


#Patients with Hb 10-8.1
patients_iron_therapy_flowchart_ESMO |>
  dplyr::filter(labo_result_duringL01 <= 10, labo_result_duringL01 >= 8.1) |>
  dplyr::mutate(
    therapy = dplyr::coalesce(therapy, "No therapy"),
    ID_subtype = dplyr::coalesce(ID_subtype, "Missing")
  ) |>
  dplyr::count(ID_subtype, therapy) |>
  dplyr::group_by(ID_subtype) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  print(n = Inf)


#Patients with Hb<8
patients_iron_therapy_flowchart_ESMO |>
  dplyr::filter(labo_result_duringL01 <= 8) |>
  dplyr::mutate(therapy = dplyr::coalesce(therapy, "No therapy")) |>
  dplyr::count(therapy) |>
  dplyr::mutate(perc = round(100 * n / sum(n), 1)) |>
  print(n = Inf)




#IV iron monotherapy 
ID_anemia_all_iron_therapy |>
  dplyr::filter(
    !is.na(B03AC),
    is.na(B03XA),
    is.na(RBC_transfusion)
  ) |>
  dplyr::summarise(n_IV_iron_monotherapy = dplyr::n())


#Patients with no iron therapy
ID_anemia_all_iron_therapy |>
  dplyr::filter(
    is.na(B03AC),
    is.na(B03XA),
    is.na(RBC_transfusion)
  ) |>
  dplyr::summarise(n_no_therapy = dplyr::n())

