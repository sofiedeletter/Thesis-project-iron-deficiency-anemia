#Diagnosis-based cohort 
#Nieuwe variabele voor unique patients met geteste patiënten 
Diagnosis_testedpatients <- uniquepatients %>%
  select(person_id, condition_start_date) %>%
  inner_join(lab_patients, by = "person_id", relationship = "many-to-many") %>%
  mutate(labo_l = tolower(labo)) %>%
  filter(
    labo_l %in% c("tsat", "hb"),
    labo_datum >= condition_start_date,
    labo_datum <= as.Date("2024-06-30")
  ) %>%
  group_by(person_id) %>%
  filter(any(labo_l == "tsat")) %>%
  summarise(
    tsat_date  = min(labo_datum[labo_l == "tsat"]),
    tsat_value = { i <- which(labo_l == "tsat" & labo_datum == tsat_date)
    labo_result[i[1]] },
    hb_date    = { d <- labo_datum[labo_l == "hb" & labo_datum <= tsat_date & labo_datum >= tsat_date - 3]
    if (length(d) == 0) as.Date(NA) else max(d) },
    hb_value   = { i <- which(labo_l == "hb" & labo_datum == hb_date)
    if (length(i) == 0) NA_real_ else labo_result[i[1]] },
    .groups = "drop"
  )
View(Diagnosis_testedpatients)

#Hb-waarden van niet-geteste patiënten 
uniquepatients %>%
  filter(!person_id %in% Diagnosis_testedpatients$person_id) %>%
  select(person_id, condition_start_date) %>%
  left_join(
    lab_patients %>%
      filter(labo == "Hb") %>%
      mutate(labo_datum = as.Date(labo_datum)) %>%
      select(person_id, labo_datum, labo_result),
    by = "person_id",
    relationship = "many-to-many"
  ) %>%
  filter(
    labo_datum >= condition_start_date,
    labo_datum <= as.Date("2024-06-30")
  ) %>%
  arrange(person_id, labo_datum) %>%
  group_by(person_id) %>%
  slice(1) %>%   # eerste Hb vanaf diagnose
  ungroup() %>%
  mutate(
    hb_cat = case_when(
      is.na(labo_result)              ~ "No Hb",
      labo_result < 5                 ~ "<5",
      labo_result >= 5  & labo_result < 6  ~ "5–5.9",
      labo_result >= 6  & labo_result < 7  ~ "6–6.9",
      labo_result >= 7  & labo_result < 8  ~ "7–7.9",
      labo_result >= 8  & labo_result < 9  ~ "8–8.9",
      labo_result >= 9  & labo_result < 10 ~ "9–9.9",
      labo_result >= 10 & labo_result < 11 ~ "10–10.9",
      labo_result >= 11 & labo_result < 12 ~ "11–11.9",
      labo_result >= 12 & labo_result < 13 ~ "12–12.9",
      labo_result >= 13 & labo_result < 14 ~ "13–13.9",
      labo_result >= 14 & labo_result < 15 ~ "14–14.9",
      labo_result >= 15 & labo_result < 16 ~ "15–15.9",
      labo_result >= 16 & labo_result < 17 ~ "16–16.9",
      labo_result >= 17 & labo_result < 18 ~ "17–17.9",
      labo_result >= 18 & labo_result < 19 ~ "18–18.9",
      labo_result >= 19 & labo_result < 20 ~ "19–19.9",
      labo_result >= 20                    ~ "≥20"
    )
  ) %>%
  count(hb_cat, name = "n") %>%
  arrange(factor(
    hb_cat,
    levels = c(
      "<5",
      "5–5.9","6–6.9","7–7.9","8–8.9","9–9.9",
      "10–10.9","11–11.9","12–12.9","13–13.9",
      "14–14.9","15–15.9","16–16.9","17–17.9",
      "18–18.9","19–19.9",
      "≥20",
      "No Hb"
    )
  ))


uniquepatients %>%
  filter(!person_id %in% Diagnosis_testedpatients$person_id) %>%
  select(person_id, condition_start_date) %>%
  left_join(
    lab_patients %>%
      filter(labo == "Hb") %>%
      mutate(labo_datum = as.Date(labo_datum)) %>%
      select(person_id, labo_datum),
    by = "person_id",
    relationship = "many-to-many"
  ) %>%
  filter(
    is.na(labo_datum) |
      (labo_datum >= condition_start_date & labo_datum <= as.Date("2024-06-30"))
  ) %>%
  group_by(person_id) %>%
  summarise(has_Hb = any(!is.na(labo_datum)), .groups = "drop") %>%
  summarise(
    n_missing_Hb = sum(!has_Hb)
  )


#Kolom toevoegen met Hb-categorie 
Diagnosis_testedpatients <- Diagnosis_testedpatients %>%
  dplyr::mutate(
    hb_cat = dplyr::case_when(
      is.na(hb_value)                  ~ "No Hb",
      hb_value < 5                     ~ "<5",
      hb_value >= 5  & hb_value < 6    ~ "5–5.9",
      hb_value >= 6  & hb_value < 7    ~ "6–6.9",
      hb_value >= 7  & hb_value < 8    ~ "7–7.9",
      hb_value >= 8  & hb_value < 9    ~ "8–8.9",
      hb_value >= 9  & hb_value < 10   ~ "9–9.9",
      hb_value >= 10 & hb_value < 11   ~ "10–10.9",
      hb_value >= 11 & hb_value < 12   ~ "11–11.9",
      hb_value >= 12 & hb_value < 13   ~ "12–12.9",
      hb_value >= 13 & hb_value < 14   ~ "13–13.9",
      hb_value >= 14 & hb_value < 15   ~ "14–14.9",
      hb_value >= 15 & hb_value < 16   ~ "15–15.9",
      hb_value >= 16 & hb_value < 17   ~ "16–16.9",
      hb_value >= 17 & hb_value < 18   ~ "17–17.9",
      hb_value >= 18 & hb_value < 19   ~ "18–18.9",
      hb_value >= 19 & hb_value < 20   ~ "19–19.9",
      hb_value >= 20                   ~ "≥20"
    )
  )

#Kolom toevoegen ID ja/nee
Diagnosis_testedpatients <- Diagnosis_testedpatients %>%
  dplyr::mutate(ID = tsat_value < 20)

#Kolom toevoegen IV iron ja/nee en kolom met datum IV iron
Diagnosis_testedpatients <- Diagnosis_testedpatients %>%
  left_join(
    iron_therapy %>%
      filter(iron_therapy_category == "B03AC") %>%
      mutate(iv_date = as.Date(drug_exposure_start_date)) %>%
      select(person_id, iv_date),
    by = "person_id",
    relationship = "many-to-many"
  ) %>%
  group_by(person_id) %>%
  summarise(
    tsat_date  = first(tsat_date),
    tsat_value = first(tsat_value),
    hb_date    = first(hb_date),
    hb_value   = first(hb_value),
    hb_cat     = first(hb_cat),
    ID         = first(ID),
    IV_iron    = ID & any(iv_date > tsat_date, na.rm = TRUE),
    iv_date    = if_else(IV_iron, min(iv_date[iv_date > tsat_date], na.rm = TRUE), as.Date(NA)),
    .groups = "drop"
  )

#Gehele tabel
Diagnosis_testedpatients %>%
  group_by(hb_cat) %>%
  summarise(
    tested_n = n(),
    ID_n = sum(ID, na.rm = TRUE),
    ID_pct = round(100 * ID_n / tested_n, 1),
    IV_n = sum(IV_iron, na.rm = TRUE),
    IV_pct = round(100 * IV_n / ifelse(ID_n == 0, NA, ID_n), 1),
    .groups = "drop"
  ) %>%
  arrange(factor(
    hb_cat,
    levels = c(
      "<5",
      "5–5.9","6–6.9","7–7.9","8–8.9","9–9.9",
      "10–10.9","11–11.9","12–12.9","13–13.9",
      "14–14.9","15–15.9","16–16.9","17–17.9",
      "18–18.9","19–19.9",
      "≥20",
      "No Hb"
    )
  ))

#Weeks till therapy 
Diagnosis_testedpatients %>%
  filter(ID, IV_iron, !is.na(iv_date)) %>%
  mutate(
    diff_days = as.integer(iv_date - tsat_date),
    week_cat = case_when(
      diff_days >= 0  & diff_days <= 7   ~ "Week 1 (0–7d)",
      diff_days >= 8  & diff_days <= 14  ~ "Week 2 (8–14d)",
      diff_days >= 15 & diff_days <= 21  ~ "Week 3 (15–21d)",
      diff_days >= 22 & diff_days <= 28  ~ "Week 4 (22–28d)",
      diff_days >= 29 & diff_days <= 35  ~ "Week 5 (29–35d)",
      diff_days >= 36 & diff_days <= 42  ~ "Week 6 (36–42d)",
      diff_days >= 43 & diff_days <= 49  ~ "Week 7 (43–49d)",
      diff_days >= 50 & diff_days <= 56  ~ "Week 8 (50–56d)",
      diff_days >= 57 & diff_days <= 63  ~ "Week 9 (57–63d)",
      diff_days >= 64 & diff_days <= 70  ~ "Week 10 (64–70d)",
      diff_days >= 71 & diff_days <= 77  ~ "Week 11 (71–77d)",
      diff_days >= 78 & diff_days <= 84  ~ "Week 12 (78–84d)",
      diff_days >= 85 & diff_days <= 91  ~ "Week 13 (85–91d)",
      diff_days > 91                     ~ ">13 weeks",
      TRUE                               ~ NA_character_
    )
  ) %>%
  count(week_cat, name = "n") %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  arrange(factor(
    week_cat,
    levels = c(
      "Week 1 (0–7d)","Week 2 (8–14d)","Week 3 (15–21d)","Week 4 (22–28d)",
      "Week 5 (29–35d)","Week 6 (36–42d)","Week 7 (43–49d)","Week 8 (50–56d)",
      "Week 9 (57–63d)","Week 10 (64–70d)","Week 11 (71–77d)",
      "Week 12 (78–84d)","Week 13 (85–91d)",
      ">13 weeks"
    )
  ))


#Median time till therapy 
Diagnosis_testedpatients %>%
  filter(ID, IV_iron, !is.na(iv_date)) %>%
  summarise(
    median_days = median(as.integer(iv_date - tsat_date), na.rm = TRUE),
    Q1 = quantile(as.integer(iv_date - tsat_date), 0.25, na.rm = TRUE),
    Q3 = quantile(as.integer(iv_date - tsat_date), 0.75, na.rm = TRUE)
  )



#L01-based cohort 
#Nieuwe variabele voor L01 patients met geteste patiënten 
L01_testedpatients <- L01patients %>%
  summarise(cycle_start_date = min(cycle_start_date, na.rm = TRUE), .by = person_id) %>%
  inner_join(lab_patients, by = "person_id", relationship = "many-to-many") %>%
  mutate(labo_l = tolower(labo)) %>%
  filter(
    labo_l %in% c("tsat","hb"),
    labo_datum >= cycle_start_date,
    labo_datum <= as.Date("2024-06-30")
  ) %>%
  group_by(person_id) %>%
  filter(any(labo_l == "tsat")) %>%
  summarise(
    tsat_date  = min(labo_datum[labo_l == "tsat"]),
    tsat_value = { i <- which(labo_l == "tsat" & labo_datum == tsat_date)
    labo_result[i[1]] },
    hb_date    = { d <- labo_datum[labo_l == "hb" & labo_datum <= tsat_date & labo_datum >= tsat_date - 3]
    if (length(d) == 0) as.Date(NA) else max(d) },
    hb_value   = { i <- which(labo_l == "hb" & labo_datum == hb_date)
    if (length(i) == 0) NA_real_ else labo_result[i[1]] },
    .groups = "drop"
  )


#Hb waarden niet-geteste patiënten 
L01patients %>%
  select(person_id, cycle_start_date) %>%
  mutate(cycle_start_date = as.Date(cycle_start_date)) %>%
  anti_join(L01_testedpatients %>% select(person_id), by = "person_id") %>%
  left_join(
    lab_patients %>%
      mutate(labo_datum = as.Date(labo_datum),
             labo_clean = tolower(trimws(labo))) %>%
      filter(labo_clean == "hb") %>%
      select(person_id, labo_datum, labo_result),
    by = "person_id",
    relationship = "many-to-many"
  ) %>%
  filter(
    labo_datum >= cycle_start_date,
    labo_datum <= as.Date("2024-06-30")
  ) %>%
  arrange(person_id, labo_datum) %>%
  group_by(person_id) %>%
  slice(1) %>%   # eerste Hb vanaf L01 start
  ungroup() %>%
  mutate(
    hb_cat = case_when(
      is.na(labo_result)              ~ "No Hb",
      labo_result < 5                 ~ "<5",
      labo_result >= 5  & labo_result < 6  ~ "5–5.9",
      labo_result >= 6  & labo_result < 7  ~ "6–6.9",
      labo_result >= 7  & labo_result < 8  ~ "7–7.9",
      labo_result >= 8  & labo_result < 9  ~ "8–8.9",
      labo_result >= 9  & labo_result < 10 ~ "9–9.9",
      labo_result >= 10 & labo_result < 11 ~ "10–10.9",
      labo_result >= 11 & labo_result < 12 ~ "11–11.9",
      labo_result >= 12 & labo_result < 13 ~ "12–12.9",
      labo_result >= 13 & labo_result < 14 ~ "13–13.9",
      labo_result >= 14 & labo_result < 15 ~ "14–14.9",
      labo_result >= 15 & labo_result < 16 ~ "15–15.9",
      labo_result >= 16 & labo_result < 17 ~ "16–16.9",
      labo_result >= 17 & labo_result < 18 ~ "17–17.9",
      labo_result >= 18 & labo_result < 19 ~ "18–18.9",
      labo_result >= 19 & labo_result < 20 ~ "19–19.9",
      labo_result >= 20                    ~ "≥20"
    )
  ) %>%
  count(hb_cat, name = "n") %>%
  arrange(factor(
    hb_cat,
    levels = c(
      "<5",
      "5–5.9","6–6.9","7–7.9","8–8.9","9–9.9",
      "10–10.9","11–11.9","12–12.9","13–13.9",
      "14–14.9","15–15.9","16–16.9","17–17.9",
      "18–18.9","19–19.9",
      "≥20",
      "No Hb"
    )
  ))

#Kolom toevoegen met Hb-categorie
L01_testedpatients <- L01_testedpatients %>%
  dplyr::mutate(
    hb_cat = dplyr::case_when(
      is.na(hb_value)                  ~ "No Hb",
      hb_value < 5                     ~ "<5",
      hb_value >= 5  & hb_value < 6    ~ "5–5.9",
      hb_value >= 6  & hb_value < 7    ~ "6–6.9",
      hb_value >= 7  & hb_value < 8    ~ "7–7.9",
      hb_value >= 8  & hb_value < 9    ~ "8–8.9",
      hb_value >= 9  & hb_value < 10   ~ "9–9.9",
      hb_value >= 10 & hb_value < 11   ~ "10–10.9",
      hb_value >= 11 & hb_value < 12   ~ "11–11.9",
      hb_value >= 12 & hb_value < 13   ~ "12–12.9",
      hb_value >= 13 & hb_value < 14   ~ "13–13.9",
      hb_value >= 14 & hb_value < 15   ~ "14–14.9",
      hb_value >= 15 & hb_value < 16   ~ "15–15.9",
      hb_value >= 16 & hb_value < 17   ~ "16–16.9",
      hb_value >= 17 & hb_value < 18   ~ "17–17.9",
      hb_value >= 18 & hb_value < 19   ~ "18–18.9",
      hb_value >= 19 & hb_value < 20   ~ "19–19.9",
      hb_value >= 20                   ~ "≥20"
    )
  )





       

#Kolom toevoegen met ID ja/nee
L01_testedpatients <- L01_testedpatients %>%
  dplyr::mutate(ID = tsat_value < 20)

#Kolom met IV ijzer ja/nee en datum IV ijzer 
L01_testedpatients <- L01_testedpatients %>%
  left_join(
    iron_therapy %>%
      filter(iron_therapy_category == "B03AC") %>%
      mutate(iv_date = as.Date(drug_exposure_start_date)) %>%
      select(person_id, iv_date),
    by = "person_id",
    relationship = "many-to-many"
  ) %>%
  group_by(person_id) %>%
  summarise(
    tsat_date  = first(tsat_date),
    tsat_value = first(tsat_value),
    hb_date    = first(hb_date),
    hb_value   = first(hb_value),
    hb_cat     = first(hb_cat),
    ID         = first(ID),
    
    has_iv_after_tsat = ID & any(iv_date > tsat_date, na.rm = TRUE),
    IV_iron = has_iv_after_tsat,
    
    iv_date = if_else(
      has_iv_after_tsat,
      min(iv_date[iv_date > tsat_date], na.rm = TRUE),
      as.Date(NA)
    ),
    
    .groups = "drop"
  ) %>%
  select(-has_iv_after_tsat)

#Gehele tabel
L01_testedpatients %>%
  group_by(hb_cat) %>%
  summarise(
    tested_n = n(),
    ID_n = sum(ID, na.rm = TRUE),
    ID_pct = round(100 * ID_n / tested_n, 1),
    IV_n = sum(IV_iron, na.rm = TRUE),
    IV_pct = round(100 * IV_n / ifelse(ID_n == 0, NA, ID_n), 1),
    .groups = "drop"
  ) %>%
  arrange(factor(
    hb_cat,
    levels = c(
      "<5",
      "5–5.9","6–6.9","7–7.9","8–8.9","9–9.9",
      "10–10.9","11–11.9","12–12.9","13–13.9",
      "14–14.9","15–15.9","16–16.9","17–17.9",
      "18–18.9","19–19.9",
      "≥20",
      "No Hb"
    )
  ))

#Weeks till therapy 
L01_testedpatients %>%
  filter(ID, IV_iron, !is.na(iv_date)) %>%
  mutate(
    diff_days = as.integer(iv_date - tsat_date),
    week_cat = case_when(
      diff_days >= 0  & diff_days <= 7   ~ "Week 1 (0–7d)",
      diff_days >= 8  & diff_days <= 14  ~ "Week 2 (8–14d)",
      diff_days >= 15 & diff_days <= 21  ~ "Week 3 (15–21d)",
      diff_days >= 22 & diff_days <= 28  ~ "Week 4 (22–28d)",
      diff_days >= 29 & diff_days <= 35  ~ "Week 5 (29–35d)",
      diff_days >= 36 & diff_days <= 42  ~ "Week 6 (36–42d)",
      diff_days >= 43 & diff_days <= 49  ~ "Week 7 (43–49d)",
      diff_days >= 50 & diff_days <= 56  ~ "Week 8 (50–56d)",
      diff_days >= 57 & diff_days <= 63  ~ "Week 9 (57–63d)",
      diff_days >= 64 & diff_days <= 70  ~ "Week 10 (64–70d)",
      diff_days >= 71 & diff_days <= 77  ~ "Week 11 (71–77d)",
      diff_days >= 78 & diff_days <= 84  ~ "Week 12 (78–84d)",
      diff_days >= 85 & diff_days <= 91  ~ "Week 13 (85–91d)",
      diff_days > 91                     ~ ">13 weeks",
      TRUE                               ~ NA_character_
    )
  ) %>%
  count(week_cat, name = "n") %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  arrange(factor(
    week_cat,
    levels = c(
      "Week 1 (0–7d)","Week 2 (8–14d)","Week 3 (15–21d)","Week 4 (22–28d)",
      "Week 5 (29–35d)","Week 6 (36–42d)","Week 7 (43–49d)","Week 8 (50–56d)",
      "Week 9 (57–63d)","Week 10 (64–70d)","Week 11 (71–77d)",
      "Week 12 (78–84d)","Week 13 (85–91d)",
      ">13 weeks"
    )
  ))

#median time till therapy
L01_testedpatients %>%
  filter(ID, IV_iron, !is.na(iv_date)) %>%
  summarise(
    median_days = median(as.integer(iv_date - tsat_date), na.rm = TRUE),
    Q1 = quantile(as.integer(iv_date - tsat_date), 0.25, na.rm = TRUE),
    Q3 = quantile(as.integer(iv_date - tsat_date), 0.75, na.rm = TRUE)
  )

