setwd("C:/Users/sofie/OneDrive/Bureaublad/2025-2026/Masterproef en stage/Working directory definitief")
list.files(getwd())
library(readr)
library(dplyr)
library(lubridate)
library(stringr)
library(janitor)

#Read-in diagnosis file 
diagnosishemato <- read_csv2("Diagnosis.csv", show_col_types = FALSE)

names(diagnosishemato)  
dplyr::n_distinct(diagnosishemato$person_id)


#Hematologische maligniteiten eruit halen 
diagnosishemato <- diagnosishemato |>
  mutate(
    is_hematologic = str_detect(
      str_to_lower(cancer),
      "lymphoma|leukaemia|leukemia|myeloma|hodgkin|macroglobulinemia|waldenstrom|plasma cell|multiple myeloma|plasmacytoma"
    )
  )

diagnosis_solid <- diagnosishemato |>
  filter(!is_hematologic) |>
  select(-is_hematologic)

#Ongebruikte kolommen verwijderen 
diagnosis_solid <- diagnosis_solid %>%
  select(
    -condition_source_value,
    -measurement_date,
    -height,
    -weight,
    -stage,
    -Metastasis, 
    -...14,
    -...15
  )

#Datum juist zetten 
diagnosis_solid <- diagnosis_solid |>
  mutate(condition_start_date = dmy(condition_start_date))

class(diagnosis_solid$condition_start_date)

#Leeftijd juist zetten 
diagnosis_solid <- diagnosis_solid |>           #Correct age 
  mutate(
    age_at_diagnosis = {
      d <- str_replace_all(as.character(age_at_diagnosis), "\\D", "")  
      
      yrs <- str_sub(d, 1, 2)
      
      dec6 <- str_sub(d, 3, 8)
      dec6 <- str_pad(dec6, width = 6, side = "right", pad = "0")
      
      round(as.numeric(paste0(yrs, ".", dec6)), 1)
    }
  )
summary(diagnosis_solid$age_at_diagnosis)
range(diagnosis_solid$age_at_diagnosis, na.rm = TRUE)
any(is.na(diagnosis_solid$age_at_diagnosis)) #moet FALSE zijn als bron geen missings heeft 

#controle
glimpse(diagnosis_solid)

#Nieuwe variabele maken met enkel unieke patiënten en eerste diagnose hiervan  
uniquepatients <- diagnosis_solid |>
  arrange(person_id, condition_start_date) |>
  distinct(person_id, .keep_all = TRUE)

#Cancertypes toekennen aan patiënten 
uniquepatients <- uniquepatients |>
  mutate(
    cancer_type = case_when(
      str_detect(str_to_lower(cancer), "breast|mammary") ~ "Breast",
      
      str_detect(str_to_lower(cancer), "lung|bronch|pulmon|pleura|mesothelioma") ~ "Lung",
      
      str_detect(str_to_lower(cancer),
                 "colon|rect|colorectal|cecum|caecum|ileum|jejun|duoden|small intestine|appendix|anal canal|stomach|gastric|pylorus|esoph|oesoph|pancrea|ampulla|vater|liver|hepato|bile|cholangi|gallbladder") ~ "GI",
      str_detect(str_to_lower(cancer), "neuroendocrine|carcinoid|goblet cell") ~ "GI",
      
      str_detect(str_to_lower(cancer),
                 "cervix|cervical|ovary|ovarian|endomet|uter|uterine|vagina|vaginal|vulva|vulvar|fallopian") ~ "Gynecological",
      
      str_detect(str_to_lower(cancer),
                 "prostate|bladder|renal|kidney|testis|testicular|penis|ureter|urothel") ~ "Genitourinary",
      
      str_detect(str_to_lower(cancer),
                 "glottis|supraglott|laryn|pharyn|oropharyn|hypopharyn|nasopharyn|oral|mouth|tongue|buccal|gum|retromolar|lip|nasal cavity|sinus|salivary") ~ "Head & Neck",
      
      str_detect(str_to_lower(cancer),
                 "skin|cutaneous|melanoma|basal cell|squamous cell carcinoma of skin|external ear|eyelid") ~ "Skin",
      
      str_detect(str_to_lower(cancer), "sarcoma|gastrointestinal stromal|gist|giant cell tumor") ~ "Sarcoma",
      
      str_detect(str_to_lower(cancer),
                 "brain|cns|glioma|glioblast|astrocyt|oligodend|meningi|spinal cord|acoustic nerve|pituitary") ~ "CNS",
      
      TRUE ~ "Other solid tumors"
    )
  )

uniquepatients |>
  count(cancer_type) |>
  arrange(desc(n))

any(is.na(uniquepatients$cancer_type))


#Extra kolom maken met leeftijdscategorie 
uniquepatients <- uniquepatients |>
  mutate(
    age_group = case_when(
      age_at_diagnosis < 65 ~ "18–64.9",
      age_at_diagnosis >= 65 ~ "≥65"
    )
  )
uniquepatients |>
  count(age_group)

summary(uniquepatients$age_at_diagnosis)

#read-in L01 treatment file 
L01_startstop <- read_csv2(
  "L01_startstop.csv",
  col_types = cols(
    person_id = col_double(),
    cycle_number = col_double(),
    cycle_start_date = col_character(),
    cycle_end_date_plus_3months = col_character()
  ),
  show_col_types = FALSE
) |>
  mutate(
    cycle_start_date = dmy(cycle_start_date),
    cycle_end_date_plus_3months = dmy(cycle_end_date_plus_3months)
  )
glimpse(L01_startstop)


#L01patients maken, met alle patiënten met L01 treatment en ook in uniquepatients zitten
L01patients <- uniquepatients %>%
  inner_join(
    L01_startstop %>%
      select(
        person_id,
        cycle_number,
        cycle_start_date,
        cycle_end_date_plus_3months
      ),
    by = "person_id"
  )

n_distinct(L01_startstop$person_id)
n_distinct(L01patients$person_id)

#aantal unieke patiënten in L01patients 
dplyr::n_distinct(L01patients$person_id)


#read-in lab file
lab <- read_csv2("Lab.csv", show_col_types = FALSE)

lab <- lab |>    #datum correct
  mutate(
    labo_datum = dmy(labo_datum)
  )

glimpse(lab)    #check 

lab <- read_csv2(                     #labwaarden correct zetten 
  "Lab.csv",
  col_types = cols(
    person_id   = col_double(),
    labo        = col_character(),
    labo_datum  = col_character(),
    labo_result = col_character(),
    labo_unit   = col_character()
  ),
  show_col_types = FALSE
) |>
  mutate(
    labo_datum  = dmy(labo_datum),
    labo_result = str_trim(labo_result),
    labo_result = str_replace_all(labo_result, ",", "."),
    
    # behoud: cijfers + 1e punt + rest; verwijder daarna extra punten in het decimale stuk
    labo_result = {
      x <- labo_result
      # als er meerdere punten zijn: splits op de eerste punt
      has_dot <- str_detect(x, fixed("."))
      before  <- ifelse(has_dot, str_split_fixed(x, fixed("."), 2)[,1], x)
      after   <- ifelse(has_dot, str_split_fixed(x, fixed("."), 2)[,2], "")
      after   <- str_replace_all(after, fixed("."), "")  # extra punten weg
      x_clean <- ifelse(has_dot, paste0(before, ".", after), before)
      suppressWarnings(as.numeric(x_clean))
    },
    labo_result = round(labo_result, 2)
  )

sum(is.na(lab$labo_result))
mean(is.na(lab$labo_result))

glimpse(lab)

#Enkel labwaarden van unique patients behouden 
lab_patients <- lab %>%
  semi_join(uniquepatients, by = "person_id")


#outliers verwijderen
lab_patients <- lab_patients %>%
  filter(
    !(
      (str_to_lower(labo) == "hb"   & (labo_result < 4  | labo_result > 25)) |
        (str_to_lower(labo) == "tsat" & (labo_result < 0  | labo_result > 100))
    )
  )


#Read-in iron therapy file 
iron_therapy <- read_csv2(
  "Iron_therapy .csv",
  show_col_types = FALSE
) |>
  clean_names() |>
  mutate(
    drug_exposure_start_date = dmy(drug_exposure_start_date)
  )
glimpse(iron_therapy)


#Read-in RBC transfusion file 
RBC_transfusion <- read_csv2(
  "Rbc_transfusion .csv",
  col_types = cols(
    person_id = col_double(),
    procedure_date = col_character(),
    concept_name = col_character(),
    first = col_character(),
    condition_start_date = col_character()
  ),
  show_col_types = FALSE
) |>
  mutate(
    procedure_date = dmy(procedure_date),
    first = dmy(first),
    condition_start_date = dmy(condition_start_date)
  )
glimpse(RBC_transfusion)




