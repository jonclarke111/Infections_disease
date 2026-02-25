
rm(list=ls())

### Required packages - install if missing and load (all) ###

required_packages <- c("tidyverse",
                       "stringr",
                       "purrr",
                       "rlang")

for (package in required_packages) {
  if (!requireNamespace(package, quietly = TRUE)) {
    install.packages(package)
  }
  library(package, character.only = TRUE)
}

### External data sources ####

path_0  <-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Data meta/"
path_1  <-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Data dictionaries/"
path_2  <-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Data coding files/"
path_3  <-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Text files/"
path_4  <-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Participant withdrawals/"
path_9  <-"K:/kadoorie/Staff_Folders/JonathanC/Projects/Infections 2/Results/"
path_11 <-"K:/kadoorie/Staff_Folders/JonathanC/Projects/Infections 2/Tables_figures/"

### Internal data sources ####

path_5  <-"Data/Raw_data_ukb/"
path_6  <-"Data/Raw_data_ckb/"
path_7  <-"Data/Project_data_all/"
path_8  <-"Results/"
path_10 <-"Tables_figures/"

centre_code <- read.table(file = paste0(path_2, 'coding10.tsv'), sep = '\t', header = TRUE)

data_censoring <- readRDS(paste0(path_5,"data_ukb_censoring.rds"))

data_censoring <- data_censoring %>% 
  dplyr::rename(index_of_multiple_deprivation_england        = index_of_multiple_deprivation_england.0.0,
                index_of_multiple_deprivation_scotland       = index_of_multiple_deprivation_scotland.0.0,
                index_of_multiple_deprivation_wales          = index_of_multiple_deprivation_wales.0.0,
                study_date                                   = date_of_attending_assessment_centre.0.0, 
                assessment_centre                            = uk_biobank_assessment_centre.0.0,
                reason_lost_to_follow_up                     = reason_lost_to_follow_up.0.0,
                date_lost_to_follow_up                       = date_lost_to_follow_up.0.0,
                date_of_death                                = date_of_death.0.0,
                cause_of_death                               = underlying_primary_cause_of_death_icd10.0.0)

### Create death endpoint ####

data_censoring <- data_censoring %>% mutate(death_ep = ifelse(is.na(date_of_death),0,1))

table(data_censoring$death_ep,useNA="ifany") # QC check

### Create censoring date (in strict priority order) ####

data_censoring <- data_censoring %>%
  mutate(
    end_date = coalesce(as.Date(date_lost_to_follow_up),                             # Priority 1: lost to follow-up

                        as.Date(date_of_death),                                      # Priority 2: death
      
      case_when(                                                                     # Priority 3: study end by IMD country
        !is.na(index_of_multiple_deprivation_wales)    ~ as.Date("2022-05-31"),      # (cancer registry only 2016-12-31)
        !is.na(index_of_multiple_deprivation_scotland) ~ as.Date("2022-08-31"),      # (cancer registry only 2021-11-31)
        !is.na(index_of_multiple_deprivation_england)  ~ as.Date("2022-10-31"),      # (cancer registry only 2020-12-31)
        TRUE ~ NA_Date_
      ),
      
      case_when(                                                                     # Priority 4: study end by assessment centre
        assessment_centre %in% c(11003, 11022, 11023) ~ as.Date("2022-05-31"),       # Wales      (cancer registry only 2016-12-31)   
        assessment_centre %in% c(11004, 11005)        ~ as.Date("2022-08-31"),       # Scotland   (cancer registry only 2021-11-31)
        TRUE ~ NA_Date_
      ),
                                                                                     # Priority 5: default (England)
      as.Date("2022-10-31")                                                          # (cancer registry only 2020-12-31)
    )
  )

data_censoring <- data_censoring %>% mutate(imd_country=case_when(                                                                    
  !is.na(index_of_multiple_deprivation_wales)    ~ 0,     
  !is.na(index_of_multiple_deprivation_scotland) ~ 1,      
  !is.na(index_of_multiple_deprivation_england)  ~ 2,      
  TRUE                                           ~ 3))

table(data_censoring$imd_country,useNA="ifany")        

summary(data_censoring$end_date)          # QC check
summary(data_censoring$date_of_death)     # QC check

data_censoring <- data_censoring %>%
  mutate(date_of_death = if_else(death_ep == 1,as.Date(date_of_death),as.Date(end_date)))

summary(data_censoring$date_of_death)     # QC check

### Import outcomes ####

tab_outcomes<-readRDS(paste0(path_5,"ukb_outcomes.rds"))

### Create underlying cause of death variables ####

for (i in seq_len(nrow(tab_outcomes))) {

outcome <- tab_outcomes$outcome[i]                                                      # Specify outcome  
icd10   <- paste0("^",str_replace_all(tab_outcomes$icd10_codes[i], ";\\s*", "|^"))      # Specify ICD10 outcome codes
  
data_censoring[[paste0(outcome, "_du")]] <- 0L                                          # Initialise incident outcome
  
death_idx <- data_censoring$death_ep==1 &                                                          # Positions where any code is present 
             grepl(icd10, data_censoring$cause_of_death)                                           # Positions that match outcome code
            
data_censoring[[paste0(outcome, "_du")]][death_idx] <- 1L                           # Positions where death_idx is TRUE re-coded to 1 

message(paste0(outcome, "_du"))
print(table(data_censoring[[paste0(outcome, "_du")]], useNA = "ifany"))

}

saveRDS(data_censoring,paste0(path_7,"data_ukb_censoring_all_x.rds"))

rm(centre_code)

############################################### HEALTH RELATED OUTCOMES - CANCER REGISTRY ##################################################

# Import cancer registery data & merge with censoring data 

data_cr <- readRDS(paste0(path_5, "data_ukb_cr.rds")) %>% left_join(data_censoring, by = "eid.")

# IDENTIFY CANCER REGISTRY COLUMNS

icd10_cols  <- grep("^type_of_cancer_icd10\\.", names(data_cr), value = TRUE)         # 40006 ICD-10: Diagnoses (MULTI-CATEGORICAL)
date10_cols <- grep("^date_of_cancer_diagnosis\\.", names(data_cr), value = TRUE)     # 40005 ICD-10: Date of diagnoses (MULTI-CATEGORICAL) 
icd9_cols   <- grep("^type_of_cancer_icd9\\.",  names(data_cr), value = TRUE)         # 40013 ICD-9:  Diagnoses (MULTI-CATEGORICAL)

stopifnot(length(icd10_cols) == length(date10_cols))

# Loop over all outcomes

for (i in seq_len(nrow(tab_outcomes))) {

outcome <- tab_outcomes$outcome[i]                                                      # Specify outcome
icd10   <- paste0("^",str_replace_all(tab_outcomes$icd10_codes[i], ";\\s*", "|^"))      # Specify ICD10 outcome codes
icd9    <- paste0("^",str_replace_all(tab_outcomes$icd9_codes[i], ";\\s*", "|^"))       # Specify ICD9 outcome codes
  
data_cr[[paste0(outcome, "_inc_cr")]]      <- 0L                                        # Initialise incident outcome
data_cr[[paste0(outcome, "_prev_cr")]]     <- 0L                                        # Initialise prevalent outcome
data_cr[[paste0(outcome, "_inc_date_cr")]] <- as.Date(NA)                               # Initialise incident outcome date 
  
# Prevalent — ICD10 outcome
 
  for (j in seq_along(icd10_cols)) {

icd10_code <- data_cr[[icd10_cols[j]]]                    # Column with icd10 codes
icd10_date <- data_cr[[date10_cols[j]]]                   # Column with icd10 dates
    
prev_idx <- !is.na(icd10_code) &                          # Code is available 
            !is.na(icd10_date) &                          # Date is available
             grepl(icd10, icd10_code) &                   # Positions that match outcome code
             icd10_date <= data_cr$study_date             # Positions where outcome date <= study date 

data_cr[[paste0(outcome, "_prev_cr")]][prev_idx] <- 1L    # Positions where icd10_prev is TRUE re-coded to 1 

  }
  
# Prevalent — ICD9 outcome
 
  for (j in seq_along(icd9_cols)) {
    
icd9_code    <- data_cr[[icd9_cols[j]]]                   # Column with icd9 codes

prev_idx <- !is.na(icd9_code) &                           # Code is available 
             grepl(icd9, icd9_code)                       # Positions that match outcome code

data_cr[[paste0(outcome, "_prev_cr")]][prev_idx] <- 1L    # Positions where icd9_prev is TRUE re-coded to 1 (updated from icd10 prevalent var)


  }
  
# Incident — ICD10 outcome (exclude prevalent at baseline)
 
  for (j in seq_along(icd10_cols)) {
    
icd10_code <- data_cr[[icd10_cols[j]]]                   # Column with icd10 codes
icd10_date <- data_cr[[date10_cols[j]]]                  # Column with icd10 dates
    
inc_idx <- !is.na(icd10_code) &                          # Code is available 
           !is.na(icd10_date) &                          # Date is available
           grepl(icd10, icd10_code) &                    # Positions that match outcome code
           icd10_date > data_cr$study_date     &        # Positions where outcome date > study date 
           data_cr[[paste0(outcome, "_prev_cr")]] == 0  # Positions with no prevalent outcome at or before baseline
    
data_cr[[paste0(outcome, "_inc_cr")]][inc_idx] <- 1L     # Positions where icd10_inc is TRUE re-coded to 1 

message(paste0(outcome, "_prev_cr"))                     # QC check
print(table(data_cr[[paste0(outcome, "_prev_cr")]]))
message(paste0(outcome, "_inc_cr"))
print(table(data_cr[[paste0(outcome, "_inc_cr")]]))      
    
# Incident ICD10 date (Assign date and update to keep earliest diagnosis date)

updated_date <- inc_idx & 
                (is.na(data_cr[[paste0(outcome, "_inc_date_cr")]]) | icd10_date < data_cr[[paste0(outcome, "_inc_date_cr")]])
    
data_cr[[paste0(outcome, "_inc_date_cr")]][updated_date] <- icd10_date[updated_date]  # Position of updated date meeting required criteria
  }
  
# Replace missing dates with censoring date

data_cr[[paste0(outcome, "_inc_date_cr")]][is.na(data_cr[[paste0(outcome, "_inc_date_cr")]])] <- data_cr$end_date[is.na(data_cr[[paste0(outcome, "_inc_date_cr")]])]

}

data_cr <- data_cr %>% select(eid., ends_with("_inc_cr"),ends_with("_inc_date_cr"),ends_with("_prev_cr"))

saveRDS(data_cr, paste0(path_7, "data_ukb_cr_all_x.rds"))

############################################ HEALTH RELATED OUTCOMES - HOSPITAL INPATIENT ###############################################

data_hes <- readRDS(paste0(path_5, "data_ukb_hes.rds")) %>% left_join(data_censoring, by = "eid.")

icd10_cols  <- grep("^diagnoses_icd10\\.0\\.", names(data_hes), value = TRUE)
date10_cols <- grep("^date_of_first_in_patient_diagnosis_icd10\\.0\\.", names(data_hes), value = TRUE)
icd9_cols   <- grep("^diagnoses_icd9\\.0\\.",  names(data_hes), value = TRUE)
date9_cols  <- grep("^date_of_first_in_patient_diagnosis_icd9\\.0\\.",  names(data_hes), value = TRUE)

stopifnot(length(icd10_cols) == length(date10_cols))                 
stopifnot(length(icd9_cols)  == length(date9_cols))                 

for (i in seq_len(nrow(tab_outcomes))) {
  
outcome       <- tab_outcomes$outcome[i]                             # Specify outcome
icd10 <- paste0("^", str_replace_all(tab_outcomes$icd10_codes[i], ";\\s*", "|^"))    # Specify ICD10 outcome codes
icd9  <- paste0("^", str_replace_all(tab_outcomes$icd9_codes[i],  ";\\s*", "|^"))    # Specify ICD9 outcome codes
  
data_hes[[paste0(outcome, "_prev_hes")]]      <- 0L                  # Initialise prevalent outcome
data_hes[[paste0(outcome, "_inc_hes")]]       <- 0L                  # Initialise incident outcome
data_hes[[paste0(outcome, "_inc_date_hes")]]  <- as.Date(NA)         # Initialise incident outcome date

  for (j in seq_along(icd10_cols)) {
    
code <- data_hes[[icd10_cols[j]]]                                    # Column with icd10 codes
date <- as.Date(data_hes[[date10_cols[j]]])                          # Column with icd10 dates
    
prev_idx <- !is.na(code) &                                           # Code is available 
            !is.na(date) &                                           # Date is available 
            grepl(icd10, code) &                                     # Positions that match outcome code
            date <= data_hes$study_date                              # Positions where outcome date <= study date 
    
data_hes[[paste0(outcome,"_prev_hes")]][prev_idx] <- 1L              # Positions where icd10_prev is TRUE re-coded to 1
  }
  
  for (j in seq_along(icd9_cols)) {
    
code <- data_hes[[icd9_cols[j]]]                                     # Column with icd9 codes
date <- as.Date(data_hes[[date9_cols[j]]])                           # Column with icd9 dates
    
prev_idx <- !is.na(code) &                                           # Code is available                                
            !is.na(date) &                                           # Date is available                                 
            grepl(icd9, code) &                                      # Positions that match outcome code
            date <= data_hes$study_date                              # Positions where outcome date <= study date 
    
data_hes[[paste0(outcome,"_prev_hes")]][prev_idx] <- 1L              # Positions where icd10_prev is TRUE re-coded to 1
  }
  
message(outcome, " prevalent")
print(table(data_hes[[paste0(outcome,"_prev_hes")]]))

  for (j in seq_along(icd10_cols)) {
    
code <- data_hes[[icd10_cols[j]]]                                     # Column with icd10 codes
date <- as.Date(data_hes[[date10_cols[j]]])                           # Column with icd10 dates
    
inc_idx <- !is.na(code) &                                             # Code is available 
           !is.na(date) &
           grepl(icd10, code) &
           date > data_hes$study_date  &
           data_hes[[paste0(outcome, "_prev_hes")]] == 0
    
data_hes[[paste0(outcome,"_inc_hes")]][inc_idx] <- 1L
    
update_date <- inc_idx & 
      (is.na(data_hes[[paste0(outcome, "_inc_date_hes")]]) | date < data_hes[[paste0(outcome, "_inc_date_hes")]])
    
data_hes[[paste0(outcome, "_inc_date_hes")]][update_date] <- date[update_date]
  }
  
  for (j in seq_along(icd9_cols)) {
    
code <- data_hes[[icd9_cols[j]]]
date <- as.Date(data_hes[[date9_cols[j]]])
    
inc_idx <- !is.na(code) &
           grepl(icd9, code) &
           !is.na(date) &
           date > data_hes$study_date   &
           data_hes[[paste0(outcome, "_prev_hes")]] == 0

data_hes[[paste0(outcome, "_inc_hes")]][inc_idx] <- 1L
    
update_date <- inc_idx &
               (is.na(data_hes[[paste0(outcome, "_inc_date_hes")]]) |date < data_hes[[paste0(outcome, "_inc_date_hes")]])
    
data_hes[[paste0(outcome, "_inc_date_hes")]][update_date] <- date[update_date]
  }
  
idx_na <- is.na(data_hes[[paste0(outcome, "_inc_date_hes")]])
data_hes[[paste0(outcome, "_inc_date_hes")]][idx_na] <- data_hes$end_date[idx_na]
  
  message(outcome,"_inc_hes")
  print(table(data_hes[[paste0(outcome, "_inc_hes")]]))
} 

data_hes <- data_hes %>% select(eid., ends_with("_prev_hes"), ends_with("_inc_hes"),ends_with("_inc_date_hes"))

saveRDS(data_hes, paste0(path_7, "data_ukb_hes_all_x.rds"))

############################################## ALGORITHMICALLY DEFINED OUTCOMES ################################################### 

data_censoring <-data_censoring %>% select(eid.,study_date,end_date)

data_alg <- readRDS(paste0(path_5, "data_ukb_alg.rds")) %>% left_join(data_censoring, by = "eid.")

for(ii in names(data_alg)) {

print(max(data_alg[[ii]][!is.na(data_alg[[ii]])]))

}

names(data_alg)<-str_remove_all(names(data_alg), "_report|\\.0\\.0$")

for (ii in grep("^date_of_", names(data_alg), value = TRUE)) {
  
  disease <- str_remove(ii, "^date_of_")
  
  data_alg <- data_alg %>%
    mutate(
      after_study = !is.na(.data[[ii]]) & .data[[ii]] > study_date,
      !!paste0(disease, "_inc_alg")      := if_else(after_study, 1L, 0L),
      !!paste0(disease, "_prev_alg")     := if_else(!is.na(.data[[ii]]) & !after_study, 1L, 0L),
      !!paste0(disease, "_inc_date_alg") := if_else(after_study, .data[[ii]], end_date)
    ) %>%
    select(-after_study)  # Remove temporary column
}

data_alg <- data_alg %>% select(eid., ends_with("_inc_alg"), ends_with("_inc_date_alg"), ends_with("_prev_alg"))

saveRDS(data_alg,paste0(path_7,"data_ukb_alg_all.rds"))

#################################################### BASELINE DATA ##################################################################

data<-readRDS(paste0(path_5,"data_ukb_base.rds"))

# Rename single (first occurrence) variables 

data<-data %>% 
  rename(sex                                                 = sex.0.0,
         ethnicity                                           = ethnic_background.0.0,
         age                                                 = age_when_attended_assessment_centre.0.0,                    ####
         smoking_status                                      = smoking_status.0.0,
         alcohol_status                                      = alcohol_drinker_status.0.0,
         current_number_of_cigs_daily                        = number_of_cigarettes_currently_smoked_daily_current_cigarette_smokers.0.0,
         bmi                                                 = body_mass_index_bmi.0.0,
         index_of_multiple_deprivation_townsend              = townsend_deprivation_index_at_recruitment.0.0,              ####
         hsv1_pp                                             = hsv_1_seropositivity_for_herpes_simplex_virus_1.0.0, 
         hsv1_gg                                             = onegg_antigen_for_herpes_simplex_virus_1.0.0,   
         hsv2_pp                                             = hsv_2_seropositivity_for_herpes_simplex_virus_2.0.0,  
         hsv2_mggunique                                      = twomgg_unique_antigen_for_herpes_simplex_virus_2.0.0, 
         hhv6_pp                                             = hhv_6_overall_seropositivity_for_human_herpesvirus_6.0.0,          
         hhv6a_pp                                            = hhv_6a_seropositivity_for_human_herpesvirus_6.0.0,  
         hhv6b_pp                                            = hhv_6b_seropositivity_for_human_herpesvirus_6.0.0, 
         hhv6_ie1a                                           = ie1a_antigen_for_human_herpesvirus_6.0.0,                          
         hhv6_ie1b                                           = ie1b_antigen_for_human_herpesvirus_6.0.0,                          
         hhv6_p101k                                          = p101_k_antigen_for_human_herpesvirus_6.0.0,                       
         hhv7_pp                                             = hhv_7_seropositivity_for_human_herpesvirus_7.0.0,  
         hhv7_u14                                            = u14_antigen_for_human_herpesvirus_7.0.0,                    ####
         vzv_pp                                              = vzv_seropositivity_for_varicella_zoster_virus_.0.0,  
         vzv_gegi                                            = ge_gi_antigen_for_varicella_zoster_virus_.0.0,    
         ebv_pp                                              = ebv_seropositivity_for_epstein_barr_virus.0.0,   
         ebv_vcap18                                          = vca_p18_antigen_for_epstein_barr_virus.0.0,                        
         ebv_ebna1                                           = ebna_1_antigen_for_epstein_barr_virus.0.0,                         
         ebv_zebra                                           = zebra_antigen_for_epstein_barr_virus.0.0,                          
         ebv_ead                                             = ea_d_antigen_for_epstein_barr_virus.0.0, 
         cmv_pp                                              = cmv_seropositivity_for_human_cytomegalovirus.0.0,   
         cmv_pp150n                                          = pp150_nter_antigen_for_human_cytomegalovirus.0.0,                  
         cmv_pp52                                            = pp_52_antigen_for_human_cytomegalovirus.0.0,                       
         cmv_pp28                                            = pp_28_antigen_for_human_cytomegalovirus.0.0, 
         bkv_pp                                              = bkv_seropositivity_for_human_polyomavirus_bkv.0.0,
         bk_vp1                                              = bk_vp1_antigen_for_human_polyomavirus_bkv.0.0,                       
         jcv_pp                                              = jcv_seropositivity_for_human_polyomavirus_jcv.0.0,
         jc_vp1                                              = jc_vp1_antigen_for_human_polyomavirus_jcv.0.0,                       
         mcv_pp                                              = mcv_seropositivity_for_merkel_cell_polyomavirus.0.0,
         mc_vp1                                              = mc_vp1_antigen_for_merkel_cell_polyomavirus.0.0,
         htlv1_pp                                            = htlv_1_seropositivity_for_human_t_lymphotropic_virus_1.0.0,                           
         htlv1_gag                                           = htlv_1_gag_antigen_for_human_t_lymphotropic_virus_1.0.0,           
         htlv1_env                                           = htlv_1_env_antigen_for_human_t_lymphotropic_virus_1.0.0,               
         hiv_pp                                              = hiv_1_seropositivity_for_human_immunodeficiency_virus.0.0,   
         hiv_gag                                             = hiv_1_gag_antigen_for_human_immunodeficiency_virus.0.0,            
         hiv_env                                             = hiv_1_env_antigen_for_human_immunodeficiency_virus.0.0,               
         kshv_pp                                             = kshv_seropositivity_for_kaposis_sarcoma_associated_herpesvirus.0.0,                     
         kshv_lana                                           = lana_antigen_for_kaposis_sarcoma_associated_herpesvirus.0.0,       
         kshv_k81                                            = k81_antigen_for_kaposis_sarcoma_associated_herpesvirus.0.0,     
         hbv_pp                                              = hbv_seropositivity_for_hepatitis_b_virus.0.0,
         hbv_hbc	                                           = hbc_antigen_for_hepatitis_b_virus.0.0,  
         hbv_hbe                                             = hbe_antigen_for_hepatitis_b_virus.0.0, 
         hcv_pp                                              = hcv_seropositivity_for_hepatitis_c_virus.0.0,
         hcv_core	                                           = core_antigen_for_hepatitis_c_virus.0.0,  
         hcv_ns3                                             = ns3_antigen_for_hepatitis_c_virus.0.0,  
         hpv16_pp                                            = hpv_16_definition_i_seropositivity_for_human_papillomavirus_type_16.0.0,
         hpv16_pp_x                                          = hpv_16_definition_ii_seropositivity_for_human_papillomavirus_type_16.0.0,
         hpv16_l1	                                           = l1_antigen_for_human_papillomavirus_type_16.0.0, 
         hpv16_e6	                                           = e6_antigen_for_human_papillomavirus_type_16.0.0, 
         hpv16_e7	                                           = e7_antigen_for_human_papillomavirus_type_16.0.0, 
         hpv18_pp  	                                         = hpv_18_seropositivity_for_human_papillomavirus_type_18.0.0,
         hpv18_l1	                                           = l1_antigen_for_human_papillomavirus_type_18.0.0,
         tgondii_pp                                          = t_gondii_seropositivity_for_toxoplasma_gondii.0.0,   
         tgondii_p22trunc                                    = p22_antigen_for_toxoplasma_gondii.0.0,                                                       
         tgondii_sag1d1                                      = sag1_antigen_for_toxoplasma_gondii.0.0,                    
         hpylori_pp	                                         = h_pylori_definition_i_seropositivity_for_helicobacter_pylori.0.0,
         hpylori_pp_x                                        = h_pylori_definition_ii_seropositivity_for_helicobacter_pylori.0.0,
         hpylori_cagan                                       = caga_antigen_for_helicobacter_pylori.0.0,   
         hpylori_vacac                                       = vaca_antigen_for_helicobacter_pylori.0.0, 
         hpylori_hp1564	                                     = omp_antigen_for_helicobacter_pylori.0.0,
         hpylori_groel 	                                     = groel_antigen_for_helicobacter_pylori.0.0,  
         hpylori_catalase                                    = catalase_antigen_for_helicobacter_pylori.0.0,
         hpylori_urea                                   	   = urea_antigen_for_helicobacter_pylori.0.0,
         ctrachomatis_pp                                     = c_trachomatis_definition_i_seropositivity_for_chlamydia_trachomatis.0.0, 
         ctrachomatis_pp_x                                   = c_trachomatis_definition_ii_seropositivity_for_chlamydia_trachomatis.0.0,
         ctrachomatis_mpd                                    = momp_d_antigen_for_chlamydia_trachomatis.0.0,                         
         ctrachomatis_mpa                                    = momp_a_antigen_for_chlamydia_trachomatis.0.0,                        
         ctrachomatis_tdf1                                   = tarp_d_f1_antigen_for_chlamydia_trachomatis.0.0,                   
         ctrachomatis_tdf2                                   = tarp_d_f2_antigen_for_chlamydia_trachomatis.0.0,                                     
         ctrachomatis_porb                                   = porb_antigen_for_chlamydia_trachomatis.0.0,  
         ctrachomatis_pgp3                                   = pgp3_antigen_for_chlamydia_trachomatis.0.0
   )

### Import prepared multiplex meta data ####

tab_meta<-readRDS(paste0(path_5,"ukb_multiplex_cancer_case_cohort_meta.rds"))

### Define seropositivity for each antigen ####

for(ii in tab_meta$pathogen_antigen) {data[[paste0(ii,"_ap")]]<-ifelse(data[[ii]]>as.numeric(tab_meta[tab_meta$pathogen_antigen==ii,"proposed_cutoff"]),1,0)}

data <- data  %>% mutate(across(grep("_pp$",names(data),value=TRUE), ~ as.numeric(.) - 1))

# Create log transformed antigen variables 

antigens <- grep("_ap$",names(data),value=TRUE)                                           # Select sero-positive antigen variables
antigens <- unique(str_remove_all(grep("_ap$",antigens,value=TRUE),"_ap"))                # Select antigen mfi variables from dataset

data[paste0(antigens, "_log")] <- lapply(data[antigens], function(x) log(x + 1))          # Log (natural) transform mfi values and rename

lapply(data[paste0(antigens,"_log")], summary)

# Create quintile categorised antigen variables

antigens <- grep("_log$",names(data),value=TRUE)                                           # Select log transformed antigen variables  
data     <- data %>% mutate(across(all_of(antigens), ~ ntile(., 5), .names = "{.col}_q"))  # Categorise into quintiles

lapply(data[paste0(antigens,"_q")], table)

### Derive baseline variables ####

table(data$sex)
table(data$age)
table(data$smoking_status,useNA="ifany")
table(data$alcohol_status,useNA="ifany")

data <- data %>% mutate(pathogen_index      = rowSums(across(c(hsv1_pp, hsv2_pp, vzv_pp, ebv_pp, cmv_pp, hhv6_pp, hhv7_pp)),na.rm=TRUE),
                        age                 = as.numeric(age),
                        age_cat5            = ifelse(age<=39,0,ifelse(age<=49,1,ifelse(age<=59,2,ifelse(age<=69,3,4)))),
                        sex                 = ifelse(sex=="Female",1,0),
                        ever_reg_smoker     = ifelse(smoking_status %in% c("Current","Previous"),1,0),                                                                            
                        ever_reg_smoker_m   = ever_reg_smoker,
                        ever_reg_smoker_f   = ever_reg_smoker,
                        ever_reg_alcohol    = ifelse(alcohol_status %in% c("Current","Previous"),1,0),                                              
                        ever_reg_alcohol_m  = ever_reg_alcohol,
                        ever_reg_alcohol_f  = ever_reg_alcohol) 

table(data$pathogen_index,useNA="ifany")
table(data$sex,useNA="ifany")
table(data$age,useNA="ifany")
table(data$age_cat5,useNA="ifany")
table(data$ever_reg_smoker,useNA="ifany")
table(data$ever_reg_alcohol,useNA="ifany")

# Family history of cancer - 4 available (Breast, Prostate, Lung, Bowel)

family_history<-read.table(file = paste0(path_2, 'coding1010.tsv'), sep = '\t', header = TRUE)

data$mother_cancer<-0
unique(data$illnesses_of_mother.0.0)
illnesses<-grep("illnesses_of_mother",names(data),value=TRUE)
for(i in illnesses) {
  data$mother_cancer[data[[paste0(i)]] %in% c("Breast cancer","Bowel cancer","Lung cancer")]<-1
  print(table(data$mother_cancer))
}
data$father_cancer<-0
unique(data$illnesses_of_father.0.0)
illnesses<-grep("illnesses_of_father",names(data),value=TRUE)
for(i in illnesses) {
  data$father_cancer[data[[paste0(i)]] %in% c("Bowel cancer","Prostate cancer","Lung cancer")]<-1
  print(table(data$father_cancer))
}
data$siblings_cancer<-0
unique(data$illnesses_of_siblings.0.0)
illnesses<-grep("illnesses_of_siblings",names(data),value=TRUE)
for(i in illnesses) {
  data$siblings_cancer[data[[paste0(i)]] %in% c("Breast cancer","Bowel cancer","Prostate cancer","Lung cancer")]<-1
  print(table(data$siblings_cancer))
}

data$family_cancer<-ifelse(data$mother_cancer==1|data$father_cancer==1|data$siblings_cancer==1,1,0)
table(data$family_cancer,useNA="ifany")

### SELF REPORTED ILLNESSES ####

### Self-reported - cancer ####

tab_cancer_sr<-read.table(file = paste0(path_2, 'coding3.tsv'), sep = '\t', header = TRUE)
write.csv(tab_cancer_sr,paste0(path_2,"ukb_cancer_sr.csv"))

for(i in 1:nrow(tab_outcomes)){
  
  code <- switch(tab_outcomes$outcome[i], 
                 all_cancer                               = c(1001:1088),  
                 oral_cancer                              = c(1004),       
                 oesophageal_cancer                       = c(1017), 
                 stomach_cancer                           = c(1018),
                 colectoral_cancer                        = c(1022,1023),  
                 liver_cancer                             = c(1024),    
                 pancreatic_cancer                        = c(1026),
                 lung_cancer                              = c(1001),
                 melanoma_cancer                          = c(1059),   
                 breast_cancer                            = c(1002), 
                 cervix_cancer                            = c(1041),     
                 endometrium_cancer                       = c(1040), 
                 ovarian_cancer                           = c(1039),    
                 prostate_cancer                          = c(1044),
                 bladder_cancer                           = c(1035), 
                 brain_cancer                             = c(1032),
                 lymphoma_cancer                          = c(1047),
                 leukaemia_cancer                         = c(1048),
                 NULL)     
  
  data[[paste0(tab_outcomes$outcome[i], "_prev_cancer_sr")]] <- 0
  
  if (!is.null(code)) {for(ii in 0:(length(grep("cancer_code_self_reported", names(data))) - 1)) {
      data[[paste0(tab_outcomes$outcome[i], "_prev_cancer_sr")]][data[[paste0("cancer_code_self_reported.0.", ii)]] %in% code] <- 1
      
      print(table(data[[paste0(tab_outcomes$outcome[i], "_prev_cancer_sr")]], useNA = "ifany"))
    }
  }
}

### Self-reported - Non-cancer illness ####

tab_non_cancer_sr<-read.table(file = paste0(path_2, 'coding6.tsv'), sep = '\t', header = TRUE)
write.csv(tab_non_cancer_sr,paste0(path_2,"ukb_non_cancer_sr.csv"))

for (i in 1:nrow(tab_outcomes)) {
  
  code <- switch(tab_outcomes$outcome[i],
                 
                 myocardial_infarction        = c(1075),
                 pulmonary_heart_disease      = c(1066),
                 cardiac_arrhythmia           = c(1077),
                 heart_failure                = c(1076),
                 intracerebral_haemorrhage    = c(1491),
                 ischaemic_stroke             = c(1081,1082),
                 pneumonia                    = c(1398),
                 copd                         = c(1112),
                 asthma                       = c(1111),
                 diabetes                     = c(1220),
                 chronic_liver_diseases       = c(1158,1604),
                 chronic_kidney_diseases      = c(1519,1405,1427,1192:1197),
                 rheumatoid_arthritis         = c(1464),
                 osteoporosis                 = c(1309),
                 mental_behavioural_disorders = c(1243,1286:1291),
                 schizophrenia                = c(1289),
                 diseases_nervous_system      = c(1244:1267),
                 vascular_dementia            = c(1263),
                 alzheimer_dementia           = c(1263),
                 other_dementia               = c(1263),
                 all_cause_parkinsonism       = c(1262),
                 macular_degeneration         = c(1528),
                 NULL)
  
  data[[paste0(tab_outcomes$outcome[i], "_prev_non_cancer_sr")]] <- 0
  
  if (!is.null(code)) {for(ii in 0:(length(grep("non_cancer_illness_code_self_reported", names(data))) - 1)) {
    data[[paste0(tab_outcomes$outcome[i], "_prev_non_cancer_sr")]][data[[paste0("non_cancer_illness_code_self_reported.0.", ii)]] %in% code] <- 1
    
    print(table(data[[paste0(tab_outcomes$outcome[i], "_prev_non_cancer_sr")]], useNA = "ifany"))
  }
 }
}

saveRDS(data,paste0(path_7,"data_ukb_base_all.rds"))

rm(list = ls())

data_censoring<-readRDS(paste0(path_7,"data_ukb_censoring_all.rds"))
data_cr       <-readRDS(paste0(path_7,"data_ukb_cr_all.rds"))
data_hes      <-readRDS(paste0(path_7,"data_ukb_hes_all.rds"))
data_alg     <-readRDS(paste0(path_7,"data_ukb_alg_all.rds"))
data_base     <-readRDS(paste0(path_7,"data_ukb_base_all.rds"))

tab_outcomes<-readRDS(paste0(path_5,"ukb_outcomes.rds"))

### Merge data ####

data_list <- list(data_censoring,
                  data_cr,
                  data_hes,
                  data_alg,
                  data_base)      

data<- data_list %>% reduce(inner_join, by='eid.')

rm(data_censoring)
rm(data_hes)
rm(data_cr)
rm(data_alg)
rm(data_base)
rm(data_list)


### Create composite prevalent and incident outcomes across multiple sources (CR, HES, Death and self-reported) ####

for(ii in tab_outcomes$outcome){
  
  prev_cr            <- sym(paste0(ii, "_prev_cr"))
  prev_hes           <- sym(paste0(ii, "_prev_hes"))
  prev_cancer_sr     <- sym(paste0(ii, "_prev_cancer_sr"))
  prev_non_cancer_sr <- sym(paste0(ii, "_prev_non_cancer_sr"))
  inc_cr             <- sym(paste0(ii, "_inc_cr"))
  inc_hes            <- sym(paste0(ii, "_inc_hes"))
  du                 <- sym(paste0(ii, "_du"))
  inc_date_cr        <- sym(paste0(ii, "_inc_date_cr"))
  inc_date_hes       <- sym(paste0(ii, "_inc_date_hes"))
  date_of_death      <- sym(paste0("date_of_death"))
  
  data <- data %>% mutate(!!paste0(ii,"_prev") := case_when(!!prev_cr  == 1 | 
                                                            !!prev_hes == 1 |
                                                            !!prev_cancer_sr  == 1 | 
                                                            !!prev_non_cancer_sr  == 1  ~ 1, TRUE ~ 0),
                          !!paste0(ii,"_inc")  := case_when(!!inc_cr  == 1 | 
                                                            !!inc_hes == 1 |
                                                            !!du  == 1 ~ 1,TRUE ~ 0),
                          !!paste0(ii,"_inc_date") := pmin(!!inc_date_cr, !!inc_date_hes, !!date_of_death, na.rm = TRUE))
  }


saveRDS(data,paste0(path_7,"data_ukb_all.rds"))

#######################################################################################################################################################

### OLINK DATA ####


olink_proteins_1       <- read.csv(paste0(path_51,"olink_proteins.csv"))
olink_lod_1            <- read.csv(paste0(path_51,"olink_lod.csv"))
olink_assay_warnings_1 <- read.csv(paste0(path_51,"olink_assay_warnings.csv"))
olink_batch_plateid_1  <- read.csv(paste0(path_51,"olink_batch_plateid.csv"))
olink_proteins_2       <- read.csv(paste0(path_52,"olink_proteins.csv"))
olink_lod_2            <- read.csv(paste0(path_52,"olink_lod.csv"))
olink_assay_warnings_2 <- read.csv(paste0(path_52,"olink_assay_warnings.csv"))
olink_batch_plateid_2  <- read.csv(paste0(path_52,"olink_batch_plateid.csv"))

data_list <- list(olink_proteins_1,
                  olink_lod_1,
                  olink_assay_warnings_1,
                  olink_batch_plateid_1, 
                  olink_proteins_2,
                  olink_lod_2,
                  olink_assay_warnings_2,
                  olink_batch_plateid_2)

data_proteins<- data_list %>% reduce(inner_join, by="PT_ID")

saveRDS(data_proteins,paste0(path_7,"data_ukb_prot_all.rds"))

data_list <- list(data,
                  data_proteins)      

data<- data_list %>% reduce(left_join, by=c('eid.'='PT_ID'))

saveRDS(data,paste0(path_7,"data_ukb_all_with_prot.rds"))

#####################################################################################################################################

