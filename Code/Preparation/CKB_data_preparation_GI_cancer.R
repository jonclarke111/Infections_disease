
rm(list=ls())

### Required packages - install if missing and load (all) ###

required_packages <- c("tidyverse",
                       "stringr",
                       "dplyr",
                       "purrr")

for (package in required_packages) {
  if (!requireNamespace(package, quietly = TRUE)) {
    install.packages(package)
  }
  library(package, character.only = TRUE)
}

### External data sources ####

path_0<-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Data meta/"
path_1<-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Data dictionaries/"
path_2<-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Data coding files/"
path_3<-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Text files/"
path_4<-"K:/ckb_data/Staff_Folders/jonathan_clarke/UKB_data_meta/Participant withdrawals/"
path_9<-"K:/kadoorie/Staff_Folders/JonathanC/Projects/Infections 2/Results/"
path_11<-"K:/kadoorie/Staff_Folders/JonathanC/Projects/Infections 2/Tables_figures/"

### Internal data sources ####

path_5<-"Data/Raw_data_ukb/"
path_6<-"Data/Raw_data_ckb/"
path_7<-"Data/Project_data_all/"
path_8<-"Results/"
path_10<-"Tables_figures/"

### Import prepared multiplex meta data ####

tab_meta            <-readRDS(paste0(path_6,"ckb_multiplex_cancer_case_cohort_meta.rds"))

### Import multiplex and ascertainments data and join datasets ####

data_multiplex      <- readRDS(paste0(path_6,"data_baseline_multiplex_cancer_case_cohort.rds"))
data_ascertainments <- readRDS(paste0(path_6,"data_baseline_ascertainments.rds"))
data_list           <- list(data_multiplex,data_ascertainments)                                                          
data_multiplex      <- data_list %>% reduce(inner_join, by='csid')                                                       # Merge datasets  
data_multiplex      <- data_multiplex[!is.na(data_multiplex$assay_date),]                                                # Select participants with serology assay date
data_multiplex$multiplexserology_cancer_b1_subcohort[is.na(data_multiplex$multiplexserology_cancer_b1_subcohort)]<-1     # Add 91 missing plate participants to subcohort 

### Define seropositivity for each antigen ####

for(ii in tab_meta$pathogen_antigen) {data_multiplex[[paste0(ii,"_ap")]]<-ifelse(data_multiplex[[ii]]>=as.numeric(tab_meta[tab_meta$pathogen_antigen==ii,"proposed_cutoff"]),1,0)}

### Define seropositivity for each pathogen (algorithmic) ####

data_multiplex<- data_multiplex %>% mutate(
                       hsv1_pp         = hsv1_gg_ap,                                                                                    # Single antigen      
                       hsv2_pp         = hsv2_mggunique_ap,                                                                             # Single antigen 
                       bkv_pp          = bk_vp1_ap,                                                                                     # Single antigen 
                       jcv_pp          = jc_vp1_ap,                                                                                     # Single antigen 
                       mcv_pp          = mc_vp1_ap,                                                                                     # Single antigen 
                       vzv_pp          = vzv_gegi_ap,                                                                                   # Single antigen 
                       hhv7_pp         = hhv7_u14_ap,                                                                                   # Single antigen 
                       ctrachomatis_pp = ctrachomatis_pgp3_ap,                                                                          # Single antigen 
                       cburnetii_pp    = cburnetii_com1_ap,                                                                             # Single antigen 
                       hpv16_pp        = hpv16_l1_ap,                                                                                   # Selected antigen
                       hpv18_pp        = hpv18_l1_ap,                                                                                   # Selected antigen
                       cmv_index       = cmv_pp150n_ap + cmv_pp28_ap + cmv_pp52_ap,     
                       cmv_pp          = ifelse(cmv_index > 1,1,0),                                                                     # CMV  - 2 or more out of 3
                       hhv6_index      = hhv6_ie1a_ap + hhv6_ie1b_ap, 
                       hhv6_pp         = ifelse(hhv6_index > 0,1,0),                                                                    # HHV6 - 1 or more out of 2
                       hiv_index       = hiv_env_ap + hiv_gag_ap, 
                       hiv_pp          = ifelse(hiv_index > 1,1,0),                                                                     # HIV  - 2 out of 2
                       htlv1_index     = htlv1_env_ap + htlv1_gag_ap, 
                       htlv1_pp        = ifelse(htlv1_index > 1,1,0),                                                                   # HTLV - 2 out of 2
                       hpylori_index   = hpylori_cagan_ap + hpylori_catalase_ap + hpylori_groel_ap + 
                                         hpylori_hcpc_ap + hpylori_hopa_ap + hpylori_hp0305_ap + hpylori_hp1564_ap + hpylori_vacac_ap,
                       hpylori_pp      = ifelse(hpylori_index > 3,1,0),                                                                 # Hpylori - 4 or more out of 8
                       tgondii_index   = tgondii_p22trunc_ap + tgondii_sag1d1_ap,
                       tgondii_pp      = ifelse(tgondii_index > 0,1,0),                                                                 # Tgondii - 1 out of 2
                       hbv_index       = hbv_hbc_ap + hbv_hbe_ap,
                       hbv_pp          = ifelse(hbv_index > 1,1,0),                                                                     # HBV - 2 out of 2
                       hcv_index       = hcv_ns3_ap + hcv_core_ap,
                       hcv_pp          = ifelse(hcv_index > 1,1,0),                                                                     # HCV - 2 out of 2
                       ebv_index       = ebv_ebna1_ap + ebv_vcap18_ap + ebv_ead_ap + ebv_zebra_ap,
                       ebv_pp          = ifelse(ebv_index > 1,1,0))                                                                     # EBV - 2 or more out of 4

# Create log transformed antigen variables 

antigens <- grep("_ap$",names(data_multiplex),value=TRUE)                                           # Select sero-positive antigen variables
antigens <- unique(str_remove_all(grep("_ap$",antigens,value=TRUE),"_ap"))                          # Select antigen mfi variables from dataset

data_multiplex[paste0(antigens, "_log")] <- lapply(data_multiplex[antigens], function(x) log(x + 1))          # Log (natural) transform mfi values and rename

lapply(data_multiplex[paste0(antigens,"_log")], summary)

# Create quintile categorised antigen variables

antigens <- grep("_log$",names(data_multiplex),value=TRUE)                                           # Select log transformed antigen variables  
data_multiplex     <- data_multiplex %>% mutate(across(all_of(antigens), ~ ntile(., 5), .names = "{.col}_q"))  # Categorise into quintiles

lapply(data_multiplex[paste0(antigens,"_q")], table)


### Import baseline data and join datasets ####

data_baseline <- readRDS(paste0(path_6,"data_baseline_questionnaires.rds"))
data_list     <- list(data_multiplex,data_baseline)      
data          <- data_list %>% reduce(full_join, by='csid')

# Import data dictionary

column_details    <- read.csv(paste0(path_6,"column_details.csv"))
value_definitions <- read.csv(paste0(path_6,"value_definitions.csv"))

### Import outcomes ####

tab_outcomes<-readRDS(paste0(path_6,"ckb_outcomes.rds"))

### Create prevalence variables for all outcomes 

for(ii in tab_outcomes$outcome){data[[paste0(ii,"_prev")]] <-0}

### Derive baseline variables (assign prevalent disease variables where appropriate) ####

data <- data %>% mutate(age                               = as.numeric(floor(age_at_study_date_x100 / 100)),
                        age_cat5                          = ifelse(age<=39,0,ifelse(age<=49,1,ifelse(age<=59,2,ifelse(age<=69,3,4)))),
                        sex                               = ifelse(is_female==1,0,1),
                        education_cat2                    = ifelse(highest_education %in% c(0,1),0,1),
                        ever_reg_smoker                   = ifelse(smoking_category %in% c(1,2),0,1),                                                   
                        ever_reg_smoker_m                 = ever_reg_smoker,
                        ever_reg_smoker_f                 = ever_reg_smoker,
                        ever_reg_alcohol                  = ifelse(data$alcohol_category %in% c(1,3),0,1),                    
                        ever_reg_alcohol_m                = ever_reg_alcohol,
                        ever_reg_alcohol_f                = ever_reg_alcohol,
                        family_cancer                     = ifelse(mother_cancer==1|father_cancer==1|siblings_cancer==1,1,0),
                        family_cancer                     = ifelse(is.na(family_cancer),0,family_cancer),
                        myocardial_infarction_prev        = chd_diag, 
                        pulmonary_heart_disease_prev      = chd_diag, 
                        cardiac_arrhythmia_prev           = chd_diag, 
                        heart_failure_prev                = chd_diag, 
                        intracerebral_haemorrhage_prev    = stroke_or_tia_diag, 
                        ischaemic_stroke_prev             = stroke_or_tia_diag,
                        all_cancer_prev                   = cancer_diag,
                        diabetes_prev                     = has_diabetes,
                        chronic_liver_diseases_prev       = cirrhosis_hep_diag, 
                        chronic_kidney_diseases_prev      = kidney_dis_diag,
                        copd_prev                         = has_copd,
                        asthma_prev                       = asthma_diag,  
                        rheumatoid_arthritis_prev         = rheum_arthritis_diag,
                        schizophrenia_prev                = psych_disorder_diag)

### Import endpoints data ####

data_outcomes <- readRDS(paste0(path_6,"event_endpoints.rds"))                      # All events detailed
sources       <- unique(data_outcomes$type)                              
data_outcomes <- data_outcomes %>% filter(!type %in% c("u_hiip","u_hiop"))         

### Function to create outcome and first outcome date ####

create_outcome <- function(data, outcome, icd10_codes) {

  inc_date <- paste0(outcome, "_inc_date")
  inc      <- paste0(outcome, "_inc")
  
  data_outcome <- data_outcomes[grep(paste0("^", str_replace_all(icd10_codes, ";\\s*", "|^")), data_outcomes$diagnosis),] %>%
    group_by(csid) %>%
    summarise(!!inc_date := if (all(is.na(datedeveloped))) {NA} else {min(datedeveloped, na.rm = TRUE)}, .groups = "drop")
 
  data <- left_join(data, data_outcome, by = "csid") %>%
    mutate(!!inc      := if_else(is.na(!!sym(inc_date)), 0L, 1L),
           !!inc_date := if_else(is.na(!!sym(inc_date)), censoring_date, !!sym(inc_date)))

  message(outcome)
  print(table(data[[inc]], useNA = "ifany"))
  
  return(data) 
}

#data <- create_outcome(data = data, outcome = "lip_cancer", icd10_codes = "C16") # Run function for a single outcome

### Import outcomes ####

tab_outcomes<-readRDS(paste0(path_6,"ckb_outcomes.rds"))

### Run function to create multiple endpoints defined in tab_outcomes ####

data <- reduce(
  seq_len(nrow(tab_outcomes)),
  function(dat, ii) {create_outcome(data = dat, outcome = tab_outcomes$outcome[ii],icd10_codes = tab_outcomes$icd10_codes[ii])},
  .init = data
)

saveRDS(data,paste0(path_7,"ckb_data_all.rds"))

#####################################################################################################################################


data_multiplex_gi   <- readRDS(paste0(path_6,"data_baseline_multiplex.rds"))                       # multiplex
data_ascertainments <- readRDS(paste0(path_6,"data_baseline_ascertainments.rds"))                  # ascertainments
data_multiplex      <- readRDS(paste0(path_6,"data_baseline_multiplex_cancer_case_cohort.rds"))    # cancer case cohort
day2day_corrections <- readRDS(paste0(path_6,"multiplex_cancer_case_cohort_d2d_correction.rds"))

tab_meta            <-readRDS(paste0(path_6,"ckb_multiplex_cancer_case_cohort_meta.rds"))
tab_meta_original   <-readRDS(paste0(path_6,"multiplex_cancer_case_cohort_meta.rds"))              # can_cohort_meta             


bridging_factors <- (paste0(path_6,"Bridging_old_studies_factors_HF_22Jan26.xlsx"))

bridging_factors[bridging_factors== "NA"] <-NA

## Add in ascertainments and remove unnecessary rows 

multiplex <- merge(data_multiplex_gi, data_ascertainments)
multiplex <- multiplex[!is.na(multiplex$multi_gi_b1_case_cardia),] #remove the missing rows 

## Separate the GI cancer project from the EBV project data

gi_data <- select(multiplex, !starts_with("ebv_"))
ebv_data <- select(multiplex, starts_with("ebv_"))






#########################################################################################################################################################
data_outcomes_1 <- readRDS(paste0(path_6,"event_endpoints.rds")) 
check_1<-data_outcomes_1 %>% filter(csid %in% c("2026-00079-2836516")) #cdas
data_outcomes_2 <- read.csv(paste0(path_6,"DAR-2026-00079.all_endpoints.csv"))   
check_2<-data_outcomes_2 %>% filter(csid %in% c("2026-00079-2836516")) #custom


#data_outcomes_1 <- readRDS(paste0(path_6,"event_endpoints.rds"))                      # All events detailed
#data_outcomes_1 <- data_outcomes_1 %>% filter(!type %in% c("u_hiip","u_hiop"))         
#data_outcomes_1 <- data_outcomes_1 %>% mutate(diagnosis=substr(diagnosis, 1, 5))
#data_outcomes_1 <- data_outcomes_1 %>% mutate(diagnosis=str_replace(diagnosis,".\\-,*",""))

### "K71.-" "I12.-" "I85.-" "I11.-" "I48.-" "J00.-" "I39.-" "I10._"

#data_outcomes_1 <- data_outcomes_1 %>% 
#  group_by(csid,diagnosis) %>%  
#  filter(datedeveloped==min(datedeveloped)) %>%                                      
#  ungroup() %>%                                      
#  distinct(csid,diagnosis, .keep_all = TRUE)                                        

#data_baseline <- readRDS(paste0(path_6,"data_baseline_questionnaires.rds"))
#data_outcomes_2 <- read.csv(paste0(path_6,"DAR-2026-00079.all_endpoints.csv"))            # First event detailed

#check_base<-unique(data_baseline$csid)
#check_cdas<-unique(data_outcomes_1$csid)  
#check_cust<-unique(data_outcomes_2$csid)

#cust_only_csid <- setdiff(check_cust, check_base)

#data_outcomes_2<-data_outcomes_2 %>% filter(!(csid %in% cust_only_csid))
#data_outcomes_2<-data_outcomes_2 %>% distinct(csid,icd10, .keep_all = TRUE)   

#check_1 <- unique(data_outcomes_1$diagnosis)
#check_2 <- unique(data_outcomes_2$icd10)

#icd10_diagnosis_diff <- setdiff(check_1, check_2)

#check_1 <- unique(data_outcomes_1$csid)
#check_2 <- unique(data_outcomes_2$csid)

#csid_diff <- setdiff(check_1, check_2)

#data_outcomes_1 <- data_outcomes_1 %>% rename(icd10=diagnosis) %>%
#data_outcomes_1 <-data_outcomes_1 %>% arrange(csid,icd10) %>% mutate(index1=1:nrow(data_outcomes_1))               
#data_outcomes_2 <-data_outcomes_2 %>% arrange(csid,icd10) %>% mutate(index2=1:nrow(data_outcomes_2))               

#result <- data_outcomes_2 %>%
#  left_join(data_outcomes_1, by = c("csid", "icd10"))

#check_1 <- unique(result$index1)
#check_2 <- unique(result$index2)

#index_diff <- setdiff(check_1, check_2)

#result_diff<-result[is.na(result$index1),]

#unique(result_diff$icd10)

#check_1<-data_outcomes_1 %>% filter(csid %in% c("2026-00079-2836516")) #cdas
#check_2<-data_outcomes_2 %>% filter(csid %in% c("2026-00079-2836516")) #custom

#check_1$icd10
#check_2$icd10

#result_diff$csid

check_1<-data_outcomes_1 %>% filter(csid %in% c("2026-00079-1020741")) #cdas
check_2<-data_outcomes_2 %>% filter(csid %in% c("2026-00079-1020741")) #custom

check_1$icd10
check_2$icd10

check_1<-data_outcomes_1 %>% filter(csid %in% c("2026-00079-1031953")) #cdas
check_2<-data_outcomes_2 %>% filter(csid %in% c("2026-00079-1031953")) #custom

check_1$icd10
check_2$icd10


################################################################################################################################

data_outcomes_2 <- read.csv(paste0(path_6,"DAR-2026-00079.all_endpoints.csv"))        # First event detailed
data_outcomes_21 <- data_outcomes_2 %>% filter(!(csid %in% cust_only$csid))

#sources       <- unique(data_outcomes2$type)                              # Identify data sources
#data_outcomes <- data_outcomes %>% filter(!type %in% c("icase"))          # Drop any sources (e.g. icase) not to be included

### Function to create outcome and first outcome date ####

data_outcomes<-data_outcomes_21

create_outcome <- function(data, outcome, icd10_codes) {
  
  inc_date <- paste0(outcome, "_inc_date")
  inc      <- paste0(outcome, "_inc")
  
  data_outcome <- data_outcomes[grep(paste0("^", str_replace_all(icd10_codes, ";\\s*", "|^")), data_outcomes$icd10),] %>%
    mutate(date_developed = as.Date(date_developed)) %>%   
    group_by(csid) %>%
    summarise(!!inc_date := if (all(is.na(date_developed))) {NA} else {min(date_developed, na.rm = TRUE)}, .groups = "drop")
  
  data <- left_join(data, data_outcome, by = "csid") %>%
    mutate(!!inc      := if_else(is.na(!!sym(inc_date)), 0L, 1L),
           !!inc_date := if_else(is.na(!!sym(inc_date)), censoring_date, !!sym(inc_date)))
  
  message(outcome)
  print(table(data[[inc]], useNA = "ifany"))
  
  return(data) 
}

#data <- create_outcome(data = data, outcome = "lip_cancer", icd10_codes = "C16") # Run function for a single outcome

### Import outcomes ####

tab_outcomes<-readRDS(paste0(path_6,"ckb_outcomes.rds"))

### Run function to create multiple endpoints defined in tab_outcomes ####

data <- reduce(
  seq_len(nrow(tab_outcomes)),
  function(dat, ii) {create_outcome(data = dat, outcome = tab_outcomes$outcome[ii],icd10_codes = tab_outcomes$icd10_codes[ii])},
  .init = data
)

data_cust<-data
data_cdas<-data

all_cancer_cust <- data_cust %>% select(csid,all_cancer_inc) %>% filter(all_cancer_inc==1)
all_cancer_cdas <- data_cdas %>% select(csid,all_cancer_inc) %>% filter(all_cancer_inc==1)

all_cancer_cdas_x <-all_cancer_cdas %>% filter(!(csid %in% all_cancer_cust$csid))

unique(data_outcomes_1$type)

check<- data_outcomes_1 %>% filter(csid %in% all_cancer_cdas_x$csid & diagnosis %in% grep("^C",diagnosis,value=TRUE))
