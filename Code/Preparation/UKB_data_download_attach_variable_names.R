
### Required packages - install if missing and load (all) ###

required_packages <- c("tidyverse",
                       "stringr")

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

### Internal data sources ####

path_5<-"Data/Raw_data_ukb/"
path_6<-"Data/Raw_data_ckb/"
path_7<-"Data/Project_data_all/"
path_8<-"Results/"
path_9<-"Tables_figures/"

# Import data dictionary

dd <- readRDS(paste0(path_1,"dds_modified_2.rds"))

dd2 <- dd[,c("field", "FieldID")]
dd2$FieldID_base <- paste0("f.", dd2$FieldID, ".0.0")

eid <- c("eid", "eid", "f.eid")

# Modify variable names 

dd2 <- rbind(eid, dd2)

# Amended duplicated 'bmi' and 'weight' description
dd2[dd2$FieldID == 23104, "field"] <- "body_mass_index_bmi_by_impedance"
dd2[dd2$FieldID == 23098, "field"] <- "weight_by_impedance"

# Amended duplicated 'albumin' description
dd2[dd2$FieldID == 30600, "field"] <- "albumin_biochemistry"
dd2[dd2$FieldID == 23479, "field"] <- "albumin_nmr"

# Amended duplicated 'year_of_birth' description
dd2[dd2$FieldID == 34, "field"] <- "year_of_birth_baseline"
dd2[dd2$FieldID == 22200, "field"] <- "year_of_birth_employment"

# Amended duplicated 'hdl_cholesterol' description
dd2[dd2$FieldID == 30760, "field"] <- "hdl_cholesterol_biochemistry"
dd2[dd2$FieldID == 23406, "field"] <- "hdl_cholesterol_nmr"

# Amended duplicated 'glucose' description
dd2[dd2$FieldID == 30740, "field"] <- "glucose_biochemistry"
dd2[dd2$FieldID == 23470, "field"] <- "glucose_nmr"

# Amended duplicated 'creatinine' description
dd2[dd2$FieldID == 30700, "field"] <- "creatinine_biochemistry"
dd2[dd2$FieldID == 23478, "field"] <- "creatinine_nmr"

# Amended problematic names

dd2[dd2$FieldID == 23000, "field"] <- "onegg_antigen_for_herpes_simplex_virus_1" 
dd2[dd2$FieldID == 23001, "field"] <- "twomgg_unique_antigen_for_herpes_simplex_virus_2" 

dictionary_vector <- setNames(dd2$field, dd2$FieldID)

# Import data

#data<-readRDS(paste0(path_5,"ukb671957_censoring.rds"))
#data<-readRDS(paste0(path_5,"ukb671957_cr.rds"))
#data<-readRDS(paste0(path_5,"ukb671957_hes.rds"))
data<-readRDS(paste0(path_5,"ukb671957_base.rds"))
#data<-readRDS(paste0(path_5,"ukb671957_alg.rds"))

names(data) <- map_chr(names(data), function(x) {y <- str_split(x, "[.]")[[1]][2]; paste(dictionary_vector[y], str_split_fixed(x, "[.]", 3)[3], sep = ".")})

#saveRDS(data, paste0(path_5, "data_ukb_censoring_0.rds"))  # Missing censoring data in 2023 download
#saveRDS(data, paste0(path_5, "data_ukb_cr.rds"))
#saveRDS(data, paste0(path_5, "data_ukb_hes.rds"))
saveRDS(data, paste0(path_5, "data_ukb_base.rds"))
#saveRDS(data, paste0(path_5, "data_ukb_alg.rds"))
##########################################################################################################################################

### Update censoring data to include missing data ####

data_censoring_0<-readRDS(paste0(path_5, "data_ukb_censoring_0.rds"))

library(haven)

path_x<-"K:/kadoorie/UKBiobank/Application 50474/Data/Derived Data/Baseline/"

data_censoring_x <- read_sas(paste0(path_x,"recruitment.sas7bdat"))  # Missing censoring data included in 2022 download

names(data_censoring_x)

data_censoring_x<-data_censoring_x %>% 
  select(PT_ID,Rec_DateAssess,Rec_AssessCentre) %>%
  rename(eid.                                    = PT_ID,
         date_of_attending_assessment_centre.0.0 = Rec_DateAssess,
         uk_biobank_assessment_centre.0.0        = Rec_AssessCentre)

data_censoring<-merge(data_censoring_0,data_censoring_x,by="eid.")

head(data_censoring)

saveRDS(data_censoring, paste0(path_5, "data_ukb_censoring.rds"))

##########################################################################################################################

### Update baseline data to include missing age at study date data ####

data_base_0<-readRDS(paste0(path_5, "data_ukb_base.rds"))

library(haven)

path_x<-"K:/kadoorie/UKBiobank/Application 50474/Data/Derived Data/Baseline/"

data_base_x <- read_sas(paste0(path_x,"basicchar.sas7bdat"))  # Missing censoring data included in 2022 download

names(data_base_x)

data_base_x<-data_base_x %>% 
  select(PT_ID,BaC_Age,BaC_DeprivInd) %>%
  rename(eid.                                          = PT_ID,
         age_when_attended_assessment_centre.0.0       = BaC_Age,
         townsend_deprivation_index_at_recruitment.0.0 = BaC_DeprivInd)

data_base<-merge(data_base_0,data_base_x,by="eid.")

saveRDS(data_base, paste0(path_5, "data_ukb_base.rds"))

##########################################################################################################################

