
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
path_9<-"K:/kadoorie/Staff_Folders/JonathanC/Projects/Infections 2/Results/"
path_11<-"K:/kadoorie/Staff_Folders/JonathanC/Projects/Infections 2/Tables_figures/"

### Internal data sources ####

path_5<-"Data/Raw_data_ukb/"
path_6<-"Data/Raw_data_ckb/"
path_7<-"Data/Project_data_all/"
path_8<-"Results/"
path_10<-"Tables_figures/"

### CKB meta data preparation ####

tab_meta<-readRDS(paste0(path_6,"multiplex_cancer_case_cohort_meta.rds"))
tab_meta <-tab_meta %>% 
  rename(pathogen_antigen    = variable_name) %>%
  mutate(pathogen_label      = str_remove_all(pathogen_label,"\\*"),
         pathogen_label_long = str_remove_all(pathogen_label_long,"\\*"),
         infectious_agent    = str_remove_all(infectious_agent,"\\*"))

tab_meta <- tab_meta %>% mutate(
  algorithm_seropositivity = 
    case_when(antigen %in% c("bglf2", "bxlf1", "bfrf1","e6","e7","e1","e2")                        ~ "-",
              antigen %in% c("env","gag","hbe","hbc","ns3","core")                                 ~ "\u2265 2 out of 2 above cutoff",
              antigen %in% c("ie1a","ie1b","p22trunc","sag1d1")                                    ~ "\u2265 1 out of 2 above cutoff",
              antigen %in% c("pp150n","pp28","pp52")                                               ~ "\u2265 2 out of 3 above cutoff",
              antigen %in% c("ebna1","ead","vcap18","zebra")                                       ~ "\u2265 2 out of 4 above cutoff", 
              antigen %in% c("cagan", "catalase", "groel","hcpc","hopa","hp0305","hp1564","vacac") ~ "\u2265 4 out of 8 above cutoff",
                                                                                              TRUE ~ algorithm_seropositivity))

saveRDS(tab_meta,paste0(path_6,"ckb_multiplex_cancer_case_cohort_meta.rds"))
write.csv(tab_meta,paste0(path_8,"ckb_multiplex_cancer_case_cohort_meta.csv"))
write.csv(tab_meta,paste0(path_9,"ckb_multiplex_cancer_case_cohort_meta.csv"))

### UKB multiplex meta data preparation ####

tab_meta<-readRDS(paste0(path_6,"ckb_multiplex_cancer_case_cohort_meta.rds"))
tab_meta$ckb<-"Yes"

# Drop antigens not in UKB

tab_meta<-tab_meta %>% filter(!pathogen_antigen %in% c("ebv_bfrf1",
                                                       "ebv_bfrf1",
                                                       "ebv_bglf2",
                                                       "ebv_bxlf1",
                                                       "hpv16_e1",
                                                       "hpv16_e2",
                                                       "hpv18_e6",
                                                       "hpv18_e7",
                                                       "hpylori_hcpc",
                                                       "hpylori_hopa",
                                                       "hpylori_hp0305",
                                                       "hpv16_e1",
                                                       "hpv16_e2",
                                                       "cburnetii_com1"))

# Add antigens not in CKB

tab_meta <- bind_rows(tab_meta, tribble(
  ~ pathogen_antigen,  ~ pathogen,     ~ pathogen_label,        ~ antigen, ~ antigen_label, ~ proposed_cutoff, ~ pathogen_label_long,                    ~ infectious_agent, ~ algorithm_seropositivity,
   "hhv6_p101k",        "hhv6",         "HHV-6",                 "p101k",   "P101K",          NA,               "Human herpesviruses",                    "Herpeviruses",            NA,
   "kshv_lana",         "kshv",         "KSHV",                  "lana",    "Lana",           NA,               "Kaposis sarcoma-associated herpesvirus", "Herpeviruses",            NA,
   "kshv_k81",          "kshv",         "KSHV",                  "k81",     "K81",            NA,               "Kaposis sarcoma-associated herpesvirus", "Herpeviruses",            NA,
   "hpylori_urea",      "hpylori",      "H. pylori",             "urea",    "HPurea",         NA,               "Helicobacter pylori",                    "Helicobacter pylori",     NA,
   "ctrachomatis_mpd",  "ctrachomatis", "C. trachomatis",        "mpd",     "MPD",            NA,              "Chlamydia trachomatis",                   "Chlamydia trachomatis",   NA,
   "ctrachomatis_mpa",  "ctrachomatis", "C. trachomatis",        "mpa",     "MPA",            NA,              "Chlamydia trachomatis",                   "Chlamydia trachomatis",   NA,
   "ctrachomatis_tdf1", "ctrachomatis", "C. trachomatis",        "tdf1",    "TDF1",           NA,              "Chlamydia trachomatis",                   "Chlamydia trachomatis",   NA,
   "ctrachomatis_tdf2", "ctrachomatis", "C. trachomatis",        "tdf2",    "TDF2",           NA,              "Chlamydia trachomatis",                   "Chlamydia trachomatis",   NA,
   "ctrachomatis_porb", "ctrachomatis", "C. trachomatis",        "porb",    "PORB",           NA,              "Chlamydia trachomatis",                   "Chlamydia trachomatis",   NA
  ))

### Cutoffs from UKB showcase added ####

tab_meta<-tab_meta %>% mutate(
  proposed_cutoff=case_when(pathogen_antigen=="hsv1_gg"           ~ 150,
                            pathogen_antigen=="hsv2_mggunique"    ~ 150,
                            pathogen_antigen=="vzv_gegi"          ~ 100, 
                            pathogen_antigen=="cmv_pp150n"        ~ 100, 
                            pathogen_antigen=="cmv_pp28"          ~ 200, 
                            pathogen_antigen=="cmv_pp52"          ~ 150, 
                            pathogen_antigen=="ebv_ebna1"         ~ 250, 
                            pathogen_antigen=="ebv_ead"           ~ 100,
                            pathogen_antigen=="ebv_vcap18"        ~ 250, 
                            pathogen_antigen=="ebv_zebra"         ~ 100, 
                            pathogen_antigen=="hhv6_ie1a"         ~ 100, 
                            pathogen_antigen=="hhv6_ie1b"         ~ 100, 
                            pathogen_antigen=="hhv6_p101k"        ~ 100,   
                            pathogen_antigen=="hhv7_u14"          ~ 100, 
                            pathogen_antigen=="bk_vp1"            ~ 250,  
                            pathogen_antigen=="jc_vp1"            ~ 250,   
                            pathogen_antigen=="mc_vp1"            ~ 250,  
                            pathogen_antigen=="hiv_gag"           ~ 600,             
                            pathogen_antigen=="hiv_env"           ~ 150,  
                            pathogen_antigen=="htlv1_gag"         ~1500,             
                            pathogen_antigen=="htlv1_env"         ~ 150, 
                            pathogen_antigen=="hbv_hbc"           ~ 100,
                            pathogen_antigen=="hbv_hbe"           ~ 150,
                            pathogen_antigen=="hcv_core"          ~ 150, 
                            pathogen_antigen=="hcv_ns3"           ~ 150, 
                            pathogen_antigen=="hpv16_e6"          ~ 120, 
                            pathogen_antigen=="hpv16_e7"          ~ 150,     
                            pathogen_antigen=="hpv16_l1"          ~ 175,     
                            pathogen_antigen=="hpv18_l1"          ~ 175, 
                            pathogen_antigen=="kshv_lana"         ~ 100,         
                            pathogen_antigen=="kshv_k81"          ~ 175,  
                            pathogen_antigen=="ctrachomatis_pgp3" ~ 200,                  
                            pathogen_antigen=="ctrachomatis_mpd"  ~ 100,                        
                            pathogen_antigen=="ctrachomatis_mpa"  ~ 100,                     
                            pathogen_antigen=="ctrachomatis_tdf1" ~ 100,                      
                            pathogen_antigen=="ctrachomatis_tdf2" ~ 100,                      
                            pathogen_antigen=="ctrachomatis_porb" ~  80,                      
                            pathogen_antigen=="tgondii_p22trunc"  ~ 100,                             
                            pathogen_antigen=="tgondii_sag1d1"    ~ 160,                               
                            pathogen_antigen=="hpylori_urea"      ~ 130,   
                            pathogen_antigen=="hpylori_cagan"     ~ 400,
                            pathogen_antigen=="hpylori_vacac"     ~ 100,
                            pathogen_antigen=="hpylori_groel"     ~  80, 
                            pathogen_antigen=="hpylori_catalase"  ~ 180,
                            pathogen_antigen=="hpylori_hp1564"    ~ 170))

tab_meta <- tab_meta %>%
  mutate(algorithm_seropositivity = case_when(pathogen == "hpylori"                            ~ "\u2265 2 out of 6 above cutoff", 
                                              pathogen == "hhv6"                               ~ "\u2265 1 out of 3 above cutoff", 
                                              pathogen == "kshv"                               ~ "\u2265 1 out of 2 above cutoff", 
                                              antigen == "pgp3"                                ~ "above cutoff",
                                              antigen %in% c("mpd","mpa","tdf1","tdf2","porb") ~ "-",
                                              TRUE                                             ~  algorithm_seropositivity))

dd <- readRDS(paste0(path_1,"dds_modified_2.rds"))

# Select antigens

dd_selected<-dd %>% select(FieldID,field) %>% 
  filter(field %in% grep("_antigen",field,value=TRUE)) %>% 
  mutate(pathogen_antigen=case_when(    
                          field=="1gg_antigen_for_herpes_simplex_virus_1"                  ~ "hsv1_gg",
                          field=="2mgg_unique_antigen_for_herpes_simplex_virus_2"          ~ "hsv2_mggunique",                     
                          field=="ge_gi_antigen_for_varicella_zoster_virus_"               ~ "vzv_gegi",   
                          field=="pp150_nter_antigen_for_human_cytomegalovirus"            ~ "cmv_pp150n",                        
                          field=="pp_52_antigen_for_human_cytomegalovirus"                 ~ "cmv_pp52",                           
                          field=="pp_28_antigen_for_human_cytomegalovirus"                 ~ "cmv_pp28",   
                          field=="vca_p18_antigen_for_epstein_barr_virus"                  ~ "ebv_vcap18",                             
                          field=="ebna_1_antigen_for_epstein_barr_virus"                   ~ "ebv_ebna1",                           
                          field=="zebra_antigen_for_epstein_barr_virus"                    ~ "ebv_zebra",                               
                          field=="ea_d_antigen_for_epstein_barr_virus"                     ~ "ebv_ead",                            
                          field=="ie1a_antigen_for_human_herpesvirus_6"                    ~ "hhv6_ie1a",                            
                          field=="ie1b_antigen_for_human_herpesvirus_6"                    ~ "hhv6_ie1b",                             
                          field=="p101_k_antigen_for_human_herpesvirus_6"                  ~ "hhv6_p101k",                            
                          field=="u14_antigen_for_human_herpesvirus_7"                     ~ "hhv7_u14", 
                          field=="bk_vp1_antigen_for_human_polyomavirus_bkv"               ~ "bk_vp1",                        
                          field=="jc_vp1_antigen_for_human_polyomavirus_jcv"               ~ "jc_vp1",                         
                          field=="mc_vp1_antigen_for_merkel_cell_polyomavirus"             ~ "mc_vp1",                           
                          field=="hiv_1_gag_antigen_for_human_immunodeficiency_virus"      ~ "hiv_gag",              
                          field=="hiv_1_env_antigen_for_human_immunodeficiency_virus"      ~ "hiv_env",
                          field=="htlv_1_gag_antigen_for_human_t_lymphotropic_virus_1"     ~ "htlv1_gag",             
                          field=="htlv_1_env_antigen_for_human_t_lymphotropic_virus_1"     ~ "htlv1_env",               
                          field=="hbc_antigen_for_hepatitis_b_virus"                       ~ "hbv_hbc",                                    
                          field=="hbe_antigen_for_hepatitis_b_virus"                       ~ "hbv_hbe",                                  
                          field=="core_antigen_for_hepatitis_c_virus"                      ~ "hcv_core",                                 
                          field=="ns3_antigen_for_hepatitis_c_virus"                       ~ "hcv_ns3", 
                          field=="l1_antigen_for_human_papillomavirus_type_16"             ~ "hpv16_l1",                       
                          field=="e6_antigen_for_human_papillomavirus_type_16"             ~ "hpv16_e6" ,                        
                          field=="e7_antigen_for_human_papillomavirus_type_16"             ~ "hpv16_e7",                        
                          field=="l1_antigen_for_human_papillomavirus_type_18"             ~ "hpv18_l1", 
                          field=="lana_antigen_for_kaposis_sarcoma_associated_herpesvirus" ~ "kshv_lana",            
                          field=="k81_antigen_for_kaposis_sarcoma_associated_herpesvirus"  ~ "kshv_k81",           
                          field=="pgp3_antigen_for_chlamydia_trachomatis"                  ~ "ctrachomatis_pgp3",                   
                          field=="momp_d_antigen_for_chlamydia_trachomatis"                ~ "ctrachomatis_mpd",                          
                          field=="momp_a_antigen_for_chlamydia_trachomatis"                ~ "ctrachomatis_mpa",                         
                          field=="tarp_d_f1_antigen_for_chlamydia_trachomatis"             ~ "ctrachomatis_tdf1",                         
                          field=="tarp_d_f2_antigen_for_chlamydia_trachomatis"             ~ "ctrachomatis_tdf2",                         
                          field=="porb_antigen_for_chlamydia_trachomatis"                  ~ "ctrachomatis_porb",                         
                          field=="p22_antigen_for_toxoplasma_gondii"                       ~ "tgondii_p22trunc",                                 
                          field=="sag1_antigen_for_toxoplasma_gondii"                      ~ "tgondii_sag1d1",                                 
                          field=="caga_antigen_for_helicobacter_pylori"                    ~ "hpylori_cagan" ,                               
                          field=="vaca_antigen_for_helicobacter_pylori"                    ~ "hpylori_vacac",                              
                          field=="omp_antigen_for_helicobacter_pylori"                     ~ "hpylori_hp1564",                               
                          field=="groel_antigen_for_helicobacter_pylori"                   ~ "hpylori_groel",                               
                          field=="catalase_antigen_for_helicobacter_pylori"                ~ "hpylori_catalase",                            
                          field=="urea_antigen_for_helicobacter_pylori"                    ~ "hpylori_urea"))

# Join multiplex meta and data dictionary data  

tab_meta<- merge(tab_meta,dd_selected,by="pathogen_antigen")

saveRDS(tab_meta,paste0(path_5,"ukb_multiplex_cancer_case_cohort_meta.rds"))
write.csv(tab_meta,paste0(path_8,"ukb_multiplex_cancer_case_cohort_meta.csv"))
write.csv(tab_meta,paste0(path_9,"ukb_multiplex_cancer_case_cohort_meta.csv"))




