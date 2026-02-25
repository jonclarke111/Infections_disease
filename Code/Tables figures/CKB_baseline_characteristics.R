
install.packages('ckbplotr',
                 repos = c('https://neilstats.r-universe.dev',
                           getOption('repos')))


### Required packages - install if missing and load (all) ###

required_packages <- c("tidyverse",
                       "stringr",
                       "DT",
                       "tidytext",
                       "reshape",
                       "tidyr",
                       "officer",
                       "dplyr",
                       "flextable",
                       "plotrix",
                       "ltm")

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

### Import data ####

data_all           <- readRDS(paste0(path_7,"data_all_ckb.rds"))
data_all           <- tibble(data_all)
data_all$all       <- 1
data_multiplex     <- data_all[!is.na(data_all$multiplexserology_cancer_b1_subcohort),]
data_multiplex     <- data_multiplex %>% mutate(drop = ifelse(multiplexserology_cancer_b1_subcohort==0 & ep_CKB0014_combined_ep==0,0,1)) %>% filter(drop==1)

### Baseline characteristics ####

### Mean and standard deviation ####

tab_mn_sd_all <- tibble(data_all) %>% 
  summarise(across(c(age,bmi_calc,met),
      list(mean = mean, sd = sd), na.rm = TRUE, .names = "{.col}.{.fn}")) %>%
  pivot_longer(
    everything(),
    names_to = c("variable", "statistic"),
    names_sep = "\\.",
    values_to = "value")
tab_mn_all    <-tab_mn_sd_all %>% filter(statistic=="mean") %>% 
  mutate(mean=sprintf(fmt = '%.1f',value)) %>%
  dplyr::select(variable, mean)
tab_sd_all    <-tab_mn_sd_all %>% filter(statistic=="sd") %>% 
  mutate(sd=sprintf(fmt = '%#.2f',value)) %>%
  dplyr::select(variable, sd)
tab_mn_sd_all <- tab_mn_all %>%
  left_join(tab_sd_all, by = "variable") %>%
  mutate(all_ckb=paste0(mean," (",sd,")"))

tab_mn_sd_multiplex <- tibble(data_multiplex) %>% 
  group_by(multiplexserology_cancer_b1_subcohort) %>%
  summarise(across(c(age, 
                     bmi_calc, 
                     met),
                   list(mean = mean, sd = sd), na.rm = TRUE, .names = "{.col}.{.fn}")) 

tab_mn_sd_multiplex_0<-tab_mn_sd_multiplex %>% 
  filter(multiplexserology_cancer_b1_subcohort==0) %>%
  dplyr::select(-multiplexserology_cancer_b1_subcohort) %>% 
  pivot_longer(
    everything(),
    names_to = c("variable", "statistic"),
    names_sep = "\\.",
    values_to = "value")
tab_mn_multiplex_0 <-tab_mn_sd_multiplex_0 %>% filter(statistic=="mean") %>% 
  mutate(mean=sprintf(fmt = '%.1f',value)) %>%
  dplyr::select(variable, mean)
tab_sd_multiplex_0    <-tab_mn_sd_multiplex_0 %>% filter(statistic=="sd") %>% 
  mutate(sd=sprintf(fmt = '%#.2f',value)) %>%
  dplyr::select(variable, sd)
tab_mn_sd_multiplex_0 <- tab_mn_multiplex_0 %>%
  left_join(tab_sd_multiplex_0, by = "variable") %>%
  mutate(cases=paste0(mean," (",sd,")"))

tab_mn_sd_multiplex_1<-tab_mn_sd_multiplex %>% 
  filter(multiplexserology_cancer_b1_subcohort==1) %>%
  dplyr::select(-multiplexserology_cancer_b1_subcohort) %>% 
  pivot_longer(
    everything(),
    names_to = c("variable", "statistic"),
    names_sep = "\\.",
    values_to = "value")
tab_mn_multiplex_1 <-tab_mn_sd_multiplex_1 %>% filter(statistic=="mean") %>% 
  mutate(mean=sprintf(fmt = '%.1f',value)) %>%
  dplyr::select(variable, mean)
tab_sd_multiplex_1    <-tab_mn_sd_multiplex_1 %>% filter(statistic=="sd") %>% 
  mutate(sd=sprintf(fmt = '%#.2f',value)) %>%
  dplyr::select(variable, sd)
tab_mn_sd_multiplex_1 <- tab_mn_multiplex_1 %>%
  left_join(tab_sd_multiplex_0, by = "variable") %>%
  mutate(subcohort=paste0(mean," (",sd,")"))

data_list     <- list(tab_mn_sd_multiplex_0,tab_mn_sd_multiplex_1,tab_mn_sd_all)      
tab_mn_sd     <- data_list %>% reduce(full_join, by='variable') %>%
                 dplyr::select(variable,cases,subcohort,all_ckb)

### Proportions ####

tab_prop_all <- data_all %>%
  summarise(across(c(sex, 
                     ever_reg_smoker, 
                     ever_reg_alcohol,
                     family_cancer,                    
                     all_cancer_prev,               
                     chd_prev,                        
                     stroke_or_tia_prev,                
                     diabetes_prev,                    
                     chronic_liver_diseases_prev,      
                     chronic_kidney_diseases_prev,     
                     copd_prev,                       
                     asthma_prev,                    
                     tuberculosis_prev,
                     rheumatoid_arthritis_prev,
                     mental_behavioural_disorders_prev),
      ~ mean(.x, na.rm = TRUE), .names = "{.col}.prop")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value") %>%
  mutate(variable = str_remove(variable, "\\.prop$"),
         all_ckb=sprintf(fmt = '%#.1f',value*100))

tab_prop_multiplex_0 <- data_multiplex %>%
  filter(multiplexserology_cancer_b1_subcohort==0) %>%
  summarise(across(c(sex, 
                     ever_reg_smoker, 
                     ever_reg_alcohol,
                     family_cancer,                    
                     all_cancer_prev,               
                     chd_prev,                        
                     stroke_or_tia_prev,                
                     diabetes_prev,                    
                     chronic_liver_diseases_prev,      
                     chronic_kidney_diseases_prev,     
                     copd_prev,                       
                     asthma_prev,                    
                     tuberculosis_prev,
                     rheumatoid_arthritis_prev,
                     mental_behavioural_disorders_prev),
                   ~ mean(.x, na.rm = TRUE), .names = "{.col}.prop")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value") %>%
  mutate(variable = str_remove(variable, "\\.prop$"),
         cases=sprintf(fmt = '%#.1f',value*100))

tab_prop_multiplex_1 <- data_multiplex %>%
  filter(multiplexserology_cancer_b1_subcohort==0) %>%
  summarise(across(c(sex, 
                     ever_reg_smoker, 
                     ever_reg_alcohol,
                     family_cancer,                    
                     all_cancer_prev,               
                     chd_prev,                        
                     stroke_or_tia_prev,                
                     diabetes_prev,                    
                     chronic_liver_diseases_prev,      
                     chronic_kidney_diseases_prev,     
                     copd_prev,                       
                     asthma_prev,                    
                     tuberculosis_prev,
                     rheumatoid_arthritis_prev,
                     mental_behavioural_disorders_prev),
                   ~ mean(.x, na.rm = TRUE), .names = "{.col}.prop")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value") %>%
  mutate(variable = str_remove(variable, "\\.prop$"),
         subcohort=sprintf(fmt = '%#.1f',value*100))

data_list <- list(tab_prop_multiplex_0,tab_prop_multiplex_1,tab_prop_all)      
tab_prop  <- data_list %>% reduce(full_join, by='variable') %>%
  dplyr::select(variable,cases,subcohort,all_ckb)

tab <- as.data.frame(rbind(tab_mn_sd,tab_prop))

tab_labels<-as.data.frame(rbind(c("age",                              "Age, years, Mean (SD)"),
                                c("bmi_calc",                         "BMI, kg/m\u00B2, Mean (SD)"),
                                c("met",                              "Physical activity, MET-hrs/day, mean (SD)"),
                                c("sex",                              "Female, %"),
                                c("ever_reg_smoker",                  "Ever regular smoker, %"),
                                c("ever_reg_alcohol",                 "Ever regular alcohol drinker, %"),
                                c("family_cancer",                    "Family history of cancer, %"),            
                                c("all_cancer_prev",                  "Cancer, %"),              
                                c("chd_prev",                         "CHD, %"),           
                                c("stroke_or_tia_prev",               "Stroke or tia, %"),                 
                                c("diabetes_prev",                    "Diabetes, %"),                    
                                c("chronic_liver_diseases_prev",      "Chronic liver disease, %"),      
                                c("chronic_kidney_diseases_prev",     "Chronic kidney disease, %"),    
                                c("copd_prev",                        "COPD, %"),
                                c("asthma_prev",                      "Asthma, %"),
                                c("tuberculosis_prev",                "Tubercolosis, %"),
                                c("rheumatoid_arthritis_prev",        "Rheumatoid arthritis, %"),
                                c("mental_behavioural_disorders_prev", "Mental & behavioural disorders, %")))

names(tab_labels)<-c("variable","varname")
tab<-merge(tab,tab_labels,by="variable")
tab <- tab[,c(5,2:4)]
names(tab)<-c("varnames","Incident Cancer","Subcohort","All CKB")

### Number of participants in each arm ####

row_n<-as.vector(c(table(data_multiplex$multiplexserology_cancer_b1_subcohort),length(data_all$all)))
row_n<-format(row_n,big.mark=",",scientific = FALSE)
row_n1<-paste0("N=",row_n[1])
row_n2<-paste0("N=",row_n[2])
row_n3<-paste0("N=",row_n[3])

ft<-flextable(tab) %>% 
    width(j=NULL,width=c(4,1.5,1.5,1.5)) %>%
    align(i=NULL,j=c(2:4), align="center", part ="all")

# Define page size for output

sect_properties <- prop_section(page_size = page_size(orient = "portrait", width = 13, height = 10),
                                type = "continuous", page_margins = page_mar())

save_as_docx(ft,path="K:/kadoorie/Staff_Folders/JonathanC/Projects/Serology_2/Tables_figures/CKB_baseline.docx",
             pr_section=sect_properties)


