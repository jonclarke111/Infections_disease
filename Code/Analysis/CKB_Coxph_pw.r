
### Required packages - install if missing and load (all) ###

required_packages <- c("tidyverse",
                       "stringr",
                       "DT",
                       "tidytext",
                       "reshape",
                       "tidyr",
                       "officer",
                       "survival",
                       "dplyr")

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

data <- readRDS(paste0(path_7,"data_ckb_all.rds")) 
data <- data %>% filter(all_cancer_prev==0)      

tab_meta   <-readRDS(paste0(path_6,"ckb_multiplex_cancer_case_cohort_meta.rds"))  # Import pathogen meta data

# Define study population (drop mis-classified participants in cancer-arm) 

table(data$multiplexserology_cancer_b1_subcohort, useNA="ifany")

data <- data %>% 
  mutate(multiplexserology_cancer_b1_subcohort = 
           ifelse(multiplexserology_cancer_b1_subcohort==0 & all_cancer_inc==0,NA,multiplexserology_cancer_b1_subcohort))

table(data$multiplexserology_cancer_b1_subcohort,data$all_cancer_inc, useNA="ifany")

data <- data %>% mutate(study=ifelse(!is.na(data$multiplexserology_cancer_b1_subcohort),1,0))

table(data$study,useNA="ifany")

# Number of outcomes - all & study

outcomes <- unique(str_remove_all(grep("_inc$",names(data),value=TRUE),"_inc"))                                          # Select cancer only outcomes
outcomes <- outcomes[outcomes %in% grep("_cancer",outcomes,value=TRUE)]

outcomes_n <- list()

for(ii in outcomes){
  
  inc  <- sym(paste0(ii, "_inc"))
  prev  <- sym(paste0(ii, "_prev"))
  
  ckb_all        <- data %>% summarise(n = sum(!!inc, na.rm = TRUE))
  multiplex_all  <- data %>% filter(study==1 & !!prev==0) %>%  summarise(n = sum(!!inc, na.rm = TRUE))
  multiplex_case <- data %>% filter(study==1 & multiplexserology_cancer_b1_subcohort==0 & !!prev==0) %>%  summarise(n = sum(!!inc, na.rm = TRUE))
  multiplex_sub  <- data %>% filter(study==1 & multiplexserology_cancer_b1_subcohort==1 & !!prev==0) %>%  summarise(n = sum(!!inc, na.rm = TRUE))
  
  outcomes_n[[ii]]<-c(ii,ckb_all,multiplex_all,multiplex_case,multiplex_sub)
  
}

tab_cases        <- as.data.frame(do.call(rbind,outcomes_n))
names(tab_cases) <- c("outcome","ckb_all","multiplex_all","multiplex_case","multiplex_sub")
tab_cases        <- tab_cases %>% mutate(across(where(is.list), ~ unlist(.)))

saveRDS(tab_cases,paste0(path_8,"CKB_tab_cases_cancer.rds"))   
write_csv(tab_cases,paste0(path_9,"CKB_tab_cases_cancer.csv")) 

outcomes <- tab_cases %>% filter(multiplex_case > 9) %>% pull(outcome) %>% as.character()

# Exposures

pathogens <- grep("_pp$",names(data),value=TRUE)                       # Select sero-positive pathogen variables 
antigens  <- grep("_ap$",names(data),value=TRUE)                       # Select sero-positive antigen variables

# Adjustments

var <- c("is_female","region_code","highest_education","ever_reg_smoker","ever_reg_alcohol")
data[var] <- lapply(data[var], as.factor)

adj_for_1 <- c("age","is_female","region_code")
# adj_for_2      <- c(adj_for_1,"highest_education","bmi_calc","ever_reg_smoker","ever_reg_alcohol")
# adjust         <- list(adj_for_1,adj_for_2)
adjust         <- list(adj_for_1)

#adj_for_1 <- paste0("+ age + as.factor(is_female) + as.factor(region_code)")
#adj_for_2 <- paste0(adj_for_1, "+ as.factor(highest_education)+ bmi_calc + as.factor(ever_reg_smoker) + as.factor(ever_reg_alcohol) + as.factor(family_cancer) + cluster(csid)")
#adjust    <- list(adj_for_1)

### Cox model function  ####

data_all <- data

model_fun <- function(data, exposure, outcome, adjust){

    data <- data_all %>% filter(study==1)
                                
    data$outcome      <- data[[paste0(outcome,"_inc")]]
    data$outcome_date <- as.numeric(as.Date(data[[paste0(outcome,"_inc_date")]]))   
    data$study_date   <- as.numeric(as.Date(data$study_date))  
    data$study_time   <- data$outcome_date-data$study_date
    data              <- data[data$study_time>0,]
    
    ### Keep subcohort participants and cases with site specific cancer (outcome) of interest ####
    
    data<-data[data$multiplexserology_cancer_b1_subcohort==1  | data$outcome==1,]
    data$study_date<-0
    data$study_date[data$outcome==1 & data$multiplexserology_cancer_b1_subcohort==0]<-data$study_time[data$outcome==1 & data$multiplexserology_cancer_b1_subcohort==0]-0.001
   
    exposure_adjust<-c(exposure,unlist(adjust))                                      # Creates single exposure-adjustment variable in reqd format for reformulate
    
    model <- coxph(reformulate(exposure_adjust, paste0("Surv(study_date,study_time,",paste0(outcome,"_inc"),")")),data = data)
#   model<-coxph(as.formula(paste0("Surv(study_date,study_time,",outcome,"_inc) ~ ",exposure,"+",unlist(adjust))),data)  
       
    est      <- summary(model)$coefficients[1,1]                                                         # Estimate 
    stderr   <- summary(model)$coefficients[1,3]                                                         # Standard error  
    p_value  <- summary(model)$coefficients[1,5]                                                         # P-value  
    n        <- as.data.frame(table(data$outcome))[2,2]                                                  # Number of cases
    
  #  sub_arm  <- data[data$multiplexserology_cancer_b1_subcohort == 1, ]
  #  case_arm <- data[data$multiplexserology_cancer_b1_subcohort == 0, ]

   # n_sub_p  <- table(sub_arm[[paste0(outcome,"_inc")]], sub_arm[[paste0(exposure)]])[2,2]               # Number of sp+ cases in sub
   #  n_case_p <- table(case_arm[[paste0(outcome,"_inc")]], case_arm[[paste0(exposure)]])[1,2]             # Number of sp+ cases  in case
    adj_for  <- str_c(unlist(adjust),collapse=", ")                                           # Adjustments
    
 #   results  <-c(est,stderr,p_value,outcome,n,n_sub_p,n_case_p,exposure,adj_for)                      # compile summary statistics 
    results  <-c(est,stderr,p_value,outcome,n,exposure,adj_for)                      # compile summary statistics 
    
    message(outcome)
    message(exposure)
    return(results)
 
}

### Run function #####

run_fun<-function(adjust){
  
  results<-list()
  
  for(outcome in outcomes){
    results[[outcome]]<-list()
    
    for(exposure in exposures){  
      {
        results[[outcome]][[exposure]] <- model_fun(data, exposure, outcome, adjust)
      
      }}}
  
  res        <-as.data.frame(t(as.data.frame(purrr::list_flatten(results))))
#  names(res) <-c("est","stderr","p_value","outcome","n","n_sub_p","n_case_p","exposure","adj_for")
  names(res) <-c("est","stderr","p_value","outcome","n","exposure","adj_for")
  
  return(res)
  
}

exposures                  <- pathogens                                                                   # Pathogen analysis                                
results_pathogens          <- as.data.frame(do.call(rbind,lapply(adjust,run_fun)))
results_pathogens$exposure <- str_remove(results_pathogens$exposure,"_pp$")
results_pathogens$group    <- "pathogen"

exposures                  <- antigens                                                                     # Antigen analysis 
results_antigens           <- as.data.frame(do.call(rbind,lapply(adjust,run_fun)))
results_antigens$exposure  <- str_remove(results_antigens$exposure,"_ap$")
results_antigens$group     <- "antigen"

results                    <-rbind(results_pathogens, results_antigens)                                    # All analysis                
results$pop                <-"ckb"

### Format results #### 

results$ci_lower      <- sprintf(exp(as.numeric(results$est)-1.96*as.numeric(results$stderr)), fmt = '%#.2f')  
results$ci_upper      <- sprintf(exp(as.numeric(results$est)+1.96*as.numeric(results$stderr)), fmt = '%#.2f') 
results$hr            <- sprintf(exp(as.numeric(results$est)), fmt = '%#.2f') 
results$hr_ci         <- paste0(results$hr," (", results$ci_lower, ", ", results$ci_upper, ")")
results$p_val         <- ifelse(results$p_value < 0.001,"< 0.001",sprintf(as.numeric(results$p_value), fmt = '%#.3f'))

# Save  results
 
saveRDS(results,paste0(path_8,"ckb_tab_results_cancer.rds"))   
write_csv(results,paste0(path_9,"ckb_tab_results_cancer.csv")) 


#############################################################################################
