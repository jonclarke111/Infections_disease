
### Required packages - install if missing and load (all) ###

required_packages <- c("tidyverse",
                       "dplyr",
                       "tidyr",
                       "tidytext",
                       "DT",
                       "plotrix",
                       "gridExtra",
                       "grid",
                       "stringr",
                       "ggplot2",
                       "ckbplotr")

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

path_5  <- "Data/Raw_data_ukb/"
path_6  <- "Data/Raw_data_ckb/"
path_7  <- "Data/Project_data_all/"
path_8  <- "Results/"
path_10 <-"Tables_figures/"

### Import data ####

tab_outcomes<-readRDS(paste0(path_5,"ukb_outcomes.rds"))
tab_outcomes<-tab_outcomes %>% select(outcome,outcome_label)

tab_meta <- readRDS(paste0(path_5,"ukb_multiplex_cancer_case_cohort_meta.rds"))
tab_meta <- tab_meta %>% select(pathogen_antigen,
                                pathogen, 
                                infectious_agent,
                                antigen,
                                pathogen_label,
                                pathogen_label_long, 
                                antigen_label)

tab_meta_pp <- tab_meta %>% distinct(pathogen,.keep_all=TRUE)

results <- readRDS(paste0(path_8,"ukb_tab_results_selected.rds"))   
results <- results %>% filter(adj_for %in% c("age, sex, imd_country","age, imd_country"))
results_pp <- results %>% filter(group %in% "pathogen")
results_aa <- results %>% filter(group %in% "antigen")
results_pp <- left_join(results_pp,tab_meta_pp,by = c("exposure" = "pathogen"),relationship = "many-to-one")
results_pp <- results_pp %>% mutate(pathogen=exposure)
results_aa <- left_join(results_aa,tab_meta,by = c("exposure" = "pathogen_antigen"),relationship = "many-to-one")
results_aa <- results_aa %>% mutate(pathogen_antigen=exposure)

results <- rbind(results_pp,results_aa)
results <- left_join(results,tab_outcomes,by = "outcome",relationship = "many-to-one")

results <- results %>% mutate(label  = ifelse(group=="pathogen",pathogen_label,antigen_label),
                              est    = as.numeric(est),
                              stderr = as.numeric(stderr),
                              n_case_p = as.numeric(n_case_p))

results<-results %>% filter(pathogen %in% c(
  "hsv1",          "hsv1_gg",
  "hsv2",          "hsv2_mggunique",
  "vzv",           "vzv_gegi",
  "cmv",           "cmv_pp150n","cmv_pp28","cmv_pp52",
  "hhv6",          "hhv6_ie1a","hhv6_ie1b","hhv6_p101k",
  "hhv7",          "hhv7_u14",
  "hbv",           "hbv_hbc","hbv_hbe",
  "hcv",           "hcv_core","hcv_ns3",
  "bkv",           "bk_vp1",
  "jcv",           "jc_vp1",
  "mcv",           "mc_vp1",
  "hpv16",         "hpv16_e6","hpv16_e7","hpv16_l1",
  "hpv18",         "hpv18_l1",
  "kshv",          "kshv_k81","kshv_lana",
  "ctrachomatis",  "ctrachomatis_pgp3","ctrachomatis_mpa","ctrachomatis_mpd","ctrachomatis_porb","ctrachomatis_tdf1","ctrachomatis_tdf2",
  "hpylori",       "hpylori_cagan","hpylori_catalase","hpylori_groel","hpylori_hp1564","hpylori_vacac","hpylori_urea",
  "tgondii",       "tgondii_p22trunc","tgondii_sag1d1"))


outcome<-c("all_cause_dementia","alzheimer_dementia","any_neurodegenerative_disease","all_cause_parkinsonism")

for(ii in outcome){

results_selected<-results %>%
  filter(pop=="ukb" & outcome==ii) %>%
  mutate(est    = ifelse(exposure %in% c("hsv1","hsv2","vzv","hhv7","bkv","jcv","mcv","hpv16","hpv18"),NA,est),
         stderr = ifelse(exposure %in% c("hsv1","hsv2","vzv","hhv7","bkv","jcv","mcv","hpv16","hpv18"),NA,stderr))

row_labels<-results_selected[,c("exposure","label","pathogen_label","antigen_label","outcome_label")]
row_labels<-row_labels %>% arrange(factor(exposure, 
                            levels = c( 
  "hsv1",          "hsv1_gg",
  "hsv2",          "hsv2_mggunique",
  "vzv",           "vzv_gegi",
  "cmv",           "cmv_pp150n","cmv_pp28","cmv_pp52",
  "hhv6",          "hhv6_ie1a","hhv6_ie1b","hhv6_p101k",
  "hhv7",          "hhv7_u14",
  "hbv",           "hbv_hbc","hbv_hbe",
  "hcv",           "hcv_core","hcv_ns3",
  "bkv",           "bk_vp1",
  "jcv",           "jc_vp1",
  "mcv",           "mc_vp1",
  "hpv16",         "hpv16_e6","hpv16_e7","hpv16_l1",
  "hpv18",         "hpv18_l1",
  "kshv",          "kshv_k81","kshv_lana",
  "ctrachomatis",  "ctrachomatis_pgp3","ctrachomatis_mpa","ctrachomatis_mpd","ctrachomatis_porb","ctrachomatis_tdf1","ctrachomatis_tdf2",
  "hpylori",       "hpylori_cagan","hpylori_catalase","hpylori_groel","hpylori_hp1564","hpylori_vacac","hpylori_urea",
  "tgondii",       "tgondii_p22trunc","tgondii_sag1d1")))

row_labels$label[c(1,3,5,7,11,15,17,20,23,25,27,29,33,35,38,45,52)]<- paste0("<b>", row_labels$label[c(1,3,5,7,11,15,17,20,23,25,27,29,33,35,38,45,52)], "<b>")
row_labels$label[c(2,4,6,8:10,12:14,16,18:19,21:22,24,26,28,30:32,34,36:37,39:44,46:51,53:54)] <- glue::glue("<span style='color:transparent;'>XX</span>{row_labels$label[c(2,4,6,8:10,12:14,16,18:19,21:22,24,26,28,30:32,34,36:37,39:44,46:51,53:54)]}")
row_labels$label[c(38,45,52)]<- paste0("<i>", row_labels$label[c(38,45,52)], "<i>")
row_labels<-row_labels[,c(1,2)]

diamond_keys<-c("cmv","hhv6","hbv","hcv","kshv","ctrachomatis","hpylori","tgondii")

plot_all <- forest_plot(results_selected, 
                    col.key                       = "exposure",
                    col.est                       ="est",
                    col.stderr                    ="stderr",
                    row.labels                    = row_labels, 
                    col.right.heading             = "HR (95% CI)",
                    col.left.hjust                = 0.5,
                    col.right.hjust               = 0.5,
                    xlab                          = "Hazard Ratio",
                    base_size                     = 10,
                    scalepoints                   = TRUE,
                    xlim                          = c(0.1,10),
                    xticks                        = c(0.5,1.0,2.0),  
                    diamond                       =c("cmv","hhv6","hbv","hcv","kshv","ctrachomatis","hpylori","tgondii"),
                    nullval                       = 1)
                
title <- textGrob(paste0(results_selected$outcome_label[1],", N=",results_selected$n_cases[1]),
                  gp = gpar(cex = 0.8 ,fontface="bold"), 
                  x = unit(0, "npc") + unit(1, "lines"),
                  y = unit(0, "npc") + unit(1, "lines"),
                  just = c(-0.05,0))

footnote <- textGrob("Adjusted for age, sex and country",
                       gp = gpar(cex = 0.6), 
                       x = unit(0, "npc") + unit(1, "lines"),
                       y = unit(0, "npc") + unit(1, "lines"),
                       just = c(-0.05,3))
                   
figure<-grid.arrange(title,
                     plot_all$plot,
                     footnote,
                     nrow = 3,
                     heights = unit.c(unit(1, "mm"),unit(250, "mm"),unit(1, "mm")))

ggsave(paste0(path_10,results_selected$outcome[1],".png"),
       figure,
       bg="white",
       dpi = 450,
       width = 14,                      
       height = 28,                     
       units = "cm")

ggsave(paste0(path_11,results_selected$outcome[1],".png"),
       figure,
       bg="white",
       dpi = 450,
       width = 14,                      
       height = 28,                     
       units = "cm")

}
##############################################################################################################################################
