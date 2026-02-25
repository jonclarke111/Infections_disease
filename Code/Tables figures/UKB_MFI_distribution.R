
### Required packages - install if missing and load (all) ###

required_packages <- c("tidyverse",
                       "stringr",
                       "DT",
                       "tidytext",
                       "reshape",
                       "tidyr",
                       "officer",
                       "dplyr",
                       "ggplot2",
                       "gridExtra",
                       "nnet",
                       "broom",
                       "DescTools",
                       "plotrix",
                       "grid",
                       "lubridate",
                       "lattice",
                       "patchwork",
                       "qvcalc",
                       "trend",
                       "ggpubr")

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

data <- readRDS(paste0(path_7,"data_ukb_all.rds"))                          # Import participant data
data <- data %>% filter(!is.na(hsv1_pp))                                    # select participants with infections data

### Import multiplex meta data ####

tab_meta <-readRDS(paste0(path_5,"ukb_multiplex_cancer_case_cohort_meta.rds"))  # Import pathogen meta data
tab_meta <-tab_meta[,-c("antigen")]                                             # Avoid conflict in names

antigen  <- tab_meta$variable_name                      # Select sero-positive antigen variables

###  Barplot to examine sero-positive status/distribution of each antigen #### 

fun<-function(ii,plot_title){

cutoff<-as.numeric(tab_meta[tab_meta$variable_name == antigen[ii],"proposed_cutoff"]) 

plot<-ggplot(data,aes(x=data[,antigen[ii]], fill = ifelse(data[,antigen[ii]]> cutoff,"orange","turquoise"))) +
  geom_histogram(bins=50) + 
  xlab("MFI") +
  ylab("Frequency") +
  ggtitle(plot_title) +
  theme_classic() + 
  theme(axis.text.x = element_text(size = 18),
        axis.text.y = element_text(size = 18), 
        axis.title.x = element_text(face="bold", size = 18),
        axis.title.y = element_text(face="bold", size = 18),
        plot.title  = element_text(hjust=0.5,face="bold",size = 22),
        legend.position = "none")
}

plot_1 <-fun(1, "HSV-1 gg")
plot_2 <-fun(2, "HSV-2 mgG unique")
plot_3 <-fun(3, "VZV gE/gl")
plot_4 <-fun(4, "CMV pp150 Nter")
plot_5 <-fun(5, "CMV pp 28")
plot_6 <-fun(6, "CMV pp 52")
plot_7 <-fun(7, "EBV EBNA-1")
plot_8 <-fun(8, "EBV EA-D")
plot_9 <-fun(9, "EBV VCA p18")
plot_10<-fun(10, "EBV ZEBRA")
plot_11<-fun(11,"HHV-6 IE1A")
plot_12<-fun(12,"HHV-6 IE1B")
plot_13<-fun(13,"HHV-7 U14")
plot_14<-fun(14,"HHV-7 P101K")
plot_15<-fun(15,"KSHV Lana")
plot_16<-fun(16,"KSHV K81")


plot<-list(plot_1, plot_2, plot_3, 
           plot_4, plot_5, plot_6, 
           plot_7, plot_8, plot_9,
           plot_10,plot_11,plot_12,
           plot_13,plot_14,plot_15,
           plot_16)

### Panel of plots ####

make_a_plot <-function (i){gridExtra::grid.arrange(fix_panel(plot[[i]],height = unit(130,"mm")),
                                                   nrow = 1)
} 

list_of_plots <- lapply(1:length(tab_meta$variable_name), make_a_plot)

grid_of_plots <- arrangeGrob(grobs = list_of_plots,
                             nrow = 6)

title <- textGrob("eFigure 1: UKB: Distribution of median fluorescence intensity (MFI) of antigens measured",
                  gp = gpar(cex = 2 ,fontface="bold"), 
                  x = unit(0, "npc") + unit(1, "lines"),
                  y = unit(0, "npc") + unit(1, "lines"),
                  just = c(0,0))

footnote <- textGrob("For each antigen, orange and blue represent sero-status of positive and negative, respectively. ",
                     gp = gpar(cex = 1.25), 
                     x = unit(0, "npc") + unit(1, "lines"),
                     y = unit(0, "npc") + unit(1, "lines"),
                     just = c(0,3))

figure<-grid.arrange(grid_of_plots,
                     footnote,
                     nrow = 2,
                     heights = unit.c(unit(1000, "mm"),
                                      unit(1, "mm")))

ggsave(paste0(path_8,"UKB_MFI_distribution.png"),
       figure,
       bg = "white",
       dpi = 450,
       width = 60,
       height = 105,
       units = "cm")


