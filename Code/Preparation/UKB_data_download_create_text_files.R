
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

### Create test files for partial downloads ####

fields_censoring<-c(26410,     # index_of_multiple_deprivation_england
                    26427,     # index_of_multiple_deprivation_scotland
                    26426,     # index_of_multiple_deprivation_wales
                    54,        # uk_biobank_assessment_centre
                    190,       # reason_lost_to_follow_up
                    191,       # date_lost_to_follow_up
                    53,        # date_of_attending_assessment_centre
                    40000,     # date_of_death
                    40001)     # underlying_primary_cause_of_death_icd10

write.table(fields_censoring, paste0(path_3,"field_list_censoring.txt"),sep="\t",col.names=FALSE,row.names=FALSE)

fields_hes      <-c(41270,     # ICD-10: Diagnoses 
                    41271,     # ICD-9:  Diagnoses 
                    41280,     # ICD-10: Date of diagnoses
                    41281)     # ICD-9:  Date of diagnoses

write.table(fields_hes, paste0(path_3,"field_list_hes.txt"),sep="\t",col.names=FALSE,row.names=FALSE)

fields_cr       <-c(40006,     # ICD-10: Diagnoses
                    40013,     # ICD-9:  Diagnoses 
                    40005)     # ICD-10: Date of diagnoses 

write.table(fields_cr, paste0(path_3,"field_list_cr.txt"),sep="\t",col.names=FALSE,row.names=FALSE)

fields_base     <-c(31,        # sex
                    21000,     # ethnic_background
                    21003,     # age_when_attended_assessment_centre
                    6138,      # qualifications
                    845,       # age_when_completed_full_time_education
                    20116,     # smoking_status
                    20160,     # ever_smoked
                    3456,      # number_of_cigarettes_currently_smoked_daily_current_cigarette_smokers
                    20117,     # alcohol_drinker_status
                    2443,      # diabetes_diagnosed_by_doctor
                    2453,      # cancer_diagnosed_by_doctor
                    3786,      # age asthma diagnosed
                    22147,     # age asthma diagnosed by doctor
                    22127,     # doctor diagnosed asthma
                    22150,     # age copd diagnosed by doctor
                    22130,     # doctor diagnosed copd 
                    20107,     # illnesses_of_father
                    20113,     # illnesses_of_mother
                    20111,     # illnesses_of_siblings
                    21001,     # body mass index
                    23104,     # body mass index (by impedance)
                    20001,     # cancer_code_self_reported
                    20002,     # non_cancer_illness_code_self_reported
                    20003,     # treatment_medication_code
                    20004,     # operation_code
                    20008,     # age at diagnosis variable
                    22189,     # Townsend index of multiple deprivation 
                    23000,     # 1gg_antigen_for_herpes_simplex_virus_1
                    23001,     # 2mgg_unique_antigen_for_herpes_simplex_virus_2
                    23002,     # ge_gi_antigen_for_varicella_zoster_virus_
                    23003,     # vca_p18_antigen_for_epstein_barr_virus
                    23004,     # ebna_1_antigen_for_epstein_barr_virus
                    23005,     # zebra_antigen_for_epstein_barr_virus
                    23006,     # ea_d_antigen_for_epstein_barr_virus
                    23007,     # pp150_nter_antigen_for_human_cytomegalovirus
                    23008,     # pp_52_antigen_for_human_cytomegalovirus
                    23009,     # pp_28_antigen_for_human_cytomegalovirus
                    23010,     # ie1a_antigen_for_human_herpesvirus_6
                    23011,     # ie1b_antigen_for_human_herpesvirus_6
                    23012,     # p101_k_antigen_for_human_herpesvirus_6
                    23013,     # u14_antigen_for_human_herpesvirus_7
                    23014,     # lana_antigen_for_kaposis_sarcoma_associated_herpesvirus
                    23015,     # k81_antigen_for_kaposis_sarcoma_associated_herpesvirus
                    23016,     # hbc_antigen_for_hepatitis_b_virus
                    23017,     # hbe_antigen_for_hepatitis_b_virus
                    23018,     # core_antigen_for_hepatitis_c_virus
                    23019,     # ns3_antigen_for_hepatitis_c_virus
                    23020,     # p22_antigen_for_toxoplasma_gondii
                    23021,     # sag1_antigen_for_toxoplasma_gondii
                    23022,     # htlv_1_gag_antigen_for_human_t_lymphotropic_virus_1
                    23023,     # htlv_1_env_antigen_for_human_t_lymphotropic_virus_1
                    23024,     # hiv_1_gag_antigen_for_human_immunodeficiency_virus
                    23025,     # hiv_1_env_antigen_for_human_immunodeficiency_virus
                    23026,     # bk_vp1_antigen_for_human_polyomavirus_bkv
                    23027,     # jc_vp1_antigen_for_human_polyomavirus_jcv
                    23028,     # mc_vp1_antigen_for_merkel_cell_polyomavirus
                    23029,     # l1_antigen_for_human_papillomavirus_type_16
                    23030,     # e6_antigen_for_human_papillomavirus_type_16#
                    23031,     # e7_antigen_for_human_papillomavirus_type_16
                    23032,     # l1_antigen_for_human_papillomavirus_type_18
                    23033,     # momp_d_antigen_for_chlamydia_trachomatis
                    23034,     # momp_a_antigen_for_chlamydia_trachomatis
                    23035,     # tarp_d_f1_antigen_for_chlamydia_trachomatis
                    23036,     # tarp_d_f2_antigen_for_chlamydia_trachomatis
                    23037,     # porb_antigen_for_chlamydia_trachomatis
                    23038,     # pgp3_antigen_for_chlamydia_trachomatis
                    23039,     # caga_antigen_for_helicobacter_pylori
                    23040,     # vaca_antigen_for_helicobacter_pylori
                    23041,     # omp_antigen_for_helicobacter_pylori
                    23042,     # groel_antigen_for_helicobacter_pylori
                    23043,     # catalase_antigen_for_helicobacter_pylori
                    23044,     # urea_antigen_for_helicobacter_pylori
                    23050,     # hsv_1_seropositivity_for_herpes_simplex_virus_1
                    23051,     # hsv_2_seropositivity_for_herpes_simplex_virus_2
                    23052,     # vzv_seropositivity_for_varicella_zoster_virus_
                    23053,     # ebv_seropositivity_for_epstein_barr_virus
                    23054,     # cmv_seropositivity_for_human_cytomegalovirus
                    23055,     # hhv_6_overall_seropositivity_for_human_herpesvirus_6
                    23056,     # hhv_6a_seropositivity_for_human_herpesvirus_6
                    23057,     # hhv_6b_seropositivity_for_human_herpesvirus_6
                    23058,     # hhv_7_seropositivity_for_human_herpesvirus_7
                    23059,     # kshv_seropositivity_for_kaposis_sarcoma_associated_herpesvirus
                    23060,     # hbv_seropositivity_for_hepatitis_b_virus
                    23061,     # hcv_seropositivity_for_hepatitis_c_virus
                    23062,     # t_gondii_seropositivity_for_toxoplasma_gondii
                    23063,     # htlv_1_seropositivity_for_human_t_lymphotropic_virus_1
                    23064,     # hiv_1_seropositivity_for_human_immunodeficiency_virus
                    23065,     # bkv_seropositivity_for_human_polyomavirus_bkv
                    23066,     # jcv_seropositivity_for_human_polyomavirus_jcv
                    23067,     # mcv_seropositivity_for_merkel_cell_polyomavirus
                    23068,     # hpv_16_definition_i_seropositivity_for_human_papillomavirus_type_16
                    23069,     # hpv_18_seropositivity_for_human_papillomavirus_type_18
                    23070,     # c_trachomatis_definition_i_seropositivity_for_chlamydia_trachomatis
                    23071,     # c_trachomatis_definition_ii_seropositivity_for_chlamydia_trachomatis
                    23073,     # h_pylori_definition_i_seropositivity_for_helicobacter_pylori
                    23074,     # h_pylori_definition_ii_seropositivity_for_helicobacter_pylori
                    23075      # hpv_16_definition_ii_seropositivity_for_human_papillomavirus_type_16
)

write.table(fields_base, paste0(path_3,"field_list_base.txt"),sep="\t",col.names=FALSE,row.names=FALSE)


fields_alg     <-c(42000,     # date of mi
                   42001,
                   42002,     # date of stemi
                   42003,
                   42004,     # date of nstemi
                   42005,
                   42006,     # date of stroke
                   42007,
                   42008,     # date of isc stroke
                   42009,
                   42010,     # date of ih stroke
                   42011,
                   42012,     # date of sh stroke
                   42013,
                   42014,     # date of asthma
                   42015,
                   42016,     # date of copd
                   42017,
                   42018,     # date of all cause dementia
                   42019,
                   42020,     # date of alzheimer
                   42021,
                   42022,     # date of vascular dementia
                   42023,
                   42024,     # date of frontotemporal dementia
                   42025,
                   42026,     # date of end stage renal disease report
                   42027,
                   42028,     # date of mnd report
                   42029,
                   42030,      # date of all cause parkinson disease report
                   42031,
                   42032,      # date of parkinson disease report
                   42033,
                   42034,
                   42035,
                   42036,
                   42037
                    
)


write.table(fields_alg, paste0(path_3,"field_list_alg.txt"),sep="\t",col.names=FALSE,row.names=FALSE)

fields_proteins<-c(
                    30900,     # 
                    30901,     # 
                    30902      #
                    )     

write.table(fields_proteins, paste0(path_3,"field_list_proteins.txt"),sep="\t",col.names=FALSE,row.names=FALSE)


fields_metabolomics<-c(
 
  23474,	# 3-Hydroxybutyrate
  23475,	# Acetate
  23476,	# Acetoacetate
  23477,	# Acetone
  23460,	# Alanine
  23479,	# Albumin
  23440,	# Apolipoprotein A1
  23439,	# Apolipoprotein B
  23441,	# Apolipoprotein B to Apolipoprotein A1 ratio
  23433,	# Average Diameter for HDL Particles
  23432,	# Average Diameter for LDL Particles
  23431,	# Average Diameter for VLDL Particles
  23484,	# Cholesterol in Chylomicrons and Extremely Large VLDL
  23526,	# Cholesterol in IDL
  23561,	# Cholesterol in Large HDL
  23533,	# Cholesterol in Large LDL
  23498,	# Cholesterol in Large VLDL
  23568,	# Cholesterol in Medium HDL
  23540,	# Cholesterol in Medium LDL
  23505,	# Cholesterol in Medium VLDL
  23575,	# Cholesterol in Small HDL
  23547,	# Cholesterol in Small LDL
  23512,	# Cholesterol in Small VLDL
  23554,	# Cholesterol in Very Large HDL
  23491,	# Cholesterol in Very Large VLDL
  23519,	# Cholesterol in Very Small VLDL
  23580,	# Cholesterol to Total Lipids in Chylomicrons and Extremely Large VLDL percentage
  23610,	# Cholesterol to Total Lipids in IDL percentage
  23635,	# Cholesterol to Total Lipids in Large HDL percentage
  23615,	# Cholesterol to Total Lipids in Large LDL percentage
  23590,	# Cholesterol to Total Lipids in Large VLDL percentage
  23640,	# Cholesterol to Total Lipids in Medium HDL percentage
  23620,	# Cholesterol to Total Lipids in Medium LDL percentage
  23595,	# Cholesterol to Total Lipids in Medium VLDL percentage
  23645,	# Cholesterol to Total Lipids in Small HDL percentage
  23625,	# Cholesterol to Total Lipids in Small LDL percentage
  23600,	# Cholesterol to Total Lipids in Small VLDL percentage
  23630,	# Cholesterol to Total Lipids in Very Large HDL percentage
  23585,	# Cholesterol to Total Lipids in Very Large VLDL percentage
  23605,	# Cholesterol to Total Lipids in Very Small VLDL percentage
  23485,	# Cholesteryl Esters in Chylomicrons and Extremely Large VLDL
  23418,	# Cholesteryl Esters in HDL
  23527,	# Cholesteryl Esters in IDL
  23417,	# Cholesteryl Esters in LDL
  23562,	# Cholesteryl Esters in Large HDL
  23534,	# Cholesteryl Esters in Large LDL
  23499,	# Cholesteryl Esters in Large VLDL
  23569,	# Cholesteryl Esters in Medium HDL
  23541,	# Cholesteryl Esters in Medium LDL
  23506,	# Cholesteryl Esters in Medium VLDL
  23576,	# Cholesteryl Esters in Small HDL
  23548,	# Cholesteryl Esters in Small LDL
  23513,	# Cholesteryl Esters in Small VLDL
  23416,	# Cholesteryl Esters in VLDL
  23555,	# Cholesteryl Esters in Very Large HDL
  23492,	# Cholesteryl Esters in Very Large VLDL
  23520,	# Cholesteryl Esters in Very Small VLDL
  23581,	# Cholesteryl Esters to Total Lipids in Chylomicrons and Extremely Large VLDL percentage
  23611,	# Cholesteryl Esters to Total Lipids in IDL percentage
  23636,	# Cholesteryl Esters to Total Lipids in Large HDL percentage
  23616,	# Cholesteryl Esters to Total Lipids in Large LDL percentage
  23591,	# Cholesteryl Esters to Total Lipids in Large VLDL percentage
  23641,	# Cholesteryl Esters to Total Lipids in Medium HDL percentage
  23621,	# Cholesteryl Esters to Total Lipids in Medium LDL percentage
  23596,	# Cholesteryl Esters to Total Lipids in Medium VLDL percentage
  23646,	# Cholesteryl Esters to Total Lipids in Small HDL percentage
  23626,	# Cholesteryl Esters to Total Lipids in Small LDL percentage
  23601,	# Cholesteryl Esters to Total Lipids in Small VLDL percentage
  23631,	# Cholesteryl Esters to Total Lipids in Very Large HDL percentage
  23586,	# Cholesteryl Esters to Total Lipids in Very Large VLDL percentage
  23606,	# Cholesteryl Esters to Total Lipids in Very Small VLDL percentage
  23473,	# Citrate
  23404,	# Clinical LDL Cholesterol
  23481,	# Concentration of Chylomicrons and Extremely Large VLDL Particles
  23430,	# Concentration of HDL Particles
  23523,	# Concentration of IDL Particles
  23429,	# Concentration of LDL Particles
  23558,	# Concentration of Large HDL Particles
  23530,	# Concentration of Large LDL Particles
  23495,	# Concentration of Large VLDL Particles
  23565,	# Concentration of Medium HDL Particles
  23537,	# Concentration of Medium LDL Particles
  23502,	# Concentration of Medium VLDL Particles
  23572,	# Concentration of Small HDL Particles
  23544,	# Concentration of Small LDL Particles
  23509,	# Concentration of Small VLDL Particles
  23428,	# Concentration of VLDL Particles
  23551,	# Concentration of Very Large HDL Particles
  23488,	# Concentration of Very Large VLDL Particles
  23516,	# Concentration of Very Small VLDL Particles
  23478,	# Creatinine
  23443,	# Degree of Unsaturation
  23450,	# Docosahexaenoic Acid
  23457,	# Docosahexaenoic Acid to Total Fatty Acids percentage
  23486,	# Free Cholesterol in Chylomicrons and Extremely Large VLDL
  23422,	# Free Cholesterol in HDL
  23528,	# Free Cholesterol in IDL
  23421,	# Free Cholesterol in LDL
  23563,	# Free Cholesterol in Large HDL
  23535,	# Free Cholesterol in Large LDL
  23500,	# Free Cholesterol in Large VLDL
  23570,	# Free Cholesterol in Medium HDL
  23542,	# Free Cholesterol in Medium LDL
  23507,	# Free Cholesterol in Medium VLDL
  23577,	# Free Cholesterol in Small HDL
  23549,	# Free Cholesterol in Small LDL
  23514,	# Free Cholesterol in Small VLDL
  23420,	# Free Cholesterol in VLDL
  23556,	# Free Cholesterol in Very Large HDL
  23493,	# Free Cholesterol in Very Large VLDL
  23521,	# Free Cholesterol in Very Small VLDL
  23582,	# Free Cholesterol to Total Lipids in Chylomicrons and Extremely Large VLDL percentage
  23612,	# Free Cholesterol to Total Lipids in IDL percentage
  23637,	# Free Cholesterol to Total Lipids in Large HDL percentage
  23617,	# Free Cholesterol to Total Lipids in Large LDL percentage
  23592,	# Free Cholesterol to Total Lipids in Large VLDL percentage
  23642,	# Free Cholesterol to Total Lipids in Medium HDL percentage
  23622,	# Free Cholesterol to Total Lipids in Medium LDL percentage
  23597,	# Free Cholesterol to Total Lipids in Medium VLDL percentage
  23647,	# Free Cholesterol to Total Lipids in Small HDL percentage
  23627,	# Free Cholesterol to Total Lipids in Small LDL percentage
  23602,	# Free Cholesterol to Total Lipids in Small VLDL percentage
  23632,	# Free Cholesterol to Total Lipids in Very Large HDL percentage
  23587,	# Free Cholesterol to Total Lipids in Very Large VLDL percentage
  23607,	# Free Cholesterol to Total Lipids in Very Small VLDL percentage
  23470,	# Glucose
  20280,	# Glucose-lactate
  23461,	# Glutamine
  23462,	# Glycine
  23480,	# Glycoprotein Acetyls
  23406,	# HDL Cholesterol
  23463,	# Histidine
  23465,	# Isoleucine
  23405,	# LDL Cholesterol
  23471,	# Lactate
  23466,	# Leucine
  23449,	# Linoleic Acid
  23456,	# Linoleic Acid to Total Fatty Acids percentage
  23447,	# Monounsaturated Fatty Acids
  23454,	# Monounsaturated Fatty Acids to Total Fatty Acids percentage
  23444,	# Omega-3 Fatty Acids
  23451,	# Omega-3 Fatty Acids to Total Fatty Acids percentage
  23445,	# Omega-6 Fatty Acids
  23459,	# Omega-6 Fatty Acids to Omega-3 Fatty Acids ratio
  23452,	# Omega-6 Fatty Acids to Total Fatty Acids percentage
  23468,	# Phenylalanine
  23437,	# Phosphatidylcholines
  23434,	# Phosphoglycerides
  23483,	# Phospholipids in Chylomicrons and Extremely Large VLDL
  23414,	# Phospholipids in HDL
  23525,	# Phospholipids in IDL
  23413,	# Phospholipids in LDL
  23560,	# Phospholipids in Large HDL
  23532,	# Phospholipids in Large LDL
  23497,	# Phospholipids in Large VLDL
  23567,	# Phospholipids in Medium HDL
  23539,	# Phospholipids in Medium LDL
  23504,	# Phospholipids in Medium VLDL
  23574,	# Phospholipids in Small HDL
  23546,	# Phospholipids in Small LDL
  23511,	# Phospholipids in Small VLDL
  23412,	# Phospholipids in VLDL
  23553,	# Phospholipids in Very Large HDL
  23490,	# Phospholipids in Very Large VLDL
  23518,	# Phospholipids in Very Small VLDL
  23579,	# Phospholipids to Total Lipids in Chylomicrons and Extremely Large VLDL percentage
  23609,	# Phospholipids to Total Lipids in IDL percentage
  23634,	# Phospholipids to Total Lipids in Large HDL percentage
  23614,	# Phospholipids to Total Lipids in Large LDL percentage
  23589,	# Phospholipids to Total Lipids in Large VLDL percentage
  23639,	# Phospholipids to Total Lipids in Medium HDL percentage
  23619,	# Phospholipids to Total Lipids in Medium LDL percentage
  23594,	# Phospholipids to Total Lipids in Medium VLDL percentage
  23644,	# Phospholipids to Total Lipids in Small HDL percentage
  23624,	# Phospholipids to Total Lipids in Small LDL percentage
  23599,	# Phospholipids to Total Lipids in Small VLDL percentage
  23629,	# Phospholipids to Total Lipids in Very Large HDL percentage
  23584,	# Phospholipids to Total Lipids in Very Large VLDL percentage
  23604,	# Phospholipids to Total Lipids in Very Small VLDL percentage
  23446,	# Polyunsaturated Fatty Acids
  23458,	# Polyunsaturated Fatty Acids to Monounsaturated Fatty Acids ratio
  23453,	# Polyunsaturated Fatty Acids to Total Fatty Acids percentage
  23472,	# Pyruvate
  23402,	# Remnant Cholesterol (Non-HDL, Non-LDL -Cholesterol)
  23448,	# Saturated Fatty Acids
  23455,	# Saturated Fatty Acids to Total Fatty Acids percentage
  20281,	# Spectrometer-corrected alanine
  23438,	# Sphingomyelins
  23400,	# Total Cholesterol
  23401,	# Total Cholesterol Minus HDL-C
  23436,	# Total Cholines
  23464,	# Total Concentration of Branched-Chain Amino Acids (Leucine + Isoleucine + Valine)
  23427,	# Total Concentration of Lipoprotein Particles
  23415,	# Total Esterified Cholesterol
  23442,	# Total Fatty Acids
  23419,	# Total Free Cholesterol
  23482,	# Total Lipids in Chylomicrons and Extremely Large VLDL
  23426,	# Total Lipids in HDL
  23524,	# Total Lipids in IDL
  23425,	# Total Lipids in LDL
  23559,	# Total Lipids in Large HDL
  23531,	# Total Lipids in Large LDL
  23496,	# Total Lipids in Large VLDL
  23423,	# Total Lipids in Lipoprotein Particles
  23566,	# Total Lipids in Medium HDL
  23538,	# Total Lipids in Medium LDL
  23503,	# Total Lipids in Medium VLDL
  23573,	# Total Lipids in Small HDL
  23545,	# Total Lipids in Small LDL
  23510,	# Total Lipids in Small VLDL
  23424,	# Total Lipids in VLDL
  23552,	# Total Lipids in Very Large HDL
  23489,	# Total Lipids in Very Large VLDL
  23517,	# Total Lipids in Very Small VLDL
  23411,	# Total Phospholipids in Lipoprotein Particles
  23407,	# Total Triglycerides
  23487,	# Triglycerides in Chylomicrons and Extremely Large VLDL
  23410,	# Triglycerides in HDL
  23529,	# Triglycerides in IDL
  23409,	# Triglycerides in LDL
  23564,	# Triglycerides in Large HDL
  23536,	# Triglycerides in Large LDL
  23501,	# Triglycerides in Large VLDL
  23571,	# Triglycerides in Medium HDL
  23543,	# Triglycerides in Medium LDL
  23508,	# Triglycerides in Medium VLDL
  23578,	# Triglycerides in Small HDL
  23550,	# Triglycerides in Small LDL
  23515,	# Triglycerides in Small VLDL
  23408,	# Triglycerides in VLDL
  23557,	# Triglycerides in Very Large HDL
  23494,	# Triglycerides in Very Large VLDL
  23522,	# Triglycerides in Very Small VLDL
  23435,	# Triglycerides to Phosphoglycerides ratio
  23583,	# Triglycerides to Total Lipids in Chylomicrons and Extremely Large VLDL percentage
  23613,	# Triglycerides to Total Lipids in IDL percentage
  23638,	# Triglycerides to Total Lipids in Large HDL percentage
  23618,	# Triglycerides to Total Lipids in Large LDL percentage
  23593,	# Triglycerides to Total Lipids in Large VLDL percentage
  23643,	# Triglycerides to Total Lipids in Medium HDL percentage
  23623,	# Triglycerides to Total Lipids in Medium LDL percentage
  23598,	# Triglycerides to Total Lipids in Medium VLDL percentage
  23648,	# Triglycerides to Total Lipids in Small HDL percentage
  23628,	# Triglycerides to Total Lipids in Small LDL percentage
  23603,	# Triglycerides to Total Lipids in Small VLDL percentage
  23633,	# Triglycerides to Total Lipids in Very Large HDL percentage
  23588,	# Triglycerides to Total Lipids in Very Large VLDL percentage
  23608,	# Triglycerides to Total Lipids in Very Small VLDL percentage
  23469,	# Tyrosine
  23403,  # VLDL Cholesterol
  23467	  # Valine
 
)     

write.table(fields_metabolomics, paste0(path_3,"field_list_metabolomics.txt"),sep="\t",col.names=FALSE,row.names=FALSE)




### Command line code ####
#
## Run download code from UKB_671957 using CMD ####

# ukbconv ukb671957.enc_ukb r -eencoding.dat -ifield_list_xxx.txt

# File saved to same location

# Rename files

# ukb671957.log as ukb671957_xxx.log
# ukb671957.tab as ukb671957_xxx.tab
# ukb671957.r as ukb671957_xxx.r

# Move files to UKB_raw_data_1

# open .r file and save as:

# saveRDS(bd,"K:/ckb_data/Staff_Folders/jonathan_clarke/Serology_3/Data/UKB_raw_data/ukb671957_censoring.rds")
# saveRDS(bd,"K:/ckb_data/Staff_Folders/jonathan_clarke/Serology_3/Data/UKB_raw_data/ukb671957_cr.rds")
# saveRDS(bd,"K:/ckb_data/Staff_Folders/jonathan_clarke/Serology_3/Data/UKB_raw_data/ukb671957_hes.rds")
# saveRDS(bd,"K:/ckb_data/Staff_Folders/jonathan_clarke/Serology_3/Data/UKB_raw_data/ukb671957_base.rds")

############################################################################################################################################
