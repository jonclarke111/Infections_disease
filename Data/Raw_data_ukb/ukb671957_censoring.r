### SET PATHS ####

# R program ukb671957.tab created 2025-11-24 by ukb2r.cpp Mar 14 2018 16:01:22

bd <- read.table("K:\\ckb_data\\Staff_Folders\\jonathan_clarke\\UKB_771957\\ukb671957_censoring.tab", header=TRUE, sep="\t")
lvl.1965 <- c(1,2,3,4,5)
lbl.1965 <- c("Death reported to UK Biobank by a relative","NHS records indicate they are lost to follow-up","NHS records indicate they have left the UK","UK Biobank sources report they have left the UK","Participant has withdrawn consent for future linkage")
bd$f.190.0.0 <- ordered(bd$f.190.0.0, levels=lvl.1965, labels=lbl.1965)
bd$f.191.0.0 <- as.Date(bd$f.191.0.0)
bd$f.40000.0.0 <- as.Date(bd$f.40000.0.0)
bd$f.40000.1.0 <- as.Date(bd$f.40000.1.0)

saveRDS(bd,"K:/ckb_data/Staff_Folders/jonathan_clarke/Serology_2/Data/UKB_raw_data_1/ukb671957_censoring.rds")
