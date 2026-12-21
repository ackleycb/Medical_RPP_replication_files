#=============================================================================
# S2a - ESTIMATE HCCI INPATIENT PRICE-LEVEL COEFFICIENTS
#
# Program description
#   Estimates regional price-parity coefficients using stay-level inpatient
#   claims data (the HCCI stay file produced by S1). The main workhorse is
#   get_reg_output() from the macro program rpp_est_funs.R, which regresses log
#   payments on state fixed effects and controls and returns the tidy
#   coefficient table. The exported coefficient CSV is later imported by the
#   combined analysis (combined_analysis_pt2.R).
#
# Author: Calvin Ackley
#=============================================================================

library(dplyr)
library(data.table)
library(tidyr)
library(stringr)
library(ggplot2)
library(fixest)
library(broom)
library(cowplot)
library(lubridate)

#-----------------------------------------------------------------------------
# Load user path configuration (edit config.R for your environment)
#-----------------------------------------------------------------------------
source("config.R")

#-----------------------------------------------------------------------------
# Load macro programs (helper function libraries)
#   ackley_funs.R  -> %notin% and other utilities
#   rpp_est_funs.R -> get_reg_output() (unified estimation function)
#-----------------------------------------------------------------------------
source(file.path(macros_dir, "ackley_funs.R"))
source(file.path(macros_dir, "rpp_est_funs.R"))

#-----------------------------------------------------------------------------
# Estimation-stage wrapper for get_reg_output()
#   The unified get_reg_output() (in rpp_est_funs.R) returns a list
#   (all_ests + rpp_ests). This stage exports the full raw coefficient table,
#   so we wrap the function to return just `all_ests`, restoring the original
#   data-frame return contract used throughout this script. Defaults match the
#   original HCCI behavior: get_vol = TRUE (append summed-volume claim_count)
#   and get_rpp = FALSE (no state normalization here; that happens in the
#   combined analysis, S2b).
#-----------------------------------------------------------------------------
.get_reg_output_base <- get_reg_output
get_reg_output <- function(..., get_vol = TRUE, get_rpp = FALSE){
  .get_reg_output_base(..., get_vol = get_vol, get_rpp = get_rpp)$all_ests
}

#-----------------------------------------------------------------------------
# Import BETOS procedure classification (reference table)
#-----------------------------------------------------------------------------
setwd(ref_tables_hcci)
betos <- read.csv(file = 'betos_cptccs_universal_database.csv',stringsAsFactors = FALSE)
betos <- betos %>% distinct(prcdr_cd,.keep_all = TRUE) %>%
  rename(proc_cd=prcdr_cd)


#-----------------------------------------------------------------------------
# Load the stay-level inpatient file (output of the S1 collapse)
#-----------------------------------------------------------------------------
setwd(processed_data)
dat_ip <- fread(file = 'ip_stay_level_file_FULLSAMP.csv',stringsAsFactors = FALSE)

# Minor cleaning: rename payment fields, keep well-covered ESI stays, trim the
# top 1% of payments within DRG, derive length of stay, and take logs.
dat_ip_edit <- dat_ip %>%
  rename(allpay=ttl_allwd,
         totoop=ttl_oop) %>%
  filter(allpay>1,
         !is.na(allpay),
         esi_flg_share ==1,
         cvg_flg_share > .5) %>%
  group_by(drg_drvd) %>%
  mutate(
   pay_ul = quantile(allpay,.99),
    drg_volume = n(),
    los = as.numeric( difftime(admit_dt,disch_dt),units='days')
  ) %>%
  ungroup() %>%
  filter(
    prov_state %notin% c(NA,""," "),
    allpay>1,
    allpay<pay_ul
  ) %>% mutate(lallpay=log(allpay))
gc()

remove(dat_ip)
gc()

#-----------------------------------------------------------------------------
# ESTIMATION
#-----------------------------------------------------------------------------

# Baseline specification: state fixed effects with the full control set
# (sex, age band, general-acute-care flag, any-out-of-network, admission type,
# year) and DRG / discharge-status / admission-source / length-of-stay FEs.
s_base <- get_reg_output(
  dta = dat_ip_edit ,
  yvar_in = 'lallpay',
  xvars_in = "i(sex) + i(age_band_cd) + i(gac_flg) + i(any_outnet) + i(admit_type) + i(yr) + i(prov_state,'WV')",
  x_fes_in = "dstatus + admit_src + los + drg_drvd",
  samp_rest = 'baseline stay level',
  weights_in = NULL,
  clean_state=FALSE,
  get_vol = FALSE
)
gc()


# Alternative specification 1: sparser controls (sex, age band, year) with only
# DRG fixed effects.
s_alt_spec_1 <- get_reg_output(
  dta = dat_ip_edit ,
  yvar_in = 'lallpay',
  xvars_in = "i(sex) + i(age_band_cd)  + i(yr) + i(prov_state,'WV')",
  x_fes_in = "drg_drvd",
  samp_rest = 'alt spec 1',
  weights_in = NULL,
  clean_state=FALSE,
  get_vol = FALSE
)
gc()


# Alternative specification 2: add hospital (hnpi) fixed effects to spec 1.
s_alt_spec_2 <- get_reg_output(
  dta = dat_ip_edit ,
  yvar_in = 'lallpay',
  xvars_in = "i(sex) + i(age_band_cd)  + i(yr) + i(prov_state,'WV')",
  x_fes_in = "hnpi + drg_drvd",
  samp_rest = 'hospital FE',
  weights_in = NULL,
  clean_state=FALSE,
  get_vol = FALSE
)
gc()


#-----------------------------------------------------------------------------
# By selected DRG
#   Estimate the model separately for a handful of common DRGs (with hospital
#   fixed effects). A few closely-related DRGs are first merged into a single
#   code so the samples are large enough.
#-----------------------------------------------------------------------------
drg_samp <- c(775,766,885,470,392)
dat_ip_edit <- dat_ip_edit %>% mutate(drg_drvd = ifelse(drg_drvd==807,775,drg_drvd),
                            drg_drvd = ifelse(drg_drvd%in%c(785,788),766,drg_drvd),
                            )

for(i in seq_along(drg_samp)){

d_i <- dat_ip_edit %>% filter(drg_drvd==drg_samp[i])

s_i <- get_reg_output(
  dta = d_i,
  yvar_in = 'lallpay',
  xvars_in = "i(sex) + i(age_band_cd)  + i(yr) + i(prov_state,'WV')",
  x_fes_in = "hnpi",
  samp_rest = paste0('drg ',drg_samp[i]),
  weights_in = NULL,
  clean_state=FALSE,
  get_vol = FALSE
)

remove(d_i)
gc()

if(i==1){ests_drg_all <- s_i}
if(i > 1){ests_drg_all <- bind_rows(ests_drg_all,s_i)}
remove(s_i)
}


#-----------------------------------------------------------------------------
# Combine estimates into a single table and export
#-----------------------------------------------------------------------------
all_ests_out <- bind_rows(
  s_base,
  s_alt_spec_1,
  ests_drg_all

)

all_ests_out <- all_ests_out %>% arrange(desc(claim_count))

setwd(tables_for_export)
fwrite(all_ests_out,file = "rpp_coef_ests_IP_V2.csv")
