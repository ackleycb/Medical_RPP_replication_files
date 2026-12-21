#=============================================================================
# S2b - COMBINED ANALYSIS, PART 2
#   Service-category correlation matrix, full numerical estimate
#   tables, and the cross-category dispersion summary.
#
# WHAT THIS PROGRAM DOES
#   1. Reloads the collapsed MarketScan cells and re-estimates the baseline
#      state price levels (IP / OP / PHYS), plus estimates by RBCS category.
#   2. Imports the HCCI coefficient CSVs (S2a output) and derives the
#      corresponding state price levels.
#   3. Builds the correlation matrix across service (sub)categories, the full
#      per-state estimate tables, and the dispersion summary vs. the BEA RPPs.
#
# INPUTS  : collapsed MarketScan cells (raw_claim); reference tables
#           (ref_tables); HCCI coefficient CSVs (hcci_ests); BEA RPPs.
# OUTPUTS : LaTeX tables (console).
#
# Set all paths in config.R before running.

# Author: Calvin Ackley
#=============================================================================

#-------------------------------------------------------------------------
# Packages
#-------------------------------------------------------------------------
library(tidyr)
library(dplyr)
library(ggplot2)
library(data.table)
library(stringr)
library(cowplot)
library(fixest)
library(broom)
library(kableExtra)
library(usmap)
library(readxl)

#-------------------------------------------------------------------------
# Load user path configuration (edit config.R for your environment)
#-------------------------------------------------------------------------
source("config.R")

#-------------------------------------------------------------------------
# Load macro programs (helper function libraries loaded by this program)
#   ackley_funs.R      -> %notin% and other utilities
#   control_programs.R -> plotting themes / palettes
#   rpp_est_funs.R     -> get_reg_output() (estimation)
#-------------------------------------------------------------------------
source(file.path(macros_dir, "ackley_funs.R"))
source(file.path(macros_dir, "control_programs.R"))
source(file.path(macros_dir, "rpp_est_funs.R"))

#-------------------------------------------------------------------------
# Load supplementary / reference data
#-------------------------------------------------------------------------
setwd(ref_tables)
betos_dat <- fread(file = 'betos_cptccs_universal_database.csv',stringsAsFactors = FALSE)
betos_dat <- betos_dat %>% distinct(prcdr_cd,.keep_all = TRUE)

cpt_ref <- read.delim(file = 'REF_CPT.txt', sep = '|')
cpt_ref <- cpt_ref %>% mutate(proc_code_mc055 = PROC_CODE) %>% select(proc_code_mc055,CPT_DESC)

#Deflator
pce_deflator <- read.csv('pce_deflators_2000_2023.csv', stringsAsFactors = FALSE)

#State xwalk
state_xwalk <- read_excel('mkscn_egeoloc.xlsx')
state_xwalk <- state_xwalk %>% mutate(Value=as.numeric(Value))
msa_xwalk <- read_excel('mkscn_msa.xlsx')

#-------------------------------------------------------------------------
# Load MarketScan outpatient & physician claims cells
#   (Same preamble as combined_analysis_pt1.R, but the BETOS join additionally brings in
#    RBCS_Cat_Desc, which is needed for the by-RBCS-category estimates below.)
#-------------------------------------------------------------------------
setwd(raw_claim)
dat_op <- fread(file = 'mscan_op_fac_collapsed_2017_2022.csv',sep = ',' ,stringsAsFactors = FALSE )
dat_phys <- fread(file = 'mscan_op_ip_phys_collapsed_2017_2022.csv',sep = ',' ,stringsAsFactors = FALSE )
colnames(dat_op) <- tolower(colnames(dat_op))
colnames(dat_phys) <- tolower(colnames(dat_phys))


dat_op_edit <- dat_op %>%
  rename(
    allpay = mean_allpay,
    lallpay= mean_lallpay,
    proc_cd= proc1,
    pos = stdplac,
    provcat = stdprov) %>%
  left_join(.,state_xwalk %>% select(Value,state_cd), by=c('egeoloc'='Value')) %>%
  left_join(.,betos_dat %>% select(prcdr_cd,RBCS_Cat,RBCS_Cat_Desc,RBCS_Cat_Subcat,RBCS_ID,cpt_cat1),by=c('proc_cd'='prcdr_cd')) %>%
  filter(
    yr %in% c(2018:2022),
    !is.na(state_cd),
    state_cd %notin% c('PR'),
    !is.na(provcat),
    !is.na(pos),
    paidntwk %notin% c(""," ",NA)) %>%
  mutate(agg_pay = allpay*volume)


dat_phys_edit <- dat_phys %>%
  rename(
    allpay = mean_allpay,
    lallpay= mean_lallpay,
    proc_cd= proc1,
    pos = stdplac,
    provcat = stdprov) %>%
  left_join(.,state_xwalk %>% select(Value,state_cd), by=c('egeoloc'='Value')) %>%
  left_join(.,betos_dat %>% select(prcdr_cd,RBCS_Cat,RBCS_Cat_Desc,RBCS_Cat_Subcat,RBCS_ID,cpt_cat1),by=c('proc_cd'='prcdr_cd')) %>%
  filter(
    yr %in% c(2018:2022),
    !is.na(state_cd),
    state_cd %notin% c('PR'),
    !is.na(provcat),
    !is.na(pos),
    !is.na(procmod),
    paidntwk %notin% c(""," ",NA)) %>%
  mutate(agg_pay = allpay*volume)



#-------------------------------------------------------------------------
# Load MarketScan inpatient claims
#-------------------------------------------------------------------------
setwd(raw_claim)
dat_ip <- fread(file = 'mscan_ip_cleaned_2017_2022.csv',sep = ',' ,stringsAsFactors = FALSE )
colnames(dat_ip) <- tolower(colnames(dat_ip))


dat_ip_edit <- dat_ip %>%
  select(-starts_with('dx'),-starts_with('poa')) %>%
  rename(
    allpay = allpay_fac,
    drg_cd=drg,
    admit_type=admtyp,
    los=days,
    yr=year) %>%
  left_join(.,state_xwalk %>% select(Value,state_cd), by=c('egeoloc'='Value')) %>%
  filter(
    yr %in% c(2018:2022),
    !is.na(state_cd),
    !is.na(allpay),
    !is.na(dstatus),
    !is.na(admit_type),
    !is.na(sex),
    !is.na(agegrp),
    state_cd %notin% c('PR')) %>%
  mutate(
    lallpay= log(allpay)) %>%
  group_by(drg_cd) %>%
  mutate(pay_ul = quantile(allpay,.99),
         drg_volume = n()) %>%
  ungroup() %>%
  filter(
    allpay>0,
    allpay < pay_ul
  )


#------------------------------------------------------------
# Aggregate expenditure weights (IP .26 / OP .31 / PHYS .43)
#------------------------------------------------------------
total_op <- sum(dat_op_edit %>% filter(yr==2018) %>% select(agg_pay) %>% pull(),na.rm=TRUE)
total_phys <- sum(dat_phys_edit %>% filter(yr==2018) %>% select(agg_pay) %>% pull(),na.rm=TRUE)
total_ip <- sum(dat_ip_edit %>% filter(yr==2018) %>% select(allpay) %>% pull(),na.rm=TRUE)

total_op/(total_ip+total_op+total_phys)
total_ip/(total_ip+total_op+total_phys)
total_phys/(total_ip+total_op+total_phys)

d_weights <- tibble(dset = c('ip','op','phys'),tos_wght=c(.26,.31,.43))

#-------------------------------------------------------------------------
# ESTIMATION (MarketScan baseline, same specs as combined_analysis_pt1.R)
#-------------------------------------------------------------------------

s_base_op <- get_reg_output(
  dat_op_edit,
  yvar_in = 'lallpay',
  xvars_in = "i(yr) + i(paidntwk) + i(state_cd,'WV')",
  x_fes_in = "pos + provcat + proc_cd + procmod",
  geovar = 'state_cd',
  ses = 'cluster',
  weights_in='volume')


s_base_phys <- get_reg_output(
  dat_phys_edit,
  yvar_in = 'lallpay',
  xvars_in = "i(yr) + i(paidntwk) + i(ip_flag) + i(state_cd,'WV')",
  x_fes_in = "pos + provcat + proc_cd + procmod",
  geovar = 'state_cd',
  ses = 'cluster',
  weights_in='volume')


s_base_ip <- get_reg_output(
  dat_ip_edit,
  yvar_in = 'lallpay',
  xvars_in = "i(agegrp) + i(sex) + i(admit_type) + i(yr) + i(state_cd,'WV')",
  x_fes_in = "dstatus + los + drg_cd",
  geovar = 'state_cd',
  ses = 'cluster',
  weights_in=NULL)

#-------------------------------------------------------------------------
# MarketScan estimates by RBCS category
#   Re-run the OP and PHYS models within each of the five core RBCS categories.
#-------------------------------------------------------------------------
core_rbcs <- c("E&M","Imaging","Procedure","Test","Treatment")

# get_ests(): loop the baseline OP/PHYS spec over each core RBCS category and
# stack the resulting state price levels, tagged by category.
get_ests <- function(dta){
  for(i in seq_along(core_rbcs)){
    s_base_i <- get_reg_output(
      dta %>% filter(RBCS_Cat_Desc==core_rbcs[i]),
      yvar_in = 'lallpay',
      xvars_in = "i(yr) + i(paidntwk) + i(state_cd,'WV')",
      x_fes_in = "pos + provcat + proc_cd + procmod",
      geovar = 'state_cd',
      ses = 'cluster',
      samp_rest = paste0(core_rbcs[i]),
      weights_in='volume')

    if(i==1){s_out <- s_base_i$rpp_ests %>% mutate(rbcs = core_rbcs[i])}
    if(i>1){s_out <- bind_rows(s_out,
                               s_base_i$rpp_ests %>% mutate(rbcs = core_rbcs[i]))}

  }
  return(s_out)
}

ests_rbcs_phys <- get_ests(dta = dat_phys_edit)
ests_rbcs_fac <- get_ests(dta = dat_op_edit)

#-------------------------------------------------------------------------
# Stack all MarketScan estimates (aggregate service groups + by-RBCS).
#-------------------------------------------------------------------------
all_ests_mscan <- bind_rows(
  s_base_ip$rpp_ests %>% mutate(rbcs = 'All IP',dset='ip'),
  s_base_op$rpp_ests %>% mutate(rbcs = 'All OP',dset='op'),
  s_base_phys$rpp_ests %>% mutate(rbcs = 'All PHYS',dset='phys'),
  ests_rbcs_phys %>% mutate(dset=paste0('phys_',rbcs)),
  ests_rbcs_fac %>% mutate(dset=paste0('op_',rbcs))
) %>% mutate(dbase='mscan',id=dset)


#-------------------------------------------------------------------------
# Load HCCI coefficient estimates (S2a output) and derive price levels
#-------------------------------------------------------------------------
setwd(hcci_ests)


dat_hcci_ip <- fread(file='rpp_coef_ests_IP_REVISED.csv',stringsAsFactors = FALSE)
dat_hcci_op <- fread(file='rpp_coef_ests_OP_REVISED.csv',stringsAsFactors = FALSE)
dat_hcci_phys <- fread(file='rpp_coef_ests_PHYS_REVISED.csv',stringsAsFactors = FALSE)

# get_rpp(): from a raw HCCI coefficient table, keep the provider-state fixed
# effects, exponentiate, add the WV reference (=1), and normalize to a
# mean-relative price level (delta_hat_norm).
get_rpp <- function(dta){
  sdat_coefs_rpp <- dta %>%
    filter(str_detect(term,"prov_state")) %>%
    mutate(
      term = str_remove(term,"prov_state::"),
      delta_hat = exp(estimate)
    ) %>%
    bind_rows(
      data.frame(term="WV",estime=0,std.error=0,delta_hat=1)
    ) %>%
    mutate(
      delta_hat_se = std.error*exp(estimate),
      price_quintile = ntile(delta_hat,5),
      delta_mean = mean(delta_hat),
      delta_hat_norm = delta_hat/delta_mean,
    ) %>% select(term,estimate,std.error,delta_hat_norm,delta_hat_se,price_quintile)
}

# Derive HCCI price levels for each service group and RBCS category, selecting
# the relevant baseline / category sample from each coefficient file.
all_ests_hcci <- bind_rows(
  get_rpp(dat_hcci_ip %>% filter(samp_notes=="baseline stay level")) %>% mutate(dset='ip'),
  get_rpp(dat_hcci_op %>% filter(samp_notes=="baseline")) %>% mutate(dset='op'),
  get_rpp(dat_hcci_phys %>% filter(samp_notes=="baseline")) %>% mutate(dset='phys'),

  get_rpp(dat_hcci_phys %>% filter(samp_notes=="rbcs cat E&M")) %>% mutate(dset="phys_E&M"),
  get_rpp(dat_hcci_phys %>% filter(samp_notes=="rbcs cat Imaging")) %>% mutate(dset="phys_Imaging"),
  get_rpp(dat_hcci_phys %>% filter(samp_notes=="rbcs cat Procedure")) %>% mutate(dset="phys_Procedure"),
  get_rpp(dat_hcci_phys %>% filter(samp_notes=="rbcs cat Test")) %>% mutate(dset="phys_Test"),
  get_rpp( dat_hcci_phys %>% filter(samp_notes=="rbcs cat Treatment")) %>% mutate(dset="phys_Treatment"),

  get_rpp(dat_hcci_op %>% filter(samp_notes=="rbcs cat E&M")) %>% mutate(dset="op_E&M"),
  get_rpp(dat_hcci_op %>% filter(samp_notes=="rbcs cat Imaging")) %>% mutate(dset="op_Imaging"),
  get_rpp(dat_hcci_op %>% filter(samp_notes=="rbcs cat Procedure")) %>% mutate(dset="op_Procedure"),
  get_rpp(dat_hcci_op %>% filter(samp_notes=="rbcs cat Test")) %>% mutate(dset="op_Test"),
  get_rpp(dat_hcci_op %>% filter(samp_notes=="rbcs cat Treatment")) %>% mutate(dset="op_Treatment")

  ) %>% mutate(id=dset)


# Average the MarketScan and HCCI price levels within state x service group.
all_ests_mscan_hcci <- bind_rows(
  all_ests_mscan %>% mutate(dbase='mscan'),
  all_ests_hcci
) %>%
  group_by(term,id) %>%
  summarise(
    delta_hat_norm = mean(delta_hat_norm)
  ) %>% ungroup()

# Ordered list of service (sub)categories used as the rows/cols of the matrix.
ids <- c("ip","op","phys","phys_E&M","phys_Imaging","phys_Procedure","phys_Test","phys_Treatment",
         "op_E&M","op_Imaging","op_Procedure","op_Test","op_Treatment")


#-------------------------------------------------------------------------
# TABLE A4 - Cross-category correlation matrix
#   Correlation of state price levels between every pair of service groups.
#   NOTE: this get_ests() (matrix builder) intentionally shadows the earlier
#   get_ests() (RBCS estimator); the RBCS estimates are already computed above.
#-------------------------------------------------------------------------
get_ests <- function(dta,id_list){
  #all_cats <- dta %>% filter(id %in% id_list) %>% select(id) %>% distinct() %>% pull()
  all_cats <- ids
  mat_out <- matrix(nrow = length(all_cats),ncol=length(all_cats))
  colnames(mat_out) <- all_cats
  rownames(mat_out) <- all_cats


  for(i in seq_along(all_cats)){
    for(j in seq_along(all_cats)){
      d_i <- inner_join(
        dta %>% select(term,delta_hat_norm,id) %>% filter(id == all_cats[i]) %>% rename(rpp_1 = delta_hat_norm),
        dta %>% select(term,delta_hat_norm,id) %>% filter(id == all_cats[j]) %>% rename(rpp_2 = delta_hat_norm),
        by='term'
      )
      corr_i <- round(cor(
        d_i %>% select(rpp_1) %>% pull(),
        d_i %>% select(rpp_2) %>% pull()
      ),digits=5)

      mat_out[i,j] <- corr_i

    }
  }
  return(mat_out)
}


# Correlation matrices for each database, and their element-wise average.
cmat_mscan <- get_ests(all_ests_mscan,ids)
cmat_hcci <- get_ests(all_ests_hcci,ids)
cmat_mscan_hcci <- get_ests(all_ests_mscan_hcci,ids)

cmat_avg <- matrix(nrow = nrow(cmat_mscan),ncol=ncol(cmat_mscan))

for(i in 1:nrow(cmat_mscan)){
  for(j in 1:ncol(cmat_mscan)){
    cmat_avg[i,j] <- round((cmat_mscan[i,j]+cmat_hcci[i,j])/2,digits=2)
  }
}


colnames(cmat_avg) <- colnames(cmat_mscan)
rownames(cmat_avg) <- rownames(cmat_mscan)

# Pretty row/column labels for the reported matrix (built from the pooled
# MarketScan+HCCI estimates).
cmat_mscan_hcci <- round(cmat_mscan_hcci,digits = 2)
nms <- c("IP" , "OP" , "Phys." , "Phys. E&M" , "Phys. Imag." ,
         "Phys. Proc" ,  "Phys. Test" , "Phys. Treat." , "OP E&M ",
         "OP Imag." , "OP Proc." , "OP Test" , "OP Treat.")
colnames(cmat_mscan_hcci) <- nms
rownames(cmat_mscan_hcci) <- nms


# Emit LaTeX (toggle block).
if(1==1){
  kbl(cmat_mscan_hcci, 'latex' ,booktabs = T, caption = "",escape = FALSE,
      row.names = TRUE,
      linesep = ""
  )
}


#-------------------------------------------------------------------------
# TABLES A1 / A2 - Full numerical price-level estimates by state
#-------------------------------------------------------------------------

#--------------
# MarketScan (Table A1): IP / OP / PHYS state price levels side by side.
s_tab_out_mscan <-
  bind_cols(
    s_base_ip$rpp_ests %>% select(-any_of(c('delta_hat_se'))),
    s_base_op$rpp_ests %>% select(-any_of(c('term','delta_hat_se'))),
    s_base_phys$rpp_ests%>% select(-any_of(c('term','delta_hat_se')))
  ) %>%
  mutate(
    across(starts_with('estimate'), ~ round(.x,digits = 3)),
    across(starts_with('std'), ~ round(.x,digits = 3)),
    across(starts_with('delta'), ~ round(.x,digits = 2))
  )


# Emit LaTeX (toggle block).
if(1==1){
  kbl(s_tab_out_mscan, 'latex' ,booktabs = T, caption = "",escape = FALSE,
      row.names = FALSE,
      linesep = ""
  )

}


#--------------
# HCCI (Table A2): IP / OP / PHYS state price levels side by side.
ests_hcci_ip <- get_rpp(dat_hcci_ip %>% filter(samp_notes=="baseline stay level")) %>%
  rename(state=term) %>%
  mutate(delta_hat_norm = round(delta_hat_norm,digits = 2))


ests_hcci_op <-  get_rpp(dat_hcci_op %>% filter(samp_notes=="baseline")) %>%
  rename(state=term) %>% mutate(delta_hat_norm = round(delta_hat_norm,digits = 2))

ests_hcci_phys <- get_rpp(dat_hcci_phys %>% filter(samp_notes=="baseline")) %>%
  rename(state=term) %>% mutate(delta_hat_norm = round(delta_hat_norm,digits = 2))


# Assemble the HCCI estimate table.
s_tab_all <-
  bind_cols(
    ests_hcci_ip %>% select(-any_of(c('delta_hat_se'))),
    ests_hcci_op %>% select(-any_of(c('state','delta_hat_se'))),
    ests_hcci_phys %>% select(-any_of(c('state','delta_hat_se')))
  ) %>%
  mutate(
    across(starts_with('estimate'), ~ round(.x,digits = 3)),
    across(starts_with('std'), ~ round(.x,digits = 3)),
    across(starts_with('delta'), ~ round(.x,digits = 2)),
    across(.cols = everything(), ~ ifelse(is.na(.x),'',.x))
  )


# Emit LaTeX (toggle block).
if(1==1){

  kbl(s_tab_all, 'latex' ,booktabs = T, caption = "Summary of Primary Procedures",escape = FALSE,
      row.names = FALSE,
      linesep = ""
  )

}

#----------------------------------------------------------------------
# TABLE 1 - Dispersion summary (medical vs. BEA non-medical price levels)
#----------------------------------------------------------------------
setwd(ref_tables)
dat_bea_rpp <-  fread(file='bea_all_rpps_2022.csv',stringsAsFactors = FALSE)

# BEA RPPs to long form, scaled to a mean-relative price level, keyed by state.
dat_bea_rpp <- dat_bea_rpp %>%
  select(state,starts_with('rpp_')) %>%
  pivot_longer(cols = starts_with('rpp_'),names_to = 'id',values_to = 'rpp') %>%
  mutate(delta_hat_norm = rpp/100,dbase='bea_rpp',term=state) %>% arrange(id,state) %>%
  select(term,id,delta_hat_norm)

# Aggregate medical price level: expenditure-weighted across IP/OP/PHYS within
# each database, then averaged across databases (SC uses HCCI only).
ests_agg_avg <- bind_rows(
  all_ests_mscan  %>% filter(id %in%c('ip','op','phys')),
  all_ests_hcci  %>% filter(id %in%c('ip','op','phys')) %>% mutate(dbase='hcci')
) %>% mutate(id = paste0(dbase,'-',dset)) %>%
  left_join(.,d_weights,by='dset') %>%
  group_by(dbase,term) %>%
  summarise(
    delta_hat_norm=sum(delta_hat_norm*tos_wght,na.rm = TRUE)
  ) %>% ungroup() %>% mutate(id=dbase)  %>%
  filter(dbase%in%c('mscan','hcci'),
         !(term=='SC'& dbase=='mscan')) %>%
  group_by(term) %>%
  summarise(delta_hat_norm = mean(delta_hat_norm)) %>% ungroup() %>%
  mutate(id = 'agg')


# Dispersion statistics (SD, IQR, 90-10 spread, min, max) for the aggregate
# medical price level, each service (sub)category, and the BEA categories.
ests_all_avg_sum <- all_ests_mscan_hcci %>%
  bind_rows(.,ests_agg_avg) %>%
  bind_rows(.,dat_bea_rpp) %>%
  mutate(delta_hat_norm = round(delta_hat_norm,digits = 2)) %>%
  filter(id %in% c('agg',ids,'rpp_all','rpp_housing','rpp_goods')) %>%
  group_by(id) %>%
  summarise(
    avg = mean(delta_hat_norm),
    sd = round(sqrt(var(delta_hat_norm)),digits=2),
    p_90_10 = round(quantile(delta_hat_norm,.9)-quantile(delta_hat_norm,.1),digits=2),
    p_75_25 = round(quantile(delta_hat_norm,.75)-quantile(delta_hat_norm,.25),digits=2),
    p_min = min(delta_hat_norm),
    p_max = max(delta_hat_norm)

  ) %>%
  left_join(.,data.frame(id=c('agg',ids,'rpp_all','rpp_housing','rpp_goods'),
                         idlab = c('Aggregate Medical',nms,'BEA All Items','BEA Housing','BEA Goods')),by='id')%>%
  select(idlab,sd,p_75_25,p_90_10,p_min,p_max)


# Emit LaTeX (toggle block).
if(1==1){

  kbl(ests_all_avg_sum , 'latex' ,booktabs = T, caption = "",escape = FALSE,
      row.names = FALSE,
      linesep = ""
  )

}
