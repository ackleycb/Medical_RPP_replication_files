#=============================================================================
# S2a - ESTIMATE HCCI OUTPATIENT & PHYSICIAN PRICE-LEVEL COEFFICIENTS
#
# Program description
#   Estimates regional price-parity coefficients using the aggregated
#   outpatient and physician claims data (the collapsed HCCI cells produced by
#   S1). The main workhorse is get_reg_output() from the macro program
#   rpp_est_funs.R, which regresses log payments on state fixed effects and
#   controls. Estimates are produced for the aggregate service group and for
#   each RBCS category / subcategory, under four weight x fixed-effect
#   specifications. The exported coefficient CSV is imported by the combined
#   analysis (combined_analysis_pt2.R).
#
# Author: Calvin Ackley
#=============================================================================


#-----------------------------------------------------------------------------
# Libraries
#-----------------------------------------------------------------------------
library(dplyr)
library(data.table)
library(tidyr)
library(stringr)
library(ggplot2)
library(fixest)
library(broom)
library(cowplot)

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
# Import analytic data files (outputs of the S1 collapse)
#-----------------------------------------------------------------------------
setwd(processed_data)
dat_op <- fread(file = 'op_collapsed_RPP_REVISED.csv',stringsAsFactors = FALSE)
dat_phys <- fread(file = 'phys_collapsed_RPP_REVISED.csv',stringsAsFactors = FALSE)

# Merge BETOS (RBCS) classifications and do minor cleaning: fill missing
# controls with sentinel values, drop cells missing a state or network
# indicator, keep cells with volume > 50, and build spending / expenditure
# weights (total spend = volume x mean price).
dat_op_edit <- dat_op %>%
  left_join(.,betos %>% select(proc_cd,RBCS_ID,RBCS_Cat_Desc,RBCS_Subcat_Desc,RBCS_Cat_Subcat,CPT_DESC),by='proc_cd') %>%
  rename(
    allpay=mean_allpay,
    lallpay=mean_lallpay,
    totoop=mean_totoop
  ) %>%
  mutate(
    provcat = ifelse(is.na(provcat),-1,provcat),
    pos = ifelse(is.na(pos),-1,pos),
    procmod = ifelse(is.na(procmod),"",procmod),
    total_spend=volume*allpay,
    eweight = total_spend/sum(total_spend)
  ) %>%
  filter(
    prov_state %notin% c(NA,""," "),
    !is.na(ntwrk_ind),
    volume>50)%>%
  mutate(total_spend=volume*allpay,
         eweight = total_spend/sum(total_spend)
  )


# Same cleaning for the physician cells.
dat_phys_edit <- dat_phys %>%
  left_join(.,betos %>% select(proc_cd,RBCS_ID,RBCS_Cat_Desc,RBCS_Subcat_Desc,RBCS_Cat_Subcat,CPT_DESC),by='proc_cd') %>%
  rename(
    allpay=mean_allpay,
    lallpay=mean_lallpay,
    totoop=mean_totoop
  ) %>%
  mutate(
    provcat = ifelse(is.na(provcat),-1,provcat),
    pos = ifelse(is.na(pos),-1,pos),
    procmod = ifelse(is.na(procmod),"",procmod)
  ) %>%
  filter(
    prov_state %notin% c(NA,""," "),
    !is.na(ntwrk_ind),
    volume>50) %>%
  mutate(total_spend=volume*allpay,
                         eweight = total_spend/sum(total_spend)
    )

# Stacked outpatient + physician cells (used for the combined estimates), with
# expenditure weights recomputed over the pooled sample.
dat_comb <- bind_rows(
  dat_phys_edit %>% mutate(dset='phys'),
  dat_op_edit %>% mutate(dset='op')
) %>% mutate(total_spend=volume*allpay,
eweight = total_spend/sum(total_spend)
)
#-----------------------------------------------------------------------------
# Specification grid
#   Two fixed-effect sets x two weighting schemes are run below via do_all_ests.
#-----------------------------------------------------------------------------

fe_spec1 <- "provcat + proc_cd + procmod"   # provider category + procedure + modifier
fe_spec2 <- "proc_cd + procmod"             # procedure + modifier only

weight_spec1 <- 'eweight'                   # expenditure (spending) weights
weight_spec2 <- 'volume'                    # claim-volume weights

# do_all_ests(): run the full battery of regressions (aggregate + by RBCS
# category + by RBCS subcategory, for outpatient, physician, and combined) for
# a given fixed-effect set and weight variable, and stack the results.
do_all_ests <- function(fe_spec,weight_spec){
#Aggregate
s_base_op <- get_reg_output(
  dta <- dat_op_edit  ,
  yvar_in = 'lallpay',
  xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')",
  x_fes_in = fe_spec,
  samp_rest = 'baseline',
  weights_in = weight_spec,
  clean_state=FALSE
)
gc()


s_base_phys <- get_reg_output(
  dta <- dat_phys_edit ,
  yvar_in = 'lallpay',
  xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')",
  x_fes_in = fe_spec,
  samp_rest = 'baseline',
  weights_in = weight_spec,
  clean_state=FALSE
)
gc()

s_base_comb <- get_reg_output(
  dta <- dat_comb ,
  yvar_in = 'lallpay',
  xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV') + i(dset)",
  x_fes_in = fe_spec,
  samp_rest = 'baseline',
  weights_in = weight_spec,
  clean_state=FALSE
)
gc()

#-----------------------------------------------------------------------------
# By RBCS category
#   Estimate the model separately within each RBCS service category.
#-----------------------------------------------------------------------------
rbcs_cats <- betos %>% filter(RBCS_Cat_Desc!="") %>% distinct(RBCS_Cat_Desc) %>% pull()
core_rbcs <- c("E&M","Imaging","Procedure","Test","Treatment")

#OP
for(i in seq_along(rbcs_cats)){
  rbcs_i <- rbcs_cats[i]

  s_i <-  get_reg_output(
    dta <- dat_op_edit %>% filter(RBCS_Cat_Desc==rbcs_i),
    yvar_in = 'lallpay',
    xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')",
    x_fes_in = fe_spec,
    weights_in = weight_spec,
    samp_rest =paste0('OP - rbcs cat ',rbcs_i),
    clean_state=FALSE
  )

  if(i==1){s_by_rbcs_op <- s_i}
  if(i>1){s_by_rbcs_op <- bind_rows(s_by_rbcs_op,s_i)}
}
remove(s_i)

#phys
for(i in seq_along(rbcs_cats)){
  rbcs_i <- rbcs_cats[i]

  s_i <-  get_reg_output(
    dta <- dat_phys_edit %>% filter(RBCS_Cat_Desc==rbcs_i),
    yvar_in = 'lallpay',
    xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')",
    x_fes_in = fe_spec,
    weights_in = weight_spec,
    samp_rest =paste0('PHYS - rbcs cat ',rbcs_i),
    clean_state=FALSE
  )

  if(i==1){s_by_rbcs_phys <- s_i}
  if(i>1){s_by_rbcs_phys <- bind_rows(s_by_rbcs_phys,s_i)}
}
remove(s_i)


#comb
for(i in seq_along(rbcs_cats)){
  rbcs_i <- rbcs_cats[i]

  s_i <-  get_reg_output(
    dta <- dat_comb %>% filter(RBCS_Cat_Desc==rbcs_i),
    yvar_in = 'lallpay',
    xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')+ i(dset)",
    x_fes_in = fe_spec,
    weights_in = weight_spec,
    samp_rest =paste0('OP & PHYS - rbcs cat ',rbcs_i),
    clean_state=FALSE
  )

  if(i==1){s_by_rbcs_comb <- s_i}
  if(i>1){s_by_rbcs_comb <- bind_rows(s_by_rbcs_comb,s_i)}
}
remove(s_i)

#-----------------------------------------------------------------------------
# By RBCS subcategory
#   Same battery, one regression per RBCS subcategory within the core cats.
#-----------------------------------------------------------------------------
rbcs_subcats <- betos %>%
  filter(RBCS_Cat_Subcat!="",
         RBCS_Cat_Desc %in% c('Test','Procedure','Imaging','Treatment','E&M')
  ) %>%
  distinct(RBCS_Cat_Subcat) %>% pull()


#OP
for(i in seq_along(rbcs_cats)){
  rbcs_i <- rbcs_subcats[i]

  s_i <-  get_reg_output(
    dta <- dat_op_edit %>% filter(RBCS_Cat_Subcat==rbcs_i),
    yvar_in = 'lallpay',
    xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')",
    x_fes_in = fe_spec,
    weights_in = weight_spec,
    samp_rest =paste0('OP - rbcs cat ',rbcs_i),
    clean_state=FALSE
  )

  if(i==1){s_by_rbcs_sub_op <- s_i}
  if(i>1){s_by_rbcs_sub_op <- bind_rows(s_by_rbcs_sub_op,s_i)}
}
remove(s_i)

#phys
for(i in seq_along(rbcs_cats)){
  rbcs_i <- rbcs_subcats[i]

  s_i <-  get_reg_output(
    dta <- dat_phys_edit %>% filter(RBCS_Cat_Subcat==rbcs_i),
    yvar_in = 'lallpay',
    xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')",
    x_fes_in = fe_spec,
    weights_in = weight_spec,
    samp_rest =paste0('PHYS - rbcs cat ',rbcs_i),
    clean_state=FALSE
  )

  if(i==1){s_by_rbcs_sub_phys <- s_i}
  if(i>1){s_by_rbcs_sub_phys <- bind_rows(s_by_rbcs_sub_phys,s_i)}
}
remove(s_i)


#comb
for(i in seq_along(rbcs_cats)){
  rbcs_i <- rbcs_subcats[i]

  s_i <-  get_reg_output(
    dta <- dat_comb %>% filter(RBCS_Cat_Subcat==rbcs_i),
    yvar_in = 'lallpay',
    xvars_in = "i(pos) +i(ntwrk_ind) +  i(yr) + i(prov_state,'WV')+ i(dset)",
    x_fes_in = fe_spec,
    weights_in = weight_spec,
    samp_rest =paste0('OP & PHYS - rbcs cat ',rbcs_i),
    clean_state=FALSE
  )

  if(i==1){s_by_rbcs_sub_comb <- s_i}
  if(i>1){s_by_rbcs_sub_comb <- bind_rows(s_by_rbcs_sub_comb,s_i)}
}
remove(s_i)


# Stack every estimate produced under this specification.
all_ests_stacked <- bind_rows(
  s_base_comb,
  s_base_op,
  s_base_phys,
  s_by_rbcs_op,
  s_by_rbcs_phys,
  s_by_rbcs_comb,
  s_by_rbcs_sub_op,
  s_by_rbcs_sub_phys,
  s_by_rbcs_sub_comb
 )


return(all_ests_stacked)

}


#-----------------------------------------------------------------------------
# Run the four specifications (FE set x weighting scheme) and export
#-----------------------------------------------------------------------------
ests_spec_1 <- do_all_ests(fe_spec = fe_spec1,weight_spec = weight_spec1)
ests_spec_2 <- do_all_ests(fe_spec = fe_spec1,weight_spec = weight_spec2)
ests_spec_3 <- do_all_ests(fe_spec = fe_spec2,weight_spec = weight_spec1)
ests_spec_4 <- do_all_ests(fe_spec = fe_spec2,weight_spec = weight_spec2)


all_ests_comb_out <- bind_rows(
  ests_spec_1,
  ests_spec_2,
  ests_spec_3,
  ests_spec_4
)

setwd(tables_for_export)
fwrite(all_ests_comb_out,file = "rpp_coef_ests_OP_PHYS_V2_2012_2022.csv")


#=============================================================================
# DIAGNOSTIC / EXPLORATORY PLOTS (below the export; not part of the paper
# outputs). These build year-trend plots of the exp(year) coefficients per
# service group.
#
# NOTE: get_coefs() reads objects (e.g. s_base_op, s_by_rbcs_*, s_ip) that are
# local to do_all_ests() or otherwise not defined in this outer scope, so this
# section is exploratory scratch code and will not run as-is. It is retained
# verbatim from the original for reference.
#=============================================================================

# get_coefs(): extract exp(year) coefficients, inserting the reference year 2012.
get_coefs <- function(ests){
  mat_out <- ests %>%
    filter(str_detect(term,"yr::")) %>%
    mutate(
      term=str_remove(term,"yr::"),
      delta_hat = exp(estimate)
    ) %>%
    bind_rows(
      data.frame(term="2012",estimate=0,std.error=0,delta_hat=1)
    ) %>%
    mutate(delta_hat_se = std.error*exp(estimate),
           delta_hat_se = ifelse(is.na(delta_hat_se),0,delta_hat_se)) %>%
    arrange(as.numeric(term))

  return(mat_out)
}


tdat <- bind_rows(
  get_coefs(s_base_op) %>% mutate(service='op'),
  get_coefs(s_base_phys) %>% mutate(service='phys'),
  get_coefs(s_base_comb) %>% mutate(service='comb'),
  get_coefs(s_ip) %>% mutate(service='ip'),

)


tdat <- bind_rows(
  get_coefs(s_by_rbcs_op %>% filter(samp_notes== "OP - rbcs cat Test")) %>% mutate(service='test'),
  get_coefs(s_by_rbcs_op %>% filter(samp_notes== "OP - rbcs cat Imaging")) %>% mutate(service='imaging'),
  get_coefs(s_by_rbcs_op %>% filter(samp_notes== "OP - rbcs cat Procedure")) %>% mutate(service='procedure'),
  get_coefs(s_by_rbcs_op %>% filter(samp_notes== "OP - rbcs cat E&M")) %>% mutate(service='e&m')
)

ggplot(data = tdat,aes(x= term,y=delta_hat,group=service)) +
  geom_point(aes(shape=service,color=service)) +
  geom_line(aes(color=service))


tdat <- bind_rows(
  get_coefs(s_by_rbcs_phys %>% filter(samp_notes== "PHYS - rbcs cat Test")) %>% mutate(service='test'),
  get_coefs(s_by_rbcs_phys %>% filter(samp_notes== "PHYS - rbcs cat Imaging")) %>% mutate(service='imaging'),
  get_coefs(s_by_rbcs_phys %>% filter(samp_notes== "PHYS - rbcs cat Procedure")) %>% mutate(service='procedure'),
  get_coefs(s_by_rbcs_phys %>% filter(samp_notes== "PHYS - rbcs cat E&M")) %>% mutate(service='e&m')
)

ggplot(data = tdat,aes(x= term,y=delta_hat,group=service)) +
  geom_point(aes(shape=service,color=service)) +
  geom_line(aes(color=service))


tdat <- bind_rows(
  get_coefs(s_by_rbcs_comb %>% filter(samp_notes== "OP & PHYS - rbcs cat Test")) %>% mutate(service='test'),
  get_coefs(s_by_rbcs_comb %>% filter(samp_notes== "OP & PHYS - rbcs cat Imaging")) %>% mutate(service='imaging'),
  get_coefs(s_by_rbcs_comb %>% filter(samp_notes== "OP & PHYS - rbcs cat Procedure")) %>% mutate(service='procedure'),
  get_coefs(s_by_rbcs_comb %>% filter(samp_notes== "OP & PHYS - rbcs cat E&M")) %>% mutate(service='e&m')
)

ggplot(data = tdat,aes(x= term,y=delta_hat,group=service)) +
  geom_point(aes(shape=service,color=service)) +
  geom_line(aes(color=service))


c('99211','99213','99214','99215')
s_temp <- get_reg_output(
  dta <- dat_phys_edit %>% filter(proc_cd%in%c('99213')),
  yvar_in = 'lallpay',
  xvars_in = " i(yr)",
  x_fes_in = "proc_cd",
  samp_rest = 'baseline',
  weights_in = NULL,
  clean_state=FALSE
)
gc()

get_coefs(s_temp)


fit1 <- feols(lallpay ~ i(yr),
              data = dat_phys_edit %>% filter(proc_cd%in%c('99213')))
