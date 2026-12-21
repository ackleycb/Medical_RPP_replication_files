#=============================================================================
# S2b - COMBINED ANALYSIS, PART 1
#   Aggregate price-level maps, ordered by-category estimate plots, and the
#   summary-statistics / dispersion tables.
#
# WHAT THIS PROGRAM DOES
#   1. Loads the collapsed MarketScan claims cells and estimates state-level
#      price levels directly (inpatient, outpatient, physician) via
#      get_reg_output() from rpp_est_funs.R.
#   2. Imports the pre-computed HCCI price-level estimates (aggregate,
#      non-confidential state coefficients produced by the HCCI estimation files, S2a).
#   3. Combines the two databases, computes the expenditure-weighted aggregate
#      price level, and produces the paper's maps, ordered estimate
#      plots, and summary/dispersion tables.
#
# INPUTS  : collapsed MarketScan cells (raw_claim); reference tables
#           (ref_tables); HCCI estimate CSVs (out_tables / hcci_ests).
# OUTPUTS : figures (out_figures / out_figures_png); LaTeX tables (console).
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
#   control_programs.R -> plotting themes / palettes (theme_Publication, etc.)
#   rpp_est_funs.R     -> get_reg_output() (estimation)
#   map_funs.R         -> make_ntile_map() (choropleth maps)
#-------------------------------------------------------------------------
source(file.path(macros_dir, "ackley_funs.R"))
source(file.path(macros_dir, "control_programs.R"))
source(file.path(macros_dir, "rpp_est_funs.R"))
source(file.path(macros_dir, "map_funs.R"))

#-------------------------------------------------------------------------
# Load supplementary / reference data
#-------------------------------------------------------------------------
setwd(ref_tables)
# BETOS (RBCS) procedure classification, deduplicated to one row per code.
betos_dat <- fread(file = 'betos_cptccs_universal_database.csv',stringsAsFactors = FALSE)
betos_dat <- betos_dat %>% distinct(prcdr_cd,.keep_all = TRUE)

# CPT descriptions (pipe-delimited reference file).
cpt_ref <- read.delim(file = 'REF_CPT.txt', sep = '|')
cpt_ref <- cpt_ref %>% mutate(proc_code_mc055 = PROC_CODE) %>% select(proc_code_mc055,CPT_DESC)

# PCE deflator series (2000-2023).
pce_deflator <- read.csv('pce_deflators_2000_2023.csv', stringsAsFactors = FALSE)

# State and MSA crosswalks (MarketScan egeoloc / MSA codes -> labels).
state_xwalk <- read_excel('mkscn_egeoloc.xlsx')
state_xwalk <- state_xwalk %>% mutate(Value=as.numeric(Value))
msa_xwalk <- read_excel('mkscn_msa.xlsx')

#-------------------------------------------------------------------------
# Load MarketScan outpatient & physician claims cells
#-------------------------------------------------------------------------
setwd(raw_claim)
dat_op <- fread(file = 'mscan_op_fac_collapsed_2017_2022.csv',sep = ',' ,stringsAsFactors = FALSE )
dat_phys <- fread(file = 'mscan_op_ip_phys_collapsed_2017_2022.csv',sep = ',' ,stringsAsFactors = FALSE )
colnames(dat_op) <- tolower(colnames(dat_op))
colnames(dat_phys) <- tolower(colnames(dat_phys))

# Outpatient: rename to the modeling schema, attach state and RBCS labels,
# restrict to 2018-2022 valid cells, and build aggregate spending (price x vol).
dat_op_edit <- dat_op %>%
  rename(
    allpay = mean_allpay,
    lallpay= mean_lallpay,
    proc_cd= proc1,
    pos = stdplac,
    provcat = stdprov) %>%
  left_join(.,state_xwalk %>% select(Value,state_cd), by=c('egeoloc'='Value')) %>%
  left_join(.,betos_dat %>% select(prcdr_cd,RBCS_Cat,RBCS_Cat_Subcat,RBCS_ID,cpt_cat1),by=c('proc_cd'='prcdr_cd')) %>%
  filter(
    yr %in% c(2018:2022),
    !is.na(state_cd),
    state_cd %notin% c('PR'),
    !is.na(provcat),
    !is.na(pos),
    paidntwk %notin% c(""," ",NA)) %>%
  mutate(agg_pay = allpay*volume)


# Physician: same treatment, additionally requiring a non-missing procedure
# modifier.
dat_phys_edit <- dat_phys %>%
  rename(
    allpay = mean_allpay,
    lallpay= mean_lallpay,
    proc_cd= proc1,
    pos = stdplac,
    provcat = stdprov) %>%
  left_join(.,state_xwalk %>% select(Value,state_cd), by=c('egeoloc'='Value')) %>%
  left_join(.,betos_dat %>% select(prcdr_cd,RBCS_Cat,RBCS_Cat_Subcat,RBCS_ID,cpt_cat1),by=c('proc_cd'='prcdr_cd')) %>%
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

# Inpatient: drop diagnosis/POA columns, rename to the modeling schema, attach
# state, keep valid 2018-2022 stays, take logs, and trim the top 1% of payments
# within DRG.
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
# Aggregate expenditure weights
#   Compute each service category's 2018 share of total spending. The rounded
#   shares (IP .26 / OP .31 / PHYS .43) become the aggregation weights below.
#------------------------------------------------------------
total_op <- sum(dat_op_edit %>% filter(yr==2018) %>% select(agg_pay) %>% pull(),na.rm=TRUE)
total_phys <- sum(dat_phys_edit %>% filter(yr==2018) %>% select(agg_pay) %>% pull(),na.rm=TRUE)
total_ip <- sum(dat_ip_edit %>% filter(yr==2018) %>% select(allpay) %>% pull(),na.rm=TRUE)

total_op/(total_ip+total_op+total_phys)
total_ip/(total_ip+total_op+total_phys)
total_phys/(total_ip+total_op+total_phys)

d_weights <- tibble(dset = c('ip','op','phys'),tos_wght=c(.26,.31,.43))


#-------------------------------------------------------------------------
# ESTIMATION (MarketScan)
#   Regress log payment on state fixed effects (WV reference) plus controls,
#   separately for each service category. get_rpp = TRUE (the default) returns
#   the state-normalized price levels in $rpp_ests.
#-------------------------------------------------------------------------

# Outpatient: year, network, and state FEs; POS / provider / procedure /
# modifier absorbed; clustered by state; volume-weighted.
s_base_op <- get_reg_output(
  dat_op_edit,
  yvar_in = 'lallpay',
  xvars_in = "i(yr) + i(paidntwk) + i(state_cd,'WV')",
  x_fes_in = "pos + provcat + proc_cd + procmod",
  geovar = 'state_cd',
  ses = 'cluster',
  weights_in='volume')


# Physician: as outpatient, plus an inpatient-setting flag (ip_flag).
s_base_phys <- get_reg_output(
  dat_phys_edit,
  yvar_in = 'lallpay',
  xvars_in = "i(yr) + i(paidntwk) + i(ip_flag) + i(state_cd,'WV')",
  x_fes_in = "pos + provcat + proc_cd + procmod",
  geovar = 'state_cd',
  ses = 'cluster',
  weights_in='volume')


# Inpatient: age / sex / admission-type / year / state FEs; discharge status,
# length of stay, and DRG absorbed; unweighted (stay-level data).
s_base_ip <- get_reg_output(
  dat_ip_edit,
  yvar_in = 'lallpay',
  xvars_in = "i(agegrp) + i(sex) + i(admit_type) + i(yr) + i(state_cd,'WV')",
  x_fes_in = "dstatus + los + drg_cd",
  geovar = 'state_cd',
  ses = 'cluster',
  weights_in=NULL)


#-------------------------------------------------------------------------
# Stack the MarketScan price-level estimates across service categories.
#-------------------------------------------------------------------------
ests_mscan_all <- bind_rows(
  s_base_ip$rpp_ests %>% mutate(dset = 'ip'),
  s_base_op$rpp_ests %>% mutate(dset = 'op'),
  s_base_phys$rpp_ests%>% mutate(dset = 'phys')
)

# Export the MarketScan estimates (toggle: set condition to 1==1 to write).
if(1==0){

  setwd(out_tables)
  write.csv(ests_mscan_all,file = 'all_rpp_ests_mscan.csv',row.names = FALSE)

}

#-------------------------------------------------------------------------
# FIGURE 1 - Aggregate price-level maps
#-------------------------------------------------------------------------
# (map_funs.R is already loaded in the header block above.)

# Import the pre-computed HCCI price-level estimates (S2a output).
setwd(out_tables)
ests_hcci_all <- fread(file='all_rpp_ests_hcci_REVISED.csv',stringsAsFactors = FALSE)


# Combine MarketScan and HCCI, take the expenditure-weighted aggregate across
# the three service categories within each database, and label by state.
edat_agg <- bind_rows(
  ests_mscan_all %>% mutate(dbase = 'mscan'),
  ests_hcci_all %>% mutate(dbase = 'hcci')) %>%
  left_join(.,d_weights,by='dset') %>%
  group_by(dbase,term) %>%
  summarise(
    delta_hat_norm=sum(delta_hat_norm*tos_wght,na.rm = TRUE)
  )  %>%
  rename(state=term)

# Combined map input: average the two databases (SC uses HCCI only per the
# MarketScan data-use agreement), rounded to 2 digits.
edat_agg_comb<- edat_agg %>% ungroup() %>%
  filter(!(state=='SC'& dbase=='mscan')) %>%
  group_by(state) %>%
  summarise(delta_hat_norm = mean(delta_hat_norm)) %>% ungroup() %>%
  mutate(delta_hat_norm = round(delta_hat_norm,digits = 2))

# MarketScan-only and HCCI-only aggregate maps.
edat_agg_mscan <- edat_agg %>% ungroup() %>%
  filter(state!='SC',dbase=='mscan') %>%
  mutate(delta_hat_norm = round(delta_hat_norm,digits = 2))

edat_agg_hcci <- edat_agg %>% ungroup() %>%
  filter(dbase=='hcci') %>%
  mutate(delta_hat_norm = round(delta_hat_norm,digits = 2))


# Legend title for the maps.
macro_rpp_label <- 'Price Level'

# Build the three choropleths (combined / MarketScan / HCCI), 5 quantile bins.
mfig_agg <- make_ntile_map(dta =  edat_agg_comb,
                          var = 'delta_hat_norm',
                          varlab = macro_rpp_label,
                          ntiles=5,
                          color_sceheme = blue5_pal)




mfig_mscan <- make_ntile_map(dta =  edat_agg_mscan,
                           var = 'delta_hat_norm',
                           varlab = macro_rpp_label,
                           ntiles=5,
                           color_sceheme = blue5_pal)




mfig_hcci <- make_ntile_map(dta =  edat_agg_hcci,
                             var = 'delta_hat_norm',
                             varlab = macro_rpp_label,
                             ntiles=5,
                             color_sceheme = blue5_pal)


# Save the maps as PDFs and PNGs.
if(1==1){

  setwd(out_figures)


  ggsave(mfig_agg , filename = 'RPP_state_map_mscan_hcci_AGG.pdf',
         width = 8.25,height = 7.5,
         dpi = 300)


  ggsave(mfig_mscan , filename = 'RPP_state_map_mscan_AGG.pdf',
         width = 8.25,height = 7.5,
         dpi = 300)


  ggsave(mfig_hcci , filename = 'RPP_state_map_hcci_AGG.pdf',
         width = 8.25,height = 7.5,
         dpi = 300)

  #---
  #Pngs
  setwd(out_figures_png)
  ggsave(mfig_agg , filename = 'RPP_state_map_mscan_hcci_AGG.png',
         width = 8,height = 7.25,
         dpi = 325)


  ggsave(mfig_mscan , filename = 'RPP_state_map_mscan_AGG.png',
         width = 8,height = 7.25,
         dpi = 325)


  ggsave(mfig_hcci , filename = 'RPP_state_map_hcci_AGG.png',
         width = 8,height = 7.25,
         dpi = 325)


  }


#-------------------------------------------------------------------------
# FIGURE 2 - Ordered by-category price-level estimates
#   Points for aggregate + IP/OP/PHYS, states ordered by the aggregate level,
#   shown separately for MarketScan and HCCI.
#-------------------------------------------------------------------------
ests_all_comb <- bind_rows(
    ests_mscan_all %>% mutate(dbase = 'mscan'),
    ests_hcci_all %>% mutate(dbase = 'hcci'),
    edat_agg %>% mutate(dset = 'agg',term=state)
    )

# bplot(): dot plot of price levels by state, colored/shaped by service group,
# with states ordered by the aggregate estimate.
bplot <- function(
    dta,
    ttl ='',
    xlab = 'State',
    ylab = 'Estimate'
){

  d_ord <- dta %>% filter(dset=='agg') %>% arrange(delta_hat_norm)

  plt <- ggplot(dta,
                aes(x = term,y=delta_hat_norm)) +
    geom_point(aes(color = dset,shape = dset)) +
    labs(title = ttl,x = xlab,y=ylab) +
    scale_x_discrete(limits = d_ord$term) +
    scale_color_manual(breaks = c('agg','ip','op','phys'),
                       labels = c('Aggregate','Inpatient','Outpatient','Physician'),
                       values = pub_pal_colors[1:4])+
    scale_shape_manual(breaks = c('agg','ip','op','phys'),
                       labels = c('Aggregate','Inpatient','Outpatient','Physician'),
                       values = c(15,16,17,18))+
    theme_Publication() +
    theme(plot.title = element_text(size=10),
          axis.text.x = element_text(size=7,face = 'bold'),
          legend.title = element_blank())

  return(plt)
}


b1 <- bplot(
  dta= ests_all_comb %>% filter(dbase == 'mscan',
                                dset %in%c('agg','ip','op','phys'),
                                term!='SC'),
  ttl = 'Price Level Estimates Marketscan'
)

b2 <- bplot(
  dta=  ests_all_comb %>% filter(dbase == 'hcci',dset %in%c('agg','ip','op','phys')),
  ttl = 'Price Level Estimates HCCI'
)

# Stacked (vertical) and side-by-side (flipped) arrangements.
b_comb <- plot_grid(b1,
                    b2,ncol=1)


b_comb2 <- plot_grid(b1 + coord_flip(),
                    b2+ coord_flip(),
                    ncol=2)


if(1==1){
  setwd(out_figures)
  ggsave(b_comb , filename = 'RPP_all_tos_ordered_mscan_hcci.pdf',
         width = 9.5,height = 8.5,
         dpi = 400)

  setwd(out_figures)
  ggsave(b_comb2 , filename = 'RPP_all_tos_ordered_mscan_hcci_vert.pdf',
         width = 9.5,height = 8.5,
         dpi = 400)

  setwd(out_figures_png)
  ggsave(b_comb , filename = 'RPP_all_tos_ordered_mscan_hcci.png',
         width = 9,height = 9,
         dpi = 450)

  setwd(out_figures_png)
  ggsave(b_comb2 , filename = 'RPP_all_tos_ordered_mscan_hcci_vert.png',
         width = 9,height = 9,
         dpi = 450)
}


#-------------------------------------------------------------------------
# Dispersion measures (feeds Table 1)
#   Compare medical price dispersion to the BEA regional price parities.
#-------------------------------------------------------------------------
setwd(ref_tables)
dat_bea_rpp <-  fread(file='bea_all_rpps_2022.csv',stringsAsFactors = FALSE)

# Reshape the BEA RPPs to long form and scale to a mean-relative price level.
dat_bea_rpp <- dat_bea_rpp %>%
  select(state,starts_with('rpp_')) %>%
  pivot_longer(cols = starts_with('rpp_'),names_to = 'id',values_to = 'rpp') %>%
  mutate(delta_hat_norm = rpp/100,dbase='bea_rpp') %>% arrange(id,state)

# Average the two databases' price levels within state x service group and
# assign price quintiles.
ests_all_avg <- bind_rows(
  ests_mscan_all %>% mutate(dbase = 'mscan'),
  ests_hcci_all %>% mutate(dbase = 'hcci')
) %>% group_by(term,dset) %>%
  summarise(delta_hat_norm = mean(delta_hat_norm)) %>%
  ungroup() %>%
  group_by(dset) %>%
  mutate(price_quintile = ntile(delta_hat_norm,5))

# Dispersion summary per service group: mean, SD, and 90-10 / 75-25 spreads.
ests_all_avg_sum <- ests_all_avg %>%
  group_by(dset) %>%
  summarise(
    avg = mean(delta_hat_norm),
    sd = sqrt(var(delta_hat_norm)),
    p_90_10 = quantile(delta_hat_norm,.9)-quantile(delta_hat_norm,.1),
    p_75_25 = quantile(delta_hat_norm,.75)-quantile(delta_hat_norm,.25)

  )

# Wide table of price levels and quintiles by state (IP / OP / PHYS).
ests_all_out <- ests_all_avg %>%
  pivot_wider(
    names_from = dset,
    values_from = c(delta_hat_norm,price_quintile)
  ) %>% select(term,ends_with("_ip"),ends_with("_op"), ends_with("_phys")) %>%
  mutate(
    across(starts_with('delta'), ~ round(.x,digits = 2))
  )

# Emit LaTeX (toggle block).
if(1==1){
  kbl(ests_all_out, 'latex' ,booktabs = T, caption = "",escape = FALSE,
      row.names = FALSE,
      linesep = ""
  )

}


#-------------------------------------------------------------------------
# Summary statistics (Table A5)
#   Sample size, unique procedures, and mean price per database x service group.
#-------------------------------------------------------------------------
setwd(dock_tables)
sum_stats_hcci <- read.csv(file = 'summary_stats_HCCI.csv',stringsAsFactors = FALSE)

# MarketScan inpatient: stay counts, distinct DRGs, mean price.
ip_sum_dat <- dat_ip_edit %>%
  summarise(
    sample_volume = n(),
    unq_procs = n_distinct(drg_cd),
    avg_price = mean(allpay,na.rm=TRUE)
  )%>%
  mutate(dset = 'mscan_ip')

# MarketScan outpatient: volume-weighted counts / mean price.
op_sum_dat <- dat_op_edit %>% ungroup() %>%
  summarise(
    sample_volume = sum(volume),
    unq_procs = n_distinct(proc_cd),
    avg_price = weighted.mean(allpay,w=volume)) %>%
  mutate(dset = 'mscan_op')

# MarketScan physician: volume-weighted counts / mean price.
phys_sum_dat <- dat_phys_edit %>% ungroup() %>%
  summarise(
    sample_volume = sum(volume),
    unq_procs = n_distinct(proc_cd),
    avg_price = weighted.mean(allpay,w=volume)) %>%
  mutate(dset = 'mscan_phys')


sum_stats_mscan <- bind_rows(
  ip_sum_dat,
  op_sum_dat,
  phys_sum_dat
)

# Stack MarketScan + HCCI summary stats and format for output.
sum_stats_out <- bind_rows(sum_stats_mscan,sum_stats_hcci) %>%
select(dset,avg_price,sample_volume,unq_procs) %>%
  mutate(
    avg_price = round(avg_price,digits = 2),
    sample_volume = scales::comma(sample_volume),
    unq_procs = scales::comma(unq_procs),
    dset = c('Marketscan Inpatient','Marketscan Outpatient','Marketscan Professional',
             'HCCI Inpatient','HCCI Outpatient','HCCI Professional'
             )
  )
colnames(sum_stats_out) <- c('Data Set','Mean Price','Total Volume','Unique Procedures')

# Emit LaTeX (toggle block).
if(1==1){
  kbl(sum_stats_out, 'latex' ,booktabs = T, caption = "",escape = FALSE,
      row.names = FALSE,
      linesep = ""
  )

}
