/*============================================================================
  COLLAPSE PHYSICIAN / PROFESSIONAL CLAIMS
  Author  : Calvin Ackley

  PURPOSE
    Collapse raw professional (physician) claim lines to analytic cells for the
    hedonic price-level regressions, mirroring the outpatient collapse. Claims
    are aggregated to unique combinations of procedure code and controls, and
    the cell-mean price plus cell volume (regression weight) are recorded.

  SAMPLE RESTRICTIONS
    calc_allwd > 1, non-null procedure code, ESI_FLG = 1, PRIMARY_CVG_IND = 1.

  OUTLIER TRIMMING
    Payments in the top 1% of each procedure's distribution are trimmed
    (ntile(100) within procedure, dropping qtile = 100), matching the
    outpatient collapse.

  OUTPUT
    Two variants are provided:
      1. Collapsed by prov_state    (used for the state price-level estimates)
      2. Collapsed by prov_cbsa_cd  (metro-area version)
    Each final SELECT on `phys_collapsed` is exported to the collapsed
    physician CSV consumed by estimate_rpp_coefs_op_phys_hcci.R.
============================================================================*/




-----------------------------------------------------------------------------------------------
-- 1. COLLAPSE BY STATE
--   Cell = year x state x procedure x modifier x place-of-service x provider
--          category x network indicator. Outliers trimmed at the top 1% of
--          payments within procedure (matching the outpatient collapse).
-----------------------------------------------------------------------------------------------
drop table if exists phys_collapsed;
create local temp table phys_collapsed on commit preserve rows as
select sub.yr, sub.prov_state, sub.proc_cd, sub.procmod,
sub.pos, sub.provcat, sub.ntwrk_ind,
avg(sub.calc_allwd) as mean_allpay,
avg(sub.lallpay) as mean_lallpay,
sum(sub.calc_allwd) as sum_allpay,
avg(sub.tot_mem_cs) as mean_totoop,
sum(sub.tot_mem_cs) as sum_totoop,
count(sub.yr) as volume,
count(distinct sub.z_patid) as unq_patients,
count(distinct sub.hnpi) as unq_providers
from (
select yr, prov_state, proc_cd, procmod, z_patid,hnpi,
pos, provcat, ntwrk_ind, calc_allwd,tot_mem_cs, ln(calc_allwd) as lallpay,
ntile(100) over (PARTITION by proc_cd order by calc_allwd) as qtile --percentile of pay within procedure
from  HCCI_2.PHYS_SDDV2
where
calc_allwd > 1 AND
proc_cd is not null AND
ESI_FLG = 1 AND
PRIMARY_CVG_IND = 1
) sub
where sub.qtile<100 --drop the top 1% of payments within procedure
group by sub.yr, sub.prov_state, sub.proc_cd, sub.procmod,
sub.pos, sub.provcat, sub.ntwrk_ind
order by sub.yr, sub.prov_state, sub.proc_cd, sub.procmod,
sub.pos, sub.provcat, sub.ntwrk_ind
;

select * from phys_collapsed;


-----------------------------------------------------------------------------------------------
-- 2. COLLAPSE BY CBSA (metro area)
--    Identical logic to (1) but cells are keyed on prov_cbsa_cd instead of
--    prov_state, for metro-area analyses.
-----------------------------------------------------------------------------------------------
drop table if exists phys_collapsed;
create local temp table phys_collapsed on commit preserve rows as
select sub.yr, sub.prov_cbsa_cd, sub.proc_cd, sub.procmod,
sub.pos, sub.provcat, sub.ntwrk_ind,
avg(sub.calc_allwd) as mean_allpay,
avg(sub.lallpay) as mean_lallpay,
sum(sub.calc_allwd) as sum_allpay,
avg(sub.tot_mem_cs) as mean_totoop,
sum(sub.tot_mem_cs) as sum_totoop,
count(sub.yr) as volume,
count(distinct sub.z_patid) as unq_patients,
count(distinct sub.hnpi) as unq_providers
from (
select yr, prov_cbsa_cd, proc_cd, procmod, z_patid,hnpi,
pos, provcat, ntwrk_ind, calc_allwd,tot_mem_cs, ln(calc_allwd) as lallpay,
ntile(100) over (PARTITION by proc_cd order by calc_allwd) as qtile --percentile of pay within procedure
from  HCCI_2.PHYS_SDDV2
where
calc_allwd > 1 AND
proc_cd is not null AND
ESI_FLG = 1 AND
PRIMARY_CVG_IND = 1
) sub
where sub.qtile<100 --drop the top 1% of payments within procedure
group by sub.yr, sub.prov_cbsa_cd, sub.proc_cd, sub.procmod,
sub.pos, sub.provcat, sub.ntwrk_ind
order by sub.yr, sub.prov_cbsa_cd, sub.proc_cd, sub.procmod,
sub.pos, sub.provcat, sub.ntwrk_ind
;

select * from phys_collapsed;
