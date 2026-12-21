/*============================================================================
  COLLAPSE INPATIENT CLAIMS
  Author  : Calvin Ackley

  PURPOSE
    Build a stay-level inpatient analytic file from raw claim lines, then
    collapse it to cells for the hedonic price-level regressions. Individual
    claim lines are first rolled up into inpatient *stays* (contiguous spans of
    inpatient days), a single DRG and provider are chosen per stay, and total
    payments are summed. The stay file is then aggregated to
    year x state x DRG x controls cells, trimming payment outliers.

  RUN PARAMETERS (set in DBeaver before executing)
    ${SCHEMA}      : data schema suffix (selects inp_${SCHEMA} / mbr_${SCHEMA})
    ${START_YEAR}  : first claim year to include
    ${END_YEAR}    : last claim year to include

  OUTPUT
    Final SELECT on `ip_collapsed` -> exported to the collapsed inpatient CSV
    consumed by the HCCI estimation file (estimate_rpp_coefs_ip_hcci.R).
============================================================================*/



/*----------------------------------------------------------------------------
  B. ROLL UP INPATIENT LINES INTO STAYS (ADMIT / DISCHARGE DATES)
     Reconstruct inpatient stays by finding contiguous runs of inpatient days
     for each patient, then derive an admit and discharge date per stay.
----------------------------------------------------------------------------*/

/* Distinct patient/service-date windows from qualifying inpatient revenue
   lines (room & board revenue codes, inpatient places of service). */
drop table if exists step_1;
create local temp table step_1 on commit preserve rows as
select distinct z_patid as id, fst_dt as from_date, lst_dt as to_date
FROM hcci_2.inp_${SCHEMA}
where
pos in ('21','51','56','61')
and rvnu_cd between '0100' and '0219'
and yr between '${START_YEAR}' and '${END_YEAR}'
;

/* Calendar spine: one row per date from 2012-01-01 through 2024-12-31, used to
   expand each claim window into its individual inpatient days. */
drop table if exists all_days;
create local temp table all_days on commit preserve rows as
select *
from (
select cast('2012-01-01' as date)+ROW_NUMBER()over(partition by 1 order by 1)-1 days_from_jan_2012
from (select * from hcci_2.mbr_${SCHEMA} limit 10000) x) foo
where days_from_jan_2012<'2025-01-01';

/* Explode each claim window into one row per inpatient day (patient x date). */
drop table if exists step_2;
create local temp table step_2 on commit preserve rows as
select distinct id, days_from_jan_2012 as ip_date
from step_1 a join all_days b on days_from_jan_2012 between from_date and to_date;

/* Flag the start and end of each contiguous inpatient span: a gap of more than
   one day between consecutive inpatient dates marks a new span boundary. */
drop table if exists step_3;
create local temp table step_3 on commit preserve rows as
select *
from (
select *, case when lag_dt is null or days_2 > 1 then 1 else 0 end as start_span,
          case when lead_dt is null or days_1 > 1 then 1 else 0 end as end_span
from (
	select *, lead_dt - ip_date as days_1,
          ip_date - lag_dt as days_2
	from (
		  select *, lead(ip_date) over(partition by id order by ip_date) as lead_dt,
          lag(ip_date) over(partition by id order by ip_date) as lag_dt
from step_2
) foo) foo_2) foo_3
where start_span=1 or end_span=1;

/* Pair each span-start with its span-end to form (admit_dt, disch_dt) stays. */
drop table if exists step_4;
create local temp table step_4 on commit preserve rows as
select id, ip_date as admit_dt, case when end_span=1 then ip_date else lead_dt end disch_dt
from (
select id, ip_date, lead(ip_date)over(partition by id order by ip_date) as lead_dt, start_span, end_span from step_3
) foo
where start_span=1;

/*----------------------------------------------------------------------------
  C. FULL EXTRACT OF ALL INPATIENT CLAIM LINES FALLING WITHIN A STAY
----------------------------------------------------------------------------*/

/* Attach the derived admit/discharge dates back onto every inpatient claim
   line that falls inside a stay window. */
drop table if exists ip_claims;
create local temp table ip_claims on commit preserve rows as
select a.*, admit_dt, disch_dt
from hcci_2.inp_${SCHEMA} a join step_4 b
on a.z_patid=b.id and a.fst_dt between admit_dt and disch_dt;

/* Normalize NULL provider identifiers to empty strings for later ranking. */
update ip_claims
set hnpi=''
where hnpi is null;

update ip_claims
set hnpi_be=''
where hnpi_be is null;

/* Stay-level totals: total allowed amount and out-of-pocket, plus out-of-
   network spend and an any-out-of-network flag (ntwrk_ind = 2). */
drop table if exists analytical;
create local temp table analytical on commit preserve rows as
select z_patid, admit_dt, disch_dt, sum(calc_allwd) as ttl_allwd, sum(tot_mem_cs) as ttl_oop ,
sum(case when ntwrk_ind = 2 then calc_allwd else 0 end) as outnet_spend,
max(case when ntwrk_ind = 2 then 1 else 0 end) as any_outnet
from ip_claims
group by 1,2,3;

select * from analytical;

/* Assign ONE DRG per stay: the DRG accounting for the most allowed spending
   (ties broken by out-of-pocket, then claim id, then DRG). */
drop table if exists drg_step1;
create local temp table drg_step1 on commit preserve rows as
select *, ROW_NUMBER()over(partition by z_patid, admit_dt, disch_dt order by -ttl_allwd, -ttl_oop, clm, drg_drvd) as drg_rank
from (
select z_patid, admit_dt, disch_dt, drg_drvd, sum(calc_allwd) as ttl_allwd, sum(tot_mem_cs) as ttl_oop, min(z_clmid) as clm
from ip_claims
group by 1,2,3,4) foo;

delete from drg_step1 where drg_rank!=1;


/* Assign ONE rendering provider (HNPI) per stay, by the same spending rule. */
drop table if exists prov_step1;
create local temp table prov_step1 on commit preserve rows as
select *, ROW_NUMBER()over(partition by z_patid, admit_dt, disch_dt order by -ttl_allwd, -ttl_oop, clm, hnpi) as prov_rank
from (
select z_patid, admit_dt, disch_dt, hnpi, sum(calc_allwd) as ttl_allwd, sum(tot_mem_cs) as ttl_oop, min(z_clmid) as clm
from ip_claims
where hnpi!=''
group by 1,2,3,4) foo ;

delete from prov_step1 where prov_rank!=1;


/* Assign ONE billing provider (HNPI_BE) per stay, by the same spending rule. */
drop table if exists prov_step2;
create local temp table prov_step2 on commit preserve rows as
select *, ROW_NUMBER()over(partition by z_patid, admit_dt, disch_dt order by -ttl_allwd, -ttl_oop, clm, hnpi_be) as prov_rank
from (
select z_patid, admit_dt, disch_dt, hnpi_be, sum(calc_allwd) as ttl_allwd, sum(tot_mem_cs) as ttl_oop, min(z_clmid) as clm
from ip_claims
where hnpi_be!=''
group by 1,2,3,4) foo ;

delete from prov_step2 where prov_rank!=1;



/* Stay-level attributes: flag general acute care (GAC) hospitals (type-of-bill
   starting 11), take the modal/maximal state and admission attributes, and
   compute the within-stay share of ESI and primary-coverage claim lines. */
drop table if exists tob;
create local temp table tob on commit preserve rows as
select z_patid, admit_dt, disch_dt,
max(case when tob like '11%' then 1 else 0 end) gac_flg ,
sum(case when prov_state is not null then 1 else 0 end) as num_miss_state,
max(prov_state) as prov_state,
max(admit_type) as admit_type,
max(admit_src) as admit_src,
max(dstatus) as dstatus,
avg(case when esi_flg=1 then 1 else 0 end) as esi_flg_share,
avg(case when primary_cvg_ind=1 then 1 else 0 end) as cvg_flg_share
from ip_claims
group by 1,2,3;
select * from tob;


/*----------------------------------------------------------------------------
  D. BENEFICIARY-YEAR-STATE FILE
     One dominant enrollment state (and sex/age band) per patient-year, chosen
     as the state with the most enrolled months.
----------------------------------------------------------------------------*/
drop table if exists ps_year;
create local temp table ps_year on commit preserve rows as
select *, ROW_NUMBER()over(partition by z_patid, yr order by -num_months) as row_rank
from(
select z_patid, yr, mbr_state,sex, age_band_cd, count(yr) as num_months
from HCCI_2.MBR_SDDV2
where
esi_flg=1
group by 1, 2, 3,4,5) foo;

delete from  ps_year where row_rank!=1;
SELECT * from ps_year;



/*----------------------------------------------------------------------------
  E. ASSEMBLE THE STAY-LEVEL ANALYTIC DATASET
     Join stay totals to the chosen DRG, providers, stay attributes, and the
     beneficiary-year-state enrollment record.
----------------------------------------------------------------------------*/
drop table if exists IP_ADMITS_OUT;
create local temp table IP_ADMITS_OUT on commit preserve rows as
select a.*, drg_drvd, hnpi, hnpi_be, gac_flg ,prov_state, admit_type,admit_src,dstatus,esi_flg_share,cvg_flg_share,
year(a.admit_dt) as yr
from analytical a left join drg_step1 b on a.z_patid=b.z_patid and a.admit_dt=b.admit_dt and a.disch_dt=b.disch_dt
			  left join prov_step1 c on a.z_patid=c.z_patid and a.admit_dt=c.admit_dt and a.disch_dt=c.disch_dt
			  left join prov_step2 d on a.z_patid=d.z_patid and a.admit_dt=d.admit_dt and a.disch_dt=d.disch_dt
			  left join tob e on a.z_patid=e.z_patid and a.admit_dt=e.admit_dt and a.disch_dt=e.disch_dt
			  left join ps_year as ps on a.z_patid=ps.z_patid and a.yr=ps.yr;

select * from IP_ADMITS_OUT;


/*----------------------------------------------------------------------------
  F. COLLAPSE TO YEAR x STATE x DRG x CONTROLS CELLS
     Keep only well-covered ESI stays, drop the top and bottom payment
     percentiles within state-year, and aggregate to cell means/sums with
     volume and unique patient/provider counts.
----------------------------------------------------------------------------*/
create local temp table ip_collapsed on commit preserve rows as
select sub.yr, sub.prov_state,
sub.drg_drvd, sub.admit_type,sub.admit_src,sub.dstatus,sub.gac_flg,sub.any_outnet,
avg(sub.ttl_allwd) as mean_allpay,
avg(sub.lallpay) as mean_lallpay,
sum(sub.ttl_allwd) as sum_allpay,
avg(sub.ttl_oop) as mean_totoop,
sum(sub.ttl_oop) as sum_totoop,
count(sub.yr) as volume,
count(distinct sub.z_patid) as unq_patients,
count(distinct sub.hnpi) as unq_providers
from (
select yr, prov_state, drg_drvd, z_patid,hnpi,
admit_type,admit_src,dstatus,gac_flg,any_outnet, ttl_allwd,ttl_oop,
ln(ttl_allwd) as lallpay,
ntile(100) over (PARTITION by prov_state,yr order by ttl_allwd) as qtile --percentile of total pay within state-year
from IP_ADMITS_OUT
where
prov_state is not null AND
esi_flg_share = 1 AND
cvg_flg_share > .5
) sub
where sub.qtile<99 AND
sub.qtile>1 --drop the top and bottom 1% of payments within state-year
group by sub.yr, sub.prov_state,
sub.drg_drvd, sub.admit_type,sub.admit_src,sub.dstatus,sub.gac_flg,sub.any_outnet
order by sub.yr, sub.prov_state,
sub.drg_drvd, sub.admit_type,sub.admit_src,sub.dstatus,sub.gac_flg,sub.any_outnet
;
select * from ip_collapsed;
