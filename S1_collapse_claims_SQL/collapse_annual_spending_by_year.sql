/*============================================================================
  COLLAPSE ANNUAL SPENDING PER BENEFICIARY
  Author  : Calvin Ackley


  PURPOSE
    Build the beneficiary-level annual spending file used in the price-vs-
    spending analysis (paper Figure 3). Total allowed spending is summed per
    person-year for each of the three service categories (inpatient,
    outpatient, physician), attached to the beneficiary's dominant enrollment
    state, and averaged to state x year x sex x age-band cells. Only fully
    enrolled beneficiaries (12 months) are retained so annual spending is
    comparable across people.

  SAMPLE RESTRICTIONS
    Per-category: ESI_FLG = 1, PRIMARY_CVG_IND = 1, and a large per-claim
    payment cap to remove extreme values (100k OP/PHYS, 1M IP).
    Cell output: minimum patient and claim-count thresholds for disclosure.

  OUTPUT
    Final SELECT on `ps_spend_collapse` -> exported to the per-beneficiary
    annual spending CSV used by the combined-analysis (S2b) spending analysis.
============================================================================*/

--------------------------------------------------------------------------------------------------
-- 1. OUTPATIENT SPENDING PER PERSON-YEAR
--------------------------------------------------------------------------------------------------
create local temp table op_collapsed on commit preserve rows as
select yr, z_patid,
sum(calc_allwd) as allpay_op,
sum(tot_mem_cs) as totoop_op,
count(yr) as claim_count_op
from HCCI_2.OP_SDDV2
where
calc_allwd < 100000 AND
ESI_FLG = 1 AND
PRIMARY_CVG_IND = 1
group by z_patid, yr;

---select * from op_collapsed;

--------------------------------------------------------------------------------------------------
-- 2. PHYSICIAN SPENDING PER PERSON-YEAR
--------------------------------------------------------------------------------------------------
create local temp table phys_collapsed on commit preserve rows as
select yr, z_patid,
sum(calc_allwd) as allpay_phys,
sum(tot_mem_cs) as totoop_phys,
count(yr) as claim_count_phys
from HCCI_2.PHYS_SDDV2
where
calc_allwd < 100000 AND
ESI_FLG = 1 AND
PRIMARY_CVG_IND = 1
group by z_patid, yr;

---select * from phys_collapsed;

--------------------------------------------------------------------------------------------------
-- 3. INPATIENT SPENDING PER PERSON-YEAR
--------------------------------------------------------------------------------------------------
drop table if exists ip_collapsed;
create local temp table ip_collapsed on commit preserve rows as
select yr, z_patid,
sum(calc_allwd) as allpay_ip,
sum(tot_mem_cs) as totoop_ip,
count(yr) as claim_count_ip
from HCCI_2.INP_SDDV2
where
calc_allwd < 1000000 AND
ESI_FLG = 1 AND
PRIMARY_CVG_IND = 1
group by z_patid, yr;

---select * from ip_collapsed;

--------------------------------------------------------------------------------------------------
-- 4. BENEFICIARY-YEAR-STATE FILE
--    Dominant enrollment state (most months) per patient-year, with sex and
--    age band.
--------------------------------------------------------------------------------------------------
drop table if exists ps_year;
create local temp table ps_year on commit preserve rows as
select *, ROW_NUMBER()over(partition by z_patid, yr order by -num_months) as row_rank
from(
select z_patid, yr, mbr_state,sex, age_band_cd, count(yr) as num_months
from HCCI_2.MBR_SDDV2
where
esi_flg=1
group by 1, 2, 3,4,5) foo;

---select * from ps_year;


--------------------------------------------------------------------------------------------------
-- 5. JOIN SPENDING ONTO FULLY-ENROLLED BENEFICIARIES
--    Keep only person-years with 12 enrolled months so annual spending totals
--    are comparable across people.
--------------------------------------------------------------------------------------------------
drop table if exists ps_spend_out;
create local temp table ps_spend_out on commit preserve rows as
select a.*, allpay_ip, allpay_op, allpay_phys,
totoop_ip, totoop_op, totoop_phys, claim_count_op, claim_count_phys, claim_count_ip
from ps_year a
left join op_collapsed b on a.z_patid=b.z_patid and a.yr=b.yr
left join phys_collapsed c on a.z_patid=c.z_patid and a.yr=c.yr
left join ip_collapsed d on a.z_patid=d.z_patid and a.yr=d.yr
where a.num_months=12;

--------------------------------------------------------------------------------------------------
-- 6. COLLAPSE TO STATE x YEAR x SEX x AGE-BAND TOTALS AND MEANS
--------------------------------------------------------------------------------------------------
drop table if exists ps_spend_collapse;
create local temp table ps_spend_collapse on commit preserve rows as
SELECT yr, mbr_state,sex, age_band_cd,
-- total allowed spending per cell (non-spenders contribute $0)
coalesce(sum(allpay_ip),0)   as sum_allpay_ip,
coalesce(sum(allpay_op),0)   as sum_allpay_op,
coalesce(sum(allpay_phys),0) as sum_allpay_phys,
coalesce(sum(allpay_ip),0)+coalesce(sum(allpay_op),0)+coalesce(sum(allpay_phys),0) as sum_allpay_total,

-- total out-of-pocket spending per cell
coalesce(sum(totoop_ip),0)   as sum_totoop_ip,
coalesce(sum(totoop_op),0)   as sum_totoop_op,
coalesce(sum(totoop_phys),0) as sum_totoop_phys,
coalesce(sum(totoop_ip),0)+coalesce(sum(totoop_op),0)+coalesce(sum(totoop_phys),0) as sum_totoop_total,

-- total beneficiaries
count(distinct z_patid) as unq_patients,

-- mean allowed spending per beneficiary (total dollars / all beneficiaries)
avg(coalesce(allpay_ip,0))   as mean_allpay_ip,
avg(coalesce(allpay_op,0))   as mean_allpay_op,
avg(coalesce(allpay_phys,0)) as mean_allpay_phys,
avg(coalesce(allpay_ip,0)+coalesce(allpay_op,0)+coalesce(allpay_phys,0)) as mean_allpay_total,

-- mean out-of-pocket spending per beneficiary (total dollars / all beneficiaries)
avg(coalesce(totoop_ip,0))   as mean_totoop_ip,
avg(coalesce(totoop_op,0))   as mean_totoop_op,
avg(coalesce(totoop_phys,0)) as mean_totoop_phys,
avg(coalesce(totoop_ip,0)+coalesce(totoop_op,0)+coalesce(totoop_phys,0)) as mean_totoop_total,

-- claim counts
sum(claim_count_op) as claim_count_op,
sum(claim_count_phys) as claim_count_phys,
sum(claim_count_ip) as claim_count_ip
from ps_spend_out
group by yr, mbr_state,sex, age_band_cd;


-- Final output: apply minimum cell-size thresholds (disclosure / stability).
select * from ps_spend_collapse
where unq_patients > 11 AND
claim_count_op > 200 AND
claim_count_phys > 200 AND
claim_count_ip > 100
;
