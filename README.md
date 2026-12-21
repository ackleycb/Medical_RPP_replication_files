# Replication Package — *Regional Price Level Estimates for Medical Services in the United States*

Calvin A. Ackley, *Health Services Research* (2025), https://doi.org/10.1111/1475-6773.70036

This is a **partial** replication package. It documents and organizes the full
code base used to produce the paper's price-level estimates, figures, and
tables. The underlying claims data are confidential so the raw-data steps cannot be run
outside the secure enclaves; the downstream figure/table code can be reproduced
from the released, aggregate state-level estimate files.

---

## 1. What the paper does

The paper estimates **state-level medical price levels** using hedonic
regressions of payments on state fixed effects and controls, run
separately for three service categories — **inpatient (IP)**, **outpatient
(OP)**, and **professional/physician (PHYS)** — in each of two commercial
claims databases, **Merative MarketScan** and the **Health Care Cost Institute
(HCCI)**. 

## 2. Pipeline architecture

The code is organized into two folders — **S1** (SQL claim collapse) and **S2**
(R estimation and analysis) — historically run across **two separate secure
enclaves** (the HCCI enclave and the MarketScan/BEA environment):

```
S1  (SQL, inside each data enclave)
  raw claim lines  ──►  collapsed analytic cells (state × year × procedure × controls)
        S1_collapse_claims_SQL/

S2  (R)
  S2a — HCCI coefficient estimation:
    collapsed HCCI cells  ──►  hedonic regressions  ──►  HCCI coefficient CSVs
        estimate_rpp_coefs_*_hcci.R                       (rpp_coef_ests_*.csv)

  S2b — combined analysis:
    collapsed MarketScan cells  ──►  hedonic regressions (MarketScan estimates)
        combined_analysis_pt*.R  +  import HCCI coefficient CSVs (from S2a)
                                 ──►  combine, aggregate, normalize
                                 ──►  paper FIGURES and TABLES
```


## 3. Directory layout

```
cleaned_code/
├── README.md                 ← this file
├── config.R                  ← USER CONFIGURATION: set all file paths here
│
├── macros/                   ← "macro" programs: helper libraries sourced by
│   │                            the primary programs (define functions only)
│   ├── ackley_funs.R         ← general utilities (%notin%, Mode, filters, …)
│   ├── control_programs.R    ← plotting themes & color palettes
│   ├── rpp_est_funs.R        ← estimation functions (get_reg_output, …)
│   └── map_funs.R            ← choropleth-map builders (make_ntile_map)
│
├── S1_collapse_claims_SQL/   ← S1: pull & aggregate raw claims (HCCI)
│   ├── collapse_inpatient_claims.sql
│   ├── collapse_outpatient_claims.sql
│   ├── collapse_physician_claims.sql
│   └── collapse_annual_spending_by_year.sql
│
└── S2_estimation_files_R/    ← S2: estimation (S2a) + combined analysis (S2b)
    ├── estimate_rpp_coefs_ip_hcci.R        ← S2a: HCCI inpatient coefficients
    ├── estimate_rpp_coefs_op_phys_hcci.R   ← S2a: HCCI outpatient/physician coefficients
    ├── combined_analysis_pt1.R             ← S2b: maps (Fig 1), ordered estimates (Fig 2), summary statistics
    └── combined_analysis_pt2.R             ← S2b: correlation matrix, full estimate tables, dispersion summary (Table 1)
```

### Macro programs vs. primary programs

Every primary program (in `S2_estimation_files_R/`) begins with the same two
header blocks: it `source()`s **`config.R`** (paths) and then the **macro
programs** it needs from `macros/`. The macro programs only *define*
functions/objects; they are never run on their own.

## 4. Code → paper output map

| Paper output | Program | Key objects |
|---|---|---|
| **Figure 1** — aggregate price-level map | `S2_estimation_files_R/combined_analysis_pt1.R` | `make_ntile_map` → `RPP_state_map_*_AGG` |
| **Figure 2** — ordered estimates by category | `S2_estimation_files_R/combined_analysis_pt1.R` | `bplot`, `b_comb` |
| **Table 1** — dispersion (CoV, IQR, 90–10, min/max) | `S2_estimation_files_R/combined_analysis_pt2.R` | `ests_all_avg_sum` |


## 5. How to run

0. **Set the working directory** to `cleaned_code/` (the folder containing
   `config.R`) before running any program, e.g.
   `setwd("/path/to/replication_package/cleaned_code")`. Each program sources
   `config.R` by a relative path and should be run in a fresh session (the
   programs change the working directory as they read/write data).
1. **Edit `config.R`** — set `repo_root` and the data/output paths for your
   environment. This is the only file you must edit.
2. **S1 (optional, requires enclave access):** run the SQL in
   `S1_collapse_claims_SQL/` inside the data enclave (DBeaver). For the
   inpatient program, set the DBeaver parameters `${SCHEMA}`, `${START_YEAR}`,
   `${END_YEAR}`. Export each final `SELECT` to the collapsed CSVs referenced
   in `config.R`.
3. **S2a (requires HCCI enclave):** run `estimate_rpp_coefs_ip_hcci.R` and
   `estimate_rpp_coefs_op_phys_hcci.R`. These write the HCCI coefficient CSVs.
4. **S2b:** run `combined_analysis_pt1.R` then `combined_analysis_pt2.R` to
   regenerate the figures and tables. If you have the released aggregate
   estimate files (see below), the S2b figure/table code can be reproduced
   **without** S1 or S2a.

Each R program sets its working directory into the relevant input/output folder
before reading or writing, so paths resolve from the `config.R` variables. The
`if(1==1){…}` / `if(1==0){…}` blocks are run/skip toggles for the export and
`kbl()` LaTeX-emitting sections.

