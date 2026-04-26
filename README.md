# PELD Learning Curve — Reproducibility Materials

This repository accompanies the manuscript:

> **Learning Curve of Percutaneous Endoscopic Lumbar Discectomy in a High-Volume Mentored Center: A Cumulative Sum Analysis of 3,643 Cases with Clinical Outcome Validation**
>
> Penghui Ke et al., Department of Pain Medicine, The First Affiliated Hospital of Anhui Medical University

It contains the R code required to reproduce every numerical value reported in the manuscript Tables 1, 2, 3, and Supplementary Tables S1–S4, plus the script that regenerates Figure 3.

---

## Contents

| File | Description |
|------|-------------|
| `verify_all_tables.R` | Standalone R script that re-computes all 301 reported statistical values directly from the source database and compares them against the published tables. Outputs a `.csv` and `.xlsx` verification report with row-by-row OK/MISMATCH flags. |
| `generate_synthetic_dataset.R` | Generates `PELD_synthetic_demo.xlsx`, a fully synthetic dataset with the same column structure and approximate marginal distributions as the real database. **Reviewers can use this synthetic file with `verify_all_tables.R` to confirm the analysis pipeline executes correctly without requiring access to patient data.** The synthetic data will not reproduce the published numerical values. |
| `regenerate_figure3.R` | Reproduces Figure 3 of the manuscript (forest plot of literature breakpoints) using ggplot2. Depends only on the literature values and this study's three breakpoints; no patient database required. |
| `README.md` | This file. |
| `LICENSE` | MIT License. |

---

## How to use

### Requirements

- R ≥ 4.0
- R packages: `readxl`, `openxlsx`, `ggplot2` (script-specific; auto-installed on first run)

### For reviewers — verifying the pipeline runs (no patient data needed)

```r
# 1. Generate synthetic demo dataset
source("generate_synthetic_dataset.R")
# → produces PELD_synthetic_demo.xlsx

# 2. Run the verification pipeline against it
source("verify_all_tables.R")
# → when prompted, select PELD_synthetic_demo.xlsx
# → script runs end-to-end; output values will differ from the
#   manuscript (because the data are synthetic) but the absence of
#   errors confirms the analysis code executes correctly.

# 3. Regenerate Figure 3 (no data needed — uses literature values only)
source("regenerate_figure3.R")
# → produces Figure3_Literature_REVISED.tiff and .png
```

### For independent reproduction of published values

To exactly reproduce the numerical values reported in the manuscript, the **real** de-identified database is required. It is available from the corresponding author on reasonable request, subject to:

- Approval by the ethics committee of The First Affiliated Hospital of Anhui Medical University
- A data-use agreement
- Compliance with Chinese personal information protection regulations

Once the real database is obtained, run `verify_all_tables.R` and select the real `.xlsx` file when prompted. The console should report **301 / 301 values matching** the published tables.

### Expected output (verify_all_tables.R against real data)

```
==========================================================================================
汇总：一致 301 项 ✓     不一致 0 项 ✓ 全部对得上！
==========================================================================================
>>> 结果文件已导出：
    PELD_table_verification_<timestamp>.csv
>>> Excel 文件已导出（按表分 sheet，不一致行标红）：
    PELD_table_verification_<timestamp>.xlsx
```

---

## Scope of reproducibility

`verify_all_tables.R` reproduces:

- **Table 1** — all 102 baseline descriptive statistics per surgeon plus 7 group-comparison P-values.
- **Table 2** — learning-vs-proficient phase statistics for all three learning surgeons, including 15 BH-FDR-adjusted P-values and pooled comparisons.
- **Table 3** — the 11-coefficient RA-CUSUM regression (β, SE, 95% CI, R²) on the expert stable-period cohort (N = 600).
- **Table S1** — annual trends for 2019–2025.
- **Table S2** — complications by group.
- **Table S3** — full-cohort and simple-disc + transforaminal subgroup analyses, plus subgroup CUSUM breakpoints.
- **Table S4** — loss-to-follow-up sensitivity scenarios.

CUSUM breakpoints (31, 28, 35) and OT_ref (51.0 min) are independently recalculated from the database within the script.

---

## Statistical methods (cross-reference to manuscript)

| Comparison | Test |
|------------|------|
| Continuous (between groups) | Mann–Whitney U |
| Categorical (n × k) | Chi-square (Yates correction for 2×2) |
| Small-cell categorical | Fisher's exact |
| ΔVAS comparison | Welch's unequal-variance t-test |
| Multiple testing | Benjamini–Hochberg FDR |
| RA-CUSUM regression | Ordinary least squares (`lm`) |

Random seed for any bootstrap procedure: `20250115` (set in `verify_all_tables.R`).

---

## Citation

If you use this code, please cite the accompanying manuscript:

> Ke P, et al. Learning Curve of Percutaneous Endoscopic Lumbar Discectomy in a High-Volume Mentored Center: A Cumulative Sum Analysis of 3,643 Cases with Clinical Outcome Validation. [Journal name, year, DOI to be added upon publication.]

---

## License

The analysis code in this repository is released under the MIT License (see `LICENSE`).

The accompanying manuscript and clinical data are subject to separate copyright and access controls.

---

## Contact

For questions about the analysis code or to request access to the source database, please contact the corresponding author (see manuscript title page).
