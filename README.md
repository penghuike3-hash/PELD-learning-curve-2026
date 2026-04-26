# PELD Learning Curve — Reproducibility Materials

This repository accompanies the manuscript:

> **Learning Curve of Percutaneous Endoscopic Lumbar Discectomy in a High-Volume Mentored Center: A Cumulative Sum Analysis of 3,643 Cases with Clinical Outcome Validation**
>
> Penghui Ke et al., Department of Pain Medicine, The First Affiliated Hospital of Anhui Medical University

It contains the analysis code required to reproduce every numerical value reported in the manuscript Tables 1, 2, 3, and Supplementary Tables S1–S4.

---

## Contents

| File | Description |
|------|-------------|
| `verify_all_tables.R` | Standalone R script that re-computes all 301 reported statistical values directly from the source database and compares them against the published tables. Outputs a `.csv` and `.xlsx` verification report with row-by-row OK/MISMATCH flags. |
| `README.md` | This file. |

---

## How to use

### Requirements

- R ≥ 4.0
- R packages: `readxl` (required), `openxlsx` (optional, for Excel export)

The script will auto-install missing packages from CRAN on first run.

### Steps

1. Obtain the de-identified source database (`PELD_学习曲线数据库_v9_final.xlsx`) — available from the corresponding author on reasonable request, subject to ethics committee approval and a data-use agreement (see manuscript Data Availability statement).
2. Open `verify_all_tables.R` in RStudio.
3. Select all (Ctrl+A) and run (Ctrl+Enter).
4. When prompted by the file dialog, select the database `.xlsx` file.
5. The console will print line-by-line verification of all 301 reported values; a timestamped CSV and XLSX report will be saved next to the input file.

### Expected output

```
==========================================================================================
汇总：一致 301 项 ✓     不一致 0 项 ✓ 全部对得上！
==========================================================================================
>>> 结果文件已导出：
    PELD_table_verification_<timestamp>.csv
>>> Excel 文件已导出（按表分 sheet，不一致行标红）：
    PELD_table_verification_<timestamp>.xlsx
```

If any value differs, the script prints `❌` for that row and includes it in the exported reports.

---

## Scope of reproducibility

The script reproduces:

- **Table 1** — all 102 baseline descriptive statistics (n, age, sex, BMI, diagnosis, level, approach, OT, VAS, follow-up, MacNab, reoperation) per surgeon, plus 7 group-comparison P-values.
- **Table 2** — learning vs proficient phase statistics for all three learning surgeons, including 15 BH-FDR-adjusted P-values and pooled comparisons.
- **Table 3** — the 11-coefficient RA-CUSUM regression (β, SE, 95% CI, R²) on the expert stable-period cohort (N = 600).
- **Table S1** — annual trends for 2019–2025.
- **Table S2** — complications by group.
- **Table S3** — full-cohort and simple-disc + transforaminal subgroup analyses, plus subgroup CUSUM breakpoints.
- **Table S4** — loss-to-follow-up sensitivity scenarios.

CUSUM breakpoints (31, 28, 35) and OT_ref (51.0 min) are independently recalculated.

---

## Statistical methods

| Comparison | Test |
|------------|------|
| Continuous (between groups) | Mann–Whitney U |
| Categorical (n × k) | Chi-square (Yates correction for 2×2) |
| Small-cell categorical | Fisher's exact |
| Paired/ΔVAS comparison | Welch's unequal-variance t-test |
| Multiple testing | Benjamini–Hochberg FDR |
| RA-CUSUM regression | Ordinary least squares (lm) |

Random seed for bootstrap (Methods §): `20250115`.

---

## Data availability

The de-identified individual patient database is **not** included in this repository to protect patient privacy. It is available from the corresponding author on reasonable request, subject to:
- Approval by the ethics committee of The First Affiliated Hospital of Anhui Medical University
- A data-use agreement
- Compliance with Chinese personal information protection regulations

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
