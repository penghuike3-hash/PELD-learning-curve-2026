# =============================================================================
# generate_synthetic_dataset.R
# =============================================================================
# Generates a SYNTHETIC dataset that replicates the variable structure and
# marginal distributions of the real PELD learning-curve database, allowing
# reviewers to execute `verify_all_tables.R` end-to-end without access to
# patient-identifiable data.
#
# IMPORTANT — this synthetic dataset:
#   - has the same column names, levels, and approximate distributions as the
#     real database, so the analysis pipeline runs without modification;
#   - is independently re-sampled and contains NO real patient information;
#   - therefore will NOT reproduce the exact numerical values reported in the
#     manuscript Tables. The reproducibility of the published values requires
#     access to the real (de-identified) database, which is available on
#     reasonable request to the corresponding author per the manuscript Data
#     Availability statement.
#
# To reviewers: running this script produces `PELD_synthetic_demo.xlsx`. Pass
# that file to `verify_all_tables.R` instead of the real database. The script
# will run end-to-end; the printed numbers will differ from the manuscript
# (because the data are synthetic) but the structure of the output and the
# absence of code errors confirms the analysis pipeline executes correctly.
# =============================================================================

set.seed(20260426)

if (!requireNamespace("openxlsx", quietly = TRUE)) {
  install.packages("openxlsx", repos = "https://cloud.r-project.org/")
}
suppressPackageStartupMessages(library(openxlsx))

# ---- Surgeon roster (matches manuscript) ----
# Three experts (A, B, C), three learners (D, E, F), and 14 other surgeons
# contributing 1,028 cases between them (from manuscript Methods).
N_total <- 3643
exp_names <- c("Surgeon_A", "Surgeon_B", "Surgeon_C")
lrn_names <- c("Surgeon_D", "Surgeon_E", "Surgeon_F")
oth_names <- paste0("Other_", sprintf("%02d", 1:14))

# Per-surgeon case counts approximating Table 1
exp_n <- c(878, 610, 603)
lrn_n <- c(160, 187, 177)
# Distribute 1028 among 14 others
oth_n <- as.numeric(table(sample(seq_along(oth_names), size = 1028, replace = TRUE)))
while (length(oth_n) < 14) oth_n <- c(oth_n, 0)
oth_n <- sort(oth_n, decreasing = TRUE)

surgeons <- c(rep(exp_names, exp_n),
              rep(lrn_names, lrn_n),
              rep(oth_names, oth_n[seq_along(oth_names)]))
length(surgeons)  # may differ from 3643 by ±a few; trim/pad
if (length(surgeons) < N_total) {
  surgeons <- c(surgeons, sample(oth_names, N_total - length(surgeons), replace = TRUE))
} else if (length(surgeons) > N_total) {
  surgeons <- surgeons[seq_len(N_total)]
}

surg_group <- ifelse(surgeons %in% exp_names, "expert",
                     ifelse(surgeons %in% lrn_names, "learner", "other"))

# Cumulative case number per surgeon
cum_case <- ave(seq_along(surgeons), surgeons, FUN = seq_along)

# Year — distribute 2019-2025 roughly per Table S1
year <- sample(2019:2025, N_total, replace = TRUE,
               prob = c(207, 440, 515, 616, 700, 726, 439) / 3643)

# ---- Demographics ----
age <- pmin(pmax(round(rnorm(N_total, mean = 51, sd = 14)), 18), 90)
sex <- sample(c("男", "女"), N_total, replace = TRUE, prob = c(0.55, 0.45))
bmi <- round(pmin(pmax(rnorm(N_total, mean = 24.2, sd = 3.4), 16), 40), 1)

# ---- Diagnosis (varies by surgeon group; learners get more simple cases) ----
diagnosis <- character(N_total)
for (i in seq_along(surgeons)) {
  if (surg_group[i] == "learner") {
    p <- c(0.855, 0.130, 0.015)
  } else if (surg_group[i] == "expert") {
    p <- c(0.717, 0.165, 0.118)
  } else {
    p <- c(0.770, 0.150, 0.080)
  }
  diagnosis[i] <- sample(c("单纯突出", "合并狭窄", "翻修"), 1, prob = p)
}

# ---- Level ----
level <- sample(c("L4-5", "L5-S1", "L3-4", "L2-3"),
                N_total, replace = TRUE,
                prob = c(0.515, 0.335, 0.125, 0.025))

# ---- Approach ----
approach <- ifelse(level == "L5-S1",
                   sample(c("椎间孔入路", "椎板间入路"), N_total, replace = TRUE, prob = c(0.30, 0.70)),
                   sample(c("椎间孔入路", "椎板间入路"), N_total, replace = TRUE, prob = c(0.95, 0.05)))

# ---- Operative time (key variable; built to give CUSUM breakpoints near 28-35
#       for learners D/E/F) ----
ot <- numeric(N_total)
for (i in seq_along(surgeons)) {
  s   <- surgeons[i]
  cc  <- cum_case[i]
  base <- switch(surg_group[i],
                 "expert" = 50,
                 "learner" = 50,
                 "other" = 55)
  # Learning-period bump for first ~30 cases of learners
  if (surg_group[i] == "learner" && cc <= 32) {
    base <- base + 45 - (cc - 1) * 1.2
  }
  if (diagnosis[i] == "合并狭窄") base <- base + 22
  if (diagnosis[i] == "翻修")   base <- base + 34
  if (level[i] == "L5-S1")    base <- base + 6
  if (level[i] == "L3-4")     base <- base + 8
  ot[i] <- max(15, round(base + rnorm(1, 0, 17), 1))
}

# ---- Fluoroscopy count ----
fluoro <- ifelse(surg_group == "learner" & cum_case <= 32,
                 round(rnorm(N_total, 25, 8)),
                 round(rnorm(N_total, 8, 3)))
fluoro <- pmax(fluoro, 1)

# ---- Length of stay ----
los <- pmin(pmax(round(rnorm(N_total, 6, 1.2), 1), 3), 14)

# ---- VAS ----
vas_pre <- pmin(pmax(round(rnorm(N_total, 7.0, 1.2), 1), 4), 10)
follow_up <- sample(c("已随访", "失访"), N_total, replace = TRUE, prob = c(0.91, 0.09))
vas_6m <- ifelse(follow_up == "已随访",
                 pmax(round(rnorm(N_total, 1.5, 1.0), 1), 0),
                 NA)
vas_1m <- ifelse(follow_up == "已随访",
                 pmax(round(rnorm(N_total, 2.5, 1.2), 1), 0), NA)
vas_3m <- ifelse(follow_up == "已随访",
                 pmax(round(rnorm(N_total, 1.8, 1.0), 1), 0), NA)

# ---- MacNab grade at 6 months ----
macnab <- rep(NA_character_, N_total)
for (i in which(follow_up == "已随访")) {
  if (surg_group[i] == "learner" && cum_case[i] <= 32) {
    p <- c(0.55, 0.27, 0.15, 0.03)
  } else {
    p <- c(0.70, 0.24, 0.05, 0.01)
  }
  macnab[i] <- sample(c("优", "良", "可", "差"), 1, prob = p)
}

# ---- Reoperation, complications ----
reop <- sample(c("是", "否"), N_total, replace = TRUE, prob = c(0.013, 0.987))

comp_types <- c("无", "一过性神经麻木", "感觉异常", "伤口感染", "硬膜撕裂")
comp_p     <- c(0.965, 0.012, 0.012, 0.002, 0.009)
complications <- sample(comp_types, N_total, replace = TRUE, prob = comp_p)

# ---- Surgical type & anesthesia (ancillary) ----
surg_type <- "PELD"
anesthesia <- sample(c("局部麻醉", "全身麻醉"), N_total, replace = TRUE, prob = c(0.85, 0.15))

# ---- First-assistant (learners always assisted by an expert) ----
first_assist <- ifelse(surg_group == "learner",
                       sample(exp_names, N_total, replace = TRUE),
                       sample(c(exp_names, oth_names), N_total, replace = TRUE))
first_assist_type <- ifelse(surg_group == "learner", "上级专家", "其他")

# ---- Independent-surgery flag (learners "promoted" ~14-15 cases after BP) ----
independent <- rep("是", N_total)
for (s in lrn_names) {
  idx <- which(surgeons == s)
  bp_offset <- 30 + sample(13:16, 1)
  idx_learning <- idx[seq_len(min(bp_offset, length(idx)))]
  independent[idx_learning] <- "否"
}
# Other groups: all considered independent
independent[surg_group != "learner"] <- "是"

# ---- Learning phase label ----
learning_phase <- rep("专家", N_total)
for (s in lrn_names) {
  idx <- which(surgeons == s)
  bp_seed <- 30 + sample(-2:5, 1)
  learning_phase[idx[seq_len(min(bp_seed, length(idx)))]] <- "学习期"
  if (length(idx) > bp_seed) learning_phase[idx[(bp_seed + 1):length(idx)]] <- "熟练期"
}
learning_phase[surg_group == "other"] <- "其他"

# ---- Subgroup flag ----
subgroup_simpleTF <- ifelse(diagnosis == "单纯突出" & approach == "椎间孔入路", "是", "否")

# ---- Surgery date (synthetic) ----
date <- as.Date("2019-06-01") + sample(0:2280, N_total, replace = TRUE)

# ---- Patient ID (anonymized) ----
patient_id <- sprintf("SYN%05d", seq_len(N_total))

# ---- Assemble dataframe with column names matching real database ----
df <- data.frame(
  `受试者编码`     = patient_id,
  `手术日期`       = date,
  `术者`           = surgeons,
  `术者分组`       = surg_group,
  `一助`           = first_assist,
  `年龄`           = age,
  `性别`           = sex,
  `BMI`            = bmi,
  `诊断类型`       = diagnosis,
  `手术节段`       = level,
  `手术入路`       = approach,
  `手术类型`       = surg_type,
  `麻醉方式`       = anesthesia,
  `手术时间_分钟`  = ot,
  `术中透视次数`   = fluoro,
  `住院天数`       = los,
  `术前VAS`        = vas_pre,
  `术后1月VAS`     = vas_1m,
  `术后3月VAS`     = vas_3m,
  `术后6月VAS`     = vas_6m,
  `MacNab评级_6月` = macnab,
  `再手术`         = reop,
  `术后并发症`     = complications,
  `术者累积例数`   = cum_case,
  `year`           = year,
  `学习阶段`       = learning_phase,
  `随访状态`       = follow_up,
  `独立手术`       = independent,
  `一助类型`       = first_assist_type,
  `亚组_单纯突出TF` = subgroup_simpleTF,
  check.names      = FALSE,
  stringsAsFactors = FALSE
)

# ---- Save ----
out <- "PELD_synthetic_demo.xlsx"
openxlsx::write.xlsx(df, out, overwrite = TRUE)
cat(sprintf("Saved synthetic dataset: %s (%d rows × %d columns)\n",
            out, nrow(df), ncol(df)))
cat("This file is for analysis-pipeline verification only.\n")
cat("It does not reproduce the manuscript values; the real database is required for that.\n")
