# =============================================================================
# PELD 学习曲线 — 全表数字核验脚本（Table 1 / 2 / 3 / S1 / S2 / S3 / S4）
# =============================================================================
# 使用方法：
#   1. 在 RStudio 中全选本脚本 (Ctrl+A) → 运行 (Ctrl+Enter)
#   2. 弹出文件框时，选中  PELD_学习曲线数据库_v9_final.xlsx
#   3. 控制台逐项打印 [实算值] vs [Table 修正后的最终值]
#   4. 最后给出汇总：一致 / 不一致计数
# =============================================================================

# ---- 依赖 ----
need_pkgs <- c("readxl")
for (p in need_pkgs) {
  if (!requireNamespace(p, quietly = TRUE))
    install.packages(p, repos = "https://cloud.r-project.org/")
}
suppressPackageStartupMessages(library(readxl))

# ---- 选择数据库 ----
cat("\n>>> 请在弹出的对话框中选择 PELD_学习曲线数据库_v9_final.xlsx\n")
fp <- file.choose()
df <- as.data.frame(read_excel(fp))
cat(sprintf(">>> 已加载: %d 行 × %d 列\n\n", nrow(df), ncol(df)))

# ---- 工具 ----
EXPERTS  <- c("王立奎","宋阳","赵家贵")              # Surg A/B/C
LEARNERS <- c("胡军","赵龙","郭燕")                  # Surg D/E/F
SURG_LBL <- c("王立奎"="A","宋阳"="B","赵家贵"="C","胡军"="D","赵龙"="E","郭燕"="F")
BP <- list("胡军"=31, "赵龙"=28, "郭燕"=35)

chi2p   <- function(g,x) suppressWarnings(chisq.test(table(g,x))$p.value)
fisher2 <- function(a,nA,b,nB) fisher.test(matrix(c(a,nA-a,b,nB-b),nrow=2,byrow=TRUE))$p.value
fmtP    <- function(p) if (p<0.001) "<0.001" else sprintf("%.3f",p)
bar     <- function() cat(strrep("=",90),"\n",sep="")

# 比对函数：实算 vs 表中值，统一去空格比较；同时把每一行结果存到 .RESULTS 中以便最后导出
.OK <- 0L; .BAD <- 0L
.RESULTS <- data.frame(Section=character(), Item=character(), Actual=character(),
                       Table=character(), Match=character(), stringsAsFactors=FALSE)
.SECTION <- ""
sec <- function(name) { .SECTION <<- name }
chk <- function(label, actual, expected) {
  a <- gsub("\\s+","", as.character(actual))
  e <- gsub("\\s+","", as.character(expected))
  ok <- a==e
  if (ok) {
    .OK  <<- .OK  + 1L
    cat(sprintf("  %-50s 实算=%-22s [Table=%-22s] ✓\n", label, actual, expected))
  } else {
    .BAD <<- .BAD + 1L
    cat(sprintf("  %-50s 实算=%-22s [Table=%-22s] ❌\n", label, actual, expected))
  }
  .RESULTS[nrow(.RESULTS)+1, ] <<- list(.SECTION, label, as.character(actual),
                                        as.character(expected), ifelse(ok,"OK","MISMATCH"))
}

# =============================================================================
# TABLE 1 — 6 位术者基线
# =============================================================================
bar(); cat("TABLE 1 — Baseline by surgeon\n"); bar(); sec("Table 1")

TBL1 <- list(
  "王立奎"=list(N=878,age="51.9 ± 13.6",male="483 (55.0)",bmi="24.1 ± 3.3",
    simp="650 (74.0)",sten="134 (15.3)",rev="94 (10.7)",
    L45="441 (50.2)",LS1="297 (33.8)",L34="123 (14.0)",L23="17 (1.9)",
    TF="697 (79.4)",IL="181 (20.6)",OT="50.1 ± 20.0",VAS="6.9 ± 1.2",
    fu="813/878 (92.6)",mac="766/813 (94.2)",reop="8 (0.9)"),
  "宋阳"=list(N=610,age="51.3 ± 14.2",male="359 (58.9)",bmi="24.3 ± 3.6",
    simp="422 (69.2)",sten="109 (17.9)",rev="79 (13.0)",
    L45="317 (52.0)",LS1="200 (32.8)",L34="73 (12.0)",L23="20 (3.3)",
    TF="473 (77.5)",IL="137 (22.5)",OT="52.8 ± 20.8",VAS="7.0 ± 1.2",
    fu="557/610 (91.3)",mac="519/557 (93.2)",reop="6 (1.0)"),
  "赵家贵"=list(N=603,age="50.8 ± 12.7",male="310 (51.4)",bmi="24.3 ± 3.5",
    simp="428 (71.0)",sten="101 (16.7)",rev="74 (12.3)",
    L45="315 (52.2)",LS1="197 (32.7)",L34="71 (11.8)",L23="20 (3.3)",
    TF="476 (78.9)",IL="127 (21.1)",OT="56.7 ± 21.1",VAS="7.0 ± 1.2",
    fu="546/603 (90.5)",mac="515/546 (94.3)",reop="6 (1.0)"),
  "胡军"=list(N=160,age="50.7 ± 14.0",male="82 (51.2)",bmi="23.9 ± 3.4",
    simp="142 (88.8)",sten="15 (9.4)",rev="3 (1.9)",
    L45="86 (53.8)",LS1="51 (31.9)",L34="16 (10.0)",L23="7 (4.4)",
    TF="138 (86.2)",IL="22 (13.8)",OT="54.3 ± 24.4",VAS="7.1 ± 1.0",
    fu="143/160 (89.4)",mac="133/143 (93.0)",reop="3 (1.9)"),
  "赵龙"=list(N=187,age="49.0 ± 13.4",male="113 (60.4)",bmi="24.0 ± 3.2",
    simp="151 (80.7)",sten="33 (17.6)",rev="3 (1.6)",
    L45="88 (47.1)",LS1="71 (38.0)",L34="22 (11.8)",L23="6 (3.2)",
    TF="153 (81.8)",IL="34 (18.2)",OT="52.2 ± 23.1",VAS="7.1 ± 1.1",
    fu="163/187 (87.2)",mac="154/163 (94.5)",reop="1 (0.5)"),
  "郭燕"=list(N=177,age="49.4 ± 13.7",male="90 (50.8)",bmi="23.9 ± 3.3",
    simp="155 (87.6)",sten="20 (11.3)",rev="2 (1.1)",
    L45="95 (53.7)",LS1="57 (32.2)",L34="20 (11.3)",L23="5 (2.8)",
    TF="156 (88.1)",IL="21 (11.9)",OT="57.3 ± 29.4",VAS="7.2 ± 1.2",
    fu="163/177 (92.1)",mac="149/163 (91.4)",reop="4 (2.3)")
)

pct <- function(k,n) sprintf("%d (%.1f)", k, 100*k/n)
msd <- function(x) sprintf("%.1f ± %.1f", mean(x,na.rm=TRUE), sd(x,na.rm=TRUE))

for (s in c(EXPERTS, LEARNERS)) {
  cat(sprintf("\n--- Surg %s (%s) ---\n", SURG_LBL[s], s))
  sd <- df[df$`术者`==s, ]
  n  <- nrow(sd); fu <- sum(sd$`随访状态`=="已随访"); sf <- sd[sd$`随访状态`=="已随访",]
  T  <- TBL1[[s]]
  chk("N",            n,                             T$N)
  chk("Age",          msd(sd$`年龄`),                 T$age)
  chk("Male",         pct(sum(sd$`性别`=="男"), n),    T$male)
  chk("BMI",          msd(sd$BMI),                    T$bmi)
  chk("Simple disc",  pct(sum(sd$`诊断类型`=="单纯突出"), n), T$simp)
  chk("Stenosis",     pct(sum(sd$`诊断类型`=="合并狭窄"), n), T$sten)
  chk("Revision",     pct(sum(sd$`诊断类型`=="翻修"), n), T$rev)
  chk("L4-5",         pct(sum(sd$`手术节段`=="L4-5"), n), T$L45)
  chk("L5-S1",        pct(sum(sd$`手术节段`=="L5-S1"), n), T$LS1)
  chk("L3-4",         pct(sum(sd$`手术节段`=="L3-4"), n), T$L34)
  chk("L2-3",         pct(sum(sd$`手术节段`=="L2-3"), n), T$L23)
  chk("TF approach",  pct(sum(sd$`手术入路`=="椎间孔入路"), n), T$TF)
  chk("IL approach",  pct(sum(sd$`手术入路`=="椎板间入路"), n), T$IL)
  chk("OT mean±SD",   msd(sd$`手术时间_分钟`),         T$OT)
  chk("Pre-op VAS",   msd(sd$`术前VAS`),               T$VAS)
  chk("Follow-up",    sprintf("%d/%d (%.1f)", fu, n, 100*fu/n), T$fu)
  me <- sum(sf$`MacNab评级_6月` %in% c("优","良"))
  chk("MacNab E/G",   sprintf("%d/%d (%.1f)", me, fu, 100*me/fu), T$mac)
  chk("Reoperation",  pct(sum(sd$`再手术`=="是"), n),   T$reop)
}

# Table 1 P 值（pooled Expert vs Learning）
cat("\n--- Table 1 P-values: Expert pooled vs Learning pooled ---\n")
exp <- df[df$`术者` %in% EXPERTS, ]; lrn <- df[df$`术者` %in% LEARNERS, ]
g <- c(rep("E",nrow(exp)), rep("L",nrow(lrn)))
chk("P Age",       fmtP(wilcox.test(exp$`年龄`, lrn$`年龄`)$p.value),  "0.006")
chk("P Male",      fmtP(chi2p(g, c(exp$`性别`, lrn$`性别`))),          "0.810")
chk("P BMI",       fmtP(wilcox.test(exp$BMI, lrn$BMI)$p.value),         "0.113")
chk("P Diagnosis", fmtP(chi2p(g, c(exp$`诊断类型`, lrn$`诊断类型`))),  "<0.001")
chk("P Level",     fmtP(chi2p(g, c(exp$`手术节段`, lrn$`手术节段`))),  "0.609")
chk("P Approach",  fmtP(chi2p(g, c(exp$`手术入路`, lrn$`手术入路`))),  "<0.001")
chk("P Follow-up", fmtP(chi2p(g, c(exp$`随访状态`, lrn$`随访状态`))),  "0.147")

# =============================================================================
# TABLE 2 — Learning vs Proficient per surgeon
# =============================================================================
cat("\n"); bar(); cat("TABLE 2 — Learning vs Proficient (per surgeon)\n"); bar(); sec("Table 2")

TBL2 <- list(
  "胡军"=list(N_L=31,N_P=129, OT_L="91.2 ± 17.4",OT_P="45.4 ± 16.1",
    fl_L="28 (20–36)",fl_P="8 (7–9)", hs_L="6.0 (6.0–7.0)",hs_P="5.5 (5.0–6.0)",
    mac_L="19/25 (76.0)",mac_P="114/118 (96.6)", dvas_L="4.6 ± 1.5",dvas_P="5.6 ± 0.9",
    reop_L="1/31 (3.2)",reop_P="2/129 (1.6)", comp_L="1/31 (3.2)",comp_P="6/129 (4.7)",
    indep=46,gap=15),
  "赵龙"=list(N_L=28,N_P=159, OT_L="90.7 ± 22.8",OT_P="45.4 ± 15.2",
    fl_L="22 (17–28)",fl_P="6 (6–7)", hs_L="6.0 (6.0–6.6)",hs_P="6.0 (5.0–6.5)",
    mac_L="20/22 (90.9)",mac_P="134/141 (95.0)", dvas_L="4.9 ± 1.2",dvas_P="5.7 ± 0.9",
    reop_L="0/28 (0.0)",reop_P="1/159 (0.6)", comp_L="0/28 (0.0)",comp_P="5/159 (3.1)",
    indep=43,gap=15),
  "郭燕"=list(N_L=35,N_P=142, OT_L="102.0 ± 25.7",OT_P="46.3 ± 17.3",
    fl_L="28 (21–35)",fl_P="9 (9–10)", hs_L="6.5 (6.0–7.0)",hs_P="6.0 (5.0–6.0)",
    mac_L="27/33 (81.8)",mac_P="122/130 (93.8)", dvas_L="5.3 ± 1.1",dvas_P="5.6 ± 0.9",
    reop_L="1/35 (2.9)",reop_P="3/142 (2.1)", comp_L="2/35 (5.7)",comp_P="7/142 (4.9)",
    indep=49,gap=14)
)

iqr_int <- function(x) sprintf("%.0f (%.0f–%.0f)", median(x,na.rm=TRUE), quantile(x,.25,na.rm=TRUE), quantile(x,.75,na.rm=TRUE))
iqr_d1  <- function(x) sprintf("%.1f (%.1f–%.1f)", median(x,na.rm=TRUE), quantile(x,.25,na.rm=TRUE), quantile(x,.75,na.rm=TRUE))

raw <- numeric(0); lab <- character(0)
poolL <- df[0,]; poolP <- df[0,]

for (s in LEARNERS) {
  cat(sprintf("\n--- Surg %s (%s) breakpoint=case %d ---\n", SURG_LBL[s], s, BP[[s]]))
  bp <- BP[[s]]
  sd <- df[df$`术者`==s, ]; sd <- sd[order(sd$`术者累积例数`), ]
  L <- sd[sd$`术者累积例数` <= bp, ]
  P <- sd[sd$`术者累积例数` >  bp, ]
  poolL <- rbind(poolL, L); poolP <- rbind(poolP, P)
  T <- TBL2[[s]]

  chk("N learning",  nrow(L),       T$N_L)
  chk("N proficient",nrow(P),       T$N_P)
  chk("OT L",        msd(L$`手术时间_分钟`), T$OT_L)
  chk("OT P",        msd(P$`手术时间_分钟`), T$OT_P)
  chk("Fluoro L",    iqr_int(L$`术中透视次数`), T$fl_L)
  chk("Fluoro P",    iqr_int(P$`术中透视次数`), T$fl_P)
  chk("Hosp L",      iqr_d1(L$`住院天数`),  T$hs_L)
  chk("Hosp P",      iqr_d1(P$`住院天数`),  T$hs_P)

  Lf <- L[L$`随访状态`=="已随访",]; Pf <- P[P$`随访状态`=="已随访",]
  ml <- sum(Lf$`MacNab评级_6月` %in% c("优","良"))
  mp <- sum(Pf$`MacNab评级_6月` %in% c("优","良"))
  chk("MacNab L", sprintf("%d/%d (%.1f)", ml, nrow(Lf), 100*ml/nrow(Lf)), T$mac_L)
  chk("MacNab P", sprintf("%d/%d (%.1f)", mp, nrow(Pf), 100*mp/nrow(Pf)), T$mac_P)

  Lv <- L[!is.na(L$`术后6月VAS`),]; Pv <- P[!is.na(P$`术后6月VAS`),]
  chk("ΔVAS L", msd(Lv$`术前VAS`-Lv$`术后6月VAS`), T$dvas_L)
  chk("ΔVAS P", msd(Pv$`术前VAS`-Pv$`术后6月VAS`), T$dvas_P)

  rL <- sum(L$`再手术`=="是"); rP <- sum(P$`再手术`=="是")
  chk("Reop L", sprintf("%d/%d (%.1f)", rL, nrow(L), 100*rL/nrow(L)), T$reop_L)
  chk("Reop P", sprintf("%d/%d (%.1f)", rP, nrow(P), 100*rP/nrow(P)), T$reop_P)

  cL <- sum(!is.na(L$`术后并发症`) & L$`术后并发症`!="无")
  cP <- sum(!is.na(P$`术后并发症`) & P$`术后并发症`!="无")
  chk("Comp L", sprintf("%d/%d (%.1f)", cL, nrow(L), 100*cL/nrow(L)), T$comp_L)
  chk("Comp P", sprintf("%d/%d (%.1f)", cP, nrow(P), 100*cP/nrow(P)), T$comp_P)

  indep <- min(sd$`术者累积例数`[sd$`独立手术`=="是"], na.rm=TRUE)
  chk("First independent", indep,        T$indep)
  chk("Gap (indep − BP)",  indep - bp,    T$gap)

  pf <- wilcox.test(L$`术中透视次数`, P$`术中透视次数`)$p.value
  ph <- wilcox.test(L$`住院天数`,    P$`住院天数`)$p.value
  pm <- fisher2(ml, nrow(Lf), mp, nrow(Pf))
  pv <- t.test(Lv$`术前VAS`-Lv$`术后6月VAS`, Pv$`术前VAS`-Pv$`术后6月VAS`)$p.value
  pr <- fisher2(rL, nrow(L), rP, nrow(P))
  raw <- c(raw, pf, ph, pm, pv, pr)
  lab <- c(lab, paste0(s,"_",c("Fluoro","Hosp","MacNab","dVAS","Reop")))
}

cat("\n--- Table 2 P-values (BH-FDR over 15 tests) ---\n")
fdr <- p.adjust(raw, method="BH")
TBL2P <- c(
  "胡军_Fluoro"="<0.001","胡军_Hosp"="0.001","胡军_MacNab"="0.005","胡军_dVAS"="0.008","胡军_Reop"="0.552",
  "赵龙_Fluoro"="<0.001","赵龙_Hosp"="0.058","赵龙_MacNab"="0.436","赵龙_dVAS"="0.008","赵龙_Reop"="1.000",
  "郭燕_Fluoro"="<0.001","郭燕_Hosp"="0.002","郭燕_MacNab"="0.058","郭燕_dVAS"="0.162","郭燕_Reop"="1.000"
)
for (i in seq_along(raw)) chk(paste0("FDR ", lab[i]), fmtP(fdr[i]), TBL2P[lab[i]])

cat("\n--- Pooled Learning vs Proficient ---\n")
chk("Pooled N L", nrow(poolL), 94)
chk("Pooled N P", nrow(poolP), 430)
plf <- poolL[poolL$`随访状态`=="已随访",]; ppf <- poolP[poolP$`随访状态`=="已随访",]
ml <- sum(plf$`MacNab评级_6月` %in% c("优","良"))
mp <- sum(ppf$`MacNab评级_6月` %in% c("优","良"))
chk("Pooled MacNab L",
    sprintf("%d/%d (%.1f)", ml, nrow(plf), 100*ml/nrow(plf)), "66/80 (82.5)")
chk("Pooled MacNab P",
    sprintf("%d/%d (%.1f)", mp, nrow(ppf), 100*mp/nrow(ppf)), "370/389 (95.1)")
chk("Pooled MacNab P-value", fmtP(fisher2(ml,nrow(plf),mp,nrow(ppf))), "<0.001")
rL <- sum(poolL$`再手术`=="是"); rP <- sum(poolP$`再手术`=="是")
chk("Pooled Reop L", sprintf("%d/%d (%.1f)", rL, nrow(poolL), 100*rL/nrow(poolL)), "2/94 (2.1)")
chk("Pooled Reop P", sprintf("%d/%d (%.1f)", rP, nrow(poolP), 100*rP/nrow(poolP)), "6/430 (1.4)")
chk("Pooled Reop P-value", fmtP(fisher2(rL,nrow(poolL),rP,nrow(poolP))), "0.639")

# =============================================================================
# TABLE 3 — RA-CUSUM regression (expert stable period, last 200 each)
# =============================================================================
cat("\n"); bar(); cat("TABLE 3 — RA-CUSUM regression (n=600)\n"); bar(); sec("Table 3")

stable <- do.call(rbind, lapply(EXPERTS, function(s){
  sd <- df[df$`术者`==s, ]; sd <- sd[order(sd$`术者累积例数`), ]
  tail(sd, 200)
}))
# 参考类别：诊断=单纯突出, 节段=L2-3, 入路=椎板间, 术者=B(宋阳)
stable$dx   <- factor(stable$`诊断类型`, levels=c("单纯突出","合并狭窄","翻修"))
stable$lvl  <- factor(stable$`手术节段`, levels=c("L2-3","L3-4","L4-5","L5-S1"))
stable$app  <- factor(stable$`手术入路`, levels=c("椎板间入路","椎间孔入路"))
stable$surg <- factor(stable$`术者`,     levels=c("宋阳","王立奎","赵家贵"))
m <- lm(`手术时间_分钟` ~ `年龄` + BMI + dx + lvl + app + surg, data=stable)
ci <- confint(m, level=0.95)
b  <- coef(m); se <- summary(m)$coefficients[,"Std. Error"]

chk("Stable N", nrow(stable), 600)
chk("R²", sprintf("%.3f", summary(m)$r.squared), "0.558")

# (term, β, SE, low, high)
TBL3 <- list(
  list("(Intercept)",        "Intercept",    "+28.7",  "5.9",  "+17.2 to +40.3"),
  list("年龄",                "Age",          "+0.09",  "0.04", "+0.01 to +0.17"),
  list("BMI",                 "BMI",          "+0.12",  "0.17", "−0.21 to +0.44"),
  list("dx合并狭窄",          "Dx Stenosis",  "+21.76", "1.79", "+18.25 to +25.27"),
  list("dx翻修",              "Dx Revision",  "+34.25", "1.75", "+30.82 to +37.68"),
  list("lvlL3-4",             "L3-4",         "+9.74",  "3.63", "+2.61 to +16.88"),
  list("lvlL4-5",             "L4-5",         "+3.19",  "3.38", "−3.45 to +9.84"),
  list("lvlL5-S1",            "L5-S1",        "+20.78", "3.45", "+14.01 to +27.56"),
  list("app椎间孔入路",       "TF",           "−0.52",  "1.67", "−3.80 to +2.77"),
  list("surg王立奎",          "Surg A",       "−2.40",  "1.40", "−5.16 to +0.36"),
  list("surg赵家贵",          "Surg C",       "+1.51",  "1.39", "−1.22 to +4.24")
)
sgn <- function(x, dec) {
  s <- ifelse(x>=0, "+", "−")
  sprintf("%s%.*f", s, dec, abs(x))
}
ci_str <- function(lo, hi, dec) sprintf("%s to %s", sgn(lo,dec), sgn(hi,dec))

for (row in TBL3) {
  term <- row[[1]]; lab2 <- row[[2]]; tb <- row[[3]]; tse <- row[[4]]; tci <- row[[5]]
  if (!(term %in% names(b))) { cat(sprintf("  %-20s 未找到 ❌\n", lab2)); .BAD<<-.BAD+1L; next }
  dec <- ifelse(grepl("\\.[0-9]{2}", tb), 2, ifelse(grepl("\\.[0-9]", tb), 2, 1))
  # 用预期值的小数位
  dec_b <- nchar(sub(".*\\.", "", tb))
  dec_se <- nchar(sub(".*\\.", "", tse))
  chk(sprintf("β %s", lab2),  sgn(b[term], dec_b), tb)
  chk(sprintf("SE %s", lab2), sprintf("%.*f", dec_se, se[term]), tse)
  chk(sprintf("CI %s", lab2), ci_str(ci[term,1], ci[term,2], dec_b), tci)
}

# =============================================================================
# TABLE S1 — Annual trends
# =============================================================================
cat("\n"); bar(); cat("TABLE S1 — Annual trends\n"); bar(); sec("Table S1")

TBL_S1 <- list(
  "2019"=list(n=207, ot="49 (39–66)", mac="183/195 (93.8)", reop="2 (1.0)",  los="5.5"),
  "2020"=list(n=440, ot="52 (40–67)", mac="356/383 (93.0)", reop="7 (1.6)",  los="5.5"),
  "2021"=list(n=515, ot="51 (40–67)", mac="422/465 (90.8)", reop="6 (1.2)",  los="6.0"),
  "2022"=list(n=616, ot="51 (38–69)", mac="507/564 (89.9)", reop="8 (1.3)",  los="6.0"),
  "2023"=list(n=700, ot="47 (37–61)", mac="578/625 (92.5)", reop="5 (0.7)",  los="5.5"),
  "2024"=list(n=726, ot="48 (37–61)", mac="618/659 (93.8)", reop="8 (1.1)",  los="6.0"),
  "2025"=list(n=439, ot="46 (35–58)", mac="363/388 (93.6)", reop="2 (0.5)",  los="6.0")
)
for (yk in names(TBL_S1)) {
  y  <- as.integer(yk); T <- TBL_S1[[yk]]
  sd <- df[df$year==y, ]; n <- nrow(sd); sf <- sd[sd$`随访状态`=="已随访",]
  me <- sum(sf$`MacNab评级_6月` %in% c("优","良")); rp <- sum(sd$`再手术`=="是")
  cat(sprintf("\n%d:\n", y))
  chk("N",           n,                                     T$n)
  chk("OT IQR",      iqr_int(sd$`手术时间_分钟`),            T$ot)
  chk("MacNab",      sprintf("%d/%d (%.1f)", me, nrow(sf), 100*me/nrow(sf)), T$mac)
  chk("Reop",        sprintf("%d (%.1f)",     rp, 100*rp/n), T$reop)
  chk("LOS median",  sprintf("%.1f", median(sd$`住院天数`)), T$los)
}

# =============================================================================
# TABLE S2 — Complications by group
# =============================================================================
cat("\n"); bar(); cat("TABLE S2 — Complications by group\n"); bar(); sec("Table S2")

COMP <- c("Transient numbness"="一过性神经麻木","Paresthesia"="感觉异常",
          "Wound infection"="伤口感染","Dural tear"="硬膜撕裂")
TBL_S2 <- list(
  "Expert" =c("33 (1.6)","28 (1.3)","1 (<0.1)","8 (0.4)","70 (3.3)"),
  "Learner"=c("8 (1.5)","8 (1.5)","1 (0.2)","4 (0.8)","21 (4.0)"),
  "Other"  =c("15 (1.5)","15 (1.5)","0 (0.0)","5 (0.5)","35 (3.4)")
)
groups <- list(
  Expert = df[df$`术者` %in% EXPERTS, ],
  Learner= df[df$`术者` %in% LEARNERS, ],
  Other  = df[!(df$`术者` %in% c(EXPERTS,LEARNERS)), ]
)
for (gn in names(groups)) {
  sd <- groups[[gn]]; n <- nrow(sd); cat(sprintf("\n%s (n=%d):\n", gn, n))
  total <- 0
  for (i in seq_along(COMP)) {
    en <- names(COMP)[i]; zh <- COMP[[i]]
    c <- sum(sd$`术后并发症` == zh, na.rm=TRUE); total <- total + c
    pct_v <- 100*c/n
    actual <- if (c==0) sprintf("%d (0.0)", c)
              else if (pct_v < 0.1) sprintf("%d (<0.1)", c)
              else sprintf("%d (%.1f)", c, pct_v)
    chk(en, actual, TBL_S2[[gn]][i])
  }
  chk("Total complications", sprintf("%d (%.1f)", total, 100*total/n), TBL_S2[[gn]][5])
}

# =============================================================================
# TABLE S3 — Subgroup (simple disc + transforaminal)
# =============================================================================
cat("\n"); bar(); cat("TABLE S3 — Subgroup analysis\n"); bar(); sec("Table S3")

cat("\nPRIMARY (all cases):\n")
chk("Primary L N", nrow(poolL), 94)
chk("Primary P N", nrow(poolP), 430)
chk("Primary L OT", msd(poolL$`手术时间_分钟`), "95.1 ± 22.8")
chk("Primary P OT", msd(poolP$`手术时间_分钟`), "45.7 ± 16.1")

subL <- poolL[poolL$`诊断类型`=="单纯突出" & poolL$`手术入路`=="椎间孔入路",]
subP <- poolP[poolP$`诊断类型`=="单纯突出" & poolP$`手术入路`=="椎间孔入路",]
cat("\nSUBGROUP (simple disc + TF):\n")
chk("Subgroup L N",  nrow(subL), 62)
chk("Subgroup P N",  nrow(subP), 354)
chk("Subgroup L OT", msd(subL$`手术时间_分钟`), "90.3 ± 22.7")
chk("Subgroup P OT", msd(subP$`手术时间_分钟`), "43.6 ± 14.1")
sLf <- subL[subL$`随访状态`=="已随访",]; sPf <- subP[subP$`随访状态`=="已随访",]
ml <- sum(sLf$`MacNab评级_6月` %in% c("优","良"))
mp <- sum(sPf$`MacNab评级_6月` %in% c("优","良"))
chk("Subgroup MacNab L", sprintf("%d/%d (%.1f)", ml, nrow(sLf), 100*ml/nrow(sLf)), "45/54 (83.3)")
chk("Subgroup MacNab P", sprintf("%d/%d (%.1f)", mp, nrow(sPf), 100*mp/nrow(sPf)), "304/320 (95.0)")
chk("Subgroup MacNab P-value", fmtP(fisher2(ml,nrow(sLf),mp,nrow(sPf))), "0.005")
rL <- sum(subL$`再手术`=="是"); rP <- sum(subP$`再手术`=="是")
chk("Subgroup Reop L", sprintf("%d/%d (%.1f)", rL, nrow(subL), 100*rL/nrow(subL)), "2/62 (3.2)")
chk("Subgroup Reop P", sprintf("%d/%d (%.1f)", rP, nrow(subP), 100*rP/nrow(subP)), "5/354 (1.4)")
chk("Subgroup Reop P-value", fmtP(fisher2(rL,nrow(subL),rP,nrow(subP))), "0.280")

cat("\nSubgroup CUSUM breakpoints (使用主 OT_ref=51.0):\n")
TBL_BP_SUB <- c("胡军"=24,"赵龙"=14,"郭燕"=23)
for (s in LEARNERS) {
  sub <- df[df$`术者`==s & df$`诊断类型`=="单纯突出" & df$`手术入路`=="椎间孔入路", ]
  sub <- sub[order(sub$`术者累积例数`), ]
  cusum <- cumsum(sub$`手术时间_分钟` - 51.0)
  bp <- which.max(cusum)
  chk(paste0(s, " subgroup BP"), bp, TBL_BP_SUB[s])
}

# =============================================================================
# TABLE S4 — Loss-to-follow-up sensitivity
# =============================================================================
cat("\n"); bar(); cat("TABLE S4 — LFU sensitivity\n"); bar(); sec("Table S4")

cat("\nPooled scenarios:\n")
plf <- poolL[poolL$`随访状态`=="已随访",]; ppf <- poolP[poolP$`随访状态`=="已随访",]
plost <- sum(poolL$`随访状态`=="失访"); pplost <- sum(poolP$`随访状态`=="失访")
ml <- sum(plf$`MacNab评级_6月` %in% c("优","良"))
mp <- sum(ppf$`MacNab评级_6月` %in% c("优","良"))
chk("Best L",  sprintf("%d/%d (%.1f)", ml+plost, nrow(poolL), 100*(ml+plost)/nrow(poolL)),  "80/94 (85.1)")
chk("Best P",  sprintf("%d/%d (%.1f)", mp+pplost, nrow(poolP), 100*(mp+pplost)/nrow(poolP)),"411/430 (95.6)")
chk("Worst L", sprintf("%d/%d (%.1f)", ml, nrow(poolL), 100*ml/nrow(poolL)),                "66/94 (70.2)")
chk("Worst P", sprintf("%d/%d (%.1f)", mp, nrow(poolP), 100*mp/nrow(poolP)),                "370/430 (86.0)")

cat("\nPer-surgeon worst-case Fisher P:\n")
TBL_S4 <- list("胡军"="<0.001","赵龙"="0.111","郭燕"="0.205")
for (s in LEARNERS) {
  bp <- BP[[s]]; sd <- df[df$`术者`==s, ]; sd <- sd[order(sd$`术者累积例数`),]
  L <- sd[sd$`术者累积例数`<=bp,]; P <- sd[sd$`术者累积例数`>bp,]
  Lf <- L[L$`随访状态`=="已随访",]; Pf <- P[P$`随访状态`=="已随访",]
  ml <- sum(Lf$`MacNab评级_6月` %in% c("优","良"))
  mp <- sum(Pf$`MacNab评级_6月` %in% c("优","良"))
  pv <- fisher2(ml, nrow(L), mp, nrow(P))
  chk(paste0(s," worst-P"), fmtP(pv), TBL_S4[[s]])
}

# =============================================================================
# 汇总
# =============================================================================
cat("\n"); bar()
cat(sprintf("汇总：一致 %d 项 ✓     不一致 %d 项 %s\n",
            .OK, .BAD, ifelse(.BAD==0, "✓ 全部对得上！", "❌"))); bar()

# =============================================================================
# 导出结果文件
# =============================================================================
# 导出到与数据库同目录，文件名带时间戳
out_dir <- dirname(fp)
ts      <- format(Sys.time(), "%Y%m%d_%H%M%S")
out_csv <- file.path(out_dir, sprintf("PELD_table_verification_%s.csv", ts))

# 用 UTF-8 BOM，方便 Excel 打开中文不乱码
con <- file(out_csv, open="wb")
writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con); close(con)
write.table(.RESULTS, file=out_csv, sep=",", row.names=FALSE,
            fileEncoding="UTF-8", append=TRUE, col.names=TRUE, qmethod="double")

cat(sprintf("\n>>> 结果文件已导出：\n    %s\n", out_csv))
cat(sprintf(">>> 共 %d 行（一致 %d / 不一致 %d）\n\n", nrow(.RESULTS), .OK, .BAD))

# 如果安装了 openxlsx，再导一份 xlsx（按 Section 分 sheet，并标红不一致）
if (requireNamespace("openxlsx", quietly = TRUE)) {
  out_xlsx <- file.path(out_dir, sprintf("PELD_table_verification_%s.xlsx", ts))
  wb <- openxlsx::createWorkbook()
  bad_style <- openxlsx::createStyle(fgFill="#FFC7CE", fontColour="#9C0006")
  ok_style  <- openxlsx::createStyle(fgFill="#C6EFCE", fontColour="#006100")
  hdr_style <- openxlsx::createStyle(textDecoration="bold", fgFill="#D9E1F2", halign="center")

  # 总表
  openxlsx::addWorksheet(wb, "All")
  openxlsx::writeData(wb, "All", .RESULTS, headerStyle=hdr_style)
  bad_rows <- which(.RESULTS$Match=="MISMATCH")
  if (length(bad_rows)) openxlsx::addStyle(wb, "All", bad_style, rows=bad_rows+1, cols=1:5, gridExpand=TRUE)
  ok_rows  <- which(.RESULTS$Match=="OK")
  if (length(ok_rows))  openxlsx::addStyle(wb, "All", ok_style,  rows=ok_rows+1,  cols=5,  gridExpand=TRUE)
  openxlsx::setColWidths(wb, "All", cols=1:5, widths=c(12,55,30,30,12))
  openxlsx::freezePane(wb, "All", firstRow=TRUE)

  # 按表分 sheet
  for (s in unique(.RESULTS$Section)) {
    sub <- .RESULTS[.RESULTS$Section==s, ]
    sn  <- gsub(" ","_",s)
    openxlsx::addWorksheet(wb, sn)
    openxlsx::writeData(wb, sn, sub, headerStyle=hdr_style)
    bad <- which(sub$Match=="MISMATCH")
    if (length(bad)) openxlsx::addStyle(wb, sn, bad_style, rows=bad+1, cols=1:5, gridExpand=TRUE)
    ok  <- which(sub$Match=="OK")
    if (length(ok))  openxlsx::addStyle(wb, sn, ok_style,  rows=ok+1,  cols=5,  gridExpand=TRUE)
    openxlsx::setColWidths(wb, sn, cols=1:5, widths=c(12,55,30,30,12))
    openxlsx::freezePane(wb, sn, firstRow=TRUE)
  }

  # 汇总 sheet
  openxlsx::addWorksheet(wb, "Summary")
  summary_df <- aggregate(Match ~ Section, data=.RESULTS,
    FUN=function(x) c(Total=length(x), OK=sum(x=="OK"), Mismatch=sum(x=="MISMATCH")))
  summary_df <- do.call(data.frame, summary_df)
  names(summary_df) <- c("Section","Total","OK","Mismatch")
  total_row <- data.frame(Section="TOTAL",
                          Total=nrow(.RESULTS), OK=.OK, Mismatch=.BAD)
  summary_df <- rbind(summary_df, total_row)
  openxlsx::writeData(wb, "Summary", summary_df, headerStyle=hdr_style)
  openxlsx::setColWidths(wb, "Summary", cols=1:4, widths=c(15,10,10,12))

  openxlsx::saveWorkbook(wb, out_xlsx, overwrite=TRUE)
  cat(sprintf(">>> Excel 文件已导出（按表分 sheet，不一致行标红）：\n    %s\n\n", out_xlsx))
} else {
  cat(">>> 提示：安装 openxlsx 包 (install.packages('openxlsx')) 可额外导出带格式的 .xlsx\n\n")
}
