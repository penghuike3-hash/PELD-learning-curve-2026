# =============================================================================
# Figure 3 — Comparison of PELD proficiency breakpoints with published literature
# =============================================================================
# This R script regenerates Figure 3 of the manuscript using ggplot2.
# It depends only on the literature values cited in the manuscript and on
# this study's three breakpoints (31, 28, 35); no patient-level database is
# required to run this script.
# -----------------------------------------------------------------------------

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2", repos = "https://cloud.r-project.org/")
}
suppressPackageStartupMessages(library(ggplot2))

# ---- Data ----
df <- data.frame(
  label = c(
    "This study: Surgeon D",
    "This study: Surgeon E",
    "This study: Surgeon F",
    "This study: Mean = 31.3",
    "Lee 2008, Neurol Med Chir (n=51)",
    "Son 2021, Medicine (n=48)",
    "Maayan 2023, Spine (n=55)",
    "Yuan 2025, J Pain Res (PTES, n=100)",
    "Morgenstern 2007, SAS J (n=144)",
    "Sun 2020, Int Orthop (with SNRB, n=480)",
    "Sun 2020, Int Orthop (no SNRB, n=480)",
    "Gadjradj 2022, Neurospine (n=~60, 3 surgeons)",
    "\u00C1lvarez 2025, Global Spine J (meta, k=16)",
    "Koh 2025, Global Spine J (IPD-meta, k=13): 80% of deficit",
    "Koh 2025, Global Spine J (IPD-meta, k=13): near-plateau"
  ),
  bp    = c(31, 28, 35, 31.3, 17, 25, 31, 35, 72, 47.75, 56.50, 20, 32.5, 21, 59),
  ci_lo = c(NA, NA, NA, NA,   NA, NA, NA, NA, NA, 45.0,  54.0,  NA, 22.0, 18.0, 51.0),
  ci_hi = c(NA, NA, NA, NA,   NA, NA, NA, NA, NA, 50.5,  59.0,  NA, 43.0, 25.0, 70.0),
  kind  = c(rep("This study", 4),
            rep("Single-surgeon study", 5),
            rep("Multi-trainee study", 3),
            rep("Meta-analysis (with 95% CI)", 3)),
  stringsAsFactors = FALSE
)

# Preserve plotting order: top → bottom matches data order
df$label <- factor(df$label, levels = rev(df$label))

# Marker styles
shape_map <- c(
  "This study"                  = 18,   # filled diamond
  "Single-surgeon study"        = 16,   # filled circle
  "Multi-trainee study"         = 17,   # filled triangle
  "Meta-analysis (with 95% CI)" = 18    # filled diamond
)
color_map <- c(
  "This study"                  = "black",
  "Single-surgeon study"        = "#3a78b5",
  "Multi-trainee study"         = "#7fb1d8",
  "Meta-analysis (with 95% CI)" = "#3a4a8e"
)
size_map <- c(
  "This study"                  = 5.5,
  "Single-surgeon study"        = 4.0,
  "Multi-trainee study"         = 4.5,
  "Meta-analysis (with 95% CI)" = 5.0
)

our_mean <- 31.3

p <- ggplot(df, aes(x = bp, y = label, color = kind, shape = kind, size = kind)) +
  # context band
  annotate("rect", xmin = 22, xmax = 50, ymin = -Inf, ymax = Inf,
           alpha = 0.10, fill = "#3a4a8e") +
  # our-mean reference line
  geom_vline(xintercept = our_mean, linetype = "dashed",
             color = "gray50", linewidth = 0.5) +
  # error bars where CI exists
  geom_errorbarh(aes(xmin = ci_lo, xmax = ci_hi),
                 height = 0.25, linewidth = 0.6, na.rm = TRUE) +
  # points
  geom_point() +
  scale_shape_manual(values = shape_map, name = NULL) +
  scale_color_manual(values = color_map, name = NULL) +
  scale_size_manual(values = size_map, name = NULL) +
  scale_x_continuous(limits = c(0, 85), breaks = seq(0, 85, 10),
                     expand = c(0.005, 0.005)) +
  labs(x = "Proficiency Breakpoint (Cases)", y = NULL) +
  annotate("text", x = our_mean, y = nrow(df) + 0.7,
           label = "Our mean", color = "gray40",
           fontface = "italic", size = 3.4, hjust = 0.5) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "gray85", linewidth = 0.3),
    axis.text.y  = element_text(size = 9.5, hjust = 1),
    axis.title.x = element_text(size = 11, margin = margin(t = 8)),
    legend.position = c(0.88, 0.94),
    legend.background = element_rect(fill = "white", color = "gray80"),
    legend.key.size = unit(0.5, "lines"),
    plot.margin = margin(t = 18, r = 10, b = 8, l = 8)
  )

# Save 600-dpi LZW-compressed TIFF for journal submission
ggsave("Figure3_Literature_REVISED.tiff", p,
       width = 11, height = 9, units = "in", dpi = 600,
       compression = "lzw")
# Also a PNG preview
ggsave("Figure3_Literature_REVISED.png", p,
       width = 11, height = 9, units = "in", dpi = 300)

cat("Saved: Figure3_Literature_REVISED.tiff (600 dpi, LZW)\n")
cat("Saved: Figure3_Literature_REVISED.png  (300 dpi)\n")
