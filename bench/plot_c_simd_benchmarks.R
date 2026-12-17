#!/usr/bin/env Rscript
# Pure-Haskell (+simd, default) vs opt-in C intrinsics (-f+c-simd) decode comparison.
# Usage: Rscript bench/plot_c_simd_benchmarks.R [output_png]

suppressPackageStartupMessages({
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
out_png <- if (length(args) >= 1) args[1] else "docs/benchmarks-c-simd.png"
dir.create(dirname(out_png), showWarnings = FALSE, recursive = TRUE)

df <- data.frame(
  workload = c(
    "citm_catalog.json\n(1.73 MB, 99.7% ASCII, TH)",
    "citm_catalog.json\n(1.73 MB, 99.7% ASCII, TH)",
    "twitter.json — partial_tweets\n(631 KB, 23% UTF-8, TH)",
    "twitter.json — partial_tweets\n(631 KB, 23% UTF-8, TH)",
    "twitter.json — top_tweet\n(ObjectQuery + maximumByF)",
    "twitter.json — top_tweet\n(ObjectQuery + maximumByF)",
    "twitter.json — partial_tweets\n(631 KB, 23% UTF-8, Generics)",
    "twitter.json — partial_tweets\n(631 KB, 23% UTF-8, Generics)",
    "kostya 50k coords\n(3.4 MB, 150k Doubles, sumByF)",
    "kostya 50k coords\n(3.4 MB, 150k Doubles, sumByF)",
    "kostya 50k coords\n(3.4 MB, 150k Doubles, TH)",
    "kostya 50k coords\n(3.4 MB, 150k Doubles, TH)"
  ),
  backend = c(
    "Pure Haskell (+simd, default)", "Opt-in C SIMD (-f+c-simd)",
    "Pure Haskell (+simd, default)", "Opt-in C SIMD (-f+c-simd)",
    "Pure Haskell (+simd, default)", "Opt-in C SIMD (-f+c-simd)",
    "Pure Haskell (+simd, default)", "Opt-in C SIMD (-f+c-simd)",
    "Pure Haskell (+simd, default)", "Opt-in C SIMD (-f+c-simd)",
    "Pure Haskell (+simd, default)", "Opt-in C SIMD (-f+c-simd)"
  ),
  mb_s = c(
    2633.8, 4370.5,
    1258.1, 2929.1,
    1263.6, 2859.7,
    1190.5, 2624.7,
     610.8,  772.8,
     447.9,  522.2
  ),
  stringsAsFactors = FALSE
)

base_ref <- df[df$backend == "Pure Haskell (+simd, default)", c("workload", "mb_s")]
names(base_ref)[2] <- "base_mb_s"
df <- merge(df, base_ref, by = "workload", sort = FALSE)
df$ratio <- df$mb_s / df$base_mb_s

df$label <- ifelse(
  df$backend == "Pure Haskell (+simd, default)",
  sprintf("%s MB/s", format(round(df$mb_s), big.mark = ",", trim = TRUE)),
  sprintf("%s MB/s (%.2fx)", format(round(df$mb_s), big.mark = ",", trim = TRUE), df$ratio)
)

wl_order <- rev(unique(df$workload))
df$workload <- factor(df$workload, levels = wl_order)
df$backend <- factor(
  df$backend,
  levels = c("Pure Haskell (+simd, default)", "Opt-in C SIMD (-f+c-simd)")
)

palette <- c(
  "Pure Haskell (+simd, default)" = "#2563EB",
  "Opt-in C SIMD (-f+c-simd)"     = "#0F766E"
)

p <- ggplot(df, aes(x = mb_s, y = workload, fill = backend)) +
  geom_col(position = position_dodge2(width = 0.80, reverse = TRUE, padding = 0.08), width = 0.74) +
  geom_text(
    aes(label = label),
    position = position_dodge2(width = 0.80, reverse = TRUE, padding = 0.08),
    hjust = -0.05,
    size = 3.1,
    color = "#1E293B",
    fontface = "bold"
  ) +
  scale_fill_manual(values = palette, name = NULL) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.28)),
    labels = function(x) format(x, big.mark = ",", trim = TRUE)
  ) +
  labs(
    title = "Decode Throughput: Pure Haskell (+simd) vs Opt-in C Intrinsics (-f+c-simd)",
    subtitle = "Apple Silicon (GHC 10.0.1-rc1, -O2) • Impact of missing GHC primops (TBL/TBX, CMEQ, ADDP, SIMD UTF-8) • Encoding always stays pure Haskell",
    x = "Decoding Throughput (MB/s, higher is better)",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.background      = element_rect(fill = "#FFFFFF", color = NA),
    panel.background     = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.y   = element_blank(),
    panel.grid.minor     = element_blank(),
    panel.grid.major.x   = element_line(color = "#E2E8F0", linewidth = 0.4),
    plot.title           = element_text(face = "bold", size = 13.0, color = "#0F172A"),
    plot.subtitle        = element_text(size = 8.9, color = "#475569", margin = margin(b = 8)),
    axis.text.y          = element_text(color = "#1E293B", face = "bold", size = 9.2),
    axis.text.x          = element_text(color = "#475569"),
    legend.position      = "top",
    legend.justification = "left",
    legend.text          = element_text(size = 9.2, color = "#1E293B", face = "bold"),
    legend.key.size      = unit(0.45, "cm"),
    plot.margin          = margin(14, 20, 12, 12)
  )

ggsave(out_png, plot = p, width = 11.2, height = 6.0, dpi = 200, bg = "#FFFFFF")
cat("Wrote c-simd decode comparison chart to:", out_png, "\n")
