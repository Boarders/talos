#!/usr/bin/env Rscript
# Reproducible Haskell JSON ecosystem benchmark comparison chart.
# Usage: Rscript bench/plot_benchmarks.R [input_csv] [output_png]

suppressPackageStartupMessages({
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
in_csv  <- if (length(args) >= 1) args[1] else "bench/results.csv"
out_png <- if (length(args) >= 2) args[2] else "docs/benchmarks.png"

dir.create(dirname(out_png), showWarnings = FALSE, recursive = TRUE)

df <- read.csv(in_csv, stringsAsFactors = FALSE)
df$workload <- gsub("\\\\n", "\n", df$workload)

lib_levels <- c(
  "json-stream",
  "aeson",
  "json-syntax",
  "jsonifier",
  "talos (Generically)",
  "talos (SIMD / TH)",
  "talos (Streaming fold)"
)

df$library <- factor(df$implementation, levels = lib_levels)

# Compute speedup relative to aeson per (direction, workload)
aeson_ref <- df[df$implementation == "aeson", c("direction", "workload", "mb_s")]
names(aeson_ref)[3] <- "aeson_mb_s"
df <- merge(df, aeson_ref, by = c("direction", "workload"), sort = FALSE)
df$speedup <- df$mb_s / df$aeson_mb_s

df$label <- ifelse(
  df$implementation == "aeson",
  sprintf("%.0f MB/s (1.0x)", df$mb_s),
  sprintf("%.0f MB/s (%.1fx)", df$mb_s, df$speedup)
)

df$direction <- factor(
  df$direction,
  levels = c("Decode", "Encode"),
  labels = c("Decoding Throughput (MB/s, higher is better)",
             "Encoding Throughput (MB/s, higher is better)")
)

# Preserve logical workload ordering (top to bottom)
wl_order <- rev(unique(df$workload))
df$workload <- factor(df$workload, levels = wl_order)

palette <- c(
  "json-stream"           = "#CBD5E1",
  "aeson"                 = "#94A3B8",
  "json-syntax"           = "#F59E0B",
  "jsonifier"             = "#8B5CF6",
  "talos (Generically)"   = "#38BDF8",
  "talos (SIMD / TH)"       = "#2563EB",
  "talos (Streaming fold)"  = "#0F766E"
)

p <- ggplot(df, aes(x = mb_s, y = workload, fill = library)) +
  geom_col(position = position_dodge2(width = 0.86, preserve = "single", padding = 0.08), width = 0.78) +
  geom_text(
    aes(label = label),
    position = position_dodge2(width = 0.86, preserve = "single", padding = 0.08),
    hjust = -0.05,
    size = 2.75,
    color = "#1E293B",
    fontface = "bold"
  ) +
  facet_wrap(~ direction, ncol = 1, scales = "free") +
  scale_fill_manual(values = palette, name = NULL, drop = FALSE) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.30))) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = "talos vs Pure-Haskell JSON Ecosystem — SIMD Throughput (Zero FFI)",
    subtitle = "GHC 10.0.1-rc1 (AArch64 NEON NCG, -O2) on Apple Silicon • Exact value equality verified against aeson • Speedup relative to aeson",
    x = "Throughput (MB/s)",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.background    = element_rect(fill = "#FFFFFF", color = NA),
    panel.background   = element_rect(fill = "#FFFFFF", color = NA),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(color = "#E2E8F0", linewidth = 0.4),
    strip.text         = element_text(face = "bold", size = 11.5, hjust = 0, color = "#0F172A"),
    strip.background   = element_rect(fill = "#F1F5F9", color = NA),
    plot.title         = element_text(face = "bold", size = 13.5, color = "#0F172A"),
    plot.subtitle      = element_text(size = 9.0, color = "#475569", margin = margin(b = 8)),
    axis.text.y        = element_text(color = "#1E293B", face = "bold", size = 9.2),
    axis.text.x        = element_text(color = "#475569"),
    legend.position    = "top",
    legend.justification = "left",
    legend.text        = element_text(size = 8.8, color = "#1E293B"),
    legend.key.size    = unit(0.42, "cm"),
    plot.margin        = margin(14, 18, 12, 12)
  )

ggsave(out_png, plot = p, width = 11.5, height = 9.8, dpi = 200, bg = "#FFFFFF")
cat("Wrote benchmark chart to:", out_png, "\n")
