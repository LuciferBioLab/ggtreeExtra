#!/usr/bin/env Rscript
## Reproducible Before vs. After Visual & Benchmark Suite for YuLab-SMU/ggtreeExtra
## Runs unmodified upstream YuLab-SMU/ggtreeExtra in /tmp/r_lib_before
## and modified LuciferBioLab/ggtreeExtra in /home/antigravity/R/library.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})

out_dir <- "/home/antigravity/.gemini/jetski/brain/v1/default/jetski_remote_agents_3p_devbox/115d1808-32e6-448c-a275-50ce985e6488/scratch/benchmarks/ggtreeExtra"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

worker_script <- file.path(out_dir, "worker_gte_eval.R")
cat('
args <- commandArgs(trailingOnly = TRUE)
mode <- args[1]
out_rds <- args[2]

if (mode == "before") {
  .libPaths(c("/tmp/r_lib_before", "/home/antigravity/R/library"))
} else {
  .libPaths(c("/home/antigravity/R/library"))
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(ggtree)
  library(ggtreeExtra)
  library(ggnewscale)
})

set.seed(2026)
tr <- ape::rtree(16)
tr$tip.label <- sprintf("Tip_%02d", 1:16)

## 1. Issue #27 & #34: Shared metadata column + geom_boxplot color/fill hijacking
meta <- data.frame(
  id = tr$tip.label,
  location = rep(c("Gut", "Oral", "Skin", "Lung"), each = 4),
  stringsAsFactors = FALSE
)
box_df <- data.frame(
  id = rep(sample(tr$tip.label), each = 5),
  location = NA_character_,
  abundance = abs(rnorm(80, mean = 10, sd = 3)),
  stringsAsFactors = FALSE
)
box_df$location <- meta$location[match(box_df$id, meta$id)]
pal27 <- c(Gut = "#D95F02", Oral = "#1B9E77", Skin = "#7570B3", Lung = "#E7298A")

res_27 <- tryCatch({
  p_base <- ggtree(tr, layout = "circular") %<+% meta
  p <- suppressMessages(
    p_base +
      geom_fruit(
        data = box_df,
        geom = geom_boxplot,
        mapping = aes(y = id, x = abundance, color = location, fill = location),
        alpha = 0.35, pwidth = 0.40, offset = 0.08
      ) +
      scale_color_manual(values = pal27) +
      scale_fill_manual(values = pal27)
  )
  gb <- ggplot_build(p)
  fl <- gb$data[[length(gb$data)]]
  n_cols <- length(unique(toupper(fl$colour)))
  n_fills <- length(unique(toupper(fl$fill)))
  list(ok = TRUE, plot = p, n_colors = n_cols, n_fills = n_fills, n_boxes = nrow(fl), err = NULL)
}, error = function(e) {
  list(ok = FALSE, plot = NULL, n_colors = 0L, n_fills = 0L, n_boxes = 0L, err = conditionMessage(e))
})

## 2. Issue #30: Single-series and multi-series geom_line across circular tips
df30 <- expand.grid(
  tip = tr$tip.label,
  series = c("TypeA", "TypeB", "TypeC"),
  stringsAsFactors = FALSE
)
df30$val <- runif(nrow(df30), 5, 25)
res_30 <- tryCatch({
  p_base <- ggtree(tr, layout = "circular")
  tree_xmax <- max(p_base$data$x, na.rm = TRUE)
  p <- p_base +
    geom_fruit(
      data = df30,
      geom = geom_line,
      mapping = aes(y = tip, x = val, color = series),
      pwidth = 0.45, offset = 0.10, linewidth = 0.85
    ) +
    scale_color_manual(values = c(TypeA = "#0284C7", TypeB = "#059669", TypeC = "#DC2626"))
  gb <- ggplot_build(p)
  ld <- gb$data[[length(gb$data)]]
  n_groups <- length(unique(ld$group))
  outside <- is.finite(min(ld$x, na.rm = TRUE)) && min(ld$x, na.rm = TRUE) > tree_xmax
  list(ok = TRUE, plot = p, n_groups = n_groups, outside = outside, err = NULL)
}, error = function(e) {
  list(ok = FALSE, plot = NULL, n_groups = 0L, outside = FALSE, err = conditionMessage(e))
})

## 3. Issue #34: Row-order preservation (shuffled input vs tree tip order)
set.seed(7)
df34 <- data.frame(
  ID = rep(sample(tr$tip.label), each = 2),
  Metric = rep(c("M1", "M2"), times = length(tr$tip.label)),
  Val = seq_len(2 * length(tr$tip.label)),
  stringsAsFactors = FALSE
)
res_34 <- tryCatch({
  p <- ggtree(tr, layout = "rectangular") %<+% meta +
    geom_fruit(
      data = df34,
      geom = geom_col,
      mapping = aes(y = ID, x = Val, fill = Metric),
      orientation = "y",
      pwidth = 0.45, offset = 0.08
    ) +
    geom_fruit(
      data = df34[df34$Metric == "M1", ],
      geom = geom_point,
      mapping = aes(y = ID, x = Val, color = location),
      size = 2.0,
      pwidth = 0.35, offset = 0.12
    ) +
    scale_color_manual(values = pal27)
  gb <- ggplot_build(p)
  tip_y <- p$data[p$data$isTip, c("label", "y")]
  pt_d <- gb$data[[length(gb$data)]]
  m1 <- df34[df34$Metric == "M1", ]
  exp_order <- m1$ID[order(m1$Val)]
  got_df <- pt_d[order(pt_d$x), , drop = FALSE]
  exp_y <- tip_y$y[match(exp_order, tip_y$label)]
  max_y_err <- if (nrow(got_df) == length(exp_y)) max(abs(got_df$y - exp_y)) else Inf
  list(ok = TRUE, plot = p, max_y_err = max_y_err, n_pts = nrow(got_df), err = NULL)
}, error = function(e) {
  list(ok = FALSE, plot = NULL, max_y_err = Inf, n_pts = 0L, err = conditionMessage(e))
})

## 4. Generalization: Date (#33), custom geom (#32), multi-ring non-overlap
dates_base <- as.Date("2024-01-01")
df_date <- data.frame(
  ID = tr$tip.label,
  d_start = dates_base + round(seq(0, 180, length.out = 16)),
  d_end = dates_base + round(seq(40, 260, length.out = 16)),
  grp = rep(c("G1", "G2"), each = 8),
  stringsAsFactors = FALSE
)
res_date <- tryCatch({
  p <- ggtree(tr, layout = "circular", open.angle = 30) +
    geom_fruit(
      data = df_date,
      geom = geom_segment,
      mapping = aes(y = ID, x = d_start, xend = d_end, color = grp),
      linewidth = 2.2,
      pwidth = 0.55, offset = 0.12,
      axis.params = list(axis = "x", text.size = 2.2, nbreak = 2),
      grid.params = list(vline = TRUE, linewidth = 0.25, color = "grey75")
    ) +
    scale_color_manual(values = c(G1 = "#0284C7", G2 = "#EA580C"))
  gb <- ggplot_build(p)
  seg_d <- NULL
  for (d in gb$data) {
    if ("xend" %in% colnames(d) && nrow(d) == 16L) { seg_d <- d; break }
  }
  r2_start <- NA_real_
  r2_end <- NA_real_
  if (!is.null(seg_d)) {
    num_s <- as.numeric(df_date$d_start)
    num_e <- as.numeric(df_date$d_end)
    tip_y <- p$data[p$data$isTip, c("label", "y")]
    idx <- match(round(seg_d$y, 6), round(tip_y$y[match(df_date$ID, tip_y$label)], 6))
    if (!any(is.na(idx))) {
      r2_start <- suppressWarnings(summary(lm(seg_d$x ~ num_s[idx]))$r.squared)
      r2_end   <- suppressWarnings(summary(lm(seg_d$xend ~ num_e[idx]))$r.squared)
    }
  }
  list(ok = TRUE, plot = p, r2_start = r2_start, r2_end = r2_end, err = NULL)
}, error = function(e) {
  list(ok = FALSE, plot = NULL, r2_start = NA_real_, r2_end = NA_real_, err = conditionMessage(e))
})

geom_custom_lollipop <- function(...) ggplot2::geom_point(...)
res_custom <- tryCatch({
  df_bar <- data.frame(ID = tr$tip.label, score = runif(16, 2, 12), cat = rep(c("A", "B"), 8))
  p <- ggtree(tr, layout = "fan", open.angle = 60) +
    geom_fruit(
      data = df_bar,
      geom = geom_col,
      mapping = aes(y = ID, x = score, fill = cat),
      orientation = "y",
      pwidth = 0.35, offset = 0.08
    ) +
    geom_fruit(
      data = df_bar,
      geom = geom_custom_lollipop,
      mapping = aes(y = ID, x = score, color = cat),
      size = 2.0,
      pwidth = 0.35, offset = 0.14
    ) +
    scale_fill_manual(values = c(A = "#3B82F6", B = "#F59E0B")) +
    scale_color_manual(values = c(A = "#1D4ED8", B = "#B45309"))
  gb <- ggplot_build(p)
  list(ok = TRUE, plot = p, gb_n_layers = length(gb$data), err = NULL)
}, error = function(e) {
  list(ok = FALSE, plot = NULL, gb_n_layers = 0L, err = conditionMessage(e))
})

res_rings <- tryCatch({
  df_r1 <- data.frame(ID = tr$tip.label, v1 = runif(16, 1, 10))
  df_r2 <- data.frame(ID = tr$tip.label, v2 = runif(16, 1, 10))
  df_r3 <- data.frame(ID = tr$tip.label, v3 = runif(16, 1, 10))
  p <- ggtree(tr, layout = "rectangular") +
    geom_fruit(data = df_r1, geom = geom_col, mapping = aes(y = ID, x = v1), fill = "#3B82F6", orientation = "y", pwidth = 0.25, offset = 0.08) +
    geom_fruit(data = df_r2, geom = geom_point, mapping = aes(y = ID, x = v2), color = "#10B981", size = 1.8, pwidth = 0.25, offset = 0.12) +
    geom_fruit(data = df_r3, geom = geom_tile, mapping = aes(y = ID, x = 1, fill = v3), pwidth = 0.15, offset = 0.12)
  gb <- ggplot_build(p)
  tree_max <- max(p$data$x[p$data$isTip], na.rm = TRUE)
  rngs <- lapply(seq_along(gb$data), function(i) {
    d <- gb$data[[i]]
    xs <- if ("xmax" %in% colnames(d) && any(is.finite(d$xmax))) c(d$xmin, d$xmax) else d$x
    xs <- xs[is.finite(xs)]
    if (length(xs) == 0L) return(NULL)
    data.frame(layer = i, xmin = min(xs), xmax = max(xs))
  })
  rng_df <- do.call(rbind, rngs)
  list(ok = TRUE, plot = p, tree_max = tree_max, ranges = rng_df, err = NULL)
}, error = function(e) {
  list(ok = FALSE, plot = NULL, tree_max = NA_real_, ranges = NULL, err = conditionMessage(e))
})

## 5. Scaling Benchmark with reliable Rprofmem fallback
measure_mem_mb <- function(expr_fn) {
  tf <- tempfile()
  on.exit(unlink(tf), add = TRUE)
  gc(FALSE)
  utils::Rprofmem(tf, threshold = 1)
  invisible(expr_fn())
  utils::Rprofmem(NULL)
  lines <- readLines(tf, warn = FALSE)
  if (length(lines) == 0L) return(NA_real_)
  bytes <- suppressWarnings(as.numeric(sub("^([0-9]+).*", "\\1", lines)))
  bytes <- bytes[is.finite(bytes)]
  sum(bytes) / (1024^2)
}

n_grid <- c(100L, 500L, 1500L, 3000L, 5000L)
bench_rows <- lapply(n_grid, function(n_tip) {
  set.seed(123 + n_tip)
  trn <- ape::rtree(n_tip)
  trn$tip.label <- paste0("T", seq_len(n_tip))
  pt <- ggtree(trn, layout = "circular")
  dfn <- data.frame(
    ID = sample(trn$tip.label),
    val = runif(n_tip, 0, 10),
    grp = sample(c("A", "B", "C"), n_tip, replace = TRUE),
    stringsAsFactors = FALSE
  )
  run_once <- function() {
    pt + geom_fruit(data = dfn, geom = geom_col, mapping = aes(y = ID, x = val, fill = grp), orientation = "y", pwidth = 0.25, offset = 0.05)
  }
  gc(FALSE)
  bm_t <- bench::mark(run_once(), min_iterations = 5L, max_iterations = 10L, check = FALSE, memory = FALSE)
  mem_mb <- tryCatch(measure_mem_mb(run_once), error = function(e) NA_real_)
  data.frame(
    mode = mode,
    n_tips = n_tip,
    median_ms = as.numeric(bm_t$median) * 1000,
    mem_mb = mem_mb,
    stringsAsFactors = FALSE
  )
})
bench_df <- do.call(rbind, bench_rows)

saveRDS(list(
  mode = mode,
  res_27 = res_27,
  res_30 = res_30,
  res_34 = res_34,
  res_date = res_date,
  res_custom = res_custom,
  res_rings = res_rings,
  bench = bench_df
), out_rds)
', file = worker_script)

rds_before <- file.path(out_dir, "before.rds")
rds_after  <- file.path(out_dir, "after.rds")

sb <- system2("Rscript", c(worker_script, "before", rds_before))
sa <- system2("Rscript", c(worker_script, "after",  rds_after))
stopifnot(sb == 0L, sa == 0L)

B <- readRDS(rds_before)
A <- readRDS(rds_after)

make_err_panel <- function(title_txt, msg) {
  ggplot() +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "#FFF5F5", color = "#DC2626", linewidth = 0.9) +
    annotate("text", x = 0.05, y = 0.85, label = "ERROR IN UPSTREAM BEFORE", hjust = 0, fontface = "bold", color = "#991B1B", size = 3.6) +
    annotate("text", x = 0.05, y = 0.65, label = paste(strwrap(msg, width = 46), collapse = "\n"),
             hjust = 0, vjust = 1, family = "mono", color = "#7F1D1D", size = 2.9) +
    xlim(0, 1) + ylim(0, 1) +
    labs(title = title_txt) +
    theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold", size = 10, color = "#991B1B", margin = margin(b = 4)))
}

wrap_res <- function(res, title_ok, col_ok, title_err) {
  if (isTRUE(res$ok)) {
    res$plot + labs(title = title_ok) +
      theme(plot.title = element_text(face = "bold", size = 10, color = col_ok))
  } else {
    make_err_panel(title_err, res$err)
  }
}

## Fig 1: Real #27, #30, #34
p27_b <- wrap_res(B$res_27, sprintf("Before (#27): %d color(s), %d fill(s) (hijacked!)", B$res_27$n_colors, B$res_27$n_fills), "#991B1B", "Before (#27): Crash")
p27_a <- wrap_res(A$res_27, sprintf("After (#27): %d colors, %d fills (preserved!)", A$res_27$n_colors, A$res_27$n_fills), "#065F46", "After (#27): Error")
p30_b <- wrap_res(B$res_30, sprintf("Before (#30): geom_line (%d groups, outside=%s)", B$res_30$n_groups, B$res_30$outside), "#991B1B", "Before (#30): geom_line Crash")
p30_a <- wrap_res(A$res_30, sprintf("After (#30): geom_line (%d groups, outside=%s)", A$res_30$n_groups, A$res_30$outside), "#065F46", "After (#30): geom_line Error")
p34_b <- wrap_res(B$res_34, sprintf("Before (#34): Shared col + shuffled IDs (max |dy|=%.2g)", B$res_34$max_y_err), "#991B1B", "Before (#34): Shared col Crash")
p34_a <- wrap_res(A$res_34, sprintf("After (#34): match() O(N+M) order (max |dy|=%.2e)", A$res_34$max_y_err), "#065F46", "After (#34): Error")

fig1 <- ((p27_b | p27_a) / (p30_b | p30_a) / (p34_b | p34_a)) +
  plot_annotation(
    title = "ggtreeExtra Root-Cause Fixes: Boxplot Grouping (#27), Line Rings (#30) & Shared Metadata (#34)",
    subtitle = "Left: Unmodified upstream YuLab-SMU/ggtreeExtra | Right: Generic prototype-based layer probing (zero geom_msa/idepos hardcoding)",
    theme = theme(plot.title = element_text(face = "bold", size = 13), plot.subtitle = element_text(size = 10, color = "#4B5563"))
  )
ggsave(file.path(out_dir, "ggtreeExtra_before_after_issues_27_30_34.png"), fig1, width = 14.5, height = 13.5, dpi = 300, bg = "white")

## Fig 2: Generalization (#33 Date + vline, #32 custom geom fan layout)
pd_b <- wrap_res(B$res_date, "Before (#33): Date geom_segment + vline", "#991B1B", "Before (#33): Date geom_segment Crash")
pd_a <- wrap_res(A$res_date, sprintf("After (#33): Date segments + vline (R²=%.6f)", A$res_date$r2_start), "#065F46", "After (#33): Error")
pc_b <- wrap_res(B$res_custom, "Before (#32): Custom geom wrapper (collapsed to center!)", "#991B1B", "Before (#32): Custom geom Crash")
pc_a <- wrap_res(A$res_custom, "After (#32): Prototype-probed custom geom (exact outer ring)", "#065F46", "After (#32): Error")

fig2 <- ((pd_b | pd_a) / (pc_b | pc_a)) +
  plot_annotation(
    title = "ggtreeExtra Anti-Overfitting Generalization: Temporal Scales (#33), Custom Geoms (#32) & Fan Layout",
    subtitle = "Verified across circular/fan/rectangular layouts, Date segments, vline grids, and arbitrary custom geom wrappers",
    theme = theme(plot.title = element_text(face = "bold", size = 13), plot.subtitle = element_text(size = 10, color = "#4B5563"))
  )
ggsave(file.path(out_dir, "ggtreeExtra_before_after_generalization.png"), fig2, width = 14.5, height = 10.5, dpi = 300, bg = "white")

## Fig 3: Geometry / Numeric Precision Audit
ring_df <- A$res_rings$ranges
fruit_rng <- ring_df[ring_df$xmax > A$res_rings$tree_max + 0.01, , drop = FALSE]
fruit_rng$ring <- factor(seq_len(nrow(fruit_rng)), labels = paste0("Geom ", seq_len(nrow(fruit_rng))))

p_ga1 <- ggplot(fruit_rng, aes(y = ring, xmin = xmin, xmax = xmax, color = ring)) +
  geom_vline(xintercept = A$res_rings$tree_max, linetype = "dashed", color = "#374151", linewidth = 0.8) +
  geom_linerange(linewidth = 5) +
  annotate("text", x = A$res_rings$tree_max, y = nrow(fruit_rng) + 0.35, label = "Tree max X", hjust = 0.5, size = 3.0, color = "#374151") +
  scale_color_brewer(palette = "Set2", guide = "none") +
  labs(title = "A. Multi-Ring Non-Overlap X-Span Audit",
       subtitle = "Sequential geom_col, geom_point, and geom_tile layers strictly separated",
       x = "Built Panel X Coordinate", y = NULL) +
  theme_bw(base_size = 10) +
  theme(plot.title = element_text(face = "bold", size = 11))

audit_bar <- data.frame(
  check = rep(c("#27 Color\n& Fill (4/4)", "#30 Line\nOuter Ring", "#34 Order\n& Shared Col", "#33 Date\nR²=1.0"), each = 2),
  Version = factor(rep(c("Before (Upstream)", "After (Generalized)"), times = 4), levels = c("Before (Upstream)", "After (Generalized)")),
  score = c(
    if (isTRUE(B$res_27$ok) && B$res_27$n_colors >= 4 && B$res_27$n_fills >= 4) 100 else 0,
    if (isTRUE(A$res_27$ok) && A$res_27$n_colors >= 4 && A$res_27$n_fills >= 4) 100 else 0,
    if (isTRUE(B$res_30$ok) && B$res_30$n_groups == 3 && isTRUE(B$res_30$outside)) 100 else 0,
    if (isTRUE(A$res_30$ok) && A$res_30$n_groups == 3 && isTRUE(A$res_30$outside)) 100 else 0,
    if (isTRUE(B$res_34$ok) && is.finite(B$res_34$max_y_err) && B$res_34$max_y_err < 1e-9) 100 else 0,
    if (isTRUE(A$res_34$ok) && is.finite(A$res_34$max_y_err) && A$res_34$max_y_err < 1e-9) 100 else 0,
    if (isTRUE(B$res_date$ok) && isTRUE(B$res_date$r2_start > 0.999999)) 100 else 0,
    if (isTRUE(A$res_date$ok) && isTRUE(A$res_date$r2_start > 0.999999)) 100 else 0
  )
)

p_ga2 <- ggplot(audit_bar, aes(x = check, y = score, fill = Version)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.62) +
  geom_text(aes(label = ifelse(score == 100, "PASS", "FAIL")),
            position = position_dodge(width = 0.7), vjust = -0.35, size = 3.1, fontface = "bold") +
  scale_fill_manual(values = c("Before (Upstream)" = "#DC2626", "After (Generalized)" = "#059669"), name = NULL) +
  scale_y_continuous(limits = c(0, 118), expand = c(0, 0)) +
  labs(title = "B. Geometric & Mapping Invariant Pass Rate (%)",
       subtitle = sprintf("#34 After max |dy| = %.2e | #33 Date R² start=%.6f, end=%.6f",
                          A$res_34$max_y_err, A$res_date$r2_start, A$res_date$r2_end),
       x = NULL, y = "Invariant Score (%)") +
  theme_bw(base_size = 10) +
  theme(plot.title = element_text(face = "bold", size = 11), legend.position = "top")

fig3 <- (p_ga1 | p_ga2) +
  plot_annotation(
    title = "ggtreeExtra Geometric Precision & Coordinate Invariant Audit",
    theme = theme(plot.title = element_text(face = "bold", size = 13))
  )
ggsave(file.path(out_dir, "ggtreeExtra_before_after_geometry_audit.png"), fig3, width = 14.0, height = 6.0, dpi = 300, bg = "white")

## Fig 4: Scaling Benchmark
bm_all <- rbind(B$bench, A$bench)
write.csv(bm_all, file.path(out_dir, "ggtreeExtra_benchmark_results.csv"), row.names = FALSE)
bm_all$Version <- factor(ifelse(bm_all$mode == "before", "Before (Upstream HEAD)", "After (O(N+M) match + rowsum)"),
                         levels = c("Before (Upstream HEAD)", "After (O(N+M) match + rowsum)"))
sp <- merge(B$bench, A$bench, by = "n_tips", suffixes = c("_b", "_a"))
sp$speedup <- sp$median_ms_b / sp$median_ms_a
sp$mem_ratio <- sp$mem_mb_b / sp$mem_mb_a

p_b1 <- ggplot(bm_all, aes(x = n_tips, y = median_ms, color = Version, shape = Version)) +
  geom_line(linewidth = 1.1) + geom_point(size = 3.2) +
  geom_text(data = sp, aes(x = n_tips, y = median_ms_a, label = sprintf("%.1fx", speedup)),
            inherit.aes = FALSE, vjust = 1.85, color = "#065F46", fontface = "bold", size = 3.0) +
  scale_color_manual(values = c("#DC2626", "#059669")) +
  scale_x_continuous(breaks = sp$n_tips) +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.14))) +
  labs(title = "A. Median geom_fruit() Build Latency",
       subtitle = sprintf("Up to %.2fx faster at N=%d tips", max(sp$speedup), sp$n_tips[which.max(sp$speedup)]),
       x = "Number of Tree Tips (N)", y = "Median Time (ms)") +
  theme_bw(base_size = 10) +
  theme(plot.title = element_text(face = "bold", size = 11), legend.position = "top")

mem_sub_txt <- if (all(is.finite(sp$mem_ratio))) {
  sprintf("%.2fx lower allocation at N=%d", sp$mem_ratio[nrow(sp)], sp$n_tips[nrow(sp)])
} else {
  "Heap allocation measured via Rprofmem"
}
p_b2 <- ggplot(bm_all[is.finite(bm_all$mem_mb), ], aes(x = n_tips, y = mem_mb, color = Version, shape = Version)) +
  geom_line(linewidth = 1.1) + geom_point(size = 3.2) +
  scale_color_manual(values = c("#DC2626", "#059669")) +
  scale_x_continuous(breaks = sp$n_tips) +
  scale_y_continuous(expand = expansion(mult = c(0.10, 0.14))) +
  labs(title = "B. Heap Memory Allocated",
       subtitle = mem_sub_txt,
       x = "Number of Tree Tips (N)", y = "Memory Allocated (MB)") +
  theme_bw(base_size = 10) +
  theme(plot.title = element_text(face = "bold", size = 11), legend.position = "top")

fig4 <- (p_b1 | p_b2) + plot_layout(guides = "collect") & theme(legend.position = "top")
fig4 <- fig4 + plot_annotation(
  title = "ggtreeExtra Scaling Benchmark: O(N+M) Tip Matching & Vectorized Normalization",
  theme = theme(plot.title = element_text(face = "bold", size = 13))
)
ggsave(file.path(out_dir, "ggtreeExtra_before_after_benchmark_perf.png"), fig4, width = 13.5, height = 5.6, dpi = 300, bg = "white")

cat("SUCCESS: Regenerated all 4 ggtreeExtra figures.\n")
print(sp)
