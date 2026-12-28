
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
  bytes <- suppressWarnings(as.numeric(sub("^([0-9]+).*", "\1", lines)))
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
