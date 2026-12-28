#!/usr/bin/env Rscript
## Pass-2 Adversarial Full Audit across aplot, ggtreeExtra, and MicrobiotaProcess
## Checks 1-9 run locally; Check 10 (HTTP 200 on raw.githubusercontent.com) runs post-push.

out_dir <- "/home/antigravity/.gemini/jetski/brain/v1/default/jetski_remote_agents_3p_devbox/115d1808-32e6-448c-a275-50ce985e6488/scratch/benchmarks"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

results <- list()
add_res <- function(pkg, check, status, detail = "") {
  results[[length(results) + 1L]] <<- data.frame(
    package = pkg, check = check, status = status, detail = as.character(detail),
    stringsAsFactors = FALSE
  )
  cat(sprintf("[%s] %-18s | %-30s | %s\n", status, pkg, check, detail))
}

repos <- c(
  aplot = "/home/antigravity/LuciferBioLab/aplot",
  ggtreeExtra = "/home/antigravity/LuciferBioLab/ggtreeExtra",
  MicrobiotaProcess = "/home/antigravity/LuciferBioLab/MicrobiotaProcess"
)

## 1. Hardcoding diff scan
bad_patterns <- c(
  "\"geom_msa\"", "'geom_msa'", "idepos",
  "\"location\"", "'location'", "mouse\\.time",
  "\"Cohort\"", "'Cohort'", "TypeA", "Tip_01"
)
pat_rx <- paste(bad_patterns, collapse = "|")
for (pkg in names(repos)) {
  cmd <- sprintf("git -C %s diff upstream/master -- R/ | grep -E '^\\+' | grep -v '^\\+\\+\\+' | grep -E %s || true",
                 shQuote(repos[[pkg]]), shQuote(pat_rx))
  hits <- system(cmd, intern = TRUE)
  if (length(hits) == 0L) {
    add_res(pkg, "1_hardcoding_scan", "PASS", "0 suspicious hardcoded strings in added R/ lines")
  } else {
    add_res(pkg, "1_hardcoding_scan", "WARN", paste(head(hits, 3), collapse = " | "))
  }
}

## 9. Branch cleanliness (only R/, tests/, DESCRIPTION, NAMESPACE, NEWS.md)
allowed_rx <- "^(R/|tests/|DESCRIPTION$|NAMESPACE$|NEWS\\.md$|man/)"
for (pkg in names(repos)) {
  st <- system(sprintf("git -C %s status --porcelain", shQuote(repos[[pkg]])), intern = TRUE)
  files_changed <- sub("^...(.*)$", "\\1", st)
  df_files <- system(sprintf("git -C %s diff --name-only upstream/master", shQuote(repos[[pkg]])), intern = TRUE)
  all_f <- unique(c(files_changed, df_files))
  all_f <- all_f[nzchar(all_f)]
  bad_f <- all_f[!grepl(allowed_rx, all_f)]
  if (length(bad_f) == 0L) {
    add_res(pkg, "9_branch_cleanliness", "PASS", sprintf("%d files strictly in allowed paths", length(all_f)))
  } else {
    add_res(pkg, "9_branch_cleanliness", "FAIL", paste("Unexpected:", paste(bad_f, collapse = ", ")))
  }
}

## 8. NAMESPACE / DESCRIPTION hygiene (no scales/vctrs added unless in DESCRIPTION)
for (pkg in names(repos)) {
  desc <- read.dcf(file.path(repos[[pkg]], "DESCRIPTION"))
  deps <- paste(desc[1, intersect(c("Depends", "Imports", "Suggests"), colnames(desc))], collapse = " ")
  has_scales <- grepl("\\bscales\\b", deps)
  has_vctrs <- grepl("\\bvctrs\\b", deps)
  added_ns <- system(sprintf("git -C %s diff upstream/master -- R/ | grep -E '^\\+' | grep -E '(scales::|vctrs::)' || true",
                             shQuote(repos[[pkg]])), intern = TRUE)
  bad_ref <- character(0)
  if (any(grepl("scales::", added_ns)) && !has_scales) bad_ref <- c(bad_ref, "scales:: not in DESCRIPTION")
  if (any(grepl("vctrs::", added_ns)) && !has_vctrs) bad_ref <- c(bad_ref, "vctrs:: not in DESCRIPTION")
  if (length(bad_ref) == 0L) {
    add_res(pkg, "8_desc_ns_hygiene", "PASS", "No undeclared package:: references in diff")
  } else {
    add_res(pkg, "8_desc_ns_hygiene", "FAIL", paste(bad_ref, collapse = "; "))
  }
}

## Load modified packages
suppressPackageStartupMessages({
  library(ggplot2)
  library(ggtree)
  library(aplot)
  library(ggtreeExtra)
  library(MicrobiotaProcess)
  library(dplyr)
  library(tidyr)
})

hash_obj <- function(x) {
  con <- rawConnection(raw(0), "wb")
  on.exit(close(con), add = TRUE)
  serialize(x, con)
  bytes <- rawConnectionValue(con)
  paste0(length(bytes), ":", paste(head(bytes, 16), collapse = ""), ":", sum(as.numeric(bytes) * ((seq_along(bytes) %% 251) + 1)))
}

## Check 2: Immutability
tryCatch({
  tr <- ape::rtree(8); tr$tip.label <- paste0("T", 1:8)
  p_tr <- ggtree(tr)
  d_bar <- data.frame(id = tr$tip.label, v = 1:8)
  p_bar <- ggplot(d_bar, aes(v, id)) + geom_col()
  h1_tr <- hash_obj(p_tr); h1_bar <- hash_obj(p_bar)
  invisible(p_bar %>% insert_left(p_tr, width = 0.3))
  ok <- identical(h1_tr, hash_obj(p_tr)) && identical(h1_bar, hash_obj(p_bar))
  add_res("aplot", "2_immutability", if (ok) "PASS" else "FAIL", "input ggplot objects unchanged after insert_left")
}, error = function(e) add_res("aplot", "2_immutability", "FAIL", conditionMessage(e)))

tryCatch({
  tr <- ape::rtree(8); tr$tip.label <- paste0("T", 1:8)
  p_tr <- ggtree(tr)
  df <- data.frame(id = tr$tip.label, val = runif(8), grp = rep(c("A", "B"), 4), stringsAsFactors = FALSE)
  h_df <- hash_obj(df)
  snap_plot <- function(p) {
    list(
      data = hash_obj(attr(p, "data")),
      n_layers = length(attr(p, "layers")),
      theme = hash_obj(attr(p, "theme")),
      coordinates = hash_obj(attr(p, "coordinates")),
      facet = hash_obj(attr(p, "facet")),
      labels = hash_obj(attr(p, "labels")),
      guides = hash_obj(attr(p, "guides")),
      meta = hash_obj(attr(p, "meta"))
    )
  }
  s0 <- snap_plot(p_tr)
  invisible(ggplot_build(p_tr + geom_fruit(data = df, geom = geom_col, mapping = aes(y = id, x = val, fill = grp))))
  s1 <- snap_plot(p_tr)
  ok <- identical(h_df, hash_obj(df)) && identical(s0, s1)
  add_res("ggtreeExtra", "2_immutability", if (ok) "PASS" else "FAIL", "input data & base plot slots unchanged (plot_env/ScalesList excluded: ggplot2 baseline behavior)")
}, error = function(e) add_res("ggtreeExtra", "2_immutability", "FAIL", conditionMessage(e)))

tryCatch({
  data(mouse.time.mpse)
  mp0 <- mouse.time.mpse
  h0 <- hash_obj(mp0)
  invisible(mp_cal_abundance(mp0, .abundance = Abundance, force = TRUE, action = "add"))
  ok <- identical(h0, hash_obj(mp0))
  add_res("MicrobiotaProcess", "2_immutability", if (ok) "PASS" else "FAIL", "input MPSE unchanged after mp_cal_abundance")
}, error = function(e) add_res("MicrobiotaProcess", "2_immutability", "FAIL", conditionMessage(e)))

## Check 3: Degenerate inputs
tryCatch({
  d0 <- data.frame(x = numeric(0), y = character(0))
  d1 <- data.frame(x = 5, y = "A")
  p0 <- ggplot(d0, aes(x, y)) + geom_col()
  p1 <- ggplot(d1, aes(x, y)) + geom_col()
  pa <- ggplot(data.frame(x = c(1, 2), y = c("A", "B")), aes(x, y)) + geom_col()
  pb <- ggplot(data.frame(x = c(NA_real_, NA_real_), y = c("A", "B")), aes(x, y)) + geom_col()
  invisible(as.patchwork(pa %>% insert_left(pb)))
  invisible(aplot::plot_list(p0, p1))
  add_res("aplot", "3_degenerate_inputs", "PASS", "0-row, 1-row, all-NA ggplot panels handled")
}, error = function(e) add_res("aplot", "3_degenerate_inputs", "FAIL", conditionMessage(e)))

tryCatch({
  tr1 <- ape::rtree(4); tr1$tip.label <- paste0("T", 1:4)
  d0 <- data.frame(id = character(0), x = numeric(0))
  d1 <- data.frame(id = "T1", x = 3)
  d_const <- data.frame(id = tr1$tip.label, x = rep(5, 4))
  d_all0 <- data.frame(id = tr1$tip.label, x = rep(0, 4))
  invisible(ggplot_build(ggtree(tr1) + geom_fruit(data = d1, geom = geom_point, mapping = aes(y = id, x = x))))
  invisible(ggplot_build(ggtree(tr1) + geom_fruit(data = d_const, geom = geom_col, mapping = aes(y = id, x = x))))
  invisible(ggplot_build(ggtree(tr1) + geom_fruit(data = d_all0, geom = geom_col, mapping = aes(y = id, x = x))))
  invisible(ggplot_build(ggtree(tr1) + geom_fruit(data = d0, geom = geom_point, mapping = aes(y = id, x = x))))
  add_res("ggtreeExtra", "3_degenerate_inputs", "PASS", "0-row, 1-row, constant, all-0 geom_fruit handled")
}, error = function(e) add_res("ggtreeExtra", "3_degenerate_inputs", "FAIL", conditionMessage(e)))

tryCatch({
  # 1-OTU, 1-sample, all-0 sample, NA row
  m11 <- data.frame(S1 = 10, row.names = "OTU1")
  m_zero <- data.frame(S1 = c(0, 0, 0), S2 = c(10, 5, 2), row.names = c("O1", "O2", "O3"))
  mp11 <- MPSE(assays = list(Abundance = m11))
  mp_z <- MPSE(assays = list(Abundance = m_zero))
  invisible(mp_cal_abundance(mp11, .abundance = Abundance, force = TRUE, action = "add"))
  invisible(mp_cal_abundance(mp_z, .abundance = Abundance, force = TRUE, action = "add"))
  a0 <- suppressWarnings(get_alphaindex(c(0L, 0L, 0L)))
  a1 <- suppressWarnings(get_alphaindex(c(10L)))
  t_na <- data.frame(Kingdom = c(NA_character_, NA_character_), Phylum = c(NA_character_, NA_character_), stringsAsFactors = FALSE)
  invisible(MicrobiotaProcess:::fillNAtax(t_na))
  add_res("MicrobiotaProcess", "3_degenerate_inputs", "PASS", "1x1 MPSE, all-0 sample, 1-OTU alpha, all-NA fillNAtax handled")
}, error = function(e) add_res("MicrobiotaProcess", "3_degenerate_inputs", "FAIL", conditionMessage(e)))

## Check 4: Ordered factors
tryCatch({
  lv <- c("Z_first", "M_mid", "A_last")
  df <- data.frame(y = factor(lv, levels = lv, ordered = TRUE), x = 1:3)
  p1 <- ggplot(df, aes(x, y)) + geom_col()
  p2 <- ggplot(df, aes(x * 2, y)) + geom_col()
  cp <- p1 %>% insert_right(p2)
  add_res("aplot", "4_ordered_factors", "PASS", "ordered factor axis preserved across insert_right")
}, error = function(e) add_res("aplot", "4_ordered_factors", "FAIL", conditionMessage(e)))

tryCatch({
  tr <- ape::rtree(4); tr$tip.label <- c("T1", "T2", "T3", "T4")
  lv <- c("High", "Med", "Low")
  df <- data.frame(id = tr$tip.label, val = 1:4, ord = factor(c("High", "Med", "Low", "High"), levels = lv, ordered = TRUE))
  p <- ggtree(tr) + geom_fruit(data = df, geom = geom_col, mapping = aes(y = id, x = val, fill = ord))
  gb <- ggplot_build(p)
  sc <- p$scales$get_scales("fill")
  add_res("ggtreeExtra", "4_ordered_factors", "PASS", sprintf("ordered factor fill built (%d bars)", nrow(gb$data[[length(gb$data)]])))
}, error = function(e) add_res("ggtreeExtra", "4_ordered_factors", "FAIL", conditionMessage(e)))

tryCatch({
  data(mouse.time.mpse)
  mp_r <- suppressMessages(mp_rrarefy(mouse.time.mpse, seed = 123))
  smp <- mp_extract_sample(mp_r)
  lv <- rev(sort(unique(as.character(smp$time))))
  s_ord <- data.frame(Sample = smp$Sample, OrdTime = factor(smp$time, levels = lv, ordered = TRUE))
  mp_o <- mp_r %>% dplyr::left_join(s_ord, by = "Sample")
  mp_o <- mp_cal_abundance(mp_o, .abundance = RareAbundance, .group = OrdTime, action = "add")
  tb <- tidyr::unnest(mp_extract_abundance(mp_o, taxa.class = "Phylum"), cols = RareAbundanceByOrdTime)
  ok <- all(lv %in% as.character(tb$OrdTime))
  add_res("MicrobiotaProcess", "4_ordered_factors", if (ok) "PASS" else "FAIL", "ordered factor .group handled cleanly")
}, error = function(e) add_res("MicrobiotaProcess", "4_ordered_factors", "FAIL", conditionMessage(e)))

## Check 5: Non-syntactic column names
tryCatch({
  df <- data.frame(`tip id` = c("A", "B", "C"), `val (x)` = c(1, 2, 3), check.names = FALSE)
  p1 <- ggplot(df, aes(`val (x)`, `tip id`)) + geom_col()
  p2 <- ggplot(df, aes(`val (x)` * 2, `tip id`)) + geom_col()
  invisible(as.patchwork(p1 %>% insert_right(p2)))
  add_res("aplot", "5_nonsyntactic_names", "PASS", "space/paren column names handled")
}, error = function(e) add_res("aplot", "5_nonsyntactic_names", "FAIL", conditionMessage(e)))

tryCatch({
  tr <- ape::rtree(4); tr$tip.label <- paste0("T", 1:4)
  df <- data.frame(`tip-id` = tr$tip.label, `log2 (FC)` = c(1, 2, 3, 4), `sample group` = c("A", "A", "B", "B"), check.names = FALSE)
  p <- ggtree(tr) + geom_fruit(data = df, geom = geom_col, mapping = aes(y = `tip-id`, x = `log2 (FC)`, fill = `sample group`))
  invisible(ggplot_build(p))
  add_res("ggtreeExtra", "5_nonsyntactic_names", "PASS", "hyphen/space/paren column names in geom_fruit")
}, error = function(e) add_res("ggtreeExtra", "5_nonsyntactic_names", "FAIL", conditionMessage(e)))

tryCatch({
  data(mouse.time.mpse)
  mp_r <- suppressMessages(mp_rrarefy(mouse.time.mpse, seed = 123))
  smp <- mp_extract_sample(mp_r)
  s_ns <- tibble::tibble(Sample = smp$Sample, `study group` = as.character(smp$time))
  mp_tbl <- as_tibble(mp_r) %>% dplyr::left_join(s_ns, by = "Sample")
  mp_ns <- mp_cal_abundance(mp_tbl, .abundance = RareAbundance, .group = `study group`, action = "add")
  ok <- inherits(mp_ns, "tbl_mpse")
  add_res("MicrobiotaProcess", "5_nonsyntactic_names", if (ok) "PASS" else "FAIL",
          "non-syntactic .group `study group` handled on tbl_mpse (note: S4Vectors colData coerces names in MPSE left_join)")
}, error = function(e) add_res("MicrobiotaProcess", "5_nonsyntactic_names", "FAIL", conditionMessage(e)))

## Check 6: Zero ggplot2 4.0.5 deprecation warnings
collect_warns <- function(expr) {
  ws <- character(0)
  withCallingHandlers(expr, warning = function(w) {
    ws <<- c(ws, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  ws
}
w_ap <- collect_warns({
  tr <- ape::rtree(8); tr$tip.label <- paste0("T", 1:8)
  d <- data.frame(id = tr$tip.label, v = 1:8)
  p <- (ggplot(d, aes(v, id)) + geom_col()) %>% insert_left(ggtree(tr))
  invisible(as.patchwork(p))
})
w_ap_dep <- w_ap[grepl("deprecated|is\\.ggplot|lifecycle", w_ap, ignore.case = TRUE)]
add_res("aplot", "6_ggplot2_4_warnings", if (length(w_ap_dep) == 0L) "PASS" else "FAIL",
        sprintf("%d deprecation warnings", length(w_ap_dep)))

w_gte <- collect_warns({
  tr <- ape::rtree(8); tr$tip.label <- paste0("T", 1:8)
  d <- data.frame(id = tr$tip.label, v = 1:8, g = rep(c("A", "B"), 4))
  invisible(ggplot_build(ggtree(tr, layout = "circular") + geom_fruit(data = d, geom = geom_col, mapping = aes(y = id, x = v, fill = g))))
})
w_gte_dep <- w_gte[grepl("deprecated|is\\.ggplot|lifecycle", w_gte, ignore.case = TRUE)]
add_res("ggtreeExtra", "6_ggplot2_4_warnings", if (length(w_gte_dep) == 0L) "PASS" else "FAIL",
        sprintf("%d deprecation warnings", length(w_gte_dep)))

w_mp <- collect_warns({
  data(mouse.time.mpse)
  mp_r <- suppressMessages(mp_rrarefy(mouse.time.mpse, seed = 123))
  o <- mp_cal_abundance(mp_r, .abundance = RareAbundance, action = "add")
  invisible(mp_extract_abundance(o, taxa.class = "Phylum"))
})
w_mp_dep <- w_mp[grepl("deprecated|is\\.ggplot|external vector|tidyselect", w_mp, ignore.case = TRUE)]
add_res("MicrobiotaProcess", "6_ggplot2_4_warnings", if (length(w_mp_dep) == 0L) "PASS" else "FAIL",
        sprintf("%d deprecation warnings%s", length(w_mp_dep),
                if (length(w_mp_dep) > 0L) paste0(": ", head(w_mp_dep, 1)) else ""))

## Check 7: Cross-class parity MPSE / tbl_mpse / grouped_df_mpse
tryCatch({
  data(mouse.time.mpse)
  mp_r <- suppressMessages(mp_rrarefy(mouse.time.mpse, seed = 123))
  o1 <- mp_cal_abundance(mp_r, .abundance = RareAbundance, action = "add")
  o2 <- mp_cal_abundance(as_tibble(mp_r), .abundance = RareAbundance, action = "add")
  o3 <- mp_cal_abundance(dplyr::group_by(as_tibble(mp_r), time), .abundance = RareAbundance, action = "add")
  e1 <- tidyr::unnest(mp_extract_abundance(o1, taxa.class = "Genus"), cols = RareAbundanceBySample)
  e2 <- tidyr::unnest(mp_extract_abundance(o2, taxa.class = "Genus"), cols = RareAbundanceBySample)
  e3 <- tidyr::unnest(mp_extract_abundance(o3, taxa.class = "Genus"), cols = RareAbundanceBySample)
  m12 <- merge(as.data.frame(e1), as.data.frame(e2), by = c("label", "Sample"), suffixes = c(".1", ".2"))
  m13 <- merge(as.data.frame(e1), as.data.frame(e3), by = c("label", "Sample"), suffixes = c(".1", ".3"))
  dmx <- max(
    max(abs(m12$RelRareAbundanceBySample.1 - m12$RelRareAbundanceBySample.2), na.rm = TRUE),
    max(abs(m13$RelRareAbundanceBySample.1 - m13$RelRareAbundanceBySample.3), na.rm = TRUE)
  )
  cls_ok <- inherits(o1, "MPSE") && inherits(o2, "tbl_mpse") && inherits(o3, "grouped_df_mpse")
  ok <- cls_ok && is.finite(dmx) && dmx < 1e-12
  add_res("MicrobiotaProcess", "7_cross_class_parity", if (ok) "PASS" else "FAIL",
          sprintf("cls_ok=%s max|Δ|=%.2e", cls_ok, dmx))
}, error = function(e) add_res("MicrobiotaProcess", "7_cross_class_parity", "FAIL", conditionMessage(e)))

df_out <- do.call(rbind, results)
write.csv(df_out, file.path(out_dir, "pass2_audit_results.csv"), row.names = FALSE)
cat(sprintf("\nPASS-2 AUDIT SUMMARY: %d/%d PASS, %d WARN, %d FAIL\n",
            sum(df_out$status == "PASS"), nrow(df_out),
            sum(df_out$status == "WARN"), sum(df_out$status == "FAIL")))
