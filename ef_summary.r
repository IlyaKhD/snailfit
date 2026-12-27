#!/usr/bin/env Rscript
# =====================================================================
#  summarize_ap.R  v2  —  Mean ± SD of action-potential parameters
#  UNIT_COL: "cell_id" | "sweep" | "ap"/"row" | "file" | any column name
#  Excel: install.packages("openxlsx")   (fallback: writexl, then CSV)
# =====================================================================

## ------------------------- 1. SETTINGS ------------------------------
INPUT       <- "d://2020//2026_11_20_0000_AP_results.csv"  # file / folder / vector / data.frame
GROUP_COLS  <- c("condition")   # NULL = pool everything; e.g. c("condition","sweep_number")
UNIT_COL    <- "ap"        # "cell_id" | "sweep" | "ap" ( = each row ) | "file" | column
REPLICATE_HIGHER <- FALSE       # TRUE + unit="ap": repeat sweep/file values on every AP row
OUT_XLSX    <- "AP_summary.xlsx"
DIGITS      <- 2
INCLUDE_RAW <- FALSE
ADD_ALL     <- TRUE
## --------------------------------------------------------------------

expand_input <- function(x) {
  files <- unlist(lapply(x, function(p)
    if (dir.exists(p)) list.files(p, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE) else p),
    use.names = FALSE)
  files <- unique(files[file.exists(files)])
  if (!length(files)) stop("No input CSV found: ", paste(x, collapse = ", "))
  files
}

rbind_fill <- function(dfs) {
  alln <- unique(unlist(lapply(dfs, names), use.names = FALSE))
  do.call(rbind, lapply(dfs, function(d) {
    miss <- setdiff(alln, names(d)); if (length(miss)) d[miss] <- NA; d[alln] }))
}

coerce_types <- function(d) {
  for (nm in names(d)) {
    x <- d[[nm]]
    if (is.character(x)) {
      xt <- trimws(x); u <- unique(xt[!is.na(xt) & xt != ""])
      if (length(u) && all(tolower(u) %in% c("true","false","t","f"))) {
        y <- rep(NA, length(xt))
        y[tolower(xt) %in% c("true","t")]  <- TRUE
        y[tolower(xt) %in% c("false","f")] <- FALSE
        d[[nm]] <- y
      } else if (length(u) && all(grepl("^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$", u))) {
        d[[nm]] <- suppressWarnings(as.numeric(xt))
      }
    }
    if (is.numeric(d[[nm]])) d[[nm]][!is.finite(d[[nm]])] <- NA_real_
  }
  d
}

read_tables <- function(files) {
  coerce_types(rbind_fill(lapply(files, function(f) {
    d <- read.csv(f, stringsAsFactors = FALSE, check.names = FALSE,
                  na.strings = c("", "NA", "NaN", "nan", "None", "null"))
    d$source_file <- basename(f); d })))
}

classify_columns <- function(d, group_cols) {
  nm  <- names(d)
  num <- nm[vapply(d, function(x) is.numeric(x) || is.logical(x), logical(1))]
  ids <- c("filename","source_file","cell_id","condition","path","voltage_channel",
           "current_channel","dvdt_threshold_mV_per_ms","sweep_number","ap_number",
           ".file",".sweep",".unit", group_cols)
  keep <- setdiff(num, ids)
  fl <- keep[grepl("^passive_|^global_", keep) | keep %in% c("total_aps_in_file","total_isis")]
  sw <- keep[grepl("^sweep_isi_|^amp_ratio_|^isi_ratio_", keep) |
               keep %in% c("num_aps_in_sweep","steady_state_current_nA","accommodation_sweep")]
  ap <- setdiff(keep, c(fl, sw))
  ord <- function(x) nm[nm %in% x]
  list(file = ord(fl), sweep = ord(sw), ap = ord(ap))
}

## ---- NEW: resolve the observation unit -----------------------------
resolve_unit <- function(d, unit_col) {
  uc <- tolower(trimws(unit_col))
  if (uc %in% c("ap","aps","row","rows")) {
    d$.unit <- paste0("row", seq_len(nrow(d))); lab <- "AP (row)"; isrow <- TRUE
  } else if (uc %in% c("sweep","sweeps")) {
    d$.unit <- d$.sweep; lab <- "sweep"; isrow <- FALSE
  } else if (uc %in% c("file","files","filename")) {
    d$.unit <- d$.file;  lab <- "file";  isrow <- FALSE
  } else if (unit_col %in% names(d)) {
    d$.unit <- as.character(d[[unit_col]]); lab <- unit_col; isrow <- FALSE
  } else {
    fb <- intersect(c("cell_id","filename","source_file"), names(d))[1]
    warning("UNIT_COL '", unit_col, "' not found - using '", fb, "'.")
    d$.unit <- as.character(d[[fb]]); lab <- fb; isrow <- FALSE
  }
  list(d = d, label = lab, is_row = isrow)
}

key_of   <- function(d, keys) do.call(paste, c(lapply(d[keys], as.character), sep = "\r"))
group_of <- function(d, gc) if (!length(gc)) rep("ALL", nrow(d)) else
  apply(d[, gc, drop = FALSE], 1, function(r) paste(trimws(as.character(r)), collapse = " | "))
row_groups <- function(g, add_all) {
  idx <- split(seq_along(g), g); if (add_all) idx[["ALL (pooled)"]] <- seq_along(g); idx
}

mean_by <- function(d, cols, keys) {
  cols <- intersect(cols, names(d))
  g <- key_of(d, keys); idx <- split(seq_len(nrow(d)), g)
  if (length(idx) == nrow(d)) {                       # fast path: 1 row = 1 unit
    out <- d[, c(keys, cols), drop = FALSE]; rownames(out) <- NULL; return(out)
  }
  out <- d[match(names(idx), g), keys, drop = FALSE]
  if (length(cols)) {
    vals <- lapply(cols, function(cn) {
      v <- as.numeric(d[[cn]])
      vapply(idx, function(ii) { z <- v[ii]; z <- z[!is.na(z)]
                                 if (length(z)) mean(z) else NA_real_ }, numeric(1)) })
    names(vals) <- cols
    out <- cbind(out, as.data.frame(vals, check.names = FALSE))
  }
  rownames(out) <- NULL; out
}

counts_by <- function(d, keys) {
  g <- key_of(d, keys); idx <- split(seq_len(nrow(d)), g)
  out <- d[match(names(idx), g), keys, drop = FALSE]
  out$n_files  <- vapply(idx, function(ii) length(unique(d$.file[ii])),  integer(1))
  out$n_sweeps <- vapply(idx, function(ii) length(unique(d$.sweep[ii])), integer(1))
  out$n_aps    <- vapply(idx, function(ii) length(ii), integer(1))
  rownames(out) <- NULL; out
}

fmt_pm <- function(m, s, digits = 2) {
  f <- function(x) formatC(x, format = "f", digits = digits)
  if (is.na(m)) "n/a" else paste0(f(m), " \u00B1 ", if (is.na(s)) "n/a" else f(s))
}

write_sheets <- function(sheets, file) {
  if (requireNamespace("openxlsx", quietly = TRUE)) {
    wb <- openxlsx::createWorkbook()
    for (nm in names(sheets)) {
      openxlsx::addWorksheet(wb, nm)
      if (nrow(sheets[[nm]])) openxlsx::writeDataTable(wb, nm, sheets[[nm]], tableStyle = "TableStyleLight9")
      else openxlsx::writeData(wb, nm, sheets[[nm]])
      openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(sheets[[nm]])), widths = "auto")
      openxlsx::freezePane(wb, nm, firstRow = TRUE)
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  } else if (requireNamespace("writexl", quietly = TRUE)) {
    writexl::write_xlsx(sheets, file)
  } else {
    warning("Install 'openxlsx' or 'writexl'; writing CSV files instead.")
    for (nm in names(sheets))
      write.csv(sheets[[nm]], sub("\\.xlsx$", paste0("_", nm, ".csv"), file), row.names = FALSE)
  }
}

## --------------------- MAIN -----------------------------------------
summarize_ap <- function(input = INPUT, group_cols = GROUP_COLS, unit_col = UNIT_COL,
                         replicate_higher = REPLICATE_HIGHER, out_xlsx = OUT_XLSX,
                         digits = DIGITS, include_raw = INCLUDE_RAW, add_all = ADD_ALL) {

  d <- if (is.data.frame(input)) coerce_types(input) else read_tables(expand_input(input))
  if (!nrow(d)) stop("Input table is empty.")
  group_cols <- intersect(group_cols, names(d))
  add_all    <- add_all && length(group_cols) > 0

  d$.file  <- if ("filename" %in% names(d)) as.character(d$filename) else as.character(d$source_file)
  d$.sweep <- if ("sweep_number" %in% names(d)) paste(d$.file, d$sweep_number, sep = "\r") else d$.file

  ru <- resolve_unit(d, unit_col); d <- ru$d; unit_lab <- ru$label; unit_is_row <- ru$is_row
  cls <- classify_columns(d, group_cols)
  flags <- names(d)[vapply(d, is.logical, logical(1))]
  for (nm in flags) d[[nm]] <- as.integer(d[[nm]])

  keep_higher <- isTRUE(replicate_higher) && unit_is_row
  if (isTRUE(replicate_higher) && !unit_is_row)
    message("REPLICATE_HIGHER applies only to unit='ap' - ignored.")
  d_file  <- if (keep_higher) d else d[!duplicated(d$.file),  , drop = FALSE]
  d_sweep <- if (keep_higher) d else d[!duplicated(d$.sweep), , drop = FALSE]

  keys <- c(group_cols, ".unit")
  u <- Reduce(function(a, b) merge(a, b, by = keys, all = TRUE, sort = FALSE),
              list(counts_by(d, keys),
                   mean_by(d_file,  cls$file,  keys),
                   mean_by(d_sweep, cls$sweep, keys),
                   mean_by(d,       cls$ap,    keys)))
  u$.group <- group_of(u, group_cols)

  params   <- c(cls$file, cls$sweep, cls$ap)
  level_of <- setNames(rep(c("file","sweep","ap"),
                           c(length(cls$file), length(cls$sweep), length(cls$ap))), params)
  lev_title <- c(file = "Passive / file level", sweep = "Sweep level", ap = "Action-potential level")

  ug <- row_groups(u$.group, add_all)
  gi <- list(file  = row_groups(group_of(d_file,  group_cols), add_all),
             sweep = row_groups(group_of(d_sweep, group_cols), add_all),
             ap    = row_groups(group_of(d,       group_cols), add_all))
  dat <- list(file = d_file, sweep = d_sweep, ap = d)

  long <- do.call(rbind, lapply(names(ug), function(gn) {
    ii <- ug[[gn]]
    do.call(rbind, lapply(params, function(p) {
      z <- u[[p]][ii]; z <- z[is.finite(z)]; n <- length(z)
      m <- if (n) mean(z) else NA_real_
      s <- if (n > 1) sd(z) else NA_real_
      lev <- level_of[[p]]; ix <- gi[[lev]][[gn]]
      nobs <- if (is.null(ix)) 0L else sum(!is.na(dat[[lev]][[p]][ix]))
      data.frame(group = gn, level = lev, parameter = p, n_units = n, n_obs = nobs,
                 mean = m, sd = s, sem = if (n > 1) s/sqrt(n) else NA_real_,
                 median = if (n) median(z) else NA_real_,
                 min = if (n) min(z) else NA_real_, max = if (n) max(z) else NA_real_,
                 cv = if (n > 1 && !is.na(m) && m != 0) s/m else NA_real_,
                 mean_pm_sd = fmt_pm(m, s, digits), stringsAsFactors = FALSE) })) }))
  rownames(long) <- NULL

  counts <- do.call(rbind, lapply(names(ug), function(gn) {
    s <- u[ug[[gn]], , drop = FALSE]
    data.frame(group = gn, n_units = nrow(s), n_files = sum(s$n_files),
               n_sweeps = sum(s$n_sweeps), n_aps = sum(s$n_aps)) }))

  grps <- names(ug)
  wide <- data.frame(level = c("", level_of[params]),
                     parameter = c(paste0("n units (", unit_lab, ")"), params),
                     stringsAsFactors = FALSE)
  for (gn in grps) {
    s <- long[long$group == gn, ]
    wide[[gn]] <- c(as.character(counts$n_units[counts$group == gn]),
                    s$mean_pm_sd[match(params, s$parameter)])
  }

  ## ---------------- console ----------------
  bar <- strrep("=", 88)
  cat("\n", bar, "\n", sep = "")
  cat("AP PARAMETER SUMMARY  \u2014  Mean \u00B1 SD across ", unit_lab, "\n", sep = "")
  cat("Grouping: ", if (length(group_cols)) paste(group_cols, collapse = " + ") else "none",
      " | files: ", length(unique(d$.file)), " | rows: ", nrow(d), "\n", sep = "")
  cat(bar, "\n", sep = "")
  for (gn in grps) {
    cc <- counts[counts$group == gn, ]
    cat("\n", strrep("-", 88), "\n", sep = "")
    cat(sprintf("GROUP: %s   |   %d unit(s) [%s], %d file(s), %d sweep(s), %d AP(s)\n",
                gn, cc$n_units, unit_lab, cc$n_files, cc$n_sweeps, cc$n_aps))
    cat(strrep("-", 88), "\n", sep = "")
    cat(sprintf("%-36s %5s   %s\n", "Parameter", "n", "Mean \u00B1 SD"))
    for (lev in c("file","sweep","ap")) {
      ps <- params[level_of[params] == lev]; if (!length(ps)) next
      cat("  [", lev_title[[lev]], "]\n", sep = "")
      for (p in ps) {
        r <- long[long$group == gn & long$parameter == p, ]
        cat(sprintf("  %-34s %5d   %s%s\n", p, r$n_units, r$mean_pm_sd,
                    if (p %in% flags) " *" else ""))
      }
    }
  }
  cat("\n", bar, "\n", sep = "")
  cat("n = number of observations at the parameter's own level; SD needs n >= 2.\n")
  if (length(flags)) cat("* logical flag: mean = fraction of TRUE (0-1).\n")
  if (unit_is_row) cat("NOTE: record-level (descriptive) SD - APs of one cell are NOT independent replicates.\n")
  if (keep_higher) cat("NOTE: sweep/file values replicated on every AP row (file constants give SD = 0).\n")
  cat(bar, "\n\n", sep = "")

  ## ---------------- Excel ----------------
  if (!is.null(out_xlsx) && nzchar(out_xlsx)) {
    pu <- u[, setdiff(names(u), ".group"), drop = FALSE]
    names(pu)[names(pu) == ".unit"] <- "unit"
    readme <- data.frame(
      Item  = c("Generated","Input","Grouping","Observation unit","Higher-level replication",
                "Statistics","Aggregation","File level","Sweep level","AP level","Logical flags"),
      Value = c(format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                if (is.data.frame(input)) "data.frame passed in R" else paste(expand_input(input), collapse = "; "),
                if (length(group_cols)) paste(group_cols, collapse = " + ") else "none",
                unit_lab, if (keep_higher) "replicated on every AP row" else "de-duplicated (1 value per file/sweep)",
                "Mean \u00B1 SD (+ SEM, median, min, max, CV)",
                "mean within unit -> mean/SD across units",
                paste(cls$file, collapse = ", "), paste(cls$sweep, collapse = ", "),
                paste(cls$ap, collapse = ", "), paste(flags, collapse = ", ")),
      stringsAsFactors = FALSE)
    sheets <- list(Summary_long = long, Mean_SD_wide = wide,
                   Per_unit_means = pu, Counts = counts, README = readme)
    if (include_raw) sheets$Raw <- d[, setdiff(names(d), c(".file",".sweep",".unit")), drop = FALSE]
    write_sheets(sheets, out_xlsx)
    cat("Excel summary written to: ", normalizePath(out_xlsx, mustWork = FALSE), "\n\n", sep = "")
  }
  invisible(list(summary = long, wide = wide, per_unit = u, counts = counts, data = d))
}

## --------------------- RUN ------------------------------------------
.args <- commandArgs(trailingOnly = TRUE)
if (length(.args) >= 1) INPUT      <- .args[1]
if (length(.args) >= 2) OUT_XLSX   <- .args[2]
if (length(.args) >= 3) GROUP_COLS <- trimws(strsplit(.args[3], ",")[[1]])
if (length(.args) >= 4) UNIT_COL   <- .args[4]

res <- summarize_ap()

## --------------------- EXAMPLES -------------------------------------
# summarize_ap(unit_col = "ap",    out_xlsx = "AP_summary_byAP.xlsx")          # every row
# summarize_ap(unit_col = "sweep", out_xlsx = "AP_summary_bySweep.xlsx")       # every sweep
# summarize_ap(unit_col = "ap", group_cols = NULL)                             # all rows pooled
# summarize_ap(unit_col = "ap", group_cols = c("condition","sweep_number"))    # APs within sweeps
# summarize_ap(unit_col = "ap", replicate_higher = TRUE)                       # repeat sweep/file values