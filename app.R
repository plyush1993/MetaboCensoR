# Sys.setlocale("LC_ALL", "English_United States.1252")
# Sys.setenv(LANG = "en_US.UTF-8")
# options(encoding = "UTF-8")
# options(timeout = 600)
# options(rsconnect.http.timeout = 600)
# rsconnect::deployApp()

# app.R --------------------------------------------------------------------
# MetaboCensoR 

# ==============================
# Libraries
# ==============================
suppressPackageStartupMessages({
  library(shiny)
  library(vroom)
  library(DT)
  library(shinythemes)
  library(shinyjs)
  library(shinyWidgets)
  library(dplyr)
  library(data.table)
  library(tibble)
  library(htmltools)
  library(igraph)
  library(tidyr)
  library(plotly)
  library(scales)
  library(ggplot2)
  library(tools)
  library(Spectra)
  library(MsBackendMgf)
  library(shinycssloaders)
  library(waiter)
  library(shinyBS)
  library(jsonlite)
})

options(shiny.maxRequestSize = 1024 * 1024^2)

# ==============================
# Helpers
# ==============================
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x
}

clean_mzmine_export <- function(df) {
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  if (ncol(df) > 0 && all(is.na(df[[ncol(df)]]))) df <- df[, -ncol(df), drop = FALSE]
  df[is.na(df)] <- ""
  #df[is.na(df)] <- 0
  #df[df == ""] <- 0
  df
}

limit_table_preview <- function(df, enabled = FALSE, max_rows = 100, max_cols = Inf) {
  if (!isTRUE(enabled) || is.null(df)) return(df)
  if (nrow(df) == 0 || ncol(df) == 0) return(df)

  nr <- min(nrow(df), max_rows)
  nc <- if (is.infinite(max_cols)) ncol(df) else min(ncol(df), max_cols)

  df[seq_len(nr), seq_len(nc), drop = FALSE]
}

format_final_table_as_input <- function(final_df_with_fid, type,
                                        export_template = NULL,
                                        export_colmap = NULL,
                                        export_rt_factor = 1) {
  df <- as.data.frame(final_df_with_fid, check.names = FALSE, stringsAsFactors = FALSE)

  # 1) drop internal columns EXACTLY as requested
  df <- df[, setdiff(names(df), ".FID"), drop = FALSE]

  # 2) restore xcms RT units (undo /60)
  if (is.finite(export_rt_factor) && export_rt_factor != 1 && "rt" %in% names(df)) {
    df$rt <- suppressWarnings(as.numeric(df$rt)) * export_rt_factor
  }

  # 3) rename mz/rt back to original column names
  if (!is.null(export_colmap) && length(export_colmap)) {
    for (std_nm in names(export_colmap)) {
      orig_nm <- export_colmap[[std_nm]]
      if (std_nm %in% names(df) && nzchar(orig_nm)) {
        names(df)[names(df) == std_nm] <- orig_nm
      }
    }
  }

  # 4) reorder columns exactly like original input
  if (!is.null(export_template) && length(export_template)) {
    ord  <- intersect(export_template, names(df))
    rest <- setdiff(names(df), ord)
    df <- df[, c(ord, rest), drop = FALSE]
  }
  df
}

write_final_table_csv <- function(path, df_export, type, msdial_preamble = NULL, msdial_export_names = NULL) {
  df_export <- as.data.frame(df_export, check.names = FALSE, stringsAsFactors = FALSE)

  if (identical(type, "msdial") && !is.null(msdial_preamble) && nrow(msdial_preamble) > 0) {

  pre <- as.data.frame(msdial_preamble, check.names = FALSE, stringsAsFactors = FALSE)

  # Align preamble while names are still unique internally
  pre <- pre[, intersect(names(df_export), names(pre)), drop = FALSE]
  pre <- pre[, names(df_export), drop = FALSE]

  # Restore EXACT original MS-DIAL duplicate column names for export
  if (!is.null(msdial_export_names) &&
      length(msdial_export_names) == ncol(df_export)) {
    names(df_export) <- msdial_export_names
  }

  # Preamble without header
  write.table(
    pre, file = path, sep = ",",
    row.names = FALSE, col.names = FALSE,
    quote = TRUE, na = "", append = FALSE
  )

  # Main table with exact original header
  write.table(
    df_export, file = path, sep = ",",
    row.names = FALSE, col.names = TRUE,
    quote = TRUE, na = "", append = TRUE
  )

} else {
  write.csv(df_export, file = path, row.names = FALSE, quote = TRUE, na = "")
}
}

multi_sample_idx <- function(cols, kws) {
  kws <- as.character(kws)
  kws <- kws[nzchar(kws)]
  if (!length(kws)) return(integer(0))
  hits <- Reduce(`|`, lapply(kws, function(k) grepl(k, cols, fixed = TRUE)))
  which(hits)
}

calc_rsd <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  m <- mean(x, na.rm = TRUE)
  s <- stats::sd(x, na.rm = TRUE)
  if (!is.finite(m) || m == 0) return(NA_real_)
  (s / m) * 100
}

log10_plus_one_trans <- function() {
  scales::trans_new(
    "log10_plus_one",
    function(x) log10(x + 1),
    function(x) 10^x - 1,
    domain = c(0, Inf)
  )
}

numeric_feature_names <- function(ds) {
  is_num <- vapply(ds, is.numeric, logical(1))
  if ("Label" %in% names(is_num)) is_num["Label"] <- FALSE
  names(ds)[is_num]
}

# ---- Peak Filters helpers ----
calculate_RMD <- function(exact_mass) {
  exact_mass <- suppressWarnings(as.numeric(exact_mass))
  nominal_mass <- floor(exact_mass + 0.5)
  md <- exact_mass - nominal_mass
  (1e6 * md) / exact_mass
}
calculate_AMD <- function(exact_mass, absolute = FALSE) {
  exact_mass <- suppressWarnings(as.numeric(exact_mass))
  nominal_mass <- floor(exact_mass + 0.5)
  md <- exact_mass - nominal_mass
  if (isTRUE(absolute)) abs(md) else md
}

empty_peak_targets <- function() {
  tibble::tibble(
    target_id = character(),
    target_mz = numeric(),
    target_rt = numeric(),
    source = character()
  )
}

empty_peak_matches <- function() {
  tibble::tibble(
    target_id = character(),
    target_mz = numeric(),
    target_rt = numeric(),
    Feature = character(),
    mz = numeric(),
    rt = numeric(),
    delta_mz = numeric(),
    delta_mz_ppm = numeric(),
    delta_rt = numeric(),
    mz_tol_used = numeric(),
    rt_tol_used = numeric(),
    source = character()
  )
}

extract_peak_targets <- function(x, source = "typed") {
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0) return(empty_peak_targets())

  x <- as.data.frame(x, check.names = FALSE, stringsAsFactors = FALSE)
  nm <- gsub("[^a-z0-9]", "", tolower(names(x)))

  mz_i <- which(nm %in% c("mz", "moverz", "mass", "targetmz", "mzvalue"))[1]
  rt_i <- which(nm %in% c("rt", "retentiontime", "retentiontimemin", "rtmin", "targetrt"))[1]

  # fallback: first two columns = mz and rt
  if (is.na(mz_i) || is.na(rt_i)) {
    if (ncol(x) >= 2) {
      mz_i <- 1
      rt_i <- 2
    } else {
      return(empty_peak_targets())
    }
  }

  out <- tibble::tibble(
    target_id = paste0(source, "_", seq_len(nrow(x))),
    target_mz = suppressWarnings(as.numeric(x[[mz_i]])),
    target_rt = suppressWarnings(as.numeric(x[[rt_i]])),
    source = source
  )

  out <- out[is.finite(out$target_mz) & is.finite(out$target_rt), , drop = FALSE]
  out
}

read_target_csv_smart <- function(path) {
  if (is.null(path) || !file.exists(path)) return(NULL)

  first_line <- readLines(path, n = 1, warn = FALSE)
  first_line <- trimws(first_line)

  # If first row contains letters, treat it as header.
  # If it is only numbers/separators, treat it as data.
  has_header <- grepl("[A-Za-z]", first_line)

  tryCatch(
    read.csv(
      path,
      header = has_header,
      check.names = FALSE,
      stringsAsFactors = FALSE
    ),
    error = function(e) NULL
  )
}

read_peak_targets <- function(text_input = NULL, upload_input = NULL) {
  out <- list()

  txt <- text_input %||% ""
  txt <- trimws(txt)

  if (nzchar(txt)) {
    first_line <- strsplit(txt, "\n", fixed = TRUE)[[1]][1]
    has_header <- grepl("[A-Za-z]", first_line)

    typed_df <- tryCatch(
      read.csv(
        text = txt,
        header = has_header,
        check.names = FALSE,
        stringsAsFactors = FALSE
      ),
      error = function(e) NULL
    )

    out[["typed"]] <- extract_peak_targets(typed_df, source = "typed")
  }

  if (!is.null(upload_input) && !is.null(upload_input$datapath)) {
    csv_df <- read_target_csv_smart(upload_input$datapath)
    out[["csv"]] <- extract_peak_targets(csv_df, source = "csv")
  }

  if (!length(out)) return(empty_peak_targets())

  dplyr::bind_rows(out) %>%
    dplyr::distinct(target_mz, target_rt, .keep_all = TRUE)
}

find_target_peak_matches <- function(df, rid_col, mz_col, rt_col, targets,
                                     mz_tol_type = "da",
                                     mz_tol_da = 0.005,
                                     mz_tol_ppm = 10,
                                     rt_tol = 0.05) {
  if (is.null(targets) || nrow(targets) == 0) return(empty_peak_matches())
  if (!all(c(rid_col, mz_col, rt_col) %in% names(df))) return(empty_peak_matches())

  mzv <- suppressWarnings(as.numeric(df[[mz_col]]))
  rtv <- suppressWarnings(as.numeric(df[[rt_col]]))
  fid <- as.character(df[[rid_col]])

  mz_tol_type <- mz_tol_type %||% "da"
  mz_tol_da <- suppressWarnings(as.numeric(mz_tol_da %||% 0.005))
  mz_tol_ppm <- suppressWarnings(as.numeric(mz_tol_ppm %||% 10))
  rt_tol <- suppressWarnings(as.numeric(rt_tol %||% 0.05))

  if (!is.finite(mz_tol_da)) mz_tol_da <- 0.005
  if (!is.finite(mz_tol_ppm)) mz_tol_ppm <- 10
  if (!is.finite(rt_tol)) rt_tol <- 0.05

  res <- list()

  for (i in seq_len(nrow(targets))) {
    tmz <- targets$target_mz[i]
    trt <- targets$target_rt[i]

    if (!is.finite(tmz) || !is.finite(trt)) next

    mz_tol_used <- if (identical(mz_tol_type, "ppm")) {
      abs(tmz) * mz_tol_ppm / 1e6
    } else {
      mz_tol_da
    }

    hit <- which(
      is.finite(mzv) &
        is.finite(rtv) &
        abs(mzv - tmz) <= mz_tol_used &
        abs(rtv - trt) <= rt_tol
    )

    if (!length(hit)) next

    res[[length(res) + 1]] <- tibble::tibble(
      target_id = targets$target_id[i],
      target_mz = tmz,
      target_rt = trt,
      Feature = fid[hit],
      mz = mzv[hit],
      rt = rtv[hit],
      delta_mz = mzv[hit] - tmz,
      delta_mz_ppm = 1e6 * (mzv[hit] - tmz) / tmz,
      delta_rt = rtv[hit] - trt,
      mz_tol_used = mz_tol_used,
      rt_tol_used = rt_tol,
      source = targets$source[i]
    )
  }

  if (!length(res)) return(empty_peak_matches())

  dplyr::bind_rows(res) %>%
    dplyr::arrange(target_id, abs(delta_mz), abs(delta_rt))
}

# ---- Pretty summary table UI ----
summary_table_ui <- function(title, rows_df) {
  rows_df <- as.data.frame(rows_df, stringsAsFactors = FALSE)
  stopifnot(all(c("Metric", "Value") %in% names(rows_df)))

  div(
    style = "margin: 1rem 0; padding: .75rem 1rem; border: 2px solid #000; border-radius: 10px; background: rgba(255,255,255,0.92);",
    tags$h3(style="margin-top:0;", title),
    tags$table(class="table table-sm table-bordered",
               tags$thead(tags$tr(tags$th("Metric"), tags$th("Value"))),
               tags$tbody(
                 lapply(seq_len(nrow(rows_df)), function(i) {
                   tags$tr(tags$td(rows_df$Metric[i]), tags$td(rows_df$Value[i]))
                 })
               )
    )
  )
}

# ---- ID building ----
make_internal_ids <- function(raw_df, rid_col, mz_col = NULL, rt_col = NULL) {
  raw_df <- as.data.frame(raw_df, check.names = FALSE, stringsAsFactors = FALSE)
  cols <- names(raw_df)

  rid_col <- if (!is.null(rid_col) && rid_col %in% cols) rid_col else cols[1]
  ids_raw <- trimws(as.character(raw_df[[rid_col]]))

  empty <- which(!nzchar(ids_raw))
  if (length(empty)) {
    if (!is.null(mz_col) && !is.null(rt_col) && mz_col %in% cols && rt_col %in% cols) {
      mzv <- as.character(raw_df[[mz_col]])
      rtv <- as.character(raw_df[[rt_col]])
      ids_raw[empty] <- paste0(mzv[empty], "@", rtv[empty])
    } else {
      ids_raw[empty] <- paste0("feat_", empty)
    }
  }

  ids_unique <- make.unique(ids_raw, sep = "_")
  list(ids_raw = ids_raw, ids_unique = ids_unique, rid_col = rid_col)
}

build_matrix_from_raw <- function(raw_df_fid, sample_keywords = NULL, sample_cols = NULL) {
  raw_df_fid <- as.data.frame(raw_df_fid, check.names = FALSE, stringsAsFactors = FALSE)
  cols <- names(raw_df_fid)
  stopifnot(".FID" %in% cols)

  if (!is.null(sample_cols) && length(sample_cols)) {
    sample_cols <- intersect(sample_cols, cols)
    if (!length(sample_cols)) stop("No sample columns found (explicit selection).")
  } else {
    sample_idx <- multi_sample_idx(cols, sample_keywords)
    if (!length(sample_idx)) stop("No sample columns found. Adjust sample keywords to match headers.")
    sample_cols <- cols[sample_idx]
  }

  df_sub <- raw_df_fid[, sample_cols, drop = FALSE]
  mat <- as.data.frame(data.table::transpose(df_sub), stringsAsFactors = FALSE, check.names = FALSE)
  colnames(mat) <- raw_df_fid$.FID
  rownames(mat) <- sample_cols
  mat[] <- lapply(mat, function(x) {
  num_x <- suppressWarnings(as.numeric(x))
  num_x[is.na(num_x)] <- 0  # <--- Converts NA to 0
  num_x
  })
  mat
}

build_feature_meta <- function(raw_df_fid, mz_col, rt_col, ds_matrix = NULL) {
  raw_df_fid <- as.data.frame(raw_df_fid, check.names = FALSE, stringsAsFactors = FALSE)
  stopifnot(".FID" %in% names(raw_df_fid))
  cols <- names(raw_df_fid)

  mz_col <- if (!is.null(mz_col) && mz_col %in% cols) mz_col else NULL
  rt_col <- if (!is.null(rt_col) && rt_col %in% cols) rt_col else NULL

  mzv <- if (!is.null(mz_col)) suppressWarnings(as.numeric(raw_df_fid[[mz_col]])) else rep(NA_real_, nrow(raw_df_fid))
  rtv <- if (!is.null(rt_col)) suppressWarnings(as.numeric(raw_df_fid[[rt_col]])) else rep(NA_real_, nrow(raw_df_fid))

  ft <- tibble::tibble(
    Feature = raw_df_fid$.FID,
    mz      = mzv,
    rt      = rtv
  )

  if (!is.null(ds_matrix)) {
    ints <- suppressWarnings(colMeans(ds_matrix, na.rm = TRUE))
    ft <- ft %>% left_join(tibble(Feature = names(ints), intensity = as.numeric(ints)), by = "Feature")
  } else {
    ft$intensity <- NA_real_
  }
  ft
}

standardize_peak_table <- function(df, type) {
  type <- match.arg(type, c("mzmine", "default", "xcms", "msdial"))

  df <- as.data.frame(df)
  names(df) <- trimws(names(df))
  
  # .FID is reserved for MetaboCensoR internal processing
  if (".FID" %in% names(df)) {
    stop("Column name '.FID' is reserved by MetaboCensoR. Please rename it before upload.")
  }
  
  export_template  <- names(df)       
  export_colmap    <- c()            
  export_rt_factor <- 1  
  msdial_preamble <- NULL
  msdial_export_names <- NULL

  # Helper: Normalize strings for soft matching
  norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  
  # Helper: Find a column in the CURRENT names matching a target
  find_col <- function(target, current_names) {
    n_target <- norm(target)
    n_curr   <- norm(current_names)
    idx <- match(n_target, n_curr)
    if (!is.na(idx)) current_names[idx] else NA_character_
  }

  if (type == "mzmine") {
    mz_col <- find_col("row m/z", names(df)) 
    if (is.na(mz_col)) mz_col <- find_col("mz", names(df))
    
    rt_col <- find_col("row retention time", names(df))
    if (is.na(rt_col)) rt_col <- find_col("rt", names(df))
    
    export_colmap <- c(mz = mz_col, rt = rt_col)
    export_template <- names(df)

    if (is.na(mz_col) || is.na(rt_col)) {
      stop("MZmine table missing m/z or RT column.")
    }
    df <- dplyr::rename(df, mz = !!mz_col, rt = !!rt_col)
    
    id_col <- find_col("row id", names(df))

  } else if (type == "default") {

  # Universal/default CSV:
  # keep all original column names and let the user specify
  # Feature ID, m/z, RT and sample columns in the Upload tab.
  export_template <- names(df)
  export_colmap <- c()

  } else if (type == "msdial") {
    # 1. Try to find the header row by scanning for "Alignment ID" and "Average Mz"
    #    We assume the file might be read as V1, V2... or have metadata rows.
    
    header_keywords <- c("Alignment ID", "Average Mz", "Average Rt")
    
    # Scan the first 30 rows for a row containing ANY of the strict keywords
    hdr_i <- NA
    for (i in 1:min(30, nrow(df))) {
      row_txt <- as.character(unlist(df[i, ]))
      # Check if this row looks like the header
      # We check if "Average Mz" (normalized) is present
      if ("averagemz" %in% norm(row_txt) || "alignmentid" %in% norm(row_txt)) {
        hdr_i <- i
        break
      }
    }

    if (!is.na(hdr_i)) {
      # Store preamble
      if (hdr_i > 1) msdial_preamble <- df[1:(hdr_i - 1), , drop = FALSE]

      # Exact original MS-DIAL column names
      original_names <- trimws(as.character(unlist(df[hdr_i, , drop = TRUE])))
      
      # Handle genuinely empty names
      empty_names <- is.na(original_names) | original_names == ""
      original_names[empty_names] <- paste0("Unknown_", seq_along(original_names))[empty_names]
      
      # R needs unique names internally
      new_names <- make.unique(original_names, sep = "_")
      
      # Preamble uses internal unique names only for alignment
      if (!is.null(msdial_preamble) && ncol(msdial_preamble) == length(new_names)) {
        names(msdial_preamble) <- new_names
      }
      
      # IMPORTANT:
      # exact original names are saved separately for final export
      msdial_export_names <- original_names
      
      # internal template must stay unique
      export_template <- new_names

      # Slice the dataframe: Keep rows AFTER header
      if (hdr_i < nrow(df)) {
        df <- df[(hdr_i + 1):nrow(df), , drop = FALSE]
        names(df) <- new_names
      } else {
        # Edge case: Header is last row? Empty data
        df <- df[0, , drop = FALSE]
        names(df) <- new_names
      }
    } else {
      # If header row not found via scan, assume current headers are correct
      msdial_export_names <- names(df)
    }

    # Now identify Mz/Rt columns in the (possibly renamed) dataframe
    mz_col <- find_col("Average Mz", names(df))
    rt_col <- find_col("Average Rt(min)", names(df))

    if (is.na(mz_col) || is.na(rt_col)) {
      stop("MS-DIAL table missing: 'Average Mz' or 'Average Rt(min)'. Check file format.")
    }

    export_colmap <- c(mz = mz_col, rt = rt_col)
    
    df <- dplyr::rename(df, mz = !!mz_col, rt = !!rt_col)
    
    # Ensure numeric
    df$mz <- suppressWarnings(as.numeric(df$mz))
    df$rt <- suppressWarnings(as.numeric(df$rt))

    attr(df, "msdial_preamble") <- msdial_preamble
    attr(df, "msdial_export_names") <- msdial_export_names
  
  } else if (type == "xcms") {

  req_cols <- c("mzmed", "rtmed")
  miss <- setdiff(req_cols, names(df))
  if (length(miss)) stop("XCMS table missing: ", paste(miss, collapse = ", "))

  # First XCMS column contains the native feature IDs.
  # It may arrive without a header and be named ...1 by vroom.
  id_col <- names(df)[1]

  export_template <- names(df)
  export_colmap <- c(
    "Feature ID" = id_col,
    mz = "mzmed",
    rt = "rtmed"
  )

  # Give the native XCMS ID column a meaningful internal/display name.
  names(df)[1] <- "Feature ID"

  df <- dplyr::rename(df, mz = mzmed, rt = rtmed)

  export_rt_factor <- 60
  df$rt <- df$rt / 60
}

  # Final cleanup
  if ("mz" %in% names(df)) {
    df$mz <- suppressWarnings(as.numeric(df$mz))
  }
  
  if ("rt" %in% names(df)) {
    df$rt <- suppressWarnings(as.numeric(df$rt))
  }
  
  attr(df, "export_template")  <- export_template
  attr(df, "export_colmap")    <- export_colmap
  attr(df, "export_rt_factor") <- export_rt_factor
   
  df
}

# --------------------------
# Labels parsing / upload helper
# --------------------------
labels_from_sample_names <- function(sample_names, token_sep = "_", token_index = 2, show_notification = TRUE) {
  token_sep <- token_sep %||% "_"
  token_index <- as.integer(token_index %||% 2)

  parts <- strsplit(sample_names, token_sep, fixed = TRUE)
  has_ix <- vapply(parts, function(v) length(v) >= token_index, logical(1))
  if (!all(has_ix)) {
    msg <- sprintf("Warning: Token %d missing in some sample names. Falling back to the full sample name.", token_index)
    warning(msg)
    if (isTRUE(show_notification) &&
    !is.null(shiny::getDefaultReactiveDomain())) {
      shiny::showNotification(msg, type = "warning", duration = 8)
    }
  }
  labs <- vapply(seq_along(parts), function(i) {
    if (has_ix[i] && nzchar(parts[[i]][[token_index]])) {
      parts[[i]][[token_index]]
    } else {
      sample_names[i]
    }
  }, FUN.VALUE = character(1))
  labs
}

make_label_table <- function(sample_names, labels) {
  tibble::tibble(
    Sample = as.character(sample_names),
    Label  = as.character(labels)
  )
}

# --------------------------
# STEP 1: Blank / Media Removal
# --------------------------
compute_blank_keep_mean <- function(ds_with_label, groups, cutoff) {
  stopifnot("Label" %in% names(ds_with_label))
  feats <- numeric_feature_names(ds_with_label)
  if (!length(feats)) return(character(0))
  if (is.null(groups) || !length(groups) || !is.finite(cutoff)) return(feats)

  mean_table <- ds_with_label %>%
    group_by(Label) %>%
    summarise(across(all_of(feats), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

  blanks <- mean_table %>%
    filter(Label %in% groups) %>%
    select(-Label) %>%
    summarise(across(everything(), ~ mean(.x, na.rm = TRUE)))

  exps <- mean_table %>% filter(!Label %in% groups) %>% select(-Label)
  if (nrow(exps) == 0) return(character(0))

  max_exp <- vapply(exps, function(x) max(x, na.rm = TRUE), numeric(1))
  blank_vec <- as.numeric(blanks[1, ]); names(blank_vec) <- colnames(blanks)

  keep <- names(blank_vec)[blank_vec < cutoff * pmax(max_exp, 0)]
  keep[!is.na(keep)]
}

compute_blank_keep_detected <- function(ds_with_label, groups) {
  stopifnot("Label" %in% names(ds_with_label))
  feats <- numeric_feature_names(ds_with_label)
  if (!length(feats)) return(character(0))
  if (is.null(groups) || !length(groups)) return(feats)

  blanks <- ds_with_label %>% filter(Label %in% groups)
  if (nrow(blanks) == 0) return(feats)

  detected <- vapply(feats, function(f) any(blanks[[f]] > 0, na.rm = TRUE), logical(1))
  feats[!detected]
}

# ==============================
# MS Step 2 helpers
# ==============================

mz_tol_fun_factory <- function(type = c("da","ppm"), mz_tol_da = 0.005, ppm = 10) {
  type <- match.arg(type)
  function(mz_mean) {
    if (type == "ppm") abs(mz_mean) * ppm / 1e6 else mz_tol_da
  }
}

safe_read_csv_any <- function(path_or_upload) {
  # path_or_upload: either a path string or Shiny fileInput list
  if (is.list(path_or_upload) && !is.null(path_or_upload$datapath)) {
    return(as.data.frame(vroom::vroom(path_or_upload$datapath, delim = ",", show_col_types = FALSE)))
  }
  if (is.character(path_or_upload) && length(path_or_upload) == 1 && file.exists(path_or_upload)) {
    return(as.data.frame(vroom::vroom(path_or_upload, delim = ",", show_col_types = FALSE)))
  }
  NULL
}

cor_for_pairs <- function(X, idx1, idx2) {
  # X = numeric matrix [samples x features], idx vectors are same length
  out <- rep(NA_real_, length(idx1))
  for (k in seq_along(idx1)) {
    i <- idx1[k]; j <- idx2[k]
    if (!is.finite(i) || !is.finite(j)) next
    out[k] <- suppressWarnings(stats::cor(X[, i], X[, j], use = "pairwise.complete.obs", method = "pearson"))
  }
  out
}

split_rt_strict <- function(rt, tol) {
  rt <- as.numeric(rt)
  o <- order(rt)
  rts <- rt[o]

  grp <- integer(length(rts))
  g <- 1L
  start <- rts[1]
  grp[1] <- g

  if (length(rts) > 1) {
    for (i in 2:length(rts)) {
      if ((rts[i] - start) > tol) {
        g <- g + 1L
        start <- rts[i]
      }
      grp[i] <- g
    }
  }

  out <- integer(length(rt))
  out[o] <- grp
  out
}

make_rt_pairs <- function(pk, rt_tol) {
  pk <- pk[
    is.finite(pk$rt) & is.finite(pk$mz),
    , drop = FALSE
  ]

  empty <- tibble::tibble(
    Feature1 = character(),
    Feature2 = character()
  )

  n <- nrow(pk)
  if (n <= 1L) return(empty)

  pk <- pk[order(pk$rt), , drop = FALSE]
  rt <- pk$rt
  feature <- pk$Feature

  # Find the last matching position for each feature.
  # The upper pointer moves forward through the sorted RT values.
  last <- integer(n)
  j <- 2L

  for (i in seq_len(n - 1L)) {
    if (j <= i) j <- i + 1L

    while (j <= n && (rt[j] - rt[i]) <= rt_tol) {
      j <- j + 1L
    }

    last[i] <- j - 1L
  }

  last[n] <- n

  counts <- pmax.int(last - seq_len(n), 0L)
  starts <- which(counts > 0L)

  if (!length(starts)) return(empty)

  # Collect integer indices instead of creating one table per pair.
  idx1 <- rep.int(starts, counts[starts])

  idx2 <- unlist(
    lapply(starts, function(i) seq.int(i + 1L, last[i])),
    use.names = FALSE
  )

  # Construct the output table once.
  tibble::tibble(
    Feature1 = feature[idx1],
    Feature2 = feature[idx2]
  )
}

check_isf_pairs_ms2 <- function(pairs, sps, id_field,
                                min_rel_pct = 1,
                                mz_tol_da = 0.01) {

  if (is.null(pairs) || nrow(pairs) == 0) return(pairs)
  if (is.null(sps) || length(sps) == 0) stop("No MGF spectra loaded.")

  sd <- Spectra::spectraData(sps)
  if (!id_field %in% names(sd))
    stop("Selected MGF ID field was not found: ", id_field)

  min_rel_pct <- suppressWarnings(as.numeric(min_rel_pct))
  mz_tol_da <- suppressWarnings(as.numeric(mz_tol_da))

  if (!is.finite(min_rel_pct)) min_rel_pct <- 1
  if (!is.finite(mz_tol_da)) mz_tol_da <- 0.01
  
  min_rel_pct <- max(0, min(100, min_rel_pct))
  mz_tol_da <- abs(mz_tol_da)

  mgf_ids <- trimws(as.character(sd[[id_field]]))

  # Use MS2 spectra when msLevel information is available.
  # If MGF has no msLevel metadata, treat its spectra as MS/MS.
  lvl <- tryCatch(
    as.integer(Spectra::msLevel(sps)),
    error = function(e) rep(NA_integer_, length(sps))
  )

  use <- seq_len(length(sps))
  if (length(lvl) == length(sps) && any(is.finite(lvl))) {
  use <- which(lvl == 2L)
  } else {
    # MGF has no usable msLevel metadata -> treat spectra as MS/MS
    use <- seq_len(length(sps))
  }

  sps2 <- sps[use]
  ids2 <- mgf_ids[use]

  # Only load peak data for spectra relevant to candidate precursors
  needed <- unique(trimws(as.character(pairs$prec_feature)))
  needed_num <- suppressWarnings(as.numeric(needed))
  ids_num <- suppressWarnings(as.numeric(ids2))

  keep <- ids2 %in% needed |
    (is.finite(ids_num) & ids_num %in% needed_num[is.finite(needed_num)])

  sps2 <- sps2[keep]
  ids2 <- ids2[keep]

  # No spectra matching any candidate precursor
  if (length(sps2) == 0) {
    return(pairs %>%
      dplyr::mutate(
        ms2_available = FALSE,
        ms2_match = FALSE,
        ms2_n_spectra = 0L,
        ms2_match_mz = NA_real_,
        ms2_error_da = NA_real_,
        ms2_rel_int = NA_real_
      ))
  }

  ids_num <- suppressWarnings(as.numeric(ids2))
  pd <- Spectra::peaksData(sps2)

  # Simple MS2 preprocessing: keep peaks >= x % of the base peak
  pd <- lapply(pd, function(p) {
    p <- as.matrix(p)

    if (is.null(dim(p)) || nrow(p) == 0 || ncol(p) < 2)
      return(tibble::tibble(mz = numeric(), rel_int = numeric()))

    mz <- suppressWarnings(as.numeric(p[, 1]))
    int <- suppressWarnings(as.numeric(p[, 2]))

    ok <- is.finite(mz) & is.finite(int) & int > 0
    mz <- mz[ok]
    int <- int[ok]

    if (!length(int))
      return(tibble::tibble(mz = numeric(), rel_int = numeric()))

    rel <- 100 * int / max(int)
    keep <- rel >= min_rel_pct

    tibble::tibble(mz = mz[keep], rel_int = rel[keep])
  })

  find_spectra <- function(feature) {
  key <- trimws(as.character(feature))

  # Exact matches
  idx_exact <- which(ids2 == key)

  # Numeric-equivalent matches: "12", 12, "12.0", etc.
  key_num <- suppressWarnings(as.numeric(key))

  idx_num <- if (is.finite(key_num)) {
    which(is.finite(ids_num) & ids_num == key_num)
  } else {
    integer(0)
  }

  sort(unique(c(idx_exact, idx_num)))
}

  ann <- lapply(seq_len(nrow(pairs)), function(i) {

    idx <- find_spectra(pairs$prec_feature[i])

    if (!length(idx)) {
      return(tibble::tibble(
        ms2_available = FALSE,
        ms2_match = FALSE,
        ms2_n_spectra = 0L,
        ms2_match_mz = NA_real_,
        ms2_error_da = NA_real_,
        ms2_rel_int = NA_real_
      ))
    }

    target <- as.numeric(pairs$frag_mz[i])
    best_err <- Inf
    best_mz <- NA_real_
    best_rel <- NA_real_

    # If several MS2 spectra exist for one feature,
    # accept support from any of them.
    for (j in idx) {
      p <- pd[[j]]
      if (!nrow(p)) next

      err <- abs(p$mz - target)
      k <- which.min(err)

      if (length(k) && is.finite(err[k]) && err[k] < best_err) {
        best_err <- err[k]
        best_mz <- p$mz[k]
        best_rel <- p$rel_int[k]
      }
    }

    matched <- is.finite(best_err) && best_err <= mz_tol_da

    tibble::tibble(
      ms2_available = TRUE,
      ms2_match = matched,
      ms2_n_spectra = length(idx),
      ms2_match_mz = if (matched) best_mz else NA_real_,
      ms2_error_da = if (is.finite(best_err)) best_err else NA_real_,
      ms2_rel_int = if (matched) best_rel else NA_real_
    )
  })

  dplyr::bind_cols(pairs, dplyr::bind_rows(ann))
}

make_mass_shift_edges <- function(pk, shifts, rt_tol, tol_fun) {
  # pk sorted by mz; shifts: name, delta_mz
  pk <- pk[is.finite(pk$mz) & is.finite(pk$rt), , drop = FALSE]
  if (nrow(pk) <= 1 || nrow(shifts) == 0) {
    return(tibble::tibble(Feature1=character(), Feature2=character(), shift=character(),
                          delta_mz=numeric(), delta_mz_target=numeric()))
  }

  o <- order(pk$mz)
  pk <- pk[o, , drop = FALSE]
  max_shift <- max(shifts$delta_mz, na.rm = TRUE)

  # Grow index buffers geometrically; build a single tibble at the end.
  capacity <- 1024L
  used <- 0L
  from_idx <- integer(capacity)
  to_idx <- integer(capacity)
  shift_idx <- integer(capacity)
  delta <- numeric(capacity)
  mz <- pk$mz
  rt <- pk$rt
  n <- nrow(pk)
  for (i in 1:(n-1)) {
    j <- i + 1L
    while (j <= n && (mz[j] - mz[i]) <= (max_shift + tol_fun(mean(c(mz[i], mz[j]))))) {
      if (abs(rt[j] - rt[i]) <= rt_tol) {
        dm <- mz[j] - mz[i]
        diffs <- abs(dm - shifts$delta_mz)
        w <- which.min(diffs)
        if (length(w) == 1) {
          tol <- tol_fun(mean(c(mz[i], mz[j])))
          if (diffs[w] <= tol) {
            used <- used + 1L
            if (used > capacity) {
              capacity <- capacity * 2L
              length(from_idx) <- capacity
              length(to_idx) <- capacity
              length(shift_idx) <- capacity
              length(delta) <- capacity
            }
            from_idx[used] <- i
            to_idx[used] <- j
            shift_idx[used] <- w
            delta[used] <- dm
          }
        }
      }
      j <- j + 1L
    }
  }
  if (used == 0L) return(tibble::tibble(Feature1=character(), Feature2=character(), shift=character(),
                                            delta_mz=numeric(), delta_mz_target=numeric()))
  keep <- seq_len(used)
  tibble::tibble(
    Feature1 = pk$Feature[from_idx[keep]],
    Feature2 = pk$Feature[to_idx[keep]],
    shift = shifts$name[shift_idx[keep]],
    delta_mz = delta[keep],
    delta_mz_target = shifts$delta_mz[shift_idx[keep]]
  )
}

collapse_components_keep_most_intense <- function(edges_df, pk, group_col = "group_id") {
  # edges_df: Feature1, Feature2
  if (nrow(edges_df) == 0) {
    return(list(
      keep = pk$Feature,
      delete = character(0),
      table = pk %>% dplyr::mutate(!!group_col := NA_integer_, status = "kept"),
      merge_map = tibble::tibble(
        Feature = character(),
        Rep = character(),
        group = integer()
      )
    ))
  }

  g <- igraph::graph_from_data_frame(edges_df[, c("Feature1", "Feature2")], directed = FALSE)
  memb <- igraph::components(g)$membership

  comp_tbl <- tibble::tibble(
    Feature = names(memb),
    !!group_col := as.integer(memb)
  ) %>%
    dplyr::left_join(pk, by = "Feature")

  reps_tbl <- comp_tbl %>%
    dplyr::group_by(.data[[group_col]]) %>%
    dplyr::arrange(dplyr::desc(intensity), mz, .by_group = TRUE) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::transmute(
      !!group_col := .data[[group_col]],
      Rep = Feature
    )

  comp_tbl2 <- comp_tbl %>%
    dplyr::left_join(reps_tbl, by = group_col)

  reps <- unique(comp_tbl2$Rep)
  all_in_graph <- unique(comp_tbl2$Feature)
  delete <- setdiff(all_in_graph, reps)

  # Features not in graph are kept unchanged
  keep <- union(setdiff(pk$Feature, all_in_graph), reps)

  out_tbl <- pk %>%
    dplyr::left_join(
      comp_tbl2 %>% dplyr::select(Feature, !!group_col, Rep),
      by = "Feature"
    ) %>%
    dplyr::mutate(
      status = dplyr::if_else(
        Feature %in% delete,
        "filtered",
        dplyr::if_else(Feature %in% reps, "keep_rep", "kept")
      )
    )

  merge_map <- comp_tbl2 %>%
    dplyr::transmute(
      Feature = Feature,
      Rep = Rep,
      group = .data[[group_col]]
    )

  list(
    keep = keep,
    delete = delete,
    table = out_tbl,
    merge_map = merge_map
  )
}

make_mispicked_edges <- function(pk, rt_tol, tol_fun) {
  pk <- pk[is.finite(pk$mz) & is.finite(pk$rt), , drop = FALSE]
  if (nrow(pk) <= 1) return(tibble::tibble(Feature1=character(), Feature2=character()))

  o <- order(pk$mz)
  pk <- pk[o, , drop = FALSE]

  # Grow index buffers geometrically; build a single tibble at the end.
  capacity <- 1024L
  used <- 0L
  from_idx <- integer(capacity)
  to_idx <- integer(capacity)
  mz <- pk$mz
  rt <- pk$rt
  n <- nrow(pk)
  for (i in 1:(n-1)) {
    j <- i + 1L
    while (j <= n) {
      dm <- mz[j] - mz[i]
      tol <- tol_fun(mean(c(mz[i], mz[j])))
      if (dm > tol) break

      if (abs(rt[j] - rt[i]) <= rt_tol) {
        used <- used + 1L
        if (used > capacity) {
          capacity <- capacity * 2L
          length(from_idx) <- capacity
          length(to_idx) <- capacity
        }
        from_idx[used] <- i
        to_idx[used] <- j
      }
      j <- j + 1L
    }
  }
  if (used == 0L) return(tibble::tibble(Feature1=character(), Feature2=character()))
  keep <- seq_len(used)
  tibble::tibble(
    Feature1 = pk$Feature[from_idx[keep]],
    Feature2 = pk$Feature[to_idx[keep]]
  )
}

make_ringing_edges <- function(pk, rt_tol, tol_fun, min_anchor_int, max_ratio, bidirectional) {
  pk <- pk[is.finite(pk$mz) & is.finite(pk$rt), , drop = FALSE]

  if (nrow(pk) <= 1) {
    return(tibble::tibble(
      Feature1 = character(),
      Feature2 = character(),
      delta_mz = numeric()
    ))
  }

  o <- order(pk$mz)
  pk <- pk[o, , drop = FALSE]

  # Grow index buffers geometrically; build a single tibble at the end.
  capacity <- 1024L
  used <- 0L
  from_idx <- integer(capacity)
  to_idx <- integer(capacity)
  delta <- numeric(capacity)
  mz <- pk$mz
  rt <- pk$rt
  intensity <- pk$intensity
  n <- nrow(pk)

  for (i in 1:(n - 1)) {
    j <- i + 1L

    while (j <= n) {
      dm <- mz[j] - mz[i]

      tol <- tol_fun(mean(c(mz[i], mz[j])))

      if (dm > tol) break

      if (abs(rt[j] - rt[i]) <= rt_tol) {
        int_i <- intensity[i]
        int_j <- intensity[j]

        if (bidirectional) {
          max_int <- max(int_i, int_j, na.rm = TRUE)
          min_int <- min(int_i, int_j, na.rm = TRUE)

          if (is.finite(max_int) &&
              is.finite(min_int) &&
              min_int > 0 &&
              max_int >= min_anchor_int &&
              (max_int / min_int) >= max_ratio) {

            if (int_i >= int_j) {
              used <- used + 1L
              if (used > capacity) {
                capacity <- capacity * 2L
                length(from_idx) <- capacity
                length(to_idx) <- capacity
                length(delta) <- capacity
              }
              from_idx[used] <- i
              to_idx[used] <- j
              delta[used] <- dm
            } else {
              used <- used + 1L
              if (used > capacity) {
                capacity <- capacity * 2L
                length(from_idx) <- capacity
                length(to_idx) <- capacity
                length(delta) <- capacity
              }
              from_idx[used] <- j
              to_idx[used] <- i
              delta[used] <- -dm
            }
          }

        } else {
          # Strict TOF mode:
          # lower m/z = strong anchor
          # higher m/z = weak ringing artifact
          if (is.finite(int_i) &&
              is.finite(int_j) &&
              int_j > 0 &&
              int_i >= min_anchor_int &&
              (int_i / int_j) >= max_ratio) {

            used <- used + 1L
            if (used > capacity) {
              capacity <- capacity * 2L
              length(from_idx) <- capacity
              length(to_idx) <- capacity
              length(delta) <- capacity
            }
            from_idx[used] <- i
            to_idx[used] <- j
            delta[used] <- dm
          }
        }
      }

      j <- j + 1L
    }
  }

  if (used == 0L) {
    return(tibble::tibble(
      Feature1 = character(),
      Feature2 = character(),
      delta_mz = numeric()
    ))
  }

  keep <- seq_len(used)
  tibble::tibble(
    Feature1 = pk$Feature[from_idx[keep]],
    Feature2 = pk$Feature[to_idx[keep]],
    delta_mz = delta[keep]
  )
}

apply_merge_map_to_matrix <- function(ds, merge_map) {
  if (is.null(merge_map) || nrow(merge_map) == 0) return(ds)

  mm <- as.data.frame(merge_map, stringsAsFactors = FALSE)
  mm <- mm[mm$Feature %in% colnames(ds) & mm$Rep %in% colnames(ds), , drop = FALSE]

  if (!nrow(mm)) return(ds)

  for (rep in unique(mm$Rep)) {
    members <- unique(mm$Feature[mm$Rep == rep])
    members <- intersect(members, colnames(ds))

    if (length(members) <= 1) next

    ds[, rep] <- rowSums(
      as.data.frame(lapply(ds[, members, drop = FALSE], function(x) suppressWarnings(as.numeric(x)))),
      na.rm = TRUE
    )
  }

  ds
}

apply_merge_map_to_raw <- function(raw_df_fid, merge_map, sample_cols) {
  raw_df_fid <- as.data.frame(raw_df_fid, check.names = FALSE, stringsAsFactors = FALSE)

  if (is.null(merge_map) || nrow(merge_map) == 0) return(raw_df_fid)
  if (!".FID" %in% names(raw_df_fid)) return(raw_df_fid)

  sample_cols <- intersect(sample_cols, names(raw_df_fid))
  if (!length(sample_cols)) return(raw_df_fid)

  mm <- as.data.frame(merge_map, stringsAsFactors = FALSE)
  mm <- mm[mm$Feature %in% raw_df_fid$.FID & mm$Rep %in% raw_df_fid$.FID, , drop = FALSE]

  if (!nrow(mm)) return(raw_df_fid)

  for (rep in unique(mm$Rep)) {
    members <- unique(mm$Feature[mm$Rep == rep])
    members <- intersect(members, raw_df_fid$.FID)

    if (length(members) <= 1) next

    rep_idx <- match(rep, raw_df_fid$.FID)
    member_idx <- match(members, raw_df_fid$.FID)

    for (sc in sample_cols) {
      raw_df_fid[rep_idx, sc] <- sum(
        suppressWarnings(as.numeric(raw_df_fid[member_idx, sc])),
        na.rm = TRUE
      )
    }
  }

  # Remove non-representative merged rows
  remove_features <- setdiff(unique(mm$Feature), unique(mm$Rep))
  raw_df_fid <- raw_df_fid[!raw_df_fid$.FID %in% remove_features, , drop = FALSE]

  raw_df_fid
}

.mc_preferred_adduct_reps <- function(
    peaks, fam_map, edges, preferred, max_drop = 10) {

  if (!is.numeric(max_drop) ||
      length(max_drop) != 1L ||
      !is.finite(max_drop) ||
      max_drop < 0 || max_drop > 100) {
    stop("Preferred-ion intensity difference must be between 0 and 100%.")
  }

  if (!nrow(fam_map)) {
    return(data.frame(
      peak_id = character(),
      keep_rep = logical()
    ))
  }

  preferred <- trimws(as.character(preferred))
  preferred <- unique(
    preferred[!is.na(preferred) & nzchar(preferred)]
  )

  # Preserve the original peak order, including tie-breaking.
  nodes <- peaks[
    as.character(peaks$peak_id) %in% as.character(fam_map$peak_id),
    ,
    drop = FALSE
  ]

  nodes$family_id <- as.character(
    fam_map$family_id[
      match(as.character(nodes$peak_id),
            as.character(fam_map$peak_id))
    ]
  )

  if (anyNA(nodes$family_id) ||
      any(!is.finite(nodes$int)) ||
      any(nodes$int < 0)) {
    stop(
      "Preferred-ion selection requires finite, ",
      "nonnegative mean intensities."
    )
  }

  family <- setNames(
    nodes$family_id,
    as.character(nodes$peak_id)
  )

  # Use only accepted edges within the same final family.
  from_family <- family[as.character(edges$from)]
  to_family <- family[as.character(edges$to)]

  valid <- !is.na(from_family) &
    !is.na(to_family) &
    from_family == to_family

  edges <- edges[which(valid), , drop = FALSE]

  # Match the assignment belonging to each endpoint.
  # Exact matching avoids treating M+H+Na as M+H.
  preferred_ids <- unique(c(
    as.character(edges$from[
      trimws(as.character(edges$from_adduct)) %in% preferred
    ]),
    as.character(edges$to[
      trimws(as.character(edges$to_adduct)) %in% preferred
    ])
  ))

  groups <- split(seq_len(nrow(nodes)), nodes$family_id)

  chosen <- vapply(groups, function(ii) {

    maximum <- max(nodes$int[ii])

    eligible <- ii[
      nodes$int[ii] >= maximum * (1 - max_drop / 100) &
        as.character(nodes$peak_id[ii]) %in% preferred_ids
    ]

    # No qualifying preferred candidate: retain the original maximum.
    if (!length(eligible)) eligible <- ii

    as.character(
      nodes$peak_id[
        eligible[which.max(nodes$int[eligible])]
      ]
    )
  }, character(1))

  data.frame(
    peak_id = unname(chosen),
    keep_rep = TRUE,
    stringsAsFactors = FALSE
  )
}

select_consistent_nm <- function(edges, fam_map, peaks) {

  empty_edges <- edges[0, , drop = FALSE]
  empty_map <- fam_map[0, , drop = FALSE]
  empty_map$neutral_mass <- numeric(0)

  if (!nrow(edges) || !nrow(fam_map)) {
    return(list(edges = empty_edges, fam_map = empty_map))
  }

  intensity <- setNames(
    as.numeric(peaks$int),
    as.character(peaks$peak_id)
  )
  intensity[!is.finite(intensity)] <- -Inf

  feature_id <- setNames(
    as.character(peaks$Feature),
    as.character(peaks$peak_id)
  )

  # Assign edge rows to their original family once.
  family_by_pid <- setNames(
    as.character(fam_map$family_id), as.character(fam_map$peak_id)
  )
  edge_family <- unname(family_by_pid[as.character(edges$from)])
  same_family <- !is.na(edge_family) &
    edge_family == unname(family_by_pid[as.character(edges$to)])
  edge_rows <- split(
    which(same_family %in% TRUE), edge_family[same_family %in% TRUE]
  )

  edge_results <- map_results <- list()

  for (family in sort(unique(as.character(fam_map$family_id)))) {

    e <- edges[edge_rows[[family]], , drop = FALSE]

    e <- e[
      is.finite(e$nm_lo) &
        is.finite(e$nm_hi) &
        e$nm_lo <= e$nm_hi &
        is.finite(e$r),
      , drop = FALSE
    ]

    if (!nrow(e)) next

    nm_family_number <- 0L
    
    repeat {
    
      if (!nrow(e)) break

    # Cache vectors and integer graph endpoints for this iteration.
    from <- as.character(e$from)
    to <- as.character(e$to)
    lo <- e$nm_lo
    hi <- e$nm_hi
    r_values <- e$r
    pair_keys <- paste(pmin(from, to), pmax(from, to), sep = "|")
    node_ids <- unique(c(from, to))
    from_n <- match(from, node_ids)
    to_n <- match(to, node_ids)

    # Check interval boundaries and the regions between them.
    # Together these cover every possible set of compatible edges.
    bounds <- sort(unique(c(e$nm_lo, e$nm_hi)))

    mids <- if (length(bounds) > 1L) {
      head(bounds, -1L) + diff(bounds) / 2
    } else {
      numeric(0)
    }

    candidates <- sort(unique(c(bounds, mids)))
    seen <- new.env(hash = TRUE, parent = emptyenv())
    choices <- list()

    for (mass in candidates) {

      active <- which(lo <= mass & hi >= mass)
      if (!length(active)) next

      # Avoid evaluating the same edge set repeatedly.
      signature <- paste(active, collapse = ",")

      if (exists(signature, envir = seen, inherits = FALSE)) next
      assign(signature, TRUE, envir = seen)

      g <- igraph::graph_from_edgelist(
        cbind(from_n[active], to_n[active]), directed = FALSE
      )
      membership <- igraph::components(g)$membership

      for (node_numbers in split(seq_along(membership), membership)) {
        if (length(node_numbers) < 2L) next
        ids <- node_ids[node_numbers]
        rows <- active[
          membership[from_n[active]] == membership[node_numbers[1L]]
        ]

        # Count correlation once per unique feature pair.
        pair_r <- r_values[rows][!duplicated(pair_keys[rows])]
        
        feature_charges <- split(
          c(e$from_charge[rows], e$to_charge[rows]),
          c(from[rows], to[rows])
        )
        
        mean_charge <- mean(vapply(
          feature_charges,
          min,
          numeric(1)
        ))

        choices[[length(choices) + 1L]] <- list(
          ids = ids,
          rows = rows,
          mass = mass,
          n = length(ids),
          mean_r = mean(pair_r),
          max_int = max(intensity[ids]),
          charge = mean_charge,
          key = paste(sort(feature_id[ids]), collapse = "|")
        )
      }
    }

    if (!length(choices)) break

    ranking <- data.frame(
      n = vapply(choices, function(x) x$n, integer(1)),
      mean_r = vapply(choices, function(x) x$mean_r, numeric(1)),
      max_int = vapply(choices, function(x) x$max_int, numeric(1)),
      key = vapply(choices, function(x) x$key, character(1)),
      charge = vapply(choices, function(x) x$charge, numeric(1)),
      mass = vapply(choices, function(x) x$mass, numeric(1))
    )

    winner <- order(
      -ranking$n,
      -ranking$mean_r,
      -ranking$max_int,
      ranking$charge, 
      -ranking$mass,
      ranking$key,
      method = "radix"
    )[1L]

    best <- choices[[winner]]
    selected_edges <- e[best$rows, , drop = FALSE]

    # One compatible neutral mass within the shared interval.
    common_mass <- max(selected_edges$nm_lo) +
      (min(selected_edges$nm_hi) -
         max(selected_edges$nm_lo)) / 2

    selected_map <- fam_map[
      fam_map$family_id == family &
        fam_map$peak_id %in% best$ids,
      , drop = FALSE
    ]

    nm_family_number <- nm_family_number + 1L

    selected_map$family_id <- paste0(
      family, "_NM", nm_family_number
    )

    selected_map$neutral_mass <- common_mass

    edge_results[[length(edge_results) + 1L]] <- selected_edges
    map_results[[length(map_results) + 1L]] <- selected_map

    # Exclude all assigned members from further family selection.
    # Their selected edges and family assignments are already stored.
    e <- e[
      !(e$from %in% best$ids) &
        !(e$to %in% best$ids),
      , drop = FALSE
    ]

  } # End repeat loop
  } # End original-family loop

  list(
    edges = if (length(edge_results)) {
      dplyr::bind_rows(edge_results)
    } else {
      empty_edges
    },

    fam_map = if (length(map_results)) {
      dplyr::bind_rows(map_results)
    } else {
      empty_map
    }
  )
}

built_in_adducts_full <- function() {
  tibble::tibble(
    Name = c("M+H", "M+NH4", "M+Na", "M+K", "M+", "M-H", "M-2H", "M-3H", "M+FA-H", "M+Hac-H", "M-", "M+3H", "M+2H+Na", "M+H+2Na", "M+3Na", "M+2H", "M+H+NH4", "M+H+Na", "M+H+K", "M+ACN+2H", "M+2Na", "M+2ACN+2H", "M+3ACN+2H", "M+CH3OH+H", "M+ACN+H", "M+2Na-H", "M+IsoProp+H", "M+ACN+Na", "M+2K-H", "M+DMSO+H", "M+2ACN+H", "M+IsoProp+Na", "2M+H", "2M+NH4", "2M+Na", "2M+3H2O+2H", "2M+K", "2M+ACN+H", "2M+ACN+Na", "M-H2O-H", "M+Na-2H", "M+Cl", "M+K-2H", "M+Br", "M+TFA-H", "2M-H", "2M+FA-H", "2M+Hac-H", "3M-H"),
    calc = c("M+1.007276", "M+18.033823", "M+22.989218", "M+38.963158", "M-0.00054858", "M-1.007276", "M/2-1.007276", "M/3-1.007276", "M+44.998201", "M+59.013851", "M+0.00054858", "M/3+1.007276", "M/3+8.334590", "M/3+15.661905952", "M/3+22.989218", "M/2+1.007276", "M/2+9.520550", "M/2+11.998247", "M/2+19.985217", "M/2+21.520550", "M/2+22.989218", "M/2+42.033823", "M/2+62.547097", "M+33.033489", "M+42.033823", "M+44.971160", "M+61.06479133", "M+64.015765", "M+76.919040", "M+79.02122", "M+83.060370", "M+83.046736", "2M+1.007276", "2M+18.033823", "2M+22.989218", "M+28.02312", "2M+38.963158", "2M+42.033823", "2M+64.015765", "M-19.017841136", "M+20.974666", "M+34.969402", "M+36.948606", "M+78.918885", "M+112.985586", "2M-1.007276", "2M+44.998201", "2M+59.013851", "3M-1.007276"),
    Charge = c("1", "1", "1", "1", "1", "-1", "-2", "-3", "-1", "-1", "-1", "3", "3", "3", "3", "2", "2", "2", "2", "2", "2", "2", "2", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "2", "1", "1", "1", "-1", "-1", "-1", "-1", "-1", "-1", "-1", "-1", "-1", "-1"),
    Mult = c("1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "1", "2", "2", "2", "2", "2", "2", "2", "1", "1", "1", "1", "1", "1", "2", "2", "2", "3"),
    Mass = c("1.007276", "18.033823", "22.989218", "38.963158", "-5.49E-04", "-1.007276", "-1.007276", "-1.007276", "44.998201", "59.013851", "5.49E-04", "1.007276", "8.33459", "15.661905952", "22.989218", "1.007276", "9.52055", "11.998247", "19.985217", "21.52055", "22.989218", "42.033823", "62.547097", "33.033489", "42.033823", "44.97116", "61.06479133", "64.015765", "76.91904", "79.02122", "83.06037", "83.046736", "1.007276", "18.033823", "22.989218", "28.02312", "38.963158", "42.033823", "64.015765", "-19.017841136", "20.974666", "34.969402", "36.948606", "78.918885", "112.985586", "-1.007276", "44.998201", "59.013851", "-1.007276"),
    Ion_mode = c("positive", "positive", "positive", "positive", "positive", "negative", "negative", "negative", "negative", "negative", "negative", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "positive", "negative", "negative", "negative", "negative", "negative", "negative", "negative", "negative", "negative", "negative"),
    Formula_add = c("H1", "N1H4", "Na1", "K1", "FALSE", "FALSE", "FALSE", "FALSE", "C1O2H2", "C2O2H4", "FALSE", "H3", "H2Na1", "H1Na2", "Na3", "H2", "H1N1H4", "H1Na1", "H1K1", "C2H5N1", "Na2", "C4H8N2", "C6H11N3", "C1H5O1", "C2H4N1", "Na2", "C3H9O1", "C2H3N1Na1", "K2", "C2H7S1O1", "C4H7N2", "C3H8O1Na1", "H1", "N1H4", "Na1", "H8O3", "K1", "C2H4N1", "C2H3N1Na1", "FALSE", "Na1", "Cl1", "K1", "Br1", "C2F3O2H1", "FALSE", "C1O2H2", "C2O2H4", "FALSE"),
    Formula_ded = c("FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "H1", "H2", "H3", "H1", "H1", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "H1", "FALSE", "FALSE", "H1", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", "H3O1", "H2", "FALSE", "H2", "FALSE", "H1", "H1", "H1", "H1", "H1"),
    Multi = c("1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "2 ", "2 ", "2 ", "2 ", "2 ", "2 ", "2 ", "1 ", "1 ", "1 ", "1 ", "1 ", "1 ", "2 ", "2 ", "2 ", "3 ")
  ) |>
    dplyr::mutate(
      Charge = as.integer(Charge),
      Mult   = as.integer(Mult),
      Mass   = as.numeric(Mass),
      Multi  = as.integer(trimws(Multi))
    )
}

built_in_neutral_losses_full <- function() {
  tibble::tibble(
    `Accurate Mass` = c("1.008", "15.023", "15.995", "16.019", "16.031", "17.003", "17.027", "18.011", "20.006", "26.003", "27.011", "27.995", "28.019", "28.031", "29.003", "29.039", "29.998", "30.011", "31.006", "31.018", "31.042", "31.972", "32.026", "33.034", "33.988", "34.969", "35.977", "36.021", "42.011", "42.022", "42.047", "43.006", "43.055", "43.99", "44.037", "44.05", "44.998", "45.021", "45.058", "45.993", "46.005", "47.001", "48.003", "48.009", "48.988", "49.992", "55.006", "55.99", "56.998", "57.021", "57.993", "58.005", "59.073", "59.996", "60.021", "60.021", "61.016", "62", "62.996", "63.962", "63.972", "63.998", "68.995", "71.037", "71.985", "73.004", "73.988", "74", "74.019", "75.032", "75.991", "76.031", "77.039", "77.998", "78.047", "78.918", "79.926", "79.957", "79.966", "80.965", "81.045", "81.972", "83.985", "84.094", "85.028", "85.988", "87.032", "87.991", "90.032", "91.967", "91.986", "93.96", "97.977", "99.98", "102.068", "103.986", "105.025", "107.05", "108.058", "109.011", "111.98", "119.981", "120.042", "121.02", "123.958", "127.912", "129.043", "129.043", "130.063", "132.042", "133.984", "141.019", "146.058", "146.069", "154.003", "156.115", "161.069", "162.053", "163.03", "164.068", "171.09", "172.014", "176.026", "176.032", "178.041", "179.079", "185.009", "189.04", "194.043", "197.045", "203.079", "221.09", "225.077", "228.04", "248.053", "250.062", "260.03", "261.028", "266.064", "273.096", "275.112", "277.056", "306.076", "307.084", "316.056", "341.132"),
    `Neutral Loss` = c("H", "CH3", "O", "NH2", "CH4", "OH", "NH3", "H2O", "HF", "CN", "HCN", "CO", "H2CN", "C2H4", "HCO", "C2H5", "NO", "formaldehyde", "HNO", "CH2OH", "CH3NH2", "S", "CH3OH", "CH3+H2O", "H2S", "Cl", "HCl", "H2O+H2O", "CH2CO", "CH2N2", "C3H6", "HNCO", "C3H7", "CO2", "NH3+HCN", "N(CH3)2", "COOH", "NH3+CO or HCN+H2O", "C2H7N", "NO2", "HCOOH(H2+CO2 or H2O+CO)", "NO+OH", "CH4S", "H2O+NO", "H3PO4 from 2+ charge state", "CH3Cl", "HCN+CO", "CO+CO", "CO+CO+H", "Methyl isocyanate", "NO+CO", "C2H2O2", "trimethylamine", "NO+NO", "CH3COOH", "HCOO+CH3", "CO2+NH3", "H2O+CO2", "HNO3", "SO2", "HCl+CO", "methylsulfenic acid", "CF3", "dehydroalanine", "CO2+CO", "NO2+HCN", "NO2+CO", "H2O+CO+CO", "C3H6S", "Glycine", "NO+NO2", "benzyne", "phenyl radical", "CH2N2+HCl", "benzene", "Br", "HBr", "SO3", "HPO3", "HSO3", "Histidine side chain", "H2SO3", "CO+CO+CO", "C3H6+C3H6", "HCNO+CH2N2", "NO+CO+CO", "C3H5NO2", "NO+NO+CO", "C3H6O3", "CO+CO+HCl", "NO2+NO2", "SO2+NO", "H3PO4", "CO2+CO+CO", "HC(=O)OC4H9", "NO+NO2+CO", "C3H7NOS", "tyrosine side-chain", "tyrosine side-chain+hydrogen", "phenylthio radical", "4CO", "NO2+NO2+CO", "C4H8O4", "Cystein", "SO2+NO+NO", "HI", "Pyroglutamic acid", "C5H7NO3", "Anhydro-dideoxyhexose", "Anhydro-pentose", "NO2+NO+NO+CO", "C2H8O4NP", "Anhydro-deoxyhexose", "Glutamine", "C3H7O5P", "HNE", "Anhydro-aminodeoxyhexose", "Anhydrohexose", "acetylcysteine", "Rhamnose", "C8H13NO3", "C3H9O6P", "CysGly(neg)", "Anhydroglucuronic-acid", "CysGly(pos)", "C6H13NO5", "C3H8NO6P", "C3H12NO6P", "Glucuronic-acid", "C5H12NO5P", "Anhydro-N-acetylglucosamine", "N-acetylglucosamine", "C7H16NO5P", "C6H13O7P", "AnhydromalonylGlc", "gamma-GluCys", "C6H13O9P", "C6H13O9S", "MalonylGlc", "Î³-GluAlaGly-2H", "Î³-GluAlaGly(pos)", "C6H16NO9P", "Glutathione(neg)", "Glutathione", "C9H17O10P", "C12H23NO10"),
    Formula = c("H", "CH3", "O", "NH2", "CH4", "OH", "NH3", "H2O", "HF", "CN", "HCN", "CO", "H2CN", "C2H4", "HCO", "C2H5", "NO", "CH2O", "HNO", "CH3O", "CH5N", "S", "CH4O", "CH5O", "H2S", "Cl", "HCl", "H4O2", "C2H2O", "CH2N2", "C3H6", "CHNO", "C3H7", "CO2", "CH4N2", "C2H6N", "CHO2", "CH3NO", "C2H7N", "NO2", "CH2O2", "HO2N", "CH4S", "H2NO2", "H3O4P/2", "CH3Cl", "C2HNO", "CO+CO", "C2HO2", "C2H3NO", "CNO2", "C2H2O2", "C3H9N", "N2O2", "C2H4O2", "C2H4O2", "CH3NO2", "CH2O3", "HNO3", "SO2", "CHOCl", "CH4OS", "CF3", "C3H5NO", "C2O3", "CHNO2", "CNO3", "C2H2O3", "C3H6S", "C2H5NO2", "N2O3", "C6H4", "C6H5", "CH3N2Cl", "C6H6", "Br", "HBr", "SO3", "HPO3", "HSO3", "C4H5N2", "H2SO3", "C3O3", "C6H12", "C2H3N3O", "C2NO3", "C3H5NO2", "CN2O3", "C3H6O3", "C2HO2Cl", "N2O4", "NO3S", "H3PO4", "C3O4", "C5H10O2", "CN2O4", "C3H7NOS", "C7H7O", "C7H8O", "C6H5S", "4CO", "CN2O5", "C4H8O4", "C3H7NO2S", "N2O4S", "HI", "C5H7NO3", "C5H7NO3", "C6H10O3", "C5H8O4", "CN3O5", "C2H8O4NP", "C6H10O4", "C5H10N2O3", "C3H7O5P", "C9H16O2", "C6H11NO4", "C6H10O5", "C5H9NO3S", "C6H12O5", "C8H13NO3", "C3H9O6P", "C5H8N2O3S", "C6H8O6", "C5H10N2O3S", "C6H13NO5", "C3H8NO6P", "C3H12NO6P", "C6H10O7", "C5H12NO5P", "C8H13NO5", "C8H15NO6", "C7H16NO5P", "C6H13O7P", "C9H12O8", "C8H14N2O5S", "C6H13O9P", "C6H13O9S", "C9H14O9", "C10H15N3O6", "C10H17N3O6", "C6H16NO9P", "C10H16N3O6S", "C10H17N3O6S", "C9H17O10P", "C12H23NO10"),
    Pos = c("-", "+", "-", "+", "-", "+", "+", "+", "-", "-", "+", "+", "-", "-", "-", "-", "+", "+", "-", "+", "+", "-", "+", "-", "+", "-", "+", "-", "+", "-", "+", "+", "+", "+", "-", "-", "+", "+", "+", "+", "+", "-", "+", "+", "+", "+", "+", "+", "+", "+", "+", "+", "+", "-", "+", "-", "+", "-", "-", "-", "-", "+", "+", "+", "+", "-", "+", "-", "+", "-", "-", "-", "+", "+", "+", "-", "-", "+", "+", "+", "-", "+", "-", "-", "-", "-", "-", "+", "+", "-", "-", "-", "+", "+", "+", "+", "+", "-", "+", "+", "+", "+", "+", "+", "-", "+", "+", "-", "+", "+", "-", "+", "+", "+", "+", "+", "+", "+", "+", "-", "-", "+", "-", "+", "+", "+", "+", "+", "+", "-", "+", "+", "-", "-", "+", "+", "+", "+", "+", "+", "+", "+", "-", "+", "-", "+"),
    Neg = c("-", "-", "-", "-", "-", "+", "-", "-", "-", "-", "+", "+", "+", "-", "-", "-", "+", "+", "+", "-", "-", "-", "-", "+", "-", "-", "-", "-", "-", "+", "-", "-", "-", "+", "-", "-", "-", "-", "-", "+", "+", "+", "-", "-", "-", "-", "-", "-", "-", "-", "-", "-", "-", "-", "-", "+", "-", "+", "+", "+", "-", "-", "-", "-", "-", "-", "+", "-", "-", "-", "-", "+", "-", "-", "-", "-", "-", "+", "-", "-", "+", "-", "-", "-", "+", "-", "+", "-", "-", "-", "-", "+", "-", "-", "-", "-", "-", "+", "-", "-", "-", "-", "-", "+", "+", "-", "-", "+", "-", "-", "+", "-", "+", "-", "-", "-", "-", "-", "-", "+", "+", "-", "+", "+", "-", "-", "-", "-", "-", "+", "+", "-", "+", "+", "-", "+", "-", "-", "-", "+", "-", "-", "+", "-", "+", "-"),
    `Ion source` = c("ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI/NCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI", "ESI/APCI", "ESI/APCI", "ESI/APCI", "ESI", "ESI", "ESI", "ESI/APCI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI", "ESI/APCI", "ESI", "ESI", "ESI/APCI", "ESI", "ESI"),
    `substructure or compound class` = c("Aromatic amines ", "Aromatic N-methylamines, methoxy derivative, tert. Butyl ", "Nitrotoluenes ", "Aromatic amines ", "Methoxy derivatives ", "Nitroaromatic compounds[1], N-oxides[2] ", "Aliph. amines (arom. amines), oximes ", "Carboxylic acids, aldehydes, ester ", "Fluorides ", "Nitrile ", "Amines, aromatic nitrile, aminosulfonic acids ", "aldehydes,ketones, nitroaromatic compounds ", "Aromatic amine ", "Triazines ", "Nitroaromatics, anthraquinones ", "Ethyl derivatives ", "Nitroaromatics ", "Aldehydes* ", "Nitroaromatics ", "Ethanolaminoanthraquinones ", "Aromatic N-methyl groups ", "Sulfur compounds ", "Methyl esters ", "Aromatic methoxy group ", "Thiols* ", "Chlorides ", "Chlorides ", "Dihydroxy compounds ", "N-acetyl derivatives ", "Arginine ", "Triazines ", "Citrulline containing peptides ", "Isopropyl derivatives ", "Carboxylic acids, carbamates ", "Aromatic diamines ", "Aromatic dimethylamines ", "Carboxylic acids ", "Aminoanthraquinones ", "Amitriptyline ", "Nitroaromatics ", "Carboxylic acids ", "Nitroaromatics ", "Methyl sufide* ", "Nitroaldehydes ", "Phosphates of 2+ charge state (especially phosphoserine and phosphothreonine) ", "Chloride adduct of Phosphatidylcholines (PC) ", "Aminoanthrachinones ", "Methoxycarboxylic acids, anthraquinones, hydroxycarboxylic acids ", "Anthraquinones ", "N-methyl carbamate ", "Nitroaromatics, hydroxyaldehydes ", "Naphthoxylcarboxylic acid ", "Phosphatidylcholines (PC) ", "Nitroaromatics ", "Î±,Î²-unsaturated acids* ", "Phosphatidylcholines (PC) ", "Aminocarboxylic acids ", "Carboxylic acids ", "Nitrate group ", "Sulfonic acids, sulfonates ", "Chloroanthraquinones ", "Methionine sulfoxide ", "Aromatic trifluoromethyl ", "Serine residue ", "Hydroxycarboxylic acids ", "Nitroanilines ", "Nitroaldehydes, nitroaromatics ", "Hydroxyanthraquinones ", "Methionine side chain ", "Glycine conjugate, CysGly conjugate, glutathione conjugate ", "Nitroaromatics ", "Phenyl(in deferasirox) ", "Phenyl ", "Triazines ", "Phenyl ", "Bromides ", "Bromides ", "Sulfonic acids ", "Phophates (especially phosphotyrosine and phosphohistidine) ", 
                                         "Sulfonic acids ", "Histidine residue ", "Sulfonate group ", "Anthraquinones ", "Triazines ", "Hydroxytriazines ", "Nitroaromatics ", "Phosphatidylserines (PS) ", "Nitroaromatics ", "Metal-monosaccharide complexes ", "Chloroanthraquinones ", "Nitroaromatics ", "Nitrosulfonic acids ", "Phophates (especially phosphoserine and phosphothreonine) ", "Anthraquinone carboxylic acids ", "Butylesters of most amino acids ", "Nitroaromatics ", "Alkylated methionine ", "Peptides with tyrosyl residue ", "Peptides with tyrosyl residue ", "Phenylthio compounds ", "Hydroxyanthraquinones ", "Nitroaromatics ", "Metal-monosaccharide complexes ", "Cysteine conjugates ", "Nitrosulfonic acids ", "Aromatic iodides ", "Aliphatic-GSH(glutathione conjugates) ", "N-Acetylcysteines ", "Dideoxyhexoside ", "Pentoside ", "Nitroaromatics, trinitrocarboxylic acids ", "Phosphatidylethanolamines (PE) or Lyso-PE  ", "Deoxyhexoside ", "Conjugate with gamma-GluCys or glutathione ", "Lysophosphatidic acids (Lyso-PA) ", "4-hydroxy-2-nonenal (HNE)-containing peptides ", "Aminodeoxyhexoside ", "Hexoside ", "N-acetylcysteine conjugate ", "Rhamonoside ", "N-acetyl-L-lysine side chain ", "Lysophosphatidylglycerols (Lyso-PG) ", "Gly-cysteinyl ", "Glucuronides ", "Gly-cysteinyl ", "Monogalactosyldiacylglycerols (MGDG) ", "Phosphatidylserines (PS) ", "Phosphatidylglycerols (PG) ", "Glucuronides (benzylic) ", "Lysophosphatidylethanolamines (Lyso-PE) ", "Conjugate with N-acetylglucosamine (benzylic) ", "Conjugate with N-acetylglucosamine ", "Lysophosphatidylcholines (Lyso-PC) ", "Lysophosphatidylglycerols (Lyso-PG) ", "Malonylglucuronides ", "Conjugate with gamma-GluCys ", "Lysophosphatidylinositols (Lyso-PI) ", "Sulfoquinovosyldiacylglycerols (SQDG) ", "Malonylglucuronides (benzylic) ", "GSH(glutathione conjugates) ", "Aryl-GSH(glutathione conjugates) ", "Phosphatidylinositols (PI) ", "GSH(glutathione conjugates) ", "Glutathione conjugates ", "Lysophosphatidylinositols (Lyso-PI) ", "Digalactosyldiacylglycerols (DGDG) ")
  ) |> dplyr::mutate(`Accurate Mass` = as.numeric(`Accurate Mass`))
}

# --------------------------
# STEP 3: QC value filters
# --------------------------
resolve_labs <- function(ds_with_label, value_groups) {
  if ("Label" %in% names(ds_with_label)) {
    labs_all <- unique(ds_with_label$Label)
    if (!is.null(value_groups) && length(value_groups) > 0) {
      intersect(as.character(value_groups), labs_all)
    } else {
      labs_all
    }
  } else character(0)
}

keep_true_cols <- function(one_row_df) {
  if (!nrow(one_row_df)) return(character(0))
  nm <- names(one_row_df)
  ok <- vapply(one_row_df, function(x) isTRUE(x[[1]]), logical(1))
  nm[ok]
}

keep_by_zeros <- function(ds, feats, mode, labs, zero_metric, zero_cutoff) {
  zcut <- suppressWarnings(as.numeric(zero_cutoff))
  if (!is.finite(zcut)) return(character(0))
  zm <- zero_metric %||% "count"
  if (!zm %in% c("count", "percent")) zm <- "count"
  if (!"Label" %in% names(ds)) mode <- "pooled"

  if (mode == "pooled") {
    ds_sub <- if ("Label" %in% names(ds) && length(labs)) filter(ds, Label %in% labs) else ds
    if (!nrow(ds_sub)) return(character(0))
    vec <- vapply(ds_sub[feats], function(x) {
      if (zm == "percent") mean(x == 0, na.rm = TRUE) * 100 else sum(x == 0, na.rm = TRUE)
    }, numeric(1))
    return(names(vec)[is.finite(vec) & vec < zcut])
  }

  st <- ds %>%
    group_by(Label) %>%
    summarise(across(all_of(feats),
                     ~ if (zm == "percent") mean(.x == 0, na.rm = TRUE) * 100 else sum(.x == 0, na.rm = TRUE)),
              .groups = "drop") %>%
    filter(Label %in% labs)
  if (!nrow(st)) return(character(0))

  pred <- if (mode == "group_every") all else any
  keep_df <- st %>% select(-Label) %>% summarise(across(everything(), ~ pred(.x < zcut, na.rm = TRUE)))
  keep_true_cols(keep_df)
}

keep_by_mean <- function(ds, feats, mode, labs, mean_cutoff) {
  mcut <- suppressWarnings(as.numeric(mean_cutoff))
  if (!is.finite(mcut)) return(character(0))
  if (!"Label" %in% names(ds)) mode <- "pooled"

  if (mode == "pooled") {
    ds_sub <- if ("Label" %in% names(ds) && length(labs)) filter(ds, Label %in% labs) else ds
    if (!nrow(ds_sub)) return(character(0))
    vec <- vapply(ds_sub[feats], function(x) mean(x, na.rm = TRUE), numeric(1))
    return(names(vec)[is.finite(vec) & vec >= mcut])
  }

  st <- ds %>%
    group_by(Label) %>%
    summarise(across(all_of(feats), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
    filter(Label %in% labs)
  if (!nrow(st)) return(character(0))

  pred <- if (mode == "group_every") all else any
  keep_df <- st %>% select(-Label) %>% summarise(across(everything(), ~ pred(.x >= mcut, na.rm = TRUE)))
  keep_true_cols(keep_df)
}

keep_by_rsd <- function(ds, feats, mode, labs, rsd_cutoff) {
  rcut <- suppressWarnings(as.numeric(rsd_cutoff))
  if (!is.finite(rcut)) return(character(0))
  if (!"Label" %in% names(ds)) mode <- "pooled"

  if (mode == "pooled") {
    ds_sub <- if ("Label" %in% names(ds) && length(labs)) filter(ds, Label %in% labs) else ds
    if (!nrow(ds_sub)) return(character(0))
    vec <- vapply(ds_sub[feats], calc_rsd, numeric(1))
    return(names(vec)[is.finite(vec) & vec <= rcut])
  }

  st <- ds %>%
    group_by(Label) %>%
    summarise(across(all_of(feats), ~ calc_rsd(.x)), .groups = "drop") %>%
    filter(Label %in% labs)
  if (!nrow(st)) return(character(0))

  pred <- if (mode == "group_every") all else any
  #keep_df <- st %>% select(-Label) %>% summarise(across(everything(), ~ pred(.x <= rcut, na.rm = TRUE)))
  keep_df <- st %>%
  select(-Label) %>%
  summarise(across(everything(), ~ {
  passes <- is.finite(.x) & (.x <= rcut)
  pred(passes)
}))
  
  keep_true_cols(keep_df)
}

keep_by_min <- function(ds, feats, mode, labs, min_cutoff) {
  mcut <- suppressWarnings(as.numeric(min_cutoff))
  if (!is.finite(mcut)) return(character(0))
  if (!"Label" %in% names(ds)) mode <- "pooled"

  if (mode == "pooled") {
    ds_sub <- if ("Label" %in% names(ds) && length(labs)) filter(ds, Label %in% labs) else ds
    if (!nrow(ds_sub)) return(character(0))
    vec <- vapply(ds_sub[feats], function(x) {
      v <- suppressWarnings(min(x, na.rm = TRUE))
      if (!is.finite(v)) NA_real_ else v
    }, numeric(1))
    return(names(vec)[is.finite(vec) & vec >= mcut])
  }

  st <- ds %>%
    group_by(Label) %>%
    summarise(across(all_of(feats), ~ {
      v <- suppressWarnings(min(.x, na.rm = TRUE))
      if (!is.finite(v)) NA_real_ else v
    }), .groups = "drop") %>%
    filter(Label %in% labs)
  if (!nrow(st)) return(character(0))

  pred <- if (mode == "group_every") all else any
  keep_df <- st %>% select(-Label) %>% summarise(across(everything(), ~ pred(.x >= mcut, na.rm = TRUE)))
  keep_true_cols(keep_df)
}

# Validate D-ratio settings.
# Returns NULL when valid, otherwise an explanatory message.
dratio_problem <- function(ds, value_groups, qc_group, cutoff) {
  if (!"Label" %in% names(ds)) {
    return("D-ratio requires sample group labels.")
  }

  available <- unique(as.character(ds$Label))
  available <- available[!is.na(available) & nzchar(available)]

  if (length(qc_group) != 1L ||
      is.na(qc_group) ||
      !nzchar(qc_group) ||
      !qc_group %in% available) {
    return("D-ratio: select a QC group.")
  }

  if (sum(ds$Label %in% qc_group) < 2L) {
    return("D-ratio requires at least two samples in the selected QC group.")
  }

  biological_groups <- setdiff(
    resolve_labs(ds, value_groups),
    qc_group
  )
  biological_groups <- biological_groups[
    !is.na(biological_groups) & nzchar(biological_groups)
  ]

  if (!length(biological_groups)) {
    return(
      paste(
        "D-ratio: select at least one biological group",
        "different from the QC group, or leave Group(s) to evaluate empty."
      )
    )
  }

  cutoff <- suppressWarnings(as.numeric(cutoff))
  if (length(cutoff) != 1L || !is.finite(cutoff) || cutoff < 0) {
    return("D-ratio: enter a finite, non-negative threshold in percent.")
  }

  NULL
}


# Shared calculation for filtering and plotting.
dratio_values <- function(ds, feats, mode, value_groups, qc_group) {
  biological_groups <- setdiff(
    resolve_labs(ds, value_groups),
    qc_group
  )
  biological_groups <- biological_groups[
    !is.na(biological_groups) & nzchar(biological_groups)
  ]

  safe_sd <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 2L) return(NA_real_)
    stats::sd(x)
  }

  qc_sd <- vapply(
    ds[ds$Label %in% qc_group, feats, drop = FALSE],
    safe_sd,
    numeric(1)
  )

  make_values <- function(groups, label) {
    biological_sd <- vapply(
      ds[ds$Label %in% groups, feats, drop = FALSE],
      safe_sd,
      numeric(1)
    )

    value <- rep(NA_real_, length(feats))
    valid <- is.finite(qc_sd) &
      is.finite(biological_sd) &
      biological_sd > 0

    value[valid] <- 100 * qc_sd[valid] / biological_sd[valid]

    tibble::tibble(
      Label = label,
      Feature = feats,
      value = value
    )
  }

  if (identical(mode, "pooled")) {
    return(make_values(biological_groups, "Pooled"))
  }

  dplyr::bind_rows(lapply(biological_groups, function(group) {
    make_values(group, group)
  }))
}


keep_by_dratio <- function(ds, feats, mode, value_groups,
                           qc_group, dratio_cutoff) {
  problem <- dratio_problem(
    ds, value_groups, qc_group, dratio_cutoff
  )
  if (!is.null(problem)) stop(problem, call. = FALSE)

  if (!length(feats)) return(character(0))

  values <- dratio_values(
    ds, feats, mode, value_groups, qc_group
  )

  pred <- if (identical(mode, "group_every")) all else any

  evaluated <- values %>%
    dplyr::group_by(Feature) %>%
    dplyr::summarise(
      pass = pred(is.finite(value) & value <= dratio_cutoff),
      .groups = "drop"
    )

  evaluated$Feature[evaluated$pass]
}

run_qc_value_filters <- function(ds_with_label, feats_base,
                                filters, mode, value_groups,
                                zero_metric, zero_cutoff, mean_cutoff, rsd_cutoff, min_cutoff,
                                dratio_qc_group = NULL,
                                dratio_cutoff = 50) {

  filters <- (filters %||% character(0))
  filters <- filters[filters %in% c("zeros", "mean", "rsd", "dratio", "min")]

  stats <- list(
    before        = length(feats_base),
    after_final   = length(feats_base),
    removed_zeros = 0L,
    removed_mean  = 0L,
    removed_rsd   = 0L,
    removed_dratio = 0L,
    removed_min   = 0L,
    removed_total = 0L
  )

  if (!length(feats_base)) return(list(keep = character(0), stats = stats))
  if (!length(filters)) return(list(keep = feats_base, stats = stats))

  mode <- mode %||% "group_any"
  labs <- resolve_labs(ds_with_label, value_groups)

  kept_lists <- list()

  if ("zeros" %in% filters) {
    k <- keep_by_zeros(ds_with_label, feats_base, mode, labs, zero_metric, zero_cutoff)
    k <- intersect(feats_base, k)
    stats$removed_zeros <- length(setdiff(feats_base, k))
    kept_lists[["zeros"]] <- k
  }
  if ("mean" %in% filters) {
    k <- keep_by_mean(ds_with_label, feats_base, mode, labs, mean_cutoff)
    k <- intersect(feats_base, k)
    stats$removed_mean <- length(setdiff(feats_base, k))
    kept_lists[["mean"]] <- k
  }
  if ("rsd" %in% filters) {
    k <- keep_by_rsd(ds_with_label, feats_base, mode, labs, rsd_cutoff)
    k <- intersect(feats_base, k)
    stats$removed_rsd <- length(setdiff(feats_base, k))
    kept_lists[["rsd"]] <- k
  }
  if ("dratio" %in% filters) {
    k <- keep_by_dratio(
      ds = ds_with_label,
      feats = feats_base,
      mode = mode,
      value_groups = value_groups,
      qc_group = dratio_qc_group,
      dratio_cutoff = dratio_cutoff
    )

    k <- intersect(feats_base, k)
    stats$removed_dratio <- length(setdiff(feats_base, k))
    kept_lists[["dratio"]] <- k
  }
  if ("min" %in% filters) {
    k <- keep_by_min(ds_with_label, feats_base, mode, labs, min_cutoff)
    k <- intersect(feats_base, k)
    stats$removed_min <- length(setdiff(feats_base, k))
    kept_lists[["min"]] <- k
  }

  keep <- if (length(kept_lists)) Reduce(intersect, kept_lists) else feats_base
  stats$after_final <- length(keep)
  stats$removed_total <- stats$before - stats$after_final
  list(keep = keep, stats = stats)
}

# --------------------------
# Final table builder (aligned)
# --------------------------
build_final_feature_table <- function(raw_df_fid,
                                      sample_keywords = NULL,
                                      sample_cols = NULL,
                                      blank_keep = NULL,
                                      merge_map = NULL,
                                      del_ms = character(0),
                                      final_keep = NULL) {

  raw_df_fid <- as.data.frame(raw_df_fid, check.names = FALSE, stringsAsFactors = FALSE)
  cols <- names(raw_df_fid)

  if (!".FID" %in% cols) {
    stop("Internal .FID column is missing in final table builder.")
  }

  # Validate sample columns; optional merging/summing may be applied via merge_map
  if (!is.null(sample_cols) && length(sample_cols)) {
    sample_cols <- intersect(sample_cols, cols)
    if (!length(sample_cols)) {
      stop("No sample columns found for final build (explicit selection).")
    }
  } else {
    sample_idx <- multi_sample_idx(cols, sample_keywords)
    if (!length(sample_idx)) {
      stop("No sample columns found for final build; check sample keywords.")
    }
    sample_cols <- cols[sample_idx]
  }

  raw2 <- raw_df_fid

  # Step 1: blank/media filter
  if (!is.null(blank_keep)) {
    raw2 <- raw2[raw2$.FID %in% blank_keep, , drop = FALSE]
  }

  # Step 2a: optional real merging for selected MS filters
  # Metadata is kept from representative feature; sample intensities are summed.
    if (!is.null(merge_map) && nrow(merge_map) > 0) {
      raw2 <- apply_merge_map_to_raw(raw2, merge_map, sample_cols)
    }
    
    # Step 2b: remove non-representative redundant/artifact features
    if (length(del_ms)) {
      raw2 <- raw2[!raw2$.FID %in% del_ms, , drop = FALSE]
    }

  # Steps 3/4: QC + peak filters
  if (!is.null(final_keep)) {
    raw2 <- raw2[raw2$.FID %in% final_keep, , drop = FALSE]
  }

  clean_mzmine_export(raw2)
}

# Metadata csv
parse_suffix_list <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))

  x <- as.character(x)
  x <- x[!is.na(x)]

  out <- trimws(unlist(strsplit(x, ",", fixed = TRUE)))
  out[nzchar(out)]
}

clean_sample_names_for_match <- function(x, enabled = FALSE, remove_suffixes = NULL) {
  x0 <- as.character(x)

  # Always normalize basic invisible/string issues
  out <- x0
  out <- gsub("\u00A0", " ", out, fixed = TRUE)
  out <- gsub("[[:space:]]+", " ", out)
  out <- trimws(out)
  out <- gsub('^"|"$', "", out)

  if (!isTRUE(enabled)) {
    return(out)
  }

  suffixes <- unique(parse_suffix_list(remove_suffixes))
  suffixes <- suffixes[nzchar(suffixes)]

  strip_one_suffix <- function(v, sfx) {
    n <- nchar(sfx)
    if (!is.finite(n) || n < 1) return(v)

    hit <- nchar(v) >= n &
      tolower(substr(v, nchar(v) - n + 1, nchar(v))) == tolower(sfx)

    v[hit] <- substr(v[hit], 1, nchar(v[hit]) - n)
    v <- gsub("[[:space:]]+", " ", v)
    trimws(v)
  }

  for (pass in seq_len(20)) {
    old <- out

    for (sfx in suffixes) {
      out <- strip_one_suffix(out, sfx)
    }

    if (identical(old, out)) break
  }

  out[!nzchar(out)] <- x0[!nzchar(out)]
  out
}

guess_metadata_sample_col <- function(cols) {
  candidates <- c(
    "Sample", "sample",
    "SampleName", "sample_name",
    "Filename", "FileName", "filename",
    "File", "Name", "Injection", "Run"
  )

  hit <- candidates[candidates %in% cols]
  if (length(hit)) hit[1] else cols[1]
}

guess_metadata_label_col <- function(cols, sample_col = NULL) {
  cols2 <- setdiff(cols, sample_col)

  candidates <- c(
    "Condition", "condition",
    "Label", "label",
    "Group", "group",
    "Treatment", "treatment",
    "Class", "class"
  )

  hit <- candidates[candidates %in% cols2]
  if (length(hit)) hit[1] else cols2[1]
}

read_metadata_csv <- function(upload, context = "metadata") {
  req(upload)

  ext <- tolower(tools::file_ext(upload$name))
  shiny::validate(need(ext == "csv", paste0("Upload a .csv file for ", context, ".")))

  as.data.frame(
    vroom::vroom(
      upload$datapath,
      delim = ",",
      col_names = TRUE,
      show_col_types = FALSE
    ),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

metadata_labels_by_sample <- function(upload,
                                      sample_names,
                                      sample_col,
                                      label_col,
                                      clean_enabled = FALSE,
                                      remove_suffixes = NULL,
                                      context = "metadata labels") {
  meta <- read_metadata_csv(upload, context = context)

  shiny::validate(
    need(sample_col %in% names(meta), "Selected metadata sample-name column was not found."),
    need(label_col %in% names(meta), "Selected metadata label column was not found.")
  )

  app_key <- clean_sample_names_for_match(
    sample_names,
    enabled = clean_enabled,
    remove_suffixes = remove_suffixes
  )

  meta_key <- clean_sample_names_for_match(
    meta[[sample_col]],
    enabled = clean_enabled,
    remove_suffixes = remove_suffixes
  )

  shiny::validate(
    need(!anyDuplicated(app_key),
         "Detected sample names are duplicated after optional cleaning."),
    need(!anyDuplicated(meta_key),
         "Metadata sample names are duplicated after optional cleaning.")
  )

  idx <- match(app_key, meta_key)

  if (any(is.na(idx))) {
    missing_samples <- app_key[is.na(idx)]

    shiny::validate(
      need(
        FALSE,
        paste0(
          "Metadata file is missing these sample names: ",
          paste(head(missing_samples, 10), collapse = ", "),
          if (length(missing_samples) > 10) " ..." else ""
        )
      )
    )
  }

  labs <- trimws(as.character(meta[[label_col]][idx]))

  shiny::validate(
    need(!any(is.na(labs) | labs == ""),
         "Selected metadata label column contains empty values.")
  )

  labs
}

# -------------------------------------------------------------------------
# Analysis settings: supported inputs
# -------------------------------------------------------------------------

settings_spec <- function(type, stage, multiple = FALSE,
                          min = NULL, max = NULL) {
  out <- list(type = type, stage = stage, multiple = multiple)
  if (!is.null(min)) out$min <- min
  if (!is.null(max)) out$max <- max
  out
}

settings_registry <- list(
  # Upload and parsing
  data_type0 = settings_spec("selectInput", "upload"),
  row_id_col0 = settings_spec("selectInput", "upload"),
  mz_col0 = settings_spec("selectInput", "upload"),
  rt_col0 = settings_spec("selectInput", "upload"),
  sample_mode0 = settings_spec("radioButtons", "upload"),
  sample_keyword0 = settings_spec("selectizeInput", "upload", TRUE),
  sample_cols0 = settings_spec("selectizeInput", "upload", TRUE),

  # Blank filters and labels
  label_source = settings_spec("radioButtons", "blank"),
  label_index = settings_spec("numericInput", "blank", min = 1),
  token_sep = settings_spec("textInput", "blank"),
  blank_clean_metadata_names = settings_spec("prettyCheckbox", "blank"),
  blank_metadata_remove_suffixes = settings_spec("selectizeInput", "blank", TRUE),
  blank_metadata_sample_col = settings_spec("selectInput", "blank"),
  blank_metadata_label_col = settings_spec("selectizeInput", "blank"),
  enable_blank = settings_spec("materialSwitch", "blank"),
  groups_to_remove = settings_spec("selectizeInput", "blank", TRUE),
  blank_mode = settings_spec("radioButtons", "blank"),
  blank_cutoff = settings_spec("numericInput", "blank", min = 0),

  # Isotopes
  enable_iso2 = settings_spec("materialSwitch", "ms"),
  iso_cor2 = settings_spec("numericInput", "ms", min = 0, max = 1),
  iso_rt2 = settings_spec("numericInput", "ms", min = 0),
  iso_tol_type2 = settings_spec("radioButtons", "ms"),
  iso_mz_tol2 = settings_spec("numericInput", "ms", min = 0),
  iso_ppm2 = settings_spec("numericInput", "ms", min = 0),
  iso_zmax2 = settings_spec("numericInput", "ms", min = 1),
  iso_n2 = settings_spec("numericInput", "ms", min = 1),
  iso_nd2 = settings_spec("numericInput", "ms", min = 1),

  # Adducts
  enable_add2 = settings_spec("materialSwitch", "ms"),
  add_pol2 = settings_spec("radioButtons", "ms"),
  add_cor2 = settings_spec("numericInput", "ms", min = 0, max = 1),
  add_rt2 = settings_spec("numericInput", "ms", min = 0),
  add_tol_type2 = settings_spec("radioButtons", "ms"),
  add_mz_tol2 = settings_spec("numericInput", "ms", min = 0),
  add_ppm2 = settings_spec("numericInput", "ms", min = 0),
  add_min_nm2 = settings_spec("numericInput", "ms", min = 0),
  add_strict_rt2 = settings_spec("prettyCheckbox", "ms"),
  add_consistent_nm2 = settings_spec("prettyCheckbox", "ms"),
  add_prefer2 = settings_spec("prettyCheckbox", "ms"),
  add_preferred2 = settings_spec("selectizeInput", "ms", multiple = TRUE),
  add_prefer_pct2 = settings_spec("numericInput", "ms", min = 0, max = 100),

  # Neutral losses
  enable_nl2 = settings_spec("materialSwitch", "ms"),
  nl_pol2 = settings_spec("radioButtons", "ms"),
  nl_cor2 = settings_spec("numericInput", "ms", min = 0, max = 1),
  nl_rt2 = settings_spec("numericInput", "ms", min = 0),
  nl_tol_type2 = settings_spec("radioButtons", "ms"),
  nl_mz_tol2 = settings_spec("numericInput", "ms", min = 0),
  nl_ppm2 = settings_spec("numericInput", "ms", min = 0),

  # In-source fragments
  enable_isf2 = settings_spec("materialSwitch", "ms"),
  isf_cor2 = settings_spec("numericInput", "ms", min = 0, max = 1),
  isf_rt2 = settings_spec("numericInput", "ms", min = 0),
  isf_control_int2 = settings_spec("prettyCheckbox", "ms"),
  isf_ratio_min2 = settings_spec("numericInput", "ms", min = 0),
  isf_ratio_max2 = settings_spec("numericInput", "ms", min = 0),
  isf_ms2_check2 = settings_spec("prettyCheckbox", "ms"),
  isf_ms2_rel2 = settings_spec("numericInput", "ms", min = 0, max = 100),
  isf_ms2_mz_tol2 = settings_spec("numericInput", "ms", min = 0),
  isf_mgf_id_field = settings_spec("selectInput", "ms"),

  # Mispicked ions
  enable_mis2 = settings_spec("materialSwitch", "ms"),
  mis_cor2 = settings_spec("numericInput", "ms", min = 0, max = 1),
  mis_rt2 = settings_spec("numericInput", "ms", min = 0),
  mis_tol_type2 = settings_spec("radioButtons", "ms"),
  mis_mz_tol2 = settings_spec("numericInput", "ms", min = 0),
  mis_ppm2 = settings_spec("numericInput", "ms", min = 0),

  # Saturated ions
  enable_ring2 = settings_spec("materialSwitch", "ms"),
  ring_cor2 = settings_spec("numericInput", "ms", min = 0, max = 1),
  ring_rt2 = settings_spec("numericInput", "ms", min = 0),
  ring_tol_type2 = settings_spec("radioButtons", "ms"),
  ring_mz_tol2 = settings_spec("numericInput", "ms", min = 0),
  ring_ppm2 = settings_spec("numericInput", "ms", min = 0),
  ring_min_anch2 = settings_spec("numericInput", "ms", min = 0),
  ring_ratio2 = settings_spec("numericInput", "ms", min = 1),
  ring_bidirectional2 = settings_spec("prettyCheckbox", "ms"),

  # QC labels and filtering
  qc_label_source = settings_spec("radioButtons", "qc"),
  qc_label_index = settings_spec("numericInput", "qc", min = 1),
  qc_token_sep = settings_spec("textInput", "qc"),
  qc_clean_metadata_names = settings_spec("prettyCheckbox", "qc"),
  qc_metadata_remove_suffixes = settings_spec("selectizeInput", "qc", TRUE),
  qc_metadata_sample_col = settings_spec("selectInput", "qc"),
  qc_metadata_label_col = settings_spec("selectizeInput", "qc"),
  value_filters = settings_spec("checkboxGroupButtons", "qc", TRUE),
  value_mode = settings_spec("radioButtons", "qc"),
  value_groups = settings_spec("selectizeInput", "qc", TRUE),
  zero_metric = settings_spec("radioButtons", "qc"),
  zero_cutoff = settings_spec("numericInput", "qc", min = 0),
  mean_cutoff = settings_spec("numericInput", "qc", min = 0),
  rsd_cutoff = settings_spec("numericInput", "qc", min = 0),
  dratio_cutoff = settings_spec("numericInput", "qc", min = 0),
  dratio_qc_group = settings_spec("selectizeInput", "qc"),
  min_cutoff = settings_spec("numericInput", "qc", min = 0),

  # Peak filters
  peak_filters = settings_spec("checkboxGroupButtons", "peak", TRUE),
  mz_min_enable = settings_spec("prettyCheckbox", "peak"),
  mz_max_enable = settings_spec("prettyCheckbox", "peak"),
  peak_mz_min = settings_spec("numericInput", "peak", min = 0),
  peak_mz_max = settings_spec("numericInput", "peak", min = 0),
  rt_min_enable = settings_spec("prettyCheckbox", "peak"),
  rt_max_enable = settings_spec("prettyCheckbox", "peak"),
  peak_rt_min = settings_spec("numericInput", "peak", min = 0),
  peak_rt_max = settings_spec("numericInput", "peak", min = 0),
  rmd_min_enable = settings_spec("prettyCheckbox", "peak"),
  rmd_max_enable = settings_spec("prettyCheckbox", "peak"),
  peak_rmd_min = settings_spec("numericInput", "peak", min = -1000000, max = 1000000),
  peak_rmd_max = settings_spec("numericInput", "peak", min = -1000000, max = 1000000),
  amd_min_enable = settings_spec("prettyCheckbox", "peak"),
  amd_max_enable = settings_spec("prettyCheckbox", "peak"),
  peak_amd_min = settings_spec("numericInput", "peak", min = -1, max = 1),
  peak_amd_max = settings_spec("numericInput", "peak", min = -1, max = 1),

  # Target peaks
  target_peak_action = settings_spec("radioButtons", "peak"),
  target_mz_tol_type = settings_spec("radioButtons", "peak"),
  target_mz_tol_da = settings_spec("numericInput", "peak", min = 0),
  target_mz_tol_ppm = settings_spec("numericInput", "peak", min = 0),
  target_rt_tol = settings_spec("numericInput", "peak", min = 0),
  target_peak_text = settings_spec("textAreaInput", "peak"),

  # Final MGF filtering
  enable_mgf_filter = settings_spec("materialSwitch", "final"),
  mgf_match_col = settings_spec("selectInput", "final"),
  mgf_id_field = settings_spec("selectInput", "final")
)

# -------------------------------------------------------------------------
# Analysis settings: helpers
# -------------------------------------------------------------------------

settings_aux_ids <- c(
  "meta_csv", "blank_metadata_csv",
  "qc_meta_csv", "qc_metadata_csv",
  "adduct_file2", "nl_file2", "target_peak_csv"
)

settings_file_ids <- c(
  "file0", settings_aux_ids, "isf_mgf_input", "mgf_input"
)

settings_utc <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

settings_version <- function() {
  tryCatch(
    as.character(utils::packageVersion("MetaboCensoR")),
    error = function(e) "standalone app; package version unavailable"
  )
}

settings_file_record <- function(upload, embed = FALSE) {
  if (is.null(upload) || !nrow(upload)) return(NULL)

  path <- upload$datapath[[1]]
  if (!file.exists(path)) return(NULL)

  size <- unname(file.info(path)$size)

  out <- list(
    name = basename(upload$name[[1]]),
    size_bytes = size,
    md5 = unname(tools::md5sum(path))
  )

  # Embed auxiliary CSVs up to 20 MB.
  if (embed && size <= 20 * 1024^2) {
    out$content_base64 <- jsonlite::base64_enc(
      readBin(path, "raw", n = size)
    )
  }

  out
}

settings_validate_values <- function(values, registry) {
  if (!is.list(values) ||
      is.null(names(values)) ||
      anyDuplicated(names(values))) {
    stop(
      "Settings must be a JSON object with unique input names.",
      call. = FALSE
    )
  }

  unknown <- setdiff(names(values), names(registry))

  if (length(unknown)) {
    stop(
      "Unknown settings: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }

  for (id in names(values)) {
    v <- values[[id]]
    spec <- registry[[id]]

    if (is.list(v)) {
      if (length(v) &&
          !all(vapply(
            v,
            function(z) is.atomic(z) && length(z) == 1L,
            logical(1)
          ))) {
        stop("Invalid setting: ", id)
      }

      v <- unlist(v, use.names = FALSE)
    }

    if (spec$type == "numericInput") {
      if (!is.numeric(v) || length(v) != 1L || !is.finite(v)) {
        stop("Invalid number: ", id)
      }

      if (!is.null(spec$min) && v < spec$min) {
        stop("Below minimum: ", id)
      }

      if (!is.null(spec$max) && v > spec$max) {
        stop("Above maximum: ", id)
      }

    } else if (spec$type %in% c("prettyCheckbox", "materialSwitch")) {
      if (!is.logical(v) || length(v) != 1L || is.na(v)) {
        stop("Invalid switch: ", id)
      }

    } else {
      if (!length(v)) v <- character(0)

      if (!is.character(v) ||
          anyNA(v) ||
          (!isTRUE(spec$multiple) && length(v) > 1L)) {
        stop("Invalid selection/text: ", id)
      }

      if (spec$type %in% c("textInput", "textAreaInput") &&
          length(v) != 1L) {
        stop("Invalid text: ", id)
      }
    }

    values[id] <- list(v)
  }

  values
}

settings_update_input <- function(session, id, value, type) {
  switch(
    type,
    numericInput =
      shiny::updateNumericInput(session, id, value = value),

    textInput =
      shiny::updateTextInput(session, id, value = value),

    textAreaInput =
      shiny::updateTextAreaInput(session, id, value = value),

    selectInput =
      shiny::updateSelectInput(session, id, selected = value),

    selectizeInput =
      shiny::updateSelectizeInput(session, id, selected = value),

    radioButtons =
      shiny::updateRadioButtons(session, id, selected = value),

    checkboxGroupButtons =
      shinyWidgets::updateCheckboxGroupButtons(
        session, id, selected = value
      ),

    prettyCheckbox =
      shinyWidgets::updatePrettyCheckbox(
        session, id, value = value
      ),

    materialSwitch =
      shinyWidgets::updateMaterialSwitch(
        session, id, value = value
      )
  )
}

settings_choice_problem <- function(id, wanted, available) {
  # These selectors intentionally allow user-created values.
  if (id %in% c(
  "sample_keyword0",
  "blank_metadata_remove_suffixes",
  "qc_metadata_remove_suffixes",
  "add_preferred2"
)) {
  return(NULL)
}

  missing <- setdiff(
    as.character(wanted),
    as.character(available)
  )

  if (length(missing)) {
    paste("Unavailable:", paste(missing, collapse = ", "))
  } else {
    NULL
  }
}

settings_record_metadata <- function(record) {
  if (is.null(record)) return(NULL)

  # Avoid repeating embedded CSV contents in every log entry.
  record$files <- lapply(record$files, function(f) {
    if (!is.null(f)) f$content_base64 <- NULL
    f
  })

  record
}

# ==============================
# UI ----
# ==============================
ui <- fluidPage(
  use_waiter(),
  use_hostess(),
  theme = shinytheme("flatly"),
  setBackgroundColor(color = c("#43cea2", "#185a9d"), gradient = "linear", direction = "bottom"),
  useShinyjs(),
  
      tags$script(HTML("
(function() {
  var token = null;
  var ids = [];
  var gestures = {};
  var sequence = 0;

  function register() {
    if (!window.Shiny || !window.jQuery) {
      setTimeout(register, 100);
      return;
    }

    // Distinguish real user interaction from programmatic updates.
    ['pointerdown', 'keydown', 'input'].forEach(function(type) {
      document.addEventListener(type, function(event) {
        if (!event.isTrusted) return;

        ids.forEach(function(id) {
          var el = document.getElementById(id);
          if (!el) return;

          var box = el.closest('.shiny-input-container');
          var dropdown = el.selectize && el.selectize.$dropdown[0];

          if (
            el === event.target ||
            el.contains(event.target) ||
            (box && box.contains(event.target)) ||
            (dropdown && dropdown.contains(event.target))
          ) {
            gestures[id] = Date.now();
          }
        });
      }, true);
    });

    window.jQuery(document).on(
      'shiny:inputchanged.settingsAuto',
      function(event) {
        var id = event.name;

        if (!gestures[id] || Date.now() - gestures[id] > 2000) return;

        delete gestures[id];
        var thisToken = token;

        setTimeout(function() {
          Shiny.setInputValue(
            'settings_user_override',
            {
              token: thisToken,
              id: id,
              sequence: ++sequence
            },
            {priority: 'event'}
          );
        }, 0);
      }
    );

    Shiny.addCustomMessageHandler('settings-probe', function(message) {
      if (token !== message.token) {
        token = message.token;
        gestures = {};
      }

      ids = Array.isArray(message.ids) ? message.ids : [message.ids];
      var thisIds = ids.slice();

      setTimeout(function() {
        if (token !== message.token) return;

        var controls = {};

        thisIds.forEach(function(id) {
          var el = document.getElementById(id);

          if (
            !el ||
            !window.jQuery(el).data('shiny-input-binding')
          ) return;

          var choices = [];

          if (el.tagName === 'SELECT') {
            choices = Array.from(el.options).map(function(o) {
              return o.value;
            });

            if (el.selectize) {
              var field = el.selectize.settings.valueField || 'value';

              choices = choices.concat(
                Object.keys(el.selectize.options).map(function(key) {
                  var value = el.selectize.options[key][field];
                  return value == null ? String(key) : String(value);
                })
              );
            }

            choices = Array.from(new Set(choices));

          } else {
            choices = Array.from(
              el.querySelectorAll('input[type=radio],input[type=checkbox]')
            ).map(function(o) {
              return o.value;
            });
          }

          controls[id] = {choices: choices};
        });

        Shiny.setInputValue(
          'settings_probe_result',
          {
            token: message.token,
            controls: controls
          },
          {priority: 'event'}
        );
      }, message.delay || 200);
    });
  }

  register();
})();
  ")),
  
  tags$head(
  tags$script(HTML("
    (function () {

      function fixFileInputs() {
        document.querySelectorAll('input[type=file]').forEach(
          function (input) {

            const button = input.closest('.btn-file');

            if (!button) return;

            // Keep the hidden input inside its Browse button.
            button.style.setProperty(
              'position', 'relative', 'important'
            );

            input.style.setProperty(
              'position', 'absolute', 'important'
            );
            input.style.setProperty(
              'top', '0', 'important'
            );
            input.style.setProperty(
              'left', '0', 'important'
            );
            input.style.setProperty(
              'width', '1px', 'important'
            );
            input.style.setProperty(
              'height', '1px', 'important'
            );
            input.style.setProperty(
              'opacity', '0', 'important'
            );
            input.style.setProperty(
              'pointer-events', 'none', 'important'
            );
          }
        );
      }

      // Inputs present when the page first loads.
      $(fixFileInputs);

      // Inputs subsequently created by renderUI().
      $(document).on('shiny:bound', fixFileInputs);

    })();
  "))
),
  
  tags$head(
    tags$title("MetaboCensoR"),
    tags$link(
      rel  = "icon",
      type = "image/png",
      href = "https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/www/metabocensor_logo_web.png"
    ),
    tags$style(HTML("
    /* Main window headers only, excluding quick-stat numbers */
    .tab-content .col-sm-8 h3:not(.quick-stat-samples):not(.quick-stat-features),
    .tab-content .col-sm-8 h4 {
      color: #000000 !important;
      font-weight: 800 !important;
      text-shadow: 0 1px 10px rgba(255, 255, 255, 1);
    }

    /* Keep quick-stat original colors */
    .tab-content .col-sm-8 h3.quick-stat-samples {
      color: #EE2C2C !important;
      font-weight: 800 !important;
    }
    
    .tab-content .col-sm-8 h3.quick-stat-features {
      color: #3498db !important;
      font-weight: 800 !important;
    }
      .shiny-output-error-validation { color:#000 !important; font-size: 22px !important; font-weight:800 !important; padding:12px; }
      .highlight { background:#fff; border:2px solid #000; color:#000; padding:8px; border-radius:8px; font-weight:bold; }
      .nav-tabs>li>a { font-size: 20px; padding: 12px 18px; }
      .nav-tabs > li > a,
      .nav-tabs > li > a:focus,
      .nav-tabs > li > a:hover {
        color: #000 !important;
        opacity: 1 !important;
        border: 2px solid #000 !important;
        border-radius: 0 !important;
        margin-right: 1px !important;
        background: rgba(255,255,255,0.10) !important;
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:focus,
      .nav-tabs > li.active > a:hover{
        border: 4px solid #000 !important;
        background:#2c3e50 !important;
        color:#fff !important;
        border-color:#2c3e50 !important;
      }

      /* 1. Keep the outer container transparent so no white square appears */
      .html-widget.datatables {
        background-color: transparent !important;
      }

      /* 2. Only color the actual table once it is generated */
      table.dataTable {
      background-color: #ffffff !important;
      color: #2c3e50 !important;
      border-radius: 8px !important;
      border: 1px solid #dee2e6 !important;
    }
    
    .dataTables_wrapper {
      background-color: #ffffff !important;
      color: #2c3e50 !important;
      border-radius: 8px !important;
      padding: 4px !important;
      overflow-x: auto !important;
    }

      /* 3. Ensure the search box and pagination stay visible against the gradient */
      .dataTables_wrapper .dataTables_length, 
      .dataTables_wrapper .dataTables_filter, 
      .dataTables_wrapper .dataTables_info, 
      .dataTables_wrapper .dataTables_paginate {
        color: #000000 !important; 
        font-weight: bold;
        padding: 5px;
      }

      /* input box created during editing */
      .dataTables_wrapper input,
      .dataTables_wrapper textarea {
        background-color: #ffffff !important;
        color: #000000 !important;
        -webkit-text-fill-color: #000000 !important;
        caret-color: #000000 !important;
      }

      /* 4. Ensure Tooltip is 100% solid and readable */
      .tooltip {
        opacity: 1 !important; /* Forces the outer wrapper to be solid */
      }
      .tooltip.show { opacity: 1 !important; }

      .tooltip-inner {
        background-color: #2c3e50 !important; /* Solid dark blue-gray */
        opacity: 1 !important;               /* Forces the inner box to be solid */
        color: #ffffff !important;
        font-size: 15px !important;
        text-align: left !important;
        max-width: 450px !important;
        border: 2px solid #ffffff;            /* Slightly thicker border helps it pop */
        border-radius: 4px;
        box-shadow: 0 4px 12px rgba(0,0,0,0.3); /* Adds depth over the gradient */
      }
      
      /* Optional: Make the little arrow solid too */
      .tooltip .tooltip-arrow::before {
        opacity: 1 !important;
        border-top-color: #2c3e50 !important;
        border-right-color: #2c3e50 !important;
      }

      :root{
        --cornerW: 110px;
        --logoH:   120px;
        --headerH: 125px;
        --tabsDown: 35px;
      }
      #corner_logo{
        position: absolute;
        top: 3px;
        left: 12px;
        z-index: 99999;
        pointer-events: auto;
      }
      #corner_logo img{
        height: var(--logoH);
        width: auto;
        filter: drop-shadow(0 2px 6px rgba(0,0,0,0.25));
        display: block;
      }
      .tabbable > .nav-tabs{
        padding-left: calc(var(--cornerW) + 20px);
        min-height: var(--headerH);
        padding-top: var(--tabsDown);
        padding-bottom: 10px;
        margin: 0;
        border-bottom: 0 !important;
        background: transparent;
      }
      .tabbable > .tab-content{ padding-top: 10px; border-top: 0 !important; }
      .nav-tabs{ border-bottom: 0 !important; box-shadow: none !important; background-image: none !important; }

      .app-footer{
        position: fixed; left:0; right:0; bottom:0;
        text-align:center;
        font-size: 12px; line-height: 1.2;
        padding: 2px 6px;
        opacity: 0.75;
        background: rgba(255,255,255,0.65);
        border-top: 0px;
        z-index: 9999;
      }
      .app-footer .footer-text{ color: red; font-weight: 600; }
      .app-footer a.footer-link{ color: blue; font-weight: 700; text-decoration: none; }
      .app-footer a.footer-link:hover{ text-decoration: underline; }
      body{ padding-bottom: 22px; }
      
      .btn-gray-red {
        background-color: #ecf0f1 !important; 
        color: #2c3e50 !important; 
        border-color: #000000 !important; 
        border-width: 2px !important;
      }
      
      /* 2. HOVER state when inactive (Slightly darker gray) */
      .btn-gray-red:hover {
        background-color: #e1e8ed !important;
      }
      
      /* 3. ACTIVE/CLICKED state (Danger Red from Flatly theme) */
      .btn-gray-red.active, 
      .btn-gray-red:active, 
      .btn-gray-red.active:hover {
        background-color: #e74c3c !important; 
        color: white !important;
        border-color: #c0392b !important;
        box-shadow: inset 0 3px 5px rgba(0,0,0,0.2) !important;
      }
      
      /* 1. Make the container for the loading bar taller */
    .progress.shiny-file-input-progress {
      height: 20px !important;        /* Increase this number to make it even thicker */
      margin-top: 10px !important;    /* Adds a little breathing room above the bar */
      border-radius: 5px !important;  /* Softens the edges */
    }
    
    /* 2. Make the moving line inside and its text fit the new height */
    .progress.shiny-file-input-progress .progress-bar {
      line-height: 20px !important;   /* Keeps the text vertically centered */
      font-size: 16px !important;     /* Makes the 'Upload complete' text larger */
      font-weight: bold !important;
    }
      
    "))
  ),

  div(
    id = "corner_logo",
    tags$a(
      href   = "https://github.com/plyush1993/MetaboCensoR",
      target = "_blank",
      tags$img(
        src = "https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/www/metabocensor_logo.png",
        alt = "MetaboCensoR logo"
      )
    )
  ),

  div(class = "app-footer", HTML('
    <span class="footer-text">by Plyushchenko I.V.</span>
    <span class="footer-sep">&nbsp;|&nbsp;</span>
    <span class="footer-text">GPLv3</span>
    <span class="footer-sep">&nbsp;|&nbsp;</span>
     <a id="latest-release-link"
     class="footer-link"
     href="https://github.com/plyush1993/MetaboCensoR/releases/latest"
     target="_blank">v. </a>
    <span class="footer-sep">&nbsp;|&nbsp;</span>
    <a class="footer-link" href="https://doi.org/10.64898/2026.07.02.735197" target="_blank">Publication</a>
    
    <script>
    fetch("https://api.github.com/repos/plyush1993/MetaboCensoR/releases/latest")
      .then(function(response) {
        if (!response.ok) throw new Error("GitHub release request failed");
        return response.json();
      })
      .then(function(data) {
        var link = document.getElementById("latest-release-link");
        if (link && data.tag_name) {
          link.textContent = "v. " + data.tag_name;
          if (data.html_url) {
            link.href = data.html_url;
          }
        }
      })
      .catch(function(error) {
        var link = document.getElementById("latest-release-link");
        if (link) {
          link.textContent = "Latest release";
          link.href = "https://github.com/plyush1993/MetaboCensoR/releases/latest";
        }
      });
  </script>
    
  ')),

  tabsetPanel(id = "tabs",

    # =========================
    # TAB 0: Upload Data
    # =========================
    tabPanel("Upload Data", value = "upload",
      sidebarLayout(
        sidebarPanel(
          h3(class = "highlight", "Upload"),
          div(style = "display: flex; align-items: center; margin-bottom: 15px;", 
              div(
                style = "margin-bottom: -15px;", 
          selectInput(
            "data_type0", "Data table type:",
            choices = c(
              "mzMine"   = "mzmine",
              "xcms"     = "xcms",
              "MS-DIAL"  = "msdial",
              "Generic"  = "default"
            ),
            selected = "mzmine"
          ),
              ),
              actionButton(
                inputId = "btn", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 10px; margin-top: -40px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btn", 
                title = "<b>Choose peak table type and then select specified columns</b><br><br>Examples of accessible data are provided in the GitHub repository (see details in About Tab)<br><br>Try the Example dataset by clicking the button to overview the functionality<br><br>Note: Missing and non-numeric values in selected sample-intensity columns are replaced with zero<br><br>Note: for xcms type rt column is automatically converted to min", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          fileInput("file0", "Upload Peak Table (*.csv)", accept = ".csv"),
          tags$hr(),
          h3(class = "highlight", "Global parsing settings"),
          uiOutput("global_controls0"),
                    div(
            style = "display: flex; align-items: center; margin-bottom: 12px;",
            div(
              style = "margin-bottom: -15px;",
              materialSwitch("limit_table_preview", "Limit table previews", FALSE, status = "danger")
            ),
            actionButton(
              inputId = "btn_limit_preview",
              label = "?",
              class = "btn-primary btn-xs",
              style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: -5px;"
            ),
            tags$style(HTML("
              .tooltip-inner {
                text-align: left;
                font-size: 16px;
                max-width: 550px;
              }
            ")),
            bsTooltip(
              id = "btn_limit_preview",
              title = "<b>Limit table previews</b><br><br>Display only the first rows and columns of preview tables to reduce memory use and improve responsiveness with large datasets<br><br>Calculations and downloaded results still use the full data",
              placement = "right",
              trigger = "click",
              options = list(container = "body", html = TRUE)
            )
          ),
          conditionalPanel(
            condition = "input.limit_table_preview",
            helpText("Performance mode: limited table previews. Calculations are unchanged.")
          ),
          tags$hr(),
          actionButton("clear_shared", "Clear dataset", class = "btn btn-warning"),
          tags$hr(),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;",
          actionButton("load_example", "Example dataset", class = "btn btn-info", icon = icon("upload"))
              ),
              actionButton(
                inputId = "btned", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 12px; left: 170px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btned", 
                title = "<b>Example Dataset</b><br><br>If use this example, run the Blank filter first to save memory for further steps. You can keep all parameters by default.<br><br>The LC-MS profiling dataset, described in the study [DOI: 10.1021/acs.analchem.4c05577] (see details in About Tab). <br><br>Briefly, methanol extracts from the plant ashwagandha [<i>Withania somnifera</i> (L.) Dunal] together with blanks were analyzed on Thermo Q-Exactive Plus Orbitrap in DDA positive mode. Raw mzML files were then processed in mzMine in default pre-settings for UPLC-DDA.", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          tags$hr(),
                    h3(class = "highlight", "Analysis settings"),

          div(
            style = "position: relative; margin-bottom: 15px;",

            fileInput(
              "settings_json",
              "Import analysis settings (.json):",
              accept = ".json"
            ),

            actionButton(
              inputId = "btn_settings_help",
              label = "?",
              class = "btn-primary btn-xs",
              style = paste0(
                "position: absolute; top: 0px; left: 215px;",
                "border-radius: 50%; width: 22px; height: 22px;",
                "padding: 0; line-height: 1; font-size: 12px;"
              )
            ),

            bsTooltip(
              id = "btn_settings_help",
              title = paste0(
                "<b>Import analysis settings</b><br><br>",

                "Upload your peak table, import the JSON file, ",
                "then check the import report.<br><br>",

                "<b>Restored settings:</b><br>",
                "Filter switches, thresholds, evaluation modes, ",
                "compatible column/group selections, manual labels, ",
                "and embedded auxiliary CSV files.<br><br>",

                "<b>Peak tables and MGF files:</b><br>",
                "These must be uploaded separately.<br><br>",

                "<b>Automatic restoration:</b><br>",
                "Available settings are restored immediately. ",
                "Selections requiring an MGF, metadata file, or final table ",
                "are restored automatically when those inputs become available.<br><br>",

                "<b>Different groups or columns:</b><br>",
                "Choose replacements manually if saved names do not match ",
                "the new dataset. Your manual choices are preserved.<br><br>",

                "<b>Filters are not run automatically.</b><br>",
                "Review the settings and apply the required steps."
              ),
              placement = "right",
              trigger = "click",
              options = list(
                container = "body",
                html = TRUE
              )
            )
          ),

          uiOutput("settings_import_report")
        ),
        
mainPanel(
  uiOutput("upload_tab_error"),
  conditionalPanel(
    condition = "!output.sharedUploaded",

    div(
      style = "
        background: rgba(255,255,255,0.92);
        border: 2px solid #2c3e50;
        border-radius: 14px;
        padding: 35px 40px;
        margin-top: 20px;
        text-align: center;
        box-shadow: 0 4px 15px rgba(0,0,0,0.15);
      ",

      h2(
        "Welcome to MetaboCensoR",
        style = "
          margin-top: 0;
          font-weight: 800;
          color: #2c3e50;
        "
      ),

      tags$p(
        "Shiny App for filtering redundant features in LC-MS",
        style = "
          font-size: 18px;
          color: #555;
          margin-top: 10px;
          margin-bottom: 25px;
        "
      ),

       tags$img(
        src = "https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/www/toc.png",
        alt = "MetaboCensoR workflow from raw LC-MS data to filtered features",
        style = "display: block; width: 700px; max-width: 100%; height: auto; margin: 16px auto;"
      ),
      
      tags$hr(),

      div(
        style = "
          font-size: 17px;
          line-height: 1.7;
          color: #2c3e50;
          margin-top: 25px;
        ",

        tags$p(
          icon("file-arrow-up"),
          HTML(
            "&nbsp; <b>Upload</b> a peak table using the controls on the left to begin."
          )
        ),

        tags$p(
          icon("flask"),
          HTML(
            "&nbsp; Or use the <b>Example dataset</b> to explore the workflow."
          )
        ),
        
        tags$p(
          icon("circle-info"),
          HTML(
            '&nbsp; See the 
             <a href="#" onclick="$(\'a[data-value=help]\').tab(\'show\'); return false;">
             <b>About</b> tab
             </a> for more information.'
          )
        ),
        
        div(
    style = "
      font-size: 14px;
      line-height: 1.5;
      color: #555;
      background-color: #f8f9fa;
      border-left: 4px solid #e67e22;
      padding: 10px 14px;
      margin-top: 20px;
      border-radius: 3px;
    ",
    icon("triangle-exclamation", style = "color: #e67e22;"),
    HTML(
      '&nbsp; <b>Note:</b> The web version is subject to both memory usage and credit limits. 
       For larger datasets or unlimited local use, see the 
       <a href="https://github.com/plyush1993/MetaboCensoR#launch-the-app-rocket" target="_blank" rel="noopener noreferrer">
       <b>documentation</b>
       </a> for GUI or standalone installation instructions.'
    )
  )
        
      )
    )
  ),

  # Existing upload outputs
  uiOutput("quick_stats_ui"),
  uiOutput("shared_header"),
  DTOutput("shared_preview"),

  conditionalPanel(
    condition = "output.sharedUploaded",
    h4("Detected Sample Columns:"),
    DTOutput("sample_list_table")
  )
)
      )
    ),

    # =========================
    # TAB 1: Blank Filters
    # =========================
    tabPanel("Blank Filters", value = "blank",
      sidebarLayout(
        sidebarPanel(
          h3(class = "highlight", "Sample Label"),
          #helpText("Labels are parsed from sample column names (or uploaded). Used to select Media/Blank groups."),
           div(style = "position: relative; margin-bottom: 15px;", 
              div(
                style = "margin-bottom: -15px;", 
          radioButtons("label_source", "Label source:",
                       c("From sample names (by token)" = "from_rows",
                         "From metadata CSV (match by sample name)" = "from_metadata",
                         "From custom CSV (1 column, no header)" = "from_custom",
    "Manual editable table" = "manual"),
                       selected = "from_rows")
              ),
              actionButton(
                inputId = "btnl2", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 0px; left: 100px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
          tags$hr(),
              bsTooltip(
                id = "btnl2", 
                title = paste0(
  "<b>Choose Blank Label/Group source</b><br><br>",
  "<b>From sample names:</b><br>",
  "Labels are generated from sample column names using token index and token separator. For example: Sample name -> Orbi_Sample_A.mzML; Separator:_; Token index:2; Resulting label: Sample<br><br>",
  "<b>From metadata CSV:</b><br>",
  "Upload a metadata table with column names, choose the sample-name column and the column to use as Label. Rows are matched by sample name. You can also clean sample name to remove file extension, suffixes, etc.<br><br>",
  "<b>From custom CSV:</b><br>",
  "Upload a one-column CSV without header. Label order must match sample column order<br><br>",
  "<b>Manual editable table:</b><br>",
  "The editable label table is filled from the current token-based labels. ",
  "Double-click cells in the <b>Label</b> column to manually correct group names"
),
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.label_source == 'from_rows' || input.label_source == 'manual'",
            numericInput("label_index", "Token index", value = 2, min = 1, step = 1),
            textInput("token_sep", "Token separator", value = "_")
          ),
          conditionalPanel(
            condition = "input.label_source == 'from_custom'",
            fileInput("meta_csv", "Upload labels CSV", accept = ".csv")
          ),
       
       conditionalPanel(
  condition = "input.label_source == 'from_metadata'",

  fileInput(
    "blank_metadata_csv",
    "Upload metadata CSV with column names",
    accept = ".csv"
  ),

  uiOutput("blank_metadata_sample_col_ui"),
  uiOutput("blank_metadata_label_col_ui"),

  prettyCheckbox(
    "blank_clean_metadata_names",
    "Clean sample names",
    value = TRUE,
    icon = icon("check"),
    status = "primary",
    animation = "jelly"
  ),

  conditionalPanel(
    condition = "input.blank_clean_metadata_names == true",

    selectizeInput(
      "blank_metadata_remove_suffixes",
      "Remove suffixes/extensions:",
      choices = c(
        ".mzML", ".mzXML", ".raw", ".RAW", ".lcd",
        ".wiff", ".WIFF", ".d", ".D",
        " Peak area", " Peak Area",
        " Peak height", " Peak Height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      selected = c(
        " Peak area", " Peak height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      multiple = TRUE,
      options = list(
        create = TRUE,
        createOnBlur = TRUE,
        placeholder = "Type custom suffix and press Enter"
      )
    )
  )
),

    conditionalPanel(
          condition = "input.label_source == 'manual'",
          div(
  style = "display: inline-flex; align-items: center; gap: 6px; margin-bottom: 10px;",

  actionButton(
  "apply_auto_labels_blank",
  label = tags$span(
    HTML("Fill editable table from<br>current token labels"),
    style = "line-height: 1.1;"
  ),
  class = "btn-primary",
  style = "
    font-size: 12px;
    padding: 4px 8px;
    line-height: 1.1;
    width: 145px;
    white-space: normal;
  "
),

  actionButton(
    inputId = "btn_apply_auto_labels_blank_help",
    label = "?",
    class = "btn-primary btn-xs",
    style = "
      border-radius: 50%;
      width: 22px;
      height: 22px;
      padding: 0;
      line-height: 1;
      font-size: 12px;
    "
  ),

  bsTooltip(
    id = "btn_apply_auto_labels_blank_help",
    title = paste0(
      "<b>Fill editable label table</b><br><br>",
      "This button fills the editable table using labels generated from sample names with the current token index and token separator<br><br>",
      "<b>How to edit:</b><br>",
      "Double-click a cell in the <b>Label</b> column, and change the group name<br><br>",
      "<b>Default behavior:</b><br>",
      "Labels are first generated from the sample-name parsing settings in this section<br><br>",
      "<b>Using raw sample names:</b><br>",
      "To start from the full raw sample names, enter a token index larger than the number of available tokens ",
      "In this case, the app falls back to the full sample name."
    ),
    placement = "right",
    trigger = "click",
    options = list(container = "body", html = TRUE)
  )
)
        ),

          prettyCheckbox("show_labels_table", "Show labels table", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),

          tags$hr(),
          h3(class = "highlight", "Blank / Media Removal"),
          
          div(style = "display: flex; align-items: center; margin-bottom: 15px;", 
              div(
                style = "margin-bottom: -15px;", 
                materialSwitch(
                  inputId = "enable_blank", 
                  label = "Enable Blank filter", 
                  value = FALSE, 
                  status = "danger"
                )
              ),
              actionButton(
                inputId = "btn1", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 10px; margin-top: 0px"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btn1", 
                title = "<b>Filter peaks by presence in Blank group(s)</b><br><br>Select Blank group(s) for removal (at least one)<br><br>By cutoff: keep if Mean(Blank group) < cutoff * Max(Mean(Other group(s))), the default is 0.1, meaning the blank signal should be less than 10% of the signal in the sample group in which it is the most abundant<br><br>Drop any: delete any feature detected in Blank group(s)", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          
          conditionalPanel(
            condition = "input.enable_blank",
            uiOutput("blank_controls1")
          ),

          tags$hr(),
          actionButton("plot_blank", "Plot values distribution", class = "btn btn-secondary"),
          br(),
          prettyCheckbox("show_blank_plot", "Show Blank plot panel", TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
          
          tags$hr(),
          actionButton("apply_blank", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_blank", "Clear", class = "btn btn-warning")
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center", 
            style="font-size: 18px; font-weight: bold; margin-top: 15px;", 
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          uiOutput("blank_header_in"),
          DTOutput("blank_table_in"),
          conditionalPanel(condition = "output.sharedUploaded && input.show_labels_table", h4("Check matching Sample Names and Group Labels:"), uiOutput("blank_label_upload_warning"), DTOutput("labels_table")),
          conditionalPanel(
            condition = "output.blankPlotReady && input.show_blank_plot",
            h4("Check Blank Ratio Distribution:"),
            withSpinner(plotlyOutput("blank_plot", height = "450px"), 
                        type = 8,      
                        color = "white", 
                        size = 2)
          ),
          uiOutput("blank_header_out"),
          DTOutput("blank_table_out"),
          
          withSpinner(uiOutput("blank_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 2: MS Filters 
    # =========================
    tabPanel("MS Filters", value = "ms",
      sidebarLayout(
        sidebarPanel(
          #h3(class = "highlight", "Input = output of Blank Filters"),
          #helpText("Step 2 runs sequentially: Isotopes/Dimer -> Adduct families -> Neutral losses -> Fragments (each optional)."),
    
          # -------------------------
          # A) Isotopes / dimer-series
          # -------------------------
          h3(class = "highlight", "A) Isotopes & Dimers"),
          
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;", 
          materialSwitch("enable_iso2", "Enable isotope/dimer collapse", TRUE, status = "danger")
              ),
              actionButton(
                inputId = "btnli", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnli", 
                title = "<b>Enable isotope and dimer filtering</b><br><br>Define number of C13 isotopes (n) and possible charges (z_max), and dimer seria for C13*(n_d + 0.5), see details in About Tab<br><br>Uses m/z and RT shifts + correlation threshold to detect isotopes/dimers features by graph and retains the most intense isotope/dimer in each family<br><br>Note: isotope/dimer family is determined by graph, thus, we recommend to keep the default value of n is 1, if you do not expect isotope patterns other than the regular 13C ladder", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          
          conditionalPanel(
            condition = "input.enable_iso2",
            numericInput("iso_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("iso_rt2",  "rt tolerance (min)", value = 0.01, min = 0, step = 0.001),
    
            radioButtons("iso_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.iso_tol_type2 == 'da'",
              numericInput("iso_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.iso_tol_type2 == 'ppm'",
              numericInput("iso_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            ),
    
            numericInput("iso_zmax2", "Max charge (z_max)", value = 3, min = 1, step = 1),
            numericInput("iso_n2",    "Max isotope order (n)", value = 1, min = 1, step = 1),
            numericInput("iso_nd2",   "Dimer-series max (n_d)", value = 3, min = 1, step = 1)
          ),
    
          tags$hr(),
    
          # -------------------------
          # B) Adduct families
          # -------------------------
          h3(class = "highlight", "B) Adduct Families"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;", 
          materialSwitch("enable_add2", "Enable adduct-family collapse", TRUE, status = "danger")
              ),
              actionButton(
                inputId = "btnla", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnla", 
                title = "<b>Enable adduct filtering</b><br><br>Define polarity and minimal neutral mass<br><br>Uses m/z and RT shifts + correlation threshold to detect adduct features by graph and retains the most intense adduct in each family by default. When Preferred ions is enabled, a preferred ion within the allowed intensity difference can be retained instead<br><br>Note: By default employs built-in Adducts list (see details in About Tab)<br><br>Note: we recommend to enable `Strict RT control` option, that check that adducts always fulfill defined rt tolerance even after grouping by graph<br><br>Note: enable `Consistent neutral mass` option when prioritizing conservative grouping and feature preservation; some genuine redundancy may remain unresolved<br><br>Note: we recommend to enable `Preferred ions` option only if you have a specific reason to prioritize certain ion forms", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.enable_add2",
            radioButtons("add_pol2", "Polarity", choices = c("positive","negative"), selected = "positive", inline = TRUE),
    
            fileInput("adduct_file2", "Adducts CSV (optional)", accept = ".csv", placeholder = "Built-in list"),
            #helpText("If not uploaded, uses a built-in list."),
    
            numericInput("add_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("add_rt2",  "rt tolerance (min)", value = 0.005, min = 0, step = 0.001),
            radioButtons("add_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.add_tol_type2 == 'da'",
              numericInput("add_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.add_tol_type2 == 'ppm'",
              numericInput("add_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            ),
            numericInput("add_min_nm2", "Minimum neutral mass", value = 50, min = 0, step = 1),
            div(
              style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
                prettyCheckbox("add_strict_rt2", "Strict RT control", TRUE, icon = icon("check"), status = "primary", animation = "jelly")
              ),
              actionButton(
                inputId = "btn_add_strict_rt",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btn_add_strict_rt",
                title = "<b>Strict RT control</b><br><br>Split candidate adduct clusters into subgroups whose total RT span does not exceed the defined RT tolerance, and remove connections between these subgroups<br><br>This prevents chains of connected features from grouping ions whose overall RT difference exceeds the tolerance<br><br>Note: we recommend enabling this option",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
            div(
                  style = "display: flex; align-items: center; margin-bottom: 12px;",
                  div(
                    style = "margin-bottom: -15px;",
                    prettyCheckbox(
                      "add_consistent_nm2",
                      "Consistent neutral mass",
                      value = FALSE,
                      icon = icon("check"),
                      status = "primary",
                      animation = "jelly"
                    )
                  ),
                  actionButton(
                    "btn_add_consistent_nm",
                    label = "?",
                    class = "btn-primary btn-xs",
                    style = paste0(
                      "border-radius: 50%; width: 22px; height: 22px; ",
                      "padding: 0; line-height: 1; font-size: 12px; margin-left: -5px;"
                    )
                  ),
                  bsTooltip(
                    id = "btn_add_consistent_nm",
                    title = paste0(
  "After correlation and optional strict RT filtering, repeatedly select ",
  "the largest connected subset compatible with one shared neutral mass.<br><br>",
  "Each selected subset becomes a separate family, and its members ",
  "are excluded from further family selection. ",
  "Ties are resolved by mean correlation across unique matched pairs, ",
  "then by the highest mean feature intensity. If multiple neutral mass interpretations remain equally supported, preference is given to the lowest mean absolute charge across features, followed by the highest candidate neutral mass.<br><br>",
  "One representative is retained per family using the existing ",
  "representative-selection settings. Unassigned features remain retained."
),
                    placement = "right",
                    trigger = "click",
                    options = list(container = "body", html = TRUE)
                  )
                ),
            div(style = "display: flex; align-items: center; margin-bottom: 12px;",
            div(
              style = "margin-bottom: -15px;",
              prettyCheckbox(
                "add_prefer2",
                "Preferred ions",
                value = FALSE,
                icon = icon("check"),
                status = "primary",
                animation = "jelly"
              )
            ),
          
            actionButton(
              "btn_add_prefer",
              label = "?",
              class = "btn-primary btn-xs", 
              style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"),
          
            bsTooltip(
              id = "btn_add_prefer",
              title = paste0(
                "<b>Preferred ions</b><br><br>",
                "Optionally prefer selected ion forms when choosing the ",
                "representative feature of each adduct family.<br><br>",
                "Only features within the allowed intensity decrease from ",
                "the family's maximum mean intensity qualify. ",
                "For example, 10% requires at least 90% of the maximum.<br><br>",
                "At least one assignment from an accepted family edge must ",
                "match a selected ion form.<br><br>",
                "If several preferred features qualify, retain the most intense. ",
                "If none qualify, retain the most intense feature overall.<br><br>",
                "When unchecked, retain the most intense feature overall.<br><br>",
                "Ion names must match the adduct definitions exactly."
              ),
              placement = "right",
              trigger = "click",
              options = list(container = "body", html = TRUE)
            )
          ),

          conditionalPanel(
            condition = "input.add_prefer2",
            selectizeInput(
              "add_preferred2",
              "Preferred ion forms",
              choices = sort(unique(built_in_adducts_full()$Name)),
              selected = "M+H",
              multiple = TRUE,
              options = list(
                plugins = list("remove_button"),
                create = TRUE,
                persist = FALSE,
                placeholder = "Select or enter ion forms"
              )
            ),
            numericInput("add_prefer_pct2", "Maximum intensity decrease from family maximum (%)", value = 10, min = 0, max = 100, step = 1))),
                   
          tags$hr(),
    
          # -------------------------
          # C) Neutral losses
          # -------------------------
          h3(class = "highlight", "C) Neutral Losses"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;", 
          materialSwitch("enable_nl2", "Enable neutral loss filter", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnlnl", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnlnl", 
                title = "<b>Enable neutral losses filtering</b><br><br>Define polarity<br><br>Uses m/z and RT shifts + correlation threshold to detect neutral losses features and retains ion with the highest m/z in each pair<br><br>Note: By default employs built-in Neutral Losses list (see details in About Tab)", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.enable_nl2",
            fileInput("nl_file2", "Neutral loss CSV (optional)", accept = ".csv", placeholder = "Built-in list"),
            #helpText("If not uploaded, uses a built-in list."),
    
            radioButtons("nl_pol2", "Polarity", choices = c("positive","negative"), selected = "positive", inline = TRUE),
            numericInput("nl_cor2", HTML("Correlation &ge;"), value = 0.95, min = 0, max = 1, step = 0.01),
            numericInput("nl_rt2",  "rt tolerance (min)", value = 0.002, min = 0, step = 0.001),
    
            radioButtons("nl_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.nl_tol_type2 == 'da'",
              numericInput("nl_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.nl_tol_type2 == 'ppm'",
              numericInput("nl_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            )
          ),
    
          tags$hr(),
    
          # -------------------------
          # D) Fragments (ISF)
          # -------------------------
          h3(class = "highlight", "D) In-Source Fragments"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
          materialSwitch("enable_isf2", "Enable in-source fragment filter", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnlf", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnlf", 
                title = "<b>Enable in-source fragment filtering</b><br><br>Uses RT shifts + correlation threshold to detect in-source fragment features and retains ion with the highest m/z in each pair<br><br>Note: we recommend to enable `Control intensity ratio` option, that check precursor / fragment intensity ratio<br><br>Note: we recommend, if possible, to enable `MS2 fragment match` option, that check if potential fragment is presented in associated precursor MS2 spectra", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          conditionalPanel(
            condition = "input.enable_isf2",
            numericInput("isf_cor2", HTML("Correlation &ge;"), value = 0.95, min = 0, max = 1, step = 0.01),
            numericInput("isf_rt2",  "rt tolerance (min)", value = 0.01, min = 0, step = 0.001),
                        div(
              style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
                prettyCheckbox("isf_control_int2", "Control intensity ratio", TRUE, icon = icon("check"), status = "primary", animation = "jelly")
              ),
              actionButton(
                inputId = "btn_isf_control_int",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btn_isf_control_int",
                title = "<b>Control intensity ratio</b><br><br>Accept candidate precursor/fragment pairs only when the fragment-to-precursor intensity ratio falls within the defined minimum and maximum limits<br><br>The higher-m/z feature is treated as the precursor and the lower-m/z feature as the fragment<br><br>When disabled, no intensity-ratio restriction is applied<br><br>Note: we recommend enabling this option",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            ),
            conditionalPanel(
              condition = "input.isf_control_int2",
              numericInput("isf_ratio_min2", HTML("frag/prec &ge;"), value = 0.001, min = 0, step = 0.001),
              numericInput("isf_ratio_max2", HTML("frag/prec &le;"), value = 2.5, min = 0, step = 0.1)
            ),
            div(
                style = "display:flex; align-items:center; margin-bottom:5px;",
                div(style = "margin-bottom:-15px;",
                  prettyCheckbox(
                    "isf_ms2_check2", "MS2 fragment match", TRUE,
                    icon = icon("check"), status = "primary", animation = "jelly")),
                actionButton(
                  "btnisfms2", "?",
                  class = "btn-primary btn-xs",
                  style = "border-radius:50%; width:22px; height:22px; padding:0; 
                           line-height:1; font-size:12px; margin-left:8px;")),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btnisfms2",
                title = paste0(
                  "<b>MS2-supported in-source fragment matching and filtering</b><br><br>",
                  "Upload the MGF file corresponding to the peak table, then specify the Feature ID field, m/z tolerance, and relative abundance threshold.<br><br>",
                  "Candidate ISF relationships are retained only when the putative fragment m/z (at specified tolerance) is detected in at least one MS2 spectrum (at specified minimum relative abundance) of the precursor feature.<br><br>",
                  "<b>Important:</b> The <b>Feature ID</b> selected in the Upload tab must correspond to the values in the selected <b>MGF Feature ID field</b>."
                ),
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              ),
            conditionalPanel(
              condition = "input.isf_ms2_check2",
              fileInput("isf_mgf_input", "MGF file", accept = ".mgf"),
              uiOutput("isf_mgf_status_ui"),
              uiOutput("isf_mgf_field_ui"),
              numericInput("isf_ms2_rel2", HTML("MS2 relative intensity &ge; (% base peak)"), value = 1, min = 0, max = 100, step = 0.5),
              numericInput("isf_ms2_mz_tol2", "MS2 fragment m/z tolerance (Da)", value = 0.01, min = 0, step = 0.001)
          )
          ),
          tags$hr(),
          
          # -------------------------
          # E) Mispicked ions
          # -------------------------
          h3(class = "highlight", "E) Mispicked Ions"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(style = "margin-bottom: -15px;",
                  materialSwitch("enable_mis2", "Enable mispicked ions merging", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnmp", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnmp", 
                title = "<b>Enable mispicked ions merging</b><br><br>Uses m/z and RT shifts + correlation threshold to detect mispicked ions by graph and retains the most intense ion in each family and merges it with others<br><br>Note: we recommend using this filter with caution, and only if you expect poor integration. Be aware of incorrectly merging isomeric peaks", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
          ),
          conditionalPanel(
            condition = "input.enable_mis2",
            numericInput("mis_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("mis_rt2",  "rt tolerance (min)", value = 0.002, min = 0, step = 0.001),
            radioButtons("mis_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "ppm", inline = TRUE),
            conditionalPanel(
              condition = "input.mis_tol_type2 == 'da'",
              numericInput("mis_mz_tol2", "m/z tolerance (Da)", value = 0.005, min = 0, step = 0.001)
            ),
            conditionalPanel(
              condition = "input.mis_tol_type2 == 'ppm'",
              numericInput("mis_ppm2", "m/z tolerance (ppm)", value = 10, min = 0, step = 0.5)
            )
          ),
          tags$hr(),
          
          # -------------------------
          # F) Saturated ions (Ringing)
          # -------------------------
          h3(class = "highlight", "F) Saturated Ions"),
          div(style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(style = "margin-bottom: -15px;",
                  materialSwitch("enable_ring2", "Enable saturated ions collapse", FALSE, status = "danger")
              ),
              actionButton(
                inputId = "btnsat", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnsat", 
                title = "<b>Enable saturated (ringing) ions filtering</b><br><br>Uses m/z and RT shifts + correlation threshold to detect saturated ions by graph and retains the most intense ion in each family<br><br>Note: we recommend to disable `Bidirectional search` option, and remaining saturated artifacts to be strictly higher than anchor ion; also consider min intensity for the saturated (anchor) ion and its ratio with artifacts<br><br>Note: we recommend using this filter with caution, and only if you expect poor integration or supersaturated signals with TOF instruments", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
          ),
          conditionalPanel(
            condition = "input.enable_ring2",
            numericInput("ring_cor2", HTML("Correlation &ge;"), value = 0.80, min = 0, max = 1, step = 0.01),
            numericInput("ring_rt2",  "rt tolerance (min)", value = 0.05, min = 0, step = 0.001),
            radioButtons("ring_tol_type2", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
            conditionalPanel(
              condition = "input.ring_tol_type2 == 'da'",
              numericInput("ring_mz_tol2", "Max m/z distance (Da)", value = 0.95, min = 0, step = 0.01)
            ),
            conditionalPanel(
              condition = "input.ring_tol_type2 == 'ppm'",
              numericInput("ring_ppm2", "Max m/z distance (ppm)", value = 500, min = 0, step = 10)
            ),
            numericInput("ring_min_anch2", "Min anchor intensity", value = 1e5, min = 0, step = 1000),
            numericInput("ring_ratio2", "Min fold difference (Anchor/Artifact)", value = 10, min = 1, step = 0.5),
                        div(
              style = "display: flex; align-items: center; margin-bottom: 12px;",
              div(
                style = "margin-bottom: -15px;",
                prettyCheckbox("ring_bidirectional2", "Bidirectional search", FALSE, icon = icon("check"), status = "primary", animation = "jelly")
              ),
              actionButton(
                inputId = "btn_ring_bidirectional",
                label = "?",
                class = "btn-primary btn-xs",
                style = "border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px; margin-left: 8px; margin-top: 0px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left;
                  font-size: 16px;
                  max-width: 550px;
                }
              ")),
              bsTooltip(
                id = "btn_ring_bidirectional",
                title = "<b>Bidirectional search</b><br><br>Search for lower-intensity ringing artifacts at both lower and higher m/z than the intense anchor ion<br><br>When disabled, only artifacts with higher m/z than the anchor ion are considered<br><br>Note: we recommend disabling this option unless artifacts are expected on both sides of the anchor ion",
                placement = "right",
                trigger = "click",
                options = list(container = "body", html = TRUE)
              )
            )
          ),
          
          tags$hr(),
          prettyCheckbox("show_iso_table2", "Show isotope/dimer groups", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_add_table2", "Show adduct groups", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_add_stats2", "Show adduct statistics", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_nl_table2",  "Show neutral loss hits", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_isf_table2", "Show fragment hits", FALSE,icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_mis_table2", "Show mispicked ions groups", FALSE, icon = icon("check"), status = "primary", animation = "jelly"),
          prettyCheckbox("show_ring_table2", "Show saturated ions groups", FALSE, icon = icon("check"), status = "primary", animation = "jelly"),
          
          tags$hr(),
          actionButton("apply_ms", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_ms", "Clear", class = "btn btn-warning"),
        ),
    
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center", 
            style="font-size: 18px; font-weight: bold; margin-top: 15px;", 
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          conditionalPanel(
            condition = "output.sharedUploaded && !output.msInputReady",
            div(class="highlight", "MS input not ready. Complete Upload first.")
          ),
    
          uiOutput("ms_header_in"),
          DTOutput("ms_table_in"),
    
          uiOutput("ms_header_out"),
          DTOutput("ms_table_out"),
    
          conditionalPanel(condition = "input.show_iso_table2",
                 h4("Isotopes table:"),
                 downloadButton("dl_iso2_table", "Download CSV", class = "btn btn-danger"),
                 DTOutput("iso2_table")),
          
          conditionalPanel(condition = "input.show_add_table2",
                 h4("Adducts table:"),
                 downloadButton("dl_add2_table", "Download CSV", class = "btn btn-danger"),
                 DTOutput("add2_table")),

          conditionalPanel(condition = "input.show_add_stats2",
                 h4("Adduct Frequencies:"),
                 downloadButton("dl_add2_stats_table", "Download CSV", class = "btn btn-danger"),
                 DTOutput("add2_stats_table")),
          
          conditionalPanel(condition = "input.show_nl_table2",
                           h4("Neutral Losses table:"),
                           downloadButton("dl_nl2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("nl2_table")),
          
          conditionalPanel(condition = "input.show_isf_table2",
                           h4("In-Source Fragments table:"),
                           downloadButton("dl_isf2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("isf2_table")),
          
          conditionalPanel(condition = "input.show_mis_table2",
                           h4("Mispicked Ions table:"),
                           downloadButton("dl_mis2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("mis2_table")),
          
          conditionalPanel(condition = "input.show_ring_table2",
                           h4("Saturated Ions table:"),
                           downloadButton("dl_ring2_table", "Download CSV", class = "btn btn-danger"),
                           DTOutput("ring2_table")),
    
          withSpinner(uiOutput("ms_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 3: QC Filters
    # =========================
    tabPanel("QC Filters", value = "qc",
      sidebarLayout(
        sidebarPanel(
          #h3(class = "highlight", "Input = output of MS Filters"),

          h3(class = "highlight", "Sample Label"),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;", 
          radioButtons("qc_label_source", "Label source:",
                       c("Use labels from Blank Tab" = "inherit",
                         "From sample names (by token)" = "from_rows",
                         "From metadata CSV (match by sample name)" = "from_metadata",
                         "From custom CSV (1 column, no header)" = "from_custom",
    "Manual editable table" = "manual"),
                       selected = "inherit")
              ),
              actionButton(
                inputId = "btnllqc", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 0px; left: 100px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnllqc", 
                title = paste0(
  "<b>Choose QC Label/Group source</b><br><br>",
  "<b>Use labels from Blank Tab:</b><br>",
  "QC filtering inherits the labels defined in the Blank Filters tab.<br><br>",
  "<b>From sample names:</b><br>",
  "Labels are generated from sample column names using token index and token separator. For example: Sample name -> Orbi_Sample_A.mzML; Separator:_; Token index:2; Resulting label: Sample<br><br>",
  "<b>From metadata CSV:</b><br>",
  "Upload a metadata table with column names, choose the sample-name column and the column to use as Label. Rows are matched by sample name. You can also clean sample name to remove file extension, suffixes, etc.<br><br>",
  "<b>From custom CSV:</b><br>",
  "Upload a one-column CSV without header. Label order must match sample column order<br><br>",
  "<b>Manual editable table:</b><br>",
  "The editable label table is filled from the current token-based labels. ",
  "Double-click cells in the <b>Label</b> column to manually correct group names"
),
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          tags$hr(),
          conditionalPanel(
            condition = "input.qc_label_source == 'from_rows' || input.qc_label_source == 'manual'",
            numericInput("qc_label_index", "Token index", value = 2, min = 1, step = 1),
            textInput("qc_token_sep", "Token separator", value = "_")
          ),
          conditionalPanel(
            condition = "input.qc_label_source == 'from_custom'",
            fileInput("qc_meta_csv", "Upload labels CSV", accept = ".csv")
          ),

      conditionalPanel(
  condition = "input.qc_label_source == 'from_metadata'",

  fileInput(
    "qc_metadata_csv",
    "Upload metadata CSV with column names",
    accept = ".csv"
  ),

  uiOutput("qc_metadata_sample_col_ui"),
  uiOutput("qc_metadata_label_col_ui"),

  prettyCheckbox(
    "qc_clean_metadata_names",
    "Clean sample names",
    value = TRUE,
    icon = icon("check"),
    status = "primary",
    animation = "jelly"
  ),

  conditionalPanel(
    condition = "input.qc_clean_metadata_names == true",

    selectizeInput(
      "qc_metadata_remove_suffixes",
      "Remove suffixes/extensions:",
      choices = c(
        ".mzML", ".mzXML", ".raw", ".RAW", ".lcd",
        ".wiff", ".WIFF", ".d", ".D",
        " Peak area", " Peak Area",
        " Peak height", " Peak Height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      selected = c(
        " Peak area", " Peak height",
        "_Area", "_Height",
        " Area", " Height"
      ),
      multiple = TRUE,
      options = list(
        create = TRUE,
        createOnBlur = TRUE,
        placeholder = "Type custom suffix and press Enter"
      )
    )
  )
),

    conditionalPanel(
        condition = "input.qc_label_source == 'manual'",
        div(
  style = "display: inline-flex; align-items: center; gap: 6px; margin-bottom: 10px;",

  actionButton(
  "apply_auto_labels_qc",
  label = tags$span(
    HTML("Fill editable table from<br>current token labels"),
    style = "line-height: 1.1;"
  ),
  class = "btn-primary",
  style = "
    font-size: 12px;
    padding: 4px 8px;
    line-height: 1.1;
    width: 145px;
    white-space: normal;
  "
),

  actionButton(
    inputId = "btn_apply_auto_labels_qc_help",
    label = "?",
    class = "btn-primary btn-xs",
    style = "
      border-radius: 50%;
      width: 22px;
      height: 22px;
      padding: 0;
      line-height: 1;
      font-size: 12px;
    "
  ),

  bsTooltip(
    id = "btn_apply_auto_labels_qc_help",
    title = paste0(
      "<b>Fill editable label table</b><br><br>",
      "This button fills the editable table using labels generated from sample names with the current token index and token separator<br><br>",
      "<b>How to edit:</b><br>",
      "Double-click a cell in the <b>Label</b> column, and change the group name<br><br>",
      "<b>Default behavior:</b><br>",
      "Labels are first generated from the sample-name parsing settings in this section<br><br>",
      "<b>Using raw sample names:</b><br>",
      "To start from the full raw sample names, enter a token index larger than the number of available tokens ",
      "In this case, the app falls back to the full sample name."
    ),
    placement = "right",
    trigger = "click",
    options = list(container = "body", html = TRUE)
  )
)
      ),
   
          prettyCheckbox("show_qc_labels_table", "Show labels table", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),

          tags$hr(),
          h3(class = "highlight", "QC value filters"),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;", 
          checkboxGroupButtons(
              inputId = "value_filters",
              label = "Enable filters:",
              choices = c("Zeros" = "zeros", 
                          "Mean" = "mean", 
                          "RSD" = "rsd",
                          "D-ratio" = "dratio",
                          "Min" = "min"),
              justified = F, individual = T,
              size = "norm",
              status = "gray-red"
            )
              ),
              actionButton(
                inputId = "btnqcv", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 0px; left: 95px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnqcv", 
                title = paste0(
  "<b>Enable statistical value filtering</b><br><br>",
  "Select values for filtering.<br><br>",
  "Zero values can be evaluated by Count or Percentage.<br><br>",
  "RSD requires at least 2 samples per evaluated group; ",
  "all-zero or all-missing features produce NA RSD and fail.<br><br>",
  "D-ratio (%) = SD(QC) / SD(biological samples) × 100. ",
  "A QC group is required and is excluded from the biological groups. ",
  "At least 2 finite values are required in each SD calculation. ",
  "Zero biological SD or undefined ratios fail."
),
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          br(),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;", 
          radioButtons(
            "value_mode", "Evaluation mode:",
            choices = c(
              "Groupwise (ANY selected group passes)"    = "group_any",
              "Groupwise (EVERY selected group passes)"  = "group_every",
              "POOLED across selected groups"            = "pooled"
            ),
            selected = "group_any",
            inline = FALSE
          )
              ),
              actionButton(
                inputId = "btnqcm", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 0px; left: 120px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnqcm", 
                title = "<b>Choose type of filtering for selected groups</b><br><br>Select groups for filtering and specify type of filtering<br><br>ANY-satisfies threshold in at least one of the selected groups<br><br>EVERY-in all of the selected groups<br><br>POOLED-calculates average values among all of the selected groups and then compares<br><br>If no group is selected, all groups are considered", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          br(),
          uiOutput("value_groups_ui"),

          conditionalPanel(condition = "input.value_filters.indexOf('zeros') >= 0",
                           radioButtons("zero_metric", "Zeros metric", inline = TRUE,
                                        choices = c("Count" = "count", "Percent" = "percent"), selected = "count"),
                           numericInput("zero_cutoff", label = HTML("Zeros &lt; threshold (count or %)"), value = 1, min = 0, step = 1)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('mean') >= 0",
                           numericInput("mean_cutoff", label = HTML("Mean &ge; threshold"), value = 5000, min = 0, step = 100)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('rsd') >= 0",
                           numericInput("rsd_cutoff",  label = HTML("RSD &le; threshold"),  value = 30, min = 0, step = 1)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('dratio') >= 0",
            uiOutput("dratio_qc_group_ui"),
            numericInput("dratio_cutoff", label = HTML("D-ratio &le; threshold (%)"), value = 50, min = 0, step = 1)
          ),
          conditionalPanel(condition = "input.value_filters.indexOf('min') >= 0",
                           numericInput("min_cutoff",  label = HTML("Min &ge; threshold"),  value = 1000, min = 0, step = 100)
          ),

          tags$hr(),
          actionButton("plot_values_qc", "Plot values distribution", class = "btn btn-secondary"),
          br(),
          prettyCheckbox("show_qc_plot", "Show QC plot panel", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),
          tags$hr(),
          actionButton("apply_qc", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_qc", "Clear", class = "btn btn-warning")
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center", 
            style="font-size: 18px; font-weight: bold; margin-top: 15px;", 
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          conditionalPanel(
            condition = "output.sharedUploaded && !output.qcInputReady",
            div(class="highlight", "QC input not ready. Complete Upload first.")
          ),

          uiOutput("qc_header_in"),
          DTOutput("qc_table_in"),

          conditionalPanel(condition = "output.sharedUploaded && input.show_qc_labels_table", h4("Check matching Sample Names and Group Labels:"), uiOutput("qc_label_upload_warning"), DTOutput("qc_labels_table")),

          conditionalPanel(
            condition = "output.qcPlotReady && input.show_qc_plot",
            h4("Check Values Distribution:"),
            withSpinner(plotlyOutput("qc_value_plot", height = "750px"),
                        type = 8,      
                        color = "white", 
                        size = 2)
          ),

          uiOutput("qc_header_out"),
          DTOutput("qc_table_out"),

          withSpinner(uiOutput("qc_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 4: Peak Filters
    # =========================
    tabPanel("Peak Filters", value = "peak",
      sidebarLayout(
        sidebarPanel(
          #h3(class = "highlight", "Input = output of QC Filters"),
          #helpText("Filters features by peak meta (m/z, rt, RMD, AMD) after QC."),

          tags$hr(),
          h3(class = "highlight", "Peak Filters"),
          
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;", 
          checkboxGroupButtons(
              inputId = "peak_filters",
              label = "Enable filters:",
              choices = c("m/z" = "mz", 
                          "rt" = "rt", 
                          "RMD" = "rmd", 
                          "AMD" = "amd",
                          "Target peak list" = "target"),
              justified = F, individual = T,
              size = "norm",
              status = "gray-red"
            ),
              ),
          actionButton(
                inputId = "btn4", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 0px; left: 100px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btn4", 
                title = "<b>Enable peak value filtering</b><br><br>Filter peaks by m/z, rt, mass defect (absolute or relative) values, or a target peak list to remove or keep<br><br>Specify threshold ranges for corresponding filtering value<br><br>For making a target peak list to remove/keep enter comma-separated m/z and RT pairs manually, one pair per line, or upload a CSV file. Also specify m/z and RT tolerance for matching", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),
          br(),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('mz') >= 0",
            fluidRow(
              column(6, 
                prettyCheckbox("mz_min_enable", HTML("m/z &ge;"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.mz_min_enable", numericInput("peak_mz_min", label = NULL, value = 200, min = 0, step = 0.1))
              ),
              column(6, 
                prettyCheckbox("mz_max_enable", HTML("m/z &le;"), FALSE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.mz_max_enable", numericInput("peak_mz_max", label = NULL, value = 1500, min = 0, step = 0.1))
              )
            )
          ),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('rt') >= 0",
            fluidRow(
              column(6, 
                prettyCheckbox("rt_min_enable", HTML("rt &ge; (min)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rt_min_enable", numericInput("peak_rt_min", label = NULL, value = 1, min = 0, step = 0.1))
              ),
              column(6, 
                prettyCheckbox("rt_max_enable", HTML("rt &le; (min)"), FALSE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rt_max_enable", numericInput("peak_rt_max", label = NULL, value = 30, min = 0, step = 0.1))
              )
            )
          ),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('rmd') >= 0",
            fluidRow(
              column(6, 
                prettyCheckbox("rmd_min_enable", HTML("RMD &ge; (ppm)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rmd_min_enable", numericInput("peak_rmd_min", label = NULL, value = -2000, min = -1000000, max = 1000000, step = 100))
              ),
              column(6, 
                prettyCheckbox("rmd_max_enable", HTML("RMD &le; (ppm)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.rmd_max_enable", numericInput("peak_rmd_max", label = NULL, value =  2000, min = -1000000, max = 1000000, step = 100))
              )
            )
          ),
          conditionalPanel(
            condition = "input.peak_filters.indexOf('amd') >= 0",
            fluidRow(
              column(6, 
                prettyCheckbox("amd_min_enable", HTML("AMD &ge; (Da)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.amd_min_enable", numericInput("peak_amd_min", label = NULL, value = -0.50, min = -1, max = 1, step = 0.001))
              ),
              column(6, 
                prettyCheckbox("amd_max_enable", HTML("AMD &le; (Da)"), TRUE, icon = icon("check"), status = "primary", animation = "jelly"),
                conditionalPanel("input.amd_max_enable", numericInput("peak_amd_max", label = NULL, value = 0.50, min = -1, max = 1, step = 0.001))
              )
            )
          ),
          conditionalPanel(
  condition = "input.peak_filters.indexOf('target') >= 0",

  radioButtons(
    "target_peak_action",
    "Action for matched target peaks:",
    choices = c(
      "Remove matched peaks" = "remove",
      "Keep only matched peaks" = "keep"
    ),
    selected = "remove",
    inline = FALSE
  ),

  radioButtons("target_mz_tol_type", "m/z tolerance type:", choices = c("Da"="da","ppm"="ppm"),
                         selected = "da", inline = TRUE),
  
  conditionalPanel(
    condition = "input.target_mz_tol_type == 'da'",
    numericInput("target_mz_tol_da", HTML("m/z tolerance (Da)"), value = 0.005, min = 0, step = 0.001)
  ),

  conditionalPanel(
    condition = "input.target_mz_tol_type == 'ppm'",
    numericInput("target_mz_tol_ppm", HTML("m/z tolerance (ppm)"), value = 10, min = 0, step = 1)
  ),

  numericInput("target_rt_tol", HTML("rt tolerance (min)"), value = 0.05, min = 0, step = 0.01),

  textAreaInput(
    "target_peak_text",
    "Type target peaks:",
    value = "",
    placeholder = "mz,rt\n338.34174,10.67\n365.157227,7.91",
    rows = 5,
    resize = "vertical"
  ),

  fileInput(
    "target_peak_csv",
    "Or upload target list (.csv)",
    accept = ".csv"
  ),

  helpText("CSV should contain mz and rt columns. If column names are not detected, the first two columns are treated as mz and rt.")
),
          tags$hr(),
          actionButton("plot_peak", "Plot values distribution", class = "btn btn-secondary"),
          br(),
          prettyCheckbox("show_peak_plot", "Show Peak plot panel", TRUE,icon = icon("check"), status = "primary", animation = "jelly"),
          tags$hr(),
          actionButton("apply_peak", "Apply", class = "btn btn-info"),
          tags$hr(),
          actionButton("reset_peak", "Clear", class = "btn btn-warning")
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(class="alert alert-warning text-center", 
            style="font-size: 18px; font-weight: bold; margin-top: 15px;", 
            icon("exclamation-triangle"), " No dataset loaded. Please go to the 'Upload Data' tab.")
          ),
          conditionalPanel(
            condition = "output.sharedUploaded && !output.peakInputReady",
            div(class="highlight", "Peak input not ready. Complete Upload first.")
          ),

          uiOutput("peak_header_in"),
          DTOutput("peak_table_in"),

          conditionalPanel(
  condition = "input.peak_filters.indexOf('target') >= 0",
  h4("Matched Peaks:"),
        div(
          style = "
            clear: both;
            min-height: 140px;
            margin-top: 15px;
            margin-bottom: 25px;
            padding: 10px 12px;
            border: 1px solid #ddd;
            border-radius: 8px;
            background-color: #ffffff;
            overflow-x: auto;
            overflow-y: hidden;
          ",
          DTOutput("target_peak_match_table")
        )
      ),
          
          conditionalPanel(
            condition = "output.peakPlotReady && input.show_peak_plot",
            h4("Check values map:"),
            withSpinner(plotlyOutput("peak_plot", height = "750px"), 
                        type = 8,      
                        color = "white", 
                        size = 2)
          ),

          uiOutput("peak_header_out"),
          DTOutput("peak_table_out"),

          withSpinner(uiOutput("peak_filter_summary"), type = 8, color = "white", size = 2)
        )
      )
    ),

    # =========================
    # TAB 5: Final Summary
    # =========================
    tabPanel("Final Summary", value = "final",
      sidebarLayout(
        sidebarPanel(
          h3(class = "highlight", "Compile final output"),
          #helpText("Final Output is aligned with all steps. If a step wasn’t applied, it passes through unchanged."),
          br(),
          div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;", 
          actionButton("compile_final", "Compile output", class = "btn btn-info")
              ),
              actionButton(
                inputId = "btnfin", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 12px; left: 140px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnfin", 
                title = "<b>Compile Final Output</b><br><br>Note: after applying, MGF Filtering become available", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            ),

          br(),
          shinyjs::disabled(downloadButton("dl_final_table",  "Final peak table (.csv)", class = "btn btn-success")),
          br(),br(),
          h3(class = "highlight", "MGF Filtering"),
          uiOutput("mgf_toggle_ui"), 
          br(),
          conditionalPanel(
            condition = "input.enable_mgf_filter == true",
            uiOutput("final_mgf_loaded_ui"),
            fileInput("mgf_input", "Upload MGF file", accept = ".mgf"),
            uiOutput("mgf_matching_ui"),
            div(style = "margin-bottom: 15px;",
              actionButton("run_mgf_filter", "Filter MGF", class = "btn btn-info"),
              actionButton("clear_mgf", "Clear MGF", class = "btn btn-warning", style = "margin-left: 10px;")
            ),
            shinycssloaders::withSpinner(
            uiOutput("mgf_status_ui"), 
            type = 7,      # You can choose types 1-8
            color = "#2c3e50", 
            proxy.height = "100px",
            size = 1
          ),
            br(), 
            shinyjs::disabled(downloadButton("dl_mgf", "Download Filtered MGF", class = "btn btn-success"))
          ),
          br(), br(),
                    h3(class = "highlight", "Analysis settings"),

          div(
            style = "display: flex; align-items: center; gap: 8px;",

            shinyjs::disabled(
              downloadButton(
                "download_analysis_settings",
                "Download settings (.json)",
                class = "btn btn-success"
              )
            ),

            actionButton(
              inputId = "btn_settings_download_help",
              label = "?",
              class = "btn-primary btn-xs",
              style = paste0(
                "border-radius: 50%; width: 22px; height: 22px;",
                "padding: 0; line-height: 1; font-size: 12px;",
                "flex-shrink: 0;"
              )
            )
          ),

          bsTooltip(
            id = "btn_settings_download_help",
            title = paste0(
              "<b>Export analysis settings</b><br><br>",

              "<b>Included:</b><br>",
              "Filter settings, group and column selections, ",
              "sample labels, file information, and filtering counts.<br><br>",

              "<b>Auxiliary CSV files:</b><br>",
              "Files up to 20 MB each are embedded and can be ",
              "restored when importing the JSON.<br><br>",

              "<b>Peak tables and MGF files:</b><br>",
              "Only their file information is recorded; ",
              "they must be uploaded separately.<br><br>",

              "Import this JSON in the Upload Data tab ",
              "to reuse the settings in another analysis."
            ),
            placement = "bottom",
            trigger = "click",
            options = list(
              container = "body",
              html = TRUE
            )
          )
        ),
        mainPanel(
          conditionalPanel(
            condition = "!output.sharedUploaded",
            div(
              class = "alert alert-warning text-center", 
              style = "font-size: 18px; font-weight: bold; margin-top: 15px;", 
              icon("exclamation-triangle"),
              " No dataset loaded. Please go to the 'Upload Data' tab."
            )
          ),
        
          conditionalPanel(
            condition = "output.sharedUploaded && !output.finalReady",
            div(
              class = "alert alert-warning text-center", 
              style = "font-size: 18px; font-weight: bold; margin-top: 15px;", 
              icon("exclamation-triangle"),
              " Not compiled yet. Click 'Compile output'."
            )
          ),
        
          conditionalPanel(
            condition = "output.sharedUploaded && output.finalReady",
            uiOutput("final_report_header"),
            uiOutput("final_report_body"),
            h3("Final table"),
            DTOutput("final_preview_table")
          )
        )
      )
    ),

    # =========================
    # TAB 6: About
    # =========================
    tabPanel("About", value = "help",
    sidebarLayout(
    sidebarPanel(
      h3(class = "highlight", "How to:"),
      selectInput(
        "help_section",
        "Select a section:",
        choices = c(
          "Quick Start"   = "quick",
          "Upload Data"   = "upload",
          "Blank Filters" = "blank",
          "MS Filters"    = "ms",
          "QC Filters"    = "qc",
          "Peak Filters"  = "peak",
          "Final Summary" = "final",
          "Troubleshooting" = "trouble",
          "Project Details" = "about"
        ),
        selected = "quick"
      ),
      conditionalPanel(
      condition = "['upload','blank','ms','qc','peak', 'final'].indexOf(input.help_section) >= 0",
      actionButton("help_go_tab", "Go to selected tab", class = "btn btn-primary")
      )
    ),
    mainPanel(
      div(
        style = "font-size: 18px; line-height: 1.6;",
      uiOutput("help_body")
    )
    )
  )
)
    
  )
)

# ==============================
# Server ----
# ==============================
server <- function(input, output, session) {
  
  # -----------------------------------------------------------------------
  # Analysis settings: state and export
  # -----------------------------------------------------------------------

  settings_records <- reactiveValues(
    blank = NULL,
    ms = NULL,
    qc = NULL,
    peak = NULL,
    final = NULL,
    mgf = NULL
  )

  settings_embedded <- reactiveVal(list())

  settings_import <- reactiveValues(
    values = NULL,
    token = 0L,
    round = 0L,
    stable = 0L,
    busy = FALSE,
    issues = list(),
    notes = character(0),
    manual = NULL,
    manual_done = FALSE,
    files = NULL,
    final_only = FALSE,
    pending = character(0)
  )

  settings_file <- function(id) {
    embedded <- settings_embedded()

    if (!is.null(embedded[[id]])) {
      embedded[[id]]
    } else {
      input[[id]]
    }
  }

  # A newly uploaded CSV replaces the corresponding embedded CSV.
  for (id in settings_aux_ids) local({
    key <- id

    observeEvent(input[[key]], {
      x <- settings_embedded()
      x[[key]] <- NULL
      settings_embedded(x)
    }, ignoreInit = TRUE, ignoreNULL = TRUE, priority = 100)
  })

  settings_safe <- function(expr) {
    tryCatch(expr, error = function(e) NULL)
  }

  settings_inputs <- function() {
    ids <- names(settings_registry)

    values <- lapply(ids, function(id) input[[id]])
    names(values) <- ids

    for (id in ids) {
      if (is.null(values[[id]]) &&
          isTRUE(settings_registry[[id]]$multiple)) {
        values[id] <- list(character(0))
      }
    }

    values[!vapply(values, is.null, logical(1))]
  }

  settings_files <- function() {
    ans <- lapply(settings_file_ids, function(id) {
      settings_file_record(
        settings_file(id),
        embed = id %in% settings_aux_ids
      )
    })

    names(ans) <- settings_file_ids

    # Both MGF uploaders share one active spectra object.
    if (!is.null(current_mgf()) && file.exists(current_mgf())) {
      ans$active_mgf <- settings_file_record(
        data.frame(
          name = current_mgf_name(),
          datapath = current_mgf(),
          stringsAsFactors = FALSE
        )
      )
    }

    ans
  }

  settings_snapshot <- function(stats = NULL) {
    list(
      at_utc = settings_utc(),
      parameters = settings_inputs(),
      files = settings_files(),
      stats = stats,

      context = list(
        dataset_name = shared$name,

        sample_columns = settings_safe(sample_cols0()),

        blank_labels = settings_safe(
          make_label_table(
            sample_names(),
            label_vector_blank()
          )
        ),

        qc_labels = settings_safe(
          make_label_table(
            sample_names(),
            qc_label_vector()
          )
        )
      )
    )
  }

  settings_capture <- function(stage, stats = NULL) {
    settings_records[[stage]] <- settings_snapshot(stats)
  }

  settings_active <- function() {
    list(
      blank = isTRUE(blank_state$applied),
      ms = isTRUE(ms_state$applied),
      qc = isTRUE(qc_state$applied),
      peak = isTRUE(peak_state$applied)
    )
  }

  observe({
  shinyjs::toggleState(
    "download_analysis_settings",
    condition = !is.null(shared$raw)
  )
})
  
  output$download_analysis_settings <- downloadHandler(
    filename = function() {
      paste0(
        "MetaboCensoR_settings_",
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        ".json"
      )
    },

    content = function(file) {
      req(shared$raw)

      current <- settings_snapshot()
      active <- settings_active()

      stages <- lapply(names(active), function(stage) {
        list(
          applied = active[[stage]],

          snapshot = if (active[[stage]]) {
            settings_record_metadata(settings_records[[stage]])
          } else {
            NULL
          }
        )
      })

      names(stages) <- names(active)

      # Applied settings override later, unapplied edits.
      recipe <- current$parameters
      files <- current$files

      manual <- list(
        blank_labels = current$context$blank_labels,
        qc_labels = current$context$qc_labels
      )

      first <- TRUE

      for (stage in names(active)) {
        if (!active[[stage]]) next

        record <- settings_records[[stage]]

        if (is.null(record)) {
          stop(
            "Applied step has no settings record; reapply ",
            stage,
            "."
          )
        }

        ids <- names(settings_registry)[
          vapply(
            settings_registry,
            function(z) z$stage == stage,
            logical(1)
          )
        ]

        if (first) {
          upload_ids <- names(settings_registry)[
            vapply(
              settings_registry,
              function(z) z$stage == "upload",
              logical(1)
            )
          ]

          ids <- union(ids, upload_ids)
          files$file0 <- record$files$file0
          first <- FALSE
        }

        ids <- intersect(ids, names(record$parameters))
        recipe[ids] <- record$parameters[ids]

        asset_ids <- switch(
          stage,
          blank = c("meta_csv", "blank_metadata_csv"),
          ms = c("adduct_file2", "nl_file2", "active_mgf"),
          qc = c("qc_meta_csv", "qc_metadata_csv"),
          peak = "target_peak_csv"
        )

        files[asset_ids] <- record$files[asset_ids]

        if (stage == "blank") {
          manual$blank_labels <- record$context$blank_labels
        }

        if (stage == "qc") {
          manual$qc_labels <- record$context$qc_labels
        }
      }

      payload <- list(
        format = "MetaboCensoR-analysis-settings",
        schema_version = 1L,
        exported_at_utc = settings_utc(),
        app_version = settings_version(),
        r_version = R.version.string,

        note = paste(
          "Applied-step snapshots are authoritative.",
          "Current controls may differ.",
          "Import restores settings only;",
          "it does not run filters or restore results.",
          "Unapplied steps in the transfer recipe use current controls."
        ),

        pipeline_order = c("blank", "ms", "qc", "peak"),
        steps = stages,

        compiled_output = if (!is.null(final_table())) {
          settings_record_metadata(settings_records$final)
        } else {
          NULL
        },

        filtered_mgf = if (!is.null(filtered_mgf_sps())) {
          settings_record_metadata(settings_records$mgf)
        } else {
          NULL
        },

        current_controls = settings_record_metadata(current),

        transfer = list(
          parameters = recipe,
          files = files,
          labels = manual,
          originally_applied = active
        )
      )

      jsonlite::write_json(
        payload,
        file,
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null",
        na = "null",
        digits = NA,
        dataframe = "rows"
      )
    }
  )
  
  # -----------------------------------------------------------------------
  # Automatic restoration of pending settings
  # -----------------------------------------------------------------------

  settings_finish_items <- function(ids) {
    settings_import$pending <- setdiff(
      settings_import$pending,
      ids
    )

    x <- settings_import$issues
    x[intersect(names(x), ids)] <- NULL
    settings_import$issues <- x
  }

  settings_probe <- function() isolate({
    if (!length(settings_import$pending)) {
      return(invisible(NULL))
    }

    ids <- intersect(
      settings_import$pending,
      names(settings_registry)
    )

    # Watch label-source changes while manual labels remain unresolved.
    if ("blank_manual_labels" %in% settings_import$pending) {
      ids <- union(ids, "label_source")
    }

    if ("qc_manual_labels" %in% settings_import$pending) {
      ids <- union(ids, "qc_label_source")
    }

    session$sendCustomMessage(
      "settings-probe",
      list(
        ids = unname(as.list(ids)),
        token = settings_import$token,
        delay = if (isTRUE(settings_import$busy)) 200 else 1000
      )
    )
  })

  settings_begin_restore <- function() {
    if (is.null(settings_import$values)) {
      return(invisible(NULL))
    }

    # Invalidate results once, when a new JSON is imported.
    invalidate_all_pipeline()

    settings_import$token <- settings_import$token + 1L
    settings_import$pending <- names(settings_import$values)

    for (stage in c("blank", "qc")) {
      source_id <- if (stage == "blank") {
        "label_source"
      } else {
        "qc_label_source"
      }

      if (identical(
        settings_import$values[[source_id]],
        "manual"
      )) {
        settings_import$pending <- c(
          settings_import$pending,
          paste0(stage, "_manual_labels")
        )
      }
    }

    settings_import$issues <- list()
    settings_import$stable <- 0L
    settings_import$busy <- TRUE

    session$onFlushed(settings_probe, once = TRUE)
  }

  # A manual change takes precedence over the imported value.
  observeEvent(input$settings_user_override, {
    event <- input$settings_user_override

    if (!identical(
      as.integer(event$token),
      settings_import$token
    )) {
      return()
    }

    id <- event$id

    if (!is.character(id) ||
        length(id) != 1L ||
        !id %in% names(settings_registry)) {
      return()
    }

    settings_finish_items(id)

    if (id == "label_source") {
      settings_finish_items("blank_manual_labels")
    }

    if (id == "qc_label_source") {
      settings_finish_items("qc_manual_labels")
    }
  }, ignoreInit = TRUE, priority = 100)

  # Keep your existing label-edit observers as well.
  observeEvent(input$labels_table_cell_edit, {
    settings_finish_items("blank_manual_labels")
  }, ignoreInit = TRUE, priority = 100)

  observeEvent(input$qc_labels_table_cell_edit, {
    settings_finish_items("qc_manual_labels")
  }, ignoreInit = TRUE, priority = 100)

  observeEvent(input$settings_probe_result, {
    msg <- input$settings_probe_result

    if (!identical(
      as.integer(msg$token),
      settings_import$token
    ) || !length(settings_import$pending)) {
      return()
    }

    ids <- intersect(
      settings_import$pending,
      names(settings_registry)
    )

    values <- settings_import$values[ids]
    issues <- list()
    changed <- FALSE

    for (id in ids) {
      spec <- settings_registry[[id]]
      wanted <- values[[id]]
      control <- msg$controls[[id]]

      if (is.null(control)) {
        issues[[id]] <- paste(
          "Waiting for the required data/control;",
          "restoration is automatic."
        )
        next
      }

      if (spec$type %in% c(
        "selectInput",
        "selectizeInput",
        "radioButtons",
        "checkboxGroupButtons"
      )) {
        problem <- settings_choice_problem(
          id,
          wanted,
          unlist(control$choices, use.names = FALSE)
        )

        if (!is.null(problem)) {
          issues[[id]] <- paste(
            problem,
            "Choose a replacement manually or load matching data."
          )
          next
        }
      }

      actual <- input[[id]]

      equal <- if (is.numeric(wanted)) {
        identical(
          as.numeric(actual),
          as.numeric(wanted)
        )
      } else {
        identical(
          unname(actual %||% character(0)),
          unname(wanted)
        )
      }

      if (!equal) {
        if (id == "sample_cols0") {
          manual_range_state$updating <- TRUE
        }

        if (id %in% c(
          "sample_keyword0",
          "blank_metadata_remove_suffixes",
          "qc_metadata_remove_suffixes",
          "add_preferred2"
        )) {
          updateSelectizeInput(
            session,
            id,
            choices = unique(c(
              unlist(control$choices),
              wanted
            )),
            selected = wanted
          )
        } else {
          settings_update_input(
            session,
            id,
            wanted,
            spec$type
          )
        }

        changed <- TRUE
      }
    }

    # Restore manual labels after column and label controls settle.
    if (!changed) {
      for (stage in c("blank", "qc")) {
        key <- paste0(stage, "_manual_labels")

        if (!key %in% settings_import$pending) next

        source_id <- if (stage == "blank") {
          "label_source"
        } else {
          "qc_label_source"
        }

        samples <- settings_safe(sample_names())

        if (!identical(input[[source_id]], "manual") ||
            !length(samples)) {
          issues[[key]] <- paste(
            "Waiting for sample names and manual label mode."
          )
          next
        }

        rows <- settings_import$manual[[paste0(stage, "_labels")]]

        tbl <- if (length(rows)) {
          dplyr::bind_rows(rows)
        } else {
          NULL
        }

        if (is.null(tbl) ||
            !all(samples %in% tbl$Sample)) {
          issues[[key]] <- paste(
            "Saved labels do not cover current samples;",
            "edit the label table or choose another label source."
          )
          next
        }

        tbl <- as.data.frame(
          tbl[
            match(samples, tbl$Sample),
            c("Sample", "Label")
          ]
        )

        if (stage == "blank") {
          manual_labels_blank(tbl)
        } else {
          manual_labels_qc(tbl)
        }

        settings_finish_items(key)
        changed <- TRUE
      }
    }

    settings_import$stable <- if (changed) {
      0L
    } else {
      settings_import$stable + 1L
    }

    settings_import$issues <- issues

    # Confirm updates before retiring successfully restored settings.
    if (!changed && settings_import$stable >= 3L) {
      settings_finish_items(
        setdiff(
          settings_import$pending,
          names(issues)
        )
      )

      settings_import$busy <- FALSE
    } else {
      settings_import$busy <- changed
    }

    # Check only unresolved items. Completed items are never reapplied.
    if (length(settings_import$pending)) {
      session$onFlushed(settings_probe, once = TRUE)
    }
  }, ignoreInit = TRUE)
  
  # -----------------------------------------------------------------------
  # Analysis settings: import and restoration
  # -----------------------------------------------------------------------

  observeEvent(input$settings_json, {
    req(input$settings_json)

    tryCatch({
      if (input$settings_json$size > 256 * 1024^2) {
        stop("Settings JSON exceeds 256 MB.")
      }

      obj <- jsonlite::fromJSON(
        input$settings_json$datapath,
        simplifyVector = FALSE
      )

      if (!identical(obj$format, "MetaboCensoR-analysis-settings") ||
          !identical(as.integer(obj$schema_version), 1L)) {
        stop("Unsupported settings format/version.")
      }

      values <- settings_validate_values(
        obj$transfer$parameters,
        settings_registry
      )

      labels <- obj$transfer$labels

      if (!is.null(labels) && !is.list(labels)) {
        stop("Invalid saved labels.")
      }

      for (rows in labels) {
        if (!length(rows)) next

        tbl <- dplyr::bind_rows(rows)

        if (!all(c("Sample", "Label") %in% names(tbl)) ||
            !is.character(tbl$Sample) ||
            !is.character(tbl$Label) ||
            anyNA(tbl$Sample) ||
            anyNA(tbl$Label) ||
            anyDuplicated(tbl$Sample)) {
          stop("Invalid sample-label mapping.")
        }
      }

      files <- obj$transfer$files
      if (!is.list(files)) stop("Invalid file records.")

      embedded <- list()

      for (id in intersect(names(files), settings_aux_ids)) {
        rec <- files[[id]]

        if (is.null(rec$content_base64)) next

        if (!is.character(rec$content_base64) ||
            length(rec$content_base64) != 1L ||
            nchar(rec$content_base64) > 30 * 1024^2) {
          stop("Invalid embedded CSV: ", id)
        }

        bytes <- jsonlite::base64_dec(rec$content_base64)

        if (length(bytes) > 20 * 1024^2) {
          stop("Embedded CSV exceeds 20 MB: ", id)
        }

        path <- tempfile(
          pattern = "metabocensor_settings_",
          fileext = ".csv"
        )

        writeBin(bytes, path)

        if (!identical(
          unname(tools::md5sum(path)),
          rec$md5
        )) {
          stop("CSV checksum mismatch: ", id)
        }

        embedded[[id]] <- data.frame(
          name = basename(rec$name),
          size = length(bytes),
          type = "text/csv",
          datapath = path,
          stringsAsFactors = FALSE
        )
      }

      # Only change the analysis state after validation succeeds.
      target_peak_csv_cache(empty_peak_targets())
      target_peak_cleared(FALSE)

      for (id in settings_aux_ids) {
        shinyjs::reset(id)
      }

      settings_embedded(embedded)

      settings_import$values <- values
      settings_import$files <- files
      settings_import$manual <- obj$transfer$labels
      settings_import$manual_done <- FALSE

      settings_import$notes <- c(
        paste("Source app:", obj$app_version),

        paste(
          "Previously applied steps:",
          paste(
            names(Filter(isTRUE, obj$transfer$originally_applied)),
            collapse = ", "
          )
        ),

        paste(
          "No filters have been run.",
          "Review the report and then apply the required steps."
        ),

        paste(
          "Selections requiring additional files are restored automatically",
          "when those files are uploaded.",
          "Final MGF selections are restored after compiling the output."
        ),

        if (length(embedded)) {
          paste(
            "Embedded CSVs restored:",
            paste(names(embedded), collapse = ", ")
          )
        }
      )

      settings_begin_restore()

    }, error = function(e) {
      showNotification(
        conditionMessage(e),
        type = "error",
        duration = 10
      )
    })
  }, ignoreInit = TRUE)

  # -----------------------------------------------------------------------
  # Analysis settings: report, processing guard, and resets
  # -----------------------------------------------------------------------

  output$settings_import_report <- renderUI({
    if (is.null(settings_import$values)) return(NULL)

    files <- settings_import$files

    file_notes <- vapply(
      intersect(
        names(files),
        c("file0", "active_mgf", settings_aux_ids)
      ),
      function(id) {
        rec <- files[[id]]
        if (is.null(rec)) return("")

        if (!is.null(settings_embedded()[[id]])) {
          return(
            paste(id, ": restored embedded", rec$name)
          )
        }

        current <- if (id == "active_mgf") {
          if (is.null(current_mgf())) {
            NULL
          } else {
            data.frame(
              name = current_mgf_name(),
              datapath = current_mgf()
            )
          }
        } else {
          settings_file(id)
        }

        actual <- settings_file_record(current)

        if (is.null(actual)) {
          paste(id, ": upload", rec$name)
        } else if (identical(actual$md5, rec$md5)) {
          paste(id, ": matches original", rec$name)
        } else {
          paste(
            id,
            ": different file loaded (allowed for a new analysis);",
            "original:",
            rec$name
          )
        }
      },
      character(1)
    )

    issue_notes <- vapply(
      names(settings_import$issues),
      function(id) {
        paste(
          id,
          ":",
          settings_import$issues[[id]]
        )
      },
      character(1)
    )

    div(
      class = "well",
      style = "color:#2c3e50;",

      tags$b(
        if (isTRUE(settings_import$busy)) {
          "Restoring settings..."
        } else {
          "Settings import report"
        }
      ),

      tags$ul(
        lapply(
          c(
            settings_import$notes,
            file_notes[nzchar(file_notes)],
            issue_notes
          ),
          tags$li
        )
      ),

      helpText(
        paste(
          "Missing inputs are checked automatically.",
          "If saved group or column names do not match your dataset,",
          "choose replacements manually; your choices are preserved."
        )
      )
    )
  })

    settings_ready <- function(include_final = FALSE, stage = NULL) {
    pending <- settings_import$pending %||% character(0)

    if (!length(pending)) return(TRUE)

    order <- c(
      "upload", "blank", "ms", "qc", "peak", "final"
    )

    last <- if (include_final) {
      "final"
    } else {
      stage %||% "peak"
    }

    stages <- order[seq_len(match(last, order))]

    ids <- names(settings_registry)[
      vapply(
        settings_registry,
        function(x) x$stage %in% stages,
        logical(1)
      )
    ]

    if ("blank" %in% stages) {
      ids <- c(ids, "blank_manual_labels")
    }

    if ("qc" %in% stages) {
      ids <- c(ids, "qc_manual_labels")
    }

    # Unused optional selections do not block processing.
    if (!isTRUE(input$enable_blank)) {
      ids <- setdiff(ids, "groups_to_remove")
    }

    if (!isTRUE(input$enable_isf2) ||
        !isTRUE(input$isf_ms2_check2)) {
      ids <- setdiff(ids, "isf_mgf_id_field")
    }

    if (!length(input$value_filters)) {
      ids <- setdiff(ids, "value_groups")
    }

    if (!"dratio" %in% (input$value_filters %||% character(0))) {
      ids <- setdiff(ids, "dratio_qc_group")
    }

    if (!identical(input$sample_mode0, "manual")) {
      ids <- setdiff(ids, "sample_cols0")
    }

    for (prefix in c("blank", "qc")) {
      src <- if (prefix == "blank") {
        input$label_source
      } else {
        input$qc_label_source
      }

      if (!identical(src, "from_metadata")) {
        ids <- setdiff(
          ids,
          paste0(
            prefix,
            c("_metadata_sample_col", "_metadata_label_col")
          )
        )
      }

      if (!identical(src, "manual")) {
        ids <- setdiff(
          ids,
          paste0(prefix, "_manual_labels")
        )
      }
    }

    blocked <- intersect(pending, ids)

    if (length(blocked)) {
      showNotification(
        paste(
          "Settings still waiting:",
          paste(blocked, collapse = ", "),
          "— wait briefly, upload the required file,",
          "or choose replacements manually."
        ),
        type = "warning",
        duration = 8
      )

      return(FALSE)
    }

    TRUE
  }

  observeEvent(input$clear_shared, {
    settings_embedded(list())
    settings_import$values <- NULL
    settings_import$pending <- character(0)
    settings_import$busy <- FALSE
    settings_import$issues <- list()
    settings_import$token <- settings_import$token + 1L

    for (stage in c("blank", "ms", "qc", "peak", "final", "mgf")) {
      settings_records[[stage]] <- NULL
    }

    shinyjs::reset("settings_json")
  }, ignoreInit = TRUE, priority = 100)

  for (stage in c("blank", "ms", "qc", "peak")) local({
    key <- stage

    observeEvent(input[[paste0("reset_", key)]], {
      assets <- switch(
        key,
        blank = c("meta_csv", "blank_metadata_csv"),
        ms = c("adduct_file2", "nl_file2"),
        qc = c("qc_meta_csv", "qc_metadata_csv"),
        peak = "target_peak_csv"
      )

      x <- settings_embedded()
      x[assets] <- NULL
      settings_embedded(x)

      settings_records[[key]] <- NULL
            reset_ids <- names(settings_registry)[
        vapply(
          settings_registry,
          function(x) x$stage == key,
          logical(1)
        )
      ]

      settings_finish_items(
        c(
          reset_ids,
          paste0(key, "_manual_labels")
        )
      )
    }, ignoreInit = TRUE, priority = 100)
  })
  
  observeEvent(
  list(input$reset_ms, input$clear_shared),
  {
    shinyWidgets::updatePrettyCheckbox(
      session,
      "add_consistent_nm2",
      value = FALSE
    )
  },
  ignoreInit = TRUE
)
  
  add_previous_polarity <- reactiveVal(NULL)

observeEvent(
  list(input$add_pol2, settings_file("adduct_file2")),
  {
    pol <- input$add_pol2 %||% "positive"

    definitions <- safe_read_csv_any(settings_file("adduct_file2"))

    if (is.null(definitions) ||
        !all(c("Name", "Charge", "Mult", "Mass") %in%
             names(definitions))) {
      definitions <- built_in_adducts_full()
    }

    if ("Ion_mode" %in% names(definitions)) {
      definitions <- definitions[
        tolower(as.character(definitions$Ion_mode)) == tolower(pol),
        ,
        drop = FALSE
      ]
    }

    available <- trimws(as.character(definitions$Name))
    available <- sort(unique(
      available[!is.na(available) & nzchar(available)]
    ))

    default_ion <- if (pol == "negative") "M-H" else "M+H"

    previous <- isolate(add_previous_polarity())
    selected <- isolate(input$add_preferred2)
    restoring <- isTRUE(isolate(settings_import$busy))

    if (is.null(previous) ||
        (!identical(previous, pol) && !restoring)) {
      selected <- default_ion
    }

    # Preserve custom selections and an intentionally empty selection.
    selected <- as.character(selected)

    updateSelectizeInput(
      session,
      "add_preferred2",
      choices = unique(c(available, selected)),
      selected = selected
    )

    add_previous_polarity(pol)
  },
  ignoreInit = FALSE
)

observeEvent(
  list(input$reset_ms, input$clear_shared),
  {
    shinyWidgets::updatePrettyCheckbox(
      session,
      "add_prefer2",
      value = FALSE
    )

    shiny::updateNumericInput(
      session,
      "add_prefer_pct2",
      value = 10
    )

    pol <- input$add_pol2 %||% "positive"
    default_ion <- if (pol == "negative") "M-H" else "M+H"

    definitions <- built_in_adducts_full()

    available <- as.character(
      definitions$Name[
        tolower(as.character(definitions$Ion_mode)) ==
          tolower(pol)
      ]
    )

    available <- available[
      !is.na(available) & nzchar(available)
    ]

    shiny::updateSelectizeInput(
      session,
      "add_preferred2",
      choices = sort(unique(c(available, default_ion))),
      selected = default_ion
    )
  },
  ignoreInit = TRUE,
  priority = -100
)
  
options(shiny.maxRequestSize = 1024 * 1024^2)
  # --------------------------
  # Shared upload hub (Tab 0)
  # --------------------------
  file_state <- reactiveValues(valid = FALSE)
  shared <- reactiveValues(raw = NULL, raw_orig = NULL, name = NULL, data_type = NULL,
                           export_template = NULL, export_colmap = NULL, export_rt_factor = 1,
                           msdial_preamble = NULL, msdial_export_names = NULL)

  # mgf
  filtered_mgf_sps <- reactiveVal(NULL)
  mgf_processing <- reactiveVal(FALSE)
  mgf_attempted <- reactiveVal(FALSE)
  
  current_mgf <- reactiveVal(NULL)
  current_mgf_name <- reactiveVal(NULL)
  parsed_mgf <- reactiveVal(NULL)
  mgf_true_names <- reactiveVal(NULL)
  
  load_mgf_file <- function(upload, input_id) {
  req(upload)
  ext <- tolower(tools::file_ext(upload$name))

  if (ext != "mgf") {
  showNotification("Error: Please upload a valid .mgf file.",
                   type = "error", duration = 5)
  shinyjs::reset(input_id)
  return(invisible(FALSE))
  }

  w <- Waiter$new(
    html = tagList(
      spin_6(),
      h4("Loading MGF into memory...",
         style = "color:#ffffff !important; text-shadow:none !important;")
    ),
    color = "rgba(44, 62, 80, 0.8)"
  )

  w$show()

  shinyjs::delay(50, {

    tryCatch({

      sps <- Spectra::Spectra(
        upload$datapath,
        source = MsBackendMgf::MsBackendMgf()
      )

      current_mgf(upload$datapath)
      current_mgf_name(upload$name)
      parsed_mgf(sps)
      mgf_true_names(names(Spectra::spectraData(sps)))

      filtered_mgf_sps(NULL)
      mgf_attempted(FALSE)

      showNotification(
        paste("MGF file", upload$name, "loaded successfully!"),
        type = "message",
        duration = 3
      )

    }, error = function(e) {

    shinyjs::reset(input_id)
  
    showNotification(
      paste("Error parsing MGF:", e$message),
      type = "error",
      duration = 5
    )

    }, finally = {
      w$hide()
    })
  })

  invisible(TRUE)
}
  
  observeEvent(input$isf_mgf_input, {
  req(input$isf_mgf_input)

  load_mgf_file(
    upload = input$isf_mgf_input,
    input_id = "isf_mgf_input"
  )
  }, ignoreInit = TRUE)
  
  output$isf_mgf_status_ui <- renderUI({
  req(input$isf_ms2_check2)
  sps <- parsed_mgf()
  if (is.null(sps) || length(sps) == 0) {

    div(
      style = paste0(
        "padding:8px; margin-bottom:10px;",
        "background:#f2dede; color:#a94442;",
        "border-radius:5px;"
      ),
      "No MGF loaded."
    )

  } else {

    div(
      style = paste0(
        "padding:8px; margin-bottom:10px;",
        "background:#dff0d8; color:#3c763d;",
        "border-radius:5px;"
      ),
      tags$b("MGF loaded: "),
      current_mgf_name() %||% "MGF file",
      sprintf(" (%d spectra)", length(sps))
    )
  }
})
  
  output$isf_mgf_field_ui <- renderUI({

  req(input$isf_ms2_check2)

  sps <- parsed_mgf()
  cols <- mgf_true_names()

  if (is.null(sps) || length(sps) == 0 || is.null(cols))
    return(NULL)

  mgf_default <- if ("acquisitionNum" %in% cols) {
    "acquisitionNum"
  } else {
    cols[1]
  }

  selectInput(
    "isf_mgf_id_field",
    "MGF Feature ID field:",
    choices = cols,
    selected = mgf_default
  )
})
  
  # raw table, etc
  observeEvent(list(input$file0, input$data_type0), {
    
    # 1. Check if file exists AND is marked as valid (not cleared)
    req(input$file0)
    file_state$valid <- TRUE
    
    w_up <- Waiter$new(
    html = tagList(spin_6(), h4("Reading Table...", style="color:#ffffff !important; text-shadow:none !important;")),
    color = "rgba(44, 62, 80, 0.8)"
    )
    w_up$show()
      
    shinyjs::delay(100, {
    tryCatch({

    ext <- tools::file_ext(input$file0$name)
    shiny::validate(need(ext == "csv", "Error: Please upload a .csv file."))

    type <- input$data_type0 %||% "mzmine"

    if (type == "msdial") {
      df0 <- as.data.frame(vroom::vroom(input$file0$datapath,
                delim = ",", col_names = FALSE, col_types = vroom::cols(.default = "c"), na = ""))
    } else {
      df0 <- as.data.frame(vroom::vroom(input$file0$datapath, delim = ",", show_col_types = FALSE))
    }

    # Wrap standardization 
    df_std <- standardize_peak_table(df0, type = type)
    
    req(df_std) # Stop if parsing failed

    # If successful, clear any previous error
    upload_error(NULL)
    invalidate_all_pipeline()

    shared$raw_orig  <- df0
    shared$raw       <- df_std
    shared$export_template  <- attr(df_std, "export_template")
    shared$export_colmap    <- attr(df_std, "export_colmap")
    shared$export_rt_factor <- attr(df_std, "export_rt_factor") %||% 1

    shared$msdial_preamble  <- attr(df_std, "msdial_preamble")
    shared$msdial_export_names <- attr(df_std, "msdial_export_names")
    
    shared$name      <- input$file0$name
    shared$data_type <- type
    
    shinyjs::reset("mgf_input")
    shinyjs::reset("isf_mgf_input")
    
    current_mgf(NULL)
    current_mgf_name(NULL)
    parsed_mgf(NULL)
    mgf_true_names(NULL)
    filtered_mgf_sps(NULL)
    mgf_processing(FALSE)
    mgf_attempted(FALSE)
    
    showNotification("Dataset loaded successfully!", type = "message", duration = 3)
    }, error = function(e) {
      upload_error(paste0("Parsing error: ", e$message))
      showNotification(paste0("Parsing error: ", e$message), type = "error", duration = 5)
    }, finally = {
      # 3. Always hide the waiter when done
      w_up$hide()
    })
  })
}, ignoreInit = TRUE)

observeEvent(input$clear_shared, {
    
    # 1. Reset Upload Data (Shared)
    shared$raw <- NULL
    shared$raw_orig <- NULL
    shared$name <- NULL
    shared$data_type <- NULL
    shared$export_template <- NULL
    shared$export_colmap <- NULL
    shared$export_rt_factor <- 1
    shared$msdial_preamble <- NULL
    shared$msdial_export_names <- NULL
    file_state$valid <- FALSE
    
    # 2. Reset Error Messages
    upload_error(NULL)
    
    # 3. Reset UI Input (Visual reset of the file bar)
    # This requires useShinyjs() in UI, which you have.
    shinyjs::reset("file0") 
    shinyjs::reset("meta_csv")    
    shinyjs::reset("qc_meta_csv")
    shinyjs::reset("target_peak_csv")
    shinyjs::reset("adduct_file2")
    shinyjs::reset("nl_file2")
    shinyjs::reset("mgf_input")
    shinyjs::reset("isf_mgf_input")
    
    # Reset metadata CSV inputs for Blank and QC labels
    shinyjs::reset("blank_metadata_csv")
    shinyjs::reset("blank_metadata_sample_col")
    shinyjs::reset("blank_metadata_label_col")
    shinyjs::reset("blank_metadata_remove_suffixes")
    
    shinyjs::reset("qc_metadata_csv")
    shinyjs::reset("qc_metadata_sample_col")
    shinyjs::reset("qc_metadata_label_col")
    shinyjs::reset("qc_metadata_remove_suffixes")
    
    updateRadioButtons(session, "label_source", selected = "from_rows")
    updateRadioButtons(session, "qc_label_source", selected = "inherit")
    
    updateSelectizeInput(session, "dratio_qc_group", selected = "")
    updateNumericInput(session, "dratio_cutoff", value = 50)
    shinyWidgets::updateCheckboxGroupButtons(
      session, "value_filters", selected = setdiff(input$value_filters %||% character(0), "dratio"))
    
    updatePrettyCheckbox(session, "blank_clean_metadata_names", value = FALSE)
    updatePrettyCheckbox(session, "qc_clean_metadata_names", value = FALSE)
    
    # 4. Reset Step 1 (Blank)
    blank_state$applied <- FALSE
    blank_state$show_summary <- FALSE
    blank_state$kept <- NULL
    blank_state$stats <- list(before = 0L, after = 0L, removed_blank = 0L)
    
    # 5. Reset Step 2 (MS)
    ms_state$applied <- FALSE
    ms_state$show_summary <- FALSE
    ms_state$matrix <- NULL
    ms_state$isf_status <- NULL
    
    ms_state$del_iso <- character(0)
    ms_state$del_add <- character(0)
    ms_state$del_nl  <- character(0)
    ms_state$del_isf <- character(0)
    ms_state$del_mis  <- character(0)
    ms_state$del_ring <- character(0)
    
    ms_state$mis_merge_map <- NULL
    ms_state$iso_table <- NULL
    ms_state$add_table <- NULL
    ms_state$nl_table  <- NULL
    ms_state$isf_table <- NULL
    ms_state$mis_table  <- NULL
    ms_state$ring_table <- NULL
    
    ms_state$stats <- list(before=0L, after=0L, removed_iso=0L, removed_add=0L, removed_nl=0L, removed_isf=0L, removed_mis = 0L, removed_ring = 0L)
    
    # 6. Reset Step 3 (QC)
    qc_state$applied <- FALSE
    qc_state$show_summary <- FALSE
    qc_state$kept <- NULL
    qc_state$stats <- list(before = 0L, after_final = 0L,
                           removed_zeros = 0L, removed_mean = 0L, removed_rsd = 0L, removed_dratio = 0L, removed_min = 0L, removed_total = 0L)
    
    # 7. Reset Step 4 (Peak)
    peak_state$applied <- FALSE
    peak_state$show_summary <- FALSE
    peak_state$kept <- NULL
    peak_state$target_matches <- empty_peak_matches()
    updateTextAreaInput(session, "target_peak_text", value = "")
    target_peak_csv_cache(empty_peak_targets())
    target_peak_cleared(TRUE)
    peak_state$stats <- list(
        before = 0L,
        after = 0L,
        removed_mz = 0L,
        removed_rt = 0L,
        removed_rmd = 0L,
        removed_amd = 0L,
        removed_target = 0L,
        matched_target = 0L,
        target_action = "remove",
        removed_total = 0L
      )
    
    # 8. Reset Final Results
    final_table(NULL)

    # Reset mgf processing
    current_mgf(NULL)
    current_mgf_name(NULL)
    parsed_mgf(NULL)
    mgf_true_names(NULL)
    filtered_mgf_sps(NULL)
    mgf_processing(FALSE)
    mgf_attempted(FALSE)
    
    # 10. Notification
    showNotification("Dataset, files and all processing steps have been completely cleared.", type = "warning", duration = 4)
    
  }, ignoreInit = TRUE)

  observeEvent(input$load_example, {
    file_state$valid <- TRUE
    
    w_up <- Waiter$new(
      html = tagList(spin_6(), h4("Loading Example Dataset...", style="color:#ffffff !important; text-shadow:none !important;")),
      color = "rgba(44, 62, 80, 0.8)"
    )
    w_up$show()
    
    shinyjs::delay(100, {
      tryCatch({
        # 1. Update the dropdown visually so the user knows it's an mzMine file
        updateSelectInput(session, "data_type0", selected = "mzmine")
        
        # 2. Use the RAW GitHub URL (vroom needs the raw CSV, not the HTML page)
        example_url <- "https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/extdata/orbi_iimn_gnps_quant.csv"
        
        # 3. Read data directly from GitHub
        df0 <- as.data.frame(vroom::vroom(example_url, delim = ",", show_col_types = FALSE))
        
        # 4. Standardize
        type <- "mzmine"
        df_std <- standardize_peak_table(df0, type = type)
        
        req(df_std) # Stop if parsing failed
        
        # 5. Clear any previous errors
        upload_error(NULL)
        invalidate_all_pipeline()
        
        # 6. Populate the shared reactiveValues just like a normal upload
        shared$raw_orig  <- df0
        shared$raw       <- df_std
        shared$export_template  <- attr(df_std, "export_template")
        shared$export_colmap    <- attr(df_std, "export_colmap")
        shared$export_rt_factor <- attr(df_std, "export_rt_factor") %||% 1
        
        shared$msdial_preamble  <- attr(df_std, "msdial_preamble")
        shared$msdial_export_names <- attr(df_std, "msdial_export_names")
        
        shared$name      <- "Example"
        shared$data_type <- type
        
        shinyjs::reset("mgf_input")
        shinyjs::reset("isf_mgf_input")
        
        current_mgf(NULL)
        current_mgf_name(NULL)
        parsed_mgf(NULL)
        mgf_true_names(NULL)
        filtered_mgf_sps(NULL)
        mgf_processing(FALSE)
        mgf_attempted(FALSE)
        
        showNotification("Example dataset loaded successfully!", type = "message", duration = 3)
        
      }, error = function(e) {
        upload_error(paste0("Error loading example dataset: ", e$message))
      }, finally = {
        w_up$hide()
      })
    })
  })

  output$shared_header <- renderUI({
    req(shared$raw)
    h3(sprintf("Dataset: %s", shared$name))
  })

  output$shared_preview <- renderDT({
  req(shared$raw)

  df_show <- limit_table_preview(
    shared$raw,
    input$limit_table_preview,
    max_rows = 50,
    max_cols = 50
  )

  df_show <- clean_mzmine_export(df_show)

  colmap <- shared$export_colmap
  if (!is.null(colmap)) {
    for (std_nm in names(colmap)) {
      orig_nm <- colmap[[std_nm]]
      if (std_nm %in% names(df_show) && nzchar(orig_nm)) {
        names(df_show)[names(df_show) == std_nm] <- orig_nm
      }
    }
  }

  datatable(df_show, options = list(scrollX = TRUE, pageLength = 5))
})

  output$quick_stats_ui <- renderUI({
    # Wait until the raw data is loaded
    req(shared$raw)
    
    # Safely try to get sample columns (won't display if there's a keyword error)
    sc <- try(sample_cols0(), silent = TRUE)
    if (inherits(sc, "try-error")) return(NULL)
    
    n_features <- format(nrow(as.data.frame(shared$raw)), big.mark = ",")
    n_samples  <- format(length(sc), big.mark = ",")
    
    # Render two side-by-side dashboard metric cards
    div(style = "display: flex; gap: 15px; margin-bottom: 15px; margin-top: 5px;",
        div(style = "flex: 1; background-color: #f8f9fa; padding: 10px 15px; border-radius: 6px; border-left: 4px solid #EE2C2C; box-shadow: 0 1px 3px rgba(0,0,0,0.05);",
            h5("Total Samples Detected", style = "margin: 0 0 5px 0; color: #2c3e50; font-weight: bold; text-transform: uppercase; font-size: 14px;"),
            h3(n_samples, class = "quick-stat-samples", style = "margin: 0; color: #EE2C2C; font-weight: 800; font-size: 28px;")
        ),
        div(style = "flex: 1; background-color: #f8f9fa; padding: 10px 15px; border-radius: 6px; border-left: 4px solid #3498db; box-shadow: 0 1px 3px rgba(0,0,0,0.05);",
            h5("Total Features (Peaks)", style = "margin: 0 0 5px 0; color: #2c3e50; font-weight: bold; text-transform: uppercase; font-size: 14px;"),
            h3(n_features, class = "quick-stat-features", style = "margin: 0; color: #3498db; font-weight: 800; font-size: 28px;")
        ),
        tags$details(
 style = "flex: 1; background-color: #f8f9fa; padding: 10px 15px; border-radius: 6px; border-left: 4px solid #FF8C00; box-shadow: 0 1px 3px rgba(0,0,0,0.05);",

  tags$summary(
    style = "cursor:pointer; font-weight:bold; font-size: 14px; text-transform: uppercase;",
    icon("circle-info"),
    " Large datasets / memory limits"
  ),

  tags$p(
    style = "margin-top:10px;  margin-bottom:8px;",
    "The web version is subject to both memory usage and credit limits. ",
    "For large datasets or memory-intensive analyses, we recommend activating the “Limit table previews” option and running MetaboCensoR locally. "
  ),

  tags$a(
    "Local installation instructions",
    href = "https://github.com/plyush1993/MetaboCensoR#launch-the-app-rocket",
    target = "_blank",
    style = "font-weight:bold; color:#FF8C00;"
  )
)
    )
  })
  
  output$global_controls0 <- renderUI({
  req(shared$raw)
  df <- as.data.frame(shared$raw, check.names = FALSE)
  cols_std <- names(df)

  # Create named choices: UI shows original names, server receives standard names
  display_names <- cols_std
  colmap <- shared$export_colmap

  if (!is.null(colmap)) {

    for (std_nm in names(colmap)) {
      orig_nm <- colmap[[std_nm]]
      idx <- match(std_nm, cols_std)

      if (!is.na(idx) && nzchar(orig_nm)) {
        display_names[idx] <- orig_nm
      }
    }
  }

  # XCMS: first column is the native feature identifier.
  choices_list <- setNames(cols_std, display_names)

    norm_id <- function(x) gsub("[^a-z0-9]", "", tolower(x))
      default_rid <- switch(
        shared$data_type %||% "default",
        mzmine = {
          ii <- which(norm_id(cols_std) == "rowid")[1]
          if (!is.na(ii)) cols_std[ii] else cols_std[1]
        },
        msdial = {
          ii <- which(norm_id(cols_std) == "alignmentid")[1]
          if (!is.na(ii)) cols_std[ii] else cols_std[1]
        },
        xcms = cols_std[1],
        cols_std[1]
      )
    default_mz  <- if ("mz" %in% cols_std) "mz" else cols_std[1]
    default_rt  <- if ("rt" %in% cols_std) "rt" else cols_std[1]

    tagList(
      selectInput("row_id_col0", "Feature ID:", choices = choices_list, selected = default_rid),
      selectInput("mz_col0",     "m/z column:", choices = choices_list, selected = default_mz),
      selectInput("rt_col0",     "rt column:",  choices = choices_list, selected = default_rt),
      radioButtons(
        "sample_mode0", "How to define sample columns?",
        choices = c(
          "Auto-detect numeric sample columns" = "auto",
          "By keyword match" = "kws",
          "Pick columns manually" = "manual"
        ),
        selected = "kws"
      ),

      conditionalPanel(
        condition = "input.sample_mode0 == 'kws'",
        selectizeInput(
          "sample_keyword0",
          "Sample column keywords (pick/add multiple):",
          choices  = c(".mzML", ".mzXML", ".raw", ".d", ".wiff", ".lcd", "Peak area", "Area", "_Area"),
          selected = c(".mzML", ".mzXML"),
          multiple = TRUE,
          options  = list(create = TRUE, createOnBlur = TRUE,
                          placeholder = "Type to add (e.g. Area) and press Enter")
        )
      ),

      conditionalPanel(
        condition = "input.sample_mode0 == 'manual'",
        selectizeInput(
          "sample_cols0",
          "Pick sample columns:",
          choices = choices_list,
          selected = NULL,
          multiple = TRUE,
          options = list(placeholder = "Select first and last sample columns")
        )
      ),

    )
  })

  manual_range_state <- reactiveValues(
  first = NULL,
  selected = character(0),
  updating = FALSE
)

  observeEvent(shared$raw, {
  manual_range_state$first <- NULL
  manual_range_state$selected <- character(0)
  manual_range_state$updating <- FALSE
}, ignoreInit = TRUE)
  
observeEvent(input$sample_cols0, {

  req(shared$raw)

  sel  <- input$sample_cols0 %||% character(0)
  cols <- names(shared$raw)

  # Ignore the observer call caused by updateSelectizeInput()
  if (isTRUE(manual_range_state$updating)) {
    manual_range_state$updating <- FALSE
    manual_range_state$selected <- sel
    return()
  }

  # Detect newly clicked column(s)
  added <- setdiff(sel, manual_range_state$selected)

  # Allow manual removal of selected columns
  removed <- setdiff(manual_range_state$selected, sel)
  if (length(removed)) {
    manual_range_state$selected <- sel
    if (!is.null(manual_range_state$first) &&
        manual_range_state$first %in% removed) {
      manual_range_state$first <- NULL
    }
    return()
  }

  if (!length(added)) {
    manual_range_state$selected <- sel
    return()
  }

  new_col <- tail(added, 1)

  # First click = start of a new range
  if (is.null(manual_range_state$first)) {

    manual_range_state$first <- new_col
    manual_range_state$selected <- sel
    return()
  }

  # Second click = end of the range
  first_col <- manual_range_state$first

  p1 <- match(first_col, cols)
  p2 <- match(new_col, cols)

  if (!is.na(p1) && !is.na(p2)) {

    range_cols <- cols[min(p1, p2):max(p1, p2)]

    # Add new range to already selected ranges
    all_selected <- union(manual_range_state$selected, range_cols)

    # Keep original peak-table column order
    all_selected <- cols[cols %in% all_selected]

    manual_range_state$first <- NULL
    manual_range_state$selected <- all_selected
    manual_range_state$updating <- TRUE

    updateSelectizeInput(
      session,
      "sample_cols0",
      selected = all_selected
    )
  }

}, ignoreInit = TRUE)
  
  output$sharedUploaded <- reactive({ !is.null(shared$raw) && nrow(as.data.frame(shared$raw)) > 0 })
  outputOptions(output, "sharedUploaded", suspendWhenHidden = FALSE)

  output$msInputReady <- reactive({
  !is.null(shared$raw) && (
    (input$sample_mode0 %||% "auto") == "auto" ||
    ((input$sample_mode0 %||% "auto") == "kws"    && !is.null(input$sample_keyword0) && length(input$sample_keyword0) > 0) ||
    ((input$sample_mode0 %||% "auto") == "manual" && !is.null(input$sample_cols0)    && length(input$sample_cols0) > 0)
  )
  })
  outputOptions(output, "msInputReady", suspendWhenHidden = FALSE)

  output$qcInputReady <- reactive({
  !is.null(shared$raw) && (
    (input$sample_mode0 %||% "auto") == "auto" ||
    ((input$sample_mode0 %||% "auto") == "kws"    && !is.null(input$sample_keyword0) && length(input$sample_keyword0) > 0) ||
    ((input$sample_mode0 %||% "auto") == "manual" && !is.null(input$sample_cols0)    && length(input$sample_cols0) > 0)
  )
  })
  outputOptions(output, "qcInputReady", suspendWhenHidden = FALSE)

  output$peakInputReady <- reactive({
  !is.null(shared$raw) && (
    (input$sample_mode0 %||% "auto") == "auto" ||
    ((input$sample_mode0 %||% "auto") == "kws"    && !is.null(input$sample_keyword0) && length(input$sample_keyword0) > 0) ||
    ((input$sample_mode0 %||% "auto") == "manual" && !is.null(input$sample_cols0)    && length(input$sample_cols0) > 0)
  )
  })
  outputOptions(output, "peakInputReady", suspendWhenHidden = FALSE)

  # --------------------------
  # Canonical raw df with .FID
  # --------------------------
  raw_fid <- reactive({
    req(shared$raw, input$row_id_col0)
    raw0 <- clean_mzmine_export(shared$raw)

    idres <- make_internal_ids(
      raw_df = raw0,
      rid_col = input$row_id_col0,
      mz_col = input$mz_col0,
      rt_col = input$rt_col0
    )
    raw0$.FID <- idres$ids_unique
    raw0
  })

  upload_error <- reactiveVal(NULL)

  output$upload_tab_error <- renderUI({
    msg <- upload_error()
    if (is.null(msg)) return(NULL)
    # Styled box for the error
    div(
      style = "color: #a94442; background-color: #f2dede; border-color: #ebccd1; 
               padding: 20px; margin-bottom: 20px; border: 1px solid transparent; 
               border-radius: 4px; font-size: 18px; font-weight: bold; text-align: center;",
      icon("exclamation-triangle"), " ", msg
    )
  })
  
  sample_cols0 <- reactive({
    
    req(raw_fid())
    upload_error(NULL)
    df <- raw_fid()
    cols <- names(df)
   
    mode <- input$sample_mode0 %||% "auto"
   
    # always exclude known meta columns
    meta <- unique(c(".FID", input$row_id_col0, input$mz_col0, input$rt_col0, "mz", "rt"))
    meta <- meta[!is.na(meta) & nzchar(meta)]
   
    if (mode == "manual") {
      shiny::validate(need(!is.null(input$sample_cols0) && length(input$sample_cols0) > 0,
                    "Pick sample columns (Upload tab)."))
      sc <- intersect(input$sample_cols0, cols)
      shiny::validate(need(length(sc) > 0, "Manual sample columns not found in table."))
      return(sc)
    }
   
    if (mode == "kws") {
      kws <- input$sample_keyword0 %||% character(0)
      idx <- multi_sample_idx(cols, kws)
      
      # --- UPDATED ERROR LOGIC ---
      if (length(idx) == 0) {
        msg <- paste0("Error: No sample columns matched the keywords: ", paste(kws, collapse = ", "))
        
        # A) Show Corner Notification
        shiny::showNotification(msg, type = "error", duration = 8)
        
        # B) Show Big Error in Main Panel
        upload_error(msg)
        
        # C) Stop processing
        shiny::validate(need(FALSE, msg))
      }
      # ---------------------------
      
      sc <- cols[idx]
      sc <- setdiff(sc, meta)
      shiny::validate(need(length(sc) > 0, "Keyword hits were only meta columns. Use Manual/Auto."))
      return(sc)
    }
   
    # AUTO: numeric-like columns not meta and not 'row ...' helpers
    cand <- setdiff(cols, meta)
    cand <- cand[!grepl("^row\\b", cand, ignore.case = TRUE)] 
   
    prop_num <- vapply(df[cand], function(x) {
      x2 <- suppressWarnings(as.numeric(as.character(x)))
      mean(is.finite(x2), na.rm = TRUE)
    }, numeric(1))
   
    sc <- cand[prop_num >= 0.7] 
   
    shiny::validate(need(length(sc) > 0,
                  "Auto-detect found no numeric sample columns. Switch to Manual or Keywords."))
    sc
  })
  
  sample_names <- reactive({
  req(sample_cols0())
  sample_cols0()
  })

  output$sample_list_table <- renderDT({

  req(sample_names())

  tbl <- data.frame(
    Sample = sample_names(),
    stringsAsFactors = FALSE
  )

  datatable(
    tbl,
    options = list(
      pageLength = 5,
      scrollX = TRUE,
      ordering = FALSE,
      searching = FALSE
    ),
    rownames = FALSE
  )

}, server = FALSE)
  
  raw_zeroed <- reactive({
    req(raw_fid(), sample_cols0())
    df <- raw_fid()
    sc <- sample_cols0()
    
    # Replace NA with 0 ONLY in the confirmed sample intensity columns
    for (col in sc) {
      num_vec <- suppressWarnings(as.numeric(df[[col]]))
      num_vec[is.na(num_vec)] <- 0
      df[[col]] <- num_vec
    }
    df
  })
  
  # ---- Labels for Blank step ----
  output$blank_label_upload_warning <- renderUI({
  src <- input$label_source %||% "from_rows"

  need_file <- FALSE

  if (identical(src, "from_custom") && is.null(settings_file("meta_csv"))) {
    need_file <- TRUE
  }

  if (identical(src, "from_metadata") && is.null(settings_file("blank_metadata_csv"))) {
    need_file <- TRUE
  }

  if (!need_file) return(NULL)

  div(class="alert alert-warning text-center", 
            style="font-size: 18px; font-weight: bold; margin-top: 15px;", 
            icon("exclamation-triangle"), " Please upload a CSV file.")
})
  
  custom_labels_blank <- reactive({
  req(settings_file("meta_csv"), sample_names())

  ext <- tools::file_ext(settings_file("meta_csv")$name)
  shiny::validate(need(ext == "csv", "Upload a .csv for labels (one column, no header)."))

  vec <- vroom::vroom(settings_file("meta_csv")$datapath, col_names = FALSE, delim = ",") |> pull(1)

  shiny::validate(
    need(
      length(vec) == length(sample_names()),
      sprintf("Label count (%d) must match #samples (%d).", length(vec), length(sample_names()))
    )
  )

  as.character(vec)
})

manual_labels_blank <- reactiveVal(NULL)

observeEvent(sample_names(), {
  req(sample_names())

  auto_labs <- labels_from_sample_names(
    sample_names(),
    token_sep = input$token_sep %||% "_",
    token_index = input$label_index %||% 2,
    show_notification = identical(input$tabs, "blank")
  )

  manual_labels_blank(
    make_label_table(sample_names(), auto_labs)
  )
}, ignoreInit = FALSE)

observeEvent(input$apply_auto_labels_blank, {
  req(sample_names())

  auto_labs <- labels_from_sample_names(
    sample_names(),
    token_sep = input$token_sep %||% "_",
    token_index = input$label_index %||% 2,
    show_notification = identical(input$tabs, "blank")
  )

  manual_labels_blank(
    make_label_table(sample_names(), auto_labs)
  )

  showNotification(
    "Editable Blank label table was filled from current token labels.",
    type = "message",
    duration = 3
  )
}, ignoreInit = TRUE)

observeEvent(input$labels_table_cell_edit, {
  info <- input$labels_table_cell_edit

  tbl <- manual_labels_blank()
  req(tbl)

  row_i <- as.integer(info$row)

  shiny::validate(
    need(row_i >= 1 && row_i <= nrow(tbl), "Edited row is outside label table.")
  )

  # Only Label column should be editable in the UI,
  # so always write the edited value into Label.
  tbl$Label[row_i] <- trimws(as.character(info$value))

  manual_labels_blank(tbl)

  showNotification(
    paste0("Label updated: ", tbl$Sample[row_i], " -> ", tbl$Label[row_i]),
    type = "message",
    duration = 2
  )
}, ignoreInit = TRUE)

blank_metadata_raw <- reactive({
  req(settings_file("blank_metadata_csv"))
  read_metadata_csv(settings_file("blank_metadata_csv"), context = "Blank metadata labels")
})


output$blank_metadata_sample_col_ui <- renderUI({
  req(blank_metadata_raw())

  cols <- names(blank_metadata_raw())

  selectInput(
    "blank_metadata_sample_col",
    "Metadata sample-name column:",
    choices = cols,
    selected = guess_metadata_sample_col(cols)
  )
})


output$blank_metadata_label_col_ui <- renderUI({
  req(blank_metadata_raw())

  cols <- names(blank_metadata_raw())
  sample_col <- input$blank_metadata_sample_col %||% guess_metadata_sample_col(cols)
  choices <- setdiff(cols, sample_col)

  shiny::validate(
    need(length(choices) > 0, "Metadata file has no column available for labels.")
  )

  selectizeInput(
    "blank_metadata_label_col",
    "Metadata column to use as Label:",
    choices = choices,
    selected = guess_metadata_label_col(cols, sample_col),
    multiple = FALSE
  )
})


blank_metadata_labels <- reactive({
  req(
    settings_file("blank_metadata_csv"),
    input$blank_metadata_sample_col,
    input$blank_metadata_label_col,
    sample_names()
  )

  metadata_labels_by_sample(
    upload = settings_file("blank_metadata_csv"),
    sample_names = sample_names(),
    sample_col = input$blank_metadata_sample_col,
    label_col = input$blank_metadata_label_col,
    clean_enabled = isTRUE(input$blank_clean_metadata_names),
    remove_suffixes = input$blank_metadata_remove_suffixes %||% character(0),
    context = "Blank metadata labels"
  )
})

label_vector_blank <- reactive({
  req(sample_names())

  src <- input$label_source %||% "from_rows"

  if (identical(src, "from_custom")) {

    custom_labels_blank()

  } else if (identical(src, "from_metadata")) {

    blank_metadata_labels()

  } else if (identical(src, "manual")) {

    tbl <- manual_labels_blank()
    req(tbl)

    shiny::validate(
      need(nrow(tbl) == length(sample_names()),
           "Manual label table must match the number of samples."),
      need(!any(is.na(tbl$Label) | tbl$Label == ""),
           "All samples must have labels.")
    )

    as.character(tbl$Label)

  } else {

    labels_from_sample_names(
      sample_names(),
      token_sep = input$token_sep %||% "_",
      token_index = input$label_index %||% 2
    )
  }
})

output$labels_table <- renderDT({
  req(sample_names(), label_vector_blank())

  src <- input$label_source %||% "from_rows"

  tbl <- if (identical(src, "manual")) {
    manual_labels_blank()
  } else {
    make_label_table(sample_names(), label_vector_blank())
  }

  req(tbl)

  datatable(
    tbl,
    editable = if (identical(src, "manual")) {
      list(
        target = "cell",
        disable = list(columns = c(0)) # do not edit Sample column
      )
    } else {
      FALSE
    },
    options = list(
      pageLength = 5,
      scrollX = TRUE,
  ordering = FALSE,
  searching = FALSE
    ),
    rownames = FALSE
  )
}, server = FALSE)

  # --------------------------
  # STEP 1 state: Blank filter
  # --------------------------
  blank_state <- reactiveValues(
    applied = FALSE,
    show_summary = FALSE,
    kept = NULL,
    stats = list(before = 0L, after = 0L, removed_blank = 0L)
  )

  mat0 <- reactive({
  req(raw_fid(), raw_zeroed(), sample_cols0())
  build_matrix_from_raw(raw_zeroed(), sample_cols = sample_cols0())
  })

  ds0_with_label <- reactive({
    req(mat0(), label_vector_blank())
    tibble(Label = label_vector_blank()) %>% bind_cols(as_tibble(mat0()))
  })

  output$blank_controls1 <- renderUI({
    req(ds0_with_label())
    labs <- sort(unique(ds0_with_label()$Label))
    tagList(
      selectizeInput(
        "groups_to_remove",
        "Choose blank/media group(s):",
        choices = labs,
        multiple = TRUE,
        selected = intersect(
          isolate(input$groups_to_remove) %||% character(0),
          labs
        ),
        options = list(
          placeholder = "Pick one or more (e.g., Media, Blank)"
        )
      ),
      radioButtons(
        "blank_mode", "Filtering mode:",
        choices = c(
          "Blank < Cutoff * Sample Max" = "mean_cutoff",
          "Drop any feature detected in Blank" = "drop_detected"
        ),
        selected = isolate(input$blank_mode) %||% "mean_cutoff"
      ),
      conditionalPanel(
        condition = "input.blank_mode == 'mean_cutoff'",
        numericInput(
            "blank_cutoff",
            "Cutoff (fraction of max experimental mean):",
            value = isolate(input$blank_cutoff) %||% 0.10,
            min = 0,
            step = 0.01
          )
      )
    )
  })

  blank_plot_data <- eventReactive(input$plot_blank, {
    req(ds0_with_label(), input$groups_to_remove, input$blank_mode)
    ds <- ds0_with_label()
    groups <- input$groups_to_remove
    feats <- numeric_feature_names(ds)
    
    shiny::validate(need(length(feats) > 0, "No numeric features to plot."))

    mode <- input$blank_mode

    if (mode == "mean_cutoff") {
      # --- MODE 1: Ratio Cutoff ---
      # Calculate means for all groups
      mean_table <- ds %>%
        group_by(Label) %>%
        summarise(across(all_of(feats), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

      # Get Blank means
      blanks <- mean_table %>% filter(Label %in% groups) %>% select(-Label)
      shiny::validate(need(nrow(blanks) > 0, "Selected Blank groups not found in data."))
      blank_means <- blanks %>% summarise(across(everything(), ~ mean(.x, na.rm = TRUE)))
      blank_vec <- as.numeric(blank_means[1, ])

      # Get Experimental maximum means
      exps <- mean_table %>% filter(!Label %in% groups) %>% select(-Label)
      shiny::validate(need(nrow(exps) > 0, "No experimental groups remaining to compare against."))
      max_exp <- vapply(exps, function(x) max(x, na.rm = TRUE), numeric(1))

      # Calculate Ratio
      ratio <- blank_vec / max_exp

      valid <- is.finite(blank_vec) &
        is.finite(max_exp) &
        blank_vec >= 0 &
        max_exp >= 0

      status <- rep("Other / undefined", length(feats))

      status[valid & blank_vec > 0 & max_exp > 0 & is.finite(ratio)] <- "Positive finite ratio"

      status[valid & blank_vec == 0 & max_exp > 0] <- "Zero blank / positive sample"

      status[valid & blank_vec > 0 & max_exp == 0] <- "Positive blank / zero sample"

      status[valid & blank_vec == 0 & max_exp == 0] <- "Both zero"

      df <- tibble::tibble(
        Feature = feats,
        Blank = blank_vec,
        Sample = as.numeric(max_exp),
        Ratio = ratio,
        Status = status
      )

      return(list(mode = "mean_cutoff", data = df))

    } else if (mode == "drop_detected") {
      # --- MODE 2: Drop Detected ---
      blanks <- ds %>% filter(Label %in% groups)
      shiny::validate(need(nrow(blanks) > 0, "Selected Blank groups not found in data."))

      # Check if feature has ANY signal > 0 in the blank groups
      detected <- vapply(feats, function(f) any(blanks[[f]] > 0, na.rm = TRUE), logical(1))
      
      df <- tibble::tibble(
        Feature = feats, 
        Detected = detected,
        Status = ifelse(detected, "Filtered", "Kept")
      )
      
      return(list(mode = "drop_detected", data = df))
    }
  }, ignoreInit = TRUE)

  # Flag to trigger the UI ConditionalPanel
  output$blankPlotReady <- reactive({ !is.null(blank_plot_data()) })
  outputOptions(output, "blankPlotReady", suspendWhenHidden = FALSE)

  # Render the Plotly histogram
  output$blank_plot <- renderPlotly({
    res <- blank_plot_data()
    req(res)
    
    mode <- res$mode
    df <- res$data
    req(nrow(df) > 0)
    
    total_feats <- nrow(df)

        if (mode == "mean_cutoff") {
      current_cutoff <- input$blank_cutoff %||% 0.10

      shiny::validate(
        need(
          length(current_cutoff) == 1L &&
            is.finite(current_cutoff) &&
            current_cutoff >= 0,
          "Enter a finite, non-negative blank cutoff."
        )
      )

      # Match the actual filtering rule, including zero cases.
      keep <- df$Blank < current_cutoff * pmax(df$Sample, 0)
      keep[is.na(keep)] <- FALSE

      removed_count <- sum(!keep)
      perc_removed <- round(100 * removed_count / total_feats, 1)

      # Only positive finite ratios can appear on a log axis.
      positive <- df$Ratio[df$Status == "Positive finite ratio"]

      fmt <- function(x) {
        trimws(formatC(x, format = "g", digits = 4))
      }

      bins <- data.frame(
        x = numeric(0),
        count = integer(0),
        hover = character(0)
      )

      # Default display range when all ratios are zero/undefined.
      axis_range <- c(-2, 1)
      bin_width <- 0.1

      if (length(positive)) {
        log_values <- log10(positive)

        lower <- floor(min(log_values))
        upper <- ceiling(max(log_values))

        # Also handle datasets with one unique ratio.
        if (upper <= lower) upper <- lower + 1

        edges <- seq(lower, upper, length.out = 51)

        h <- hist(
          log_values,
          breaks = edges,
          plot = FALSE,
          include.lowest = TRUE,
          right = FALSE
        )

        left <- head(h$breaks, -1)
        right <- tail(h$breaks, -1)

        bins <- data.frame(
          x = h$mids,
          count = h$counts,
          hover = paste0(
            "Blank/sample ratio: ",
            fmt(10^left),
            " – ",
            fmt(10^right),
            "<br>Features: ",
            h$counts
          )
        )

        axis_range <- range(h$breaks)
        bin_width <- diff(h$breaks)[1]
      }

      # Include the cutoff in the visible range.
      shapes <- list()

      if (current_cutoff > 0) {
        cutoff_position <- log10(current_cutoff)
        axis_range <- range(c(axis_range, cutoff_position))

        shapes <- list(
          list(
            type = "line",
            xref = "x",
            yref = "paper",
            x0 = cutoff_position,
            x1 = cutoff_position,
            y0 = 0,
            y1 = 1,
            line = list(
              color = "red",
              dash = "dash",
              linewidth = 1
            )
          )
        )
      }

      # Positions are logarithmic; tick labels show original ratios.
      tick_positions <- seq(
        floor(axis_range[1]),
        ceiling(axis_range[2]),
        by = 1
      )

      # Avoid overcrowding for unusually wide distributions.
      if (length(tick_positions) > 12L) {
        tick_positions <- tick_positions[unique(round(seq(1, length(tick_positions), length.out = 12)))]
      }

      count_status <- function(label) {
        sum(df$Status == label)
      }

     other_count <- count_status("Other / undefined")

      summary_text <- paste0(
        "<b>Filtered: ", removed_count, " of ", total_feats,
        " (", perc_removed, "%)</b>",
        " | Cutoff: ", fmt(current_cutoff),

        "<br><b>Not shown on log axis:</b> ",
        "blank = 0, sample &gt; 0: ",
        count_status("Zero blank / positive sample"),

        "; blank &gt; 0, sample = 0: ",
        count_status("Positive blank / zero sample"),

        "; both = 0: ",
        count_status("Both zero"),

        if (other_count > 0) {
          paste0("; other/undefined: ", other_count)
        } else {
          ""
        }
      )

      annotations <- list(
        list(
          x = 0,
          y = 1.02,
          xref = "paper",
          yref = "paper",
          xanchor = "left",
          yanchor = "bottom",
          text = summary_text,
          align = "left",
          showarrow = FALSE,
          font = list(size = 12, color = "#2c3e50")
        )
      )

      if (!length(positive)) {
        annotations[[length(annotations) + 1L]] <- list(
          x = 0.5,
          y = 0.5,
          xref = "paper",
          yref = "paper",
          text = "No positive finite ratios to display.",
          showarrow = FALSE
        )
      }

      p <- plotly::plot_ly(
        data = bins,
        x = ~x,
        y = ~count,
        type = "bar",
        text = ~hover,
        textposition = "none",
        hoverinfo = "text",
        marker = list(
          color = "royalblue",
          line = list(color = "black", width = 0.5)
        ),
        showlegend = FALSE
      ) %>%
        plotly::layout(
          title = list(
            text = "Blank to Sample Ratio Distribution",
            y = 0.99
          ),
          xaxis = list(
            title = paste0(
              "Ratio: Mean(Blank) / Max(Mean(Sample))",
              " (log10)"
            ),
            tickmode = "array",
            tickvals = tick_positions,
            ticktext = fmt(10^tick_positions),
            range = axis_range + c(-0.03, 0.03),
            zeroline = FALSE
          ),
          yaxis = list(
            title = "Feature count",
            rangemode = "tozero"
          ),
          shapes = shapes,
          annotations = annotations,
          margin = list(t = 75, b = 65, l = 65, r = 20),
          plot_bgcolor = "white",
          paper_bgcolor = "white",
          bargap = 0
        )

      return(p)

    } else if (mode == "drop_detected") {
      # --- PLOT 2: Bar chart for Drop Detected ---
      removed_count <- sum(df$Detected, na.rm = TRUE)
      perc_removed <- round((removed_count / total_feats) * 100, 1)

      # Create summary table for ggplot
      summary_df <- as.data.frame(table(df$Status))
      names(summary_df) <- c("Status", "Count")

      gg <- ggplot(summary_df, aes(x = Status, y = Count, fill = Status)) +
        geom_bar(stat = "identity", alpha = 0.8, color = "black", width = 0.5) +
        scale_fill_manual(values = c("Filtered" = "indianred", "Kept" = "mediumseagreen")) +
        theme_minimal() +
        labs(x = "", y = "Feature Count", title = "Blank Detection Status") +
        theme(legend.position = "none", plot.title = element_text(hjust = 0.5))

      p <- ggplotly(gg, tooltip = c("y", "x")) %>% 
        layout(
          annotations = list(
            x = 0.95, y = 0.95, 
            text = paste0("<b>Filtered: ", perc_removed, "%</b>"),
            showarrow = FALSE, xref = 'paper', yref = 'paper',
            font = list(color = "red", size = 16)
          ),
          margin = list(t = 50)
        )
      return(p)
    }
  })
  
  run_step1_blank <- function() {
    req(ds0_with_label())
    ds <- ds0_with_label()
    feats <- numeric_feature_names(ds)

    blank_state$stats$before <- length(feats)

    keep <- feats
    if (isTRUE(input$enable_blank)) {
      groups <- input$groups_to_remove
      if (identical(input$blank_mode, "mean_cutoff")) {
        cutoff <- suppressWarnings(as.numeric(input$blank_cutoff))
        keep <- compute_blank_keep_mean(ds, groups, cutoff)
      } else {
        keep <- compute_blank_keep_detected(ds, groups)
      }
    }

    blank_state$applied <- TRUE
    blank_state$show_summary <- TRUE
    blank_state$kept <- keep
    blank_state$stats$after <- length(keep)
    blank_state$stats$removed_blank <- blank_state$stats$before - blank_state$stats$after
    settings_capture("blank", blank_state$stats)

    if (!isTRUE(input$enable_blank)) {
      showNotification("Blank Filters disabled. Step 1 frozen as pass-through.", type="message", duration=4)
    } else if (blank_state$stats$after == 0) {
      showNotification("Blank Filters removed all features. Try relaxing cutoffs.", type="error", duration=5)
    } else {
      showNotification(sprintf("Step 1 frozen: kept %d of %d features.", blank_state$stats$after, blank_state$stats$before), type="message", duration=4)
    }
  }

  observeEvent(input$apply_blank, {
    if (!settings_ready(stage = "blank")) return()
    if (isTRUE(input$enable_blank) && length(input$groups_to_remove) == 0) {
      showNotification("Error: Please select at least one Blank/Media group before applying.", type = "error", duration = 5)
      return() # Stop execution immediately
    }
    
    w <- Waiter$new(
      id = "blank_table_out", 
      html = tagList(spin_6(), h4("Applying Blank Filters...", style="color:#ffffff !important; text-shadow:none !important;")),
      color = "rgba(44, 62, 80, 0.8)"
    )
    w$show()
    
    shinyjs::disable("apply_blank")
    
    shinyjs::delay(50, {
      tryCatch({
        run_step1_blank()
        invalidate_after_blank()
      }, finally = {
        w$hide()
        shinyjs::enable("apply_blank")
      })
    })
  }, ignoreInit = TRUE)

  observeEvent(input$reset_blank, {
    blank_state$applied <- FALSE
    blank_state$show_summary <- FALSE
    blank_state$kept <- NULL
    blank_state$stats <- list(before = 0L, after = 0L, removed_blank = 0L)
    
    # Clear Blank labels uploads
    shinyjs::reset("meta_csv")
    shinyjs::reset("blank_metadata_csv")
    shinyjs::reset("blank_metadata_sample_col")
    shinyjs::reset("blank_metadata_label_col")
    shinyjs::reset("blank_metadata_remove_suffixes")
  
    updateRadioButtons(session, "label_source", selected = "from_rows")
    updatePrettyCheckbox(session, "blank_clean_metadata_names", value = FALSE)
    
    invalidate_after_blank()
    showNotification("Step 1 reset: pass-through.", type = "message", duration = 3)
  }, ignoreInit = TRUE)

  raw_after_blank <- reactive({
    req(raw_zeroed())
    if (!isTRUE(blank_state$applied) || is.null(blank_state$kept)) return(raw_zeroed())
    df <- raw_zeroed()
    df[df$.FID %in% blank_state$kept, , drop = FALSE]
  })

  output$blank_header_in <- renderUI({ req(raw_zeroed()); h3("Input table") })
  output$blank_table_in  <- renderDT({
  req(raw_zeroed())
  datatable(limit_table_preview(raw_zeroed(), input$limit_table_preview, 50, 50),
            options = list(scrollX = TRUE, pageLength = 5))
})
  output$blank_header_out <- renderUI({ req(raw_after_blank()); h3("Output table — after Blank Filters") })
  output$blank_table_out <- renderDT({
  req(raw_after_blank())
  datatable(limit_table_preview(raw_after_blank(), input$limit_table_preview, 50, 50),
            options = list(scrollX = TRUE, pageLength = 5))
})

  output$blank_filter_summary <- renderUI({
    req(blank_state$applied)
    req(isTRUE(blank_state$show_summary))

    before <- blank_state$stats$before %||% 0L
    after  <- blank_state$stats$after %||% before
    removed_blank <- blank_state$stats$removed_blank %||% (before - after)

    summary_table_ui(
      "Filtering results — Step 1 (Blank Filters)",
      tibble::tibble(
        Metric = c("Features before", "Removed by Blank Filters", "Features after"),
        Value  = c(before, removed_blank, after)
      )
    )
  }) 

    # --------------------------
    # STEP 2 state: MS Filters (REPLACEMENT)
    # --------------------------
    ms_state <- reactiveValues(
      applied = FALSE,
      show_summary = FALSE,
      matrix = NULL,
    
      del_iso = character(0),
      del_add = character(0),
      del_nl  = character(0),
      del_isf = character(0),
      del_mis = character(0),
      del_ring = character(0),
    
      mis_merge_map = NULL,
      iso_table = NULL,
      add_table = NULL,
      nl_table  = NULL,
      isf_table = NULL,
      mis_table = NULL,
      ring_table = NULL,
      
      isf_status = NULL,
    
      stats = list(
        before = 0L, after = 0L,
        removed_iso = 0L, removed_add = 0L, removed_nl = 0L, removed_isf = 0L, removed_mis = 0L, removed_ring = 0L
      )
    )
    
    # input matrix + feature meta remain based on Blank output (keep your existing reactives)
    mat_ms_in <- reactive({
    req(raw_after_blank(), sample_cols0())
    build_matrix_from_raw(raw_after_blank(), sample_cols = sample_cols0())
    })
    
    ft_ms_in <- reactive({
      req(raw_after_blank(), mat_ms_in(), input$mz_col0, input$rt_col0)
      build_feature_meta(raw_after_blank(), input$mz_col0, input$rt_col0, ds_matrix = mat_ms_in())
    })
    
    run_step2_ms <- function(hostess = NULL) {
      req(mat_ms_in(), ft_ms_in())
      ds <- as.data.frame(mat_ms_in())
      ft <- as.data.frame(ft_ms_in())
    
      ms_state$isf_status <- NULL
      ms_state$stats$before <- ncol(ds)
      ms_state$stats$removed_iso  <- 0L
      ms_state$stats$removed_add  <- 0L
      ms_state$stats$removed_nl   <- 0L
      ms_state$stats$removed_isf  <- 0L
      ms_state$stats$removed_mis  <- 0L
      ms_state$stats$removed_ring <- 0L
      
      ms_state$del_iso  <- character(0)
      ms_state$del_add  <- character(0)
      ms_state$del_nl   <- character(0)
      ms_state$del_isf  <- character(0)
      ms_state$del_mis  <- character(0)
      ms_state$del_ring <- character(0)
      
      ms_state$mis_merge_map <- NULL
      ms_state$iso_table  <- NULL
      ms_state$add_table  <- NULL
      ms_state$nl_table   <- NULL
      ms_state$isf_table  <- NULL
      ms_state$mis_table  <- NULL
      ms_state$ring_table <- NULL
    
      # helper to refresh intensity after each filtering step
      refresh_ft <- function(ds, ft) {
        ints <- suppressWarnings(colMeans(ds, na.rm = TRUE))
        ft2 <- ft %>% dplyr::filter(Feature %in% colnames(ds))
        ft2$intensity <- as.numeric(ints[ft2$Feature])
        ft2
      }
      ft <- refresh_ft(ds, ft)
    
      # ==========================
      # A) Isotopes / dimer-series collapse
      # ==========================
      if (!is.null(hostess)) hostess$set(10)
      if (isTRUE(input$enable_iso2)) {
        z_max <- as.integer(input$iso_zmax2 %||% 3)
        n_iso <- as.integer(input$iso_n2 %||% 1)
        n_d   <- as.integer(input$iso_nd2 %||% 3)
        delta <- 1.00336
    
        shifts_iso <- tidyr::expand_grid(z = 1:z_max, k = 1:n_iso) %>%
          dplyr::mutate(
            name = paste0("C13*", k, " (z=", z, ")"),
            delta_mz = delta * k / z
          ) %>% dplyr::select(name, delta_mz)
    
        shifts_dimer <- tibble::tibble(
          name = paste0("C13*(", 1:n_d, "+0.5)"),
          delta_mz = delta * ((1:n_d) + 0.5)
        )
    
        shifts <- dplyr::bind_rows(shifts_iso, shifts_dimer)
    
        pk <- ft %>%
          dplyr::transmute(Feature, mz, rt, intensity) %>%
          dplyr::filter(is.finite(mz), is.finite(rt), Feature %in% colnames(ds))
    
        tol_fun <- mz_tol_fun_factory(
          type = input$iso_tol_type2 %||% "da",
          mz_tol_da = as.numeric(input$iso_mz_tol2 %||% 0.005),
          ppm = as.numeric(input$iso_ppm2 %||% 10)
        )
    
        edges <- make_mass_shift_edges(
          pk = pk, shifts = shifts,
          rt_tol = as.numeric(input$iso_rt2 %||% 0.01),
          tol_fun = tol_fun
        )
        edges$r <- NA_real_
        
        if (nrow(edges) > 0) {
          X <- as.matrix(ds)
          idx1 <- match(edges$Feature1, colnames(X))
          idx2 <- match(edges$Feature2, colnames(X))
          edges$r <- cor_for_pairs(X, idx1, idx2)
          
          rm(X); gc() 
          
          edges <- edges %>% dplyr::filter(is.finite(r), r >= as.numeric(input$iso_cor2 %||% 0.80))
        }
        
        res_iso <- collapse_components_keep_most_intense(edges, pk, group_col = "iso_group")
        
        # Isotope/dimer annotation per feature — include both directions
        iso_by_peak <- dplyr::bind_rows(
          edges %>%
            dplyr::transmute(
              Feature = Feature1,
              connected_to = Feature2,
              shift = as.character(shift),
              r = as.numeric(r)
            ),
          edges %>%
            dplyr::transmute(
              Feature = Feature2,
              connected_to = Feature1,
              shift = as.character(shift),
              r = as.numeric(r)
            )
        ) %>%
          dplyr::filter(!is.na(Feature), !is.na(connected_to)) %>%
          dplyr::distinct(Feature, connected_to, shift, .keep_all = TRUE) %>%
          dplyr::arrange(Feature, connected_to, shift) %>%
          dplyr::group_by(Feature) %>%
          dplyr::summarise(
            connected_to = paste(connected_to, collapse = "; "),
            shift = paste(shift, collapse = "; "),
            r = paste(formatC(r, format = "f", digits = 3), collapse = "; "),
            .groups = "drop"
          )
        
        iso_tbl <- res_iso$table %>%
          dplyr::left_join(iso_by_peak, by = "Feature") %>%
          dplyr::mutate(
            connected_to = tidyr::replace_na(connected_to, "none"),
            shift = tidyr::replace_na(shift, "none"),
            r = tidyr::replace_na(r, "none")
          ) %>%
          dplyr::relocate(connected_to, .after = Feature)
        
        ms_state$del_iso <- setdiff(colnames(ds), res_iso$keep)
        ms_state$stats$removed_iso <- length(ms_state$del_iso)
        ms_state$iso_table <- iso_tbl
    
        if (length(ms_state$del_iso) > 0) {
          ds <- ds[, setdiff(colnames(ds), ms_state$del_iso), drop = FALSE]
          ft <- refresh_ft(ds, ft)
        }
        suppressWarnings(rm(shifts_iso, shifts_dimer, shifts, pk, edges, res_iso))
        gc()
      }
    
      # ==========================
      # B) Adduct families collapse (neutral mass)
      # ==========================
      if (!is.null(hostess)) hostess$set(25)
      if (isTRUE(input$enable_add2) && ncol(ds) > 0) {
        pol <- input$add_pol2 %||% "positive"
    
        adducts_df <- safe_read_csv_any(settings_file("adduct_file2"))
        if (is.null(adducts_df)) adducts_df <- built_in_adducts_full()
    
        # Expect columns like: Ion_mode, Name, Charge, Mult, Mass (your file)
        adducts_df <- as.data.frame(adducts_df, stringsAsFactors = FALSE)
        if (!all(c("Name","Charge","Mult","Mass") %in% names(adducts_df))) {
          showNotification("Adduct CSV missing required columns (Name, Charge, Mult, Mass). Using built-in adducts.", type="warning", duration=5)
          adducts_df <- built_in_adducts_full()
        }
    
        if ("Ion_mode" %in% names(adducts_df)) {
          adducts_df <- adducts_df %>% dplyr::filter(tolower(Ion_mode) == tolower(pol))
        }
    
        add_def <- adducts_df %>%
          dplyr::transmute(
            adduct = as.character(Name),
            z      = abs(as.numeric(Charge)),
            mult   = as.numeric(Mult),
            shift  = as.numeric(Mass)
          ) %>%
          dplyr::filter(is.finite(z), is.finite(mult), is.finite(shift), z > 0, mult > 0)
    
        pk <- ft %>%
          dplyr::transmute(Feature, mz = as.numeric(mz), rt = as.numeric(rt), intensity = as.numeric(intensity)) %>%
          dplyr::filter(is.finite(mz), is.finite(rt), Feature %in% colnames(ds)) %>%
          dplyr::mutate(peak_id = as.character(row_number()))
    
        feat_by_pid <- setNames(pk$Feature, pk$peak_id)
    
        tol_fun <- mz_tol_fun_factory(
          type = input$add_tol_type2 %||% "da",
          mz_tol_da = as.numeric(input$add_mz_tol2 %||% 0.005),
          ppm = as.numeric(input$add_ppm2 %||% 10)
        )
    
        min_NM <- as.numeric(input$add_min_nm2 %||% 50)
        rt_tol_add <- as.numeric(input$add_rt2 %||% 0.005)
    
        peaks <- pk %>%
          dplyr::transmute(
            peak_id = as.character(peak_id),
            Feature = as.character(Feature),
            mz      = as.numeric(mz),
            ret     = as.numeric(rt),
            int     = as.numeric(intensity)
          )
    
        # Build neutral mass intervals for each (peak, adduct)
        pad <- tidyr::crossing(peaks, add_def) %>%
          dplyr::mutate(
            tol_mz = tol_fun(mz),
            M      = ((mz - shift) * z) / mult,
            nm_lo  = M - (tol_mz * z / mult),
            nm_hi  = M + (tol_mz * z / mult)
          ) %>%
          dplyr::filter(is.finite(M), is.finite(nm_lo), is.finite(nm_hi), M > min_NM)
    
        if (nrow(pad) > 0) {
          pad_dt <- data.table::as.data.table(pad)
          data.table::setkey(pad_dt, nm_lo, nm_hi)
    
          hits_dt <- data.table::foverlaps(
            x = pad_dt, y = pad_dt,
            by.x = c("nm_lo","nm_hi"), by.y = c("nm_lo","nm_hi"),
            type = "any", nomatch = 0L
          )
    
          hits <- tibble::as_tibble(hits_dt) %>%
            dplyr::filter(
              peak_id < i.peak_id,
              abs(ret - i.ret) <= rt_tol_add
            ) %>%
            dplyr::mutate(
              M_est = (M + i.M) / 2,
              mz_pred_to   = (i.mult * M_est) / i.z + i.shift,
              mz_pred_from = (mult   * M_est) / z   + shift,
              err_to   = abs(i.mz - mz_pred_to),
              err_from = abs(mz   - mz_pred_from)
            ) %>%
            dplyr::filter(err_to <= i.tol_mz, err_from <= tol_mz) %>%
            dplyr::transmute(
              from = peak_id,
              to   = i.peak_id,
              from_adduct = adduct,
              to_adduct   = i.adduct,
              from_charge = z,
              to_charge   = i.z,
            
              # Shared NM interval for this particular pair of assignments.
              nm_lo = pmax(nm_lo, i.nm_lo),
              nm_hi = pmin(nm_hi, i.nm_hi)
            ) %>%
            dplyr::distinct()
    
            # Preserve the original edge structure when the option is disabled.
              if (!isTRUE(input$add_consistent_nm2)) {
                hits <- hits %>%
                  dplyr::select(-nm_lo, -nm_hi) %>%
                  dplyr::distinct()
              }
            
          suppressWarnings(rm(pad_dt, hits_dt, pad)); gc()
          
          if (nrow(hits) > 0) {
            # Correlation filter on edges
            X <- as.matrix(ds)
            f1 <- feat_by_pid[hits$from]
            f2 <- feat_by_pid[hits$to]
            idx1 <- match(f1, colnames(X))
            idx2 <- match(f2, colnames(X))
            hits$r <- cor_for_pairs(X, idx1, idx2)
    
            rm(X); gc()
            
            hits_corr <- hits %>%
              dplyr::filter(is.finite(r), r >= as.numeric(input$add_cor2 %||% 0.80))
    
            # Raw groups (all edges) + refined families (corr edges only)
            g_raw <- igraph::graph_from_data_frame(hits[,c("from","to")], directed = FALSE)
            memb_raw <- igraph::components(g_raw)$membership
            group_map <- tibble::tibble(peak_id = names(memb_raw), group_id = as.integer(memb_raw))
            
            suppressWarnings(rm(g_raw, memb_raw)); gc()
            
            # strict rt control
            if (isTRUE(input$add_strict_rt2)) {
              
              # 1. Assign strict RT group to each node within its broad group
              nodes_rt <- peaks %>%
                dplyr::inner_join(group_map, by = "peak_id") %>%
                dplyr::group_by(group_id) %>%
                dplyr::arrange(ret, .by_group = TRUE) %>%
                dplyr::mutate(rt_group = split_rt_strict(ret, as.numeric(input$add_rt2 %||% 0.005))) %>%
                dplyr::ungroup()
              
              # 2. Filter hits_corr to ONLY keep edges where both nodes share the same strict RT group
              edges_corr_rt <- hits_corr %>%
                dplyr::left_join(nodes_rt %>% dplyr::select(peak_id, group_id, rt_from = rt_group), 
                                 by = c("from" = "peak_id")) %>%
                dplyr::left_join(nodes_rt %>% dplyr::select(peak_id, rt_to = rt_group), 
                                 by = c("to" = "peak_id")) %>%
                dplyr::filter(!is.na(rt_from), !is.na(rt_to), rt_from == rt_to) %>%
                dplyr::mutate(block = paste0(group_id, "_", rt_from))
              
              suppressWarnings(rm(nodes_rt))
              
            } else {
              # Fallback if strict RT control is turned off
              edges_corr_rt <- hits_corr %>%
                dplyr::left_join(group_map, by = c("from" = "peak_id")) %>%
                dplyr::mutate(block = as.character(group_id))
            }
            
            fam_map <- edges_corr_rt %>%
              dplyr::group_by(block) %>%
              dplyr::group_modify(~{
                ed <- .x %>% dplyr::select(from, to) %>% dplyr::distinct()
                if (nrow(ed) == 0) return(tibble::tibble(peak_id = character(), family_id = character()))
                g <- igraph::graph_from_data_frame(ed, directed = FALSE)
                memb <- igraph::components(g)$membership
                tibble::tibble(
                  peak_id   = names(memb),
                  family_id = paste0(.y$block, "_F", as.integer(memb))
                )
              }) %>% dplyr::ungroup()
    
            nm_excluded <- character(0)

            if (isTRUE(input$add_consistent_nm2)) {
            
              original_members <- as.character(fam_map$peak_id)
            
              nm_result <- select_consistent_nm(
                edges = edges_corr_rt,
                fam_map = fam_map,
                peaks = peaks
              )
            
              edges_corr_rt <- nm_result$edges
              fam_map <- nm_result$fam_map
            
              nm_excluded <- setdiff(
                original_members,
                fam_map$peak_id
              )
            }
            
            # adduct annotation per peak (from/to lists)
            # adduct annotation per peak, based only on final correlated / strict-RT edges
              add_by_peak <- dplyr::bind_rows(
                edges_corr_rt %>%
                  dplyr::transmute(
                    peak_id = as.character(from),
                    pair = paste0(from_adduct, " -> ", to_adduct, " [", feat_by_pid[to], "]"),
                    r_value = as.numeric(r)
                  ),
              
                edges_corr_rt %>%
                  dplyr::transmute(
                    peak_id = as.character(to),
                    pair = paste0(to_adduct, " -> ", from_adduct, " [", feat_by_pid[from], "]"),
                    r_value = as.numeric(r)
                  )
              ) %>%
                dplyr::filter(!is.na(pair), nzchar(pair)) %>%
                dplyr::group_by(peak_id) %>%
                dplyr::summarise(
                  adducts = paste(sort(unique(pair)), collapse = "; "),
                  connected_to = paste(
                    sort(unique(gsub("^.*\\[|\\]$", "", pair))), collapse = "; "),
                  r = paste(formatC(r_value[match(sort(unique(pair)), pair)], format = "f", digits = 3), collapse = "; "),
                  .groups = "drop"
                )
    
            # representative per family = max intensity
            reps <- peaks %>%
              dplyr::left_join(fam_map, by = "peak_id") %>%
              dplyr::filter(!is.na(family_id)) %>%
              dplyr::group_by(family_id) %>%
              dplyr::slice_max(order_by = int, n = 1, with_ties = FALSE) %>%
              dplyr::ungroup() %>%
              dplyr::transmute(peak_id, keep_rep = TRUE)
    
            if (isTRUE(input$add_prefer2)) {
            reps <- .mc_preferred_adduct_reps(
              peaks = peaks,
              fam_map = fam_map,
              edges = edges_corr_rt,
              preferred = input$add_preferred2,
              max_drop = as.numeric(input$add_prefer_pct2 %||% 10)
            )
          }
            
            in_family <- unique(fam_map$peak_id)
    
          fam_map_simple <- fam_map %>%
          dplyr::select(
            peak_id,
            family_id,
            dplyr::any_of("neutral_mass")
          ) %>%
          dplyr::distinct()
          
          add_tbl <- peaks %>%
            dplyr::left_join(group_map, by="peak_id") %>%
            dplyr::left_join(fam_map_simple, by="peak_id") %>%   
            dplyr::left_join(add_by_peak, by="peak_id") %>%
            dplyr::left_join(reps, by="peak_id") %>%
            dplyr::mutate(
              group_id = tidyr::replace_na(group_id, 0L),
              adducts  = tidyr::replace_na(adducts, "none"),
              connected_to = tidyr::replace_na(connected_to, "none"), # <-- ADD THIS LINE
              keep_rep = tidyr::replace_na(keep_rep, FALSE),
              status = dplyr::case_when(
                group_id == 0 ~ "kept (no group)",
                peak_id %in% nm_excluded ~ "kept (outside selected NM family)",
                !(peak_id %in% in_family) ~ "kept (no corr-family)",
                keep_rep ~ "keep_rep",
                TRUE ~ "filtered"
              )
            ) %>%
            dplyr::arrange(group_id, family_id, dplyr::desc(int))
          
            ms_state$add_table <- add_tbl
    
            del_pids <- add_tbl %>%
              dplyr::filter(status == "filtered") %>%
              dplyr::pull(peak_id) %>% as.character()
    
            ms_state$del_add <- unname(feat_by_pid[del_pids])
            ms_state$del_add <- ms_state$del_add[!is.na(ms_state$del_add)]
            ms_state$stats$removed_add <- length(ms_state$del_add)
    
            if (ms_state$stats$removed_add > 0) {
              ds <- ds[, setdiff(colnames(ds), ms_state$del_add), drop = FALSE]
              ft <- refresh_ft(ds, ft)
            }
            
            suppressWarnings(rm(hits, hits_corr, group_map, edges_corr_rt, fam_map, fam_map_simple, add_by_peak, reps, add_tbl))
            gc()
            
          }
        }
        
        suppressWarnings(rm(adducts_df, add_def, pk, peaks)); gc()
        
      }
    
      # ==========================
      # C) Neutral losses collapse
      # ==========================
      if (!is.null(hostess)) hostess$set(55)
      if (isTRUE(input$enable_nl2) && ncol(ds) > 0) {
        nl_pol <- input$nl_pol2 %||% "positive"
        nl_df <- safe_read_csv_any(settings_file("nl_file2"))
        if (is.null(nl_df)) nl_df <- built_in_neutral_losses_full()
    
        if (is.null(nl_df)) {
          showNotification("Neutral loss table not found (upload or place CSV in app folder). Skipping NL step.", type="warning", duration=5)
        } else {
          # try to standardize expected columns (your file)
          nl_df <- as.data.frame(nl_df, stringsAsFactors = FALSE)
          
          if (!all(c("Accurate Mass", "Neutral Loss") %in% names(nl_df))) {
          showNotification(
            paste(
              "Neutral loss CSV missing required columns",
              "('Accurate Mass', 'Neutral Loss').",
              "Using built-in neutral losses."
            ),
            type = "warning",
            duration = 5
          )
        
          nl_df <- as.data.frame(
            built_in_neutral_losses_full(),
            stringsAsFactors = FALSE
          )
        }
          
          if ("Pos" %in% names(nl_df) && "Neg" %in% names(nl_df)) {
            if (nl_pol == "positive") {
              nl_df <- nl_df %>% dplyr::filter(Pos == "+")
            } else if (nl_pol == "negative") {
              nl_df <- nl_df %>% dplyr::filter(Neg == "+")
            }
          }
          
          has_formula <- "Formula" %in% names(nl_df)
          has_class   <- "substructure or compound class" %in% names(nl_df)
          if (!all(c("Accurate Mass","Neutral Loss") %in% names(nl_df))) {
            showNotification("Neutral loss CSV missing expected columns ('Accurate Mass', 'Neutral Loss'). Skipping NL step.", type="warning", duration=6)
          } else {
            nl_tbl <- nl_df %>%
              dplyr::transmute(
                loss_mass = as.numeric(`Accurate Mass`),
                loss_name = as.character(`Neutral Loss`),
                loss_formula = if (has_formula) as.character(.data[["Formula"]]) else NA_character_,
                loss_class   = if (has_class)   as.character(.data[["substructure or compound class"]]) else NA_character_
              ) %>% dplyr::filter(is.finite(loss_mass), loss_mass > 0)
    
            pk <- ft %>%
              dplyr::transmute(Feature, mz = as.numeric(mz), rt = as.numeric(rt), intensity = as.numeric(intensity)) %>%
              dplyr::filter(is.finite(mz), is.finite(rt), Feature %in% colnames(ds)) %>%
              dplyr::mutate(peak_id = as.character(row_number()))
            feat_by_pid <- setNames(pk$Feature, pk$peak_id)
    
            # candidate pairs by RT proximity
            rt_pairs <- make_rt_pairs(pk, rt_tol = as.numeric(input$nl_rt2 %||% 0.002))
             if (nrow(rt_pairs) > 0) {
             if (nrow(nl_tbl) > 0) {
                # add mz/rt + compute delta_mz
                pkm <- pk %>% dplyr::select(Feature, mz, rt, peak_id)
                pairs2 <- rt_pairs %>%
                  dplyr::left_join(pkm, by = c("Feature1"="Feature")) %>%
                  dplyr::rename(mz1=mz, rt1=rt, pid1=peak_id) %>%
                  dplyr::left_join(pkm, by = c("Feature2"="Feature")) %>%
                  dplyr::rename(mz2=mz, rt2=rt, pid2=peak_id) %>%
                  dplyr::mutate(
                    prec_id = dplyr::if_else(mz1 >= mz2, pid1, pid2),
                    frag_id = dplyr::if_else(mz1 >= mz2, pid2, pid1),
                    prec_mz = pmax(mz1, mz2),
                    frag_mz = pmin(mz1, mz2),
                    delta_mz = prec_mz - frag_mz,
                    delta_rt = abs(rt1 - rt2)
                  ) %>% dplyr::filter(is.finite(delta_mz), delta_mz > 0)
    
                tol_fun <- mz_tol_fun_factory(
                  type = input$nl_tol_type2 %||% "da",
                  mz_tol_da = as.numeric(input$nl_mz_tol2 %||% 0.005),
                  ppm = as.numeric(input$nl_ppm2 %||% 10)
                )
    
                # range match via foverlaps
                dt_pairs <- data.table::as.data.table(pairs2)
                dt_pairs[, `:=`(lo = delta_mz - tol_fun(delta_mz), hi = delta_mz + tol_fun(delta_mz))]
                dt_nl <- data.table::as.data.table(nl_tbl)
                dt_nl[, `:=`(lo = loss_mass, hi = loss_mass)]
    
                data.table::setkey(dt_pairs, lo, hi)
                data.table::setkey(dt_nl, lo, hi)
    
                hits_dt <- data.table::foverlaps(dt_pairs, dt_nl, type = "any", nomatch = 0L)
                
                suppressWarnings(rm(dt_pairs, dt_nl)); gc()
                
                hits <- tibble::as_tibble(hits_dt)
                suppressWarnings(rm(hits_dt)); gc()

                # Calculate correlation once per unique mass-matched pair.
                pair_cor <- hits %>%
                  dplyr::distinct(prec_id, frag_id)
                pair_cor$r <- numeric(nrow(pair_cor))
                
                if (nrow(pair_cor) > 0) {
                  X <- as.matrix(ds)
                  idx1 <- match(
                    unname(feat_by_pid[as.character(pair_cor$prec_id)]),
                    colnames(X))
                  idx2 <- match(
                    unname(feat_by_pid[as.character(pair_cor$frag_id)]),
                    colnames(X))
                  pair_cor$r <- cor_for_pairs(X, idx1, idx2)
                  rm(X); gc()
                }

                # Attach correlations to all matching neutral-loss annotations.
                hits <- hits %>%
                  dplyr::left_join(
                    pair_cor,
                    by = c("prec_id", "frag_id")
                  ) %>%
                  dplyr::filter(
                    is.finite(r),
                    r >= as.numeric(input$nl_cor2 %||% 0.95)
                  ) %>%
                  dplyr::mutate(diff = abs(delta_mz - loss_mass)) %>%
                  dplyr::arrange(diff, dplyr::desc(r)) %>%
                  dplyr::distinct(
                    prec_id, frag_id, loss_name,
                    .keep_all = TRUE
                  ) %>%
                  dplyr::select(
                    prec_id, frag_id, prec_mz, frag_mz,
                    delta_mz, loss_name, loss_formula, loss_class,
                    r, diff, delta_rt
                  )

                rm(pair_cor)
    
                if (nrow(hits) > 0) {

  # Pairwise directional filtering:
  # higher m/z = precursor; lower m/z = putative neutral-loss product
  del_pids <- unique(as.character(hits$frag_id))

  ms_state$del_nl <- unique(unname(feat_by_pid[del_pids]))
  ms_state$del_nl <- ms_state$del_nl[!is.na(ms_state$del_nl)]
  ms_state$stats$removed_nl <- length(ms_state$del_nl)

  ms_state$nl_table <- hits %>%
    dplyr::mutate(
      prec_feature = unname(feat_by_pid[as.character(prec_id)]),
      frag_feature = unname(feat_by_pid[as.character(frag_id)]),
      prec_status = dplyr::if_else(
        as.character(prec_id) %in% del_pids, "filtered", "kept"
      ),
      frag_status = "filtered"
    ) %>%
    dplyr::left_join(
      pk %>% dplyr::select(peak_id, prec_rt = rt, prec_int = intensity),
      by = c("prec_id" = "peak_id")
    ) %>%
    dplyr::left_join(
      pk %>% dplyr::select(peak_id, frag_rt = rt, frag_int = intensity),
      by = c("frag_id" = "peak_id")
    ) %>%
    dplyr::select(
      prec_feature, frag_feature, prec_status, frag_status,
      prec_mz, frag_mz, prec_rt, frag_rt, prec_int, frag_int,
      delta_mz, loss_name, r, delta_rt
    ) %>%
    dplyr::arrange(prec_feature, dplyr::desc(r))

  if (ms_state$stats$removed_nl > 0) {
    ds <- ds[, setdiff(colnames(ds), ms_state$del_nl), drop = FALSE]
    ft <- refresh_ft(ds, ft)
  }

  suppressWarnings(rm(hits, del_pids))
}
              }
            }
            
            suppressWarnings(rm(pk, rt_pairs, nl_tbl, nl_df)); gc()
            
          }
        }
      }
    
      # ==========================
      # D) Fragments (ISF) collapse
      # ==========================
      if (!is.null(hostess)) hostess$set(65)
      if (isTRUE(input$enable_isf2) && ncol(ds) > 0) {
        pk <- ft %>%
          dplyr::transmute(Feature, mz = as.numeric(mz), rt = as.numeric(rt), intensity = as.numeric(intensity)) %>%
          dplyr::filter(is.finite(mz), is.finite(rt), Feature %in% colnames(ds)) %>%
          dplyr::mutate(peak_id = as.character(row_number()))
        feat_by_pid <- setNames(pk$Feature, pk$peak_id)
    
        rt_pairs <- make_rt_pairs(pk, rt_tol = as.numeric(input$isf_rt2 %||% 0.002))
        if (nrow(rt_pairs) > 0) {
          X <- as.matrix(ds)
          idx1 <- match(rt_pairs$Feature1, colnames(X))
          idx2 <- match(rt_pairs$Feature2, colnames(X))
          rt_pairs$r <- cor_for_pairs(X, idx1, idx2)
          
          rm(X); gc()
          
          rt_pairs <- rt_pairs %>% dplyr::filter(is.finite(r), r >= as.numeric(input$isf_cor2 %||% 0.95))
    
          if (nrow(rt_pairs) > 0) {
            pkm <- pk %>% dplyr::select(Feature, mz, rt, intensity, peak_id)
            pairs2 <- rt_pairs %>%
              dplyr::left_join(pkm, by = c("Feature1"="Feature")) %>%
              dplyr::rename(mz1=mz, rt1=rt, int1=intensity, pid1=peak_id) %>%
              dplyr::left_join(pkm, by = c("Feature2"="Feature")) %>%
              dplyr::rename(mz2=mz, rt2=rt, int2=intensity, pid2=peak_id) %>%
              dplyr::mutate(
                prec_id = dplyr::if_else(mz1 >= mz2, pid1, pid2),
                frag_id = dplyr::if_else(mz1 >= mz2, pid2, pid1),
                prec_mz = pmax(mz1, mz2),
                frag_mz = pmin(mz1, mz2),
                delta_mz = prec_mz - frag_mz,
                prec_int = dplyr::if_else(mz1 >= mz2, int1, int2),
                frag_int = dplyr::if_else(mz1 >= mz2, int2, int1),
                frag_to_prec = (frag_int + 1e-12) / (prec_int + 1e-12),
                delta_rt = abs(rt1 - rt2)
              )
    
            if (isTRUE(input$isf_control_int2)) {
              pairs2 <- pairs2 %>%
                dplyr::filter(
                  frag_to_prec >= as.numeric(input$isf_ratio_min2 %||% 0.001),
                  frag_to_prec <= as.numeric(input$isf_ratio_max2 %||% 2.5)
                )
            }
            
            # Add canonical feature IDs to candidate precursor/fragment pairs.
            # These IDs are used for MGF matching.
            pairs2 <- pairs2 %>%
              dplyr::mutate(
                prec_feature = unname(feat_by_pid[as.character(prec_id)]),
                frag_feature = unname(feat_by_pid[as.character(frag_id)])
              )
            
            # OPTIONAL: MS2 confirmation of ISF relationships
            if (isTRUE(input$isf_ms2_check2) && nrow(pairs2) > 0) {
            
              pairs2 <- check_isf_pairs_ms2(
                pairs = pairs2,
                sps = parsed_mgf(),
                id_field = input$isf_mgf_id_field,
                min_rel_pct = as.numeric(input$isf_ms2_rel2 %||% 1),
                mz_tol_da = as.numeric(input$isf_ms2_mz_tol2 %||% 0.01)
              )
            
              if (!any(pairs2$ms2_available)) {
              showNotification(
                "No precursor Feature IDs matched the selected MGF ID field. Check that the Feature ID selected during upload corresponds to the MGF spectrum IDs.",
                type = "warning", duration = 8
              )
            }
              
              n_all <- nrow(pairs2)
              n_ms2 <- sum(pairs2$ms2_available)
              n_supported <- sum(pairs2$ms2_available & pairs2$ms2_match)
              
              showNotification(
                sprintf("MS2 confirmation: %d/%d candidate pairs had precursor MS2; %d were supported.",
                        n_ms2, n_all, n_supported),
                type = "message", duration = 6
              )
                            
              # Keep only candidate edges supported by MS2
              pairs2 <- pairs2 %>%
                dplyr::filter(ms2_available, ms2_match)
            }
            
            if (nrow(pairs2) > 0) {

  # Pairwise directional filtering:
  # higher m/z = precursor; lower m/z = putative in-source fragment
  del_pids <- unique(as.character(pairs2$frag_id))

  ms_state$del_isf <- unique(unname(feat_by_pid[del_pids]))
  ms_state$del_isf <- ms_state$del_isf[!is.na(ms_state$del_isf)]
  ms_state$stats$removed_isf <- length(ms_state$del_isf)

  ms_state$isf_table <- pairs2 %>%
    dplyr::mutate(
      prec_status = dplyr::if_else(
        as.character(prec_id) %in% del_pids, "filtered", "kept"
      ),
      frag_status = "filtered"
    ) %>%
    dplyr::left_join(
      pk %>% dplyr::select(peak_id, prec_rt = rt),
      by = c("prec_id" = "peak_id")
    ) %>%
    dplyr::left_join(
      pk %>% dplyr::select(peak_id, frag_rt = rt),
      by = c("frag_id" = "peak_id")
    ) %>%
    dplyr::select(
      prec_feature, frag_feature, prec_status, frag_status,
      prec_mz, frag_mz, delta_mz,
      dplyr::any_of(c(
        "ms2_match", "ms2_n_spectra", "ms2_match_mz",
        "ms2_error_da", "ms2_rel_int"
      )),
      prec_rt, frag_rt, prec_int, frag_int,
      frag_to_prec, r, delta_rt
    ) %>%
    dplyr::arrange(prec_feature, dplyr::desc(r))

  ms_state$isf_status <- pk %>%
    dplyr::transmute(
      Feature,
      isf_status = dplyr::if_else(
        as.character(peak_id) %in% del_pids,
        "filtered", "kept"
      )
    )

  if (ms_state$stats$removed_isf > 0) {
    ds <- ds[, setdiff(colnames(ds), ms_state$del_isf), drop = FALSE]
    ft <- refresh_ft(ds, ft)
  }

  suppressWarnings(rm(del_pids))
}
          }
        }
        
        suppressWarnings(rm(pk, rt_pairs, pairs2, pkm)); gc()
        
      }
    
      # ==========================
      # E) Mispicked ions collapse
      # ==========================
      if (!is.null(hostess)) hostess$set(75)
      if (isTRUE(input$enable_mis2) && ncol(ds) > 0) {
        pk <- ft %>%
          dplyr::transmute(Feature, mz = as.numeric(mz), rt = as.numeric(rt), intensity = as.numeric(intensity)) %>%
          dplyr::filter(is.finite(mz), is.finite(rt), Feature %in% colnames(ds))
        
        tol_fun <- mz_tol_fun_factory(
          type = input$mis_tol_type2 %||% "ppm",
          mz_tol_da = as.numeric(input$mis_mz_tol2 %||% 0.005),
          ppm = as.numeric(input$mis_ppm2 %||% 10)
        )
        
        edges <- make_mispicked_edges(pk = pk, rt_tol = as.numeric(input$mis_rt2 %||% 0.002), tol_fun = tol_fun)
        edges$r <- NA_real_
        
        if (nrow(edges) > 0) {
          X <- as.matrix(ds)
          idx1 <- match(edges$Feature1, colnames(X))
          idx2 <- match(edges$Feature2, colnames(X))
          edges$r <- cor_for_pairs(X, idx1, idx2)
          rm(X); gc()
          
          edges <- edges %>% dplyr::filter(is.finite(r), r >= as.numeric(input$mis_cor2 %||% 0.80))
        }
        
        res_mis <- collapse_components_keep_most_intense(edges, pk, group_col = "mis_group")
        mis_r <- dplyr::bind_rows(
          edges %>%
            dplyr::transmute(
              Feature = Feature1,
              r_value = r
            ),
        
          edges %>%
            dplyr::transmute(
              Feature = Feature2,
              r_value = r
            )
        
        ) %>%
          dplyr::group_by(Feature) %>%
          dplyr::summarise(
            r = paste(
              formatC(
                r_value,
                format = "f",
                digits = 3
              ),
              collapse = "; "
            ),
            .groups = "drop"
          )
        
        ms_state$mis_table <- res_mis$table %>%
          dplyr::left_join(
            mis_r,
            by = "Feature"
          )
        ms_state$mis_merge_map <- res_mis$merge_map
        
        # Sum mispicked ion intensities into representative ion
        if (!is.null(ms_state$mis_merge_map) && nrow(ms_state$mis_merge_map) > 0) {
          ds <- apply_merge_map_to_matrix(ds, ms_state$mis_merge_map)
        }
        
        # Delete non-representative features after summing
        ms_state$del_mis <- setdiff(colnames(ds), res_mis$keep)
        ms_state$stats$removed_mis <- length(ms_state$del_mis)
        
        if (length(ms_state$del_mis) > 0) {
          ds <- ds[, setdiff(colnames(ds), ms_state$del_mis), drop = FALSE]
          ft <- refresh_ft(ds, ft)
        }
        
        suppressWarnings(rm(edges, res_mis)); gc()
      }

      # ==========================
      # F) Saturated ions (Ringing) collapse
      # ==========================
      if (!is.null(hostess)) hostess$set(85)
      if (isTRUE(input$enable_ring2) && ncol(ds) > 0) {
        pk <- ft %>%
          dplyr::transmute(Feature, mz = as.numeric(mz), rt = as.numeric(rt), intensity = as.numeric(intensity)) %>%
          dplyr::filter(is.finite(mz), is.finite(rt), Feature %in% colnames(ds))
        
        tol_fun_ring <- mz_tol_fun_factory(
          type = input$ring_tol_type2 %||% "da",
          mz_tol_da = as.numeric(input$ring_mz_tol2 %||% 0.95),
          ppm = as.numeric(input$ring_ppm2 %||% 500)
        )
        
        edges <- make_ringing_edges(
          pk = pk,
          rt_tol = as.numeric(input$ring_rt2 %||% 0.05),
          tol_fun = tol_fun_ring,
          min_anchor_int = as.numeric(input$ring_min_anch2 %||% 1e5),
          max_ratio = as.numeric(input$ring_ratio2 %||% 10),
          bidirectional = isTRUE(input$ring_bidirectional2)
        )
        edges$r <- NA_real_
        
        if (nrow(edges) > 0) {
          X <- as.matrix(ds)
          idx1 <- match(edges$Feature1, colnames(X))
          idx2 <- match(edges$Feature2, colnames(X))
          edges$r <- cor_for_pairs(X, idx1, idx2)
          rm(X); gc()
          
          edges <- edges %>% dplyr::filter(is.finite(r), r >= as.numeric(input$ring_cor2 %||% 0.80))
        }
        
        res_ring <- collapse_components_keep_most_intense(edges, pk, group_col = "ring_group")
        
        ring_r <- dplyr::bind_rows(

          edges %>%
            dplyr::transmute(
              Feature = Feature1,
              r_value = r
            ),
        
          edges %>%
            dplyr::transmute(
              Feature = Feature2,
              r_value = r)
          ) %>%
          dplyr::group_by(Feature) %>%
          dplyr::summarise(
            r = paste(
              formatC(
                r_value,
                format = "f",
                digits = 3
              ),
              collapse = "; "
            ),
            .groups = "drop")
        
        ms_state$ring_table <- res_ring$table %>%
          dplyr::left_join(
            ring_r,
            by = "Feature"
          )
        ms_state$del_ring <- setdiff(colnames(ds), res_ring$keep)
        ms_state$stats$removed_ring <- length(ms_state$del_ring)
        
        if (length(ms_state$del_ring) > 0) {
          ds <- ds[, setdiff(colnames(ds), ms_state$del_ring), drop = FALSE]
          ft <- refresh_ft(ds, ft)
        }
        suppressWarnings(rm(edges, res_ring)); gc()
      }
      
      # finalize
      if (!is.null(hostess)) hostess$set(100)
      ms_state$matrix <- ds
      ms_state$applied <- TRUE
      ms_state$show_summary <- TRUE
      ms_state$stats$after <- ncol(ds)
      settings_capture("ms", ms_state$stats)
    
      any_ms_enabled <- isTRUE(input$enable_iso2) ||
      isTRUE(input$enable_add2) ||
      isTRUE(input$enable_nl2) ||
      isTRUE(input$enable_isf2) ||
      isTRUE(input$enable_mis2) ||
      isTRUE(input$enable_ring2)
      
      if (!any_ms_enabled) {
        showNotification("No MS Filters enabled. Step 2 frozen as pass-through.", type="message", duration=4)
      } else if (ms_state$stats$after == 0) {
        showNotification("MS Filters removed all features. Try relaxing parameters.", type="error", duration=5)
      } else {
        showNotification(sprintf("Step 2 frozen: kept %d of %d features.", ms_state$stats$after, ms_state$stats$before), type="message", duration=4)
      }
    }
    
    observeEvent(input$apply_ms, {
  if (!settings_ready(stage = "ms")) return()

  # Validate preferred-ion intensity threshold
  if (isTRUE(input$enable_add2) && isTRUE(input$add_prefer2)) {
    pct <- input$add_prefer_pct2

    if (!is.numeric(pct) ||
        length(pct) != 1L ||
        !is.finite(pct) ||
        pct < 0 ||
        pct > 100) {
      showNotification(
        paste(
          "Preferred ions: enter a maximum intensity decrease",
          "between 0 and 100%."
        ),
        type = "error",
        duration = 6
      )
      return()
    }
  }

  # MS2-supported ISF requires an uploaded MGF
  if (isTRUE(input$enable_isf2) && isTRUE(input$isf_ms2_check2)) {

    sps <- parsed_mgf()

    if (is.null(sps) || length(sps) == 0) {
      showNotification(
        "MS2-supported ISF filtering is enabled. Please upload an MGF file.",
        type = "error",
        duration = 6
      )
      return()
    }

    if (is.null(input$isf_mgf_id_field) ||
        !nzchar(input$isf_mgf_id_field) ||
        !input$isf_mgf_id_field %in% mgf_true_names()) {

      showNotification(
        "Please select a valid MGF Feature ID field.",
        type = "error",
        duration = 6
      )
      return()
    }
  }
      hostess_ms <- Hostess$new()
      
      w <- Waiter$new(
      id = "ms_table_out",
      html = tagList(
        spin_6(), 
        h4("Applying MS Filters...", style="color:#ffffff !important; text-shadow:none !important;"),
        hostess_ms$get_loader(
          preset = "circle", 
          text_color = "white", 
          class = "label-center", stroke_color = "#e74c3c",
          style = "width: 200px; margin: 0 auto;" 
        )
      ),
      color = "rgba(44, 62, 80, 0.8)"
    )
    
    w$show()
    shinyjs::disable("apply_ms")
    
    shinyjs::delay(50, {
      tryCatch({
        run_step2_ms(hostess_ms)
        invalidate_after_ms()
      }, finally = {
        w$hide()
        shinyjs::enable("apply_ms")
      })
    })
    }, ignoreInit = TRUE)
    
    observeEvent(input$reset_ms, {
      ms_state$applied <- FALSE
      ms_state$show_summary <- FALSE
      ms_state$matrix <- NULL
      ms_state$isf_status <- NULL
    
      ms_state$del_iso  <- character(0)
      ms_state$del_add  <- character(0)
      ms_state$del_nl   <- character(0)
      ms_state$del_isf  <- character(0)
      ms_state$del_mis  <- character(0)
      ms_state$del_ring <- character(0)
    
      ms_state$mis_merge_map <- NULL
      ms_state$iso_table  <- NULL
      ms_state$add_table  <- NULL
      ms_state$nl_table   <- NULL
      ms_state$isf_table  <- NULL
      ms_state$mis_table  <- NULL
      ms_state$ring_table <- NULL
    
      shinyjs::reset("adduct_file2")
      shinyjs::reset("nl_file2")
      
      ms_state$stats <- list(
        before = 0L,
        after = 0L,
        removed_iso = 0L,
        removed_add = 0L,
        removed_nl = 0L,
        removed_isf = 0L,
        removed_mis = 0L,
        removed_ring = 0L
      )
    
      invalidate_after_ms()
      showNotification("Step 2 reset: pass-through.", type = "message", duration = 3)
      }, ignoreInit = TRUE)
    
    mat_ms_out <- reactive({
      req(mat_ms_in())
      if (isTRUE(ms_state$applied) && !is.null(ms_state$matrix)) ms_state$matrix else mat_ms_in()
    })
    
    raw_after_ms <- reactive({
    req(raw_after_blank())
    df <- raw_after_blank()
    if (!isTRUE(ms_state$applied)) return(df)
    
    if (!is.null(ms_state$mis_merge_map) && nrow(ms_state$mis_merge_map) > 0) {
    df <- apply_merge_map_to_raw(
      raw_df_fid = df,
      merge_map  = ms_state$mis_merge_map,
      sample_cols = sample_cols0()
    )
    }
    
    del_ms <- unique(c(
      ms_state$del_iso %||% character(0),
      ms_state$del_add %||% character(0),
      ms_state$del_nl  %||% character(0),
      ms_state$del_isf %||% character(0),
      ms_state$del_mis %||% character(0),
      ms_state$del_ring %||% character(0)
    ))
    if (length(del_ms) > 0) {
      df <- df[!df$.FID %in% del_ms, , drop = FALSE]
    }
    df
    })
    
    output$ms_header_in <- renderUI({ req(raw_after_blank()); h3("Input table") })
    output$ms_table_in <- renderDT({
  req(raw_after_blank())
  datatable(
    limit_table_preview(raw_after_blank(), input$limit_table_preview, 50, 50),
    options = list(scrollX = TRUE, pageLength = 5)
  )
})
    
    output$ms_header_out <- renderUI({ req(raw_after_ms()); h3("Output table — after MS Filters") })
    output$ms_table_out <- renderDT({
  req(raw_after_ms())
  datatable(
    limit_table_preview(raw_after_ms(), input$limit_table_preview, 50, 50),
    options = list(scrollX = TRUE, pageLength = 5)
  )
})
    
    # detail tables
    output$iso2_table <- renderDT({
  req(input$show_iso_table2)

  tbl <- ms_state$iso_table
  if (is.null(tbl) || nrow(tbl) == 0)
    return(datatable(data.frame(Note = "No isotope/dimer groups found (or skipped).")))

  tbl <- tbl[, setdiff(names(tbl), "Rep"), drop = FALSE]
  tbl$iso_group <- suppressWarnings(as.integer(tbl$iso_group))

  tbl_show <- limit_table_preview(
    tbl,
    input$limit_table_preview,
    max_rows = 100,
    max_cols = Inf
  )

  i <- match("iso_group", names(tbl_show))

  datatable(
    tbl_show,
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      order = list(list(i, "desc"))
    )
  ) %>%
    DT::formatRound(columns = c("mz"), digits = 4) %>%
    DT::formatRound(columns = c("rt"), digits = 3) %>%
    DT::formatRound(columns = c("intensity"), digits = 1) %>%
    formatStyle(
      "status",
      backgroundColor = styleEqual(
        c("kept", "keep_rep", "filtered"),
        c("#dff0d8", "#dff0d8", "#f2dede")
      )
    )
}, server = FALSE)
    
    output$dl_iso2_table <- downloadHandler(
  filename = function() {
    paste0(tools::file_path_sans_ext(basename(shared$name)), " isotopes-dimers.csv")
  },
  content = function(file) {
    tbl <- ms_state$iso_table
    req(tbl)

    tbl <- tbl[, setdiff(names(tbl), "Rep"), drop = FALSE]
    write.csv(tbl, file, row.names = FALSE)
  }
)

    output$add2_table <- renderDT({
  req(input$show_add_table2)

  tbl <- ms_state$add_table
  if (is.null(tbl) || nrow(tbl) == 0)
    return(datatable(data.frame(Note = "No adduct families found (or skipped).")))

  tbl <- tbl[, setdiff(names(tbl), c("keep_rep", "peak_id")), drop = FALSE]

  tbl <- tbl %>%
    dplyr::rename(
      intensity = int,
      rt = ret
    ) %>%
    dplyr::relocate(
      r,
      .after = status
    )

  tbl_show <- limit_table_preview(
    tbl,
    input$limit_table_preview,
    max_rows = 100,
    max_cols = Inf
  )

  idx_group <- match("group_id", names(tbl_show))
  idx_family <- match("family_id", names(tbl_show))

  datatable(
    tbl_show,
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      order = list(
        list(idx_group, "desc"),
        list(idx_family, "desc")
      )
    )
  ) %>%
    DT::formatRound(columns = intersect(c("mz", "neutral_mass"), names(tbl_show)), digits = 4) %>%
    DT::formatRound(columns = c("intensity"), digits = 1) %>%
    DT::formatRound(columns = c("rt"), digits = 3) %>%
    formatStyle(
      "status",
      backgroundColor = styleEqual(c("kept (no group)","kept (no corr-family)","kept (outside selected NM family)","keep_rep","filtered"),
         c("#dff0d8","#dff0d8","#dff0d8","#dff0d8","#f2dede"))
    )
}, server = FALSE)
    
    output$dl_add2_table <- downloadHandler(
  filename = function() {
    paste0(tools::file_path_sans_ext(basename(shared$name)), " adducts.csv")
  },
  content = function(file) {
    tbl <- ms_state$add_table
    req(tbl)

    tbl <- tbl[, setdiff(names(tbl), c("keep_rep", "peak_id")), drop = FALSE]

    tbl <- tbl %>%
      dplyr::rename(
        intensity = int,
        rt = ret
      ) %>%
      dplyr::relocate(
        r,
        .after = status
      )

    write.csv(tbl, file, row.names = FALSE)
  }
)
    
    output$add2_stats_table <- renderDT({
  req(input$show_add_stats2)

  tbl <- ms_state$add_table

  if (is.null(tbl) || nrow(tbl) == 0) {
    return(datatable(data.frame(Note = "No adduct families found (or skipped).")))
  }

  if (!"adducts" %in% names(tbl)) {
    return(datatable(data.frame(Note = "No adduct annotation column found.")))
  }

  tbl_sub <- tbl[
    !is.na(tbl$adducts) &
      tbl$adducts != "none" &
      nzchar(tbl$adducts),
    ,
    drop = FALSE
  ]

  if (nrow(tbl_sub) == 0) {
    return(datatable(data.frame(Note = "No specific adducts annotated.")))
  }

  add_long <- tbl_sub %>%
    dplyr::select(peak_id, adducts) %>%
    tidyr::separate_rows(adducts, sep = ";\\s*") %>%
    dplyr::mutate(
      adduct_type = trimws(sub("\\s*->.*$", "", adducts))
    ) %>%
    dplyr::filter(
      !is.na(adduct_type),
      nzchar(adduct_type),
      adduct_type != "none"
    ) %>%
    dplyr::distinct(peak_id, adduct_type)

  if (nrow(add_long) == 0) {
    return(datatable(data.frame(Note = "No specific adducts annotated.")))
  }

  add_freq <- add_long %>%
    dplyr::count(adduct_type, name = "Total Count") %>%
    dplyr::arrange(dplyr::desc(`Total Count`)) %>%
    dplyr::rename(`Adduct Type` = adduct_type)

  add_freq_show <- limit_table_preview(
    add_freq,
    input$limit_table_preview,
    max_rows = 100,
    max_cols = Inf
  )

  datatable(
    add_freq_show,
    rownames = FALSE,
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      order = list(list(1, "desc"))
    )
  )

}, server = FALSE)
    
    output$dl_add2_stats_table <- downloadHandler(
  filename = function() {
    paste0(
      tools::file_path_sans_ext(basename(shared$name %||% "dataset")),
      " adduct_stats.csv"
    )
  },

  content = function(file) {

    tbl <- ms_state$add_table
    req(tbl)

    if (!"adducts" %in% names(tbl)) {
      write.csv(
        data.frame(Note = "No adduct annotation column found."),
        file,
        row.names = FALSE
      )
      return()
    }

    tbl_sub <- tbl[
      !is.na(tbl$adducts) &
        tbl$adducts != "none" &
        nzchar(tbl$adducts),
      ,
      drop = FALSE
    ]

    add_long <- tbl_sub %>%
      dplyr::select(peak_id, adducts) %>%
      tidyr::separate_rows(adducts, sep = ";\\s*") %>%
      dplyr::mutate(
        adduct_type = trimws(sub("\\s*->.*$", "", adducts))
      ) %>%
      dplyr::filter(
        !is.na(adduct_type),
        nzchar(adduct_type),
        adduct_type != "none"
      ) %>%
      dplyr::distinct(peak_id, adduct_type)

    add_freq <- add_long %>%
      dplyr::count(adduct_type, name = "Total Count") %>%
      dplyr::arrange(dplyr::desc(`Total Count`)) %>%
      dplyr::rename(`Adduct Type` = adduct_type)

    write.csv(add_freq, file, row.names = FALSE)
  }
)
    
    output$nl2_table <- renderDT({
  req(input$show_nl_table2)

  if (is.null(ms_state$nl_table) || nrow(ms_state$nl_table) == 0) {
    return(datatable(data.frame(Note = "No neutral loss hits (or skipped).")))
  }

  tbl_show <- limit_table_preview(
    ms_state$nl_table,
    input$limit_table_preview,
    max_rows = 100,
    max_cols = Inf
  )

  datatable(
    tbl_show,
    options = list(
      pageLength = 10,
      scrollX = TRUE
    )
  ) %>%
    DT::formatRound(columns = c("prec_mz", "frag_mz", "delta_mz"), digits = 4) %>%
    DT::formatRound(columns = c("prec_int", "frag_int"), digits = 1) %>%
    DT::formatRound(columns = c("prec_rt", "frag_rt", "delta_rt", "r"), digits = 3) %>%
    formatStyle(
      "prec_status",
      backgroundColor = styleEqual(
        c("kept", "filtered"),
        c("#dff0d8", "#f2dede")
      )
    )
}, server = FALSE)
    
    output$dl_nl2_table <- downloadHandler(
  filename = function() {
    paste0(tools::file_path_sans_ext(basename(shared$name)), " neutral loses.csv")
  },
  content = function(file) {
    req(ms_state$nl_table)
    write.csv(ms_state$nl_table, file, row.names = FALSE)
  }
)
    
    output$isf2_table <- renderDT({
  req(input$show_isf_table2)

  if (is.null(ms_state$isf_table) || nrow(ms_state$isf_table) == 0) {
    return(datatable(data.frame(Note = "No fragment pairs/clusters (or skipped).")))
  }

  tbl_show <- limit_table_preview(
  ms_state$isf_table,
  input$limit_table_preview,
  max_rows = 100,
  max_cols = Inf
)

if ("ms2_match_mz" %in% names(tbl_show))
  tbl_show$ms2_match_mz <- round(tbl_show$ms2_match_mz, 4)

if ("ms2_error_da" %in% names(tbl_show))
  tbl_show$ms2_error_da <- round(tbl_show$ms2_error_da, 4)

if ("ms2_rel_int" %in% names(tbl_show))
  tbl_show$ms2_rel_int <- round(tbl_show$ms2_rel_int, 1)

  datatable(
    tbl_show,
    options = list(
      pageLength = 10,
      scrollX = TRUE
    )
  ) %>%
    DT::formatRound(columns = c("prec_mz", "frag_mz", "delta_mz"), digits = 4) %>%
    DT::formatRound(columns = c("prec_int", "frag_int"), digits = 1) %>%
    DT::formatRound(columns = c("prec_rt", "frag_rt", "delta_rt", "frag_to_prec", "r"), digits = 3) %>%
    formatStyle(
      "prec_status",
      backgroundColor = styleEqual(
        c("kept", "filtered"),
        c("#dff0d8", "#f2dede")
      )
    )
}, server = FALSE)
    
    output$dl_isf2_table <- downloadHandler(
  filename = function() {
    paste0(tools::file_path_sans_ext(basename(shared$name)), " in-source fragments.csv")
  },
  content = function(file) {
    req(ms_state$isf_table)
    write.csv(ms_state$isf_table, file, row.names = FALSE)
  }
)
    
    output$mis2_table <- renderDT({
  req(input$show_mis_table2)

  tbl <- ms_state$mis_table
  if (is.null(tbl) || nrow(tbl) == 0)
    return(datatable(data.frame(Note = "No mispicked ions clusters identified.")))

  tbl <- tbl[, setdiff(names(tbl), "Rep"), drop = FALSE]
  tbl$mis_group <- suppressWarnings(as.integer(tbl$mis_group))

  tbl_show <- limit_table_preview(
    tbl,
    input$limit_table_preview,
    max_rows = 100,
    max_cols = Inf
  )

  i <- match("mis_group", names(tbl_show))

  datatable(
    tbl_show,
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      order = list(list(i, "desc"))
    )
  ) %>%
    DT::formatRound(columns = c("mz"), digits = 4) %>%
    DT::formatRound(columns = c("rt"), digits = 3) %>%
    DT::formatRound(columns = c("intensity"), digits = 1) %>%
    formatStyle(
      "status",
      backgroundColor = styleEqual(
        c("kept", "keep_rep", "filtered"),
        c("#dff0d8", "#dff0d8", "#f2dede")
      )
    )
}, server = FALSE)
    
    output$dl_mis2_table <- downloadHandler(
  filename = function() {
    paste0(tools::file_path_sans_ext(basename(shared$name)), " mispicked ions.csv")
  },
  content = function(file) {
    tbl <- ms_state$mis_table
    req(tbl)

    tbl <- tbl[, setdiff(names(tbl), "Rep"), drop = FALSE]
    tbl$mis_group <- suppressWarnings(as.integer(tbl$mis_group))

    write.csv(tbl, file, row.names = FALSE)
  }
)

    output$ring2_table <- renderDT({
  req(input$show_ring_table2)

  tbl <- ms_state$ring_table
  if (is.null(tbl) || nrow(tbl) == 0)
    return(datatable(data.frame(Note = "No saturated (ringing) ions identified.")))

  tbl <- tbl[, setdiff(names(tbl), "Rep"), drop = FALSE]
  tbl$ring_group <- suppressWarnings(as.integer(tbl$ring_group))

  tbl_show <- limit_table_preview(
    tbl,
    input$limit_table_preview,
    max_rows = 100,
    max_cols = Inf
  )

  i <- match("ring_group", names(tbl_show))

  datatable(
    tbl_show,
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      order = list(list(i, "desc"))
    )
  ) %>%
    DT::formatRound(columns = c("mz"), digits = 4) %>%
    DT::formatRound(columns = c("rt"), digits = 3) %>%
    DT::formatRound(columns = c("intensity"), digits = 1) %>%
    formatStyle(
      "status",
      backgroundColor = styleEqual(
        c("kept", "keep_rep", "filtered"),
        c("#dff0d8", "#dff0d8", "#f2dede")
      )
    )
}, server = FALSE)
    
    output$dl_ring2_table <- downloadHandler(
  filename = function() {
    paste0(tools::file_path_sans_ext(basename(shared$name)), " saturated ions.csv")
  },
  content = function(file) {
    tbl <- ms_state$ring_table
    req(tbl)

    tbl <- tbl[, setdiff(names(tbl), "Rep"), drop = FALSE]
    tbl$ring_group <- suppressWarnings(as.integer(tbl$ring_group))

    write.csv(tbl, file, row.names = FALSE)
  }
)
    
    output$ms_filter_summary <- renderUI({
      req(ms_state$applied)
      req(isTRUE(ms_state$show_summary))
    
      before <- ms_state$stats$before %||% 0L
      after  <- ms_state$stats$after  %||% before
    
      removed_iso <- ms_state$stats$removed_iso %||% 0L
      removed_add <- ms_state$stats$removed_add %||% 0L 
      removed_nl  <- ms_state$stats$removed_nl  %||% 0L
      removed_isf <- ms_state$stats$removed_isf %||% 0L
      removed_mis  <- ms_state$stats$removed_mis  %||% 0L
      removed_ring <- ms_state$stats$removed_ring %||% 0L
      removed_total <- before - after
    
      summary_table_ui(
        "Filtering results — Step 2 (MS Filters)",
        tibble::tibble(
          Metric = c(
            "Features before",
            "Removed by Isotopes/Dimer",
            "Removed by Adduct families",
            "Removed by Neutral losses",
            "Removed by Fragments",
            "Removed by Mispicked Ions",
            "Removed by Saturated Ions",
            "Total removed",
            "Features after"
          ),
          Value = c(before, removed_iso, removed_add, removed_nl, removed_isf, removed_mis, removed_ring, removed_total, after)
        )
      )
    })

  # --------------------------
  # QC Labels
  # --------------------------
  output$qc_label_upload_warning <- renderUI({
  src <- input$qc_label_source %||% "inherit"

  need_file <- FALSE

  if (identical(src, "from_custom") && is.null(settings_file("qc_meta_csv"))) {
    need_file <- TRUE
  }

  if (identical(src, "from_metadata") && is.null(settings_file("qc_metadata_csv"))) {
    need_file <- TRUE
  }

  if (!need_file) return(NULL)

  div(class="alert alert-warning text-center", 
            style="font-size: 18px; font-weight: bold; margin-top: 15px;", 
            icon("exclamation-triangle"), " Please upload a CSV file.")
})
    
  qc_custom_labels <- reactive({
  req(settings_file("qc_meta_csv"), sample_names())

  ext <- tools::file_ext(settings_file("qc_meta_csv")$name)
  shiny::validate(need(ext == "csv", "Upload a .csv for QC labels (one column, no header)."))

  vec <- vroom::vroom(settings_file("qc_meta_csv")$datapath, col_names = FALSE, delim = ",") |> pull(1)

  shiny::validate(
    need(
      length(vec) == length(sample_names()),
      sprintf("QC label count (%d) must match #samples (%d).", length(vec), length(sample_names()))
    )
  )

  as.character(vec)
})

manual_labels_qc <- reactiveVal(NULL)

observeEvent(sample_names(), {
  req(sample_names())

  auto_labs <- labels_from_sample_names(
    sample_names(),
    token_sep = input$qc_token_sep %||% "_",
    token_index = input$qc_label_index %||% 2,
    show_notification = identical(input$tabs, "qc")
  )

  manual_labels_qc(
    make_label_table(sample_names(), auto_labs)
  )
}, ignoreInit = FALSE)

observeEvent(input$apply_auto_labels_qc, {
  req(sample_names())

  auto_labs <- labels_from_sample_names(
    sample_names(),
    token_sep = input$qc_token_sep %||% "_",
    token_index = input$qc_label_index %||% 2,
    show_notification = identical(input$tabs, "qc")
  )

  manual_labels_qc(
    make_label_table(sample_names(), auto_labs)
  )

  showNotification(
    "Editable QC label table was filled from current token labels.",
    type = "message",
    duration = 3
  )
}, ignoreInit = TRUE)

observeEvent(input$qc_labels_table_cell_edit, {
  info <- input$qc_labels_table_cell_edit

  tbl <- manual_labels_qc()
  req(tbl)

  row_i <- as.integer(info$row)

  shiny::validate(
    need(row_i >= 1 && row_i <= nrow(tbl), "Edited row is outside QC label table.")
  )

  tbl$Label[row_i] <- trimws(as.character(info$value))

  manual_labels_qc(tbl)

  showNotification(
    paste0("QC label updated: ", tbl$Sample[row_i], " -> ", tbl$Label[row_i]),
    type = "message",
    duration = 2
  )
}, ignoreInit = TRUE)

qc_metadata_raw <- reactive({
  req(settings_file("qc_metadata_csv"))
  read_metadata_csv(settings_file("qc_metadata_csv"), context = "QC metadata labels")
})


output$qc_metadata_sample_col_ui <- renderUI({
  req(qc_metadata_raw())

  cols <- names(qc_metadata_raw())

  selectInput(
    "qc_metadata_sample_col",
    "Metadata sample-name column:",
    choices = cols,
    selected = guess_metadata_sample_col(cols)
  )
})


output$qc_metadata_label_col_ui <- renderUI({
  req(qc_metadata_raw())

  cols <- names(qc_metadata_raw())
  sample_col <- input$qc_metadata_sample_col %||% guess_metadata_sample_col(cols)
  choices <- setdiff(cols, sample_col)

  shiny::validate(
    need(length(choices) > 0, "Metadata file has no column available for labels.")
  )

  selectizeInput(
    "qc_metadata_label_col",
    "Metadata column to use as Label:",
    choices = choices,
    selected = guess_metadata_label_col(cols, sample_col),
    multiple = FALSE
  )
})


qc_metadata_labels <- reactive({
  req(
    settings_file("qc_metadata_csv"),
    input$qc_metadata_sample_col,
    input$qc_metadata_label_col,
    sample_names()
  )

  metadata_labels_by_sample(
    upload = settings_file("qc_metadata_csv"),
    sample_names = sample_names(),
    sample_col = input$qc_metadata_sample_col,
    label_col = input$qc_metadata_label_col,
    clean_enabled = isTRUE(input$qc_clean_metadata_names),
    remove_suffixes = input$qc_metadata_remove_suffixes %||% character(0),
    context = "QC metadata labels"
  )
})

qc_label_vector <- reactive({
  req(sample_names())

  src <- input$qc_label_source %||% "inherit"

  if (identical(src, "inherit")) {

    req(label_vector_blank())
    label_vector_blank()

  } else if (identical(src, "from_custom")) {

    qc_custom_labels()

  } else if (identical(src, "from_metadata")) {

    qc_metadata_labels()

  } else if (identical(src, "manual")) {

    tbl <- manual_labels_qc()
    req(tbl)

    shiny::validate(
      need(nrow(tbl) == length(sample_names()),
           "Manual QC label table must match the number of samples."),
      need(!any(is.na(tbl$Label) | tbl$Label == ""),
           "All QC samples must have labels.")
    )

    as.character(tbl$Label)

  } else {

    labels_from_sample_names(
      sample_names(),
      token_sep = input$qc_token_sep %||% "_",
      token_index = input$qc_label_index %||% 2
    )
  }
})

output$qc_labels_table <- renderDT({
  req(sample_names(), qc_label_vector())

  src <- input$qc_label_source %||% "inherit"

  tbl <- if (identical(src, "manual")) {
    manual_labels_qc()
  } else {
    make_label_table(sample_names(), qc_label_vector())
  }

  req(tbl)

  datatable(
    tbl,
    editable = if (identical(src, "manual")) {
      list(
        target = "cell",
        disable = list(columns = c(0)) # do not edit Sample column
      )
    } else {
      FALSE
    },
    options = list(
      pageLength = 5,
      scrollX = TRUE,
  ordering = FALSE,
  searching = FALSE
    ),
    rownames = FALSE
  )
}, server = FALSE)

  # --------------------------
  # STEP 3 state: QC Filters
  # --------------------------
  qc_state <- reactiveValues(
    applied = FALSE,
    show_summary = FALSE,
    kept = NULL,
    stats = list(before = 0L, after_final = 0L, 
                 removed_zeros = 0L, removed_mean = 0L, removed_rsd = 0L, removed_dratio = 0L, removed_min = 0L, removed_total = 0L)
  )

  ds_qc_in <- reactive({
    req(mat_ms_out(), qc_label_vector())
    tibble(Label = qc_label_vector()) %>% bind_cols(as_tibble(mat_ms_out()))
  })

  output$value_groups_ui <- renderUI({
    req(ds_qc_in())
    labs <- sort(unique(ds_qc_in()$Label))
    selectizeInput(
      "value_groups",
      "Group(s) to evaluate:",
      choices = labs,
      multiple = TRUE,
      selected = intersect(
        isolate(input$value_groups) %||% character(0),
        labs
      ),
      options = list(
        placeholder = "Empty = all groups"
      )
    )
  })

    output$dratio_qc_group_ui <- renderUI({
    req(ds_qc_in())

    labs <- sort(unique(as.character(ds_qc_in()$Label)))
    labs <- labs[!is.na(labs) & nzchar(labs)]

    selected <- isolate(input$dratio_qc_group)

    if (length(selected) != 1L ||
        is.na(selected) ||
        !selected %in% labs) {
      selected <- ""
    }

    selectizeInput(
      "dratio_qc_group",
      "QC group for D-ratio (required):",
      choices = c(
        "Choose a QC group..." = "",
        stats::setNames(labs, labs)
      ),
      selected = selected,
      multiple = FALSE,
      options = list(
        placeholder = "Choose a QC group..."
      )
    )
  })
  
  qc_plot_visible <- reactiveVal(FALSE)

  observeEvent(input$plot_values_qc, {
    qc_plot_visible(TRUE)
  }, ignoreInit = TRUE)

  observeEvent(
    list(input$reset_qc, input$clear_shared),
    {
      qc_plot_visible(FALSE)
    },
    ignoreInit = TRUE,
    priority = 100
  )
    
  qc_plot_data <- eventReactive(input$plot_values_qc, {
    req(ds_qc_in())
    ds <- ds_qc_in()
    feats <- numeric_feature_names(ds)
    shiny::validate(need(length(feats) > 0, "No numeric features to plot."))

    filters <- input$value_filters %||% character(0)
    shiny::validate(need(length(filters) > 0, "Select at least one QC value filter to plot."))

    mode <- input$value_mode %||% "group_any"
    labs_sel <- if (!is.null(input$value_groups) && length(input$value_groups) > 0) input$value_groups else unique(ds$Label)
    res_list <- list()

    if ("dratio" %in% filters) {
      problem <- dratio_problem(
        ds,
        input$value_groups,
        input$dratio_qc_group,
        input$dratio_cutoff
      )

      shiny::validate(need(
        is.null(problem),
        if (is.null(problem)) "" else problem
      ))

      res_list[["dratio"]] <- list(
        metric = "dratio",
        mode = mode,
        data = dratio_values(
          ds = ds,
          feats = feats,
          mode = mode,
          value_groups = input$value_groups,
          qc_group = input$dratio_qc_group
        )
      )
    }
    
    if ("zeros" %in% filters) {
      zm <- input$zero_metric %||% "count"
      if (mode %in% c("group_any","group_every")) {
        st <- ds %>%
          group_by(Label) %>%
          summarise(across(all_of(feats),
                           ~ if (zm == "percent") mean(.x == 0, na.rm = TRUE) * 100 else sum(.x == 0, na.rm = TRUE)),
                    .groups="drop") %>%
          filter(Label %in% labs_sel)
        long <- st %>% pivot_longer(-Label, names_to="Feature", values_to="value")
      } else {
        ds_sub <- ds %>% filter(Label %in% labs_sel)
        vec <- vapply(ds_sub[feats], function(x) if (zm=="percent") mean(x==0, na.rm=TRUE)*100 else sum(x==0, na.rm=TRUE), numeric(1))
        long <- tibble(Label = "Pooled", Feature = names(vec), value = as.numeric(vec))
      }
      res_list[["zeros"]] <- list(metric="zeros", mode=mode, zero_metric=zm, data=long)
    }

    if ("mean" %in% filters) {
      if (mode %in% c("group_any","group_every")) {
        st <- ds %>% group_by(Label) %>% summarise(across(all_of(feats), ~ mean(.x, na.rm=TRUE)), .groups="drop") %>% filter(Label %in% labs_sel)
        long <- st %>% pivot_longer(-Label, names_to="Feature", values_to="value")
      } else {
        ds_sub <- ds %>% filter(Label %in% labs_sel)
        vec <- vapply(ds_sub[feats], function(x) mean(x, na.rm=TRUE), numeric(1))
        long <- tibble(Label="Pooled", Feature=names(vec), value=as.numeric(vec))
      }
      res_list[["mean"]] <- list(metric="mean", mode=mode, data=long)
    }

    if ("min" %in% filters) {
      if (mode %in% c("group_any","group_every")) {
        st <- ds %>% group_by(Label) %>% summarise(across(all_of(feats), ~ suppressWarnings(min(.x, na.rm=TRUE))), .groups="drop") %>% filter(Label %in% labs_sel)
        long <- st %>% pivot_longer(-Label, names_to="Feature", values_to="value")
      } else {
        ds_sub <- ds %>% filter(Label %in% labs_sel)
        vec <- vapply(ds_sub[feats], function(x) suppressWarnings(min(x, na.rm=TRUE)), numeric(1))
        long <- tibble(Label="Pooled", Feature=names(vec), value=as.numeric(vec))
      }
      res_list[["min"]] <- list(metric="min", mode=mode, data=long)
    }

    if ("rsd" %in% filters) {
      if (mode %in% c("group_any","group_every")) {
        st <- ds %>% group_by(Label) %>% summarise(across(all_of(feats), ~ calc_rsd(.x)), .groups="drop") %>% filter(Label %in% labs_sel)
        long <- st %>% pivot_longer(-Label, names_to="Feature", values_to="value")
      } else {
        ds_sub <- ds %>% filter(Label %in% labs_sel)
        vec <- vapply(ds_sub[feats], function(x) calc_rsd(x), numeric(1))
        long <- tibble(Label="Pooled", Feature=names(vec), value=as.numeric(vec))
      }
      res_list[["rsd"]] <- list(metric="rsd", mode=mode, data=long)
    }
    res_list[intersect(c("zeros", "mean", "rsd", "dratio", "min"), names(res_list))]
  }, ignoreInit = FALSE, ignoreNULL = TRUE)

  output$qcPlotReady <- reactive({
  if (!isTRUE(qc_plot_visible())) return(FALSE)
  !is.null(qc_plot_data())
})
  outputOptions(output, "qcPlotReady", suspendWhenHidden = FALSE)

  output$qc_value_plot <- renderPlotly({
    req(isTRUE(qc_plot_visible()))
    md_list <- qc_plot_data()
    
    shiny::validate(
      need(!is.null(md_list) && length(md_list) > 0, 
           "Please select at least one QC filter (Zeros, Mean, RSD, D-ratio, or Min) in the sidebar and click 'Plot values distribution'.")
    )

    plots_list <- list()
    
    for (metric_name in names(md_list)) {
      md <- md_list[[metric_name]]
      df_all <- md$data
      if (!nrow(df_all)) next
      
      df <- df_all[is.finite(df_all$value), , drop = FALSE]
      
      # Preserve existing behavior for other metrics.
      if (!nrow(df) && !md$metric %in% c("rsd", "dratio")) next

      mode <- md$mode
      mode_txt <- switch(mode, 
                         group_any = "Groupwise (ANY)", 
                         group_every = "Groupwise (EVERY)", 
                         pooled = "POOLED", 
                         "Unknown")

      # 1. Define specific cutoffs
      if (md$metric == "zeros") {
        xlab_txt <- if (identical(md$zero_metric, "percent")) "Zero values (%)" else "Zero values (count)"
        cutoff <- input$zero_cutoff %||% 0
      } else if (md$metric == "mean") {
        xlab_txt <- "Mean intensity (log10)"
        cutoff <- input$mean_cutoff %||% 5000
      } else if (md$metric == "min") {
        xlab_txt <- "Minimum intensity (log10)"
        cutoff <- input$min_cutoff %||% 1000
      } else if (md$metric == "dratio") {
        xlab_txt <- "D-ratio (%)"
        cutoff <- input$dratio_cutoff %||% 50
      } else {
        xlab_txt <- "RSD (%)"
        cutoff <- input$rsd_cutoff %||% 30
      }

      # 2. EXACT MATH MATCHING
      eval_df <- if (md$metric %in% c("rsd", "dratio")) df_all else df

      feat_eval <- eval_df %>%
        dplyr::group_by(Feature) %>%
        dplyr::summarise(
          pass = {
            if (md$metric %in% c("rsd", "dratio")) {
              passes <- is.finite(value) & (value <= cutoff)
            } else if (md$metric == "zeros") {
              passes <- value < cutoff
            } else {
              passes <- value >= cutoff
            }
      
            if (mode == "group_every") {
              all(passes, na.rm = TRUE)
            } else {
              any(passes, na.rm = TRUE)
            }
          },
          .groups = "drop"
        )
      
      total_feats <- nrow(feat_eval)
      removed_feats <- sum(!feat_eval$pass, na.rm = TRUE)
      perc_filt <- round((removed_feats / total_feats) * 100, 1)

      # 3. DOUBLE SAFETY: Put the xlab_txt (metric type) directly into the header
      # If all RSD values are undefined, retain an empty histogram
      # with a header reporting that all features fail.
      if (!nrow(df)) {
        df <- df_all[1, , drop = FALSE]
        df$value <- NA_real_
      }
      metric_title <- if (md$metric == "dratio") {"D-Ratio"
      } else {toupper(md$metric)
      }

      df$plot_header <- paste0(
        metric_title, " [", xlab_txt, "] - ", mode_txt,
        " | Filtered: ", removed_feats, " of ", total_feats,
        " (", perc_filt, "%)"
      )

      if (mode %in% c("group_any", "group_every")) {
        gg <- ggplot(df, aes(x = value, fill = Label)) +
          geom_histogram(alpha = 0.8, position = "dodge", color = "black", bins = 50, boundary = 0) +
          scale_fill_hue(h = c(180, 300))
      } else {
        gg <- ggplot(df, aes(x = value)) +
          geom_histogram(alpha = 0.8, color = "black", fill = "springgreen3", bins = 50, boundary = 0)
      }

      gg <- gg +
        geom_vline(xintercept = cutoff, color = "red", linetype = "dashed", linewidth = 1) +
        facet_wrap(~ plot_header) + 
        theme_minimal() +
        theme(strip.text = element_text(size = 12, face = "bold", color = "#2c3e50"),
              strip.background = element_rect(fill = "#ecf0f1", color = NA)) +
        labs(x = NULL, y = NULL) # Native ggplot axis

      if (md$metric %in% c("mean", "min")) {
        gg <- gg + scale_x_continuous(trans = log10_plus_one_trans(), breaks = function(limits) {
                                                                                      max_val <- max(limits, na.rm = TRUE)
                                                                                      if (!is.finite(max_val) || max_val <= 0) return(0)
                                                                                      c(0, 10^seq(1, ceiling(log10(max_val))))
                                                                                    })
      }
      
      # 4. FORCE PLOTLY AXES: Tell Plotly not to drop the labels
      p <- ggplotly(gg) %>% 
        layout(
          xaxis = list(title = NULL),
          yaxis = list(title = "Count")
        )
      
      plots_list[[length(plots_list) + 1]] <- p
    }

    # 5. Assemble Subplots
    if (length(plots_list) == 0) {
      # Catch the empty list before Plotly crashes
      shiny::validate(
        need(FALSE, "Not enough valid data points to generate the plot (e.g., groups may have too few samples to calculate RSD).")
      )
    } else if (length(plots_list) == 1) {
      plots_list[[1]]
    } else {
      subplot(plots_list, nrows = length(plots_list), shareX = FALSE, shareY = FALSE, titleX = TRUE, titleY = TRUE, margin = 0.06) %>% 
        layout(showlegend = T)
    }
  })

  run_step3_qc <- function() {
    req(ds_qc_in())
    ds <- ds_qc_in()
    feats <- numeric_feature_names(ds)

    # Validate D-ratio settings before changing results
    if ("dratio" %in% (input$value_filters %||% character(0))) {
      problem <- dratio_problem(
        ds,
        input$value_groups,
        input$dratio_qc_group,
        input$dratio_cutoff
      )

      if (!is.null(problem)) {
        showNotification(
          problem,
          type = "error",
          duration = 6
        )
        return(invisible(FALSE))
      }
    }
    
    qc_state$stats$before <- length(feats)

    if (!length(input$value_filters %||% character(0))) {
      keep <- feats
      qc_state$stats$removed_zeros <- 0L
      qc_state$stats$removed_mean  <- 0L
      qc_state$stats$removed_rsd   <- 0L
      qc_state$stats$removed_dratio <- 0L
      qc_state$stats$removed_min   <- 0L
      qc_state$stats$after_final   <- length(keep)
      qc_state$stats$removed_total <- qc_state$stats$before - qc_state$stats$after_final
    } else {
      res <- run_qc_value_filters(
        ds_with_label = ds,
        feats_base = feats,
        filters = input$value_filters,
        mode = input$value_mode,
        value_groups = input$value_groups %||% character(0),
        zero_metric = input$zero_metric %||% "count",
        zero_cutoff = input$zero_cutoff,
        mean_cutoff = input$mean_cutoff,
        rsd_cutoff  = input$rsd_cutoff,
        min_cutoff = input$min_cutoff,
        dratio_qc_group = input$dratio_qc_group,
        dratio_cutoff = input$dratio_cutoff
      )
      keep <- res$keep
      qc_state$stats$removed_zeros <- res$stats$removed_zeros
      qc_state$stats$removed_mean  <- res$stats$removed_mean
      qc_state$stats$removed_rsd   <- res$stats$removed_rsd
      qc_state$stats$removed_dratio <- res$stats$removed_dratio
      qc_state$stats$removed_min   <- res$stats$removed_min
      qc_state$stats$after_final   <- res$stats$after_final
      qc_state$stats$removed_total <- res$stats$removed_total
    }

    qc_state$applied <- TRUE
    qc_state$show_summary <- TRUE
    qc_state$kept <- keep
    settings_capture("qc", qc_state$stats)

    if (length(input$value_filters %||% character(0)) == 0) {
      showNotification("No QC Filters selected. Step 3 frozen as pass-through.", type="message", duration=4)
    } else if (qc_state$stats$after_final == 0) {
      showNotification("QC Filters removed all features. Try relaxing cutoffs.", type="error", duration=5)
    } else {
      showNotification(sprintf("Step 3 frozen: kept %d of %d features.", qc_state$stats$after_final, qc_state$stats$before), type="message", duration=4)
    }
  invisible(TRUE)}

  observeEvent(input$apply_qc, {
    if (!settings_ready(stage = "qc")) return()
    w <- Waiter$new(
      id = "qc_table_out", 
      html = tagList(spin_6(), h4("Applying QC Filters...", style="color:#ffffff !important; text-shadow:none !important;")),
      color = "rgba(44, 62, 80, 0.8)"
    )
    w$show()
    
    shinyjs::disable("apply_qc")
    
        shinyjs::delay(50, {
      tryCatch(
        {
          if (isTRUE(run_step3_qc())) {
            invalidate_after_qc()
          }
        },
        error = function(e) {
          showNotification(
            conditionMessage(e),
            type = "error",
            duration = 8
          )
        },
        finally = {
          w$hide()
          shinyjs::enable("apply_qc")
        }
      )
    })
  }, ignoreInit = TRUE)

  observeEvent(input$reset_qc, {
    qc_state$applied <- FALSE
    qc_state$show_summary <- FALSE
    qc_state$kept <- NULL
    qc_state$stats <- list(before = 0L, after_final = 0L, 
                           removed_zeros = 0L, removed_mean = 0L, removed_rsd = 0L, removed_dratio = 0L, removed_min = 0L, removed_total = 0L)
    
    # Clear QC labels uploads
  shinyjs::reset("qc_meta_csv")
  shinyjs::reset("qc_metadata_csv")
  shinyjs::reset("qc_metadata_sample_col")
  shinyjs::reset("qc_metadata_label_col")
  shinyjs::reset("qc_metadata_remove_suffixes")

  updateRadioButtons(session, "qc_label_source", selected = "inherit")
  updatePrettyCheckbox(session, "qc_clean_metadata_names", value = FALSE)
  updateSelectizeInput(session, "dratio_qc_group", selected = "")
  updateNumericInput(session, "dratio_cutoff", value = 50)
  shinyWidgets::updateCheckboxGroupButtons(
      session, "value_filters", selected = setdiff(input$value_filters %||% character(0), "dratio"))
    
  invalidate_after_qc()
    showNotification("Step 3 reset: pass-through.", type = "message", duration = 3)
  }, ignoreInit = TRUE)

  mat_qc_out <- reactive({
    req(mat_ms_out())
    if (isTRUE(qc_state$applied) && !is.null(qc_state$kept)) {
      ds <- as.data.frame(mat_ms_out())
      ds[, intersect(colnames(ds), qc_state$kept), drop = FALSE]
    } else {
      mat_ms_out()
    }
  })

  raw_after_qc <- reactive({
    req(raw_after_ms())
    df <- raw_after_ms()
    if (!isTRUE(qc_state$applied) || is.null(qc_state$kept)) return(df)
    
    df[df$.FID %in% qc_state$kept, , drop = FALSE]
  })
  
  output$qc_header_in <- renderUI({ req(raw_after_ms()); h3("Input table") })
  output$qc_table_in <- renderDT({
  req(raw_after_ms())
  datatable(
    limit_table_preview(raw_after_ms(), input$limit_table_preview, 50, 50),
    options = list(scrollX = TRUE, pageLength = 5)
  )
})

  output$qc_header_out <- renderUI({ req(raw_after_qc()); h3("Output table — after QC Filters") })
  output$qc_table_out <- renderDT({
  req(raw_after_qc())
  datatable(
    limit_table_preview(raw_after_qc(), input$limit_table_preview, 50, 50),
    options = list(scrollX = TRUE, pageLength = 5)
  )
})

  output$qc_filter_summary <- renderUI({
    req(qc_state$applied)
    req(isTRUE(qc_state$show_summary))

    before        <- qc_state$stats$before        %||% 0L
    after_final   <- qc_state$stats$after_final   %||% before
    removed_zeros <- qc_state$stats$removed_zeros %||% 0L
    removed_mean  <- qc_state$stats$removed_mean  %||% 0L
    removed_rsd   <- qc_state$stats$removed_rsd   %||% 0L
    removed_dratio <- qc_state$stats$removed_dratio %||% 0L
    removed_min   <- qc_state$stats$removed_min   %||% 0L
    removed_total <- qc_state$stats$removed_total %||% (before - after_final)

    tagList(
    summary_table_ui(
      "Filtering results — Step 3 (QC Filters)",
      tibble::tibble(
        Metric = c(
          "Features before",
          "Removed by Zeros",
          "Removed by Mean",
          "Removed by RSD",
          "Removed by D-ratio",
          "Removed by Min",
          "Total removed",
          "Features after"
        ),
        Value  = c(before, removed_zeros, removed_mean, removed_rsd, removed_dratio, removed_min, removed_total, after_final)
      )
    ),
    div(style = "margin-top: -10px; margin-bottom: 15px; margin-left: 5px; font-size: 13px; color: white; font-style: italic;",
          "Note: a feature may be counted in multiple filter categories.")
    )
  })

  # --------------------------
  # STEP 4: Peak Filters
  # --------------------------
  peak_state <- reactiveValues(
  applied = FALSE,
  show_summary = FALSE,
  kept = NULL,
  target_matches = NULL,
  stats = list(
    before = 0L,
    after = 0L,
    removed_mz = 0L,
    removed_rt = 0L,
    removed_rmd = 0L,
    removed_amd = 0L,
    removed_target = 0L,
    matched_target = 0L,
    target_action = "remove",
    removed_total = 0L
  )
)
  
  target_peak_cleared <- reactiveVal(FALSE)
  target_peak_csv_cache <- reactiveVal(empty_peak_targets())

  # Align raw table to current pipeline input (blank + MS deletions + QC kept)
  peak_table_in_raw <- reactive({
    req(raw_zeroed(), sample_cols0())

    blank_keep <- if (isTRUE(blank_state$applied)) blank_state$kept else NULL

    del_ms <- character(0)
    if (isTRUE(ms_state$applied)) {
      del_ms <- unique(c(
        ms_state$del_iso %||% character(0),
        ms_state$del_add %||% character(0),
        ms_state$del_nl  %||% character(0),
        ms_state$del_isf %||% character(0),
        ms_state$del_mis  %||% character(0),
        ms_state$del_ring %||% character(0)
      ))
    }
    final_keep <- if (isTRUE(qc_state$applied)) qc_state$kept else NULL

    build_final_feature_table(
    raw_df_fid  = raw_zeroed(),
    sample_cols = sample_cols0(),
    blank_keep = blank_keep,
    merge_map   = ms_state$mis_merge_map,
    del_ms     = del_ms,
    final_keep = final_keep
    )
  })

  output$peak_header_in <- renderUI({ req(peak_table_in_raw()); h3("Input table") })
  output$peak_table_in <- renderDT({
  req(peak_table_in_raw())
  datatable(
    limit_table_preview(peak_table_in_raw(), input$limit_table_preview, 50, 50),
    options = list(scrollX = TRUE, pageLength = 5)
  )
})

  peak_plot_data <- eventReactive(input$plot_peak, {
    req(peak_table_in_raw(), input$mz_col0, input$rt_col0)
    sel <- input$peak_filters %||% character(0)
    shiny::validate(need(length(sel) > 0, "Select at least one metric to plot (m/z, rt, RMD, AMD)."))
    
    df <- as.data.frame(peak_table_in_raw(), check.names = FALSE)
    
    shiny::validate(
      need(input$mz_col0 %in% names(df), "m/z column (from Upload tab) not found in aligned peak table."),
      need(input$rt_col0 %in% names(df), "rt column (from Upload tab) not found in aligned peak table.")
    )
    
    mz_vals <- suppressWarnings(as.numeric(df[[input$mz_col0]]))
    rt_vals <- suppressWarnings(as.numeric(df[[input$rt_col0]]))
    rmd_vals <- calculate_RMD(mz_vals)
    amd_vals <- calculate_AMD(mz_vals, absolute = FALSE)

    dd <- tibble::tibble(mz = mz_vals, RT = rt_vals, RMD = rmd_vals, AMD = amd_vals)
    dd <- dd[is.finite(dd$mz) & is.finite(dd$RT), , drop = FALSE]
    req(nrow(dd) > 0)

    # Return the raw plotting data and current selection
     list(data = dd, sel = sel)
  }, ignoreInit = TRUE)

  output$peakPlotReady <- reactive({ !is.null(peak_plot_data()) })
  outputOptions(output, "peakPlotReady", suspendWhenHidden = FALSE)

  output$peak_plot <- renderPlotly({
    res <- peak_plot_data()
    dd <- res$data
    sel <- res$sel
    plots <- list()

    total_feats <- nrow(dd)

    # Helper function to create a consistent, highly visible annotation box
    make_annot <- function(text) {
      list(
        x = 0.98, y = 0.98, # Near top right corner
        text = text,
        showarrow = FALSE, 
        xref = 'paper', yref = 'paper',
        xanchor = 'right', yanchor = 'top',
        font = list(color = "#e74c3c", size = 14),
        bgcolor = "rgba(255,255,255,0.85)", 
        bordercolor = "#e74c3c", 
        borderpad = 5
      )
    }

    # 1. m/z vs RT Scatter (Combined plot)
    if (any(c("mz","rt") %in% sel)) {
      p_mzrt <- ggplot(dd, aes(x = RT, y = mz)) +
        geom_point(alpha = 0.7, size = 3, color = "black", shape = 21, fill = "lightblue") +
        theme_minimal() +
        labs(x = "RT (min)", y = "m/z", title = "m/z vs RT")
      
      fail_mz <- rep(FALSE, total_feats)
      fail_rt <- rep(FALSE, total_feats)

      if ("rt" %in% sel) {
        if (isTRUE(input$rt_min_enable)) {
          rtmin <- input$peak_rt_min %||% 1
          p_mzrt <- p_mzrt + geom_vline(xintercept = rtmin, color = "red", linetype = "dashed", linewidth = 1)
          fail_rt <- fail_rt | (dd$RT < rtmin)
        }
        if (isTRUE(input$rt_max_enable)) {
          rtmax <- input$peak_rt_max %||% 30
          p_mzrt <- p_mzrt + geom_vline(xintercept = rtmax, color = "red", linetype = "dashed", linewidth = 1)
          fail_rt <- fail_rt | (dd$RT > rtmax)
        }
      }
      if ("mz" %in% sel) {
        if (isTRUE(input$mz_min_enable)) {
          mzmin <- input$peak_mz_min %||% 200
          p_mzrt <- p_mzrt + geom_hline(yintercept = mzmin, color = "red", linetype = "dashed", linewidth = 1)
          fail_mz <- fail_mz | (dd$mz < mzmin)
        }
        if (isTRUE(input$mz_max_enable)) {
          mzmax <- input$peak_mz_max %||% 1500
          p_mzrt <- p_mzrt + geom_hline(yintercept = mzmax, color = "red", linetype = "dashed", linewidth = 1)
          fail_mz <- fail_mz | (dd$mz > mzmax)
        }
      }
      
      # Calculate removed counts for the annotation
      rem_mz <- sum(fail_mz, na.rm = TRUE)
      rem_rt <- sum(fail_rt, na.rm = TRUE)
      rem_both <- sum(fail_mz | fail_rt, na.rm = TRUE)
      
      annot_text <- ""
      if ("mz" %in% sel && "rt" %in% sel) {
        annot_text <- paste0("<b>Filtered m/z: ", rem_mz, "<br>Filtered rt: ", rem_rt, "<br>Total Filtered: ", rem_both, "</b>")
      } else if ("mz" %in% sel) {
        annot_text <- paste0("<b>Filtered m/z: ", rem_mz, "</b>")
      } else {
        annot_text <- paste0("<b>Filtered rt: ", rem_rt, "</b>")
      }

      plots[["mzrt"]] <- ggplotly(p_mzrt) %>% plotly::toWebGL() %>% layout(annotations = list(make_annot(annot_text)))
    }

    # 2. RMD Scatter
    if ("rmd" %in% sel) {
      dd2 <- dd[is.finite(dd$RMD), , drop = FALSE]
      if (nrow(dd2) > 0) {
        p_rmd <- ggplot(dd2, aes(x = mz, y = RMD)) +
          geom_point(alpha = 0.7, size = 3, color = "black", shape = 21, fill = "indianred") +
          theme_minimal() +
          labs(x = "m/z", y = "RMD (ppm)", title = "RMD vs m/z")
        
        fail_rmd <- rep(FALSE, nrow(dd2))
        
        if (isTRUE(input$rmd_min_enable)) {
          rmin <- input$peak_rmd_min %||% -2000
          p_rmd <- p_rmd + geom_hline(yintercept = rmin, color = "red", linetype = "dashed", linewidth = 1)
          fail_rmd <- fail_rmd | (dd2$RMD < rmin)
        }
        if (isTRUE(input$rmd_max_enable)) {
          rmax <- input$peak_rmd_max %||% 2000
          p_rmd <- p_rmd + geom_hline(yintercept = rmax, color = "red", linetype = "dashed", linewidth = 1)
          fail_rmd <- fail_rmd | (dd2$RMD > rmax)
        }
        
        rem_rmd <- sum(fail_rmd, na.rm = TRUE)
        annot_text <- paste0("<b>Filtered RMD: ", rem_rmd, "</b>")

        plots[["rmd"]] <- ggplotly(p_rmd) %>%  plotly::toWebGL() %>% layout(annotations = list(make_annot(annot_text)))
      }
    }

    # 3. AMD Scatter
    if ("amd" %in% sel) {
      dd3 <- dd[is.finite(dd$AMD), , drop = FALSE]
      if (nrow(dd3) > 0) {
        p_amd <- ggplot(dd3, aes(x = mz, y = AMD)) +
          geom_point(alpha = 0.7, size = 3, color = "black", shape = 21, fill = "mediumpurple") +
          theme_minimal() +
          labs(x = "m/z", y = "AMD (Da)", title = "AMD vs m/z")
        
        fail_amd <- rep(FALSE, nrow(dd3))
        
        if (isTRUE(input$amd_min_enable)) {
          amin <- input$peak_amd_min %||% -0.50
          p_amd <- p_amd + geom_hline(yintercept = amin, color = "red", linetype = "dashed", linewidth = 1)
          fail_amd <- fail_amd | (dd3$AMD < amin)
        }
        if (isTRUE(input$amd_max_enable)) {
          amax <- input$peak_amd_max %||% 0.50
          p_amd <- p_amd + geom_hline(yintercept = amax, color = "red", linetype = "dashed", linewidth = 1)
          fail_amd <- fail_amd | (dd3$AMD > amax)
        }
        
        rem_amd <- sum(fail_amd, na.rm = TRUE)
        annot_text <- paste0("<b>Filtered AMD: ", rem_amd, "</b>")

        plots[["amd"]] <- ggplotly(p_amd) %>% plotly::toWebGL() %>% layout(annotations = list(make_annot(annot_text)))
      }
    }

    shiny::validate(need(length(plots) > 0, "Nothing to plot for the current selection."))
    
    if (length(plots) == 1) {
      plots[[1]]
    } else {
      # Use Plotly's subplot feature to combine the graphs dynamically
      subplot(plots, nrows = length(plots), shareX = FALSE, shareY = FALSE, titleX = TRUE, titleY = TRUE, margin = 0.08) %>%
        layout(title = "")
    }
  })

 target_peak_list <- reactive({
  if (isTRUE(target_peak_cleared())) {
    return(empty_peak_targets())
  }

  typed_targets <- read_peak_targets(
    text_input = input$target_peak_text,
    upload_input = NULL
  )

  csv_targets <- target_peak_csv_cache()

  out <- dplyr::bind_rows(
    typed_targets,
    csv_targets
  )

  if (!nrow(out)) return(empty_peak_targets())

  out %>%
    dplyr::distinct(target_mz, target_rt, .keep_all = TRUE)
})
 
 observeEvent(input$target_peak_text, {
  if (nzchar(trimws(input$target_peak_text %||% ""))) {
    target_peak_cleared(FALSE)
  }
}, ignoreInit = TRUE)

observeEvent(settings_file("target_peak_csv"), {
  if (!is.null(settings_file("target_peak_csv")) && !is.null(settings_file("target_peak_csv")$datapath)) {

    csv_df <- read_target_csv_smart(settings_file("target_peak_csv")$datapath)
    target_peak_csv_cache(
      extract_peak_targets(csv_df, source = "csv")
    )

    target_peak_cleared(FALSE)
  }
}, ignoreInit = TRUE)

target_peak_matches_live <- reactive({
  req(peak_table_in_raw(), input$mz_col0, input$rt_col0)

  df <- as.data.frame(peak_table_in_raw(), check.names = FALSE)
  rid <- if (".FID" %in% names(df)) ".FID" else names(df)[1]

  find_target_peak_matches(
    df = df,
    rid_col = rid,
    mz_col = input$mz_col0,
    rt_col = input$rt_col0,
    targets = target_peak_list(),
    mz_tol_type = input$target_mz_tol_type %||% "da",
    mz_tol_da = input$target_mz_tol_da %||% 0.005,
    mz_tol_ppm = input$target_mz_tol_ppm %||% 10,
    rt_tol = input$target_rt_tol %||% 0.05
  )
})

output$target_peak_match_table <- renderDT({
  req("target" %in% (input$peak_filters %||% character(0)))

  mm <- target_peak_matches_live()

  shiny::validate(
    need(nrow(target_peak_list()) > 0, "No target m/z and rt values provided."),
    need(nrow(mm) > 0, "No matching peaks found with current tolerances.")
  )

  tbl <- datatable(
    mm,
    rownames = FALSE,
    width = "100%",
    options = list(
      scrollX = F,
      #scrollY = "170px",
      scrollCollapse = FALSE,
      pageLength = 5,
      autoWidth = F
    )
  )

  mz_cols <- intersect(
    c("target_mz", "mz", "delta_mz", "mz_tol_used"),
    names(mm)
  )

  rt_cols <- intersect(
    c("target_rt", "rt", "delta_rt", "rt_tol_used"),
    names(mm)
  )

  ppm_cols <- intersect(
    c("delta_mz_ppm"),
    names(mm)
  )

  if (length(mz_cols)) {
    tbl <- DT::formatRound(tbl, columns = mz_cols, digits = 4)
  }

  if (length(rt_cols)) {
    tbl <- DT::formatRound(tbl, columns = rt_cols, digits = 3)
  }

  if (length(ppm_cols)) {
    tbl <- DT::formatRound(tbl, columns = ppm_cols, digits = 2)
  }

  tbl
})

  run_step4_peak <- function() {
    req(peak_table_in_raw(), input$mz_col0, input$rt_col0)
  
    df <- as.data.frame(peak_table_in_raw(), check.names = FALSE)
  
    # IMPORTANT: use .FID (internal feature ID) so it matches matrix colnames later
    rid <- if (".FID" %in% names(df)) ".FID" else names(df)[1]
  
    shiny::validate(
      need(input$mz_col0 %in% names(df), "m/z column (from Upload tab) not found in aligned peak table."),
      need(input$rt_col0 %in% names(df), "rt column (from Upload tab) not found in aligned peak table.")
    )
  
    sel <- input$peak_filters %||% character(0)
    before <- nrow(df)
    peak_state$stats$before <- before
  
    mzv <- suppressWarnings(as.numeric(df[[input$mz_col0]]))
    rtv <- suppressWarnings(as.numeric(df[[input$rt_col0]]))
  
    # initialize PASS vectors (so missing filters don't break)
    mz_pass  <- rep(TRUE, before)
    rt_pass  <- rep(TRUE, before)
    rmd_pass <- rep(TRUE, before)
    amd_pass <- rep(TRUE, before)
  
    # initialize FAIL vectors
    fail_mz  <- rep(FALSE, before)
    fail_rt  <- rep(FALSE, before)
    fail_rmd <- rep(FALSE, before)
    fail_amd <- rep(FALSE, before)
    target_hit <- rep(FALSE, before)
    fail_target <- rep(FALSE, before)
    target_matches <- empty_peak_matches()
    target_action <- input$target_peak_action %||% "remove"
    target_skipped_empty <- FALSE
      
    if ("mz" %in% sel) {
      mz_pass_min <- rep(TRUE, before)
      mz_pass_max <- rep(TRUE, before)
      
      if (isTRUE(input$mz_min_enable)) {
        mzmin <- suppressWarnings(as.numeric(input$peak_mz_min))
        shiny::validate(need(is.finite(mzmin), "m/z min cutoff must be numeric."))
        mz_pass_min <- is.finite(mzv) & (mzv >= mzmin)
      }
      if (isTRUE(input$mz_max_enable)) {
        mzmax <- suppressWarnings(as.numeric(input$peak_mz_max))
        shiny::validate(need(is.finite(mzmax), "m/z max cutoff must be numeric."))
        mz_pass_max <- is.finite(mzv) & (mzv <= mzmax)
      }
      
      mz_pass <- mz_pass_min & mz_pass_max
      fail_mz <- !mz_pass
    }

    if ("rt" %in% sel) {
      rt_pass_min <- rep(TRUE, before)
      rt_pass_max <- rep(TRUE, before)
      
      if (isTRUE(input$rt_min_enable)) {
        rtmin <- suppressWarnings(as.numeric(input$peak_rt_min))
        shiny::validate(need(is.finite(rtmin), "rt min cutoff must be numeric."))
        rt_pass_min <- is.finite(rtv) & (rtv >= rtmin)
      }
      if (isTRUE(input$rt_max_enable)) {
        rtmax <- suppressWarnings(as.numeric(input$peak_rt_max))
        shiny::validate(need(is.finite(rtmax), "rt max cutoff must be numeric."))
        rt_pass_max <- is.finite(rtv) & (rtv <= rtmax)
      }
      
      rt_pass <- rt_pass_min & rt_pass_max
      fail_rt <- !rt_pass
    }
  
    if ("rmd" %in% sel) {
      rmd_pass_min <- rep(TRUE, before)
      rmd_pass_max <- rep(TRUE, before)
      rmd_vals <- calculate_RMD(mzv)
      
      if (isTRUE(input$rmd_min_enable)) {
        rmin <- suppressWarnings(as.numeric(input$peak_rmd_min))
        shiny::validate(need(is.finite(rmin), "RMD min bound must be numeric."))
        rmd_pass_min <- is.finite(rmd_vals) & (rmd_vals >= rmin)
      }
      if (isTRUE(input$rmd_max_enable)) {
        rmax <- suppressWarnings(as.numeric(input$peak_rmd_max))
        shiny::validate(need(is.finite(rmax), "RMD max bound must be numeric."))
        rmd_pass_max <- is.finite(rmd_vals) & (rmd_vals <= rmax)
      }
      
      rmd_pass <- rmd_pass_min & rmd_pass_max
      fail_rmd <- !rmd_pass
    }

    if ("amd" %in% sel) {
      amd_pass_min <- rep(TRUE, before)
      amd_pass_max <- rep(TRUE, before)
      amd_vals <- calculate_AMD(mzv, absolute = FALSE)
      
      if (isTRUE(input$amd_min_enable)) {
        amin <- suppressWarnings(as.numeric(input$peak_amd_min))
        shiny::validate(need(is.finite(amin), "AMD min bound must be numeric."))
        amd_pass_min <- is.finite(amd_vals) & (amd_vals >= amin)
      }
      if (isTRUE(input$amd_max_enable)) {
        amax <- suppressWarnings(as.numeric(input$peak_amd_max))
        shiny::validate(need(is.finite(amax), "AMD max bound must be numeric."))
        amd_pass_max <- is.finite(amd_vals) & (amd_vals <= amax)
      }
      
      amd_pass <- amd_pass_min & amd_pass_max
      fail_amd <- !amd_pass
    }
  
if ("target" %in% sel) {

  targets_now <- target_peak_list()

  if (nrow(targets_now) == 0) {

    # Target filter was selected, but no list was provided.
    # Treat it as no-op / pass-through, not as an error.
    target_skipped_empty <- TRUE
    target_matches <- empty_peak_matches()
    target_hit <- rep(FALSE, before)
    fail_target <- rep(FALSE, before)

  } else {

    target_matches <- target_peak_matches_live()
    target_hit <- as.character(df[[rid]]) %in% unique(target_matches$Feature)
    target_action <- input$target_peak_action %||% "remove"

    if (identical(target_action, "keep")) {

      shiny::validate(
        need(
          nrow(target_matches) > 0,
          "Target peak keep-only mode selected, but no matching peaks were found with current tolerances."
        )
      )

      # Keep matched target peaks, remove everything else
      fail_target <- !target_hit

    } else {

      # Remove matched target peaks
      fail_target <- target_hit

      if (nrow(target_matches) == 0) {
        showNotification(
          "Target peak removal selected, but no matching peaks were found with current tolerances.",
          type = "warning",
          duration = 5
        )
      }
    }
  }
}
    
    keep_idx <- if (length(sel) == 0) {
        rep(TRUE, before)
      } else {
        (mz_pass & rt_pass & rmd_pass & amd_pass) & !fail_target
      }
    ids_kept <- as.character(df[[rid]][keep_idx])
  
    after <- sum(keep_idx)
    peak_state$stats$after <- after
    peak_state$stats$removed_mz  <- sum(fail_mz)
    peak_state$stats$removed_rt  <- sum(fail_rt)
    peak_state$stats$removed_rmd <- sum(fail_rmd)
    peak_state$stats$removed_amd <- sum(fail_amd)
    peak_state$stats$removed_target <- sum(fail_target)
    peak_state$stats$matched_target <- sum(target_hit)
    peak_state$stats$target_action <- target_action
    peak_state$target_matches <- target_matches
    peak_state$stats$removed_total <- before - after
  
    peak_state$applied <- TRUE
    peak_state$show_summary <- TRUE
    peak_state$kept <- ids_kept
    settings_capture("peak", peak_state$stats)
  
    effective_sel <- sel
      if (isTRUE(target_skipped_empty)) {
        effective_sel <- setdiff(effective_sel, "target")
      }
      
      if (length(effective_sel) == 0) {
        showNotification("No effective Peak Filters selected. Step 4 frozen as pass-through.", type="message", duration=4)
      } else if (length(ids_kept) == 0) {
        showNotification("Peak Filters removed all features. Try relaxing cutoffs.", type="error", duration=5)
      } else {
        showNotification(sprintf("Step 4 frozen: kept %d of %d features.", after, before), type="message", duration=4)
      }
  }

  observeEvent(input$apply_peak, {
    if (!settings_ready(stage = "peak")) return()
      w <- Waiter$new(
        id = "peak_table_out", 
        html = tagList(spin_6(), h4("Applying Peak Filters...", style="color:#ffffff !important; text-shadow:none !important;")),
        color = "rgba(44, 62, 80, 0.8)"
      )
      w$show()
      
      shinyjs::disable("apply_peak")
      
      shinyjs::delay(50, {
        tryCatch({
          run_step4_peak()
          invalidate_after_peak()
        }, finally = {
          w$hide()
          shinyjs::enable("apply_peak")
        })
      })
    }, ignoreInit = TRUE)

  observeEvent(input$reset_peak, {
    peak_state$applied <- FALSE
    peak_state$show_summary <- FALSE
    peak_state$kept <- NULL
    peak_state$target_matches <- empty_peak_matches()
    target_peak_csv_cache(empty_peak_targets())
    target_peak_cleared(TRUE)
    
    shinyjs::reset("target_peak_csv")
    updateTextAreaInput(session, "target_peak_text", value = "")
    updateRadioButtons(session, "target_peak_action", selected = "remove")
    
    peak_state$stats <- list(before=0L, after=0L,
                     removed_mz=0L, removed_rt=0L,
                     removed_rmd=0L, removed_amd=0L,
                     removed_target=0L,
                     matched_target=0L,
                     target_action="remove",
                     removed_total=0L)
    invalidate_after_peak()
    showNotification("Step 4 reset: pass-through.", type="message", duration=3)
  }, ignoreInit = TRUE)

  peak_table_out_raw <- reactive({
  req(peak_table_in_raw())
  df <- as.data.frame(peak_table_in_raw(), check.names = FALSE)
  if (!isTRUE(peak_state$applied) || is.null(peak_state$kept)) return(df)

  rid <- if (".FID" %in% names(df)) ".FID" else names(df)[1]
  df[df[[rid]] %in% peak_state$kept, , drop = FALSE]
  })

  output$peak_header_out <- renderUI({ req(peak_table_out_raw()); h3("Output table — after Peak Filters") })
  output$peak_table_out <- renderDT({
  req(peak_table_out_raw())
  datatable(
    limit_table_preview(peak_table_out_raw(), input$limit_table_preview, 50, 50),
    options = list(scrollX = TRUE, pageLength = 5)
  )
})

  output$peak_filter_summary <- renderUI({
    req(peak_state$applied)
    req(isTRUE(peak_state$show_summary))

    before <- peak_state$stats$before %||% 0L
    after  <- peak_state$stats$after  %||% before

    removed_mz  <- peak_state$stats$removed_mz  %||% 0L
    removed_rt  <- peak_state$stats$removed_rt  %||% 0L
    removed_rmd <- peak_state$stats$removed_rmd %||% 0L
    removed_amd <- peak_state$stats$removed_amd %||% 0L
    removed_target <- peak_state$stats$removed_target %||% 0L
    matched_target <- peak_state$stats$matched_target %||% 0L
    target_action <- peak_state$stats$target_action %||% "remove"
    
    target_metric_label <- if (identical(target_action, "keep")) {
      "Removed because not in target list"
    } else {
      "Removed by target m/z + rt"
    }
    removed_total <- peak_state$stats$removed_total %||% (before - after)
    tagList(
    summary_table_ui(
      "Filtering results — Step 4 (Peak Filters)",
      tibble::tibble(
        Metric = c(
            "Features before",
            "Removed by m/z",
            "Removed by rt",
            "Removed by RMD",
            "Removed by AMD",
            "Matched target peaks",
            target_metric_label,
            "Total removed",
            "Features after"
          ),
          Value = c(
            before,
            removed_mz,
            removed_rt,
            removed_rmd,
            removed_amd,
            matched_target,
            removed_target,
            removed_total,
            after
          )
      )
    ),
    div(style = "margin-top: -10px; margin-bottom: 15px; margin-left: 5px; font-size: 13px; color: white; font-style: italic;",
          "Note: a feature may be counted in multiple filter categories.")
    )
  })

  # --------------------------
  # FINAL compile (aligned)
  # --------------------------
  final_table <- reactiveVal(NULL)

  # --------------------------
# Pipeline invalidation helpers
# --------------------------

invalidate_final <- function() {
  final_table(NULL)

  # A previously filtered final MGF is also no longer valid
  filtered_mgf_sps(NULL)
  mgf_processing(FALSE)
  mgf_attempted(FALSE)
}

invalidate_after_peak <- function() {
  invalidate_final()
}

invalidate_after_qc <- function() {
  peak_state$applied <- FALSE
  peak_state$show_summary <- FALSE
  peak_state$kept <- NULL
  peak_state$target_matches <- empty_peak_matches()

  peak_state$stats <- list(
    before = 0L, after = 0L,
    removed_mz = 0L, removed_rt = 0L,
    removed_rmd = 0L, removed_amd = 0L,
    removed_target = 0L, matched_target = 0L,
    target_action = "remove", removed_total = 0L
  )

  invalidate_final()
}

invalidate_after_ms <- function() {
  qc_state$applied <- FALSE
  qc_state$show_summary <- FALSE
  qc_state$kept <- NULL
  qc_state$stats <- list(
    before = 0L, after_final = 0L,
    removed_zeros = 0L, removed_mean = 0L,
    removed_rsd = 0L, removed_dratio = 0L, removed_min = 0L,
    removed_total = 0L
  )

  invalidate_after_qc()
}

invalidate_after_blank <- function() {
  ms_state$applied <- FALSE
  ms_state$show_summary <- FALSE
  ms_state$matrix <- NULL
  ms_state$isf_status <- NULL

  ms_state$del_iso  <- character(0)
  ms_state$del_add  <- character(0)
  ms_state$del_nl   <- character(0)
  ms_state$del_isf  <- character(0)
  ms_state$del_mis  <- character(0)
  ms_state$del_ring <- character(0)

  ms_state$mis_merge_map <- NULL
  ms_state$iso_table  <- NULL
  ms_state$add_table  <- NULL
  ms_state$nl_table   <- NULL
  ms_state$isf_table  <- NULL
  ms_state$mis_table  <- NULL
  ms_state$ring_table <- NULL

  ms_state$stats <- list(
    before = 0L, after = 0L,
    removed_iso = 0L, removed_add = 0L,
    removed_nl = 0L, removed_isf = 0L,
    removed_mis = 0L, removed_ring = 0L
  )

  invalidate_after_ms()
}

invalidate_all_pipeline <- function() {
  blank_state$applied <- FALSE
  blank_state$show_summary <- FALSE
  blank_state$kept <- NULL
  blank_state$stats <- list(
    before = 0L, after = 0L, removed_blank = 0L
  )

  invalidate_after_blank()
}
  
  output$finalReady <- reactive({ !is.null(final_table()) })
  outputOptions(output, "finalReady", suspendWhenHidden = FALSE)

  mat_peak_out <- reactive({
  req(mat_qc_out())
  ds <- as.data.frame(mat_qc_out())

  if (isTRUE(peak_state$applied) && !is.null(peak_state$kept)) {
    keep <- intersect(colnames(ds), peak_state$kept)
    ds[, keep, drop = FALSE]
  } else {
    ds
  }
})

  observeEvent(input$compile_final, {
    if (!settings_ready(stage = "peak")) return()
    w <- Waiter$new(
    html = tagList(spin_6(), h4("Compiling Final Output...", style="color:#ffffff !important; text-shadow:none !important;")),
    color = "rgba(44, 62, 80, 0.8)"
    )
    w$show()
  
  shinyjs::disable("compile_final")
  shinyjs::delay(50, {
    tryCatch({
      req(raw_zeroed(), sample_cols0())
    
      blank_keep <- if (isTRUE(blank_state$applied)) blank_state$kept else NULL

      del_ms <- character(0)
      if (isTRUE(ms_state$applied)) {
        del_ms <- unique(c(
          ms_state$del_iso %||% character(0),
          ms_state$del_add %||% character(0),
          ms_state$del_nl  %||% character(0),
          ms_state$del_isf %||% character(0),
          ms_state$del_mis  %||% character(0),
          ms_state$del_ring %||% character(0)
        ))
      }
    
      # final_keep: QC kept intersect Peak kept (if both exist)
      final_keep <- NULL
      if (isTRUE(qc_state$applied) && !is.null(qc_state$kept)) {
        final_keep <- qc_state$kept
      }
      
      if (isTRUE(peak_state$applied) && !is.null(peak_state$kept)) {
        final_keep <- if (is.null(final_keep)) {
          peak_state$kept
        } else {
          intersect(final_keep, peak_state$kept)
        }
      }
    
      # 1) build internal FINAL table (keeps .FID)
      ftbl <- build_final_feature_table(
        raw_df_fid       = raw_zeroed(),
        sample_cols = sample_cols0(),
        blank_keep       = blank_keep,
        merge_map   = ms_state$mis_merge_map,
        del_ms           = del_ms,
        final_keep       = final_keep
      )
    
      # 2) make export version that matches original input style
      dtype <- shared$data_type %||% "mzmine"
    
      ftbl_export <- format_final_table_as_input(
        final_df_with_fid = ftbl,
        type              = dtype,
        export_template    = shared$export_template,
        export_colmap      = shared$export_colmap,
        export_rt_factor   = shared$export_rt_factor %||% 1
      )
    
      # 3) store
      settings_capture("final", list(features = nrow(ftbl_export)))
      final_table(ftbl_export)       
    
      showNotification("FINAL compiled and aligned.", type = "message", duration = 3)
    }, finally = {
      w$hide()
      shinyjs::enable("compile_final")
    })
  })
    }, ignoreInit = TRUE)

  output$final_report_header <- renderUI({ h3("Filtering summary") })

  output$final_report_body <- renderUI({
  req(raw_fid())

  initial_n <- tryCatch({
    df0 <- raw_zeroed()
    if (is.null(df0)) {
      NA_integer_
    } else if (".FID" %in% names(df0)) {
      length(unique(df0$.FID))
    } else {
      nrow(df0)
    }
  }, error = function(e) NA_integer_)

  final_n <- if (!is.null(final_table())) {
    nrow(final_table())
  } else {
    NA_integer_
  }

  diff_n <- if (is.finite(initial_n) && is.finite(final_n)) {
    initial_n - final_n
  } else {
    NA_integer_
  }

  diff_pct <- if (is.finite(initial_n) && initial_n > 0 && is.finite(diff_n)) {
    round(100 * diff_n / initial_n, 2)
  } else {
    NA_real_
  }

  final_txt <- if (is.finite(final_n)) final_n else "not compiled"
  diff_txt <- if (is.finite(diff_n)) {
    paste0(diff_n, " (", diff_pct, "%)")
  } else {
    "not compiled"
  }

  div(
    style = "margin:.5rem 0 1rem; padding:.5rem .75rem; border:1px solid #dfe6e9; border-radius:8px; background:#ffffffaa;",
    tags$ul(
      tags$li(sprintf("Dataset: %s", shared$name %||% "not uploaded")),
      tags$li(sprintf("Step 1 Blank Filters: %s", if (isTRUE(blank_state$applied)) "APPLIED" else "not applied")),
      tags$li(sprintf("Step 2 MS Filters: %s", if (isTRUE(ms_state$applied)) "APPLIED" else "not applied")),
      tags$li(sprintf("Step 3 QC Filters: %s", if (isTRUE(qc_state$applied)) "APPLIED" else "not applied")),
      tags$li(sprintf("Step 4 Peak Filters: %s", if (isTRUE(peak_state$applied)) "APPLIED" else "not applied")),
      tags$li(sprintf("Raw features: %s", initial_n)),
      tags$li(sprintf("Filtered features: %s", diff_txt)),
      tags$li(sprintf("Final features: %s", final_txt))
    )
  )
})

  output$final_preview_table <- renderDT({
  req(final_table())
  datatable(
    limit_table_preview(final_table(), input$limit_table_preview, 50, 50),
    options = list(scrollX = TRUE, pageLength = 5)
  )
})

  # --------------------------
  # Downloads
  # --------------------------

  observe({
    shinyjs::toggleState("dl_final_table", condition = !is.null(final_table()))
  })
  
  output$dl_final_table <- downloadHandler(
  filename = function() {
      nm <- shared$name %||% "dataset.csv"
      paste0(tools::file_path_sans_ext(basename(nm)), "_filtered.csv")
  },
  content = function(file) {
    req(final_table(), shared$data_type)

    write_final_table_csv(
      path           = file,
      df_export       = final_table(),
      type            = shared$data_type,
      msdial_preamble = shared$msdial_preamble,
      msdial_export_names  = shared$msdial_export_names
    )
  }
  )

  output$mgf_toggle_ui <- renderUI({
  req(final_table())
    div(style = "position: relative; margin-bottom: 15px;",
              div(
                style = "margin-bottom: -15px;", 
  materialSwitch(
    inputId = "enable_mgf_filter",
    label = "Enable Filter MGF",
    value = FALSE,
    status = "danger",
    width = "auto"
  )
              ),
              actionButton(
                inputId = "btnmgf", 
                label = "?", 
                class = "btn-primary btn-xs", 
                style = "position: absolute; top: 0px; left: 185px; border-radius: 50%; width: 22px; height: 22px; padding: 0; line-height: 1; font-size: 12px;"
              ),
              tags$style(HTML("
                .tooltip-inner {
                  text-align: left; /* Changes alignment from center to left */
                  font-size: 16px;
                  max-width: 550px;  /* Optional: gives the text more room to breathe */
                }
              ")),
              bsTooltip(
                id = "btnmgf", 
                title = "<b>Filtering MGF file based on final filtered table</b><br><br>Upload the MGF file corresponding to the peak table, then specify the matching Feature ID fields<br><br>Feature/Peak ID in MGF should match with selected Feature ID in peak table. We recommend using the default columns (see details in About Tab)", 
                placement = "right", 
                trigger = "click", 
                options = list(container = "body", html = TRUE)
              )
            )
  })
  
  # 1. READ ONCE ON UPLOAD
  observeEvent(input$mgf_input, {
  req(input$mgf_input)

  load_mgf_file(
    upload = input$mgf_input,
    input_id = "mgf_input"
  )
}, ignoreInit = TRUE)
  
  # 2. GENERATE BOTH DROPDOWNS TOGETHER
  output$mgf_matching_ui <- renderUI({
    # Wait until both the MGF is in memory AND the final table exists
    req(mgf_true_names())
    req(final_table())
    
    # Setup Peak Table column choices
    peak_cols <- names(final_table())
    peak_default <- input$row_id_col0
    colmap <- shared$export_colmap
    if (!is.null(colmap) && peak_default %in% names(colmap)) {
      mapped <- colmap[[peak_default]]
      if (nzchar(mapped) && mapped %in% peak_cols) peak_default <- mapped
    }
    
    # Setup MGF ID choices
    mgf_cols <- mgf_true_names()
    mgf_default <- if ("acquisitionNum" %in% mgf_cols) "acquisitionNum" else mgf_cols[1]
    
    tagList(
      selectInput("mgf_match_col", "Select ID column in Table:", 
                  choices = peak_cols, selected = peak_default),
      selectInput("mgf_id_field", "MGF Feature ID field:", 
                  choices = mgf_cols, selected = mgf_default)
    )
  })
  
  # TRIGGER 1: The Button Click
  # This ONLY starts the animation and resets data
  observeEvent(input$run_mgf_filter, {
  if (!settings_ready(TRUE)) return()
  sps <- parsed_mgf()

  if (is.null(sps) || length(sps) == 0) {
    showNotification(
      "Please upload an MGF file first!",
      type = "error",
      duration = 5
    )
    return()
  }

  req(
    final_table(),
    input$mgf_match_col,
    input$mgf_id_field
  )

  filtered_mgf_sps(NULL)
  mgf_processing(TRUE)
  mgf_attempted(TRUE)

  shinyjs::disable("run_mgf_filter")

}, ignoreInit = TRUE)

  output$final_mgf_loaded_ui <- renderUI({
  sps <- parsed_mgf()
  if (is.null(sps) || length(sps) == 0) return(NULL)

  div(
    style = "padding:8px; margin-bottom:10px; background:#dff0d8; color:#3c763d; border-radius:5px;",
    tags$b("MGF already loaded: "),
    current_mgf_name() %||% "MGF file",
    sprintf(" (%d spectra). Re-upload only to replace it.", length(sps))
  )
})
  
  # TRIGGER 2: The Actual Calculation (From RAM)
  observe({
    req(mgf_processing() == TRUE)
    withProgress(message = 'Filtering MGF...', value = 0, {
      tryCatch({
        gc() 
        
        # Grab the pre-loaded MGF object directly from RAM
        sps <- parsed_mgf()
        
        # Matching logic
        sel_f <- trimws(as.character(final_table()[[input$mgf_match_col]]))
        id_field <- input$mgf_id_field
        mgf_ids <- trimws(as.character(Spectra::spectraData(sps)[[id_field]]))
        
        sel_ok <- !is.na(sel_f) & nzchar(sel_f)
        mgf_ok <- !is.na(mgf_ids) & nzchar(mgf_ids)
        
        # Exact ID matching
        idx_exact <- which(mgf_ok & mgf_ids %in% sel_f[sel_ok])
        
        # Numeric-equivalent matching, e.g. "12" vs "12.0"
        mgf_num <- suppressWarnings(as.numeric(mgf_ids))
        sel_num <- suppressWarnings(as.numeric(sel_f[sel_ok]))
        sel_num <- sel_num[is.finite(sel_num)]
        
        idx_num <- if (length(sel_num)) {
          which(is.finite(mgf_num) & mgf_num %in% sel_num)
        } else {
          integer(0)
        }
        
        # Keep both exact and numeric-equivalent matches
        idx <- sort(unique(c(idx_exact, idx_num)))
        
        if(length(idx) > 0) {
          res <- sps[idx]
          settings_capture("mgf", list(spectra = length(res)))
          filtered_mgf_sps(res) # This will stop the spinner
          showNotification(sprintf("Success! %d spectra matched.", length(idx)), type = "message")
        } else {
          showNotification("No matches found.", type = "error")
        }
        
        # Clean up the massive original MGF object
        rm(sps)
        gc()
        
      }, error = function(e) {
        showNotification(paste("MGF Error:", e$message), type = "error")
      })
      
      # Reset flag and re-enable UI
      mgf_processing(FALSE)
      shinyjs::enable("run_mgf_filter")
    })
  })

  output$mgf_status_ui <- renderUI({
  req(isTRUE(mgf_attempted()))  
  if (isTRUE(mgf_processing())) return(NULL)
  req(input$run_mgf_filter > 0)
  req(current_mgf())
  sps <- filtered_mgf_sps()
  if (is.null(sps) || length(sps) == 0) {
    div(style = "margin-top: 10px; padding: 10px; background: #f2dede; border-radius: 5px; color: #a94442;",
        tags$b("Warning: "), 
        "No matching spectra were found in the MGF file."
    )
  } else {
    div(style = "margin-top: 10px; padding: 10px; background: #dff0d8; border-radius: 5px; color: #3c763d;",
        tags$b("Success! "), 
        sprintf("Matched %d spectra from your filtered table.", length(sps))
    )
  }
  })
  
  observeEvent(input$clear_mgf, {

  shinyjs::reset("mgf_input")
  shinyjs::reset("isf_mgf_input")

  current_mgf(NULL)
  current_mgf_name(NULL)
  parsed_mgf(NULL)
  mgf_true_names(NULL)

  filtered_mgf_sps(NULL)
  mgf_processing(FALSE)
  mgf_attempted(FALSE)

  gc()

  showNotification(
    "MGF file and filtered data cleared from memory.",
    type = "warning",
    duration = 4
  )

}, ignoreInit = TRUE)
  
  observe({
    sps <- filtered_mgf_sps()
    is_ready <- !is.null(sps) && length(sps) > 0
    shinyjs::toggleState("dl_mgf", condition = is_ready)
  })
  
  output$dl_mgf <- downloadHandler(
    filename = function() {
    nm <- current_mgf_name() %||% "spectra.mgf"
    paste0(tools::file_path_sans_ext(basename(nm)), "_filtered.mgf")},
    content = function(file) {
      req(filtered_mgf_sps())
      # Export using the Mgf backend
      Spectra::export(filtered_mgf_sps(), backend = MsBackendMgf(), file = file)
    }
  )

  # --------------------------
  # About
  # --------------------------
observeEvent(input$help_go_tab, {
  req(input$help_section)
  # only jump if it's one of the real tabs
  if (input$help_section %in% c("upload","blank","ms","qc","peak", "final")) {
    updateTabsetPanel(session, "tabs", selected = input$help_section)
  }
})

# About content
output$help_body <- renderUI({
  sec <- input$help_section %||% "quick"

  if (sec == "quick") {
    return(div(
      h3("Quick Start"),
      tags$ol(
        tags$li(tags$b("Upload Data:"), " Upload your CSV, choose correct sample column names keywords (identifiers) + mz & rt columns."),
        tags$li(tags$b("Blank Filters:"), " Define Blank group, set Blank filter -> Apply."),
        tags$li(tags$b("MS Filters:"), " Enable Deleting Isotopes/Adducts/Neutral Loses/Fragments/Mispicked/Saturated -> Apply."),
        tags$li(tags$b("QC Filters:"), " Define groups, choose Zero/RSD/D-ratio/Mean/Min filters -> Apply."),
        tags$li(tags$b("Peak Filters:"), " Choose mz/rt/RMD/AMD cutoffs -> Apply. "),
        tags$li(tags$b("Final Summary:"), " Compile summary & export final dataset."),
        tags$li(tags$b("About:"), " Description, Project Details, References.")
      ),
      div(
  style = "background-color: #fff3e0; border-left: 5px solid #FF8C00; padding: 10px 12px; margin-top: 8px; margin-bottom: 8px; border-radius: 6px; font-size: 18px; line-height: 1.45;",
  HTML("
    <span style='color:#d96f00; font-weight:700; font-size:18px;'>
      <i class='fa fa-server'></i> Memory limit
    </span><br>
    The Web version of <i>MetaboCensoR</i> subject to both memory usage and credit limits. 
    For large datasets or memory-intensive analyses, we recommend activating the <b>Limit table previews</b> option and running <i>MetaboCensoR</i> locally.<br>
    <a href='https://github.com/plyush1993/MetaboCensoR#launch-the-app-rocket'
       target='_blank' style='font-weight:700; color:#d96f00;'>
       Local installation instructions
    </a>
  ")
),
br(),
      div(class = "highlight",
      "Quick Start Guide: ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/blob/main/MetaboCensoR_tutorial.pdf", "Tutorial", target = "_blank"),
      "."
      ),
      br(),
      div(class="highlight", "Rule & Tip: Filters are applied sequentially. Changes made on later tabs do not affect the results of previous tabs. To change the order of applied filters (e.g., 'Peak Filters' before 'Blank Filters'), run the application sequentially several times, using the output from one run as the input for the next."),
      br(),
      div(class="highlight", "Rule: The last 'Apply' click is saved."),
      br(),
      div(class="highlight", "Rule: Output Tables reflect the last 'Apply' run."),
      br(),
      div(class="highlight", "Rule: Click 'Clear' to skip any previous calculation in the tab."),
      br(),
      div(class="highlight", "Rule: Click the question mark icon to toggle the information tooltip."),
      br(),
      div(class="highlight", "Note: We recommend to apply QC Filters (except zeros) after drift/batch correction, normalization, and imputation for large-scale metabolomics study, while it might make sense to apply all other filters before them."),      
      br(),
      div(class="highlight", "Rule: Plots are displayed and updated only after clicking the plot buttons, cutoff value on them is updated dynamically."),
      br(),
      div(class="highlight", "Rule: MS filters are always applied sequentially. Start with Isotopes, then Adducts, Neutral Loses, In-Source Fragments, Mispicked Ions, and Saturated Ions. We recommend to keep the order to avoid misannotation."),
      br(),
      div(class="highlight", "Rule: Isotopes-Dimers/Adducts/Neutral Loses/In-Source Fragments/Mispicked/Saturated ions tables are displayed after activating the checkbox."),
      br(),
      tags$img(
        src = "https://raw.githubusercontent.com/plyush1993/MetaboCensoR/main/inst/www/Server_Map.png", 
        width = "1000px", 
        height = "520px",
        style = "display: block; margin: 0 auto 20px auto;" 
      )
      ))
  }

  if (sec == "upload") {
    return(div(
      h3("Upload Data"),
      tags$ul(
        tags$li(tags$b("Upload Peak Table (csv):"), " choose peak table type and then select specified columns."),
        tags$li(tags$b("Check preview:"), " to confirm that sample columns were detected correctly."),
        tags$li(tags$b("Row ID column:"), " pick the column that uniquely identifies each feature."),
        tags$li(tags$b("mz / rt columns:"), " define columns with m/z & rt values."),
        tags$li(tags$b("Sample column keywords:"), " add patterns that match your sample columns (e.g. .mzML, _Area)."),
        tags$li(tags$b("Clear dataset:"), " to delete any calculations and uploaded files."),
        tags$li(tags$b("Import analysis setting (.json):"), " upload .json file with settings to restore filter switches, thresholds, evaluation modes, compatible column/group selections, manual labels, and embedded auxiliary CSV files.")
      ),
      div(
  style = "background-color: #fff3e0; border-left: 5px solid #FF8C00; padding: 10px 12px; margin-top: 8px; margin-bottom: 8px; border-radius: 6px; font-size: 18px; line-height: 1.45;",
  HTML("
    <span style='color:#d96f00; font-weight:700; font-size:18px;'>
      <i class='fa fa-server'></i> Memory limit
    </span><br>
    The Web version of <i>MetaboCensoR</i> subject to both memory usage and credit limits.
    For large datasets or memory-intensive analyses, we recommend activating the <b>Limit table previews</b> option and running <i>MetaboCensoR</i> locally.<br>
    <a href='https://github.com/plyush1993/MetaboCensoR#launch-the-app-rocket'
       target='_blank' style='font-weight:700; color:#d96f00;'>
       Local installation instructions
    </a>
  ")
),
br(),
      div(class="highlight", 
    HTML("Tip: Try the Example dataset by clicking the button to overview the full App functionality.<br>
    If use this example, run the Blank filter first to save memory for further steps. You can keep all parameters by default.<br>
    It is the LC-MS profiling dataset, described in the study 
    <a href='https://pubs.acs.org/doi/10.1021/acs.analchem.4c05577' target='_blank'>[1]</a>, and associated peak table available at
    <a href='https://github.com/plyush1993/MetaboCensoR/blob/main/inst/extdata/orbi_iimn_gnps_quant.csv' target='_blank'>Github</a>.<br>
    Briefly, methanol extracts from the plant ashwagandha [<i>Withania somnifera</i> (L.) Dunal] together with blanks were analyzed on Thermo Q-Exactive Plus Orbitrap in DDA positive mode. Raw mzML files were then processed in mzMine in default pre-settings for UPLC-DDA.<br>")),
      br(),
      div(class="highlight", "Tip: If 'No sample columns' message, your sample keywords don’t match sample column names."),
      br(),
      div(class="highlight", "Note: missing and non-numeric values in selected sample-intensity columns are replaced with zero."),
      br(),
      div(class="highlight", "Note: for xcms type rt column is automatically converted to min."),
      br(),
      div(class = "highlight",
      "Tip: examples of accessible Peak Table data format are provided in the ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/tree/main/Input_Examples", "GitHub", target = "_blank"),
      " repository.")
    ))
  }

  if (sec == "blank") {
    return(div(
      h3("Blank Filters"),
      tags$ul(
        tags$li(
  tags$b("Labels:"),
  " choose how sample groups are assigned before Blank filtering. You can check sample-label pairs matching by 'labels table'.",
  tags$br(),
  tags$b("From sample names:"),
  " labels are extracted from sample column names using the selected token index and token separator. ",
  "For example: Sample name -> Orbi_Sample_A.mzML; separator: _; token index: 2; resulting label: Sample.",
  tags$br(),
  tags$b("From metadata CSV:"),
  " upload a metadata table with column names, choose the sample-name column and the column to use as Label. Rows are matched by sample name. You can also clean sample name to remove file extension, suffixes, etc.",
  tags$br(),
  tags$b("From custom CSV:"),
  " upload a one-column CSV file without a header. The number and order of labels must match the detected sample columns in the uploaded peak table.",
  tags$br(),
  tags$b("Manual editable table:"),
  " fills the label table from the current token-based labels and allows manual correction.",
  "Double-click a cell in the Label column to edit the group name.",
  tags$br(),
  "Click the button 'Fill editable ...' to update the cuttent labels after changing.",
  tags$br(),
  "To start from full raw sample names, use a token index larger than the number of available tokens; the app will fall back to the full sample name. "
),
        tags$li(tags$b("Blank filter:"), " select blank group(s) (at least one) -> mode (by cutoff or any peak) -> Apply blank filter."),
        tags$ul(
                  tags$li(tags$b("Cutoff mode:"), " calculates Mean values for Blank group(s) and keeps feature if it is lower than cutoff * maximum mean value among experimental (other) group(s). The default is 0.1, meaning the blank signal should be less than 10% of the signal in the sample group in which it is the most abundant"),
                  tags$li(tags$b("Drop any mode:"), "deletes any feature detected in Blank group(s)")
                        ),
        tags$li(tags$b("Plot values distribution:"), " is displayed and updated only after clicking the plot buttons, cutoff value on it is updated dynamically."),
        br(),
        div(class="highlight", "Note: We recommend to perform a Blank filter wherever it is applicable since it removes ghost/background signals and simplifies any further calculations."),
        br(),
        div(class="highlight", "Tip: Blank filtering can be used for media samples, matrix/substrate controls, and other condition-specific background groups.")
        )
    ))
  }

  if (sec == "ms") {
    return(div(
      h3("MS Filters"),
      tags$ul(
        tags$li(tags$b("Isotopes/Dimers:"), " define number of C13 isotopes (n) and possible charges (z_max), and dimer seria for C13*(n_d + 0.5). Uses m/z and RT shifts + correlation threshold to detect isotopes/dimers features by graph and retains the most intense isotope/dimer in each family.",
                tags$br(),
                tags$b("Note: "),"isotope/dimer family is determined by graph, thus, we recommend to keep the default value of n is 1, if you do not expect isotope patterns other than the regular 13C ladder."),
        tags$li(tags$b("Adducts:"), " define polarity and minimal neutral mass. By default employs built-in Adducts list (see details below). Uses m/z and RT shifts + correlation threshold to detect adducts features by graph and retains the most intense adduct in each family by default. When Preferred ions is enabled, a preferred ion within the allowed intensity difference can be retained instead.",
                tags$br(),
                tags$b("Note: "),"we recommend to enable `Strict RT control` option, that check that adducts always fulfill defined rt tolerance even after grouping by graph.",
                tags$br(),
                tags$b("Note: "),"enable `Consistent neutral mass` option when prioritizing conservative grouping and feature preservation; some genuine redundancy may remain unresolved.",
                tags$br(),
                tags$b("Note: "),"we recommend to enable `Preferred ions` option only if you have a specific reason to prioritize certain ion forms."),
        tags$li(tags$b("Neutral Loses:"), " define polarity. By default employs built-in Neutral Losses list (see details below). Uses m/z and RT shifts + correlation threshold to detect neutral losses features and retains ion with the highest m/z in each pair."),
        tags$li(tags$b("In-Source Fragments:"), " uses RT shifts + correlation threshold to detect in-source fragment features and retains ion with the highest m/z in each pair.", 
                tags$br(),
                tags$b("Note: "),"we recommend to enable `Control intensity ratio` option, that check precursor / fragment intensity ratio.",
                tags$br(),
                tags$b("Note: "),"we recommend, if possible, to enable `MS2 fragment match` option, that check if potential fragment is presented in associated precursor MS2 spectra"),
        tags$li(tags$b("Mispicked Ions:"), " uses m/z and RT shifts + correlation threshold to detect mispicked ions by graph and retains the most intense ion in each family and merges it with others.", 
                tags$br(),
                tags$b("Note: "),"we recommend using this filter with caution, and only if you expect poor integration. Be aware of incorrectly merging isomeric peaks."),
        tags$li(tags$b("Saturated Ions:"), " uses m/z and RT shifts + correlation threshold to detect saturated ions by graph and retains the most intense ion in each family.", 
                tags$br(),
                tags$b("Note: "),"we recommend to disable `Bidirectional search` option, and remaining saturated artifacts to be strictly higher than anchor ion; also consider min intensity for the saturated (anchor) ion and its ratio with artifacts.",
                tags$br(),
                tags$b("Note: "),"we recommend using this filter with caution, and only if you expect poor integration or supersaturated signals with TOF instruments.")
      ),
      div(class="highlight", "Rule: Filters are always applied sequentially. Start with Isotopes, then Adducts, Neutral Loses, In-Source Fragments, Mispicked Ions, and Saturated Ions. We recommend to keep the order to avoid misannotation."),
      br(),
      div(class="highlight", "Rule: Isotopes-Dimers/Adducts/Neutral Loses/In-Source Fragments/Mispicked/Saturated ions tables are displayed after activating the checkbox."),
      br(),
      div(class = "highlight",
      "Tip: See Isotopes & Dimers shift table ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/blob/main/Isotopes&Dimers.md", "here", target = "_blank"),
      "."
    ),
      br(),
      div(class = "highlight",
      "Tip: You can upload your custom Adduct list. Default built-in Adducts list used in ",
      tags$a(href = "https://cran.r-project.org/web/packages/nontarget/index.html", "[1]", target = "_blank"),
      " and available ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/blob/main/adducts%20(nontarget).csv", "here", target = "_blank"),
      ". For an extended list of adducts, please refer to the ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/blob/main/AdductLists.md", "Adduct Lists", target = "_blank"),
      "and 'adducts*.csv' files located in the root GitHub directory."
    ),
    br(),
      div(class = "highlight",
      "Tip: You can upload your custom Neutral Losses list. Default built-in Neutral Losses list is from ",
      tags$a(href = "https://academic.oup.com/bioinformatics/article/41/5/btaf161/8114000", "[2]", target = "_blank"),
      ", ",
      tags$a(href = "https://pubs.acs.org/doi/10.1021/ac502818e", "[3]", target = "_blank"),
      " and available ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/blob/main/neutral%20loss%20data%20(MS1FA%20%26%20Fiehn).csv", "here", target = "_blank"),
      ". For an extended list of neutral losses, please refer to the ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/blob/main/NeutralLossesLists.md", "Neutral Losses Lists", target = "_blank"),
      "and 'neutral loss data*.csv' files located in the root GitHub directory."
    ),
    br(),
    div(class="highlight", HTML("Tip: <b>MS2-supported in-source fragment matching and filtering</b><br><br>",
                                "<u>Provides the most specific ISF filtering by requiring MS2 support, reducing the risk of removing true signals. Requires MS2 spectra linked to peak IDs and therefore applies only to features with acquired MS2 data, making it potentially less sensitive than MS1-only filtering.</u><br><br>",
                  "Upload the MGF file corresponding to the peak table, then specify the Feature ID field, m/z tolerance, and relative abundance threshold.<br>",
                  "Candidate ISF relationships are retained only when the putative fragment m/z (at specified tolerance) is detected in at least one MS2 spectrum (at specified minimum relative abundance) of the precursor feature.<br>",
                  "<b>Important:</b> The <b>Feature ID</b> selected in the Upload tab must correspond to the values in the selected <b>MGF Feature ID field</b>.")),
    br(),
    div(
  style = "
    background-color: #f1e1ff;
    border-left: 5px solid #9112f3;
    padding: 10px 12px;
    margin-top: 8px;
    margin-bottom: 8px;
    border-radius: 6px;
    font-size: 18px;
    line-height: 1.45;
  ",
  HTML("
    <span style='
      color:#6f00b8;
      font-weight:700;
      font-size:18px;
    '>
    <i class='fa fa-lightbulb-o'></i> Pro tip: Fragment search strategies
    </span><br><br>

    <b>Neutral Losses</b> and <b>In-Source Fragments</b> target two related but distinct types of fragment relationships. ISF is broad enough to cover both fragment types, whereas NL relies on specific mass differences, making it highly specific.<br><br>
    <b>If only MS1 data is available:</b><br>
    We recommend running only the <b>Neutral Losses</b> search with default settings. This ensures accuracy and minimizes the risk of accidentally deleting closely co-eluting peaks. <i>Note: While using both NL and ISF on MS1 data can clean the peak table more aggressively, it increases the risk of removing valid co-eluting peaks.</i><br><br>
    <b>If MS2 data is available:</b><br>
    We recommend running only the <b>In-Source Fragments</b> search, as it inherently covers neutral losses. Because MS2 fragmentation spectra provide much higher confidence (using the <b>MS2 fragment match</b> option), you can safely use an increased RT tolerance (for example, to <b>0.01 min</b>).
")),
  br(),
      div(
  style = "
    background-color: #f1e1ff;
    border-left: 5px solid #9112f3;
    padding: 10px 12px;
    margin-top: 8px;
    margin-bottom: 8px;
    border-radius: 6px;
    font-size: 18px;
    line-height: 1.45;
  ",
  HTML("
    <span style='
      color:#6f00b8;
      font-weight:700;
      font-size:18px;
    '>
    <i class='fa fa-lightbulb-o'></i> Pro tip: Additional isotope refinement
    </span><br><br>

    In the default isotope search, using <b>n = 1</b> is conservative: the algorithm first searches for the first <sup>13</sup>C isotope before grouping higher isotope peaks such as <b>M+2</b> or <b>M+3</b>. This reduces the risk of incorrectly clustering two independent compounds that are separated by approximately <b>2.0067 Da</b> or <b>3.0101 Da</b>, especially when the intermediate <b>M+1</b> peak is absent.<br><br>
This assumption usually works well because isotope peaks detected in peak tables are most commonly dominated by the <sup>13</sup>C isotope ladder. However, depending on the sample type and metabolite class, additional isotope patterns may be relevant. For example, heteroatom-containing metabolites or natural products, particularly compounds containing S, Cl, Br, Si, or multiple O atoms, may show clear <b>M+2</b> isotope peaks, while combined isotope contributions can also produce visible <b>M+3</b> peaks.<br><br>
For these cases, a more permissive isotope search can be performed by increasing the isotope order to <b>n = 2</b> and using a wider m/z tolerance, for example <b>0.015 Da</b>. A broader tolerance such as <b>0.05 Da</b>, <b>n = 3</b>, <b>0.05 min</b> should be treated as a diagnostic/refinement search and interpreted carefully.<br><br>
Both <b>Mispicked Ion Merging</b> and <b>Saturated Ion Cleaning</b> can potentially be used to detect and remove additional isotope-like signals, heteroatom isotope patterns, or misaligned peaks. For refined isotope-like artifact search, <b>Saturated Ion Cleaning</b> can be used in <b>bidirectional mode</b> with a controlled intensity ratio and adjusted parameters, for example <b>m/z tolerance = 0.05 Da</b> and <b>minimum intensity = 10,000</b>.<br><br>
Be aware that wide m/z tolerances increase the risk of incorrectly grouping unrelated coeluting compounds, such as lipid species differing only by the number of double bonds. Results from permissive isotope refinement should therefore be manually inspected.")),
  br(),
    div(
  style = "
    background-color: #f1e1ff;
    border-left: 5px solid #9112f3;
    padding: 10px 12px;
    margin-top: 8px;
    margin-bottom: 8px;
    border-radius: 6px;
    font-size: 18px;
    line-height: 1.45;
  ",
  HTML("
    <span style='
      color:#6f00b8;
      font-weight:700;
      font-size:18px;
    '>
    <i class='fa fa-lightbulb-o'></i> Pro tip: Conservative adduct grouping
    </span><br><br>
                                  We recommend using the default adduct library with <b>strict RT control</b> and preset <b>RT and m/z tolerances</b> as a starting point, adjusting the tolerances to the dataset. 
       This approach aims to balance redundancy reduction with preservation of distinct metabolites. 
       Nevertheless, distinct compounds may coelute, show highly correlated intensities, and exhibit mass differences compatible with adduct relationships. <br><br>
       Optional <b>neutral-mass (NM) consistency</b> checking provides a more conservative grouping strategy by requiring each selected family to support a shared neutral mass, which is also reported in the adduct annotation table. 
       However, this additional constraint may leave genuine redundancy unresolved when the specified adduct library connects related features only through pairwise assignments that imply different neutral masses.
       NM checking may therefore preserve both distinct metabolites and redundant ions, rather than necessarily improving assignment accuracy. <br><br>
       Alternatively, users seeking broader redundancy removal can supply a combined library of adduct and fragmentation rules, accepting a greater risk of incorrect assignments and removal of distinct metabolites. <br><br>
       Putting all together, the extent of ion species connection and removal can be optimized by adjusting threshold stringency, neutral mass and/or strict RT controls, refining the lists of considered adducts, and choosing preferred ions. 
       To facilitate this, MetaboCensoR provides a summary of all detected adducts within a dedicated table widget, allowing optimization of the adduct list based on frequency of occurrence.")),
    br(),    
    div(
  style = "
    background-color: #f1e1ff;
    border-left: 5px solid #9112f3;
    padding: 10px 12px;
    margin-top: 8px;
    margin-bottom: 8px;
    border-radius: 6px;
    font-size: 18px;
    line-height: 1.45;
  ",
  HTML("
    <span style='
      color:#6f00b8;
      font-weight:700;
      font-size:18px;
    '>
    <i class='fa fa-lightbulb-o'></i> Pro tip: Peak table annotation
    </span><br><br>
                                  You can print and download a table describing any stage of MS filtration. These tables can be used for peak annotation purposes. <br><br>
                                  Adduct statistics table shows the frequency distribution for each determined adduct type and can be used to refine Adduct list.<br><br>
                                  Adduct relationships are determined by neutral-mass calculation. Therefore, all plausible assignments are retained. Accordingly, the neutral-mass-based algorithm does not always uniquely distinguish between compatible ion-form assignments, such as singly charged, multiply charged, multimeric, and solvent/adduct-related forms. Thus, a single feature may receive several plausible annotations simultaneously 
                                  (e.g., [M+H]<sup>+</sup>, [M+2H]<sup>2+</sup>, [2M+H]<sup>+</sup>, or [M+AcN+H]<sup>+</sup>). These assignments should be considered putative and manually checked when needed, using MS1 isotope spacing to confirm charge state and MS2 spectra to support multimer- or other adduct-related assignments.
                                  If `Consistent neutral mass` option is activated - shared proposed neutral mass is reported in the adduct annotation table.")),
          
    )
    )
  }
  
  if (sec == "qc") {
    return(div(
      h3("QC Filters"),
      tags$ul(
                tags$li(
  tags$b("Labels:"),
  " choose how sample groups are assigned before QC filtering. You can check sample-label pairs matching by 'labels table'.",
  tags$br(),
  tags$b("Use labels from Blank Tab:"),
  " QC filtering inherits the labels already defined in the Blank Filters tab. ",
  tags$br(),
  tags$b("From sample names:"),
  " labels are extracted from sample column names using the selected token index and token separator. ",
  "For example: Sample name -> Orbi_Sample_A.mzML; separator: _; token index: 2; resulting label: Sample.",
  tags$br(),
  tags$b("From metadata CSV:"),
  " upload a metadata table with column names, choose the sample-name column and the column to use as Label. Rows are matched by sample name. You can also clean sample name to remove file extension, suffixes, etc.",
  tags$br(),
  tags$b("From custom CSV:"),
  " upload a one-column CSV file without a header. The number and order of labels must match the detected sample columns in the uploaded peak table.",
  tags$br(),
  tags$b("Manual editable table:"),
  " fills the label table from the current token-based labels and allows manual correction.",
  "Double-click a cell in the Label column to edit the group name.",
  tags$br(),
  "Click the button 'Fill editable ...' to update the cuttent labels after changing.",
  tags$br(),
  "To start from full raw sample names, use a token index larger than the number of available tokens; the app will fall back to the full sample name. "
),
        tags$li(tags$b("Value filters:"), " choose group for removal -> specify value(s): zeros(by counts or %) / mean / RSD / D-ratio / min -> mode of filtering (ANY/EVERY/POOLED) -> Apply value filters.",
                tags$ul(
                        tags$li(tags$b("ANY"), " - satisfies threshold in at least one of the selected groups"),
                        tags$li(tags$b("EVERY"), " - satisfies threshold in all of the selected groups"), 
                        tags$li(tags$b("POOLED"), " - calculates average values among all of the selected groups and then compares"),
                        tags$li(tags$b("Note:"), " If no group is selected, all groups are considered")
                        )),
        tags$li(tags$b("Plot values distribution:"), " is displayed and updated only after clicking the plot buttons, cutoff value on it is updated dynamically."),
        br(),
        div(class="highlight", "Note: We recommend to apply QC Filters (except zeros) after drift/batch correction, normalization, and imputation for large-scale metabolomics study, while it might make sense to apply all other filters before them."),
        br(),
        div(class="highlight", "Note: RSD calculation requires at least 2 samples per group. All-zero or all-missing features produce NA RSD and fail the RSD filter."),
        br(),
        div(class="highlight", "Note: D-ratio (%) = 100 × SD(QC) / SD(biological samples). A QC group is required and is excluded from the biological groups. At least 2 finite values are required in each SD calculation. Zero biological SD or undefined ratios fail.")
      )
    ))
  }
  
  if (sec == "peak") {
    return(div(
      h3("Peak Filters"),
      tags$ul(
        tags$li(tags$b("Overview:"), " alows to filter peaks by m/z, rt, mass defect (absolute and relative) values, or a target peak list to remove/keep."),
        tags$li(tags$b("Peak filters:"), " m/z, rt, RMD, AMD bounds, and a target peak list to remove/keep."),
        tags$li(tags$b("Filtering values:"), " filter peaks by m/z, rt, mass defect (absolute or relative) values by specifying threshold ranges for corresponding filtering value."),
        tags$li(tags$b("Target peaks to remove/keep:"), " for making a target peak list to remove or keep enter comma-separated m/z and RT pairs manually, one pair per line, or upload a CSV file. Also specify m/z and RT tolerance for matching. 'Matched target peaks' table shows features from the current peak table that match the provided target m/z and RT pairs within the selected tolerances."),
        tags$li(tags$b("Plot values distribution:"), " is displayed and updated only after clicking the plot buttons, cutoff value on it is updated dynamically.")
      ),
      div(class="highlight", "Note: optional step to filter peaks based on a priori information."),
      br(),
div(
  class = "highlight",
  tags$b("Tip: "),
  tags$span(
    style = "color:#e74c3c; font-weight:900;",
    "Target peak list; REMOVE mode — "
  ),
  "if blank samples were not processed together with experimental samples, or if the peak-picking software struggles to process blanks and experimental samples together, we recommend generating a separate peak table for blanks only. Then, m/z-RT pairs of peaks detected in blanks with reasonable intensity can be added to the target peak list and ",
  tags$b("removed"),
  " using the target peak removal mode."
),
br(),
div(
  class = "highlight",
  tags$b("Tip: "),
  tags$span(
    style = "color:#18bc9c; font-weight:900;",
    "Target peak list; KEEP mode — "
  ),
  "if you want to focus only on a specific group of features, such as target ions, with MS1/MS2 annotations, library matches, molecular networking features, or manually selected compounds, these peaks can be added to the target peak list and ",
  tags$b("retained"),
  " using the keep-only target peak mode. It also may be useful to subset from MGF file."
)
    ))
  }

  if (sec == "final") {
    return(div(
      h3("Final Summary"),
      tags$ul(
        tags$li(tags$b("Compile summary & final datasets:"), " final filtered peak table after all applied filters."),
        tags$li(tags$b("MGF filtering:"), " activated after final compile. Filters MGF file based on final filtered table. Upload the MGF file corresponding to the peak table, then specify the matching Feature ID fields. Feature/Peak ID in MGF should match with selected Feature ID in peak table. We recommend using the default columns unless you have specific requirements."),
        tags$li(tags$b("Download settings (.json):"), " export analysis settings in .json file for re-using."),
      ),
      div(class="highlight", "Note: if something looks missing in final output, check tab by tab where it was filtered."),
      br(),
      div(class="highlight", "Note: if no IDs match during MGF filtering, the app reports: 'No matching spectra were found in the MGF file'."),
      br(),
      div(class="highlight", "Note: for xcms peak table all NA values are converted to 0."),
      br(),
      div(class = "highlight",
      "Tip: examples of accessible MGF data format are provided in the ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/tree/main/Input_Examples", "GitHub", target = "_blank"),
      " repository.")
    ))
  }

  # troubleshooting
  if (sec == "trouble") {
    return(div(
    h3("Troubleshooting"),
    tags$ul(
      tags$li(tags$b("No sample columns:"), " your sample keywords don’t match sample column names."),
      tags$li(tags$b("Parsing error:"), " check selected Data table type and compatibility with examples of accessible Peak Table data formats in the ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR/tree/main/Input_Examples", "GitHub", target = "_blank", style = "color: #ffcc00; font-weight: bold;"),
      " repository."),
      tags$li(tags$b("Disconnected from the server:"), " could be caused by memory limit, try to compile and run it locally. Instructions in the ",
      tags$a(href = "https://github.com/plyush1993/MetaboCensoR", "GitHub", target = "_blank", style = "color: #ffcc00; font-weight: bold;"),
      " repository."),
      
tags$li(
  style = "text-align: left !important;",
  tags$b("Error 'subscript out of bounds' for any plot:"),
  " this can occur on local machine due to a known version mismatch between ", tags$code("ggplot2"), " and ", tags$code("plotly"), ". ",
  "You can fix this by explicitly installing matched stable versions:",    
tags$div(
  style = "position: relative; background-color: #f6f8fa; border-radius: 6px; padding: 2px 2px; margin-top: 6px; margin-bottom: 6px; border: 1px solid #d0d7de; text-align: left; direction: ltr;",
  tags$button(
    "Copy",
    style = "position: absolute; top: 4px; right: 4px; font-size: 15px; padding: 2px 2px; cursor: pointer; border-radius: 4px; border: 1px solid #d0d7de; background-color: #ffffff; color: #24292f;",
    onclick = "var codeText = document.getElementById('plotly-fix-code').innerText; var textArea = document.createElement('textarea'); textArea.value = codeText; document.body.appendChild(textArea); textArea.select(); document.execCommand('copy'); document.body.removeChild(textArea); this.innerText = 'Copied!'; setTimeout(() => this.innerText = 'Copy', 2000);"
  ),

  tags$pre(
    style = "margin: 0; background: transparent; border: none; overflow-x: auto; text-align: left; direction: ltr; line-height: 1.25;",
    tags$code(
      id = "plotly-fix-code",
      style = "font-family: monospace; font-size: 14px; color: #24292f; text-align: left; direction: ltr; display: block; white-space: pre; padding: 0; margin: 0;",
      "if (!requireNamespace(\"devtools\", quietly = TRUE)) install.packages(\"devtools\")\ndevtools::install_version(\"ggplot2\", version = \"3.4.4\", repos = \"http://cran.us.r-project.org\")\ndevtools::install_version(\"plotly\", version = \"4.10.4\", repos = \"http://cran.us.r-project.org\")"
    )
  )
)),
br(),
div(
  style = "background-color: #fff3e0; border-left: 5px solid #FF8C00; padding: 10px 12px; margin-top: 8px; margin-bottom: 8px; border-radius: 6px; font-size: 18px; line-height: 1.45;",
  HTML("
    <span style='color:#d96f00; font-weight:700; font-size:18px;'>
      <i class='fa fa-server'></i> Memory limit
    </span><br>
    The Web version of <i>MetaboCensoR</i> subject to both memory usage and credit limits.
    For large datasets or memory-intensive analyses, we recommend activating the <b>Limit table previews</b> option and running <i>MetaboCensoR</i> locally.<br>
    <a href='https://github.com/plyush1993/MetaboCensoR#launch-the-app-rocket'
       target='_blank' style='font-weight:700; color:#d96f00;'>
       Local installation instructions
    </a>
  ")
)
    )
  ))
  }
  
   # project details
   if (sec == "about") {
    return(div(
    h3("Project Details"),
    tags$ul(
      tags$li(HTML('Developed by:&nbsp;   
       <a href="https://github.com/plyush1993/" target="_blank"
          style="color:#ffcc00; font-weight:700; text-decoration:none;">
          Ivan Plyushchenko
       </a>')),
      tags$li(HTML('Publication:&nbsp;
       <a href="https://doi.org/10.64898/2026.07.02.735197" target="_blank"
          style="color:#ffcc00; font-weight:700; text-decoration:none;">
          bioRxiv
       </a>')),
      tags$li(HTML('Tutorial:&nbsp;
       <a href="https://github.com/plyush1993/MetaboCensoR/blob/main/MetaboCensoR_tutorial.pdf" target="_blank"
          style="color:#ffcc00; font-weight:700; text-decoration:none;">
          PDF
       </a>')),
      tags$li(HTML('Project Page:&nbsp;
       <a href="https://github.com/plyush1993/MetaboCensoR" target="_blank"
          style="color:#ffcc00; font-weight:700; text-decoration:none;">
          GitHub
       </a>')),
      tags$li(HTML('R functions:&nbsp;
       <a href="https://plyush1993.github.io/MetaboCensoR/index.html" target="_blank"
          style="color:#ffcc00; font-weight:700; text-decoration:none;">
          GitHub Pages
       </a>')),
      tags$li(HTML('Examples & Benchmarking:&nbsp;
       <a href="https://github.com/plyush1993/MetaboCensoR_Examples" target="_blank"
          style="color:#ffcc00; font-weight:700; text-decoration:none;">
          GitHub
       </a>')),
      tags$li(HTML('Error Report:&nbsp;
       <a href="https://github.com/plyush1993/MetaboCensoR/issues" target="_blank"
          style="color:#ffcc00; font-weight:700; text-decoration:none;">
          Issues
       </a>')),
      tags$li(
        "Contact: ",
        tags$input(
          id = "feedback_email_copy",
          type = "text",
          value = "plyushchenko.ivan@gmail.com",
          readonly = "readonly",
          style = "position:absolute; left:-9999px;"
        ),
        tags$button(
          type = "button",
          onclick = "
            var emailInput = document.getElementById('feedback_email_copy');
            emailInput.select();
            emailInput.setSelectionRange(0, 99999);
      
            try {
              var ok = document.execCommand('copy');
              if (ok) {
                this.innerHTML = '<i class=\"fa fa-check\"></i> Copied';
                var btn = this;
                setTimeout(function() {
                  btn.innerHTML = '<i class=\"fa fa-envelope\"></i>';
                }, 1500);
              } else {
                window.prompt('Copy email address:', emailInput.value);
              }
            } catch(e) {
              window.prompt('Copy email address:', emailInput.value);
            }
          ",
          style = "
            margin-left: 8px;
            border: 1px solid #ffcc00;
            border-radius: 5px;
            background: transparent;
            color: #ffcc00;
            cursor: pointer;
            font-weight: 700;
            padding: 2px 7px;
            font-size: 12px;
          ",
          tags$i(class = "fa fa-envelope"),
          " "
        )
      )
    )
    ))
    }

})

  for (id in c(
    "global_controls0",
    "blank_controls1",
    "value_groups_ui",
    "dratio_qc_group_ui",
    "blank_metadata_sample_col_ui",
    "blank_metadata_label_col_ui",
    "qc_metadata_sample_col_ui",
    "qc_metadata_label_col_ui",
    "isf_mgf_field_ui",
    "mgf_toggle_ui",
    "mgf_matching_ui"
  )) {
    outputOptions(
      output,
      id,
      suspendWhenHidden = FALSE
    )
  }
  
}

# ==============================
# Run
# ==============================
shinyApp(ui, server)