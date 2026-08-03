#!/usr/bin/env Rscript

get_script_dir <- function() {
  # Works for Rscript invocation; falls back to getwd() for interactive use.
  file_arg <- commandArgs(trailingOnly = FALSE)
  file_arg <- file_arg[grepl("^--file=", file_arg)]
  if (length(file_arg) == 1) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg), winslash = "/", mustWork = FALSE)))
  }
  getwd()
}

setup_project_libpaths <- function(lib_dir = file.path(get_script_dir(), "r_libs")) {
  dir.create(lib_dir, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(lib_dir, .libPaths()))
  invisible(lib_dir)
}

ensure_packages <- function(packages, lib_dir, repos = "https://cloud.r-project.org") {
  need_install <- character(0)
  for (pkg in names(packages)) {
    req_ver <- packages[[pkg]]
    if (!requireNamespace(pkg, quietly = TRUE)) {
      need_install <- c(need_install, pkg)
      next
    }
    if (!is.null(req_ver) && packageVersion(pkg) < req_ver) {
      need_install <- c(need_install, pkg)
    }
  }
  need_install <- unique(need_install)
  if (length(need_install) > 0) {
    install.packages(need_install, lib = lib_dir, repos = repos, quiet = TRUE)
  }
  invisible(TRUE)
}

project_lib <- setup_project_libpaths()
ensure_packages(
  packages = list(
    rlang = "1.1.7",
    readxl = NULL,
    dplyr = NULL,
    tidyr = NULL,
    ggplot2 = NULL,
    metafor = NULL,
    clubSandwich = NULL,
    stringr = NULL,
    openxlsx = NULL
  ),
  lib_dir = project_lib
)

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(metafor)
  library(clubSandwich)
  library(stringr)
  library(openxlsx)
})

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x)) y else x

clean_text_missing <- function(x) {
  x_chr <- as.character(x)
  x_chr[is.na(x)] <- NA_character_
  x_chr <- trimws(x_chr)
  x_chr <- gsub("\\s+", " ", x_chr)
  x_key <- tolower(x_chr)
  x_chr[x_key %in% c("", "na", "nan", "null", "none")] <- NA_character_
  x_chr
}

safe_make_names <- function(x) {
  x_chr <- clean_text_missing(x)
  out <- rep(NA_character_, length(x_chr))
  ok <- !is.na(x_chr)
  out[ok] <- make.names(x_chr[ok])
  out
}

clean_regime_text <- function(x) {
  x_chr <- clean_text_missing(x)
  tolower(x_chr)
}

normalize_control_regime <- function(x) {
  key <- clean_regime_text(x)
  out <- rep(NA_character_, length(key))

  out[key == "unamended"] <- "unamended"
  # Accept either source spelling, but standardize all analysis/output labels to
  # American English.
  out[key %in% c("inorganic fertiliser", "inorganic fertilizer")] <- "inorganic fertilizer"
  out[key == "organic amendment"] <- "organic amendment"
  out[key %in% c(
    "organic amendment + inorganic fertiliser",
    "organic amendment + inorganic fertilizer",
    "inorganic fertiliser + organic amendment",
    "inorganic fertilizer + organic amendment"
  )] <- "organic amendment + inorganic fertilizer"

  original <- clean_text_missing(x)
  out[is.na(out) & !is.na(original)] <- original[is.na(out) & !is.na(original)]
  out
}

normalize_treatment_regime <- function(x) {
  key <- clean_regime_text(x)
  out <- rep(NA_character_, length(key))

  out[key == "biochar"] <- "Biochar"
  out[key %in% c("biochar + oa", "biochar + organic amendment")] <- "Biochar + OA"
  out[key %in% c("biochar + fertiliser", "biochar + fertilizer", "biochar + inorganic fertiliser", "biochar + inorganic fertilizer")] <- "Biochar + fertilizer"
  out[key %in% c(
    "biochar + oa + fertiliser",
    "biochar + oa + fertilizer",
    "biochar + organic amendment + inorganic fertiliser",
    "biochar + organic amendment + inorganic fertilizer"
  )] <- "Biochar + OA + fertilizer"
  out[key == "enriched biochar"] <- "Enriched biochar"
  out[key %in% c("enriched biochar + oa", "enriched biochar + organic amendment")] <- "Enriched biochar + OA"
  out[key %in% c(
    "enriched biochar + fertiliser",
    "enriched biochar + fertilizer",
    "enriched biochar + inorganic fertiliser",
    "enriched biochar + inorganic fertilizer"
  )] <- "Enriched biochar + fertilizer"
  out[key %in% c(
    "enriched biochar + oa + fertiliser",
    "enriched biochar + oa + fertilizer",
    "enriched biochar + organic amendment + inorganic fertiliser",
    "enriched biochar + organic amendment + inorganic fertilizer"
  )] <- "Enriched biochar + OA + fertilizer"

  original <- clean_text_missing(x)
  out[is.na(out) & !is.na(original)] <- original[is.na(out) & !is.na(original)]
  out
}

is_recognized_control_regime <- function(x) {
  key <- clean_regime_text(x)
  key %in% c(
    NA_character_,
    "unamended",
    "inorganic fertiliser",
    "inorganic fertilizer",
    "organic amendment",
    "organic amendment + inorganic fertiliser",
    "organic amendment + inorganic fertilizer",
    "inorganic fertiliser + organic amendment",
    "inorganic fertilizer + organic amendment"
  )
}

is_recognized_treatment_regime <- function(x) {
  key <- clean_regime_text(x)
  key %in% c(
    NA_character_,
    "biochar",
    "biochar + oa",
    "biochar + organic amendment",
    "biochar + fertiliser",
    "biochar + fertilizer",
    "biochar + inorganic fertiliser",
    "biochar + inorganic fertilizer",
    "biochar + oa + fertiliser",
    "biochar + oa + fertilizer",
    "biochar + organic amendment + inorganic fertiliser",
    "biochar + organic amendment + inorganic fertilizer",
    "enriched biochar",
    "enriched biochar + oa",
    "enriched biochar + organic amendment",
    "enriched biochar + fertiliser",
    "enriched biochar + fertilizer",
    "enriched biochar + inorganic fertiliser",
    "enriched biochar + inorganic fertilizer",
    "enriched biochar + oa + fertiliser",
    "enriched biochar + oa + fertilizer",
    "enriched biochar + organic amendment + inorganic fertiliser",
    "enriched biochar + organic amendment + inorganic fertilizer"
  )
}

normalize_scenario_regime <- function(x) {
  scen_chr <- clean_text_missing(x)
  out <- rep(NA_character_, length(scen_chr))

  for (i in seq_along(scen_chr)) {
    if (is.na(scen_chr[i])) next
    parts <- strsplit(scen_chr[i], "\\s*->\\s*")[[1]]
    if (length(parts) != 2) {
      out[i] <- scen_chr[i]
      next
    }
    out[i] <- paste(
      normalize_control_regime(parts[1]),
      normalize_treatment_regime(parts[2]),
      sep = " -> "
    )
  }

  out
}

control_regime_has_inorg <- function(x) {
  norm <- normalize_control_regime(x)
  !is.na(norm) & norm %in% c("inorganic fertilizer", "organic amendment + inorganic fertilizer")
}

control_regime_has_org <- function(x) {
  norm <- normalize_control_regime(x)
  !is.na(norm) & norm %in% c("organic amendment", "organic amendment + inorganic fertilizer")
}

treatment_regime_has_inorg <- function(x) {
  norm <- normalize_treatment_regime(x)
  !is.na(norm) & norm %in% c(
    "Biochar + fertilizer",
    "Biochar + OA + fertilizer",
    "Enriched biochar + fertilizer",
    "Enriched biochar + OA + fertilizer"
  )
}

treatment_regime_has_org <- function(x) {
  norm <- normalize_treatment_regime(x)
  !is.na(norm) & norm %in% c(
    "Biochar + OA",
    "Biochar + OA + fertilizer",
    "Enriched biochar + OA",
    "Enriched biochar + OA + fertilizer"
  )
}

args <- commandArgs(trailingOnly = TRUE)
input_path <- args[1] %||% "meta_data_Timor_06032026.xlsx"
output_dir <- args[2] %||% "results_06032026"
sheet_name <- args[3] %||% "Sheet1"
kg_metric_col <- args[4] %||% "kg_yield_per_t_Biochar_increase_from_control"
min_k_subgroup_plots <- suppressWarnings(as.integer(args[5] %||% 10))
run_mode <- tolower(trimws(as.character(args[6] %||% "full")))
if (is.na(min_k_subgroup_plots) || min_k_subgroup_plots < 1) min_k_subgroup_plots <- 10

tables_dir  <- file.path(output_dir, "tables")
figures_dir <- file.path(output_dir, "figures")
dir.create(output_dir,  recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir,  recursive = TRUE, showWarnings = FALSE)
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
treatment_reporting_min_rows <- 10L
treatment_reporting_min_studies <- 5L

americanize_output_text <- function(x) {
  out <- as.character(x)
  replacements <- c(
    "Fertiliser" = "Fertilizer",
    "fertiliser" = "fertilizer",
    "Modelling" = "Modeling",
    "modelling" = "modeling",
    "Standardisation" = "Standardization",
    "standardisation" = "standardization",
    "Normalisation" = "Normalization",
    "normalisation" = "normalization"
  )
  for (old in names(replacements)) {
    out <- gsub(old, replacements[[old]], out, fixed = TRUE)
  }
  out
}

americanize_output_df <- function(df) {
  names(df) <- americanize_output_text(names(df))
  for (nm in names(df)) {
    if (is.factor(df[[nm]])) {
      df[[nm]] <- americanize_output_text(df[[nm]])
    } else if (is.character(df[[nm]])) {
      df[[nm]] <- americanize_output_text(df[[nm]])
    }
  }
  df
}

write_csv_safe <- function(df, path, row.names = FALSE) {
  df <- americanize_output_df(df)
  tryCatch({
    write.csv(df, path, row.names = row.names)
    invisible(path)
  }, error = function(e) {
    alt <- if (grepl("\\.csv$", path, ignore.case = TRUE)) {
      sub("\\.csv$", paste0("_NEW_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"), path, ignore.case = TRUE)
    } else {
      paste0(path, "_NEW_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
    }
    write.csv(df, alt, row.names = row.names)
    message("Could not write: ", path)
    message("Reason: ", conditionMessage(e))
    message("Wrote instead: ", alt)
    invisible(alt)
  })
}

figure_names <- list(
  subgroup = list(
    overall_unamended = "main_overall_unamended_control_subgroups",
    overall_amended = "main_overall_amended_control_subgroups",
    split_unamended = "supp_overall_plus_source_unamended_control_subgroups",
    split_amended = "supp_overall_plus_source_amended_control_subgroups"
  ),
  fig3 = list(
    overall = "main_overall_soil_pH_x_biochar_pH",
    split = "supp_overall_plus_source_soil_pH_x_biochar_pH"
  ),
  fig5 = list(
    overall = "main_overall_time_since_application",
    split = "supp_overall_plus_source_time_since_application"
  ),
  diagnostics = list(
    funnel = "main_funnel_study_aggregated.png",
    forest_overall = "supp_forest_overall_study_aggregated.png",
    influence = "supp_influence_diagnostics_study_aggregated.png",
    loo = "supp_leave_one_out_study_aggregated.png"
  )
)

message("=== Meta-analysis pipeline start ===")
message("Input workbook: ", normalizePath(input_path))
message("Sheet: ", sheet_name)
message("Outputs: ", normalizePath(output_dir))
message("Descriptive metric for subgroup plots/tables: ", kg_metric_col)
message("Subgroup effect plots: min rows per level = ", min_k_subgroup_plots)
message("Run mode: ", run_mode)

# -----------------------------
# REQUIRED COLUMNS
# -----------------------------
required_cols <- c(
  "Control_yield",
  "Treatment_yield",
  "Reps.control",
  "Reps.treatment",
  "Study_Type",
  "Study",
  "Control_regime_full",
  "Treatment_regime_full",
  "Scenario_full",
  # For manuscript subgroup figures/tables, default is *_increase_from_control.
  # Keep the plain kg_yield_per_t_Biochar column available for alternative descriptive reporting.
  "kg_yield_per_t_Biochar_increase_from_control",
  "kg_yield_per_t_Biochar"
)

dat_raw <- read_excel(input_path, sheet = sheet_name)
missing_cols <- setdiff(required_cols, names(dat_raw))
if (length(missing_cols) > 0) {
  stop(paste0("Missing required columns: ", paste(missing_cols, collapse = ", ")))
}
if (!kg_metric_col %in% names(dat_raw)) {
  stop(paste0("Requested kg_metric_col not found in workbook: ", kg_metric_col), call. = FALSE)
}

has_reference_col <- "Reference" %in% names(dat_raw)

subgroup_cols_common <- c(
  "Subgroup_Crop",
  "Subgroup_Biochar_feedstock_materials",
  "Subgroup_Biochar_pyrolysis_temperature",
  "Subgroup_Biochar_pH",
  "Subgroup_Soil_classification",
  "Subgroup_Soil_texture",
  "Subgroup_clay",
  "Subgroup_Soil_pH",
  "Subgroup_Soil_organic_C",
  "Subgroup_Soil_total_N",
  "Subgroup_Soil_CEC",
  "Subgroup_Biochar_application_rate",
  "Subgroup_N_fertiliser_rate"
)

mode_required_cols <- switch(
  run_mode,
  full = c(subgroup_cols_common, "Years since application"),
  subgroup_only = subgroup_cols_common,
  violin_only = subgroup_cols_common,
  character(0)
)
missing_mode_cols <- setdiff(unique(mode_required_cols), names(dat_raw))
if (length(missing_mode_cols) > 0) {
  stop(
    paste0(
      "Workbook missing columns required for run mode '", run_mode, "': ",
      paste(missing_mode_cols, collapse = ", ")
    ),
    call. = FALSE
  )
}

message("Loaded workbook rows: ", nrow(dat_raw), " | cols: ", ncol(dat_raw))
message("Scenario source: using canonical regime columns")
message("Subgroup treatment source: derived from Treatment_regime_full")

# -----------------------------
# Data flow logging
# -----------------------------
flow <- list()
add_flow <- function(step, n, note = "") {
  flow[[length(flow) + 1]] <<- data.frame(step = step, n = as.integer(n), note = note)
}
add_flow("raw_rows", nrow(dat_raw), "Initial rows in workbook")

# -----------------------------
# Coercion + cleaning
# -----------------------------
dat <- dat_raw %>%
  mutate(
    y_c = suppressWarnings(as.numeric(Control_yield)),
    y_t = suppressWarnings(as.numeric(Treatment_yield)),
    reps_control   = suppressWarnings(as.numeric(`Reps.control`)),
    reps_treatment = suppressWarnings(as.numeric(`Reps.treatment`)),
    Study = clean_text_missing(Study),
    Reference = if (has_reference_col) clean_text_missing(Reference) else NA_character_,
    Study_Type = clean_text_missing(Study_Type),
    Study_Type_code = safe_make_names(Study_Type),
    control_regime_full_raw = clean_text_missing(.data[["Control_regime_full"]]),
    treatment_regime_full_raw = clean_text_missing(.data[["Treatment_regime_full"]]),
    scenario_full_raw = clean_text_missing(.data[["Scenario_full"]]),
    control_regime_sheet = normalize_control_regime(control_regime_full_raw),
    treatment_regime_sheet = normalize_treatment_regime(treatment_regime_full_raw),
    scenario_sheet = normalize_scenario_regime(scenario_full_raw),
    control_inorg_fert = control_regime_has_inorg(control_regime_full_raw),
    control_org_amend = control_regime_has_org(control_regime_full_raw),
    Subgroup_Treatment = treatment_regime_sheet,
    Subgroup_Treatment_code = safe_make_names(Subgroup_Treatment),
    kg_yield_per_t_Biochar = suppressWarnings(as.numeric(kg_yield_per_t_Biochar)),
    kg_metric = suppressWarnings(as.numeric(.data[[kg_metric_col]]))
  )

unknown_control_regimes <- sort(unique(dat$control_regime_full_raw[!is_recognized_control_regime(dat$control_regime_full_raw)]))
if (length(unknown_control_regimes) > 0) {
  stop(
    paste0(
      "Unrecognized Control_regime_full values in workbook: ",
      paste(utils::head(unknown_control_regimes, 10), collapse = ", ")
    ),
    call. = FALSE
  )
}

unknown_treatment_regimes <- sort(unique(dat$treatment_regime_full_raw[!is_recognized_treatment_regime(dat$treatment_regime_full_raw)]))
if (length(unknown_treatment_regimes) > 0) {
  stop(
    paste0(
      "Unrecognized Treatment_regime_full values in workbook: ",
      paste(utils::head(unknown_treatment_regimes, 10), collapse = ", ")
    ),
    call. = FALSE
  )
}

scenario_expected <- ifelse(
  !is.na(dat$control_regime_sheet) & !is.na(dat$treatment_regime_sheet),
  paste(dat$control_regime_sheet, dat$treatment_regime_sheet, sep = " -> "),
  NA_character_
)
bad_scenario_rows <- which(
  !is.na(dat$scenario_full_raw) &
    !is.na(scenario_expected) &
    dat$scenario_sheet != scenario_expected
)
if (length(bad_scenario_rows) > 0) {
  bad_examples <- unique(dat$scenario_full_raw[bad_scenario_rows])
  stop(
    paste0(
      "Scenario_full does not match Control_regime_full/Treatment_regime_full for ",
      length(bad_scenario_rows),
      " row(s). Example values: ",
      paste(utils::head(bad_examples, 10), collapse = ", ")
    ),
    call. = FALSE
  )
}

# Keep a copy of the sheet after coercion/standardization but before the core inclusion filters.
dat_pre_core <- dat

coerce_table <- data.frame(
  column = c("Control_yield","Treatment_yield","Reps.control","Reps.treatment",kg_metric_col),
  original_na = c(
    sum(is.na(dat_raw$Control_yield)),
    sum(is.na(dat_raw$Treatment_yield)),
    sum(is.na(dat_raw$`Reps.control`)),
    sum(is.na(dat_raw$`Reps.treatment`)),
    sum(is.na(dat_raw[[kg_metric_col]]))
  ),
  after_coercion_na = c(
    sum(is.na(dat$y_c)),
    sum(is.na(dat$y_t)),
    sum(is.na(dat$reps_control)),
    sum(is.na(dat$reps_treatment)),
    sum(is.na(dat$kg_metric))
  )
)
coerce_table$added_na_from_coercion <- coerce_table$after_coercion_na - coerce_table$original_na
write_csv_safe(coerce_table, file.path(tables_dir, "numeric_coercion_checks.csv"), row.names = FALSE)
message("Wrote numeric coercion checks: ", file.path(tables_dir, "numeric_coercion_checks.csv"))

# Exclusions diagnostics (for manuscript transparency)
exclusions_df <- data.frame(
  criterion = c(
    "missing_any_key_field",
    "reps_control_lt_1",
    "reps_treatment_lt_1",
    "either_reps_lt_1"
  ),
  n = c(
    sum(
      is.na(dat$Study) | is.na(dat$Study_Type) |
        is.na(dat$y_c) | is.na(dat$y_t) |
        is.na(dat$reps_control) | is.na(dat$reps_treatment)
    ),
    sum(!is.na(dat$reps_control) & dat$reps_control < 1),
    sum(!is.na(dat$reps_treatment) & dat$reps_treatment < 1),
    sum(
      (!is.na(dat$reps_control) & dat$reps_control < 1) |
        (!is.na(dat$reps_treatment) & dat$reps_treatment < 1)
    )
  )
)
write_csv_safe(exclusions_df, file.path(tables_dir, "exclusions_diagnostics.csv"), row.names = FALSE)
message("Wrote exclusions diagnostics: ", file.path(tables_dir, "exclusions_diagnostics.csv"))

# Keep essentials; single replicates are allowed (>=1)
message("Applying core inclusion filters: non-missing + reps_control>=1 + reps_treatment>=1 ...")
dat <- dat %>%
  filter(
    !is.na(Study), !is.na(Study_Type),
    !is.na(y_c), !is.na(y_t),
    !is.na(reps_control), !is.na(reps_treatment),
    reps_control >= 1, reps_treatment >= 1
  )
add_flow("after_drop_missing_and_reps_ge1", nrow(dat), "Dropped missing key fields; kept reps >= 1")
message("Rows retained after core filters: ", nrow(dat), " (studies=", n_distinct(dat$Study), ")")

# -----------------------------
# lnRR requires positive yields.
# Define delta from data scale: delta = 0.5 * min(positive yields across control+treatment)
# Rows with both non-positive are dropped; rows with one non-positive are corrected and flagged.
# -----------------------------
pos_vals <- c(dat$y_c[dat$y_c > 0], dat$y_t[dat$y_t > 0])
if (length(pos_vals) == 0) stop("No positive yields found; cannot compute lnRR.", call. = FALSE)
delta <- 0.5 * min(pos_vals, na.rm = TRUE)

dat <- dat %>%
  mutate(
    had_nonpos = (y_c <= 0 | y_t <= 0),
    both_nonpos = (y_c <= 0 & y_t <= 0)
  ) %>%
  filter(!both_nonpos) %>%
  mutate(
    y_c_adj = ifelse(y_c <= 0, delta, y_c),
    y_t_adj = ifelse(y_t <= 0, delta, y_t),
    lnRR = log(y_t_adj / y_c_adj)
  )

add_flow("after_drop_both_nonpos", nrow(dat), "Dropped rows where both yields were <=0")
add_flow("rows_with_any_nonpos_corrected", sum(dat$had_nonpos), paste0("delta used = ", signif(delta, 6)))
message("Computed lnRR. Non-positive correction delta used: ", signif(delta, 6),
        " | rows corrected: ", sum(dat$had_nonpos))

# Factor Study_Type (study source) / Subgroup_Treatment with stable preferred ordering (if present)
st_levels <- unique(dat$Study_Type)
st_levels <- st_levels[!is.na(st_levels)]
preferred_st <- c("Journal article", "Timor-Leste")
st_levels <- c(preferred_st[preferred_st %in% st_levels], setdiff(st_levels, preferred_st))

trt_levels <- unique(dat$Subgroup_Treatment)
trt_levels <- trt_levels[!is.na(trt_levels)]
preferred_trt <- c(
  "Biochar",
  "Biochar + OA",
  "Biochar + fertilizer",
  "Biochar + OA + fertilizer",
  "Enriched biochar",
  "Enriched biochar + OA",
  "Enriched biochar + fertilizer",
  "Enriched biochar + OA + fertilizer",
  "Biochar + soil amendment"
)
trt_levels <- c(preferred_trt[preferred_trt %in% trt_levels], setdiff(trt_levels, preferred_trt))

dat <- dat %>%
  mutate(
    Study_Type = factor(Study_Type, levels = st_levels),
    Study_Type_code = safe_make_names(as.character(Study_Type)),
    Reference = ifelse(is.na(Reference) | Reference == "", Study, Reference),
    Subgroup_Treatment = factor(Subgroup_Treatment, levels = trt_levels),
    Subgroup_Treatment_code = safe_make_names(as.character(Subgroup_Treatment)),
    effect_id = row_number()
  )

add_flow("primary_rows_for_model", nrow(dat), "Rows retained for primary model (single replicates kept)")
add_flow("rows_with_any_replicate_eq_1", sum(dat$reps_control == 1 | dat$reps_treatment == 1),
         "Single replicate rows retained")
message("Rows entering lnRR modeling: ", nrow(dat), " (studies=", n_distinct(dat$Study), ")")

model_fit_cols <- c(
  "fit_method", "logLik", "deviance", "AIC", "BIC", "AICc",
  "sigma2"
)

collapse_components <- function(x, digits = 6) {
  x_num <- suppressWarnings(as.numeric(x))
  if (length(x_num) == 0 || all(is.na(x_num))) return(NA_character_)
  paste(ifelse(is.na(x_num), "NA", as.character(signif(x_num, digits))), collapse = "; ")
}

extract_model_fit_info <- function(model, preferred_method = NULL) {
  fit_method <- preferred_method %||% NA_character_
  stats_vec <- c(ll = NA_real_, dev = NA_real_, AIC = NA_real_, BIC = NA_real_, AICc = NA_real_)

  if (!is.null(model)) {
    fit_method <- fit_method %||% model[["method"]] %||% NA_character_
    fit_stats <- model[["fit.stats"]]
    if (!is.null(fit_stats)) {
      if (is.data.frame(fit_stats) || is.matrix(fit_stats)) {
        fit_method_key <- toupper(as.character(fit_method))
        if (is.na(fit_method_key) || !(fit_method_key %in% colnames(fit_stats))) {
          fit_method_key <- colnames(fit_stats)[1]
        }
        stats_vals <- as.numeric(fit_stats[, fit_method_key])
        names(stats_vals) <- rownames(fit_stats)
        stats_vec[names(stats_vals)] <- stats_vals
        fit_method <- fit_method_key
      } else if (is.numeric(fit_stats)) {
        stats_vec[names(fit_stats)] <- as.numeric(fit_stats)
      }
    }
  }

  sigma2 <- if (is.null(model)) numeric(0) else model[["sigma2"]]

  data.frame(
    fit_method = ifelse(is.na(fit_method), NA_character_, as.character(fit_method)),
    logLik = unname(stats_vec["ll"]),
    deviance = unname(stats_vec["dev"]),
    AIC = unname(stats_vec["AIC"]),
    BIC = unname(stats_vec["BIC"]),
    AICc = unname(stats_vec["AICc"]),
    sigma2 = collapse_components(sigma2),
    stringsAsFactors = FALSE
  )
}

append_model_fit_info <- function(df, model, preferred_method = NULL) {
  fit_info <- extract_model_fit_info(model, preferred_method = preferred_method)
  if (nrow(df) == 0) return(cbind(df, fit_info[FALSE, , drop = FALSE]))
  cbind(df, fit_info[rep(1, nrow(df)), , drop = FALSE])
}

# -----------------------------
# Scenario labels for "all combinations" reporting
#
# Goal:
# - Use the workbook's canonical regime columns:
#   - Control_regime_full
#   - Treatment_regime_full
#   - Scenario_full
# -----------------------------
add_combo_labels <- function(df) {
  control_regime_from_sheet <- if ("control_regime_sheet" %in% names(df)) df$control_regime_sheet else rep(NA_character_, nrow(df))
  treatment_regime_from_sheet <- if ("treatment_regime_sheet" %in% names(df)) df$treatment_regime_sheet else rep(NA_character_, nrow(df))
  scenario_from_sheet <- if ("scenario_sheet" %in% names(df)) df$scenario_sheet else rep(NA_character_, nrow(df))

  df %>%
    mutate(
      control_regime = control_regime_from_sheet,
      treatment_regime = treatment_regime_from_sheet,
      scenario = scenario_from_sheet,
      control_has_inorg = control_regime_has_inorg(control_regime),
      control_has_org = control_regime_has_org(control_regime),
      treatment_has_inorg = treatment_regime_has_inorg(treatment_regime),
      treatment_has_org = treatment_regime_has_org(treatment_regime),
      scenario_code = safe_make_names(scenario)
    )
}

dat_raw_for_combo <- add_combo_labels(dat_pre_core)
dat <- add_combo_labels(dat)

# -----------------------------
# Subgroup effect plots (dot-whisker; % change vs control)
# - Uses this dataset's subgroup columns in a compact single-panel layout.
# - Uses CR2-robust multilevel meta-regression (same engine as main script).
# - Drops subgroup levels with < min_k_subgroup_plots comparisons (default 10).
# -----------------------------
clean_group_values <- function(x) {
  x_chr <- trimws(as.character(x))
  x_chr[x_chr %in% c("", NA_character_)] <- NA_character_

  # Normalize common "missing" spellings that appear in spreadsheets.
  x_key <- tolower(gsub("[^a-z0-9]+", "", x_chr))
  missing_keys <- c("na", "nan", "null", "none", "nana")
  x_chr[x_key %in% missing_keys] <- NA_character_
  x_chr
}

animal_waste_feedstock_level <- "Animal wastes"

add_clean_feedstock <- function(df) {
  if (!"Subgroup_Biochar_feedstock_materials" %in% names(df)) {
    df$feedstock_clean <- NA_character_
    return(df)
  }

  df %>%
    mutate(feedstock_clean = clean_group_values(.data[["Subgroup_Biochar_feedstock_materials"]]))
}

exclude_animal_waste_feedstock <- function(df) {
  if (!"feedstock_clean" %in% names(df)) df <- add_clean_feedstock(df)
  df %>% filter(is.na(feedstock_clean) | feedstock_clean != animal_waste_feedstock_level)
}

dat <- add_clean_feedstock(dat)
dat_primary_source <- exclude_animal_waste_feedstock(dat)

animal_waste_primary_counts <- bind_rows(
  dat %>%
    mutate(analysis_dataset = "animal_wastes_included"),
  dat_primary_source %>%
    mutate(analysis_dataset = "animal_wastes_excluded")
) %>%
  group_by(analysis_dataset, Study_Type) %>%
  summarise(
    rows = n(),
    studies = n_distinct(Study),
    animal_waste_rows = sum(feedstock_clean == animal_waste_feedstock_level, na.rm = TRUE),
    animal_waste_studies = n_distinct(Study[feedstock_clean == animal_waste_feedstock_level]),
    .groups = "drop"
  ) %>%
  arrange(analysis_dataset, Study_Type)

write_csv_safe(
  animal_waste_primary_counts,
  file.path(tables_dir, "animal_waste_primary_source_dataset_counts.csv"),
  row.names = FALSE
)
message(
  "Primary Journal article vs Timor-Leste comparisons exclude feedstock == '",
  animal_waste_feedstock_level,
  "' (rows retained=",
  nrow(dat_primary_source),
  "; rows excluded=",
  nrow(dat) - nrow(dat_primary_source),
  ")."
)

format_range_en_dash <- function(x) {
  x_chr <- as.character(x)
  x_chr[is.na(x)] <- NA_character_
  gsub("(?<=\\d)\\s*-\\s*(?=\\d)", "\u2013", x_chr, perl = TRUE)
}

display_group_label <- function(x) {
  x_chr <- as.character(x)
  x_chr[is.na(x)] <- NA_character_

  label_map <- c(
    "Fruit or veg" = "Fruit or vegetables",
    "BC" = "Biochar",
    "BC + F" = "Biochar + fertilizer",
    "BC + OA" = "Biochar + organic amendment",
    "BC + OA + F" = "Biochar + organic amendment + fertilizer",
    "Biochar + OA" = "Biochar + organic amendment",
    "Biochar + OA + fertilizer" = "Biochar + organic amendment + fertilizer",
    "Biochar + OA + fertiliser" = "Biochar + organic amendment + fertilizer",
    "Enriched biochar + OA" = "Enriched biochar + organic amendment",
    "Enriched biochar + OA + fertilizer" = "Enriched biochar + organic amendment + fertilizer",
    "Enriched biochar + OA + fertiliser" = "Enriched biochar + organic amendment + fertilizer"
  )

  matched <- !is.na(x_chr) & x_chr %in% names(label_map)
  x_chr[matched] <- unname(label_map[x_chr[matched]])
  format_range_en_dash(x_chr)
}

display_variable_label <- function(label = NULL, group_col = NULL) {
  mapped <- switch(
    group_col %||% "",
    "Subgroup_Crop" = "Crop type",
    "Subgroup_Biochar_feedstock_materials" = "Biochar feedstock material",
    "Subgroup_Biochar_pyrolysis_temperature" = "Biochar pyrolysis temperature (\u00b0C)",
    "Subgroup_Biochar_pH" = "Biochar pH",
    "Subgroup_Soil_classification" = "Soil classification",
    "Subgroup_Soil_texture" = "Soil texture",
    "Subgroup_clay" = "Clay content (%)",
    "Subgroup_Soil_pH" = "Soil pH",
    "Subgroup_Soil_organic_C" = "Soil organic carbon (%)",
    "Subgroup_Soil_total_N" = "Soil total nitrogen (%)",
    "Subgroup_Soil_CEC" = "Soil cation exchange capacity (cmol kg\u207b\u00b9)",
    "Subgroup_Treatment" = "Treatment",
    "Subgroup_Biochar_application_rate" = "Biochar application rate (t ha\u207b\u00b9)",
    "Subgroup_N_fertiliser_rate" = "Nitrogen fertilizer rate (kg N ha\u207b\u00b9)",
    NULL
  )

  if (is.null(mapped)) {
    label_map <- c(
      "Crops" = "Crop type",
      "Feedstock" = "Biochar feedstock material",
      "Pyrolysis temperature" = "Biochar pyrolysis temperature (\u00b0C)",
      "Biochar pH" = "Biochar pH",
      "Soil classification" = "Soil classification",
      "Soil texture" = "Soil texture",
      "Clay content" = "Clay content (%)",
      "Soil pH" = "Soil pH",
      "Soil organic C" = "Soil organic carbon (%)",
      "Soil total N" = "Soil total nitrogen (%)",
      "Soil CEC" = "Soil cation exchange capacity (cmol kg\u207b\u00b9)",
      "Treatments" = "Treatment",
      "Treatment" = "Treatment",
      "Biochar application rate" = "Biochar application rate (t ha\u207b\u00b9)",
      "N fertilizer rate" = "Nitrogen fertilizer rate (kg N ha\u207b\u00b9)",
      "N fertiliser rate" = "Nitrogen fertilizer rate (kg N ha\u207b\u00b9)"
    )
    mapped <- unname(label_map[label %||% ""])
  }

  mapped %||% label %||% group_col
}

quote_plotmath_text <- function(text) {
  sprintf("\"%s\"", gsub("([\"\\\\])", "\\\\\\1", text))
}

display_variable_label_plotmath <- function(label = NULL, group_col = NULL) {
  mapped <- switch(
    group_col %||% "",
    "Subgroup_Soil_pH" = "\"Soil pH\"",
    "Subgroup_Soil_CEC" = "\"Soil cation exchange capacity (cmol \"*kg^{-1}*\")\"",
    "Subgroup_Biochar_application_rate" = "\"Biochar application rate (\"*t~ha^{-1}*\")\"",
    "Subgroup_N_fertiliser_rate" = "\"Nitrogen fertilizer rate (\"*kg~N~ha^{-1}*\")\"",
    NULL
  )

  if (is.null(mapped)) {
    mapped <- switch(
      label %||% "",
      "Soil pH" = "\"Soil pH\"",
      "Soil CEC" = "\"Soil cation exchange capacity (cmol \"*kg^{-1}*\")\"",
      "Biochar application rate" = "\"Biochar application rate (\"*t~ha^{-1}*\")\"",
      "N fertilizer rate" = "\"Nitrogen fertilizer rate (\"*kg~N~ha^{-1}*\")\"",
      "N fertiliser rate" = "\"Nitrogen fertilizer rate (\"*kg~N~ha^{-1}*\")\"",
      NULL
    )
  }

  if (is.null(mapped)) {
    mapped <- quote_plotmath_text(display_variable_label(label = label, group_col = group_col))
  }

  mapped
}

effect_axis_breaks <- function(limits, step = 50) {
  if (any(!is.finite(limits))) {
    return(scales::pretty_breaks(n = 7)(limits))
  }

  lower <- floor(limits[1] / step) * step
  upper <- ceiling(limits[2] / step) * step
  seq(lower, upper, by = step)
}

fit_group_terms <- function(df, group_col, CV, subset_name, model_tag, min_k_level) {
  if (!group_col %in% names(df)) {
    return(data.frame())
  }

  use <- df %>%
    mutate(group_raw = clean_group_values(.data[[group_col]])) %>%
    filter(!is.na(group_raw))

  if (nrow(use) == 0) return(data.frame())

  counts <- use %>%
    group_by(group_raw) %>%
    summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop") %>%
    filter(rows_group >= min_k_level)

  if (nrow(counts) == 0) return(data.frame())

  # Stable level order: as they appear in data (after filtering), then by rows desc within variable.
  counts <- counts %>%
    mutate(group_raw = as.character(group_raw)) %>%
    arrange(desc(rows_group), group_raw)

  use <- use %>%
    filter(group_raw %in% counts$group_raw) %>%
    mutate(
      group_code = factor(make.names(group_raw), levels = unique(make.names(counts$group_raw)))
    )

  # If only one group level remains, rma.mv/model.matrix can fail with:
  # "contrasts can be applied only to factors with 2 or more levels".
  # In that case, fit an intercept-only model and report it as that single level.
  if (nlevels(use$group_code) < 2) {
    only_raw <- counts$group_raw[1]
    only_counts <- counts %>% filter(group_raw == only_raw) %>% slice(1)
    res1 <- fit_mv(use, CV, mods = ~ 1)
    tab1 <- cr2_terms(res1, subset_name, paste0(model_tag, "_single_level"), CV)
    if (nrow(tab1) == 0) return(data.frame())
    return(tab1 %>%
      mutate(
        group_col = group_col,
        group_raw = only_raw,
        rows_group = only_counts$rows_group,
        studies_group = only_counts$studies_group
      ) %>%
      select(
        subset, model, CV,
        group_col, group_raw, rows_group, studies_group,
        lnRR, SE_CR2, df, p_Satt, ci.lb, ci.ub, pct, pct.lb, pct.ub,
        all_of(model_fit_cols),
        note
      ))
  }

  res <- fit_mv(use, CV, mods = ~ 0 + group_code)
  tab <- cr2_terms(res, subset_name, model_tag, CV) %>%
    mutate(group_code = sub("^group_code", "", term))

  lookup <- counts %>%
    transmute(group_raw, group_code = make.names(group_raw))

  tab %>%
    left_join(lookup, by = "group_code") %>%
    left_join(counts, by = "group_raw") %>%
    mutate(
      group_col = group_col
    ) %>%
    select(
      subset, model, CV,
      group_col, group_raw, rows_group, studies_group,
      lnRR, SE_CR2, df, p_Satt, ci.lb, ci.ub, pct, pct.lb, pct.ub,
      all_of(model_fit_cols),
      note
    )
}

fit_overall_term <- function(df, CV, subset_name) {
  res <- fit_mv(df, CV, mods = ~ 1)
  tab <- cr2_terms(res, subset_name, "overall_intercept_only", CV)
  tab
}

ordered_subgroup_levels <- function(group_col, observed_levels = NULL) {
  level_map <- list(
    Subgroup_Soil_classification = c("Ultisol", "Luvisol", "Acrisol", "Ferralsol", "Vertisol", "Other"),
    Subgroup_Soil_texture = c("Sand", "Loam", "Clay"),
    Subgroup_clay = c("<15", "15-30", "30-50", ">50"),
    Subgroup_Soil_pH = c("<4.5", "4.5-5.5", "5.5-7.5", "7.5-8.5", ">8.5"),
    Subgroup_Soil_organic_C = c("<1", "1-4", ">4"),
    Subgroup_Soil_total_N = c("<0.1", "0.1-0.2", ">0.2"),
    Subgroup_Soil_CEC = c("<10", "10-25", "25-50", ">50"),
    Subgroup_Biochar_feedstock_materials = c("Ligneous", "Cereal residues", "Animal wastes", "Other"),
    Subgroup_Biochar_pyrolysis_temperature = c("<400", "400-500", "500-600", "600-800"),
    Subgroup_Biochar_pH = c("<8", "8-9", ">9"),
    Subgroup_Biochar_application_rate = c("<5", "5-10", "10-20", ">20"),
    Subgroup_N_fertiliser_rate = c("0", "<100", "100-200", ">200"),
    Subgroup_Crop = c("Cereals", "Fruit or veg", "Legumes", "Tuber or root", "Grass"),
    Subgroup_Treatment = c("BC", "BC + F", "BC + OA", "BC + OA + F", "Biochar", "Biochar + soil amendment", "Enriched biochar")
  )

  base_levels <- level_map[[group_col]]
  if (is.null(base_levels)) {
    base_levels <- sort(unique(as.character(observed_levels)))
  }

  if (is.null(observed_levels)) {
    return(base_levels)
  }

  observed_levels <- unique(as.character(observed_levels))
  extras <- setdiff(observed_levels, base_levels)
  c(intersect(base_levels, observed_levels), sort(extras))
}

make_subgroup_effect_plot <- function(df, subset_name, title, out_basename, CV, min_k_level, specs, split_series = TRUE) {
  # Split by study source (Journal article vs Timor-Leste) plus pooled overall.
  series_levels <- c("Overall", "Journal article", "Timor-Leste")
  series_colors <- c("Overall" = "black", "Journal article" = "#2C7FB8", "Timor-Leste" = "#2CA25F")
  series_offsets <- c("Overall" = 0.00, "Journal article" = -0.18, "Timor-Leste" = 0.18)

  rows_total <- nrow(df)
  studies_total <- n_distinct(df$Study)

  spec_df <- data.frame(
    spec_order = seq_along(specs),
    supergroup = vapply(specs, function(x) x$supergroup, character(1)),
    variable_label = vapply(specs, function(x) x$label, character(1)),
    group_col = vapply(specs, function(x) x$col, character(1)),
    stringsAsFactors = FALSE
  )

  subgroup_reporting_thresholds <- function(group_col) {
    if (identical(group_col, "Subgroup_Treatment")) {
      return(list(
        min_rows = max(as.integer(min_k_level), treatment_reporting_min_rows),
        min_studies = treatment_reporting_min_studies
      ))
    }
    list(
      min_rows = as.integer(min_k_level),
      min_studies = 1L
    )
  }

  # Determine eligible subgroup levels based on pooled data (keeps rows stable across split series).
  get_eligible_levels <- function(df0, group_col, min_k) {
    if (!group_col %in% names(df0)) {
      return(data.frame(group_raw = character(0), rows_group = integer(0), studies_group = integer(0)))
    }
    thresholds <- subgroup_reporting_thresholds(group_col)
    counts <- df0 %>%
      mutate(group_raw = clean_group_values(.data[[group_col]])) %>%
      filter(!is.na(group_raw)) %>%
      group_by(group_raw) %>%
      summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop") %>%
      filter(rows_group >= thresholds$min_rows, studies_group >= thresholds$min_studies)

    if (nrow(counts) == 0) {
      return(counts)
    }

    lvl_order <- ordered_subgroup_levels(group_col, counts$group_raw)
    counts %>%
      mutate(group_raw = factor(group_raw, levels = lvl_order)) %>%
      arrange(group_raw) %>%
      mutate(group_raw = as.character(group_raw))
  }

  # Effect sizes by subgroup x series computed as intercept-only within each level.
  # This makes the "Overall" point for a level match Journal when Timor has no data for that level.
  fit_intercept_effect <- function(df_in, model_name, min_rows_report = 2L, min_studies_report = 1L) {
    use <- df_in %>%
      filter(
        !is.na(lnRR), is.finite(lnRR),
        !is.na(reps_control), !is.na(reps_treatment),
        reps_control > 0, reps_treatment > 0
      ) %>%
      mutate(vi = (CV^2) * (1 / reps_treatment + 1 / reps_control)) %>%
      filter(is.finite(vi) & vi > 0)

    k_rows <- nrow(use)
    k_studies <- n_distinct(use$Study)
    if (k_rows < min_rows_report || k_studies < min_studies_report) {
      return(data.frame(
        subset = subset_name, model = model_name, CV = CV,
        lnRR = NA_real_, SE = NA_real_, df = NA_real_, p = NA_real_,
        ci.lb = NA_real_, ci.ub = NA_real_,
        pct = NA_real_, pct.lb = NA_real_, pct.ub = NA_real_,
        rows = k_rows, studies = k_studies,
        note = paste0(
          "Below reporting threshold: rows>=", min_rows_report,
          ", studies>=", min_studies_report
        ),
        stringsAsFactors = FALSE
      ))
    }

    # Prefer CR2 when it's estimable (enough rows/studies), otherwise fall back to model-based SE.
    if (k_rows >= 10 && k_studies >= 5) {
      res <- fit_mv(use, CV, mods = ~ 1)
      if (!is.null(res$model) && !is.null(res$cr2)) {
        ct <- as.data.frame(res$cr2)
        beta <- as.numeric(ct$beta[1])
        se <- as.numeric(ct$SE[1])
        df_t <- as.numeric(ct$df[1])
        p_t <- as.numeric(ct$p_Satt[1])
        crit <- ifelse(!is.na(df_t) & df_t > 0, qt(0.975, df_t), 1.96)
        ci.lb <- beta - crit * se
        ci.ub <- beta + crit * se
        return(data.frame(
          subset = subset_name, model = model_name, CV = CV,
          lnRR = beta, SE = se, df = df_t, p = p_t,
          ci.lb = ci.lb, ci.ub = ci.ub,
          pct = (exp(beta) - 1) * 100,
          pct.lb = (exp(ci.lb) - 1) * 100,
          pct.ub = (exp(ci.ub) - 1) * 100,
          rows = k_rows, studies = k_studies,
          note = "OK_CR2",
          stringsAsFactors = FALSE
        ))
      }
    }

    # Fallback: model-based SE (no CR2).
    fit <- tryCatch({
      if (k_studies >= 2) {
        rma.mv(yi = lnRR, V = vi, mods = ~ 1, random = ~ 1 | Study/effect_id, method = "REML", data = use)
      } else {
        rma(yi = lnRR, vi = vi, method = "REML", data = use)
      }
    }, error = function(e) e)

    if (inherits(fit, "error")) {
      return(data.frame(
        subset = subset_name, model = model_name, CV = CV,
        lnRR = NA_real_, SE = NA_real_, df = NA_real_, p = NA_real_,
        ci.lb = NA_real_, ci.ub = NA_real_,
        pct = NA_real_, pct.lb = NA_real_, pct.ub = NA_real_,
        rows = k_rows, studies = k_studies,
        note = paste0("Model failed: ", fit$message),
        stringsAsFactors = FALSE
      ))
    }

    beta <- as.numeric(coef(fit)[1])
    se <- as.numeric(sqrt(vcov(fit)[1, 1]))
    ci.lb <- beta - 1.96 * se
    ci.ub <- beta + 1.96 * se
    p <- tryCatch(as.numeric(summary(fit)$pval[1]), error = function(e) NA_real_)
    df_t <- NA_real_
    data.frame(
      subset = subset_name, model = model_name, CV = CV,
      lnRR = beta, SE = se, df = df_t, p = p,
      ci.lb = ci.lb, ci.ub = ci.ub,
      pct = (exp(beta) - 1) * 100,
      pct.lb = (exp(ci.lb) - 1) * 100,
      pct.ub = (exp(ci.ub) - 1) * 100,
      rows = k_rows, studies = k_studies,
      note = "OK_model_based",
      stringsAsFactors = FALSE
    )
  }

  tabs <- list()
  for (sp in specs) {
    eligible_df <- get_eligible_levels(df, sp$col, min_k_level)
    if (nrow(eligible_df) == 0) next
    thresholds <- subgroup_reporting_thresholds(sp$col)

    d_all <- df %>% mutate(.tmp_group = clean_group_values(.data[[sp$col]]))

    for (i in seq_len(nrow(eligible_df))) {
      lvl <- eligible_df$group_raw[i]
      rows_group <- eligible_df$rows_group[i]
      studies_group <- eligible_df$studies_group[i]

      d_lvl <- d_all %>% filter(.tmp_group == lvl)

      # Overall within-level
      tab_over <- fit_intercept_effect(
        d_lvl,
        paste0("within_level_intercept_only_", sp$col, "_overall"),
        min_rows_report = thresholds$min_rows,
        min_studies_report = thresholds$min_studies
      )
      if (!startsWith(tab_over$note[1], "OK")) next
      tabs[[length(tabs) + 1]] <- data.frame(
        subset = subset_name,
        model = tab_over$model[1],
        CV = CV,
        group_col = sp$col,
        group_raw = lvl,
        rows_group = rows_group,
        studies_group = studies_group,
        lnRR = tab_over$lnRR[1],
        SE_CR2 = tab_over$SE[1],
        df = tab_over$df[1],
        p_Satt = tab_over$p[1],
        ci.lb = tab_over$ci.lb[1],
        ci.ub = tab_over$ci.ub[1],
        pct = tab_over$pct[1],
        pct.lb = tab_over$pct.lb[1],
        pct.ub = tab_over$pct.ub[1],
        note = tab_over$note[1],
        series = "Overall",
        supergroup = sp$supergroup,
        variable_label = sp$label,
        stringsAsFactors = FALSE
      )

      if (isTRUE(split_series)) {
        for (st in c("Journal article", "Timor-Leste")) {
          d_lvl_st <- d_lvl %>% filter(Study_Type == st)
          tab_st <- fit_intercept_effect(
            d_lvl_st,
            paste0("within_level_intercept_only_", sp$col, "_", make.names(st)),
            min_rows_report = thresholds$min_rows,
            min_studies_report = thresholds$min_studies
          )
          if (!startsWith(tab_st$note[1], "OK")) next
          tabs[[length(tabs) + 1]] <- data.frame(
            subset = subset_name,
            model = tab_st$model[1],
            CV = CV,
            group_col = sp$col,
            group_raw = lvl,
            rows_group = rows_group,
            studies_group = studies_group,
            lnRR = tab_st$lnRR[1],
            SE_CR2 = tab_st$SE[1],
            df = tab_st$df[1],
            p_Satt = tab_st$p[1],
            ci.lb = tab_st$ci.lb[1],
            ci.ub = tab_st$ci.ub[1],
            pct = tab_st$pct[1],
            pct.lb = tab_st$pct.lb[1],
            pct.ub = tab_st$pct.ub[1],
            note = tab_st$note[1],
            series = st,
            supergroup = sp$supergroup,
            variable_label = sp$label,
            stringsAsFactors = FALSE
          )
        }
      }
    }
  }

  eff <- bind_rows(tabs)
  if (nrow(eff) == 0) {
    message("Subgroup effect plot skipped (no subgroup results): ", out_basename)
    return(invisible(NULL))
  }

  eff_out <- eff %>%
    mutate(
      level_label = paste0(display_group_label(group_raw), " (", rows_group, ")")
    ) %>%
    left_join(spec_df, by = c("supergroup", "variable_label", "group_col"))

  write_csv_safe(eff_out, file.path(tables_dir, paste0(out_basename, "_effect_sizes.csv")), row.names = FALSE)

  # Build plotting rows with headers + separators (single panel).
  spec_present <- spec_df %>%
    semi_join(eff_out %>% filter(series == "Overall") %>% distinct(spec_order), by = "spec_order") %>%
    arrange(spec_order)

  plot_rows <- list()
  add_row <- function(label, row_kind, row_key = NA_character_, is_header, pct, pct.lb, pct.ub,
                      sep_after = FALSE, sep_type = NA_character_, label_parse = FALSE) {
    plot_rows[[length(plot_rows) + 1]] <<- data.frame(
      label = label,
      row_kind = row_kind,
      row_key = row_key,
      is_header = is_header,
      pct = pct,
      pct.lb = pct.lb,
      pct.ub = pct.ub,
      sep_after = sep_after,
      sep_type = sep_type,
      label_parse = label_parse,
      stringsAsFactors = FALSE
    )
  }

  add_row(
    label = paste0("Mean effect size (", rows_total, "; studies=", studies_total, ")"),
    row_kind = "overall",
    row_key = "overall",
    is_header = FALSE,
    pct = NA_real_,
    pct.lb = NA_real_,
    pct.ub = NA_real_,
    sep_after = TRUE,
    sep_type = "supergroup"
  )

  super_levels <- unique(spec_present$supergroup)
  for (super in super_levels) {
    vars <- spec_present %>% filter(supergroup == super)
    if (nrow(vars) == 0) next

    add_row(
      label = super,
      row_kind = "supergroup_header",
      row_key = NA_character_,
      is_header = TRUE,
      pct = NA_real_, pct.lb = NA_real_, pct.ub = NA_real_
    )

    for (j in seq_len(nrow(vars))) {
      sp <- vars[j, ]
      lvl <- eff_out %>%
        filter(series == "Overall", spec_order == sp$spec_order) %>%
        transmute(
          label = paste0("   ", level_label),
          row_key = paste0("level|", group_col, "|", group_raw),
          row_kind = "level",
          is_header = FALSE,
          pct = NA_real_,
          pct.lb = NA_real_,
          pct.ub = NA_real_
        )
      if (nrow(lvl) == 0) next

      # Avoid duplicate heading like "Crops" then "Crops".
      if (!identical(sp$variable_label, sp$supergroup)) {
        add_row(
          label = display_variable_label(label = sp$variable_label, group_col = sp$group_col),
          row_kind = "variable_header",
          row_key = NA_character_,
          is_header = TRUE,
          pct = NA_real_, pct.lb = NA_real_, pct.ub = NA_real_,
          label_parse = FALSE
        )
      }

      # Append levels; mark last level with separator.
      is_last_var_in_super <- j == nrow(vars)
      for (k in seq_len(nrow(lvl))) {
        is_last_level <- k == nrow(lvl)
        add_row(
          label = lvl$label[k],
          row_kind = "level",
          row_key = lvl$row_key[k],
          is_header = FALSE,
          pct = lvl$pct[k],
          pct.lb = lvl$pct.lb[k],
          pct.ub = lvl$pct.ub[k],
          sep_after = is_last_level,
          sep_type = if (is_last_level) ifelse(is_last_var_in_super, "supergroup", "variable") else NA_character_
        )
      }
    }
  }

  plot_df <- bind_rows(plot_rows) %>%
    mutate(
      row_id = sprintf("r%04d", seq_len(n())),
      y = factor(row_id, levels = rev(row_id)),
      y_num = as.numeric(y)
    )

  # (Optional separators removed per plotting request.)

  # Point data for each row_id (overall row + level rows), split by series.
  overall_terms <- list()
  overall_all <- fit_overall_term(df, CV, subset_name)
  if (nrow(overall_all) > 0) {
    overall_all$series <- "Overall"
    overall_terms[[length(overall_terms) + 1]] <- overall_all
  }
  if (isTRUE(split_series)) {
    for (st in c("Journal article", "Timor-Leste")) {
      d_st <- df %>% filter(Study_Type == st)
      if (nrow(d_st) == 0) next
      tab_st <- fit_overall_term(d_st, CV, subset_name)
      if (nrow(tab_st) == 0) next
      tab_st$series <- st
      overall_terms[[length(overall_terms) + 1]] <- tab_st
    }
  }
  overall_terms <- bind_rows(overall_terms)

  points_overall <- overall_terms %>%
    transmute(
      row_kind = "overall",
      row_key = "overall",
      series,
      pct, pct.lb, pct.ub
    )

  points_levels <- eff_out %>%
    filter(!is.na(group_raw), !is.na(spec_order)) %>%
    transmute(
      row_kind = "level",
      row_key = paste0("level|", group_col, "|", group_raw),
      series,
      pct, pct.lb, pct.ub
    )

  row_map2 <- plot_df %>%
    filter(!is.na(row_key) & row_key != "") %>%
    select(row_id, y_num, row_key)

  points_df <- bind_rows(points_overall, points_levels) %>%
    left_join(row_map2, by = "row_key") %>%
    filter(!is.na(row_id), series %in% series_levels)

  # Set x limits based on all series points and 0.
  # Keep small padding and avoid hard-coding a large negative lower bound,
  # which can create unnecessary empty space in exported figures.
  x_rng <- range(c(points_df$pct.lb, points_df$pct.ub, 0), na.rm = TRUE)
  span <- diff(x_rng)
  if (!is.finite(span) || span <= 0) span <- 1
  x_pad <- 0.03 * span
  x_lim <- c(x_rng[1] - x_pad, x_rng[2] + x_pad)
  x_lim[1] <- floor(x_lim[1] / 50) * 50
  x_lim[2] <- ceiling(x_lim[2] / 50) * 50 + 20
  if (x_lim[2] <= x_lim[1]) x_lim[2] <- x_lim[1] + 70
  label_gutter <- 8
  x_label <- x_lim[1] - label_gutter

  n_y <- nlevels(plot_df$y)
  h <- max(7, min(22, 0.22 * n_y + 3))

  plot_df <- plot_df %>%
    mutate(
      label_fontface = case_when(
        row_kind %in% c("supergroup_header") ~ "bold",
        row_kind %in% c("variable_header") ~ "bold",
        TRUE ~ "plain"
      ),
      label_size = case_when(
        row_kind %in% c("supergroup_header") ~ 6.0,
        row_kind %in% c("variable_header") ~ 5.4,
        TRUE ~ 4.8
      )
    )

  points_df <- points_df %>%
    mutate(
      y_plot = y_num + if (isTRUE(split_series)) unname(series_offsets[series]) else 0,
      series = factor(series, levels = series_levels)
    )

  p <- ggplot() +
    geom_vline(xintercept = 0, color = "red3", linetype = "dotted", linewidth = 0.7) +
    geom_text(
      data = plot_df %>% filter(!label_parse),
      aes(y = y_num, label = label, fontface = label_fontface, size = label_size),
      x = x_label,
      hjust = 1,
      vjust = 0.5
    ) +
    geom_text(
      data = plot_df %>% filter(label_parse),
      aes(y = y_num, label = label, fontface = label_fontface, size = label_size),
      x = x_label,
      hjust = 1,
      vjust = 0.5,
      parse = TRUE
    ) +
    geom_pointrange(
      data = points_df,
      aes(x = pct, y = y_plot, xmin = pct.lb, xmax = pct.ub, color = series),
      linewidth = 0.35
    ) +
    geom_point(
      data = points_df,
      aes(x = pct, y = y_plot, color = series),
      size = 1.6
    ) +
    scale_color_manual(values = series_colors, drop = FALSE) +
    scale_x_continuous(
      expand = expansion(mult = 0, add = 0),
      breaks = effect_axis_breaks
    ) +
    coord_cartesian(xlim = x_lim, ylim = c(0.78, max(plot_df$y_num) + 0.22), clip = "off") +
    labs(
      x = "Change in crop yield relative to control (%)",
      y = NULL,
      color = NULL
    ) +
    theme_classic(base_size = 16) +
    theme(
      axis.ticks = element_blank(),
      axis.text.y = element_blank(),
      axis.text.x = element_text(size = 13),
      axis.title.x = element_text(size = 15),
      legend.position = if (isTRUE(split_series)) "bottom" else "none",
      legend.direction = "horizontal",
      legend.text = element_text(size = 13),
      plot.margin = margin(4, 10, 4, 336)
    ) +
    scale_size_identity()

  png_path <- file.path(figures_dir, paste0(out_basename, ".png"))
  pdf_path <- file.path(figures_dir, paste0(out_basename, ".pdf"))
  ggsave(png_path, p, width = 12.5, height = h, dpi = 300)
  ggsave(pdf_path, p, width = 12.5, height = h, device = "pdf")
  message("Wrote subgroup effect plot: ", png_path)
  message("Wrote subgroup effect plot: ", pdf_path)
  invisible(list(plot = p, effects = eff_out, overall = overall_terms))
}

estimate_intercept_effect <- function(df, CV) {
  use <- df %>%
    filter(
      !is.na(lnRR), is.finite(lnRR),
      !is.na(reps_control), !is.na(reps_treatment),
      reps_control > 0, reps_treatment > 0
    ) %>%
    mutate(vi = (CV^2) * (1 / reps_treatment + 1 / reps_control)) %>%
    filter(is.finite(vi) & vi > 0)

  k_rows <- nrow(use)
  k_studies <- n_distinct(use$Study)
  if (k_rows < 2) {
    return(append_model_fit_info(
      data.frame(
        lnRR = NA_real_, SE = NA_real_, df = NA_real_, p_Satt = NA_real_, ci.lb = NA_real_, ci.ub = NA_real_,
        pct = NA_real_, pct.lb = NA_real_, pct.ub = NA_real_,
        rows = k_rows, studies = k_studies, note = "Insufficient rows",
        stringsAsFactors = FALSE
      ),
      model = NULL,
      preferred_method = "REML"
    ))
  }

  # Prefer CR2 inference when estimable; otherwise fall back to model-based CI.
  if (k_rows >= 10 && k_studies >= 5) {
    fit_cr2 <- tryCatch(
      rma.mv(yi = lnRR, V = vi, mods = ~ 1, random = ~ 1 | Study/effect_id, method = "REML", data = use),
      error = function(e) e
    )
    if (!inherits(fit_cr2, "error")) {
      ct <- tryCatch(
        coef_test(fit_cr2, vcov = "CR2", cluster = use$Study),
        error = function(e) e
      )
      if (!inherits(ct, "error")) {
        ct_df <- as.data.frame(ct)
        term_names <- rownames(ct_df)
        idx <- which(term_names %in% c("(Intercept)", "intrcpt"))
        if (length(idx) == 0) idx <- 1
        beta <- as.numeric(ct_df$beta[idx[1]])
        se <- as.numeric(ct_df$SE[idx[1]])
        df_t <- as.numeric(ct_df$df[idx[1]])
        p_t <- as.numeric(ct_df$p_Satt[idx[1]])
        crit <- ifelse(!is.na(df_t) && is.finite(df_t) && df_t > 0, qt(0.975, df_t), NA_real_)
        ci.lb <- beta - crit * se
        ci.ub <- beta + crit * se
        return(append_model_fit_info(
          data.frame(
            lnRR = beta, SE = se, df = df_t, p_Satt = p_t, ci.lb = ci.lb, ci.ub = ci.ub,
            pct = (exp(beta) - 1) * 100,
            pct.lb = (exp(ci.lb) - 1) * 100,
            pct.ub = (exp(ci.ub) - 1) * 100,
            rows = k_rows, studies = k_studies, note = "OK_CR2",
            stringsAsFactors = FALSE
          ),
          fit_cr2,
          preferred_method = "REML"
        ))
      }
    }
  }

  fit <- tryCatch({
    if (k_studies >= 2) {
      rma.mv(yi = lnRR, V = vi, mods = ~ 1, random = ~ 1 | Study/effect_id, method = "REML", data = use)
    } else {
      rma(yi = lnRR, vi = vi, method = "REML", data = use)
    }
  }, error = function(e) e)

  if (inherits(fit, "error")) {
    return(append_model_fit_info(
      data.frame(
        lnRR = NA_real_, SE = NA_real_, df = NA_real_, p_Satt = NA_real_, ci.lb = NA_real_, ci.ub = NA_real_,
        pct = NA_real_, pct.lb = NA_real_, pct.ub = NA_real_,
        rows = k_rows, studies = k_studies, note = paste0("Model failed: ", fit$message),
        stringsAsFactors = FALSE
      ),
      model = NULL,
      preferred_method = "REML"
    ))
  }

  beta <- as.numeric(coef(fit)[1])
  se <- as.numeric(sqrt(vcov(fit)[1, 1]))
  ci.lb <- beta - 1.96 * se
  ci.ub <- beta + 1.96 * se

  append_model_fit_info(
    data.frame(
      lnRR = beta, SE = se, df = NA_real_, p_Satt = NA_real_, ci.lb = ci.lb, ci.ub = ci.ub,
      pct = (exp(beta) - 1) * 100,
      pct.lb = (exp(ci.lb) - 1) * 100,
      pct.ub = (exp(ci.ub) - 1) * 100,
      rows = k_rows, studies = k_studies, note = "OK_model_based",
      stringsAsFactors = FALSE
    ),
    fit,
    preferred_method = "REML"
  )
}

order_ph_levels <- function(x, preferred = NULL) {
  x <- unique(as.character(x))
  x <- x[!is.na(x) & trimws(x) != ""]
  if (length(x) == 0) return(character(0))

  if (!is.null(preferred)) {
    left <- preferred[preferred %in% x]
    right <- setdiff(x, left)
    if (length(right) == 0) return(left)
    x <- c(left, right)
  }

  first_num <- suppressWarnings(as.numeric(stringr::str_extract(x, "[-+]?[0-9]*\\.?[0-9]+")))
  if (all(is.na(first_num))) return(sort(x))
  x[order(is.na(first_num), first_num, x)]
}

build_figure3_panel_data <- function(df, panel_label, CV, min_k = 5) {
  vars <- data.frame(
    group_type = c("Initial soil pH", "Biochar pH"),
    group_col = c("Subgroup_Soil_pH", "Subgroup_Biochar_pH"),
    stringsAsFactors = FALSE
  )

  out <- list()
  for (i in seq_len(nrow(vars))) {
    gcol <- vars$group_col[i]
    gtype <- vars$group_type[i]
    if (!gcol %in% names(df)) next

    d0 <- df %>%
      mutate(group_raw = clean_group_values(.data[[gcol]])) %>%
      filter(!is.na(group_raw))

    if (nrow(d0) == 0) next

    counts <- d0 %>%
      group_by(group_raw) %>%
      summarise(k = n(), studies = n_distinct(Study), .groups = "drop") %>%
      filter(k >= min_k)

    if (nrow(counts) == 0) next

    pref <- NULL
    if (identical(gcol, "Subgroup_Soil_pH")) {
      pref <- c("<4.5", "4.5-5.5", "5.5-7.5", "7.5-8.5", ">8.5")
    }
    lvl_order <- order_ph_levels(counts$group_raw, preferred = pref)
    counts$group_raw <- factor(counts$group_raw, levels = lvl_order)
    counts <- counts %>% arrange(group_raw)

    rows_i <- lapply(seq_len(nrow(counts)), function(j) {
      lvl <- as.character(counts$group_raw[j])
      est <- estimate_intercept_effect(d0 %>% filter(group_raw == lvl), CV)
      data.frame(
        panel = panel_label,
        group_type = gtype,
        group = lvl,
        k = counts$k[j],
        studies = counts$studies[j],
        lnRR = est$lnRR[1],
        SE = est$SE[1],
        ci.lb = est$ci.lb[1],
        ci.ub = est$ci.ub[1],
        pct = est$pct[1],
        pct.lb = est$pct.lb[1],
        pct.ub = est$pct.ub[1],
        note = est$note[1],
        stringsAsFactors = FALSE
      )
    })

    out[[length(out) + 1]] <- bind_rows(rows_i)
  }

  bind_rows(out)
}

make_figure3_like_plot <- function(df_nonfert, df_amended, df_all, CV,
                                   min_k_cell = 10,
                                   min_k_soil_total = 10,
                                   out_basename = "figure3_like_soilpH_biocharpH",
                                   split_series = FALSE) {
  # Target layout:
  # - Panels: (a) strict control, (b) amended control
  # - Within each panel: Initial soil pH (>6.5 vs <=6.5)
  # - Within each soil-pH block: Biochar pH (>9 vs <=9), with (k) comparisons
  #
  # Style: match the subgroup effect figures in this script (label column + dot/whisker).

  # Bin using your existing subgroup labels (preferred), with numeric parsing fallback
  # for any unexpected values.
  parse_ph_value <- function(x) {
    x_chr <- trimws(as.character(x))
    x_chr[tolower(x_chr) %in% c("", "na", "nan", "null", "none")] <- NA_character_
    x_chr <- gsub("\u2013|\u2014", "-", x_chr) # en/em dash to hyphen

    out <- suppressWarnings(as.numeric(x_chr))
    ok <- !is.na(out)
    if (any(!ok)) {
      x2 <- x_chr[!ok]
      lo <- suppressWarnings(as.numeric(stringr::str_match(x2, "^\\s*<\\s*([0-9]*\\.?[0-9]+)\\s*$")[, 2]))
      hi <- suppressWarnings(as.numeric(stringr::str_match(x2, "^\\s*>\\s*([0-9]*\\.?[0-9]+)\\s*$")[, 2]))
      rg <- stringr::str_match(x2, "^\\s*([0-9]*\\.?[0-9]+)\\s*-\\s*([0-9]*\\.?[0-9]+)\\s*$")
      rg1 <- suppressWarnings(as.numeric(rg[, 2]))
      rg2 <- suppressWarnings(as.numeric(rg[, 3]))
      mid <- ifelse(!is.na(rg1) & !is.na(rg2), (rg1 + rg2) / 2, NA_real_)

      repl <- rep(NA_real_, length(x2))
      repl[!is.na(lo)] <- lo[!is.na(lo)]
      repl[!is.na(hi)] <- hi[!is.na(hi)]
      repl[!is.na(mid)] <- mid[!is.na(mid)]
      out[!ok] <- repl
    }
    out
  }

  make_panel_cells <- function(df, panel_key, min_k_cell_eval = min_k_cell, series = "Overall") {
    if (!all(c("Subgroup_Soil_pH", "Subgroup_Biochar_pH") %in% names(df))) {
      return(data.frame())
    }

    d <- df %>%
      mutate(
        soil_ph_level = clean_group_values(Subgroup_Soil_pH),
        biochar_ph_level = clean_group_values(Subgroup_Biochar_pH),
        # Collapse biochar pH to the two-bin layout used in this panel: >9 vs <=9.
        biochar_ph_bin = case_when(
          biochar_ph_level == ">9" ~ ">9",
          biochar_ph_level %in% c("<8", "8-9") ~ "<=9",
          TRUE ~ {
            v <- parse_ph_value(biochar_ph_level)
            ifelse(is.na(v), NA_character_, ifelse(v > 9, ">9", "<=9"))
          }
        )
      ) %>%
      filter(!is.na(soil_ph_level), !is.na(biochar_ph_bin)) %>%
      mutate(panel = panel_key)

    if (nrow(d) == 0) return(data.frame())

    soil_levels <- c("<4.5", "4.5-5.5", "5.5-7.5", "7.5-8.5", ">8.5")
    biochar_levels <- c(">9", "<=9")

    # Keep stable ordering; include any unexpected levels at the end.
    soil_levels <- c(soil_levels[soil_levels %in% unique(d$soil_ph_level)],
                     setdiff(sort(unique(d$soil_ph_level)), soil_levels))
    biochar_levels <- c(biochar_levels[biochar_levels %in% unique(d$biochar_ph_bin)],
                        setdiff(sort(unique(d$biochar_ph_bin)), biochar_levels))

    combos <- expand.grid(
      soil_ph_level = soil_levels,
      biochar_ph_bin = biochar_levels,
      stringsAsFactors = FALSE
    )

    rows <- lapply(seq_len(nrow(combos)), function(i) {
      sb <- combos$soil_ph_level[i]
      bb <- combos$biochar_ph_bin[i]
      use <- d %>% filter(soil_ph_level == sb, biochar_ph_bin == bb)
      k <- nrow(use)

      est <- estimate_intercept_effect(use, CV)
      data.frame(
        panel = panel_key,
        soil_ph_level = sb,
        biochar_ph_bin = bb,
        k = k,
        pct = est$pct[1],
        pct.lb = est$pct.lb[1],
        pct.ub = est$pct.ub[1],
        note = est$note[1],
        stringsAsFactors = FALSE
      )
    })

    bind_rows(rows) %>%
      mutate(
        ok = is.finite(pct) & is.finite(pct.lb) & is.finite(pct.ub) & k >= max(2, min_k_cell_eval),
        series = series
      )
  }

  cells_non_overall <- make_panel_cells(df_nonfert, "a) Strict control", min_k_cell_eval = min_k_cell, series = "Overall")
  cells_amended_overall <- make_panel_cells(df_amended, "b) Amended control", min_k_cell_eval = min_k_cell, series = "Overall")
  cells_overall <- bind_rows(cells_non_overall, cells_amended_overall)
  if (nrow(cells_overall) == 0) {
    message("Figure 3-like plot skipped: missing pH subgroup columns or no usable rows.")
    return(invisible(NULL))
  }

  series_levels <- c("Overall", "Journal article", "Timor-Leste")
  series_colors <- c("Overall" = "black", "Journal article" = "#2C7FB8", "Timor-Leste" = "#2CA25F")
  series_offsets <- c("Overall" = 0.00, "Journal article" = -0.18, "Timor-Leste" = 0.18)

  cells_plot <- if (isTRUE(split_series)) {
    series_specs <- list(
      list(series = "Overall", st = NA_character_),
      list(series = "Journal article", st = "Journal article"),
      list(series = "Timor-Leste", st = "Timor-Leste")
    )

    out <- lapply(series_specs, function(sp) {
      if (is.na(sp$st)) {
        d_non <- df_nonfert
        d_amended <- df_amended
      } else {
        d_non <- df_nonfert %>% filter(Study_Type == sp$st)
        d_amended <- df_amended %>% filter(Study_Type == sp$st)
      }
      if (nrow(d_non) == 0 && nrow(d_amended) == 0) return(NULL)
      bind_rows(
        make_panel_cells(d_non, "a) Strict control", min_k_cell_eval = 2, series = sp$series),
        make_panel_cells(d_amended, "b) Amended control", min_k_cell_eval = 2, series = sp$series)
      )
    })
    bind_rows(out)
  } else {
    cells_overall
  }
  if (nrow(cells_plot) == 0) {
    message("Figure 3-like plot skipped: no estimable points after series split.")
    return(invisible(NULL))
  }

  panel_levels <- c("a) Strict control", "b) Amended control")
  cells_overall$panel <- factor(cells_overall$panel, levels = panel_levels)
  cells_plot$panel <- factor(cells_plot$panel, levels = panel_levels)

  # Drop soil-pH levels with too few total comparisons per panel (reduces clutter and unstable cells).
  soil_keep <- cells_overall %>%
    group_by(panel, soil_ph_level) %>%
    summarise(k_total = sum(k, na.rm = TRUE), .groups = "drop") %>%
    mutate(keep = k_total >= min_k_soil_total)

  cells_overall <- cells_overall %>%
    left_join(soil_keep, by = c("panel", "soil_ph_level")) %>%
    filter(!is.na(keep) & keep) %>%
    select(-k_total, -keep)

  cells_plot <- cells_plot %>%
    left_join(soil_keep, by = c("panel", "soil_ph_level")) %>%
    filter(!is.na(keep) & keep) %>%
    select(-k_total, -keep)

  # Build the row layout used by the subgroup effect figures.
  build_panel_rows <- function(panel_name, panel_code, cell_df) {
    add_row <- function(label, row_key, row_kind, soil_lvl = NA_character_, bio_lvl = NA_character_,
                        sep_after = FALSE, sep_type = NA_character_) {
      data.frame(
        panel = panel_name,
        panel_code = panel_code,
        label = label,
        row_key = paste0(panel_code, "|", row_key),
        row_kind = row_kind,
        soil_ph_level = soil_lvl,
        biochar_ph_level = bio_lvl,
        sep_after = sep_after,
        sep_type = sep_type,
        stringsAsFactors = FALSE
      )
    }

    rows <- list()
    # Panel title as first row (so it sits above the soil-pH headers).
    rows[[length(rows) + 1]] <- add_row(
      label = panel_name,
      row_key = "panel_header",
      row_kind = "panel_header"
    )

    blocks <- unique(cell_df$soil_ph_level)
    blocks <- blocks[!is.na(blocks)]
    preferred_blocks <- c("<4.5", "4.5-5.5", "5.5-7.5", "7.5-8.5", ">8.5")
    blocks <- c(preferred_blocks[preferred_blocks %in% blocks], setdiff(sort(blocks), preferred_blocks))

    for (b in blocks) {
      rows[[length(rows) + 1]] <- add_row(
        label = paste0("Initial soil pH ", display_group_label(b)),
        row_key = paste0("hdr|", b),
        row_kind = "block_header",
        soil_lvl = b
      )
      rows[[length(rows) + 1]] <- add_row(
        label = "Biochar pH",
        row_key = paste0("subhdr|", b),
        row_kind = "sub_header",
        soil_lvl = b
      )

      bio_levels <- unique(cell_df$biochar_ph_bin)
      bio_levels <- bio_levels[!is.na(bio_levels)]
      preferred_bio <- c(">9", "<=9")
      bio_levels <- c(preferred_bio[preferred_bio %in% bio_levels], setdiff(sort(bio_levels), preferred_bio))

      for (bb in bio_levels) {
        k_val <- cell_df %>% filter(soil_ph_level == b, biochar_ph_bin == bb) %>% pull(k)
        if (length(k_val) == 0) k_val <- 0
        rows[[length(rows) + 1]] <- add_row(
          label = paste0(display_group_label(bb), " (", k_val[1], ")"),
          row_key = paste0("cell|", b, "|", bb),
          row_kind = "cell",
          soil_lvl = b,
          bio_lvl = bb,
          sep_after = (bb == tail(bio_levels, 1)),
          sep_type = if (bb == tail(bio_levels, 1)) "block" else NA_character_
        )
      }
    }

    bind_rows(rows)
  }

  plot_rows <- bind_rows(
    build_panel_rows(panel_levels[1], "a", cells_overall %>% filter(as.character(panel) == panel_levels[1])),
    data.frame(
      panel = NA_character_,
      panel_code = "gap",
      label = " ",
      row_key = "gap|panel_gap",
      row_kind = "panel_gap",
      soil_ph_level = NA_character_,
      biochar_ph_level = NA_character_,
      sep_after = FALSE,
      sep_type = NA_character_,
      stringsAsFactors = FALSE
    ),
    build_panel_rows(panel_levels[2], "b", cells_overall %>% filter(as.character(panel) == panel_levels[2]))
  )

  plot_df <- plot_rows %>%
    mutate(
      row_id = sprintf("r%03d", seq_len(n())),
      y_num = rev(seq_len(n()))
    )

  row_map <- plot_df %>% filter(!is.na(row_key)) %>% select(row_key, y_num)
  points_df <- cells_plot %>%
    mutate(
      panel_code = ifelse(as.character(panel) == panel_levels[1], "a", "b"),
      row_key = paste0(panel_code, "|cell|", soil_ph_level, "|", biochar_ph_bin)
    ) %>%
    left_join(row_map, by = "row_key") %>%
    filter(!is.na(y_num), ok)
  if (nrow(points_df) == 0) {
    message("Figure 3-like plot skipped: no rows passed minimum k/CI criteria.")
    return(invisible(NULL))
  }

  # Separator lines (between soil pH blocks + between panels).
  sep_blocks <- plot_df %>%
    filter(row_kind == "cell") %>%
    group_by(panel_code, soil_ph_level) %>%
    summarise(y_sep = suppressWarnings(min(y_num, na.rm = TRUE)) - 0.5, .groups = "drop") %>%
    filter(is.finite(y_sep)) %>%
    arrange(panel_code, y_sep) %>%
    group_by(panel_code) %>%
    slice(seq_len(max(0, n() - 1))) %>%
    ungroup()

  sep_panel <- plot_df %>%
    filter(row_kind == "panel_gap") %>%
    transmute(y_sep = y_num + 0.5)

  # Data-driven x range with modest padding (avoids large empty horizontal space).
  x_rng <- range(c(points_df$pct.lb, points_df$pct.ub, 0), na.rm = TRUE)
  x_span <- diff(x_rng)
  if (!is.finite(x_span) || x_span <= 0) x_span <- 1
  x_pad <- 0.03 * x_span
  x_lim <- c(x_rng[1] - x_pad, x_rng[2] + x_pad)
  x_lim[1] <- floor(x_lim[1] / 10) * 10
  x_lim[2] <- ceiling(x_lim[2] / 10) * 10 + 20
  if (x_lim[2] <= x_lim[1]) x_lim[2] <- x_lim[1] + 30

  plot_df <- plot_df %>%
    mutate(
      label_fontface = case_when(
        row_kind == "panel_header" ~ "bold",
        row_kind == "block_header" ~ "bold",
        row_kind == "sub_header" ~ "italic",
        TRUE ~ "plain"
      ),
      label_size = case_when(
        row_kind == "panel_header" ~ 5.6,
        row_kind == "block_header" ~ 5.4,
        row_kind == "sub_header" ~ 5.1,
        TRUE ~ 4.8
      )
    )

  points_df <- points_df %>%
    mutate(
      series = factor(as.character(series), levels = series_levels),
      y_plot = y_num + if (isTRUE(split_series)) unname(series_offsets[as.character(series)]) else 0
    )

  label_gutter <- if (identical(out_basename, figure_names$fig3$overall)) 6 else 5
  x_label <- x_lim[1] - label_gutter
  left_margin <- if (identical(out_basename, figure_names$fig3$overall)) 212 else 201

  p <- ggplot() +
    geom_vline(xintercept = 0, color = "red3", linetype = "dotted", linewidth = 0.9) +
    geom_text(
      data = plot_df,
      aes(y = y_num, label = label, fontface = label_fontface, size = label_size),
      x = x_label,
      hjust = 1,
      vjust = 0.5
    ) +
    {
      if (isTRUE(split_series)) {
        geom_errorbar(
          data = points_df,
          aes(y = y_plot, xmin = pct.lb, xmax = pct.ub, color = series),
          width = 0,
          linewidth = 0.4,
          orientation = "y"
        )
      } else {
        geom_errorbar(
          data = points_df,
          aes(y = y_plot, xmin = pct.lb, xmax = pct.ub),
          width = 0,
          linewidth = 0.4,
          color = "black",
          orientation = "y"
        )
      }
    } +
    {
      if (isTRUE(split_series)) {
        geom_point(
          data = points_df,
          aes(y = y_plot, x = pct, color = series),
          size = 2.2
        )
      } else {
        geom_point(
          data = points_df,
          aes(y = y_plot, x = pct),
          size = 2.2,
          color = "black"
        )
      }
    } +
    {
      if (isTRUE(split_series)) scale_color_manual(values = series_colors, drop = FALSE) else NULL
    } +
    scale_x_continuous(
      expand = expansion(mult = 0, add = 0),
      breaks = function(limits) {
        br <- scales::pretty_breaks(n = 7)(limits)
        sort(unique(c(0, br)))
      }
    ) +
    coord_cartesian(xlim = x_lim, ylim = c(0.5, max(plot_df$y_num) + 0.5), clip = "off") +
    labs(
      x = "Change in crop response (%)",
      y = NULL,
      color = NULL
    ) +
    theme_classic(base_size = 16) +
    theme(
      axis.ticks.y = element_blank(),
      axis.text.y = element_blank(),
      legend.position = if (isTRUE(split_series)) "bottom" else "none",
      legend.direction = "horizontal",
      legend.text = element_text(size = 13),
      plot.margin = margin(10, 10, 10, left_margin)
    ) +
    scale_size_identity()

  png_path <- file.path(figures_dir, paste0(out_basename, ".png"))
  pdf_path <- file.path(figures_dir, paste0(out_basename, ".pdf"))
  ggsave(png_path, p, width = 9.6, height = 8.5, dpi = 300)
  ggsave(pdf_path, p, width = 9.6, height = 8.5, device = "pdf")

  write_csv_safe(
    cells_plot %>% select(series, panel, soil_ph_level, biochar_ph_bin, k, pct, pct.lb, pct.ub, note),
    file.path(tables_dir, paste0(out_basename, "_effect_sizes.csv")),
    row.names = FALSE
  )

  message("Wrote Figure 3-like plot: ", png_path)
  message("Wrote Figure 3-like plot: ", pdf_path)
  invisible(list(plot = p, cells = cells_plot, points = points_df))
}

make_figure5_like_time_plot <- function(df_nonfert, df_fert, CV,
                                        min_k_year = 2,
                                        min_year_bins_per_study = 2,
                                        out_basename = "figure5_like_time_since_application",
                                        split_series = FALSE) {
  parse_year_value <- function(x) {
    x_chr <- trimws(as.character(x))
    x_chr[tolower(x_chr) %in% c("", "na", "nan", "null", "none")] <- NA_character_
    x_chr <- gsub("\u2013|\u2014", "-", x_chr)

    out <- suppressWarnings(as.numeric(x_chr))
    need <- is.na(out) & !is.na(x_chr)
    if (any(need)) {
      x2 <- x_chr[need]

      plus_match <- stringr::str_match(x2, "^\\s*([0-9]*\\.?[0-9]+)\\s*\\+\\s*$")
      plus_num <- suppressWarnings(as.numeric(plus_match[, 2]))

      range_match <- stringr::str_match(x2, "^\\s*([0-9]*\\.?[0-9]+)\\s*-\\s*([0-9]*\\.?[0-9]+)\\s*$")
      range_lo <- suppressWarnings(as.numeric(range_match[, 2]))
      range_hi <- suppressWarnings(as.numeric(range_match[, 3]))
      range_mid <- ifelse(!is.na(range_lo) & !is.na(range_hi), (range_lo + range_hi) / 2, NA_real_)

      repl <- rep(NA_real_, length(x2))
      repl[!is.na(plus_num)] <- plus_num[!is.na(plus_num)]
      repl[!is.na(range_mid)] <- range_mid[!is.na(range_mid)]
      out[need] <- repl
    }
    out
  }

  build_panel_effects <- function(df, panel_label, panel_code, min_k_year_eval = min_k_year, series = "Overall") {
    if (!"Years since application" %in% names(df)) {
      return(data.frame())
    }

    d <- df %>%
      mutate(
        year_raw = clean_group_values(.data[["Years since application"]]),
        year_num = parse_year_value(year_raw),
        year_bin = case_when(
          is.na(year_num) ~ NA_character_,
          panel_code == "a" & year_num <= 1 ~ "1 year",
          panel_code == "a" & year_num <= 2 ~ "2 years",
          panel_code == "a" & year_num <= 3 ~ "3 years",
          panel_code == "a" & year_num <= 4 ~ "4 years",
          panel_code == "a" & year_num > 4 ~ "\u22655 years",
          panel_code != "a" & year_num <= 1 ~ "1 year",
          panel_code != "a" & year_num <= 2 ~ "2 years",
          panel_code != "a" & year_num > 2 ~ "\u22653 years",
          TRUE ~ NA_character_
        )
      ) %>%
      filter(!is.na(year_bin))

    if (nrow(d) == 0) return(data.frame())

    keep_studies <- d %>%
      group_by(Study) %>%
      summarise(n_bins = n_distinct(year_bin), .groups = "drop") %>%
      filter(n_bins >= min_year_bins_per_study)

    d <- d %>% semi_join(keep_studies, by = "Study")
    if (nrow(d) == 0) return(data.frame())

    out <- list()

    est_mean <- estimate_intercept_effect(d, CV)
    if (nrow(est_mean) > 0 && startsWith(est_mean$note[1], "OK")) {
      out[[length(out) + 1]] <- data.frame(
        panel = panel_label,
        panel_code = panel_code,
        series = series,
        row_type = "mean",
        year_bin = NA_character_,
        row_key = paste0(panel_code, "|mean"),
        label = paste0("Mean effect size (", nrow(d), "/", n_distinct(d$Study), ")"),
        k = nrow(d),
        studies = n_distinct(d$Study),
        pct = est_mean$pct[1],
        pct.lb = est_mean$pct.lb[1],
        pct.ub = est_mean$pct.ub[1],
        note = est_mean$note[1],
        stringsAsFactors = FALSE
      )
    }

    year_levels <- if (identical(panel_code, "a")) {
      c("\u22655 years", "4 years", "3 years", "2 years", "1 year")
    } else {
      c("\u22653 years", "2 years", "1 year")
    }
    for (lvl in year_levels) {
      use <- d %>% filter(year_bin == lvl)
      k <- nrow(use)
      if (k < min_k_year_eval) next

      est <- estimate_intercept_effect(use, CV)
      if (nrow(est) == 0 || !startsWith(est$note[1], "OK")) next

      out[[length(out) + 1]] <- data.frame(
        panel = panel_label,
        panel_code = panel_code,
        series = series,
        row_type = "year",
        year_bin = lvl,
        row_key = paste0(panel_code, "|year|", lvl),
        label = paste0(lvl, " (", k, ")"),
        k = k,
        studies = n_distinct(use$Study),
        pct = est$pct[1],
        pct.lb = est$pct.lb[1],
        pct.ub = est$pct.ub[1],
        note = est$note[1],
        stringsAsFactors = FALSE
      )
    }

    bind_rows(out)
  }

  panel_levels <- c("a) Strict control", "b) Amended control")
  eff_layout <- bind_rows(
    build_panel_effects(df_nonfert, panel_levels[1], "a", min_k_year_eval = min_k_year, series = "Overall"),
    build_panel_effects(df_fert, panel_levels[2], "b", min_k_year_eval = min_k_year, series = "Overall")
  )

  if (nrow(eff_layout) == 0) {
    message("Figure 5-like plot skipped: no usable rows after time-interval filtering.")
    return(invisible(NULL))
  }

  series_levels <- c("Overall", "Journal article", "Timor-Leste")
  series_colors <- c("Overall" = "black", "Journal article" = "#2C7FB8", "Timor-Leste" = "#2CA25F")
  series_offsets <- c("Overall" = 0.00, "Journal article" = -0.18, "Timor-Leste" = 0.18)

  eff_points <- if (isTRUE(split_series)) {
    series_specs <- list(
      list(series = "Overall", st = NA_character_),
      list(series = "Journal article", st = "Journal article"),
      list(series = "Timor-Leste", st = "Timor-Leste")
    )
    out <- lapply(series_specs, function(sp) {
      if (is.na(sp$st)) {
        d_non <- df_nonfert
        d_fert <- df_fert
      } else {
        d_non <- df_nonfert %>% filter(Study_Type == sp$st)
        d_fert <- df_fert %>% filter(Study_Type == sp$st)
      }
      if (nrow(d_non) == 0 && nrow(d_fert) == 0) return(NULL)
      bind_rows(
        build_panel_effects(d_non, panel_levels[1], "a", min_k_year_eval = 2, series = sp$series),
        build_panel_effects(d_fert, panel_levels[2], "b", min_k_year_eval = 2, series = sp$series)
      )
    })
    bind_rows(out)
  } else {
    eff_layout
  }
  if (nrow(eff_points) == 0) {
    message("Figure 5-like plot skipped: no estimable points after series split.")
    return(invisible(NULL))
  }

  build_panel_rows <- function(panel_name, panel_code, panel_eff) {
    add_row <- function(label, row_kind, row_key = NA_character_) {
      data.frame(
        panel = panel_name,
        panel_code = panel_code,
        label = label,
        row_kind = row_kind,
        row_key = row_key,
        stringsAsFactors = FALSE
      )
    }

    rows <- list()
    rows[[length(rows) + 1]] <- add_row(panel_name, "panel_header")

    mean_row <- panel_eff %>% filter(row_type == "mean", series == "Overall") %>% slice(1)
    if (nrow(mean_row) > 0) {
      rows[[length(rows) + 1]] <- add_row(mean_row$label[1], "mean_label", mean_row$row_key[1])
    }

    year_levels <- if (identical(panel_code, "a")) {
      c("\u22655 years", "4 years", "3 years", "2 years", "1 year")
    } else {
      c("\u22653 years", "2 years", "1 year")
    }
    for (lvl in year_levels) {
      yr <- panel_eff %>% filter(row_type == "year", year_bin == lvl, series == "Overall") %>% slice(1)
      if (nrow(yr) == 0) next
      rows[[length(rows) + 1]] <- add_row(yr$label[1], "year_label", yr$row_key[1])
    }

    bind_rows(rows)
  }

  plot_rows <- bind_rows(
    build_panel_rows(panel_levels[1], "a", eff_layout %>% filter(panel == panel_levels[1])),
    data.frame(
      panel = NA_character_,
      panel_code = "gap",
      label = " ",
      row_kind = "panel_gap",
      row_key = "gap|panel_gap",
      stringsAsFactors = FALSE
    ),
    build_panel_rows(panel_levels[2], "b", eff_layout %>% filter(panel == panel_levels[2]))
  )

  plot_df <- plot_rows %>%
    mutate(
      row_id = sprintf("r%03d", seq_len(n())),
      y_num = rev(seq_len(n()))
    )

  row_map <- plot_df %>% filter(!is.na(row_key)) %>% select(row_key, y_num)
  points_df <- eff_points %>%
    left_join(row_map, by = "row_key") %>%
    filter(!is.na(y_num))

  if (nrow(points_df) == 0) {
    message("Figure 5-like plot skipped: no estimable time-interval effects.")
    return(invisible(NULL))
  }

  points_df <- points_df %>%
    mutate(
      series = factor(as.character(series), levels = series_levels),
      y_plot = y_num + if (isTRUE(split_series)) unname(series_offsets[as.character(series)]) else 0
    )

  x_rng <- range(c(points_df$pct.lb, points_df$pct.ub, 0), na.rm = TRUE)
  x_span <- diff(x_rng)
  if (!is.finite(x_span) || x_span <= 0) x_span <- 1
  x_pad <- 0.03 * x_span
  x_lim <- c(x_rng[1] - x_pad, x_rng[2] + x_pad)
  x_lim[1] <- floor(x_lim[1] / 10) * 10
  x_lim[2] <- ceiling(x_lim[2] / 10) * 10 + 20
  if (x_lim[2] <= x_lim[1]) x_lim[2] <- x_lim[1] + 30
  label_gutter <- 5
  x_label <- x_lim[1] - label_gutter

  plot_df <- plot_df %>%
    mutate(
      label_fontface = case_when(
        row_kind == "panel_header" ~ "bold",
        TRUE ~ "plain"
      ),
      label_size = case_when(
        row_kind == "panel_header" ~ 6.0,
        TRUE ~ 5.0
      )
    )

  p <- ggplot() +
    geom_vline(xintercept = 0, color = "red3", linetype = "dotted", linewidth = 0.9) +
    geom_text(
      data = plot_df,
      aes(y = y_num, label = label, fontface = label_fontface, size = label_size),
      x = x_label,
      hjust = 1,
      vjust = 0.5
    ) +
    {
      if (isTRUE(split_series)) {
        geom_errorbar(
          data = points_df %>% filter(row_type == "year"),
          aes(y = y_plot, xmin = pct.lb, xmax = pct.ub, color = series),
          width = 0,
          linewidth = 0.4,
          orientation = "y"
        )
      } else {
        geom_errorbar(
          data = points_df %>% filter(row_type == "year"),
          aes(y = y_plot, xmin = pct.lb, xmax = pct.ub),
          width = 0,
          linewidth = 0.4,
          color = "black",
          orientation = "y"
        )
      }
    } +
    {
      if (isTRUE(split_series)) {
        geom_point(
          data = points_df %>% filter(row_type == "year"),
          aes(y = y_plot, x = pct, color = series),
          size = 2.2
        )
      } else {
        geom_point(
          data = points_df %>% filter(row_type == "year"),
          aes(y = y_plot, x = pct),
          size = 2.2,
          color = "black"
        )
      }
    } +
    {
      if (isTRUE(split_series)) {
        geom_errorbar(
          data = points_df %>% filter(row_type == "mean"),
          aes(y = y_plot, xmin = pct.lb, xmax = pct.ub, color = series),
          width = 0,
          linewidth = 0.4,
          orientation = "y"
        )
      } else {
        geom_errorbar(
          data = points_df %>% filter(row_type == "mean"),
          aes(y = y_plot, xmin = pct.lb, xmax = pct.ub),
          width = 0,
          linewidth = 0.4,
          color = "black",
          orientation = "y"
        )
      }
    } +
    {
      if (isTRUE(split_series)) {
        geom_point(
          data = points_df %>% filter(row_type == "mean"),
          aes(y = y_plot, x = pct, color = series),
          size = 2.2
        )
      } else {
        geom_point(
          data = points_df %>% filter(row_type == "mean"),
          aes(y = y_plot, x = pct),
          size = 2.2,
          color = "black"
        )
      }
    } +
    {
      if (isTRUE(split_series)) scale_color_manual(values = series_colors, drop = FALSE) else NULL
    } +
    scale_x_continuous(
      expand = expansion(mult = 0, add = 0),
      breaks = function(limits) {
        br <- scales::pretty_breaks(n = 7)(limits)
        sort(unique(c(0, br)))
      }
    ) +
    coord_cartesian(xlim = x_lim, ylim = c(0.5, max(plot_df$y_num) + 0.5), clip = "off") +
    labs(
      x = "Change in crop response (%)",
      y = NULL,
      color = NULL
    ) +
    theme_classic(base_size = 16) +
    theme(
      axis.ticks.y = element_blank(),
      axis.text.y = element_blank(),
      legend.position = if (isTRUE(split_series)) "bottom" else "none",
      legend.direction = "horizontal",
      legend.text = element_text(size = 13),
      plot.margin = margin(10, 10, 10, 201)
    ) +
    scale_size_identity()

  h <- max(6, min(10, 0.32 * nrow(plot_df) + 2))
  png_path <- file.path(figures_dir, paste0(out_basename, ".png"))
  pdf_path <- file.path(figures_dir, paste0(out_basename, ".pdf"))
  ggsave(png_path, p, width = 9.6, height = h, dpi = 300)
  ggsave(pdf_path, p, width = 9.6, height = h, device = "pdf")

  write_csv_safe(
    eff_points %>% select(series, panel, row_type, year_bin, label, k, studies, pct, pct.lb, pct.ub, note),
    file.path(tables_dir, paste0(out_basename, "_effect_sizes.csv")),
    row.names = FALSE
  )

  message("Wrote Figure 5-like time-interval plot: ", png_path)
  message("Wrote Figure 5-like time-interval plot: ", pdf_path)
  invisible(list(plot = p, effects = eff_points, points = points_df))
}

make_figure3_series_plots <- function(df_nonfert, df_amended, df_all, CV,
                                      min_k_cell = 10,
                                      min_k_soil_total = 10,
                                      out_basename_overall = figure_names$fig3$overall,
                                      out_basename_split = figure_names$fig3$split) {
  make_figure3_like_plot(
    df_nonfert = df_nonfert,
    df_amended = df_amended,
    df_all = df_all,
    CV = CV,
    min_k_cell = min_k_cell,
    min_k_soil_total = min_k_soil_total,
    out_basename = out_basename_overall,
    split_series = FALSE
  )
  make_figure3_like_plot(
    df_nonfert = df_nonfert,
    df_amended = df_amended,
    df_all = df_all,
    CV = CV,
    min_k_cell = min_k_cell,
    min_k_soil_total = min_k_soil_total,
    out_basename = out_basename_split,
    split_series = TRUE
  )

  invisible(NULL)
}

make_figure5_series_plots <- function(df_nonfert, df_amended, CV,
                                      min_k_year = 2,
                                      min_year_bins_per_study = 2,
                                      out_basename_overall = figure_names$fig5$overall,
                                      out_basename_split = figure_names$fig5$split) {
  make_figure5_like_time_plot(
    df_nonfert = df_nonfert,
    df_fert = df_amended,
    CV = CV,
    min_k_year = min_k_year,
    min_year_bins_per_study = min_year_bins_per_study,
    out_basename = out_basename_overall,
    split_series = FALSE
  )
  make_figure5_like_time_plot(
    df_nonfert = df_nonfert,
    df_fert = df_amended,
    CV = CV,
    min_k_year = min_k_year,
    min_year_bins_per_study = min_year_bins_per_study,
    out_basename = out_basename_split,
    split_series = TRUE
  )

  invisible(NULL)
}

get_amended_control_subset <- function(df) {
  # Keep amended-control comparisons only when treatment preserves the control
  # amendment set. This prevents OA-in-control rows from being matched to a
  # treatment that does not also carry OA.
  df %>%
    filter(!is.na(control_regime), !is.na(treatment_regime), control_regime != "unamended") %>%
    filter(
      control_has_inorg | control_has_org,
      treatment_has_inorg == control_has_inorg,
      treatment_has_org == control_has_org
    )
}

scenario_counts_raw_sheet <- dat_raw_for_combo %>%
  group_by(Study_Type, control_regime, treatment_regime, scenario) %>%
  summarise(rows = n(), studies = n_distinct(Study), .groups = "drop") %>%
  arrange(control_regime, treatment_regime, Study_Type)
write_csv_safe(scenario_counts_raw_sheet, file.path(tables_dir, "scenario_counts_treatments_raw_sheet.csv"), row.names = FALSE)
message("Wrote scenario counts (raw sheet): ", file.path(tables_dir, "scenario_counts_treatments_raw_sheet.csv"))

scenario_counts <- dat %>%
  group_by(Study_Type, control_regime, treatment_regime, scenario) %>%
  summarise(rows = n(), studies = n_distinct(Study), .groups = "drop") %>%
  arrange(control_regime, treatment_regime, Study_Type)
write_csv_safe(scenario_counts, file.path(tables_dir, "scenario_counts_all_combinations.csv"), row.names = FALSE)
message("Wrote scenario counts: ", file.path(tables_dir, "scenario_counts_all_combinations.csv"))

# -----------------------------
# descriptive tables (kg_yield_per_t_Biochar)
# Exports median/IQR/n/k by study source for key subgroup variables used in Results
# -----------------------------
summarise_kg_by_group <- function(df, subgroup_col) {
  if (!subgroup_col %in% names(df)) return(NULL)
  df %>%
    mutate(level = clean_group_values(.data[[subgroup_col]])) %>%
    filter(!is.na(level), !is.na(kg_metric)) %>%
    group_by(Study_Type, level) %>%
    summarise(
      n = n(),
      k = n_distinct(Study),
      median = median(kg_metric, na.rm = TRUE),
      q25 = as.numeric(quantile(kg_metric, probs = 0.25, na.rm = TRUE, names = FALSE)),
      q75 = as.numeric(quantile(kg_metric, probs = 0.75, na.rm = TRUE, names = FALSE)),
      mean = mean(kg_metric, na.rm = TRUE),
      .groups = "drop"
    )
}

key_subgroups <- c(
  "Subgroup_Treatment",
  "Subgroup_Biochar_application_rate",
  "Subgroup_Soil_pH",
  "Subgroup_Crop"
)
for (sg in key_subgroups) {
  tab <- summarise_kg_by_group(dat, sg)
  if (!is.null(tab) && nrow(tab) > 0) {
    out_name <- paste0("descriptive_kg_yield_per_t_by_", sg, ".csv")
    write_csv_safe(tab, file.path(tables_dir, out_name), row.names = FALSE)
  }
}

# Long-form descriptive table for supplementary subgroup variables (same set as plotted)
all_subgroups <- c(
  "Subgroup_Soil_classification",
  "Subgroup_Soil_texture",
  "Subgroup_Soil_pH",
  "Subgroup_Biochar_feedstock_materials",
  "Subgroup_Biochar_application_rate",
  "Subgroup_N_fertiliser_rate",
  "Subgroup_Crop",
  "Subgroup_Treatment"
)
desc_long <- lapply(all_subgroups, function(sg) {
  tab <- summarise_kg_by_group(dat, sg)
  if (is.null(tab) || nrow(tab) == 0) return(NULL)
  # Keep the workbook column name internally, but expose American-English
  # terminology in the supplementary long-form table.
  tab$variable <- ifelse(
    sg == "Subgroup_N_fertiliser_rate",
    "Subgroup_N_fertilizer_rate",
    sg
  )
  tab
})
desc_long <- bind_rows(desc_long)
if (nrow(desc_long) > 0) {
  desc_long <- desc_long %>% select(variable, Study_Type, level, n, k, median, q25, q75, mean)
  write_csv_safe(desc_long, file.path(tables_dir, "descriptive_kg_yield_per_t_all_subgroups_long.csv"), row.names = FALSE)
}
message("Wrote descriptive subgroup tables (median/IQR/n/k) to: ", tables_dir)

# Save flow table
flow_df <- bind_rows(flow)
write_csv_safe(flow_df, file.path(tables_dir, "data_flow_counts.csv"), row.names = FALSE)
message("Wrote data flow counts: ", file.path(tables_dir, "data_flow_counts.csv"))

# -----------------------------
# Secondary descriptive subgroup plots (kg_yield_per_t_Biochar)
# Violin + boxplots by study source.
# -----------------------------
# (Placed here so we can generate these plots without running the heavy modeling sections.)
if (run_mode %in% c("full", "violin_only")) {
  theme_violin_code11 <- function(axis_text_x_size = 10, axis_title_y_size = 14, axis_text_x_angle = 0) {
    theme_minimal() +
      theme(
        legend.position = "none",
        axis.text.x = element_text(angle = axis_text_x_angle, hjust = ifelse(axis_text_x_angle == 0, 0.5, 1), color = "black", size = axis_text_x_size, face = "bold"),
        axis.title.x = element_text(size = 14, face = "bold"),
        axis.title.y = element_text(size = axis_title_y_size, face = "bold"),
        panel.border = element_rect(fill = NA, color = "black", size = 1),
        panel.background = element_rect(fill = "white", color = "black"),
        panel.grid.major.y = element_line(color = "gray80", size = 0.5),
        panel.grid.minor.y = element_line(color = "lightgray", size = 0.25),
        strip.background = element_rect(fill = "gray90", color = "black", size = 1),
        strip.text.x = element_text(size = 12, face = "bold", color = "black")
      )
  }

  make_subgroup_plot <- function(df,
                                 subgroup_col,
                                 out_name,
                                 subgroup_levels,
                                 x_label,
                                 y_lim,
                                 major_step,
                                 minor_step,
                                 label_position,
                                 boxplot_width,
                                 axis_text_x_size = 10,
                                 axis_title_y_size = 14,
                                 axis_text_x_angle = 0) {
    if (!subgroup_col %in% names(df)) return(invisible(NULL))

    colors <- c("Journal article" = "#E69F00", "Timor-Leste" = "#56B4E9")
    y_label <- if (grepl("increase_from_control", kg_metric_col, fixed = TRUE)) {
      "Increase in crop yield (kg ha\u207b\u00b9 per t biochar)"
    } else {
      kg_metric_col
    }

    d <- df %>%
      mutate(
        group = clean_group_values(.data[[subgroup_col]]),
        Study_Type = factor(as.character(Study_Type), levels = c("Journal article", "Timor-Leste"))
      ) %>%
      filter(!is.na(group), !is.na(kg_metric), !is.na(Study_Type))

    if (nrow(d) < 5) return(invisible(NULL))

    d <- d %>% mutate(group = factor(group, levels = subgroup_levels))

    # Apply the same reporting threshold used in treatment-effect outputs so
    # sparse treatment categories are not shown in the descriptive panel.
    if (identical(subgroup_col, "Subgroup_Treatment")) {
      eligible_groups <- d %>%
        group_by(group) %>%
        summarise(
          rows_group = n(),
          studies_group = n_distinct(Study),
          .groups = "drop"
        ) %>%
        filter(
          rows_group >= treatment_reporting_min_rows,
          studies_group >= treatment_reporting_min_studies
        ) %>%
        select(group)
      d <- d %>%
        semi_join(eligible_groups, by = "group")

      # Drop study-source x treatment cells with fewer than two rows; single-observation
      # violins are not meaningful and clutter the treatment panel.
      n_by_group_st <- d %>%
        count(group, Study_Type, name = "n")
      drop_combo <- n_by_group_st %>%
        filter(n < 2)
      if (nrow(drop_combo) > 0) {
        d <- d %>%
          anti_join(drop_combo, by = c("group", "Study_Type"))
      }
    }

    d <- droplevels(d)

    count_df <- d %>%
      group_by(group, Study_Type) %>%
      summarise(n = n(), .groups = "drop") %>%
      mutate(label = paste("n =", n))

    p <- ggplot(d, aes(x = group, y = kg_metric, fill = Study_Type)) +
      geom_violin(trim = FALSE, scale = "area", color = "black") +
      geom_boxplot(width = boxplot_width, outlier.shape = NA, alpha = 0.7) +
      geom_text(data = count_df, aes(label = label, y = label_position), vjust = 0, show.legend = FALSE) +
      facet_grid(~Study_Type, scales = "free_x", space = "free_x") +
      geom_hline(yintercept = 0, linetype = "dotted", color = "red", size = 1.2) +
      scale_fill_manual(values = colors) +
      scale_x_discrete(labels = function(x) display_group_label(x)) +
      scale_y_continuous(
        name = y_label,
        limits = y_lim,
        breaks = seq(y_lim[1], y_lim[2], by = major_step),
        minor_breaks = seq(y_lim[1], y_lim[2], by = minor_step),
        sec.axis = dup_axis(name = NULL),
        expand = c(0, 0)
      ) +
      labs(x = display_variable_label(label = x_label, group_col = subgroup_col), fill = "Study source") +
      theme_violin_code11(axis_text_x_size = axis_text_x_size, axis_title_y_size = axis_title_y_size, axis_text_x_angle = axis_text_x_angle)

    ggsave(file.path(figures_dir, out_name), p, width = 11, height = 6.5, dpi = 300)
    invisible(p)
  }

  subgroup_specs <- list(
    list(
      subgroup_col = "Subgroup_Soil_classification",
      out_name = "subgroup_soil_classification_kg_per_t.png",
      subgroup_levels = c("Ultisol", "Luvisol", "Acrisol", "Ferralsol", "Vertisol", "Other"),
      x_label = "Soil Classification",
      y_lim = c(-1200, 2000),
      major_step = 200,
      minor_step = 100,
      label_position = 1800,
      boxplot_width = 0.1,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Soil_texture",
      out_name = "subgroup_soil_texture_kg_per_t.png",
      subgroup_levels = c("Sand", "Loam", "Clay"),
      x_label = "Soil Texture",
      y_lim = c(-1000, 1600),
      major_step = 200,
      minor_step = 100,
      label_position = 1400,
      boxplot_width = 0.1,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_clay",
      out_name = "subgroup_clay_content_kg_per_t.png",
      subgroup_levels = c("<15", "15-30", "30-50", ">50"),
      x_label = "Clay Content (%)",
      y_lim = c(-1000, 1800),
      major_step = 200,
      minor_step = 100,
      label_position = 1600,
      boxplot_width = 0.1,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Soil_pH",
      out_name = "subgroup_soil_pH_kg_per_t.png",
      subgroup_levels = c("<4.5", "4.5-5.5", "5.5-7.5", "7.5-8.5", ">8.5"),
      x_label = "Soil pH",
      y_lim = c(-1800, 5000),
      major_step = 200,
      minor_step = 100,
      label_position = 4800,
      boxplot_width = 0.065,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Soil_organic_C",
      out_name = "subgroup_soil_organic_C_kg_per_t.png",
      subgroup_levels = c("<1", "1-4", ">4"),
      x_label = "Soil Organic Carbon (%)",
      y_lim = c(-800, 2000),
      major_step = 200,
      minor_step = 100,
      label_position = 1800,
      boxplot_width = 0.08,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Soil_total_N",
      out_name = "subgroup_soil_total_N_kg_per_t.png",
      subgroup_levels = c("<0.1", "0.1-0.2", ">0.2"),
      x_label = "Soil Total Nitrogen (%)",
      y_lim = c(-1400, 5000),
      major_step = 200,
      minor_step = 100,
      label_position = 4600,
      boxplot_width = 0.08,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Soil_CEC",
      out_name = "subgroup_soil_CEC_kg_per_t.png",
      subgroup_levels = c("<10", "10-25", "25-50", ">50"),
      x_label = "Soil CEC (cmol kg\u207b\u00b9)",
      y_lim = c(-2200, 8200),
      major_step = 400,
      minor_step = 200,
      label_position = 7800,
      boxplot_width = 0.06,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Biochar_feedstock_materials",
      out_name = "subgroup_biochar_feedstock_materials_kg_per_t.png",
      subgroup_levels = c("Ligneous", "Cereal residues", "Animal wastes", "Other"),
      x_label = "Biochar Feedstock Materials",
      y_lim = c(-1600, 5000),
      major_step = 200,
      minor_step = 100,
      label_position = 4600,
      boxplot_width = 0.05,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Biochar_pyrolysis_temperature",
      out_name = "subgroup_biochar_pyrolysis_temperature_kg_per_t.png",
      subgroup_levels = c("<400", "400-500", "500-600", "600-800"),
      x_label = "Biochar Pyrolysis Temperature (\u00b0C)",
      y_lim = c(-1600, 4000),
      major_step = 200,
      minor_step = 100,
      label_position = 3800,
      boxplot_width = 0.06,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Biochar_pH",
      out_name = "subgroup_biochar_pH_kg_per_t.png",
      subgroup_levels = c("<8", "8-9", ">9"),
      x_label = "Biochar pH",
      y_lim = c(-1600, 4000),
      major_step = 200,
      minor_step = 100,
      label_position = 3800,
      boxplot_width = 0.08,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Biochar_application_rate",
      out_name = "subgroup_biochar_application_rate_kg_per_t.png",
      subgroup_levels = c("<5", "5-10", "10-20", ">20"),
      x_label = expression(bold("Biochar Application Rate (t ha")^bold(-1) * bold(")")),
      y_lim = c(-2000, 3600),
      major_step = 200,
      minor_step = 100,
      label_position = 3400,
      boxplot_width = 0.04,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_N_fertiliser_rate",
      out_name = "subgroup_n_fertilizer_rate_kg_per_t.png",
      subgroup_levels = c("0", "<100", "100-200", ">200"),
      x_label = expression(N ~ Fertilizer ~ Rate ~ "(kg N ha"^{-1} * ")"),
      y_lim = c(-1600, 3400),
      major_step = 200,
      minor_step = 100,
      label_position = 3200,
      boxplot_width = 0.05,
      axis_text_x_size = 10
    ),
    list(
      subgroup_col = "Subgroup_Crop",
      out_name = "subgroup_crop_kg_per_t.png",
      subgroup_levels = c("Cereals", "Fruit or veg", "Legumes", "Tuber or root", "Grass"),
      x_label = "Crop",
      y_lim = c(-1600, 5000),
      major_step = 200,
      minor_step = 100,
      label_position = 4800,
      boxplot_width = 0.04,
      axis_text_x_size = 9
    ),
    list(
      subgroup_col = "Subgroup_Treatment",
      out_name = "subgroup_treatment_kg_per_t.png",
      subgroup_levels = c(
        "Biochar",
        "Biochar + OA",
        "Biochar + fertilizer",
        "Biochar + OA + fertilizer",
        "Enriched biochar",
        "Enriched biochar + OA",
        "Enriched biochar + fertilizer",
        "Enriched biochar + OA + fertilizer"
      ),
      x_label = "Treatment",
      y_lim = c(-1800, 5500),
      major_step = 200,
      minor_step = 100,
      label_position = 5300,
      boxplot_width = 0.045,
      axis_text_x_size = 8,
      axis_text_x_angle = 30,
      axis_title_y_size = 12
    )
  )

  for (spec in subgroup_specs) {
    do.call(make_subgroup_plot, c(list(df = dat), spec))
  }

  if (identical(run_mode, "violin_only")) {
    message("Violin-only mode complete.")
    quit(save = "no", status = 0)
  }
}

# Fast path: run only study-aggregated forest plots and stop before heavy model fitting.
if (identical(run_mode, "forest_only")) {
  get_forest_layout <- function(yi, vi) {
    se <- sqrt(vi)
    ci.lb <- yi - 1.96 * se
    ci.ub <- yi + 1.96 * se
    span <- diff(range(c(ci.lb, ci.ub), na.rm = TRUE))
    if (!is.finite(span) || span <= 0) span <- 1

    alim <- c(
      floor((min(ci.lb, na.rm = TRUE) - 0.10 * span) * 2) / 2,
      ceiling((max(ci.ub, na.rm = TRUE) + 0.10 * span) * 2) / 2
    )
    alim_span <- diff(alim)
    if (!is.finite(alim_span) || alim_span <= 0) alim_span <- 1

    # Push label column further left to avoid overlap with CIs/points.
    textpos <- c(alim[1] - 0.34 * alim_span, alim[2] + 0.02 * alim_span)
    xlim <- c(textpos[1] - 0.04 * alim_span, max(alim[2] + 0.05 * alim_span, textpos[2] + 0.01 * alim_span))

    list(
      alim = alim,
      # Keep text/CI region tight (avoid large blank left/right space).
      xlim = xlim,
      textpos = textpos
    )
  }

  CV_forest <- 0.25
  dat_ag <- dat %>%
    mutate(vi = (CV_forest^2) * (1 / reps_treatment + 1 / reps_control)) %>%
    group_by(Study, Study_Type) %>%
    summarise(
      reference_label = {
        ref_vals <- unique(Reference[!is.na(Reference) & trimws(Reference) != ""])
        if (length(ref_vals) > 0) ref_vals[1] else first(Study)
      },
      yi = weighted.mean(lnRR, w = 1/vi, na.rm = TRUE),
      vi = 1 / sum(1/vi, na.rm = TRUE),
      k_eff = n(),
      .groups = "drop"
    )

  m_ag_overall <- rma(yi = yi, vi = vi, method = "REML", data = dat_ag, slab = reference_label)

  # Forest plot (aggregated)
  ord <- order(dat_ag$Study_Type, dat_ag$reference_label)
  W_forest <- 2325
  H_overall <- max(2800, 42 * nrow(dat_ag))
  layout_overall <- get_forest_layout(dat_ag$yi[ord], dat_ag$vi[ord])
  at_common <- pretty(layout_overall$alim, n = 6)
  type_ord <- as.character(dat_ag$Study_Type[ord])
  type_start_idx <- which(!duplicated(type_ord))
  rows_overall <- rev(seq_along(ord)) + 2
  if (length(type_start_idx) >= 2) {
    rows_overall[type_start_idx[2]:length(rows_overall)] <- rows_overall[type_start_idx[2]:length(rows_overall)] - 2
  }
  ylim_overall <- c(-2, max(rows_overall) + 3.0)
  png(file.path(figures_dir, figure_names$diagnostics$forest_overall), width = W_forest, height = H_overall, res = 250)
  par(mar = c(6, 1, 1, 1), cex.main = 1.8, cex.lab = 1.7, cex.axis = 1.35)
  forest(dat_ag$yi[ord],
         vi = dat_ag$vi[ord],
         slab = dat_ag$reference_label[ord],
         rows = rows_overall,
         ylim = ylim_overall,
         alim = layout_overall$alim,
         xlim = layout_overall$xlim,
         textpos = layout_overall$textpos,
         at = at_common,
         xlab = "lnRR (study-aggregated)",
         cex.lab = 1.7,
         cex = 0.9,
         psize = 1.0,
         top = 0,
         header = FALSE,
         annotate = FALSE)

  # Add subgroup headings above the first row of each study-source section.
  if (length(type_start_idx) > 0) {
    heading_rows <- rows_overall[type_start_idx] + 1.15
    text(
      x = layout_overall$textpos[1],
      y = heading_rows,
      labels = type_ord[type_start_idx],
      pos = 4,
      cex = 1.15,
      font = 2
    )
  }

  addpoly(m_ag_overall, row = -1, mlab = "Overall (study-aggregated)")
  dev.off()

  message("Forest-only mode complete.")
  quit(save = "no", status = 0)
}

# Fast path: run only Figure 3 and stop before heavy model fitting.
if (identical(run_mode, "figure3_only")) {
  dat_strict_ctrl_fast <- dat %>%
    filter(
      !is.na(control_inorg_fert), !is.na(control_org_amend),
      control_inorg_fert == FALSE,
      control_org_amend == FALSE
    )

  dat_amended_ctrl_fast <- get_amended_control_subset(dat)

  if (nrow(dat_strict_ctrl_fast) > 0 && nrow(dat_amended_ctrl_fast) > 0) {
    make_figure3_series_plots(
      df_nonfert = dat_strict_ctrl_fast,
      df_amended = dat_amended_ctrl_fast,
      df_all = dat,
      CV = 0.25,
      min_k_cell = 10,
      min_k_soil_total = 10,
      out_basename_overall = figure_names$fig3$overall,
      out_basename_split = figure_names$fig3$split
    )
  } else {
    message("Figure 3-only mode: one or both required subsets are empty.")
  }

  message("Figure 3-only mode complete.")
  quit(save = "no", status = 0)
}

# Fast path: run only Figure 5-like time-interval panel and stop before heavy model fitting.
if (identical(run_mode, "figure5_only")) {
  dat_strict_ctrl_fast <- dat %>%
    filter(
      !is.na(control_inorg_fert), !is.na(control_org_amend),
      control_inorg_fert == FALSE,
      control_org_amend == FALSE
    )

  dat_amended_ctrl_fast <- get_amended_control_subset(dat)

  if (nrow(dat_strict_ctrl_fast) > 0 && nrow(dat_amended_ctrl_fast) > 0) {
    make_figure5_series_plots(
      df_nonfert = dat_strict_ctrl_fast,
      df_amended = dat_amended_ctrl_fast,
      CV = 0.25,
      min_k_year = 2,
      min_year_bins_per_study = 2,
      out_basename_overall = figure_names$fig5$overall,
      out_basename_split = figure_names$fig5$split
    )
  } else {
    message("Figure 5-only mode: one or both required subsets are empty.")
  }

  message("Figure 5-only mode complete.")
  quit(save = "no", status = 0)
}

# -----------------------------
# Sampling-variance sensitivity for lnRR (CV-imputed vi)
#
# Why this exists:
# - Many agronomy papers do not report SD/SE for yields in a way that allows a standard sampling-variance
#   calculation for lnRR.
# - This section imputes a plausible sampling variance based on an assumed coefficient of variation (CV)
#   and the replication counts in control/treatment arms.
#
# Formula used for each comparison:
#   vi = CV^2 * (1/n_t + 1/n_c)
#
# Interpretation:
# - The meta-analytic point estimates (lnRR) come from the data.
# - The precision (SE/CI/p) depends on the assumed CV; we therefore run a CV sensitivity grid.
# -----------------------------
CV_grid <- seq(0.10, 0.40, by = 0.05)
CV_mid  <- 0.25
message("Sampling-variance sensitivity: vi = CV^2 * (1/n_t + 1/n_c)")
message("CV grid: ", paste(CV_grid, collapse = ", "), " | CV_mid: ", CV_mid)
message(
  "Treatment-level reporting threshold: rows >= ",
  treatment_reporting_min_rows,
  " and studies >= ",
  treatment_reporting_min_studies
)

fit_mv <- function(df, CV, mods = ~ Study_Type, random = ~ 1 | Study/effect_id,
                   require_reps_ge2 = FALSE, exclude_nonpos = FALSE, method = "REML") {
  use <- df
  if (require_reps_ge2) use <- use %>% filter(reps_control >= 2, reps_treatment >= 2)
  if (exclude_nonpos)   use <- use %>% filter(!had_nonpos)

  if (nrow(use) < 10) {
    return(list(model = NULL, cr2 = NULL, data = use, note = "Insufficient rows", fit_method = method))
  }
  if (n_distinct(use$Study) < 5) {
    return(list(model = NULL, cr2 = NULL, data = use, note = "Insufficient studies", fit_method = method))
  }

  use <- use %>%
    mutate(
      vi = (CV^2) * (1 / reps_treatment + 1 / reps_control)
    )

  fit <- tryCatch(
    rma.mv(
      yi = lnRR,
      V  = vi,
      mods = mods,
      random = random,
      method = method,
      data = use
    ),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(list(model = NULL, cr2 = NULL, data = use, note = paste("Model failed:", fit$message), fit_method = method))
  }

  cr2 <- tryCatch(
    coef_test(fit, vcov = "CR2", cluster = use$Study),
    error = function(e) e
  )
  if (inherits(cr2, "error")) {
    return(list(model = fit, cr2 = NULL, data = use, note = paste("CR2 failed:", cr2$message), fit_method = method))
  }

  list(model = fit, cr2 = cr2, data = use, note = "OK", fit_method = method)
}

# Fast path: run only subgroup effect figures and stop before heavy CV grid/sensitivity blocks.
if (identical(run_mode, "subgroup_only")) {
  cr2_terms <- function(res, subset_name, model_name, CV) {
    if (is.null(res$model) || is.null(res$cr2)) {
      return(append_model_fit_info(
        data.frame(
          subset = subset_name, model = model_name, CV = CV,
          rows = nrow(res$data), studies = n_distinct(res$data$Study),
          term = NA, lnRR = NA, SE_CR2 = NA, df = NA, p_Satt = NA,
          ci.lb = NA, ci.ub = NA, pct = NA, pct.lb = NA, pct.ub = NA,
          note = res$note
        ),
        res$model,
        preferred_method = res$fit_method %||% "REML"
      ))
    }
    ct <- as.data.frame(res$cr2)
    term <- rownames(ct)
    beta <- as.numeric(ct$beta)
    se <- as.numeric(ct$SE)
    df <- as.numeric(ct$df)
    p <- as.numeric(ct$p_Satt)
    crit <- ifelse(!is.na(df) & df > 0, qt(0.975, df), NA_real_)
    ci.lb <- beta - crit * se
    ci.ub <- beta + crit * se
    pct <- (exp(beta) - 1) * 100
    pct.lb <- (exp(ci.lb) - 1) * 100
    pct.ub <- (exp(ci.ub) - 1) * 100

    append_model_fit_info(
      data.frame(
        subset = subset_name, model = model_name, CV = CV,
        rows = nrow(res$data), studies = n_distinct(res$data$Study),
        term = term, lnRR = beta, SE_CR2 = se, df = df, p_Satt = p,
        ci.lb = ci.lb, ci.ub = ci.ub,
        pct = pct, pct.lb = pct.lb, pct.ub = pct.ub,
        note = "OK"
      ),
      res$model,
      preferred_method = res$fit_method %||% "REML"
    )
  }

  dat_strict_ctrl_fast <- dat %>%
    filter(
      !is.na(control_inorg_fert), !is.na(control_org_amend),
      control_inorg_fert == FALSE,
      control_org_amend == FALSE
    )
  dat_amended_ctrl_fast <- get_amended_control_subset(dat)

  subgroup_specs_fast <- list(
    list(supergroup = "Crops", label = "Crops", col = "Subgroup_Crop"),
    list(supergroup = "Biochar properties", label = "Feedstock", col = "Subgroup_Biochar_feedstock_materials"),
    list(supergroup = "Biochar properties", label = "Pyrolysis temperature", col = "Subgroup_Biochar_pyrolysis_temperature"),
    list(supergroup = "Biochar properties", label = "Biochar pH", col = "Subgroup_Biochar_pH"),
    list(supergroup = "Initial soil properties", label = "Soil classification", col = "Subgroup_Soil_classification"),
    list(supergroup = "Initial soil properties", label = "Soil texture", col = "Subgroup_Soil_texture"),
    list(supergroup = "Initial soil properties", label = "Clay content", col = "Subgroup_clay"),
    list(supergroup = "Initial soil properties", label = "Soil pH", col = "Subgroup_Soil_pH"),
    list(supergroup = "Initial soil properties", label = "Soil organic C", col = "Subgroup_Soil_organic_C"),
    list(supergroup = "Initial soil properties", label = "Soil total N", col = "Subgroup_Soil_total_N"),
    list(supergroup = "Initial soil properties", label = "Soil CEC", col = "Subgroup_Soil_CEC"),
    list(supergroup = "Management factors", label = "Treatments", col = "Subgroup_Treatment"),
    list(supergroup = "Management factors", label = "Biochar application rate", col = "Subgroup_Biochar_application_rate"),
    list(supergroup = "Management factors", label = "N fertilizer rate", col = "Subgroup_N_fertiliser_rate")
  )

  if (nrow(dat_strict_ctrl_fast) > 0) {
    make_subgroup_effect_plot(
      df = dat_strict_ctrl_fast,
      subset_name = "strict_control",
      title = "Biochar effects on crop yield (vs strict control)",
      out_basename = figure_names$subgroup$split_unamended,
      CV = CV_mid,
      min_k_level = min_k_subgroup_plots,
      specs = subgroup_specs_fast,
      split_series = TRUE
    )
    make_subgroup_effect_plot(
      df = dat_strict_ctrl_fast,
      subset_name = "strict_control",
      title = "Biochar effects on crop yield (vs strict control)",
      out_basename = figure_names$subgroup$overall_unamended,
      CV = CV_mid,
      min_k_level = min_k_subgroup_plots,
      specs = subgroup_specs_fast,
      split_series = FALSE
    )
  } else {
    message("Subgroup-only mode: strict-control subset is empty.")
  }

  if (nrow(dat_amended_ctrl_fast) > 0) {
    make_subgroup_effect_plot(
      df = dat_amended_ctrl_fast,
      subset_name = "amended_control",
      title = "Biochar effects on crop yield (vs amended control)",
      out_basename = figure_names$subgroup$split_amended,
      CV = CV_mid,
      min_k_level = min_k_subgroup_plots,
      specs = subgroup_specs_fast,
      split_series = TRUE
    )
    make_subgroup_effect_plot(
      df = dat_amended_ctrl_fast,
      subset_name = "amended_control",
      title = "Biochar effects on crop yield (vs amended control)",
      out_basename = figure_names$subgroup$overall_amended,
      CV = CV_mid,
      min_k_level = min_k_subgroup_plots,
      specs = subgroup_specs_fast,
      split_series = FALSE
    )
  } else {
    message("Subgroup-only mode: amended-control subset is empty.")
  }

  message("Subgroup-only mode complete.")
  quit(save = "no", status = 0)
}

# -----------------------------
# Primary models across CV grid
# -----------------------------
message("Starting primary multilevel fits across CV grid...")
message("Rows entering primary source-comparison model block: ", nrow(dat_primary_source))
primary_fit_results <- vector("list", length(CV_grid))
for (i in seq_along(CV_grid)) {
  CV <- CV_grid[i]
  t0 <- Sys.time()
  message(sprintf("[Primary fit %d/%d] CV=%.2f start (%s)", i, length(CV_grid), CV, format(t0, "%H:%M:%S")))
  res <- fit_mv(dat_primary_source, CV, require_reps_ge2 = FALSE, exclude_nonpos = FALSE)
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  message(sprintf("[Primary fit %d/%d] CV=%.2f done in %.1f sec (%s)", i, length(CV_grid), CV, elapsed, res$note))
  primary_fit_results[[i]] <- res
}

primary_by_CV <- lapply(seq_along(CV_grid), function(i) {
  CV <- CV_grid[i]
  res <- primary_fit_results[[i]]
  if (is.null(res$model)) {
    return(append_model_fit_info(
      data.frame(CV = CV, term = NA, estimate = NA, se = NA, ci.lb = NA, ci.ub = NA,
                 pval = NA, k = nrow(res$data), note = res$note),
      model = NULL,
      preferred_method = res$fit_method %||% "REML"
    ))
  }
  s <- summary(res$model)
  append_model_fit_info(
    data.frame(
      CV = CV,
      term = rownames(s$beta),
      estimate = as.numeric(s$beta),
      se = as.numeric(s$se),
      ci.lb = as.numeric(s$ci.lb),
      ci.ub = as.numeric(s$ci.ub),
      pval = as.numeric(s$pval),
      k = res$model$k,
      note = "OK"
    ),
    res$model,
    preferred_method = res$fit_method %||% "REML"
  )
})
primary_by_CV <- do.call(rbind, primary_by_CV)
write_csv_safe(primary_by_CV, file.path(tables_dir, "model_primary_by_CV.csv"), row.names = FALSE)

primary_cr2_by_CV <- lapply(seq_along(CV_grid), function(i) {
  CV <- CV_grid[i]
  res <- primary_fit_results[[i]]
  if (is.null(res$model) || is.null(res$cr2)) {
    return(append_model_fit_info(
      data.frame(CV = CV, term = NA, estimate = NA, SE = NA, df = NA, p_Satt = NA, note = res$note),
      res$model,
      preferred_method = res$fit_method %||% "REML"
    ))
  }
  ct <- as.data.frame(res$cr2)
  append_model_fit_info(
    data.frame(
      CV = CV,
      term = rownames(ct),
      estimate = ct$beta,
      SE = ct$SE,
      df = ct$df,
      p_Satt = ct$p_Satt,
      note = "OK"
    ),
    res$model,
    preferred_method = res$fit_method %||% "REML"
  )
})
primary_cr2_by_CV <- do.call(rbind, primary_cr2_by_CV)
write_csv_safe(primary_cr2_by_CV, file.path(tables_dir, "model_primary_cr2_by_CV.csv"), row.names = FALSE)
message("Wrote primary model summaries:")
message("- ", file.path(tables_dir, "model_primary_by_CV.csv"))
message("- ", file.path(tables_dir, "model_primary_cr2_by_CV.csv"))

# -----------------------------
# Sensitivity scenarios (at CV_mid for compact summary)
# -----------------------------
sens_specs <- list(
  list(name = "primary_exclude_animal_wastes_reps_ge1_keep_nonpos_corrected", data = dat_primary_source, reps_ge2 = FALSE, exclude_nonpos = FALSE),
  list(name = "sensitivity_include_animal_wastes_reps_ge1_keep_nonpos_corrected", data = dat, reps_ge2 = FALSE, exclude_nonpos = FALSE),
  list(name = "strict_exclude_animal_wastes_reps_ge2_keep_nonpos_corrected", data = dat_primary_source, reps_ge2 = TRUE,  exclude_nonpos = FALSE),
  list(name = "primary_exclude_animal_wastes_reps_ge1_exclude_nonpos_rows", data = dat_primary_source, reps_ge2 = FALSE, exclude_nonpos = TRUE),
  list(name = "strict_exclude_animal_wastes_reps_ge2_exclude_nonpos_rows", data = dat_primary_source, reps_ge2 = TRUE,  exclude_nonpos = TRUE)
)

message("Starting sensitivity scenarios at CV_mid...")
sens_rows <- lapply(seq_along(sens_specs), function(i) {
  s <- sens_specs[[i]]
  t0 <- Sys.time()
  message(sprintf("[Sensitivity %d/%d] %s start (%s)", i, length(sens_specs), s$name, format(t0, "%H:%M:%S")))
  res <- fit_mv(s$data, CV_mid, require_reps_ge2 = s$reps_ge2, exclude_nonpos = s$exclude_nonpos)
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  message(sprintf("[Sensitivity %d/%d] %s done in %.1f sec (%s)", i, length(sens_specs), s$name, elapsed, res$note))
  if (is.null(res$model)) {
    return(append_model_fit_info(
      data.frame(
        scenario = s$name, CV = CV_mid, rows = nrow(res$data),
        term = NA, estimate = NA, se = NA, ci.lb = NA, ci.ub = NA, pval = NA,
        note = res$note
      ),
      model = NULL,
      preferred_method = res$fit_method %||% "REML"
    ))
  }
  sm <- summary(res$model)
  append_model_fit_info(
    data.frame(
      scenario = s$name, CV = CV_mid, rows = res$model$k,
      term = rownames(sm$beta),
      estimate = as.numeric(sm$beta),
      se = as.numeric(sm$se),
      ci.lb = as.numeric(sm$ci.lb),
      ci.ub = as.numeric(sm$ci.ub),
      pval = as.numeric(sm$pval),
      note = "OK"
    ),
    res$model,
    preferred_method = res$fit_method %||% "REML"
  )
})
sensitivity_summary <- do.call(rbind, sens_rows)
write_csv_safe(sensitivity_summary, file.path(tables_dir, "sensitivity_summary.csv"), row.names = FALSE)
message("Wrote sensitivity summary: ", file.path(tables_dir, "sensitivity_summary.csv"))

# Sensitivity: simpler study-level random effects for comparison with the primary nested model
message("Starting sensitivity: study-level random effects (~1|Study) at CV_mid...")
res_study_random <- fit_mv(dat_primary_source, CV_mid, mods = ~ Study_Type, random = ~ 1 | Study, require_reps_ge2 = FALSE, exclude_nonpos = FALSE)
study_random_note <- "study_random_Study"
if (is.null(res_study_random$model) || is.null(res_study_random$cr2)) {
  study_random_df <- append_model_fit_info(
    data.frame(model = study_random_note, CV = CV_mid, term = NA, estimate = NA, SE = NA, df = NA, p_Satt = NA, note = res_study_random$note),
    res_study_random$model,
    preferred_method = res_study_random$fit_method %||% "REML"
  )
} else {
  ct2 <- as.data.frame(res_study_random$cr2)
  study_random_df <- append_model_fit_info(
    data.frame(
      model = study_random_note, CV = CV_mid,
      term = rownames(ct2), estimate = ct2$beta, SE = ct2$SE, df = ct2$df, p_Satt = ct2$p_Satt,
      note = "OK"
    ),
    res_study_random$model,
    preferred_method = res_study_random$fit_method %||% "REML"
  )
}
write_csv_safe(study_random_df, file.path(tables_dir, "meta_lnrr_study_random_effects_cr2.csv"), row.names = FALSE)
message("Wrote study-level-random-effects sensitivity: ", file.path(tables_dir, "meta_lnrr_study_random_effects_cr2.csv"))

message("Starting ML comparison: study-level vs nested random effects at CV_mid...")
res_base_ml <- fit_mv(dat_primary_source, CV_mid, mods = ~ Study_Type, random = ~ 1 | Study,
                      require_reps_ge2 = FALSE, exclude_nonpos = FALSE, method = "ML")
res_nested_ml <- fit_mv(dat_primary_source, CV_mid, mods = ~ Study_Type, random = ~ 1 | Study/effect_id,
                        require_reps_ge2 = FALSE, exclude_nonpos = FALSE, method = "ML")

random_effects_fit_stats_ml <- bind_rows(
  append_model_fit_info(
    data.frame(
      model = "random_Study",
      random = "~ 1 | Study",
      fixed_effects = "~ Study_Type",
      CV = CV_mid,
      rows = nrow(res_base_ml$data),
      studies = n_distinct(res_base_ml$data$Study),
      note = res_base_ml$note,
      stringsAsFactors = FALSE
    ),
    res_base_ml$model,
    preferred_method = res_base_ml$fit_method %||% "ML"
  ),
  append_model_fit_info(
    data.frame(
      model = "random_Study_effect_id",
      random = "~ 1 | Study/effect_id",
      fixed_effects = "~ Study_Type",
      CV = CV_mid,
      rows = nrow(res_nested_ml$data),
      studies = n_distinct(res_nested_ml$data$Study),
      note = res_nested_ml$note,
      stringsAsFactors = FALSE
    ),
    res_nested_ml$model,
    preferred_method = res_nested_ml$fit_method %||% "ML"
  )
)
write_csv_safe(random_effects_fit_stats_ml, file.path(tables_dir, "model_random_effects_fit_stats_ml.csv"), row.names = FALSE)

if (is.null(res_base_ml$model) || is.null(res_nested_ml$model)) {
  random_effects_comparison_ml <- data.frame(
    comparison = "nested_vs_study_random_effects",
    reduced_model = "~ 1 | Study",
    full_model = "~ 1 | Study/effect_id",
    fixed_effects = "~ Study_Type",
    CV = CV_mid,
    LRT = NA_real_,
    pval = NA_real_,
    parms_reduced = NA_real_,
    parms_full = NA_real_,
    logLik_reduced = NA_real_,
    logLik_full = NA_real_,
    AIC_reduced = NA_real_,
    AIC_full = NA_real_,
    BIC_reduced = NA_real_,
    BIC_full = NA_real_,
    note = paste("ML model fit failed:", paste(c(res_base_ml$note, res_nested_ml$note), collapse = " | ")),
    stringsAsFactors = FALSE
  )
} else {
  cmp_ml <- tryCatch(
    anova(res_base_ml$model, res_nested_ml$model),
    error = function(e) e
  )
  if (inherits(cmp_ml, "error")) {
    random_effects_comparison_ml <- data.frame(
      comparison = "nested_vs_study_random_effects",
      reduced_model = "~ 1 | Study",
      full_model = "~ 1 | Study/effect_id",
      fixed_effects = "~ Study_Type",
      CV = CV_mid,
      LRT = NA_real_,
      pval = NA_real_,
      parms_reduced = NA_real_,
      parms_full = NA_real_,
      logLik_reduced = NA_real_,
      logLik_full = NA_real_,
      AIC_reduced = NA_real_,
      AIC_full = NA_real_,
      BIC_reduced = NA_real_,
      BIC_full = NA_real_,
      note = paste("ML comparison failed:", cmp_ml$message),
      stringsAsFactors = FALSE
    )
  } else {
    random_effects_comparison_ml <- data.frame(
      comparison = "nested_vs_study_random_effects",
      reduced_model = "~ 1 | Study",
      full_model = "~ 1 | Study/effect_id",
      fixed_effects = "~ Study_Type",
      CV = CV_mid,
      LRT = as.numeric(cmp_ml$LRT),
      pval = as.numeric(cmp_ml$pval),
      parms_reduced = as.numeric(cmp_ml$parms.r),
      parms_full = as.numeric(cmp_ml$parms.f),
      logLik_reduced = as.numeric(cmp_ml$fit.stats.r["ll"]),
      logLik_full = as.numeric(cmp_ml$fit.stats.f["ll"]),
      AIC_reduced = as.numeric(cmp_ml$fit.stats.r["AIC"]),
      AIC_full = as.numeric(cmp_ml$fit.stats.f["AIC"]),
      BIC_reduced = as.numeric(cmp_ml$fit.stats.r["BIC"]),
      BIC_full = as.numeric(cmp_ml$fit.stats.f["BIC"]),
      note = "OK_ML_LRT",
      stringsAsFactors = FALSE
    )
  }
}
write_csv_safe(random_effects_comparison_ml, file.path(tables_dir, "model_random_effects_comparison_ml.csv"), row.names = FALSE)
message("Wrote ML random-effects fit statistics: ", file.path(tables_dir, "model_random_effects_fit_stats_ml.csv"))
message("Wrote ML random-effects comparison: ", file.path(tables_dir, "model_random_effects_comparison_ml.csv"))

# -----------------------------
# primary subsets for manuscript objective:
# Control must be unamended (no inorganic fertilizer, no organic amendment).
# -----------------------------
yn_label <- function(x) ifelse(is.na(x), "Unknown", ifelse(x, "Yes", "No"))

control_condition_counts <- dat %>%
  mutate(
    control_inorg = yn_label(control_inorg_fert),
    control_org = yn_label(control_org_amend)
  ) %>%
  group_by(Study_Type, control_inorg, control_org) %>%
  summarise(rows = n(), studies = n_distinct(Study), .groups = "drop")
write_csv_safe(control_condition_counts, file.path(tables_dir, "control_condition_counts.csv"), row.names = FALSE)

strict_ctrl_note <- "Control: no inorganic fertilizer and no organic amendment"
dat_strict_ctrl_all_feedstocks <- dat %>%
  filter(
    !is.na(control_inorg_fert), !is.na(control_org_amend),
    control_inorg_fert == FALSE,
    control_org_amend == FALSE
  )
dat_strict_ctrl <- exclude_animal_waste_feedstock(dat_strict_ctrl_all_feedstocks)

dat_strict_biochar_all_feedstocks <- dat_strict_ctrl_all_feedstocks %>%
  filter(!is.na(Subgroup_Treatment), Subgroup_Treatment == "Biochar")
dat_strict_biochar <- dat_strict_ctrl
strict_biochar_note <- paste0(
  strict_ctrl_note,
  "; Subgroup_Treatment == 'Biochar'; animal-waste feedstocks excluded"
)
dat_strict_biochar <- dat_strict_biochar %>%
  filter(!is.na(Subgroup_Treatment), Subgroup_Treatment == "Biochar")

subset_overlap_df <- data.frame(
  subset_a = "strict_control",
  subset_b = "strict_control_biochar_only",
  rows_a = nrow(dat_strict_ctrl),
  rows_b = nrow(dat_strict_biochar),
  studies_a = n_distinct(dat_strict_ctrl$Study),
  studies_b = n_distinct(dat_strict_biochar$Study),
  rows_b_sensitivity_animal_wastes_included = nrow(dat_strict_biochar_all_feedstocks),
  studies_b_sensitivity_animal_wastes_included = n_distinct(dat_strict_biochar_all_feedstocks$Study),
  identical_effect_id_set = FALSE,
  stringsAsFactors = FALSE
)
write_csv_safe(subset_overlap_df, file.path(tables_dir, "subset_overlap_checks.csv"), row.names = FALSE)
message("Wrote subset overlap checks: ", file.path(tables_dir, "subset_overlap_checks.csv"))

subset_counts <- function(df) {
  data.frame(
    rows = nrow(df),
    studies_total = n_distinct(df$Study),
    studies_journal = n_distinct(df$Study[df$Study_Type == "Journal article"]),
    studies_timor = n_distinct(df$Study[df$Study_Type == "Timor-Leste"])
  )
}
dat_amended_ctrl_counts <- get_amended_control_subset(dat)
subset_counts_df <- bind_rows(
  cbind(data.frame(subset = "all_comparisons", note = "All retained rows used for lnRR modeling; animal-waste feedstocks included"), subset_counts(dat)),
  cbind(data.frame(subset = "all_comparisons_primary_source", note = "Primary Journal article vs Timor-Leste source-comparison rows; animal-waste feedstocks excluded"), subset_counts(dat_primary_source)),
  cbind(data.frame(subset = "strict_control", note = strict_ctrl_note), subset_counts(dat_strict_ctrl)),
  cbind(data.frame(subset = "strict_control_biochar_only", note = strict_biochar_note), subset_counts(dat_strict_biochar)),
  cbind(data.frame(subset = "strict_control_biochar_only_sensitivity_animal_wastes_included", note = paste0(strict_ctrl_note, "; Subgroup_Treatment == 'Biochar'; animal-waste feedstocks included")), subset_counts(dat_strict_biochar_all_feedstocks)),
  cbind(data.frame(subset = "amended_control", note = "Control received inorganic fertilizer and/or organic amendment; treatment retained the same amendment set plus biochar"), subset_counts(dat_amended_ctrl_counts))
)
write_csv_safe(subset_counts_df, file.path(tables_dir, "subset_counts.csv"), row.names = FALSE)
message("Wrote defensible subset diagnostics:")
message("- ", file.path(tables_dir, "control_condition_counts.csv"))
message("- ", file.path(tables_dir, "subset_counts.csv"))

cr2_terms <- function(res, subset_name, model_name, CV) {
  if (is.null(res$model) || is.null(res$cr2)) {
    return(append_model_fit_info(
      data.frame(
        subset = subset_name, model = model_name, CV = CV,
        rows = nrow(res$data), studies = n_distinct(res$data$Study),
        term = NA, lnRR = NA, SE_CR2 = NA, df = NA, p_Satt = NA,
        ci.lb = NA, ci.ub = NA, pct = NA, pct.lb = NA, pct.ub = NA,
        note = res$note
      ),
      res$model,
      preferred_method = res$fit_method %||% "REML"
    ))
  }
  ct <- as.data.frame(res$cr2)
  term <- rownames(ct)
  beta <- as.numeric(ct$beta)
  se <- as.numeric(ct$SE)
  df <- as.numeric(ct$df)
  p <- as.numeric(ct$p_Satt)
  crit <- ifelse(!is.na(df) & df > 0, qt(0.975, df), NA_real_)
  ci.lb <- beta - crit * se
  ci.ub <- beta + crit * se
  pct <- (exp(beta) - 1) * 100
  pct.lb <- (exp(ci.lb) - 1) * 100
  pct.ub <- (exp(ci.ub) - 1) * 100

  append_model_fit_info(
    data.frame(
      subset = subset_name, model = model_name, CV = CV,
      rows = nrow(res$data), studies = n_distinct(res$data$Study),
      term = term, lnRR = beta, SE_CR2 = se, df = df, p_Satt = p,
      ci.lb = ci.lb, ci.ub = ci.ub,
      pct = pct, pct.lb = pct.lb, pct.ub = pct.ub,
      note = "OK"
    ),
    res$model,
    preferred_method = res$fit_method %||% "REML"
  )
}

cr2_linear_contrasts <- function(res, contrast_matrix, subset_name, model_name, CV,
                                 contrast_labels = NULL, extra_cols = NULL) {
  if (is.null(res$model) || is.null(res$cr2)) {
    base <- data.frame(
      subset = subset_name,
      model = model_name,
      CV = CV,
      rows = nrow(res$data),
      studies = n_distinct(res$data$Study),
      contrast_label = NA_character_,
      lnRR_diff = NA_real_,
      SE_CR2 = NA_real_,
      df_denom = NA_real_,
      p_val = NA_real_,
      ci.lb = NA_real_,
      ci.ub = NA_real_,
      pct_ratio = NA_real_,
      pct_ratio.lb = NA_real_,
      pct_ratio.ub = NA_real_,
      note = res$note,
      stringsAsFactors = FALSE
    )
    if (!is.null(extra_cols) && nrow(extra_cols) > 0) {
      base <- cbind(base[rep(1, nrow(extra_cols)), , drop = FALSE], extra_cols)
    }
    return(append_model_fit_info(
      base,
      res$model,
      preferred_method = res$fit_method %||% "REML"
    ))
  }

  beta <- coef(res$model)
  coef_names <- names(beta)
  if (is.null(coef_names) || anyNA(coef_names)) {
    stop("Model coefficients are unnamed; cannot compute linear contrasts.", call. = FALSE)
  }

  if (is.null(dim(contrast_matrix))) {
    contrast_matrix <- matrix(contrast_matrix, nrow = 1)
  }
  contrast_matrix <- as.matrix(contrast_matrix)
  if (ncol(contrast_matrix) != length(beta)) {
    stop("Contrast matrix has incorrect number of columns.", call. = FALSE)
  }
  colnames(contrast_matrix) <- coef_names

  if (is.null(contrast_labels)) {
    contrast_labels <- rownames(contrast_matrix)
  }
  if (is.null(contrast_labels)) {
    contrast_labels <- paste0("contrast_", seq_len(nrow(contrast_matrix)))
  }

  V_cr2 <- tryCatch(
    vcovCR(res$model, cluster = res$data$Study, type = "CR2"),
    error = function(e) e
  )
  if (inherits(V_cr2, "error")) {
    base <- data.frame(
      subset = subset_name,
      model = model_name,
      CV = CV,
      rows = nrow(res$data),
      studies = n_distinct(res$data$Study),
      contrast_label = contrast_labels,
      lnRR_diff = NA_real_,
      SE_CR2 = NA_real_,
      df_denom = NA_real_,
      p_val = NA_real_,
      ci.lb = NA_real_,
      ci.ub = NA_real_,
      pct_ratio = NA_real_,
      pct_ratio.lb = NA_real_,
      pct_ratio.ub = NA_real_,
      note = paste("vcovCR failed:", V_cr2$message),
      stringsAsFactors = FALSE
    )
    if (!is.null(extra_cols) && nrow(extra_cols) == nrow(base)) {
      base <- cbind(base, extra_cols)
    }
    return(append_model_fit_info(
      base,
      res$model,
      preferred_method = res$fit_method %||% "REML"
    ))
  }

  out_list <- lapply(seq_len(nrow(contrast_matrix)), function(i) {
    L <- matrix(contrast_matrix[i, ], nrow = 1)
    est <- as.numeric(drop(L %*% beta))
    se <- as.numeric(sqrt(drop(L %*% V_cr2 %*% t(L))))
    wald_i <- tryCatch(
      Wald_test(res$model, constraints = L, vcov = V_cr2, test = "HTZ"),
      error = function(e) e
    )
    if (inherits(wald_i, "error")) {
      df_denom <- NA_real_
      p_val <- NA_real_
      note_i <- paste("Wald_test failed:", wald_i$message)
    } else {
      df_denom <- as.numeric(wald_i$df_denom[1])
      p_val <- as.numeric(wald_i$p_val[1])
      note_i <- "OK"
    }
    crit <- ifelse(!is.na(df_denom) && df_denom > 0, qt(0.975, df_denom), NA_real_)
    ci.lb <- est - crit * se
    ci.ub <- est + crit * se
    data.frame(
      subset = subset_name,
      model = model_name,
      CV = CV,
      rows = nrow(res$data),
      studies = n_distinct(res$data$Study),
      contrast_label = contrast_labels[i],
      lnRR_diff = est,
      SE_CR2 = se,
      df_denom = df_denom,
      p_val = p_val,
      ci.lb = ci.lb,
      ci.ub = ci.ub,
      pct_ratio = (exp(est) - 1) * 100,
      pct_ratio.lb = (exp(ci.lb) - 1) * 100,
      pct_ratio.ub = (exp(ci.ub) - 1) * 100,
      note = note_i,
      stringsAsFactors = FALSE
    )
  })

  out <- bind_rows(out_list)
  if (!is.null(extra_cols) && nrow(extra_cols) == nrow(out)) {
    out <- cbind(out, extra_cols)
  }

  append_model_fit_info(
    out,
    res$model,
    preferred_method = res$fit_method %||% "REML"
  )
}

subgroup_reporting_thresholds <- function(group_col, min_k_level = min_k_subgroup_plots) {
  if (identical(group_col, "Subgroup_Treatment")) {
    return(list(
      min_rows = max(as.integer(min_k_level), treatment_reporting_min_rows),
      min_studies = treatment_reporting_min_studies
    ))
  }

  list(
    min_rows = as.integer(min_k_level),
    min_studies = 1L
  )
}

fit_subgroup_omnibus_test <- function(df, subset_name, spec, CV, min_k_level = min_k_subgroup_plots) {
  group_col <- spec$col
  thresholds <- subgroup_reporting_thresholds(group_col, min_k_level = min_k_level)
  safe_num_at <- function(x, idx) {
    if (length(x) >= idx) as.numeric(x[idx]) else NA_real_
  }
  safe_num_last <- function(x) {
    if (length(x) >= 1) as.numeric(tail(x, 1)) else NA_real_
  }

  base_row <- function(note_text, rows = NA_integer_, studies = NA_integer_, levels_tested = NA_character_,
                       n_levels = NA_integer_, reference_level = NA_character_, model = NULL) {
    append_model_fit_info(
      data.frame(
        subset = subset_name,
        supergroup = spec$supergroup,
        moderator_label = spec$label,
        group_col = group_col,
        CV = CV,
        rows = rows,
        studies = studies,
        min_rows_per_level = thresholds$min_rows,
        min_studies_per_level = thresholds$min_studies,
        levels_tested = levels_tested,
        n_levels = n_levels,
        reference_level = reference_level,
        hypothesis = "No between-level moderator differences",
        test = "HTZ",
        Fstat = NA_real_,
        df_num = NA_real_,
        df_denom = NA_real_,
        p_wald = NA_real_,
        LRT = NA_real_,
        LRT_df = NA_real_,
        p_lrt = NA_real_,
        note = note_text,
        stringsAsFactors = FALSE
      ),
      model,
      preferred_method = if (!is.null(model)) model$method else "REML"
    )
  }

  if (!group_col %in% names(df)) {
    return(base_row("Grouping column not present"))
  }

  use <- df %>%
    mutate(group_raw = clean_group_values(.data[[group_col]])) %>%
    filter(!is.na(group_raw))

  if (nrow(use) == 0) {
    return(base_row("No non-missing subgroup values", rows = 0L, studies = 0L))
  }

  counts <- use %>%
    group_by(group_raw) %>%
    summarise(
      rows_group = n(),
      studies_group = n_distinct(Study),
      .groups = "drop"
    ) %>%
    filter(
      rows_group >= thresholds$min_rows,
      studies_group >= thresholds$min_studies
    )

  if (nrow(counts) == 0) {
    return(base_row(
      "No subgroup levels met reporting thresholds",
      rows = nrow(use),
      studies = n_distinct(use$Study)
    ))
  }

  lvl_order <- ordered_subgroup_levels(group_col, counts$group_raw)
  use <- use %>%
    semi_join(counts, by = "group_raw") %>%
    mutate(group_raw = factor(group_raw, levels = lvl_order))

  use <- droplevels(use)
  rows_total <- nrow(use)
  studies_total <- n_distinct(use$Study)
  levels_tested <- levels(use$group_raw)
  n_levels <- length(levels_tested)
  reference_level <- levels_tested[1] %||% NA_character_
  levels_label <- paste(levels_tested, collapse = " | ")

  if (n_levels < 2) {
    return(base_row(
      "Fewer than two eligible subgroup levels",
      rows = rows_total,
      studies = studies_total,
      levels_tested = levels_label,
      n_levels = n_levels,
      reference_level = reference_level
    ))
  }

  res_full <- fit_mv(use, CV, mods = ~ group_raw)
  note_bits <- character(0)
  if (is.null(res_full$model) || is.null(res_full$cr2)) {
    note_bits <- c(note_bits, res_full$note %||% "CR2 full model failed")
  }

  coef_names <- if (!is.null(res_full$model)) names(coef(res_full$model)) else character(0)
  term_names <- setdiff(coef_names, "intrcpt")
  if (length(term_names) == 0) {
    note_bits <- c(note_bits, "No moderator coefficients available for omnibus test")
  }

  Fstat_out <- df_num_out <- df_denom_out <- p_wald_out <- NA_real_
  if (!is.null(res_full$model) && length(term_names) > 0) {
    V_cr2 <- tryCatch(
      vcovCR(res_full$model, cluster = res_full$data$Study, type = "CR2"),
      error = function(e) e
    )
    if (inherits(V_cr2, "error")) {
      note_bits <- c(note_bits, paste("vcovCR failed:", V_cr2$message))
    } else {
      contrast_mat <- matrix(
        0,
        nrow = length(term_names),
        ncol = length(coef_names),
        dimnames = list(term_names, coef_names)
      )
      for (i in seq_along(term_names)) {
        contrast_mat[i, term_names[i]] <- 1
      }

      wald_res <- tryCatch(
        Wald_test(res_full$model, constraints = contrast_mat, vcov = V_cr2, test = "HTZ"),
        error = function(e) e
      )
      if (inherits(wald_res, "error")) {
        note_bits <- c(note_bits, paste("Wald_test failed:", wald_res$message))
      } else {
        Fstat_out <- as.numeric(wald_res$Fstat[1])
        df_num_out <- as.numeric(wald_res$df_num[1])
        df_denom_out <- as.numeric(wald_res$df_denom[1])
        p_wald_out <- as.numeric(wald_res$p_val[1])
      }
    }
  }

  res_reduced_ml <- fit_mv(use, CV, mods = ~ 1, method = "ML")
  res_full_ml <- fit_mv(use, CV, mods = ~ group_raw, method = "ML")
  LRT_out <- LRT_df_out <- p_lrt_out <- NA_real_
  if (is.null(res_reduced_ml$model) || is.null(res_full_ml$model)) {
    note_bits <- c(
      note_bits,
      paste(
        "ML fit failed:",
        paste(na.omit(c(res_reduced_ml$note, res_full_ml$note)), collapse = " | ")
      )
    )
  } else {
    lrt_res <- tryCatch(
      anova(res_reduced_ml$model, res_full_ml$model),
      error = function(e) e
    )
    if (inherits(lrt_res, "error")) {
      note_bits <- c(note_bits, paste("ML LRT failed:", lrt_res$message))
    } else {
      LRT_out <- safe_num_last(lrt_res$LRT)
      LRT_df_out <- safe_num_last(lrt_res$df)
      p_lrt_out <- safe_num_last(lrt_res$pval)
      if (is.na(LRT_df_out)) LRT_df_out <- length(term_names)
      if (all(is.na(c(LRT_out, LRT_df_out, p_lrt_out)))) {
        note_bits <- c(note_bits, "ML LRT returned incomplete comparison output")
      }
    }
  }

  base_row(
    note_text = if (length(note_bits) == 0) "OK" else paste(unique(note_bits), collapse = "; "),
    rows = rows_total,
    studies = studies_total,
    levels_tested = levels_label,
    n_levels = n_levels,
    reference_level = reference_level,
    model = res_full$model
  ) %>%
    mutate(
      Fstat = Fstat_out,
      df_num = df_num_out,
      df_denom = df_denom_out,
      p_wald = p_wald_out,
      LRT = LRT_out,
      LRT_df = LRT_df_out,
      p_lrt = p_lrt_out
    )
}

fit_subgroup_omnibus_tests <- function(df, subset_name, specs, CV, min_k_level = min_k_subgroup_plots) {
  bind_rows(lapply(specs, function(sp) {
    fit_subgroup_omnibus_test(df, subset_name, sp, CV, min_k_level = min_k_level)
  }))
}

subset_overall_term <- function(df, subset_name, subset_label, subset_note, CV) {
  tab <- fit_overall_term(df, CV, subset_name)
  if (nrow(tab) == 0) {
    return(append_model_fit_info(
      data.frame(
        subset = subset_name,
        subset_label = subset_label,
        subset_note = subset_note,
        CV = CV,
        rows = nrow(df),
        studies = n_distinct(df$Study),
        term = NA_character_,
        lnRR = NA_real_,
        SE_CR2 = NA_real_,
        df = NA_real_,
        p_Satt = NA_real_,
        ci.lb = NA_real_,
        ci.ub = NA_real_,
        pct = NA_real_,
        pct.lb = NA_real_,
        pct.ub = NA_real_,
        note = "No rows available",
        stringsAsFactors = FALSE
      ),
      model = NULL,
      preferred_method = "REML"
    ))
  }

  tab %>%
    slice(1) %>%
    transmute(
      subset = subset_name,
      subset_label = subset_label,
      subset_note = subset_note,
      CV = CV,
      rows = rows,
      studies = studies,
      term = term,
      lnRR = lnRR,
      SE_CR2 = SE_CR2,
      df = df,
      p_Satt = p_Satt,
      ci.lb = ci.lb,
      ci.ub = ci.ub,
      pct = pct,
      pct.lb = pct.lb,
      pct.ub = pct.ub,
      fit_method = fit_method,
      logLik = logLik,
      deviance = deviance,
      AIC = AIC,
      BIC = BIC,
      AICc = AICc,
      sigma2 = sigma2,
      note = note
    )
}

# All comparisons: pooled lnRR by study source (no-intercept for clean reporting).
# Primary source comparisons exclude animal-waste biochar feedstocks; full-data
# sensitivity rows are written separately below.
all_counts_by_st <- dat_primary_source %>%
  group_by(Study_Type_code, Study_Type) %>%
  summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop") %>%
  mutate(term_key = paste0("Study_Type_code", Study_Type_code))
res_all_by_st <- fit_mv(dat_primary_source, CV_mid, mods = ~ 0 + Study_Type_code)
tab_all_by_st <- cr2_terms(res_all_by_st, "all_comparisons", "mods_0_plus_Study_Type_code", CV_mid) %>%
  mutate(term_key = term) %>%
  left_join(all_counts_by_st, by = "term_key")

# Add an explicit pooled row across both source types (Journal + Timor-Leste),
# so manuscript text can be traced directly to this table as well.
res_all_overall <- fit_mv(dat_primary_source, CV_mid, mods = ~ 1)
tab_all_overall <- cr2_terms(res_all_overall, "all_comparisons", "mods_1_intercept_only", CV_mid) %>%
  slice(1) %>%
  mutate(
    term = "overall_all_sources",
    term_key = "overall_all_sources",
    Study_Type_code = "All.sources",
    Study_Type = "Journal article + Timor-Leste",
    rows_group = nrow(dat_primary_source),
    studies_group = n_distinct(dat_primary_source$Study)
  ) %>%
  select(names(tab_all_by_st))

tab_all_by_st <- bind_rows(tab_all_by_st, tab_all_overall)
write_csv_safe(tab_all_by_st, file.path(tables_dir, "meta_lnrr_all_by_studytype_cr2.csv"), row.names = FALSE)

primary_subset_overall_df <- bind_rows(
  subset_overall_term(
    dat_primary_source,
    "all_comparisons",
    "All comparisons",
    "All retained rows used for primary source-comparison lnRR modeling; animal-waste feedstocks excluded",
    CV_mid
  ),
  subset_overall_term(
    dat_strict_ctrl,
    "strict_control",
    "Strict control",
    strict_ctrl_note,
    CV_mid
  ),
  subset_overall_term(
    dat_strict_biochar,
    "strict_control_biochar_only",
    "Strict control + biochar-only",
    strict_biochar_note,
    CV_mid
  ),
  subset_overall_term(
    dat_amended_ctrl_counts,
    "amended_control",
    "Amended control (matched amendment set)",
    "Control received inorganic fertilizer and/or organic amendment; treatment retained the same amendment set plus biochar",
    CV_mid
  )
)
write_csv_safe(primary_subset_overall_df, file.path(tables_dir, "meta_lnrr_primary_subsets_overall_cr2.csv"), row.names = FALSE)

# Strict control + biochar-only (matches manuscript objective (i) most closely)
strict_biochar_counts <- dat_strict_biochar %>%
  group_by(Study_Type_code, Study_Type) %>%
  summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop") %>%
  mutate(term_key = paste0("Study_Type_code", Study_Type_code))
res_strict_biochar_by_st <- fit_mv(dat_strict_biochar, CV_mid, mods = ~ 0 + Study_Type_code)
tab_strict_biochar_by_st <- cr2_terms(res_strict_biochar_by_st, "strict_control_biochar_only", "mods_0_plus_Study_Type_code", CV_mid) %>%
  mutate(term_key = term) %>%
  left_join(strict_biochar_counts, by = "term_key")
write_csv_safe(tab_strict_biochar_by_st, file.path(tables_dir, "meta_lnrr_strict_biochar_only_by_studytype_cr2.csv"), row.names = FALSE)

source_effects_for_dataset <- function(df, subset_name, analysis, filter_note) {
  counts_by_st <- df %>%
    group_by(Study_Type_code, Study_Type) %>%
    summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop") %>%
    mutate(term_key = paste0("Study_Type_code", Study_Type_code))
  res <- fit_mv(df, CV_mid, mods = ~ 0 + Study_Type_code, require_reps_ge2 = FALSE, exclude_nonpos = FALSE)

  cr2_terms(res, subset_name, "mods_0_plus_Study_Type_code", CV_mid) %>%
    mutate(
      analysis = analysis,
      filter_note = filter_note,
      term_key = term
    ) %>%
    left_join(counts_by_st, by = "term_key") %>%
    select(analysis, filter_note, everything())
}

source_contrast_for_dataset <- function(df, subset_name, analysis, filter_note) {
  counts_by_st <- df %>%
    group_by(Study_Type_code, Study_Type) %>%
    summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop")

  make_na_source_contrast <- function(note_text) {
    append_model_fit_info(
      data.frame(
        subset = subset_name,
        analysis = analysis,
        filter_note = filter_note,
        CV = CV_mid,
        rows_total = nrow(df),
        studies_total = n_distinct(df$Study),
        rows_journal = counts_by_st$rows_group[counts_by_st$Study_Type == "Journal article"][1] %||% NA_integer_,
        studies_journal = counts_by_st$studies_group[counts_by_st$Study_Type == "Journal article"][1] %||% NA_integer_,
        rows_timor = counts_by_st$rows_group[counts_by_st$Study_Type == "Timor-Leste"][1] %||% NA_integer_,
        studies_timor = counts_by_st$studies_group[counts_by_st$Study_Type == "Timor-Leste"][1] %||% NA_integer_,
        contrast_label = "Timor-Leste vs Journal article",
        lnRR_diff = NA_real_,
        SE_CR2 = NA_real_,
        df_denom = NA_real_,
        p_val = NA_real_,
        ci.lb = NA_real_,
        ci.ub = NA_real_,
        pct_ratio = NA_real_,
        pct_ratio.lb = NA_real_,
        pct_ratio.ub = NA_real_,
        note = note_text,
        stringsAsFactors = FALSE
      ),
      model = NULL,
      preferred_method = "REML"
    )
  }

  counts_needed <- counts_by_st %>% filter(Study_Type %in% c("Journal article", "Timor-Leste"))
  if (nrow(counts_needed) < 2) return(make_na_source_contrast("Both study-source groups not present"))
  if (any(counts_needed$rows_group < 10 | counts_needed$studies_group < 5)) {
    return(make_na_source_contrast("Insufficient data in one or both study-source groups"))
  }

  res <- fit_mv(df, CV_mid, mods = ~ 0 + Study_Type_code, require_reps_ge2 = FALSE, exclude_nonpos = FALSE)
  if (is.null(res$model) || is.null(res$cr2)) {
    return(make_na_source_contrast(res$note %||% "Model/CR2 failed"))
  }

  journal_code <- counts_by_st$Study_Type_code[counts_by_st$Study_Type == "Journal article"][1]
  timor_code <- counts_by_st$Study_Type_code[counts_by_st$Study_Type == "Timor-Leste"][1]
  contrast_mat <- matrix(
    0,
    nrow = 1,
    ncol = length(coef(res$model)),
    dimnames = list("Timor-Leste vs Journal article", names(coef(res$model)))
  )
  contrast_mat[1, paste0("Study_Type_code", journal_code)] <- -1
  contrast_mat[1, paste0("Study_Type_code", timor_code)] <- 1

  cr2_linear_contrasts(
    res,
    contrast_matrix = contrast_mat,
    subset_name = subset_name,
    model_name = "studytype_contrast",
    CV = CV_mid
  ) %>%
    select(-rows, -studies) %>%
    bind_cols(
      tibble(
        analysis = analysis,
        filter_note = filter_note,
        rows_total = nrow(df),
        studies_total = n_distinct(df$Study),
        rows_journal = counts_by_st$rows_group[counts_by_st$Study_Type == "Journal article"][1],
        studies_journal = counts_by_st$studies_group[counts_by_st$Study_Type == "Journal article"][1],
        rows_timor = counts_by_st$rows_group[counts_by_st$Study_Type == "Timor-Leste"][1],
        studies_timor = counts_by_st$studies_group[counts_by_st$Study_Type == "Timor-Leste"][1]
      )
    ) %>%
    select(subset, analysis, filter_note, CV, rows_total, studies_total,
           rows_journal, studies_journal, rows_timor, studies_timor,
           contrast_label, lnRR_diff, SE_CR2, df_denom, p_val,
           ci.lb, ci.ub, pct_ratio, pct_ratio.lb, pct_ratio.ub,
           all_of(model_fit_cols), note)
}

source_sensitivity_effects <- bind_rows(
  source_effects_for_dataset(
    dat_primary_source,
    "all_comparisons",
    "primary_exclude_animal_wastes",
    "Animal-waste feedstocks excluded"
  ),
  source_effects_for_dataset(
    dat,
    "all_comparisons",
    "sensitivity_include_animal_wastes",
    "Animal-waste feedstocks included"
  ),
  source_effects_for_dataset(
    dat_strict_biochar,
    "strict_control_biochar_only",
    "primary_exclude_animal_wastes",
    "Animal-waste feedstocks excluded"
  ),
  source_effects_for_dataset(
    dat_strict_biochar_all_feedstocks,
    "strict_control_biochar_only",
    "sensitivity_include_animal_wastes",
    "Animal-waste feedstocks included"
  )
)
write_csv_safe(
  source_sensitivity_effects,
  file.path(tables_dir, "meta_lnrr_source_animal_waste_sensitivity_effects_cr2.csv"),
  row.names = FALSE
)

source_sensitivity_contrasts <- bind_rows(
  source_contrast_for_dataset(
    dat_primary_source,
    "all_comparisons",
    "primary_exclude_animal_wastes",
    "Animal-waste feedstocks excluded"
  ),
  source_contrast_for_dataset(
    dat,
    "all_comparisons",
    "sensitivity_include_animal_wastes",
    "Animal-waste feedstocks included"
  ),
  source_contrast_for_dataset(
    dat_strict_biochar,
    "strict_control_biochar_only",
    "primary_exclude_animal_wastes",
    "Animal-waste feedstocks excluded"
  ),
  source_contrast_for_dataset(
    dat_strict_biochar_all_feedstocks,
    "strict_control_biochar_only",
    "sensitivity_include_animal_wastes",
    "Animal-waste feedstocks included"
  )
)
write_csv_safe(
  source_sensitivity_contrasts,
  file.path(tables_dir, "meta_lnrr_source_animal_waste_sensitivity_contrasts_cr2.csv"),
  row.names = FALSE
)

old_confirmedN_csv <- file.path(tables_dir, "meta_lnrr_strict_biochar_only_confirmedN_by_studytype_cr2.csv")
if (file.exists(old_confirmedN_csv)) unlink(old_confirmedN_csv)

# Strict control: pooled lnRR by study source and Subgroup_Treatment (no-intercept interaction)
tab_strict_ctrl_combo <- data.frame()
strict_ctrl_counts <- dat_strict_ctrl %>%
  filter(!is.na(Subgroup_Treatment_code)) %>%
  group_by(Study_Type_code, Study_Type, Subgroup_Treatment_code, Subgroup_Treatment) %>%
  summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop") %>%
  mutate(term_key = paste0("Study_Type_code", Study_Type_code, ":Subgroup_Treatment_code", Subgroup_Treatment_code))
strict_ctrl_counts_eligible <- strict_ctrl_counts %>%
  filter(
    rows_group >= treatment_reporting_min_rows,
    studies_group >= treatment_reporting_min_studies
  )
if (nrow(dat_strict_ctrl) > 0 && nrow(strict_ctrl_counts_eligible) > 0) {
  use_combo <- dat_strict_ctrl %>%
    filter(!is.na(Subgroup_Treatment_code)) %>%
    semi_join(
      strict_ctrl_counts_eligible,
      by = c("Study_Type_code", "Study_Type", "Subgroup_Treatment_code", "Subgroup_Treatment")
    )
  res_strict_ctrl_combo <- fit_mv(use_combo, CV_mid, mods = ~ 0 + Study_Type_code:Subgroup_Treatment_code)
  tab_strict_ctrl_combo <- cr2_terms(res_strict_ctrl_combo, "strict_control", "mods_0_plus_Study_Type_code_x_Subgroup_Treatment_code", CV_mid) %>%
    mutate(term_key = term) %>%
    left_join(strict_ctrl_counts_eligible, by = "term_key")
}
write_csv_safe(tab_strict_ctrl_combo, file.path(tables_dir, "meta_lnrr_strict_control_by_studytype_treatment_cr2.csv"), row.names = FALSE)

tab_strict_ctrl_studytype_contrasts <- data.frame()
tab_strict_ctrl_studytype_contrasts_omnibus <- data.frame()
if (exists("res_strict_ctrl_combo") &&
    !is.null(res_strict_ctrl_combo$model) &&
    !is.null(res_strict_ctrl_combo$cr2) &&
    nrow(strict_ctrl_counts_eligible) > 0) {

  coef_names_combo <- names(coef(res_strict_ctrl_combo$model))
  strict_ctrl_treat_pairs <- strict_ctrl_counts_eligible %>%
    group_by(Subgroup_Treatment_code, Subgroup_Treatment) %>%
    summarise(n_study_types = n_distinct(Study_Type_code), .groups = "drop") %>%
    filter(n_study_types == 2)

  if (nrow(strict_ctrl_treat_pairs) > 0) {
    contrast_mat <- matrix(
      0,
      nrow = nrow(strict_ctrl_treat_pairs),
      ncol = length(coef_names_combo),
      dimnames = list(strict_ctrl_treat_pairs$Subgroup_Treatment, coef_names_combo)
    )

    keep_rows <- logical(nrow(strict_ctrl_treat_pairs))
    for (i in seq_len(nrow(strict_ctrl_treat_pairs))) {
      treat_code_i <- strict_ctrl_treat_pairs$Subgroup_Treatment_code[i]
      tl_term <- paste0("Study_Type_codeTimor.Leste:Subgroup_Treatment_code", treat_code_i)
      jl_term <- paste0("Study_Type_codeJournal.article:Subgroup_Treatment_code", treat_code_i)
      if (tl_term %in% coef_names_combo && jl_term %in% coef_names_combo) {
        contrast_mat[i, tl_term] <- 1
        contrast_mat[i, jl_term] <- -1
        keep_rows[i] <- TRUE
      }
    }

    strict_ctrl_treat_pairs <- strict_ctrl_treat_pairs[keep_rows, , drop = FALSE]
    contrast_mat <- contrast_mat[keep_rows, , drop = FALSE]

    if (nrow(strict_ctrl_treat_pairs) > 0) {
      contrast_labels <- paste0(
        "Timor-Leste vs Journal article | ",
        strict_ctrl_treat_pairs$Subgroup_Treatment
      )

      extra_cols <- strict_ctrl_treat_pairs %>%
        transmute(
          Study_Type_reference = "Journal article",
          Study_Type_comparison = "Timor-Leste",
          Subgroup_Treatment_code = Subgroup_Treatment_code,
          Subgroup_Treatment = Subgroup_Treatment
        )

      tab_strict_ctrl_studytype_contrasts <- cr2_linear_contrasts(
        res_strict_ctrl_combo,
        contrast_mat,
        subset_name = "strict_control",
        model_name = "studytype_within_treatment_contrasts",
        CV = CV_mid,
        contrast_labels = contrast_labels,
        extra_cols = extra_cols
      )

      V_combo_cr2 <- tryCatch(
        vcovCR(res_strict_ctrl_combo$model, cluster = res_strict_ctrl_combo$data$Study, type = "CR2"),
        error = function(e) e
      )
      if (!inherits(V_combo_cr2, "error")) {
        wald_omnibus <- tryCatch(
          Wald_test(res_strict_ctrl_combo$model, constraints = contrast_mat, vcov = V_combo_cr2, test = "HTZ"),
          error = function(e) e
        )
        if (inherits(wald_omnibus, "error")) {
          tab_strict_ctrl_studytype_contrasts_omnibus <- append_model_fit_info(
            data.frame(
              subset = "strict_control",
              model = "studytype_within_treatment_contrasts_omnibus",
              CV = CV_mid,
              rows = nrow(res_strict_ctrl_combo$data),
              studies = n_distinct(res_strict_ctrl_combo$data$Study),
              test = "HTZ",
              hypothesis = "All Timor-Leste vs Journal article within-treatment contrasts = 0",
              Fstat = NA_real_,
              df_num = NA_real_,
              df_denom = NA_real_,
              p_val = NA_real_,
              n_contrasts = nrow(contrast_mat),
              note = paste("Wald_test failed:", wald_omnibus$message),
              stringsAsFactors = FALSE
            ),
            res_strict_ctrl_combo$model,
            preferred_method = res_strict_ctrl_combo$fit_method %||% "REML"
          )
        } else {
          tab_strict_ctrl_studytype_contrasts_omnibus <- append_model_fit_info(
            data.frame(
              subset = "strict_control",
              model = "studytype_within_treatment_contrasts_omnibus",
              CV = CV_mid,
              rows = nrow(res_strict_ctrl_combo$data),
              studies = n_distinct(res_strict_ctrl_combo$data$Study),
              test = as.character(wald_omnibus$test[1]),
              hypothesis = "All Timor-Leste vs Journal article within-treatment contrasts = 0",
              Fstat = as.numeric(wald_omnibus$Fstat[1]),
              df_num = as.numeric(wald_omnibus$df_num[1]),
              df_denom = as.numeric(wald_omnibus$df_denom[1]),
              p_val = as.numeric(wald_omnibus$p_val[1]),
              n_contrasts = nrow(contrast_mat),
              note = "OK",
              stringsAsFactors = FALSE
            ),
            res_strict_ctrl_combo$model,
            preferred_method = res_strict_ctrl_combo$fit_method %||% "REML"
          )
        }
      } else {
        tab_strict_ctrl_studytype_contrasts_omnibus <- append_model_fit_info(
          data.frame(
            subset = "strict_control",
            model = "studytype_within_treatment_contrasts_omnibus",
            CV = CV_mid,
            rows = nrow(res_strict_ctrl_combo$data),
            studies = n_distinct(res_strict_ctrl_combo$data$Study),
            test = "HTZ",
            hypothesis = "All Timor-Leste vs Journal article within-treatment contrasts = 0",
            Fstat = NA_real_,
            df_num = NA_real_,
            df_denom = NA_real_,
            p_val = NA_real_,
            n_contrasts = nrow(contrast_mat),
            note = paste("vcovCR failed:", V_combo_cr2$message),
            stringsAsFactors = FALSE
          ),
          res_strict_ctrl_combo$model,
          preferred_method = res_strict_ctrl_combo$fit_method %||% "REML"
        )
      }
    }
  }
}
write_csv_safe(tab_strict_ctrl_studytype_contrasts, file.path(tables_dir, "meta_lnrr_strict_control_studytype_contrasts_cr2.csv"), row.names = FALSE)
write_csv_safe(tab_strict_ctrl_studytype_contrasts_omnibus, file.path(tables_dir, "meta_lnrr_strict_control_studytype_contrasts_omnibus_cr2.csv"), row.names = FALSE)
message("Wrote CR2-robust lnRR results (with % back-transform):")
message("- ", file.path(tables_dir, "meta_lnrr_all_by_studytype_cr2.csv"))
message("- ", file.path(tables_dir, "meta_lnrr_strict_biochar_only_by_studytype_cr2.csv"))
message("- ", file.path(tables_dir, "meta_lnrr_strict_control_by_studytype_treatment_cr2.csv"))
message("- ", file.path(tables_dir, "meta_lnrr_strict_control_studytype_contrasts_cr2.csv"))
message("- ", file.path(tables_dir, "meta_lnrr_strict_control_studytype_contrasts_omnibus_cr2.csv"))

# -----------------------------
# "All combinations" meta-analytic results
# (Control regime -> Treatment regime), by study source
# -----------------------------
message("Starting 'all combinations' results (scenario x study source) at CV_mid...")
source_comparison_dat <- dat_primary_source
scenario_levels <- unique(source_comparison_dat$scenario_code)
scenario_levels <- scenario_levels[!is.na(scenario_levels)]

scenario_results <- lapply(scenario_levels, function(sc) {
  use <- source_comparison_dat %>% filter(scenario_code == sc)
  counts_by_st <- use %>%
    group_by(Study_Type_code, Study_Type) %>%
    summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop")
  rows_total <- nrow(use)
  studies_total <- n_distinct(use$Study)

  # Require at least a few studies/rows for stable CR2
  if (rows_total < 10 || studies_total < 5) {
    return(append_model_fit_info(
      counts_by_st %>%
      mutate(
        scenario_code = sc,
        lnRR = NA_real_,
        SE_CR2 = NA_real_,
        df = NA_real_,
        p_Satt = NA_real_,
        pct = NA_real_,
        pct.lb = NA_real_,
        pct.ub = NA_real_,
        note = "Insufficient data"
      ) %>%
      select(scenario_code, Study_Type, Study_Type_code,
             rows_group, studies_group, lnRR, SE_CR2, df, p_Satt, pct, pct.lb, pct.ub, note),
      model = NULL,
      preferred_method = "REML"
    ))
  }

  res <- fit_mv(use, CV_mid, mods = ~ 0 + Study_Type_code, require_reps_ge2 = FALSE, exclude_nonpos = FALSE)
  if (is.null(res$model) || is.null(res$cr2)) {
    return(append_model_fit_info(
      counts_by_st %>%
      mutate(
        scenario_code = sc,
        lnRR = NA_real_,
        SE_CR2 = NA_real_,
        df = NA_real_,
        p_Satt = NA_real_,
        pct = NA_real_,
        pct.lb = NA_real_,
        pct.ub = NA_real_,
        note = res$note %||% "Model/CR2 failed"
      ) %>%
      select(scenario_code, Study_Type, Study_Type_code,
             rows_group, studies_group, lnRR, SE_CR2, df, p_Satt, pct, pct.lb, pct.ub, note),
      res$model,
      preferred_method = res$fit_method %||% "REML"
    ))
  }

  ct <- as.data.frame(res$cr2)
  term <- rownames(ct)
  beta <- as.numeric(ct$beta)
  se <- as.numeric(ct$SE)
  df <- as.numeric(ct$df)
  p <- as.numeric(ct$p_Satt)
  crit <- ifelse(!is.na(df) & df > 0, qt(0.975, df), NA_real_)
  ci.lb <- beta - crit * se
  ci.ub <- beta + crit * se

  study_type_code <- gsub("^Study_Type_code", "", term)
  out <- data.frame(
    scenario_code = sc,
    Study_Type_code = study_type_code,
    lnRR = beta,
    SE_CR2 = se,
    df = df,
    p_Satt = p,
    pct = (exp(beta) - 1) * 100,
    pct.lb = (exp(ci.lb) - 1) * 100,
    pct.ub = (exp(ci.ub) - 1) * 100,
    note = "OK",
    stringsAsFactors = FALSE
  )

  append_model_fit_info(
    out %>%
    left_join(counts_by_st, by = "Study_Type_code") %>%
    select(scenario_code, Study_Type, Study_Type_code,
           rows_group, studies_group, lnRR, SE_CR2, df, p_Satt, pct, pct.lb, pct.ub, note) %>%
    mutate(
      group_ok = !is.na(studies_group) & studies_group >= 5 & !is.na(rows_group) & rows_group >= 10,
      lnRR = ifelse(note == "OK" & !group_ok, NA_real_, lnRR),
      SE_CR2 = ifelse(note == "OK" & !group_ok, NA_real_, SE_CR2),
      df = ifelse(note == "OK" & !group_ok, NA_real_, df),
      p_Satt = ifelse(note == "OK" & !group_ok, NA_real_, p_Satt),
      pct = ifelse(note == "OK" & !group_ok, NA_real_, pct),
      pct.lb = ifelse(note == "OK" & !group_ok, NA_real_, pct.lb),
      pct.ub = ifelse(note == "OK" & !group_ok, NA_real_, pct.ub),
      note = ifelse(note == "OK" & !group_ok, "Insufficient data in study-source group", note)
    ) %>%
    select(-group_ok),
    res$model,
    preferred_method = res$fit_method %||% "REML"
  )
})

scenario_results_df <- bind_rows(scenario_results) %>%
  left_join(
    source_comparison_dat %>%
      distinct(scenario_code, scenario, control_regime, treatment_regime),
    by = "scenario_code"
  ) %>%
  arrange(control_regime, treatment_regime, Study_Type)

out_all_combo <- file.path(tables_dir, "meta_lnrr_all_combinations_by_studytype_cr2.csv")
scenario_results_df_out <- scenario_results_df %>%
  select(
    scenario, control_regime, treatment_regime,
    Study_Type, Study_Type_code,
    rows_group, studies_group,
    lnRR, SE_CR2, df, p_Satt, pct, pct.lb, pct.ub,
    all_of(model_fit_cols),
    note
  )
write_csv_safe(scenario_results_df_out, out_all_combo, row.names = FALSE)
message("Wrote 'all combinations' results (or fallback if file was locked): ", out_all_combo)

scenario_contrast_results <- lapply(scenario_levels, function(sc) {
  use <- source_comparison_dat %>% filter(scenario_code == sc)
  counts_by_st <- use %>%
    group_by(Study_Type_code, Study_Type) %>%
    summarise(rows_group = n(), studies_group = n_distinct(Study), .groups = "drop")
  sc_meta <- use %>%
    distinct(scenario_code, scenario, control_regime, treatment_regime) %>%
    slice(1)

  make_na_row <- function(note_text) {
    append_model_fit_info(
      sc_meta %>%
        mutate(
          rows_total = nrow(use),
          studies_total = n_distinct(use$Study),
          rows_journal = counts_by_st$rows_group[counts_by_st$Study_Type == "Journal article"][1] %||% NA_integer_,
          studies_journal = counts_by_st$studies_group[counts_by_st$Study_Type == "Journal article"][1] %||% NA_integer_,
          rows_timor = counts_by_st$rows_group[counts_by_st$Study_Type == "Timor-Leste"][1] %||% NA_integer_,
          studies_timor = counts_by_st$studies_group[counts_by_st$Study_Type == "Timor-Leste"][1] %||% NA_integer_,
          contrast_label = "Timor-Leste vs Journal article",
          lnRR_diff = NA_real_,
          SE_CR2 = NA_real_,
          df_denom = NA_real_,
          p_val = NA_real_,
          ci.lb = NA_real_,
          ci.ub = NA_real_,
          pct_ratio = NA_real_,
          pct_ratio.lb = NA_real_,
          pct_ratio.ub = NA_real_,
          note = note_text
        ),
      model = NULL,
      preferred_method = "REML"
    )
  }

  if (nrow(use) < 10 || n_distinct(use$Study) < 5) {
    return(make_na_row("Insufficient overall scenario data"))
  }

  counts_needed <- counts_by_st %>%
    filter(Study_Type %in% c("Journal article", "Timor-Leste"))
  if (nrow(counts_needed) < 2) {
    return(make_na_row("Both study-source groups not present"))
  }
  if (any(counts_needed$rows_group < 10 | counts_needed$studies_group < 5)) {
    return(make_na_row("Insufficient data in one or both study-source groups"))
  }

  res <- fit_mv(use, CV_mid, mods = ~ 0 + Study_Type_code, require_reps_ge2 = FALSE, exclude_nonpos = FALSE)
  if (is.null(res$model) || is.null(res$cr2)) {
    return(make_na_row(res$note %||% "Model/CR2 failed"))
  }

  journal_code <- counts_by_st$Study_Type_code[counts_by_st$Study_Type == "Journal article"][1]
  timor_code <- counts_by_st$Study_Type_code[counts_by_st$Study_Type == "Timor-Leste"][1]
  if (is.na(journal_code) || is.na(timor_code)) {
    return(make_na_row("Study-source coefficient names unavailable"))
  }

  contrast_vec <- c(-1, 1)
  names(contrast_vec) <- c(
    paste0("Study_Type_code", journal_code),
    paste0("Study_Type_code", timor_code)
  )
  contrast_mat <- matrix(
    0,
    nrow = 1,
    ncol = length(coef(res$model)),
    dimnames = list("Timor-Leste vs Journal article", names(coef(res$model)))
  )
  contrast_mat[1, names(contrast_vec)] <- contrast_vec

  out <- cr2_linear_contrasts(
    res,
    contrast_matrix = contrast_mat,
    subset_name = "all_combinations",
    model_name = "scenario_studytype_contrasts",
    CV = CV_mid
  ) %>%
    select(-rows, -studies) %>%
    bind_cols(
      sc_meta,
      tibble(
        rows_total = nrow(use),
        studies_total = n_distinct(use$Study),
        rows_journal = counts_by_st$rows_group[counts_by_st$Study_Type == "Journal article"][1],
        studies_journal = counts_by_st$studies_group[counts_by_st$Study_Type == "Journal article"][1],
        rows_timor = counts_by_st$rows_group[counts_by_st$Study_Type == "Timor-Leste"][1],
        studies_timor = counts_by_st$studies_group[counts_by_st$Study_Type == "Timor-Leste"][1]
      )
    )

  out
})

scenario_contrast_results_df <- bind_rows(scenario_contrast_results) %>%
  select(
    scenario, control_regime, treatment_regime,
    rows_total, studies_total,
    rows_journal, studies_journal,
    rows_timor, studies_timor,
    contrast_label,
    lnRR_diff, SE_CR2, df_denom, p_val,
    ci.lb, ci.ub,
    pct_ratio, pct_ratio.lb, pct_ratio.ub,
    all_of(model_fit_cols),
    note
  ) %>%
  arrange(control_regime, treatment_regime)

write_csv_safe(
  scenario_contrast_results_df,
  file.path(tables_dir, "meta_lnrr_all_combinations_studytype_contrasts_cr2.csv"),
  row.names = FALSE
)
message("- ", file.path(tables_dir, "meta_lnrr_all_combinations_studytype_contrasts_cr2.csv"))

# -----------------------------
# Targeted moderator omnibus tests for manuscript text,
# plus a full supplementary omnibus-test sweep.
# -----------------------------
subgroup_omnibus_specs <- list(
  list(supergroup = "Crops", label = "Crop", col = "Subgroup_Crop"),
  list(supergroup = "Biochar properties", label = "Feedstock", col = "Subgroup_Biochar_feedstock_materials"),
  list(supergroup = "Biochar properties", label = "Pyrolysis temperature", col = "Subgroup_Biochar_pyrolysis_temperature"),
  list(supergroup = "Biochar properties", label = "Biochar pH", col = "Subgroup_Biochar_pH"),
  list(supergroup = "Initial soil properties", label = "Soil classification", col = "Subgroup_Soil_classification"),
  list(supergroup = "Initial soil properties", label = "Soil texture", col = "Subgroup_Soil_texture"),
  list(supergroup = "Initial soil properties", label = "Clay content", col = "Subgroup_clay"),
  list(supergroup = "Initial soil properties", label = "Soil pH", col = "Subgroup_Soil_pH"),
  list(supergroup = "Initial soil properties", label = "Soil organic C", col = "Subgroup_Soil_organic_C"),
  list(supergroup = "Initial soil properties", label = "Soil total N", col = "Subgroup_Soil_total_N"),
  list(supergroup = "Initial soil properties", label = "Soil CEC", col = "Subgroup_Soil_CEC"),
  list(supergroup = "Management factors", label = "Treatment", col = "Subgroup_Treatment"),
  list(supergroup = "Management factors", label = "Biochar application rate", col = "Subgroup_Biochar_application_rate"),
  list(supergroup = "Management factors", label = "N fertilizer rate", col = "Subgroup_N_fertiliser_rate")
)

subgroup_omnibus_all <- bind_rows(
  fit_subgroup_omnibus_tests(
    dat_strict_ctrl,
    "strict_control",
    subgroup_omnibus_specs,
    CV_mid,
    min_k_level = min_k_subgroup_plots
  ),
  fit_subgroup_omnibus_tests(
    dat_amended_ctrl_counts,
    "amended_control",
    subgroup_omnibus_specs,
    CV_mid,
    min_k_level = min_k_subgroup_plots
  )
) %>%
  mutate(
    subset_label = case_when(
      subset == "strict_control" ~ "Strict control",
      subset == "amended_control" ~ "Amended control",
      TRUE ~ subset
    )
  ) %>%
  select(
    subset,
    subset_label,
    supergroup,
    moderator_label,
    group_col,
    CV,
    rows,
    studies,
    min_rows_per_level,
    min_studies_per_level,
    levels_tested,
    n_levels,
    reference_level,
    hypothesis,
    test,
    Fstat,
    df_num,
    df_denom,
    p_wald,
    LRT,
    LRT_df,
    p_lrt,
    all_of(model_fit_cols),
    note
  )

write_csv_safe(
  subgroup_omnibus_all,
  file.path(tables_dir, "supplementary_subgroup_omnibus_tests.csv"),
  row.names = FALSE
)
message("- ", file.path(tables_dir, "supplementary_subgroup_omnibus_tests.csv"))

targeted_moderator_cols <- c(
  "Subgroup_Biochar_feedstock_materials",
  "Subgroup_Biochar_pyrolysis_temperature",
  "Subgroup_Soil_pH",
  "Subgroup_Soil_texture"
)

primary_mid_idx <- which.min(abs(CV_grid - CV_mid))
primary_mid_res <- primary_fit_results[[primary_mid_idx]]

overall_studytype_targeted <- data.frame()
if (!is.null(primary_mid_res$model) && !is.null(primary_mid_res$cr2)) {
  ct_primary_mid <- as.data.frame(primary_mid_res$cr2)
  ct_primary_mid$term <- rownames(ct_primary_mid)
  studytype_row <- ct_primary_mid %>%
    filter(term != "intrcpt") %>%
    slice(1)

  if (nrow(studytype_row) == 1) {
    df_denom <- as.numeric(studytype_row$df[1])
    est <- as.numeric(studytype_row$beta[1])
    se <- as.numeric(studytype_row$SE[1])
    crit <- ifelse(!is.na(df_denom) && df_denom > 0, qt(0.975, df_denom), NA_real_)
    overall_studytype_targeted <- append_model_fit_info(
      data.frame(
        section = "Timor-Leste vs Journal article contrasts",
        order_section = 1L,
        order_within = 1L,
        subset_or_context = "All comparisons",
        test_type = "Contrast",
        comparison_or_moderator = "Timor-Leste vs Journal article",
        levels_tested = NA_character_,
        estimate_lnRR_diff = est,
        ci.lb = est - crit * se,
        ci.ub = est + crit * se,
        Fstat = NA_real_,
        df_num = NA_real_,
        df_denom = df_denom,
        p_CR2 = as.numeric(studytype_row$p_Satt[1]),
        LRT = NA_real_,
        LRT_df = NA_real_,
        p_ML = NA_real_,
        note = "Primary nested model",
        stringsAsFactors = FALSE
      ),
      primary_mid_res$model,
      preferred_method = primary_mid_res$fit_method %||% "REML"
    )
  }
}

strict_biochar_source_targeted <- source_sensitivity_contrasts %>%
  filter(
    subset == "strict_control_biochar_only",
    analysis == "primary_exclude_animal_wastes"
  ) %>%
  mutate(
    section = "Timor-Leste vs Journal article contrasts",
    order_section = 1L,
    order_within = 2L,
    subset_or_context = "Strict control + biochar-only",
    test_type = "Contrast",
    comparison_or_moderator = "Timor-Leste vs Journal article",
    levels_tested = NA_character_,
    estimate_lnRR_diff = lnRR_diff,
    ci.lb = ci.lb,
    ci.ub = ci.ub,
    Fstat = NA_real_,
    df_num = NA_real_,
    df_denom = df_denom,
    p_CR2 = p_val,
    LRT = NA_real_,
    LRT_df = NA_real_,
    p_ML = NA_real_,
    note = paste0(note, "; ", filter_note)
  ) %>%
  select(
    section, order_section, order_within,
    subset_or_context, test_type, comparison_or_moderator, levels_tested,
    estimate_lnRR_diff, ci.lb, ci.ub,
    Fstat, df_num, df_denom, p_CR2, LRT, LRT_df, p_ML,
    all_of(model_fit_cols),
    note
  )

strict_ctrl_contrast_targeted <- tab_strict_ctrl_studytype_contrasts %>%
  mutate(
    section = "Timor-Leste vs Journal article contrasts",
    order_section = 1L,
    order_within = case_when(
      grepl("Biochar \\+ fertilizer", contrast_label, fixed = FALSE) ~ 3L,
      grepl("Biochar \\+ OA", contrast_label, fixed = FALSE) ~ 4L,
      TRUE ~ 9L
    ),
    subset_or_context = "Strict control",
    test_type = "Contrast",
    comparison_or_moderator = Subgroup_Treatment,
    levels_tested = NA_character_,
    estimate_lnRR_diff = lnRR_diff,
    ci.lb = ci.lb,
    ci.ub = ci.ub,
    Fstat = NA_real_,
    df_num = NA_real_,
    df_denom = df_denom,
    p_CR2 = p_val,
    LRT = NA_real_,
    LRT_df = NA_real_,
    p_ML = NA_real_,
    note = note
  ) %>%
  select(
    section, order_section, order_within,
    subset_or_context, test_type, comparison_or_moderator, levels_tested,
    estimate_lnRR_diff, ci.lb, ci.ub,
    Fstat, df_num, df_denom, p_CR2, LRT, LRT_df, p_ML,
    all_of(model_fit_cols),
    note
  )

strict_ctrl_omnibus_targeted <- tab_strict_ctrl_studytype_contrasts_omnibus %>%
  mutate(
    section = "Timor-Leste vs Journal article contrasts",
    order_section = 1L,
    order_within = 5L,
    subset_or_context = "Strict control",
    test_type = "Omnibus",
    comparison_or_moderator = "All within-treatment Timor-Leste vs Journal article contrasts",
    levels_tested = NA_character_,
    estimate_lnRR_diff = NA_real_,
    ci.lb = NA_real_,
    ci.ub = NA_real_,
    Fstat = Fstat,
    df_num = df_num,
    df_denom = df_denom,
    p_CR2 = p_val,
    LRT = NA_real_,
    LRT_df = NA_real_,
    p_ML = NA_real_,
    note = note
  ) %>%
  select(
    section, order_section, order_within,
    subset_or_context, test_type, comparison_or_moderator, levels_tested,
    estimate_lnRR_diff, ci.lb, ci.ub,
    Fstat, df_num, df_denom, p_CR2, LRT, LRT_df, p_ML,
    all_of(model_fit_cols),
    note
  )

main_scenarios_keep <- data.frame(
  control_regime = c(
    "inorganic fertilizer",
    "organic amendment",
    "unamended"
  ),
  treatment_regime = c(
    "Biochar + fertilizer",
    "Biochar + OA",
    "Biochar + fertilizer"
  ),
  order_within = c(6L, 7L, 8L),
  stringsAsFactors = FALSE
)

scenario_targeted <- scenario_contrast_results_df %>%
  semi_join(main_scenarios_keep, by = c("control_regime", "treatment_regime")) %>%
  left_join(main_scenarios_keep, by = c("control_regime", "treatment_regime")) %>%
  mutate(
    section = "Timor-Leste vs Journal article contrasts",
    order_section = 1L,
    order_within = order_within,
    subset_or_context = paste0(control_regime, " -> ", treatment_regime),
    test_type = "Contrast",
    comparison_or_moderator = "Timor-Leste vs Journal article",
    levels_tested = NA_character_,
    estimate_lnRR_diff = lnRR_diff,
    ci.lb = ci.lb,
    ci.ub = ci.ub,
    Fstat = NA_real_,
    df_num = NA_real_,
    df_denom = df_denom,
    p_CR2 = p_val,
    LRT = NA_real_,
    LRT_df = NA_real_,
    p_ML = NA_real_,
    note = note
  ) %>%
  select(
    section, order_section, order_within,
    subset_or_context, test_type, comparison_or_moderator, levels_tested,
    estimate_lnRR_diff, ci.lb, ci.ub,
    Fstat, df_num, df_denom, p_CR2, LRT, LRT_df, p_ML,
    all_of(model_fit_cols),
    note
  )

targeted_omnibus_tests <- subgroup_omnibus_all %>%
  filter(group_col %in% targeted_moderator_cols) %>%
  mutate(
    order_within = case_when(
      group_col == "Subgroup_Biochar_feedstock_materials" & subset == "strict_control" ~ 1L,
      group_col == "Subgroup_Biochar_feedstock_materials" & subset == "amended_control" ~ 2L,
      group_col == "Subgroup_Biochar_pyrolysis_temperature" & subset == "strict_control" ~ 3L,
      group_col == "Subgroup_Biochar_pyrolysis_temperature" & subset == "amended_control" ~ 4L,
      group_col == "Subgroup_Soil_pH" & subset == "strict_control" ~ 5L,
      group_col == "Subgroup_Soil_pH" & subset == "amended_control" ~ 6L,
      group_col == "Subgroup_Soil_texture" & subset == "strict_control" ~ 7L,
      group_col == "Subgroup_Soil_texture" & subset == "amended_control" ~ 8L,
      TRUE ~ 99L
    ),
    section = "Targeted omnibus tests",
    order_section = 2L,
    order_within = order_within,
    subset_or_context = subset_label,
    test_type = "Omnibus",
    comparison_or_moderator = moderator_label,
    levels_tested = levels_tested,
    estimate_lnRR_diff = NA_real_,
    ci.lb = NA_real_,
    ci.ub = NA_real_,
    Fstat = Fstat,
    df_num = df_num,
    df_denom = df_denom,
    p_CR2 = p_wald,
    LRT = LRT,
    LRT_df = LRT_df,
    p_ML = p_lrt,
    note = note
  ) %>%
  select(
    section, order_section, order_within,
    subset_or_context, test_type, comparison_or_moderator, levels_tested,
    estimate_lnRR_diff, ci.lb, ci.ub,
    Fstat, df_num, df_denom, p_CR2, LRT, LRT_df, p_ML,
    all_of(model_fit_cols),
    note
  )

main_text_targeted_tests <- bind_rows(
  overall_studytype_targeted,
  strict_biochar_source_targeted,
  strict_ctrl_contrast_targeted,
  strict_ctrl_omnibus_targeted,
  scenario_targeted,
  targeted_omnibus_tests
) %>%
  arrange(order_section, order_within, subset_or_context, comparison_or_moderator) %>%
  select(
    section,
    subset_or_context,
    test_type,
    comparison_or_moderator,
    levels_tested,
    estimate_lnRR_diff,
    ci.lb,
    ci.ub,
    Fstat,
    df_num,
    df_denom,
    p_CR2,
    LRT,
    LRT_df,
    p_ML,
    all_of(model_fit_cols),
    note
  )

write_csv_safe(
  main_text_targeted_tests,
  file.path(tables_dir, "main_text_targeted_tests.csv"),
  row.names = FALSE
)
message("- ", file.path(tables_dir, "main_text_targeted_tests.csv"))

# -----------------------------
# Study-aggregated effects (bulletproof for funnel/influence/forest)
# Aggregate within Study (and study source) using inverse-variance weights at CV_mid
# -----------------------------
dat_ag <- dat %>%
  mutate(vi = (CV_mid^2) * (1 / reps_treatment + 1 / reps_control)) %>%
  group_by(Study, Study_Type) %>%
  summarise(
    reference_label = {
      ref_vals <- unique(Reference[!is.na(Reference) & trimws(Reference) != ""])
      if (length(ref_vals) > 0) ref_vals[1] else first(Study)
    },
    yi = weighted.mean(lnRR, w = 1/vi, na.rm = TRUE),
    vi = 1 / sum(1/vi, na.rm = TRUE),
    k_eff = n(),
    .groups = "drop"
  )

# Aggregated meta-regression model (with moderators)
m_ag <- rma(yi = yi, vi = vi, mods = ~ Study_Type, method = "REML", data = dat_ag, slab = reference_label)

# Intercept-only aggregated model for leave-one-out diagnostics
# (metafor::leave1out for rma.uni does not support moderators)
m_ag_overall <- rma(yi = yi, vi = vi, method = "REML", data = dat_ag, slab = reference_label)

# Leave-one-out by Study (aggregated, intercept-only model)
loo <- leave1out(m_ag_overall)
study_removed <- loo$slab
if (is.null(study_removed) || length(study_removed) != length(loo$estimate)) {
  study_removed <- rownames(loo)
}
if (is.null(study_removed) || length(study_removed) != length(loo$estimate)) {
  study_removed <- dat_ag$reference_label
}
loo_df <- data.frame(
  study_removed = study_removed,
  estimate = loo$estimate,
  se = loo$se,
  ci.lb = loo$ci.lb,
  ci.ub = loo$ci.ub
)
loo_df <- loo_df %>%
  mutate(
    study_removed_plot = str_squish(
      str_replace(
        str_replace(as.character(study_removed), "^\\s*-+\\s*", ""),
        "^\\((.*)\\)$",
        "\\1"
      )
    )
  )
write_csv_safe(loo_df, file.path(tables_dir, "leave_one_study_out.csv"), row.names = FALSE)

# Influence (aggregated)
inf <- influence(m_ag)

extract_influence_metric <- function(inf_obj, candidates) {
  for (nm in candidates) {
    if (!is.null(inf_obj[[nm]])) return(inf_obj[[nm]])
  }

  if (!is.null(inf_obj$inf)) {
    inf_inner <- inf_obj$inf

    if (is.matrix(inf_inner) || is.data.frame(inf_inner)) {
      for (nm in candidates) {
        if (nm %in% colnames(inf_inner)) return(inf_inner[, nm])
      }
    }

    if (is.list(inf_inner)) {
      for (nm in candidates) {
        if (!is.null(inf_inner[[nm]])) return(inf_inner[[nm]])
      }

      # Some metafor versions return influence() with inf$inf as a list.rma,
      # whose $inf element contains the per-study diagnostics vectors.
      if (!is.null(inf_inner$inf) && is.list(inf_inner$inf)) {
        for (nm in candidates) {
          if (!is.null(inf_inner$inf[[nm]])) return(inf_inner$inf[[nm]])
        }
      }
    }
  }

  NULL
}

align_influence_vector <- function(x, n, ids = NULL) {
  if (is.null(x)) return(rep(NA_real_, n))
  x_num <- suppressWarnings(as.numeric(x))
  if (length(x_num) == n) return(x_num)

  if (!is.null(ids) && length(ids) == length(x_num)) {
    ids_num <- suppressWarnings(as.integer(ids))
    if (all(!is.na(ids_num)) && max(ids_num) <= n) {
      out <- rep(NA_real_, n)
      out[ids_num] <- x_num
      return(out)
    }
  }

  rep(NA_real_, n)
}

hat_vals <- extract_influence_metric(inf, c("hat"))
cook_vals <- extract_influence_metric(inf, c("cook.d", "cooks.d", "cooks_d"))

hat_vals <- align_influence_vector(hat_vals, nrow(dat_ag), ids = inf$ids)
cook_vals <- align_influence_vector(cook_vals, nrow(dat_ag), ids = inf$ids)

inf_df <- data.frame(
  Study = dat_ag$Study,
  hat = hat_vals,
  cooks_d = cook_vals
)
write_csv_safe(inf_df, file.path(tables_dir, "influence_measures.csv"), row.names = FALSE)

# -----------------------------
# FIGURES (based on study-aggregated effects)
# -----------------------------
get_forest_layout <- function(yi, vi) {
  se <- sqrt(vi)
  ci.lb <- yi - 1.96 * se
  ci.ub <- yi + 1.96 * se
  span <- diff(range(c(ci.lb, ci.ub), na.rm = TRUE))
  if (!is.finite(span) || span <= 0) span <- 1

  alim <- c(
    floor((min(ci.lb, na.rm = TRUE) - 0.10 * span) * 2) / 2,
    ceiling((max(ci.ub, na.rm = TRUE) + 0.10 * span) * 2) / 2
  )
  alim_span <- diff(alim)
  if (!is.finite(alim_span) || alim_span <= 0) alim_span <- 1

  # Push label column further left to avoid overlap with CIs/points.
  textpos <- c(alim[1] - 0.34 * alim_span, alim[2] + 0.02 * alim_span)
  xlim <- c(textpos[1] - 0.04 * alim_span, max(alim[2] + 0.05 * alim_span, textpos[2] + 0.01 * alim_span))

  list(
    alim = alim,
    # Keep text/CI region tight (avoid large blank left/right space).
    xlim = xlim,
    textpos = textpos
  )
}

# Forest plot (aggregated)
ord <- order(dat_ag$Study_Type, dat_ag$reference_label)
W_forest <- 2325
H_overall <- max(2800, 42 * nrow(dat_ag))
layout_overall <- get_forest_layout(dat_ag$yi[ord], dat_ag$vi[ord])
at_common <- pretty(layout_overall$alim, n = 6)
type_ord <- as.character(dat_ag$Study_Type[ord])
type_start_idx <- which(!duplicated(type_ord))
rows_overall <- rev(seq_along(ord)) + 2
if (length(type_start_idx) >= 2) {
  rows_overall[type_start_idx[2]:length(rows_overall)] <- rows_overall[type_start_idx[2]:length(rows_overall)] - 2
}
ylim_overall <- c(-2, max(rows_overall) + 3.0)
png(file.path(figures_dir, figure_names$diagnostics$forest_overall), width = W_forest, height = H_overall, res = 250)
par(mar = c(6, 1, 1, 1), cex.main = 1.8, cex.lab = 1.7, cex.axis = 1.35)
forest(dat_ag$yi[ord],
       vi = dat_ag$vi[ord],
       slab = dat_ag$reference_label[ord],
       rows = rows_overall,
       ylim = ylim_overall,
       alim = layout_overall$alim,
       xlim = layout_overall$xlim,
       textpos = layout_overall$textpos,
       at = at_common,
       xlab = "lnRR (study-aggregated)",
       cex.lab = 1.7,
       cex = 0.9,
       psize = 1.0,
       top = 0,
       header = FALSE,
       annotate = FALSE)

# Add subgroup headings above the first row of each study-source section.
if (length(type_start_idx) > 0) {
  heading_rows <- rows_overall[type_start_idx] + 1.15
  text(
    x = layout_overall$textpos[1],
    y = heading_rows,
    labels = type_ord[type_start_idx],
    pos = 4,
    cex = 1.15,
    font = 2
  )
}

addpoly(m_ag_overall, row = -1, mlab = "Overall (study-aggregated)")
dev.off()

# Funnel plot (aggregated)
png(file.path(figures_dir, figure_names$diagnostics$funnel), width=1800, height=1500, res=220)
funnel(m_ag_overall, xlab="lnRR", ylab="Standard error")
dev.off()

# Influence plot (Cook's D vs leverage)
p_inf <- ggplot(inf_df, aes(x = hat, y = cooks_d)) +
  geom_point(size = 2.4) +
  geom_text(aes(label = Study), size = 3.8, hjust = 0, vjust = 0, check_overlap = TRUE) +
  labs(x = "Leverage", y = "Cook's distance") +
  theme_minimal(base_size = 15) +
  theme(
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    axis.text.x = element_text(size = 14, color = "black"),
    axis.text.y = element_text(size = 14, color = "black")
  )
ggsave(file.path(figures_dir, figure_names$diagnostics$influence), p_inf, width = 9, height = 6, dpi = 300)

# Leave-one-out plot (aggregated)
p_loo <- ggplot(loo_df, aes(x = reorder(study_removed_plot, estimate), y = estimate)) +
  geom_hline(
    yintercept = as.numeric(coef(m_ag_overall)[1]),
    linetype = "dashed",
    linewidth = 0.6,
    color = "grey25"
  ) +
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub), width = 0.16, linewidth = 0.5) +
  geom_point(size = 2.1) +
  coord_flip(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.04))) +
  labs(x = "Removed Study", y = "lnRR estimate") +
  theme_classic(base_size = 22) +
  theme(
    axis.title.x = element_text(size = 28, face = "bold", margin = margin(t = 10)),
    axis.title.y = element_text(size = 28, face = "bold", margin = margin(r = 10)),
    axis.text.x = element_text(size = 27, color = "black"),
    axis.text.y = element_text(size = 24, color = "black"),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    plot.margin = margin(10, 22, 10, 14)
  )
n_loo <- nrow(loo_df)
loo_plot_height <- max(14, min(42, 0.28 * n_loo + 6))
ggsave(
  file.path(figures_dir, figure_names$diagnostics$loo),
  p_loo,
  width = 13.5,
  height = loo_plot_height,
  dpi = 320,
  bg = "white"
)

# Subgroup effect plots for the unamended-control and amended-control subsets.
subgroup_effect_specs <- list(
  list(supergroup = "Crops", label = "Crops", col = "Subgroup_Crop"),
  list(supergroup = "Biochar properties", label = "Feedstock", col = "Subgroup_Biochar_feedstock_materials"),
  list(supergroup = "Biochar properties", label = "Pyrolysis temperature", col = "Subgroup_Biochar_pyrolysis_temperature"),
  list(supergroup = "Biochar properties", label = "Biochar pH", col = "Subgroup_Biochar_pH"),
  list(supergroup = "Initial soil properties", label = "Soil classification", col = "Subgroup_Soil_classification"),
  list(supergroup = "Initial soil properties", label = "Soil texture", col = "Subgroup_Soil_texture"),
  list(supergroup = "Initial soil properties", label = "Clay content", col = "Subgroup_clay"),
  list(supergroup = "Initial soil properties", label = "Soil pH", col = "Subgroup_Soil_pH"),
  list(supergroup = "Initial soil properties", label = "Soil organic C", col = "Subgroup_Soil_organic_C"),
  list(supergroup = "Initial soil properties", label = "Soil total N", col = "Subgroup_Soil_total_N"),
  list(supergroup = "Initial soil properties", label = "Soil CEC", col = "Subgroup_Soil_CEC"),
  list(supergroup = "Management factors", label = "Treatments", col = "Subgroup_Treatment"),
  list(supergroup = "Management factors", label = "Biochar application rate", col = "Subgroup_Biochar_application_rate"),
  list(supergroup = "Management factors", label = "N fertilizer rate", col = "Subgroup_N_fertiliser_rate")
)

# Figure 1: compared with strict control
if (nrow(dat_strict_ctrl) > 0) {
  make_subgroup_effect_plot(
    df = dat_strict_ctrl,
    subset_name = "strict_control",
    title = "Biochar effects on crop yield (vs strict control)",
    out_basename = figure_names$subgroup$split_unamended,
    CV = CV_mid,
    min_k_level = min_k_subgroup_plots,
    specs = subgroup_effect_specs,
    split_series = TRUE
  )
  make_subgroup_effect_plot(
    df = dat_strict_ctrl,
    subset_name = "strict_control",
    title = "Biochar effects on crop yield (vs strict control)",
    out_basename = figure_names$subgroup$overall_unamended,
    CV = CV_mid,
    min_k_level = min_k_subgroup_plots,
    specs = subgroup_effect_specs,
    split_series = FALSE
  )
} else {
  message("Subgroup effect plot skipped: unamended-control subset is empty.")
}

# Figure 2: compared with amended control (matched scenarios)
dat_amended_ctrl <- dat_amended_ctrl_counts
if (nrow(dat_amended_ctrl) > 0) {
  make_subgroup_effect_plot(
    df = dat_amended_ctrl,
    subset_name = "amended_control",
    title = "Biochar effects on crop yield (vs amended control)",
    out_basename = figure_names$subgroup$split_amended,
    CV = CV_mid,
    min_k_level = min_k_subgroup_plots,
    specs = subgroup_effect_specs,
    split_series = TRUE
  )
  make_subgroup_effect_plot(
    df = dat_amended_ctrl,
    subset_name = "amended_control",
    title = "Biochar effects on crop yield (vs amended control)",
    out_basename = figure_names$subgroup$overall_amended,
    CV = CV_mid,
    min_k_level = min_k_subgroup_plots,
    specs = subgroup_effect_specs,
    split_series = FALSE
  )
  write_csv_safe(
    dat_amended_ctrl %>% select(effect_id, Study, Study_Type, control_regime, treatment_regime, scenario),
    file.path(tables_dir, "amended_control_subset_rows.csv"),
    row.names = FALSE
  )
} else {
  message("Subgroup effect plot skipped: amended-control subset is empty.")
}

# Figure 3: soil pH and biochar pH effects under unamended vs amended control
if (nrow(dat_strict_ctrl) > 0 && nrow(dat_amended_ctrl) > 0) {
  make_figure3_series_plots(
    df_nonfert = dat_strict_ctrl,
    df_amended = dat_amended_ctrl,
    df_all = dat,
    CV = CV_mid,
    min_k_cell = 10,
    min_k_soil_total = 10,
    out_basename_overall = figure_names$fig3$overall,
    out_basename_split = figure_names$fig3$split
  )
} else {
  message("Figure 3-like plot skipped: one or both required subsets are empty (unamended or amended).")
}

# Figure 5 analogue: effects by time since application (1 year, 2 years, \u22653 years)
if (nrow(dat_strict_ctrl) > 0 && nrow(dat_amended_ctrl) > 0) {
  make_figure5_series_plots(
    df_nonfert = dat_strict_ctrl,
    df_amended = dat_amended_ctrl,
    CV = CV_mid,
    min_k_year = 2,
    min_year_bins_per_study = 2,
    out_basename_overall = figure_names$fig5$overall,
    out_basename_split = figure_names$fig5$split
  )
} else {
  message("Figure 5-like time-interval plot skipped: one or both required subsets are empty (unamended or amended).")
}

# File checks
expected_figs <- c(
  figure_names$diagnostics$forest_overall,
  figure_names$diagnostics$funnel,
  figure_names$diagnostics$influence,
  figure_names$diagnostics$loo,
  paste0(figure_names$subgroup$split_unamended, ".png"),
  paste0(figure_names$subgroup$split_amended, ".png"),
  paste0(figure_names$subgroup$overall_unamended, ".png"),
  paste0(figure_names$subgroup$overall_amended, ".png"),
  "subgroup_soil_classification_kg_per_t.png",
  "subgroup_soil_texture_kg_per_t.png",
  "subgroup_clay_content_kg_per_t.png",
  "subgroup_soil_pH_kg_per_t.png",
  "subgroup_soil_organic_C_kg_per_t.png",
  "subgroup_soil_total_N_kg_per_t.png",
  "subgroup_soil_CEC_kg_per_t.png",
  "subgroup_biochar_feedstock_materials_kg_per_t.png",
  "subgroup_biochar_pyrolysis_temperature_kg_per_t.png",
  "subgroup_biochar_pH_kg_per_t.png",
  "subgroup_biochar_application_rate_kg_per_t.png",
  "subgroup_n_fertilizer_rate_kg_per_t.png",
  "subgroup_crop_kg_per_t.png",
  "subgroup_treatment_kg_per_t.png",
  paste0(figure_names$fig3$overall, ".png"),
  paste0(figure_names$fig3$split, ".png"),
  paste0(figure_names$fig5$overall, ".png"),
  paste0(figure_names$fig5$split, ".png")
)

fig_check <- data.frame(
  file = expected_figs,
  exists = file.exists(file.path(figures_dir, expected_figs)),
  size_bytes = ifelse(
    file.exists(file.path(figures_dir, expected_figs)),
    file.info(file.path(figures_dir, expected_figs))$size,
    NA_real_
  )
)
write_csv_safe(fig_check, file.path(tables_dir, "figure_file_checks.csv"), row.names = FALSE)

write_xlsx_safe <- function(sheets, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = "meta_analysis_stats_", tmpdir = dirname(path), fileext = ".xlsx")
  tryCatch({
    openxlsx::write.xlsx(sheets, file = tmp, overwrite = TRUE)
    ok <- suppressWarnings(file.copy(tmp, path, overwrite = TRUE))
    unlink(tmp)
    if (!isTRUE(ok)) stop("Could not write workbook (destination may be open/locked).")
    invisible(path)
  }, error = function(e) {
    if (file.exists(tmp)) unlink(tmp)
    alt <- if (grepl("\\.xlsx$", path, ignore.case = TRUE)) {
      sub("\\.xlsx$", paste0("_NEW_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx"), path, ignore.case = TRUE)
    } else {
      paste0(path, "_NEW_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx")
    }
    tmp2 <- tempfile(pattern = "meta_analysis_stats_", tmpdir = dirname(alt), fileext = ".xlsx")
    openxlsx::write.xlsx(sheets, file = tmp2, overwrite = TRUE)
    ok2 <- suppressWarnings(file.copy(tmp2, alt, overwrite = TRUE))
    unlink(tmp2)
    if (!isTRUE(ok2)) stop("Could not write workbook to fallback path.")
    message("Could not write: ", path)
    message("Reason: ", conditionMessage(e))
    message("Wrote instead: ", alt)
    invisible(alt)
  })
}

make_excel_sheet_names <- function(files) {
  # Excel: <= 31 chars, cannot contain : \\ / ? * [ ]
  cleaned <- tools::file_path_sans_ext(basename(files))
  cleaned <- gsub("[:\\\\/\\?\\*\\[\\]]", "_", cleaned)
  cleaned <- gsub("\\s+", " ", cleaned)
  cleaned <- trimws(cleaned)
  cleaned[cleaned == ""] <- "Sheet"

  out <- character(length(cleaned))
  used <- character(0)
  for (i in seq_along(cleaned)) {
    base <- substr(cleaned[i], 1, 31)
    name <- base
    if (name %in% used) {
      n <- 2
      repeat {
        suffix <- paste0("_", n)
        name <- substr(base, 1, 31 - nchar(suffix))
        name <- paste0(name, suffix)
        if (!(name %in% used)) break
        n <- n + 1
      }
    }
    out[i] <- name
    used <- c(used, name)
  }
  out
}

collapse_table_csv_paths <- function(paths) {
  if (length(paths) == 0) return(paths)

  info <- file.info(paths)
  keys <- basename(paths)
  keys <- sub("\\.csv$", "", keys, ignore.case = TRUE)
  keys <- sub("_NEW_[0-9]{8}_[0-9]{6}$", "", keys, perl = TRUE)
  is_new <- grepl("_NEW_[0-9]{8}_[0-9]{6}\\.csv$", basename(paths), perl = TRUE)

  ord <- order(keys, -as.numeric(info$mtime), is_new)
  paths_ord <- paths[ord]
  keys_ord <- keys[ord]
  keep <- !duplicated(keys_ord)
  paths_keep <- paths_ord[keep]
  keys_keep <- keys_ord[keep]

  # Deterministic ordering by logical table key.
  paths_keep[order(keys_keep)]
}

csv_paths_all <- sort(list.files(tables_dir, pattern = "\\.csv$", full.names = TRUE))
csv_paths <- collapse_table_csv_paths(csv_paths_all)
if (length(csv_paths) > 0) {
  sheet_names <- make_excel_sheet_names(csv_paths)
  sheets <- setNames(vector("list", length(csv_paths)), sheet_names)
  for (i in seq_along(csv_paths)) {
    sheets[[i]] <- tryCatch(
      read.csv(csv_paths[i], stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) data.frame(error = conditionMessage(e), stringsAsFactors = FALSE)
    )
  }
  if (length(csv_paths_all) != length(csv_paths)) {
    message(
      "Workbook export de-duplicated CSV table variants: ",
      length(csv_paths_all), " files -> ", length(csv_paths), " logical tables."
    )
  }
  stats_xlsx <- file.path(output_dir, "meta_analysis_stats.xlsx")
  wrote_main <- write_xlsx_safe(sheets, stats_xlsx)
  message("Wrote Excel workbook with all tables: ", wrote_main)

  stats_xlsx_tables <- file.path(tables_dir, "meta_analysis_stats.xlsx")
  wrote_tables <- write_xlsx_safe(sheets, stats_xlsx_tables)
  message("Wrote Excel workbook (copy) into tables folder: ", wrote_tables)
}

message("Meta-analysis pipeline completed (lnRR with CV-imputed sampling variances + descriptive subgroup summaries).")
message("Input: ", normalizePath(input_path))
message("Sheet: ", sheet_name)
message("Descriptive metric: ", kg_metric_col)
message("Output directory: ", normalizePath(output_dir))
message("Delta used for non-positive yield correction: ", signif(delta, 6))
message("CV grid: ", paste(CV_grid, collapse = ", "))
message("=== Meta-analysis pipeline end ===")
