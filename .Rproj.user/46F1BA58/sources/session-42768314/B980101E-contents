rm(list=ls())

library(readr)
library(dplyr)
library(tidyr)
library(stringr)

# SE3 — PROCESSING MATCHING TASK (2 conditions) + SAVING label/shape + trial_type
# Condition 1: Self-Square, Stranger-Triangle
# Condition 2: Self-Triangle, Stranger-Square


input_dir <- "C:/Users/39348/Desktop/SPE_SE_OSF_2/data/raw/data_raw_T3"

output_dir <- file.path(input_dir, "DATA_SE3_clean")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cols_common <- c(
  "participant",
  "condizione",
  "type_trial",
  "label",
  "shape"
)

cols_cond1 <- c("key_resp_trial_exp_qd.corr", "key_resp_trial_exp_qd.rt")
cols_cond2 <- c("key_resp_trial_exp_tr.corr", "key_resp_trial_exp_tr.rt")

read_opts <- list(
  header = TRUE,
  sep = ",",
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

csv_files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)
if (length(csv_files) == 0) stop("No .csv files found in: ", input_dir)

# Helper: extract condition number robustly
get_cond_num <- function(x){
  d <- str_extract(as.character(x), "\\d+")
  as.integer(d)
}

cleaned_list <- list()

for (f in csv_files) {
  cat("\n--- Processing:", basename(f), "---\n")
  
  df <- tryCatch({
    do.call(utils::read.csv, c(list(file = f), read_opts))
  }, error = function(e) {
    warning("Cannot read ", basename(f), " — skipping. Error: ", e$message)
    return(NULL)
  })
  if (is.null(df)) next
  
  if (!"condizione" %in% names(df)) {
    warning("File ", basename(f), ": missing 'condizione' — skipping.")
    next
  }
  
  unique_conditions <- unique(df$condizione)
  unique_conditions <- unique_conditions[!is.na(unique_conditions)]
  if (length(unique_conditions) == 0) {
    warning("File ", basename(f), ": no valid condition found — skipping.")
    next
  }
  
  for (cond in unique_conditions) {
    cond_num <- get_cond_num(cond)
    cat("  Processing condition:", cond, " (num=", cond_num, ")\n", sep="")
    
    df_cond <- df[df$condizione == cond & !is.na(df$condizione), ]
    if (nrow(df_cond) == 0) next
    
    if (identical(cond_num, 1L)) {
      specific_cols <- cols_cond1
      cat("    -> Condition 1: using qd columns\n")
    } else if (identical(cond_num, 2L)) {
      specific_cols <- cols_cond2
      cat("    -> Condition 2: using tr columns\n")
    } else {
      warning("    Unrecognized condition: ", cond, " — skipping.")
      next
    }
    
    cols_to_keep <- c(cols_common, specific_cols)
    
    present <- intersect(cols_to_keep, names(df_cond))
    missing <- setdiff(cols_to_keep, names(df_cond))
    if (length(missing) > 0) cat("    Missing columns:", paste(missing, collapse=", "), "\n")
    
    if (length(present) == 0) {
      warning("    None of the required columns are present — skipping.")
      next
    }
    
    df_clean <- df_cond[, present, drop = FALSE]
    
    # Standardize matching task RT/CORR column names
    if (identical(cond_num, 1L)) {
      if ("key_resp_trial_exp_qd.corr" %in% names(df_clean)) names(df_clean)[names(df_clean)=="key_resp_trial_exp_qd.corr"] <- "matching_task.corr"
      if ("key_resp_trial_exp_qd.rt"   %in% names(df_clean)) names(df_clean)[names(df_clean)=="key_resp_trial_exp_qd.rt"]   <- "matching_task.rt"
    } else if (identical(cond_num, 2L)) {
      if ("key_resp_trial_exp_tr.corr" %in% names(df_clean)) names(df_clean)[names(df_clean)=="key_resp_trial_exp_tr.corr"] <- "matching_task.corr"
      if ("key_resp_trial_exp_tr.rt"   %in% names(df_clean)) names(df_clean)[names(df_clean)=="key_resp_trial_exp_tr.rt"]   <- "matching_task.rt"
    }
    
    # Save cleaned file per file/condition
    base_name   <- tools::file_path_sans_ext(basename(f))
    cond_suffix <- paste0("_cond", cond_num)
    outname     <- file.path(output_dir, paste0(base_name, cond_suffix, "_cleaned.csv"))
    
    write.csv(df_clean, outname, row.names = FALSE)
    cat("    -> Saved:", outname, "\n")
    
    list_name <- paste0(basename(f), "_cond", cond_num)
    cleaned_list[[list_name]] <- df_clean
  }
}

# COMBINE + CREATE matching_task_3.csv with trial_type (match_self etc.)
if (length(cleaned_list) > 0) {
  
  cat("\n--- Combining all cleaned files ---\n")
  all_cols <- unique(unlist(lapply(cleaned_list, names)))
  
  cleaned_filled <- lapply(cleaned_list, function(d){
    miss <- setdiff(all_cols, names(d))
    if (length(miss) > 0) for (m in miss) d[[m]] <- NA
    d[all_cols]
  })
  
  combined <- do.call(rbind, cleaned_filled)
  
  combined_out <- file.path(output_dir, "SE_3_COMB.csv")
  write.csv(combined, combined_out, row.names = FALSE)
  cat("Combined file saved in:", combined_out, "\n")
  
  # ---- Matching task subset ----
  matching_rows <- !is.na(combined$matching_task.corr) | !is.na(combined$matching_task.rt)
  matching_df <- combined[matching_rows, ]
  
  # Check: if label/shape do not truly exist in the raw, they will be NA here
  if (!("label" %in% names(matching_df)) || !("shape" %in% names(matching_df))) {
    warning("WARNING: cannot find label/shape columns in the combined dataset.")
  }
  
  matching_keep <- c("participant","condizione","type_trial","label","shape","matching_task.corr","matching_task.rt")
  matching_keep <- intersect(matching_keep, names(matching_df))
  mc <- matching_df[, matching_keep, drop=FALSE]
  
  # Normalize shape
  mc$shape_type <- NA_character_
  mc$shape_type[grepl("square",   mc$shape, ignore.case = TRUE)] <- "square"
  mc$shape_type[grepl("triangle", mc$shape, ignore.case = TRUE)] <- "triangle"
  
  # Who is the label?
  mc$who <- NA_character_
  mc$who[toupper(mc$label) == "TU"]          <- "self"
  mc$who[toupper(mc$label) == "SCONOSCIUTO"] <- "other"
  
  # trial_type depends on condition (1 vs 2)
  mc$trial_type <- NA_character_
  cond_num_vec <- get_cond_num(mc$condizione)
  
  idx1 <- cond_num_vec == 1
  idx2 <- cond_num_vec == 2
  
  # COND 1: TU-square / SC-triangle
  mc$trial_type[idx1 & toupper(mc$label)=="TU"          & mc$shape_type=="square"]   <- "match_self"
  mc$trial_type[idx1 & toupper(mc$label)=="SCONOSCIUTO" & mc$shape_type=="triangle"] <- "match_other"
  mc$trial_type[idx1 & toupper(mc$label)=="TU"          & mc$shape_type=="triangle"] <- "nonmatch_self"
  mc$trial_type[idx1 & toupper(mc$label)=="SCONOSCIUTO" & mc$shape_type=="square"]   <- "nonmatch_other"
  
  # COND 2: TU-triangle / SC-square
  mc$trial_type[idx2 & toupper(mc$label)=="TU"          & mc$shape_type=="triangle"] <- "match_self"
  mc$trial_type[idx2 & toupper(mc$label)=="SCONOSCIUTO" & mc$shape_type=="square"]   <- "match_other"
  mc$trial_type[idx2 & toupper(mc$label)=="TU"          & mc$shape_type=="square"]   <- "nonmatch_self"
  mc$trial_type[idx2 & toupper(mc$label)=="SCONOSCIUTO" & mc$shape_type=="triangle"] <- "nonmatch_other"
  
  # Quick sanity checks
  print(table(mc$condizione, mc$trial_type, useNA="ifany"))
  print(table(mc$trial_type, mc$matching_task.corr, useNA="ifany"))
  
  matching_out <- file.path(output_dir, "matching_task_3.csv")
  write.csv(mc, matching_out, row.names = FALSE)
  cat("Matching Task subset saved in:", matching_out, "\n")
  cat("Matching Task rows:", nrow(mc), "\n")
  
} else {
  cat("\nNo cleaned files were created.\n")
}


