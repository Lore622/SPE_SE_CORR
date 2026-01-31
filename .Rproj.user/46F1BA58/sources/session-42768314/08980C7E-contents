rm(list=ls())

input_dir <- "C:/Users/39348/Desktop/SPE_SE_OSF_2/data/raw/data_raw_T2"

output_dir <- file.path(input_dir, "DATA_SE2_clean")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# Define columns common to both conditions
cols_common <- c(
  "participant",
  "condizione",  # To identify the condition
  "type_trial",
  # IAT blocks (same for both conditions)
  "key_resp_blocco_3_exp.corr",
  "key_resp_blocco_3_exp.rt",
  "key_resp_blocco_5_exp.corr", 
  "key_resp_blocco_5_exp.rt",
  "key_resp_blocco_3.rt",
  "key_resp_blocco_3.corr",
  "key_resp_blocco_5.rt",
  "key_resp_blocco_5.corr",
  "label",        
  "shape",  
  # RSES
  "item",
  "slider_RSES.response",
  # First and last name
  "nome.text",
  "cognome.text"
)

# Columns specific to Condition 1 (square-self)
cols_cond1 <- c(
  "key_resp_trial_exp_qd.corr",  # accuracy (matching task)
  "key_resp_trial_exp_qd.rt"     # RT (matching task)
)

# Columns specific to Condition 2 (triangle-self)
cols_cond2 <- c(
  "key_resp_trial_exp_tr.corr",  # accuracy (matching task)
  "key_resp_trial_exp_tr.rt"     # RT (matching task)
)

# All possible columns (to check what is missing)
all_possible_cols <- c(cols_common, cols_cond1, cols_cond2)

# Read options
read_opts <- list(
  header = TRUE, 
  sep = ",", 
  stringsAsFactors = FALSE, 
  na.strings = c("", "NA")
)

# List csv files in the folder
csv_files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)

if (length(csv_files) == 0) {
  stop("No .csv file found in: ", input_dir)
}

# List to store cleaned data.frames
cleaned_list <- list()

# ==============================================================================
# LOOP TO PROCESS EACH FILE
# ==============================================================================

for (f in csv_files) {
  cat("\n--- Processing:", basename(f), "---\n")
  
  # Read the file
  df <- tryCatch({
    do.call(utils::read.csv, c(list(file = f), read_opts))
  }, error = function(e) {
    warning("Cannot read ", basename(f), " — skipping. Error: ", e$message)
    return(NULL)
  })
  
  if (is.null(df)) next
  
  # Check that the 'condizione' column exists
  if (!"condizione" %in% names(df)) {
    warning("File ", basename(f), ": missing column 'condizione' — skipping.")
    next
  }
  
  # Identify which condition is present in the file
  # We assume all rows in a file share the same condition
  unique_conditions <- unique(df$condizione)
  unique_conditions <- unique_conditions[!is.na(unique_conditions)]
  
  if (length(unique_conditions) == 0) {
    warning("File ", basename(f), ": no valid condition found — skipping.")
    next
  }
  
  if (length(unique_conditions) > 1) {
    warning("File ", basename(f), ": mixed conditions found — processing separately by condition.")
  }
  
  # Process each condition separately (in case of mixed conditions)
  for (cond in unique_conditions) {
    cat("  Processing condition:", cond, "\n")
    
    # Filter by condition
    df_cond <- df[df$condizione == cond & !is.na(df$condizione), ]
    
    if (nrow(df_cond) == 0) {
      cat("    No data for this condition.\n")
      next
    }
    
    # Determine which specific columns to use based on condition
    if (grepl("1", as.character(cond))) {
      # Condition 1: use qd columns (square)
      specific_cols <- cols_cond1
      cat("    -> Condition 1 detected: using qd columns (square-self)\n")
    } else if (grepl("2", as.character(cond))) {
      # Condition 2: use tr columns (triangle)
      specific_cols <- cols_cond2
      cat("    -> Condition 2 detected: using tr columns (triangle-self)\n")
    } else {
      warning("    Condition not recognized: ", cond, " — skipping.")
      next
    }
    
    # Combine common + condition-specific columns
    cols_to_keep <- c(cols_common, specific_cols)
    
    # Check which columns are present
    present <- intersect(cols_to_keep, names(df_cond))
    missing <- setdiff(cols_to_keep, names(df_cond))
    
    if (length(missing) > 0) {
      cat("    Missing columns: ", paste(missing, collapse = ", "), "\n")
    }
    
    if (length(present) == 0) {
      warning("    None of the required columns are present — skipping.")
      next
    }
    
    # Keep only the columns that exist
    df_clean <- df_cond[, present, drop = FALSE]
    
    # Rename matching-task columns for consistency
    # This makes downstream analyses easier
    if (grepl("1", as.character(cond))) {
      # Rename columns for Condition 1
      if ("key_resp_trial_exp_qd.corr" %in% names(df_clean)) {
        names(df_clean)[names(df_clean) == "key_resp_trial_exp_qd.corr"] <- "matching_task.corr"
      }
      if ("key_resp_trial_exp_qd.rt" %in% names(df_clean)) {
        names(df_clean)[names(df_clean) == "key_resp_trial_exp_qd.rt"] <- "matching_task.rt"
      }
    } else if (grepl("2", as.character(cond))) {
      # Rename columns for Condition 2
      if ("key_resp_trial_exp_tr.corr" %in% names(df_clean)) {
        names(df_clean)[names(df_clean) == "key_resp_trial_exp_tr.corr"] <- "matching_task.corr"
      }
      if ("key_resp_trial_exp_tr.rt" %in% names(df_clean)) {
        names(df_clean)[names(df_clean) == "key_resp_trial_exp_tr.rt"] <- "matching_task.rt"
      }
    }
    
    # Build output filename with condition suffix
    base_name <- tools::file_path_sans_ext(basename(f))
    cond_suffix <- paste0("_cond", gsub("[^0-9]", "", as.character(cond)))
    outname <- file.path(output_dir, paste0(base_name, cond_suffix, "_cleaned.csv"))
    
    # Save cleaned file
    write.csv(df_clean, outname, row.names = FALSE)
    cat("    -> Saved:", outname, "\n")
    
    # Add to list for later combination
    list_name <- paste0(basename(f), "_cond", gsub("[^0-9]", "", as.character(cond)))
    cleaned_list[[list_name]] <- df_clean
  }
}

# ==============================================================================
# COMBINE ALL CLEANED FILES INTO A SINGLE DATASET
# ==============================================================================

if (length(cleaned_list) > 0) {
  cat("\n--- Combining all cleaned files ---\n")
  
  # Collect all unique column names across all dataframes
  all_cols <- unique(unlist(lapply(cleaned_list, names)))
  
  # Fill missing columns with NA so rbind works
  cleaned_filled <- lapply(cleaned_list, function(d) {
    missing_cols <- setdiff(all_cols, names(d))
    if (length(missing_cols) > 0) {
      for (col in missing_cols) {
        d[[col]] <- NA
      }
    }
    # Reorder columns for consistency
    d[all_cols]
  })
  
  # Combine all dataframes
  combined <- do.call(rbind, cleaned_filled)
  combined$type_trial[combined$type_trial == "blocco5_prctc"] <- "blocco5_prct"
  # Save combined file
  combined_out <- file.path(output_dir, "SE_2_COMB.csv")
  
  
  write.csv(combined, combined_out, row.names = FALSE)
  cat("Combined file saved in:", combined_out, "\n")
  library(readr)
  SE_2_COMB<-read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/raw/data_raw_T2/DATA_SE2_CLEAN/SE_2_COMB.csv")
  SE_2_COMB$type_trial[SE_2_COMB$type_trial == "blocco5_prctc"] <- "blocco5_prct"
  unique(SE_2_COMB$type_trial)
  length(unique(SE_2_COMB$participant))
  length(unique(SE_2_COMB$participant))
  unique(SE_2_COMB$participant)
  unique(SE_2_COMB$type_trial)
  
  
  
  # ==============================================================================
  # EXTRACT SPECIFIC SUBSETS FOR ANALYSES
  # ==============================================================================
  
  cat("\n--- Extracting subsets for analyses ---\n")
  
  # 1. IAT SUBSET (blocks 3 and 5) — without filtering on type_trial
  IAT_cols <- c(
    "participant", "condizione", "type_trial",
    "key_resp_blocco_3_exp.corr", "key_resp_blocco_3_exp.rt",
    "key_resp_blocco_5_exp.corr", "key_resp_blocco_5_exp.rt",
    "key_resp_blocco_3.rt",       "key_resp_blocco_3.corr",
    "key_resp_blocco_5.rt",       "key_resp_blocco_5.corr"
  )
  
  # Keep only columns that actually exist in combined
  IAT_cols_present <- intersect(IAT_cols, names(combined))
  
  # Keep ALL rows, but only these columns
  IAT_clean <- combined[, IAT_cols_present, drop = FALSE]
  
  # Identify which columns are actual IAT measures (exclude IDs)
  iat_measures <- setdiff(IAT_cols_present,
                          c("participant", "condizione", "type_trial"))
  
  # Keep only rows with at least one non-NA in IAT measure columns
  IAT_clean <- IAT_clean[
    !apply(is.na(IAT_clean[, iat_measures, drop = FALSE]), 1, all),
  ]
  
  # Save IAT subset
  IAT_out <- file.path(output_dir, "IAT_2.csv")
  write.csv(IAT_clean, IAT_out, row.names = FALSE)
  cat("  -> IAT subset saved in:", IAT_out, "\n")
  cat("     IAT rows:", nrow(IAT_clean), "\n")
  
  
  # 2. MATCHING TASK SUBSET
  # Identify rows with matching task data
  matching_rows <- !is.na(combined$matching_task.corr) | !is.na(combined$matching_task.rt)
  matching_subset <- combined[matching_rows, ]
  
  # Select relevant columns
  matching_cols <- c("participant", "condizione", "type_trial", "label", "shape",
                     "matching_task.corr", "matching_task.rt")
  matching_cols_present <- intersect(matching_cols, names(matching_subset))
  matching_clean <- matching_subset[, matching_cols_present, drop = FALSE]
  
  
  # For convenience extract the df
  mc <- matching_clean
  
  # (Optional) normalize shape naming
  mc$shape_type <- NA_character_
  mc$shape_type[grepl("square",   mc$shape)] <- "square"
  mc$shape_type[grepl("triangle", mc$shape)] <- "triangle"
  
  # Column: who is the label? (self / other)
  mc$who <- NA_character_
  mc$who[mc$label == "TU"]          <- "self"
  mc$who[mc$label == "SCONOSCIUTO"] <- "other"
  mc$trial_type <- NA_character_
  
  ## INDICES FOR CONDITION 1 AND 2
  idx1 <- mc$condizione == "condizione 1"
  idx2 <- mc$condizione == "condizione 2"
  
  ## ----- CONDITION 1 -----
  # match_self (TU congruent)
  mc$trial_type[idx1 & mc$label == "TU" & mc$shape_type == "square"]    <- "match_self"
  # match_other (SC congruent)
  mc$trial_type[idx1 & mc$label == "SCONOSCIUTO" & mc$shape_type == "triangle"] <- "match_other"
  # nonmatch_self
  mc$trial_type[idx1 & mc$label == "TU" & mc$shape_type == "triangle"]  <- "nonmatch_self"
  # nonmatch_other
  mc$trial_type[idx1 & mc$label == "SCONOSCIUTO" & mc$shape_type == "square"]   <- "nonmatch_other"
  
  ## ----- CONDITION 2 -----
  # match_self (TU congruent)
  mc$trial_type[idx2 & mc$label == "TU" & mc$shape_type == "triangle"]  <- "match_self"
  # match_other (SC congruent)
  mc$trial_type[idx2 & mc$label == "SCONOSCIUTO" & mc$shape_type == "square"]   <- "match_other"
  # nonmatch_self
  mc$trial_type[idx2 & mc$label == "TU" & mc$shape_type == "square"]    <- "nonmatch_self"
  # nonmatch_other
  mc$trial_type[idx2 & mc$label == "SCONOSCIUTO" & mc$shape_type == "triangle"] <- "nonmatch_other"
  matching_clean <- mc
  table(matching_clean$condizione, matching_clean$trial_type, useNA = "ifany")
  table(matching_clean$trial_type, matching_clean$matching_task.corr, useNA = "ifany")
  
  
  # Save matching task subset
  matching_out <- file.path(output_dir, "matching_task_1.csv")
  write.csv(matching_clean, matching_out, row.names = FALSE)
  cat("  -> Matching Task subset saved in:", matching_out, "\n")
  cat("     Matching Task rows:", nrow(matching_clean), "\n")
  
  # 3. RSES SUBSET
  RSES_rows <- !is.na(combined$item) | !is.na(combined$slider_RSES.response)
  RSES_subset <- combined[RSES_rows, ]
  
  # Select relevant columns
  RSES_cols <- c("participant", "condizione", "item", "slider_RSES.response")
  RSES_cols_present <- intersect(RSES_cols, names(RSES_subset))
  RSES_clean <- RSES_subset[, RSES_cols_present, drop = FALSE]
  
  # Save RSES subset
  RSES_out <- file.path(output_dir, "RSES_2.csv")
  write.csv(RSES_clean, RSES_out, row.names = FALSE)
  cat("  -> RSES subset saved in:", RSES_out, "\n")
  cat("     RSES rows:", nrow(RSES_clean), "\n")
  
  
  ##############################################################  
  
  # 4. PARTICIPANT INFORMATION
  # Extract unique first/last names per participant
  participant_info <- combined[!is.na(combined$nome.text) | !is.na(combined$cognome.text), ]
  if (nrow(participant_info) > 0) {
    participant_info <- participant_info[, c("participant", "condizione", "nome.text", "cognome.text")]
    # Keep only the first occurrence for each participant
    participant_info <- participant_info[!duplicated(participant_info$participant), ]
    
    info_out <- file.path(output_dir, "participant_info.csv")
    write.csv(participant_info, info_out, row.names = FALSE)
    cat("  -> Participant info saved in:", info_out, "\n")
    cat("     Number of participants:", nrow(participant_info), "\n")
  }
  
  # ==============================================================================
  # FINAL REPORT
  # ==============================================================================
  
  cat("PROCESSING COMPLETED\n")
  cat("========================================\n")
  cat("Files created in:", output_dir, "\n")
  cat("- SE_2_COMBINED.csv: all combined data\n")
  cat("- IAT_data.csv: IAT blocks 3 and 5\n")
  cat("- matching_task_data.csv: matching task data\n")
  cat("- RSES_data.csv: RSES scale data\n")
  cat("- participant_info.csv: participant info\n")
  
} else {
  cat("\nNo cleaned files were created.\n")
}

SE_2_COMB<-read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/raw/data_raw_T2/DATA_SE2_CLEAN/SE_2_COMB.csv")
length(unique(SE_2_COMB$participant))
length(unique(SE_2_COMB$participant))
unique(SE_2_COMB$participant)

