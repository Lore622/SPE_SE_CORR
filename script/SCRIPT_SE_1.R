#script data "manegement" of T1

rm(list=ls())

input_dir <- "C:/Users/39348/Desktop/SE_SPE_OSF_2/data/raw/data_raw_T1"

output_dir <- file.path(input_dir, "DATA_SE1_clean")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cols_to_keep <- c(
  "participant",
  "type_trial",
  "key_resp_blocco_3_exp.corr",
  "key_resp_blocco_3_exp.rt",
  "key_resp_blocco_5_exp.corr",
  "key_resp_blocco_5_exp.rt",
  "key_resp_blocco_3.rt",
  "key_resp_blocco_3.corr",
  "key_resp_blocco_5.rt",
  "key_resp_blocco_5.corr",
  "lettere",
  "likert.response",
  "stimoli",
  "slider_RSES.response",
  "nome.text",
  "cognome.text"
)


read_opts <- list(header = TRUE, sep = ",", stringsAsFactors = FALSE, na.strings = c("", "NA"))
# Elenco file csv nella cartella
csv_files <- list.files(input_dir, pattern = "\\.csv$", full.names = TRUE)

if (length(csv_files) == 0) {
  stop("Nessun file .csv trovato in: ", input_dir)
}


# Lista per salvare i data.frame puliti (opzionale)
cleaned_list <- list()
for (f in csv_files) {
  cat("\n--- Processing:", basename(f), "---\n")
  
  df <- tryCatch({
    # leggi il file (usiamo do.call per passare opzioni facilmente)
    do.call(utils::read.csv, c(list(file = f), read_opts))
  }, error = function(e) {
    warning("Non posso leggere ", basename(f), " — salto. Errore: ", e$message)
    return(NULL)
  })
  
  if (is.null(df)) next
  
  # quali delle colonne richieste sono presenti in questo file?
  present <- intersect(cols_to_keep, names(df))
  missing <- setdiff(cols_to_keep, names(df))
  
  if (length(missing) > 0) {
    warning("File ", basename(f), ": mancano queste colonne richieste: ", paste(missing, collapse = ", "))
  }
  if (length(present) == 0) {
    warning("File ", basename(f), ": nessuna delle colonne richieste presente — salto.")
    next
  }
  
  # seleziono solo le colonne presenti (mantengo l'ordine di 'cols_to_keep')
  df_clean <- df[, present, drop = FALSE]
  
  # (Se vuoi, qui puoi forzare tipi: es. df_clean$RT <- as.numeric(df_clean$RT))
  
  # costruisco nome file di output e salvo
  outname <- file.path(output_dir, paste0(tools::file_path_sans_ext(basename(f)), "_cleaned.csv"))
  write.csv(df_clean, outname, row.names = FALSE)
  cat(" -> Salvato:", outname, "\n")
  
  # aggiungo alla lista per poi combinare (opzionale)
  cleaned_list[[basename(f)]] <- df_clean
}



# MERGIAMO
# Se vogliamo unire tutti i cleaned in un unico file (utile per analisi a soggetto/trial)
if (length(cleaned_list) > 0) {
  # riempio colonne mancanti con NA per permettere rbind
  all_cols <- unique(unlist(lapply(cleaned_list, names)))
  cleaned_filled <- lapply(cleaned_list, function(d) {
    missing_cols <- setdiff(all_cols, names(d))
    if (length(missing_cols) > 0) d[missing_cols] <- NA
    d[all_cols]  # riordina colonne
  })
  combined <- do.call(rbind, cleaned_filled)
  
  combined_out <- file.path(output_dir, "SE_1_COMB.csv")
  write.csv(combined, combined_out, row.names = FALSE)
  cat("\nCombined saved to:", combined_out, "\n")
} else {
  cat("\nNessun file pulito creato.\n")
}


##### 
#"C:\Users\39348\Desktop\DATA_SE_1\data\DATA_SE1_clean\SE_1_COMB.csv"

library(readr)
SE_1_COMB <- read_csv("C:/Users/39348/Desktop/SE_SPE_OSF/data/raw/data_raw_T1/DATA_SE1_clean/SE_1_COMB.csv",
                      col_types = cols(
                        nome.text = col_character(),
                        cognome.text = col_character(),
                        lettere = col_character()
                      ))

View(SE_1_COMB)
length(unique(SE_1_COMB$participant))


# Rename blocco5_prctc -> blocco5_prct
SE_1_COMB$type_trial[SE_1_COMB$type_trial == "blocco5_prctc"] <- "blocco5_prct"

# Check
unique(SE_1_COMB$type_trial)


IAT_1<-subset(SE_1_COMB,select=c("participant","type_trial","key_resp_blocco_3_exp.corr",
                                 "key_resp_blocco_3_exp.rt",
                                 "key_resp_blocco_5_exp.corr","key_resp_blocco_3.rt",
                                 "key_resp_blocco_3.corr",
                                 "key_resp_blocco_5.rt",
                                 "key_resp_blocco_5.corr",
                                 "key_resp_blocco_5_exp.rt"))
View(IAT_1)
IAT_1_exp<-IAT_1[IAT_1$type_trial=="blocco3_exp" | IAT_1$type_trial=="blocco5_exp"  | IAT_1$type_trial=="blocco3_prct"  | IAT_1$type_trial=="blocco5_prct"   ,]
View(IAT_1_exp)

#rimuoviamo le righe con tutti NA:
IAT_1_exp <- IAT_1_exp[!(is.na(IAT_1_exp$type_trial) & 
                           is.na(IAT_1_exp$key_resp_blocco_3_exp.corr) &
                           is.na(IAT_1_exp$key_resp_blocco_3_exp.rt) &
                           is.na(IAT_1_exp$key_resp_blocco_3.rt) &
                           is.na(IAT_1_exp$key_resp_blocco_5.rt) &
                           is.na(IAT_1_exp$key_resp_blocco_3.corr) &
                           is.na(IAT_1_exp$key_resp_blocco_5.corr) &
                           is.na(IAT_1_exp$key_resp_blocco_5_exp.corr) &
                           is.na(IAT_1_exp$key_resp_blocco_5_exp.rt)), ]

length(unique(IAT_1_exp$participant))

#creating column rt ed acc for better data visualization:

library(dplyr)

IAT_1_exp <- IAT_1_exp %>%
  mutate(
    rt = case_when(
      type_trial == "blocco3_exp" ~ key_resp_blocco_3_exp.rt,
      type_trial == "blocco5_exp" ~ key_resp_blocco_5_exp.rt,
      type_trial == "blocco3_prct" ~ key_resp_blocco_3.rt,
      type_trial == "blocco5_prct" ~ key_resp_blocco_5.rt,
      TRUE ~ NA_real_  # default per altri casi
    ),
    acc = case_when(
      type_trial == "blocco3_exp" ~ key_resp_blocco_3_exp.corr,
      type_trial == "blocco5_exp" ~ key_resp_blocco_5_exp.corr,
      type_trial == "blocco3_prct" ~ key_resp_blocco_3.corr,
      type_trial == "blocco5_prct" ~ key_resp_blocco_5.corr,
      TRUE ~ NA_real_  # default per altri casi
    )
  )


View(IAT_1_exp)
# nome del file da creare
out_IAT <- file.path(output_dir, "IAT_1_exp.csv")

write.csv(IAT_1_exp, out_IAT, row.names = FALSE)
#altro script per algoritmo nuovo...


###### ora facciamolo per NLT e RSES tenendo conto anche iniziali nomi ogni soggetto:

NLT<-subset(SE_1_COMB,select=c("participant","type_trial", "lettere",
                                    "likert.response",
                                    "nome.text",
                                    "cognome.text"))
View(NLT)

NLT<-NLT[!(is.na(NLT$lettere)& is.na(NLT$likert.response) & is.na(NLT$nome.text) & is.na(NLT$cognome.text)),]

out_NLT <- file.path(output_dir, "NLT_1.csv")

write.csv(NLT, out_NLT, row.names = FALSE)

RSES_1<-subset(SE_1_COMB,select=c("participant","stimoli",
                                "slider_RSES.response"))

out_RSES <- file.path(output_dir, "RSES_1.csv")

write.csv(RSES_1, out_RSES, row.names = FALSE)

