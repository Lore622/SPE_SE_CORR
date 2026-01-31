#FILE SCRIPT OF THE CORRELATION


# function to “standardize/normalize” IDs
standardize_id <- function(x) {
  x <- toupper(x)                  # all uppercase
  x <- gsub("\\s+", "", x)         # remove all spaces
  x <- gsub("[^A-Z0-9]", "", x)    # remove everything that is not a letter or number
  x
}

#check numerosity:

# --- T1: partecipanti con TUTTE le misure T1 (IAT + NLT + RSES)
p_T1 <- Reduce(intersect, list(
  unique(standardize_id(d_iat1$participant)),
  unique(standardize_id(NLT_final$participant)),
  unique(standardize_id(scoring_RSES$participant))
))

# --- T2: qui dipende da cosa intendi per "T2 participants"
# (A) Se intendi "batteria completa T2" (IAT2 + RSES2 + SPE):
p_T2_full <- Reduce(intersect, list(
  unique(standardize_id(d_iat2$participant)),
  unique(standardize_id(scoring_RSES2$participant)),
  unique(standardize_id(SPE_wide$participant))
))

# (B) Se intendi "ha almeno SPE in T2" (utile per correlazioni SPE_T2 con misure T1):
p_T2_SPE <- unique(standardize_id(SPE_wide$participant))

# --- Entrambe le sessioni:
p_both_full <- intersect(p_T1, p_T2_full)    # entrambe + batteria completa T2
p_both_SPE  <- intersect(p_T1, p_T2_SPE)     # entrambe + SPE disponibile in T2




length(p_T1)
length(p_T2_full)
length(p_both_full)
length(p_both_SPE)


## IAT D-score per subject
iat_scores <- data.frame(
  participant_IAT = d_iat1$participant,
  id_std          = standardize_id(d_iat1$participant),
  IAT_D           = d_iat1$d_final
)

head(iat_scores)

#NLT

nlt_scores <- data.frame(
  participant_NLT = NLT_final$participant,
  id_std          = standardize_id(NLT_final$participant),
  NLT_score       = NLT_final$NLT_score
)

head(nlt_scores)


#RSES

rses_scores <- data.frame(
  participant_RSES = scoring_RSES$participant,
  id_std           = standardize_id(scoring_RSES$participant),
  RSES_total       = scoring_RSES$score
)

head(rses_scores)
length(unique(rses_scores$participant_RSES))
#SPE

spe_scores <- data.frame(
  participant_SPE = SPE_wide$participant,
  id_std          = standardize_id(SPE_wide$participant),
  SPE             = SPE_wide$SPE   
)

head(spe_scores)
length(unique(spe_scores$participant_SPE))


## IAT + NLT
df12 <- merge(iat_scores, nlt_scores, by = "id_std")

## (IAT + NLT) + RSES
df123 <- merge(df12, rses_scores, by = "id_std")

## (IAT + NLT + RSES) + SPE
df_all <- merge(df123, spe_scores, by = "id_std")


df_all$participant <- df_all$id_std
numeric_df <- df_all[, c("SPE", "IAT_D", "NLT_score", "RSES_total")]

summary(numeric_df)

cor_matrix <- cor(numeric_df, use = "pairwise.complete.obs")
cor_matrix



cor_SPE_IAT  <- cor(df_all$SPE, df_all$IAT_D,      use = "pairwise.complete.obs")
cor_SPE_NLT  <- cor(df_all$SPE, df_all$NLT_score,  use = "pairwise.complete.obs")
cor_SPE_RSES <- cor(df_all$SPE, df_all$RSES_total, use = "pairwise.complete.obs")

cor_SPE_IAT
cor_SPE_NLT
cor_SPE_RSES

#N for each cor
N_SPE_IAT  <- sum(complete.cases(df_all$SPE, df_all$IAT_D))
N_SPE_NLT  <- sum(complete.cases(df_all$SPE, df_all$NLT_score))
N_SPE_RSES <- sum(complete.cases(df_all$SPE, df_all$RSES_total))

N_SPE_IAT
N_SPE_NLT
N_SPE_RSES




cor.test(df_all$SPE, df_all$IAT_D)
cor.test(df_all$SPE, df_all$NLT_score)
cor.test(df_all$SPE, df_all$RSES_total)
nrow(df_all)
head(df_all)
cor_matrix



################# correlation 2:

## IAT D-score per subject
iat_scores2 <- data.frame(
  participant_IAT = d_iat2$participant,
  id_std          = standardize_id(d_iat2$participant),
  IAT_D           = d_iat2$d_final
)

head(iat_scores2)




#RSES

rses_scores2 <- data.frame(
  participant_RSES = scoring_RSES2$participant,
  id_std           = standardize_id(scoring_RSES2$participant),
  RSES_total       = scoring_RSES2$score
)

head(rses_scores2)


df_SE_2<- merge(iat_scores2, rses_scores2, by = "id_std")
df_all2 <- merge(df_SE_2, spe_scores, by = "id_std")

numeric_df2 <- df_all2[, c("SPE", "IAT_D", "RSES_total")]
summary(numeric_df2)
cor_matrix2 <- cor(numeric_df2, use = "pairwise.complete.obs")
cor_matrix2
cor_SPE_IAT2  <- cor(df_all2$SPE, df_all2$IAT_D,      use = "pairwise.complete.obs")
cor_SPE_RSES2 <- cor(df_all2$SPE, df_all2$RSES_total, use = "pairwise.complete.obs")

cor_SPE_IAT2

cor_SPE_RSES2
cor.test(df_all2$SPE, df_all2$IAT_D)
cor.test(df_all2$SPE, df_all2$RSES_total)
nrow(df_all2)
head(df_all2)
cor_matrix2
#RSES with SPE---> r=0.21
#IAT with SPE-->0.05
#IAT with RSES-->0.128


########################
# 1) IAT1 vs IAT2
########################

# Merge on standardized codes
df_IAT_12 <- merge(
  iat_scores, 
  iat_scores2,
  by = "id_std",
  suffixes = c("_T1", "_T2")
)

# Check that original IDs match
table(df_IAT_12$participant_IAT_T1 == df_IAT_12$participant_IAT_T2)

# Simple correlation
cor_IAT_12 <- cor(
  df_IAT_12$IAT_D_T1,
  df_IAT_12$IAT_D_T2,
  use = "pairwise.complete.obs"
)
cor_IAT_12

# Significance test
cor.test(
  df_IAT_12$IAT_D_T1,
  df_IAT_12$IAT_D_T2
)


########################
# 2) RSES1 vs RSES2
########################

df_RSES_12 <- merge(
  rses_scores,
  rses_scores2,
  by = "id_std",
  suffixes = c("_T1", "_T2")
)

# Check ID alignment
table(df_RSES_12$participant_RSES_T1 == df_RSES_12$participant_RSES_T2)

# Simple correlation
cor_RSES_12 <- cor(
  df_RSES_12$RSES_total_T1,
  df_RSES_12$RSES_total_T2,
  use = "pairwise.complete.obs"
)
cor_RSES_12

# Significance test
cor.test(
  df_RSES_12$RSES_total_T1,
  df_RSES_12$RSES_total_T2
)


####################################################################################################
####################################################################################################

# N used in a correlation between two variables (pairwise complete cases)
n_pair <- function(df, x, y) sum(complete.cases(df[, c(x, y)]))

# -----------------------------
# 1) N soggetti che hanno fatto sia T1 che T2 (intersezione)
# -----------------------------
N_IAT_T1_T2  <- length(unique(df_IAT_12$id_std))   # IAT in T1 AND IAT in T2
N_RSES_T1_T2 <- length(unique(df_RSES_12$id_std))  # RSES in T1 AND RSES in T2

N_IAT_T1_T2
N_RSES_T1_T2

# -----------------------------
# 2) N per correlazioni longitudinali (T1 vs T2)
# -----------------------------
N_cor_IAT_T1_T2  <- n_pair(df_IAT_12,  "IAT_D_T1", "IAT_D_T2")
N_cor_RSES_T1_T2 <- n_pair(df_RSES_12, "RSES_total_T1", "RSES_total_T2")

N_cor_IAT_T1_T2
N_cor_RSES_T1_T2

# -----------------------------
# 3) N per correlazioni SPE (T2) con misure T2
# -----------------------------
N_cor_SPE_IAT_T2  <- n_pair(df_all2, "SPE", "IAT_D")
N_cor_SPE_RSES_T2 <- n_pair(df_all2, "SPE", "RSES_total")

N_cor_SPE_IAT_T2
N_cor_SPE_RSES_T2

# -----------------------------
# 4) N per correlazioni SPE (T2) con misure T1
# (df_all contiene SPE + IAT_T1 + NLT_T1 + RSES_T1)
# -----------------------------
N_cor_SPE_IAT_T1  <- n_pair(df_all, "SPE", "IAT_D")
N_cor_SPE_NLT_T1  <- n_pair(df_all, "SPE", "NLT_score")
N_cor_SPE_RSES_T1 <- n_pair(df_all, "SPE", "RSES_total")

N_cor_SPE_IAT_T1
N_cor_SPE_NLT_T1
N_cor_SPE_RSES_T1

# -----------------------------
# 5) N per correlazioni tra misure T1 (IAT, NLT, RSES)
# (df123 contiene IAT_T1 + NLT_T1 + RSES_T1)
# -----------------------------
N_cor_IAT_NLT_T1  <- n_pair(df123, "IAT_D", "NLT_score")
N_cor_IAT_RSES_T1 <- n_pair(df123, "IAT_D", "RSES_total")
N_cor_NLT_RSES_T1 <- n_pair(df123, "NLT_score", "RSES_total")

N_cor_IAT_NLT_T1
N_cor_IAT_RSES_T1
N_cor_NLT_RSES_T1


####################################################################################################
####################################################################################################

# Correlazioni longitudinali T1–T2
# 
# IAT_T1 vs IAT_T2: N = 90
# 
# RSES_T1 vs RSES_T2: N = 90
# 
# Correlazioni tra SPE (misurato in T2) e misure raccolte in T2
# 
# SPE_T2 vs IAT_T2: N = 105
# 
# SPE_T2 vs RSES_T2: N = 105
# 
# Correlazioni cross-time tra SPE (misurato in T2) e misure raccolte in T1
# 
# SPE_T2 vs IAT_T1: N = 84
# 
# SPE_T2 vs NLT_T1: N = 84
# 
# SPE_T2 vs RSES_T1: N = 84
# 
# Correlazioni tra misure raccolte in T1
# 
# IAT_T1 vs NLT_T1: N = 146
# 
# IAT_T1 vs RSES_T1: N = 146
# 
# NLT_T1 vs RSES_T1: N = 146

############################################
#correlation between spe in T3 and self esteem 


# SPE in T3 (same ID standardization as above)
spe_scores3 <- data.frame(
  participant_SPE_T3 = SPE_wide2$participant,
  id_std             = standardize_id(SPE_wide2$participant),
  SPE_T3             = SPE_wide2$SPE
)

# -----------------------------------------
# 1) SPE_T2 vs SPE_T3
# SPE_T2 is in spe_scores as column "SPE"
# -----------------------------------------
df_SPE_23 <- merge(
  spe_scores[, c("id_std", "SPE")],
  spe_scores3[, c("id_std", "SPE_T3")],
  by = "id_std"
)

N_SPE_T2_T3 <- n_pair(df_SPE_23, "SPE", "SPE_T3")
N_SPE_T2_T3

cor_SPE_T2_T3 <- cor(df_SPE_23$SPE, df_SPE_23$SPE_T3, use = "pairwise.complete.obs")
cor_SPE_T2_T3

cor.test(df_SPE_23$SPE, df_SPE_23$SPE_T3)

# -----------------------------------------
# 2) RSES_T2 vs SPE_T3
# RSES_T2 is in rses_scores2 as column "RSES_total"
# -----------------------------------------
df_RSES2_SPE3 <- merge(
  rses_scores2[, c("id_std", "RSES_total")],
  spe_scores3[, c("id_std", "SPE_T3")],
  by = "id_std"
)

N_RSES_T2_SPE_T3 <- n_pair(df_RSES2_SPE3, "RSES_total", "SPE_T3")
N_RSES_T2_SPE_T3

cor_RSES_T2_SPE_T3 <- cor(df_RSES2_SPE3$RSES_total, df_RSES2_SPE3$SPE_T3, use = "pairwise.complete.obs")
cor_RSES_T2_SPE_T3

cor.test(df_RSES2_SPE3$RSES_total, df_RSES2_SPE3$SPE_T3)
