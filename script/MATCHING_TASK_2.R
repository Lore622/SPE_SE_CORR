# Analysis matching_task measured in T3

rm(list=ls())
library(readr)
library(ggplot2)
library(dplyr)
library(tidyr)

df_match2 <- read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/analysis/T3/matching_task_3.csv")
length(unique(df_match2$participant))

#check:

sort(table(df_match2$participant))

# 1) Count rows per participant
rows_per_participant <- table(df_match2$participant)

# 2) Identify participants with MORE than 200 rows
ids_gt200 <- names(rows_per_participant[rows_per_participant > 200])

# How many participants have >200 rows?
n_ids_gt200 <- length(ids_gt200)
n_ids_gt200

# Print their IDs (optional, but useful)
ids_gt200

# 3) Remove participants with >200 rows
df_match2 <- df_match2[ !(df_match2$participant %in% ids_gt200), ]

rows_after <- table(df_match2$participant)

# Confirm that no one has >200 rows anymore
any(rows_after > 200)

nrow(df_match2) 

length(unique(df_match2$participant))

colnames(df_match2)[colnames(df_match2) == "matching_task.corr"] <- "acc"
colnames(df_match2)[colnames(df_match2) == "matching_task.rt"]   <- "rt"
colnames(df_match2)[colnames(df_match2) == "trial_type"]   <- "cond"
colnames(df_match2)[colnames(df_match2) == "who"]   <- "label_type"

names(df_match2)
unique(df_match2$type_trial)
df_match2$type_trial<-NULL
unique(df_match2$condizione)
table(df_match2$cond,df_match2$participant)
summary(df_match2)

# Data cleaning
summary_df <- data.frame(
  id_subj = character(),
  identity_label = character(),
  mean_rt = numeric(),
  sd_rt = numeric(),
  stringsAsFactors = FALSE
)

cleaning <- function(df_match2){
  df_cleaned <- data.frame() 
  summary_local <- data.frame()
  subjects <- unique(df_match2$participant)
  conditions <- unique(df_match2$cond)
  
  for (s in subjects) {
    for (c in conditions) {
      current_subset <- df_match2[df_match2$participant == s & df_match2$cond == c, ]
      
      if (nrow(current_subset) == 0) next
      
      mean_rt <- mean(current_subset$rt, na.rm = TRUE)
      sd_rt <- sd(current_subset$rt, na.rm = TRUE)
      
      lower <- mean_rt - 3 * sd_rt
      upper <- mean_rt + 3 * sd_rt
      
      cleaned_subset <- current_subset[current_subset$rt >= lower & current_subset$rt <= upper, ]
      n_removed <- nrow(current_subset) - nrow(cleaned_subset)
      
      if (n_removed > 0) {
        cat("Removed", n_removed, "outliers for subject", s, "in condition", c, "\n")
      } else {
        cat("No outliers for", s, "-", c, "\n")
      }
      
      df_cleaned <- rbind(df_cleaned, cleaned_subset)
      
      # preserve original behavior of populating a global summary object
      summary_df <<- rbind(summary_df, data.frame(
        id_subj = s,
        identity_label = c,
        mean_rt = mean_rt,
        sd_rt = sd_rt,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  return(df_cleaned)
}

df_clean <- cleaning(df_match2)

#filter innly matching with acc==1

df_match <- df_clean[df_clean$cond %in% c("match_self", "match_other"), ]

df_match <- df_match[df_match$acc == 1, ]

df_match$identity <- factor(
  df_match$cond,
  levels = c("match_self", "match_other"),
  labels = c("YOU", "STRANGER")
)

# Visualization 
# Data Visualization

ggplot(df_match, aes(x = rt, fill = identity)) +
  geom_density(alpha = 0.4) +
  scale_fill_manual(
    values = c("YOU" = "cyan", "STRANGER" = "salmon"),
    name   = "Identity"
  ) +
  labs(
    x = "Reaction time (s)",
    y = "Density",
    title = "RT distribution — matching trials (YOU vs STRANGER)"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "right")

#mean RT both condition
aggregate(rt~identity,data=df_match, FUN=mean)

SPE2<-aggregate(rt~identity+participant,data=df_match, FUN=mean)

#computing mean RT difference between the two idenities

SPE_wide2 <- SPE2 %>%
  tidyr::pivot_wider(
    names_from  = identity,
    values_from = rt
  )

head(SPE_wide2)

# SPE 
SPE_wide2 <- SPE_wide2 %>%
  mutate(
    SPE  = STRANGER - YOU,    
    
  )
length(SPE_wide2$participant)

