# Analysis matching_task measured in T2
rm(list=ls())
library(readr)
library(ggplot2)
library(dplyr)
library(tidyr)
library(lme4)

df_exp <- read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/analysis/T2/matching_task_1.csv")

length(unique(df_exp$participant))

# Let's exclude LFVI, GSMA, and JRHA
ids_exclude <- c("LFVI", "GSMA", "JRHA")

df_exp <- df_exp %>%
  filter(!participant %in% ids_exclude)
length(unique(df_exp$participant))


colnames(df_exp)[colnames(df_exp) == "matching_task.corr"] <- "acc"
colnames(df_exp)[colnames(df_exp) == "matching_task.rt"]   <- "rt"
colnames(df_exp)[colnames(df_exp) == "trial_type"]         <- "cond"
colnames(df_exp)[colnames(df_exp) == "who"]                <- "label_type"

names(df_exp)
unique(df_exp$type_trial)
df_exp$type_trial <- NULL
unique(df_exp$condizione)
table(df_exp$cond, df_exp$participant)
summary(df_exp)

# Check condition balancing for a few subjects
length(unique(df_exp$participant))
subj5 <- unique(df_exp$participant)[1:5]

table(df_exp$cond[df_exp$participant %in% subj5],
      df_exp$participant[df_exp$participant %in% subj5])

# Number of errors (raw)
n_errors_raw <- sum(df_exp$acc == 0, na.rm = TRUE)
n_errors_raw

# Filter matching trials and compute errors in matching trials
df_match <- df_exp[df_exp$cond %in% c("match_self", "match_other"), ]
n_errors_match <- sum(df_match$acc == 0, na.rm = TRUE)

df_match <- df_match[df_match$acc == 1, ]

df_match$identity <- factor(
  df_match$cond,
  levels = c("match_self", "match_other"),
  labels = c("YOU", "STRANGER")
)

n_errors_match

# Data cleaning
summary_df <- data.frame(
  id_subj = character(),
  identity_label = character(),
  mean_rt = numeric(),
  sd_rt = numeric(),
  stringsAsFactors = FALSE
)

cleaning <- function(df_exp){
  df_cleaned <- data.frame() 
  summary_local <- data.frame()
  subjects <- unique(df_exp$participant)
  conditions <- unique(df_exp$cond)
  
  for (s in subjects) {
    for (c in conditions) {
      current_subset <- df_exp[df_exp$participant == s & df_exp$cond == c, ]
      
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

df_clean <- cleaning(df_match)

# Number of observations removed by the 3SD filter
n_total_obs_removed <- nrow(df_match) - nrow(df_clean)
n_total_obs_removed

# Group-level RTs after cleaning
aggregate(rt ~ cond, data = df_clean, FUN = mean)

# Check how many observations remain per participant (max = 100: 50 YOU + 50 STRANGER)
tab <- with(df_clean, table(participant, identity))
head(tab)

# Drop participants with fewer than 50 total observations
library(tidyverse)
tab <- data.frame(tab)
longtab <- tab %>% pivot_wider(names_from = identity, values_from = Freq)
longtab$YOU <- as.numeric(longtab$YOU)
longtab$STRANGER <- as.numeric(longtab$STRANGER)
longtab$obs <- longtab$YOU + longtab$STRANGER
summary(longtab$obs)

to_drop <- longtab$participant[longtab$obs < 50]
to_drop
length(to_drop)

df_clean <- df_clean[!(df_clean$participant %in% to_drop), ]
length(unique(df_clean$participant))
# Data visualization
ggplot(df_clean, aes(x = rt, fill = identity)) +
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

SPE <- aggregate(rt ~ identity + participant, data = df_clean, FUN = mean)

SPE_wide <- SPE %>%
  tidyr::pivot_wider(
    names_from  = identity,
    values_from = rt
  )

head(SPE_wide)

SPE_wide <- SPE_wide %>%
  mutate(
    SPE  = STRANGER - YOU,
  )

head(SPE_wide[, c("participant","YOU","STRANGER","SPE")], 10)

SPE_wide[order(SPE_wide$SPE, decreasing = TRUE),  c("participant","YOU","STRANGER","SPE")][1:5, ]
SPE_wide[order(SPE_wide$SPE, decreasing = FALSE), c("participant","YOU","STRANGER","SPE")][1:5, ]

# GLMM Gamma: rt ~ identity + (1|participant)
m_gamma <- glmer(
  rt ~ identity + (1|participant),
  data   = df_clean,
  family = Gamma(link = "log")
)
summary(m_gamma)
