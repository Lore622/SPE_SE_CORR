# new algorithm IAT Greenwald, Nosek e Banaji (2003), df-->IAT_2_exp

#1 Excluding trials >10,000ms
rm(list=ls())
library(readr)
library(dplyr)
library(tidyr)
IAT_2_exp <- read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/analysis/T2/IAT_2.csv")

length(unique(IAT_2_exp$participant))

# Let's exclude LFVI, GSMA, and JRHA
ids_exclude <- c("LFVI", "GSMA", "JRHA")

IAT_2_exp <- IAT_2_exp %>%
  filter(!participant %in% ids_exclude)

length(unique(IAT_2_exp$participant))




# let's remove all the raw with Na
IAT_2_exp <- IAT_2_exp[!(is.na(IAT_2_exp$type_trial) & 
                           is.na(IAT_2_exp$key_resp_blocco_3_exp.corr) &
                           is.na(IAT_2_exp$key_resp_blocco_3_exp.rt) &
                           is.na(IAT_2_exp$key_resp_blocco_3.rt) &
                           is.na(IAT_2_exp$key_resp_blocco_5.rt) &
                           is.na(IAT_2_exp$key_resp_blocco_3.corr) &
                           is.na(IAT_2_exp$key_resp_blocco_5.corr) &
                           is.na(IAT_2_exp$key_resp_blocco_5_exp.corr) &
                           is.na(IAT_2_exp$key_resp_blocco_5_exp.rt)), ]

length(unique(IAT_2_exp$participant))

# creating column rt ed acc for better data visualization:


IAT_2_clean <- IAT_2_exp %>%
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


summary(IAT_2_clean$rt)

n_over10k <- sum(IAT_2_clean$rt > 10, na.rm = TRUE)
n_over10k 

n_under300<-sum(IAT_2_clean$rt <0.3, na.rm=T)

#2 Excluding participants with >10% trial <300ms
# the denominator contains all the valid trial means number of trials under 10s
# of all 4 block

print(n=68,IAT_2_clean[IAT_2_clean$rt < 0.3,
                       c("participant", "type_trial", "rt")])
#### just looking at that would be informative that we dont exclude any participant but
# a closer look:
## Define the 4 critical blocks
crit_blocks <- c("blocco3_exp", "blocco5_exp", "blocco3_prct", "blocco5_prct")

##Subset only critical blocks from the cleaned data
dat_crit <- IAT_2_clean[IAT_2_clean$type_trial %in% crit_blocks, ]

##  Vectors for participant ID and RT
id <- dat_crit$participant
rt <- dat_crit$rt

## Logical vectors for valid and fast RT
valid_rt <- !is.na(rt)           # valid RT = not NA
fast_rt  <- valid_rt & (rt < 0.3)  # fast RT = <300 ms among valid

##  Number of fast trials per participant
n_fast <- tapply(fast_rt, id, sum, na.rm = TRUE)

## Total number of valid trials per participant
n_total <- tapply(valid_rt, id, sum, na.rm = TRUE)

##  Proportion of fast trials per participant
prop_fast <- n_fast / n_total

## Inspect maximum proportion and who would be excluded
max(prop_fast, na.rm = TRUE)
prop_fast[order(prop_fast, decreasing = TRUE)][1:10]

## Participants to exclude according to >10% fast trials
to_exclude <- names(prop_fast[prop_fast > 0.10])
to_exclude
#deleting participant RCJE:
IAT_2_clean <- IAT_2_clean[IAT_2_clean$participant != "RCJE", ]


summary(IAT_2_clean$rt)


# creating rt_pen--> error penalty of 600ms to the mean according to the algorithm
#calculating mean of each block and participant considering valid rt

m_rt2<-aggregate(rt~type_trial+participant, data = IAT_2_clean[IAT_2_clean$acc == 1, ], FUN=mean)
m_rt2<-data.frame(m_rt2)
names(m_rt2)[names(m_rt2) == "rt"] <- "mean_corr_block"
is.data.frame(m_rt2)

# 2) Merge direttamente su IAT_2_clean
IAT_2_clean <- merge(
  IAT_2_clean,
  m_rt2,
  by = c("participant", "type_trial"),
  all.x = TRUE,
  sort = FALSE
)

IAT_2_clean$rt_pen <- ifelse(
  IAT_2_clean$acc == 1,
  IAT_2_clean$rt,                  # se corretto → uso RT originale
  IAT_2_clean$mean_corr_block + 0.6  # se errore → media blocco + 0.6
)

summary(IAT_2_clean$rt_pen)
#Step 3 – (Opzionale) ricodifica 300–3000 ms
# 
# Qui vediamo decidiamo se usare anche la variante dell'algoritmo riportata nell’articolo:
#   
# latencies < 300 ms → ricodificate a 300 ms
# 
# latencies > 3000 ms → ricodificate a 3000 ms
# 
# Se la uso, la applico su rt_pen, non sulle RT originali:


low_outlier<-(IAT_2_clean[IAT_2_clean$rt_pen<0.200,])

#sono 11 con valori insensati sotto i 100ms quindi devo ricodificarli:
# li elimino:

IAT_2_clean<-(IAT_2_clean[IAT_2_clean$rt_pen>0.200,])

upp_outlier<-(IAT_2_clean[IAT_2_clean$rt_pen>3,])
nrow(upp_outlier)#27 li lascio
nrow(low_outlier)#5
#non conviene perchè escluderei 170 osservazioni in totale.

#estimating mean rt_pen for each participant and block:

m_rt_pen2<-aggregate(data=IAT_2_clean,FUN=mean,rt_pen~type_trial+participant )
m_rt_pen2

#SD pooled, estimating sd pooled for each participant based on rt_pen dei Practice SD (block3 and 5 prct) and experimental (block3 and 5 exp)ù
library(tidyr)
IAT_2_clean$block_sd<-ifelse(IAT_2_clean$type_trial=="blocco3_prct" |IAT_2_clean$type_trial=="blocco5_prct", "blocchi_prct", "blocchi_exp" )

sd_rt_pen2<-aggregate(data=IAT_2_clean,FUN=sd,rt_pen~block_sd+participant )
sd_rt_pen2
long_sd_rt_pen2<-sd_rt_pen2%>% pivot_wider(names_from= block_sd, values_from=rt_pen)
long_sd_rt_pen2<-rename(long_sd_rt_pen2,sd_pooled_exp=blocchi_exp)
long_sd_rt_pen2<-rename(long_sd_rt_pen2,sd_pooled_prct=blocchi_prct)
#estimating delta practice and exp for each participant
#delta_practice=mean(prct_incongr(block=5))-m(prct_congr(block=3))
#trying to trasform the df long for each participant

#delta_exp=mean(exp_incongr(block=5))-m(exp_congr(block=3))

library(tidyr)

long_m_rt_pen2<-m_rt_pen2 %>% pivot_wider(names_from = type_trial, values_from = rt_pen)

long_m_rt_pen2$delta_prct<-NaN
long_m_rt_pen2$delta_exp<-NaN
for( i in 1:nrow(long_m_rt_pen2)){
  long_m_rt_pen2$delta_prct[i]<-long_m_rt_pen2$blocco5_prct[i]-long_m_rt_pen2$blocco3_prct[i]
  long_m_rt_pen2$delta_exp[i]<-long_m_rt_pen2$blocco5_exp[i]-long_m_rt_pen2$blocco3_exp[i]
}

#calculating D score for practice and exp:

d_iat2<-merge(long_m_rt_pen2,long_sd_rt_pen2)


# D exp for each partcipant is 

for( i in 1:nrow(d_iat2)){
  d_iat2$d_prct[i]<-d_iat2$delta_prct[i]/d_iat2$sd_pooled_prct[i]
  d_iat2$d_exp[i]<-d_iat2$delta_exp[i]/d_iat2$sd_pooled_exp[i]
}
d_iat2$d_final2 <- (d_iat2$d_prct + d_iat2$d_exp) / 2
# Plots and descriptive stats for D-scores

par(mfrow = c(1,2))

hist(d_iat2$d_exp,  main = "IAT D-score (Experimental)", xlab = "D_exp")
abline(v = mean(d_iat2$d_exp, na.rm=TRUE), lwd = 2)

hist(d_iat2$d_prct, main = "IAT D-score (Practice)",    xlab = "D_prct")
abline(v = mean(d_iat2$d_prct, na.rm=TRUE), lwd = 2)

par(mfrow = c(1,1))

plot(d_iat2$d_prct, d_iat2$d_exp,
     xlab = "D_prct", ylab = "D_exp",
     main = "Practice vs Experimental D-scores")
abline(lm(d_exp ~ d_prct, data = d_iat2), lwd = 2)

cor(d_iat2$d_prct, d_iat2$d_exp, use = "pairwise.complete.obs")

summary_stats <- function(x) {
  c(N = sum(!is.na(x)),
    Mean = mean(x, na.rm=TRUE),
    SD = sd(x, na.rm=TRUE),
    Min = min(x, na.rm=TRUE),
    Max = max(x, na.rm=TRUE))
}

round(rbind(D_exp = summary_stats(d_iat2$d_exp),
            D_prct = summary_stats(d_iat2$d_prct),
            D_final = summary_stats(d_iat2$d_final2)), 3)


