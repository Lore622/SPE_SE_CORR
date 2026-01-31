# analysis of IAT measured in T1
# N=146

#1 Excluding trials >10,000ms

rm(list=ls())

library(readr)
library(dplyr)
library(tidyr)
IAT_1_exp <- read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/analysis/T1/IAT_1_exp.csv")

# excluding both FPMA and fmma

IAT_1_exp <- IAT_1_exp %>%
  filter(!participant %in% c("FPMA", "fmma"))

length(unique(IAT_1_exp$participant))

summary(IAT_1_exp$rt)

n_over10k <- sum(IAT_1_exp$rt > 10, na.rm = TRUE)
n_over10k 


IAT_1_exp[IAT_1_exp$rt > 10,
          c("participant", "type_trial", "rt")]
keep_rt <- !is.na(IAT_1_exp$rt) & IAT_1_exp$rt <= 10
IAT_1_clean <- IAT_1_exp[keep_rt, ]
summary(IAT_1_clean$rt)

#2 Excluding participants with >10% trial <300ms
# the denominator contains all the valid trial means number of trials under 10s
# of all 4 block

print(n=37,IAT_1_clean[IAT_1_clean$rt < 0.3,
          c("participant", "type_trial", "rt")])
#### just looking at that would be informative that we dont exclude any participant but
# a closer look:
## Define the 4 critical blocks
crit_blocks <- c("blocco3_exp", "blocco5_exp", "blocco3_prct", "blocco5_prct")

##Subset only critical blocks from the cleaned data
dat_crit <- IAT_1_clean[IAT_1_clean$type_trial %in% crit_blocks, ]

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

summary(IAT_1_clean$rt)


# creating rt_pen--> error penalty of 600ms to the mean according to the algorithm
#calculating mean of each block and participant considering valid rt

m_rt<-aggregate(rt~type_trial+participant, data = IAT_1_clean[IAT_1_clean$acc == 1, ], FUN=mean)
m_rt<-data.frame(m_rt)
names(m_rt)[names(m_rt) == "rt"] <- "mean_corr_block"
is.data.frame(m_rt)

# 2) Merge on IAT_1_clean
IAT_1_clean <- merge(
  IAT_1_clean,
  m_rt,
  by = c("participant", "type_trial"),
  all.x = TRUE,
  sort = FALSE
)

IAT_1_clean$rt_pen <- ifelse(
  IAT_1_clean$acc == 1,
  IAT_1_clean$rt,                  
  IAT_1_clean$mean_corr_block + 0.6  
)


summary(IAT_1_clean$rt_pen)
# In this analysis we REMOVE trials with rt_pen <= 200 ms (instead of winsorizing to 300 ms),
# because values < 200 ms are physiologically implausible for a valid response.


low_outlier<-(IAT_1_clean[IAT_1_clean$rt_pen<0.200,])


IAT_1_clean<-(IAT_1_clean[IAT_1_clean$rt_pen>0.200,])

upp_outlier<-(IAT_1_clean[IAT_1_clean$rt_pen>3,])
nrow(upp_outlier)#156
# We do not winsorize here because it would affect a substantial number of observations.
summary(IAT_1_clean$rt_pen)

# Next step: compute mean rt_pen per participant and per block.

#estimating mean rt_pen for each participant and block:

m_rt_pen<-aggregate(data=IAT_1_clean,FUN=mean,rt_pen~type_trial+participant )
m_rt_pen

#SD pooled, estimating sd pooled for each participant based on rt_pen dei Practice SD (block3 and 5 prct) and experimental (block3 and 5 exp)ù

IAT_1_clean$block_sd<-ifelse(IAT_1_clean$type_trial=="blocco3_prct" |IAT_1_clean$type_trial=="blocco5_prct", "blocchi_prct", "blocchi_exp" )

sd_rt_pen<-aggregate(data=IAT_1_clean,FUN=sd,rt_pen~block_sd+participant )
sd_rt_pen
long_sd_rt_pen<-sd_rt_pen%>% pivot_wider(names_from= block_sd, values_from=rt_pen)
long_sd_rt_pen<-rename(long_sd_rt_pen,sd_pooled_exp=blocchi_exp)
long_sd_rt_pen<-rename(long_sd_rt_pen,sd_pooled_prct=blocchi_prct)
#estimating delta practice and exp for each participant
#delta_practice=mean(prct_incongr(block=5))-m(prct_congr(block=3))
#trying to trasform the df long for each participant

#delta_exp=mean(exp_incongr(block=5))-m(exp_congr(block=3))


long_m_rt_pen<-m_rt_pen %>% pivot_wider(names_from = type_trial, values_from = rt_pen)

long_m_rt_pen$delta_prct<-NaN
long_m_rt_pen$delta_exp<-NaN
for( i in 1:nrow(long_m_rt_pen)){
  long_m_rt_pen$delta_prct[i]<-long_m_rt_pen$blocco5_prct[i]-long_m_rt_pen$blocco3_prct[i]
  long_m_rt_pen$delta_exp[i]<-long_m_rt_pen$blocco5_exp[i]-long_m_rt_pen$blocco3_exp[i]
}

#calculating D score for practice and exp:

d_iat1<-merge(long_m_rt_pen,long_sd_rt_pen)


# D exp for each partcipant is 

for( i in 1:nrow(d_iat1)){
  d_iat1$d_prct[i]<-d_iat1$delta_prct[i]/d_iat1$sd_pooled_prct[i]
  d_iat1$d_exp[i]<-d_iat1$delta_exp[i]/d_iat1$sd_pooled_exp[i]
}

head(d_iat1[, c("participant", "d_prct", "d_exp")])

#check:
par(mfrow = c(1,2))

hist(d_iat1$d_exp,  main = "IAT D-score (Experimental)", xlab = "D_exp")
abline(v = mean(d_iat1$d_exp, na.rm=TRUE), lwd = 2)

hist(d_iat1$d_prct, main = "IAT D-score (Practice)",    xlab = "D_prct")
abline(v = mean(d_iat1$d_prct, na.rm=TRUE), lwd = 2)

par(mfrow = c(1,1))
plot(d_iat1$d_prct, d_iat1$d_exp,
     xlab = "D_prct", ylab = "D_exp",
     main = "Practice vs Experimental D-scores")
abline(lm(d_exp ~ d_prct, data = d_iat1), lwd = 2)

cor(d_iat1$d_prct, d_iat1$d_exp, use = "pairwise.complete.obs")
summary_stats <- function(x) {
  c(N = sum(!is.na(x)),
    Mean = mean(x, na.rm=TRUE),
    SD = sd(x, na.rm=TRUE),
    Min = min(x, na.rm=TRUE),
    Max = max(x, na.rm=TRUE))
}

round(rbind(D_exp = summary_stats(d_iat1$d_exp),
            D_prct = summary_stats(d_iat1$d_prct)), 3)

