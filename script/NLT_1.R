rm(list=ls())

library(readr)
library(dplyr)
library(tidyr)
#script NLT

NLT <- read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/analysis/T1/NLT_1.csv")
length(unique(NLT$participant))
# excluding both FPMA and fmma
NLT <- NLT %>%
  filter(!participant %in% c("FPMA", "fmma"))

length(unique(NLT$participant))

# df name-->NLT
#deleting raw type_trial
NLT$type_trial<-NULL

# Converting in lower case and deleting extra spaces
# take the first letter for those who mistakenly put their entire name/surname
NLT$nome.text <- substr(gsub(" ", "", toupper(NLT$nome.text)), 1, 1)
NLT$cognome.text <- substr(gsub(" ", "", toupper(NLT$cognome.text)), 1, 1)

NLT$nome.text[NLT$participant == "ABAN"] <- "A"
NLT$cognome.text[NLT$participant == "MFCH"] <- "F"
# check
aggregate(cbind(nome.text, cognome.text) ~ participant, 
          data = NLT, 
          FUN = function(x) unique(na.omit(x)))
aggregate(cbind(nome.text, cognome.text) ~ participant, 
          data = NLT, 
          FUN = unique)
#inizio script

NLT$is_initial <- 0
id <- unique(NLT$participant)

for (i in 1:length(id)) {

  name_id <- unique(NLT$nome.text[!is.na(NLT$nome.text) & NLT$participant == id[i]])
  surname_id <- unique(NLT$cognome.text[!is.na(NLT$cognome.text) & NLT$participant == id[i]])
  

  if (length(name_id) == 1 & length(surname_id) == 1) {
    NLT$is_initial[NLT$participant == id[i] & 
                     (NLT$lettere == name_id | NLT$lettere == surname_id)] <- 1
  }
}


# check
aggregate(lettere ~ participant, data = NLT[NLT$is_initial == 1, ], FUN = unique)

#for each participant calculating mean score for letters is_initial == 1 and is_initial == 0
mean_init<-aggregate(likert.response ~ participant, data = NLT[NLT$is_initial == 1, ], FUN=mean)

mean_noninit<-aggregate(likert.response ~ participant, data = NLT[NLT$is_initial == 0, ], FUN=mean)
names(mean_init)[names(mean_init) == "likert.response"]    <- "mean_initials"
names(mean_noninit)[names(mean_noninit) == "likert.response"] <- "mean_non_initials"

NLT_final<-merge(mean_init, mean_noninit, by="participant", all=T)
NLT_final$NLT_score <- 
NLT_final$mean_initials - NLT_final$mean_non_initials

summary(NLT_final$NLT_score)
head(NLT_final)
#check

count(NLT_final[(NLT_final$NLT_score>0),])
count(NLT_final[(NLT_final$NLT_score==0),])
count(NLT_final[(NLT_final$NLT_score<0),])

#visualization:
x <- NLT_final$NLT_score
boxplot(x, horizontal = TRUE,
        main = "NLT score distribution",
        xlab = "NLT score",
        col = "grey90", border = "black")
stripchart(x, method = "jitter", add = TRUE, pch = 16)
abline(v = 0, lwd = 2, lty = 2)
x <- na.omit(NLT_final$NLT_score)

#descriptive:
out <- c(
  N = length(x),
  Mean = mean(x),
  SD = sd(x),
  Min = min(x),
  Max = max(x),
  N_pos = sum(x > 0),
  N_neg = sum(x < 0),
  N_zero = sum(x == 0)
)
round(out, 3)


