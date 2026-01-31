rm(list=ls())

library(readr)
library(dplyr)
library(tidyr)


RSES_1 <- read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/analysis/T1/RSES_1.csv")

length(unique(RSES_1$participant))
# excluding both FPMA and fmma
RSES_1 <- RSES_1 %>%
  filter(!participant %in% c("FPMA", "fmma"))

length(unique(RSES_1$participant))



RSES_1<-RSES_1[!(is.na(RSES_1$stimoli) & is.na(RSES_1$slider_RSES.response)),]
# Items were scored on a 0–3 scale:
# "Strongly disagree", "Disagree", "Agree", "Strongly agree".

# For negatively worded items, scores must be reverse-coded.
item_negativi <- c(
    "Sono portato a pensare di essere un vero fallimento",
    "Penso di non avere molto di cui essere fiero",
    "Desidererei aver maggior rispetto di me stesso",
    "Senza dubbio a volte mi sento inutile",
    "A volte penso di essere un buono a nulla"
  )


is_neg <- ifelse(!is.na(RSES_1$stimoli), RSES_1$stimoli %in% item_negativi, FALSE)


RSES_1$score <- ifelse(is_neg, 3 - RSES_1$slider_RSES.response, RSES_1$slider_RSES.response)


scoring_RSES<-aggregate(score~participant,data=RSES_1,FUN=sum)
  

x <- scoring_RSES$score

desc <- c(
  N   = sum(!is.na(x)),
  Mean= mean(x, na.rm=TRUE),
  SD  = sd(x, na.rm=TRUE),
  Min = min(x, na.rm=TRUE),
  Q1  = unname(quantile(x, 0.25, na.rm=TRUE)),
  Med = median(x, na.rm=TRUE),
  Q3  = unname(quantile(x, 0.75, na.rm=TRUE)),
  Max = max(x, na.rm=TRUE)
)

round(desc, 2)
x <- scoring_RSES$score


hist(x, breaks = 15,
     main = "RSES total score (0–30)",
     xlab = "Total score",
     col = "grey85", border = "grey30")
abline(v = mean(x, na.rm=TRUE), lwd = 2)

x <- scoring_RSES$score

boxplot(x, horizontal = TRUE,
        main = "RSES total score distribution",
        xlab = "Total score (0–30)",
        col = "grey90", border = "black")
stripchart(x, method = "jitter", add = TRUE, pch = 16)

