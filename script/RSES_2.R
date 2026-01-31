#df-->RSES_2
rm(list=ls())
library(readr)
RSES_2 <- read_csv("C:/Users/39348/Desktop/SPE_SE_OSF_2/data/analysis/T2/RSES_2.csv")

length(unique(RSES_2$participant))
# Let's exclude LFVI, GSMA, and JRHA
ids_exclude <- c("LFVI", "GSMA", "JRHA")

RSES_2 <- RSES_2 %>%
  filter(!participant %in% ids_exclude)

length(unique(RSES_2$participant))




RSES_2<-RSES_2[!(is.na(RSES_2$item) & is.na(RSES_2$slider_RSES.response)),]
# gli item andavano da 0 ad 3 così -> "Fortemente in disaccordo","In disaccordo","D'accordo","Fortemente d'accordo"
# per gli item negativi però questo deve essere invertito:

item_negativi <- c(
  "Sono portato a pensare di essere un vero fallimento",
  "Penso di non avere molto di cui essere fiero",
  "Desidererei aver maggior rispetto di me stesso",
  "Senza dubbio a volte mi sento inutile",
  "A volte penso di essere un buono a nulla"
)


is_neg <- ifelse(!is.na(RSES_2$item), RSES_2$item %in% item_negativi, FALSE)
# NB: qui assumo scala 0..3 -> inversione (3 - score). Cambia 3 se la scala massima è diversa.
RSES_2$score <- ifelse(is_neg, 3 - RSES_2$slider_RSES.response, RSES_2$slider_RSES.response)

# inizio script RSES_2 analysis:

scoring_RSES2<-aggregate(score~participant,data=RSES_2,FUN=sum)

x <- scoring_RSES2$score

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
x <- scoring_RSES2$score


hist(x, breaks = 15,
     main = "RSES total score (0–30)",
     xlab = "Total score",
     col = "grey85", border = "grey30")
abline(v = mean(x, na.rm=TRUE), lwd = 2)

x <- scoring_RSES2$score

boxplot(x, horizontal = TRUE,
        main = "RSES total score distribution",
        xlab = "Total score (0–30)",
        col = "grey90", border = "black")
stripchart(x, method = "jitter", add = TRUE, pch = 16)

