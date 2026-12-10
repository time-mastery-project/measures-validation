# R/00_recode_OTm_items12_14.R
# Child questionnaire (OTm, revision R3): items OTm_12 and OTm_14 are yes/no questions whose correct answer is "no".
# Paper protocols show yes = 1, no = 0 in D. L. P. / Letizia (DKO513, AFI913),
# Umberto I / Stefania (GMA914), and A. Frank Class 7 / Stefania (PCA514).
# The script writes corrected item values for the revision analyses and norm scripts (01, 04, 05).
# The database in data/ is not modified.
rm(list = ls())

library(readxl)
library(here)

df <- data.frame(read_excel(here("data/Database_Time_16_05_25_PD_MI.xlsx")))
df <- df[!is.na(df$Class), ]  # N = 700

# School missing for two children: recovered from the class, when the class identifies one school only
for (i in which(is.na(df$School))) {
  s <- unique(na.omit(df$School[df$Class == df$Class[i]]))
  if (length(s) == 1) df$School[i] <- s
}

k <- which(((df$School == "D. L. P." & df$Experimenter == "Letizia") |
            (df$School == "Umberto I" & df$Experimenter == "Stefania") |
            (df$School == "A. Frank" & df$Class == 7 & df$Experimenter == "Stefania")) &
           (!is.na(df$OTm_12) | !is.na(df$OTm_14)))
out <- df[k, c("Code", "School", "Experimenter", "Class", "OTm_12", "OTm_14")]
names(out)[5:6] <- c("OTm_12_db", "OTm_14_db")
out$OTm_12_R3 <- 1 - out$OTm_12_db
out$OTm_14_R3 <- 1 - out$OTm_14_db
out$protocol_checked <- out$Code %in% c("DKO513", "AFI913", "GMA914", "PCA514")

print(table(out$School, out$Experimenter))
stopifnot(nrow(out) == 118, sum(out$School == "A. Frank") == 8,
          sum(out$protocol_checked) == 4, !anyDuplicated(out$Code),
          all(as.matrix(out[, c("OTm_12_db", "OTm_14_db")]) %in% 0:1))
write.csv(out, here("scoring/OTm_items12_14_recoded.csv"), row.names = FALSE)
cat("Saved scoring/OTm_items12_14_recoded.csv (", nrow(out), "children )\n")
