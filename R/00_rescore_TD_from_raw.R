# R/00_rescore_TD_from_raw.R
# Time Discrimination: RatioTD recomputed from the raw PsychoPy files in data/TimeDiscrimination-raw (revision R3).
# Scoring rule (historical scoring app, used for RatioTD in the database):
#   practice trials (ratio == 3) removed; operational reversal = change in response correctness from the previous trial;
#   first two reversals discarded; score = mean ratio of the last seven reversals (all of them if seven or fewer).
# Each child of the paper sample (Database_Time_16_05_25_PD_MI.xlsx, rows with Class) is matched to the complete file
# (3 practice + 33 adaptive trials) with the same code and the test date closest to DOTindiv
# (four children have a wrong year in DOTindiv, so no maximum distance is imposed; gaps over 30 days are listed).
# Files whose name does not carry the exact code (typos, leading zeros) are matched through scoring/TD_file_matches.csv
# (same test date or confirmed by the examiner). data/TimeDiscrimination-raw-R3 holds four files recovered in 2026.
# The rescored value replaces RatioTD when RatioTD is missing or differs from the raw file by .0005 or more.
# RatioTD is removed when the only raw file of the child is an interrupted protocol (fewer than 33 adaptive trials):
# in these cases the database score had been computed on the partial track.
# Output: scoring/TD_RatioTD_rescored.csv, read by 01, 04 and 05.

rm(list = ls())
library(readxl)
library(here)

db <- data.frame(read_excel(here("data/Database_Time_16_05_25_PD_MI.xlsx")))
db <- db[!is.na(db$Class), ]
clean_id <- function(x) gsub("[^A-Z0-9]", "", toupper(as.character(x)))
db$id <- clean_id(db$Code)
db$DOTindiv_d <- as.Date(format(db$DOTindiv, "%Y-%m-%d"))

# -------------------------
# Score every raw file
# -------------------------
files <- c(list.files(here("data/TimeDiscrimination-raw"), "[.]csv$", full.names = TRUE, ignore.case = TRUE),
           list.files(here("data/TimeDiscrimination-raw-R3"), "[.]csv$", full.names = TRUE, ignore.case = TRUE))
raw <- data.frame(file = basename(files), id = clean_id(sub("_.*", "", basename(files))),
                  fdate = as.Date(regmatches(basename(files), regexpr("20[0-9]{2}-[0-9]{2}-[0-9]{2}", basename(files)))),
                  n_trials = NA, n_rev = NA, score = NA)
for (i in seq_along(files)) {
  pre <- readBin(files[i], "raw", n = 4)
  if (!length(pre) || all(pre == as.raw(0))) next
  d <- read.csv(files[i], check.names = FALSE, fileEncoding = "UTF-8-BOM")
  names(d) <- tolower(trimws(names(d)))
  if (!all(c("ratio", "key_resp.corr") %in% names(d))) next
  d <- d[is.finite(suppressWarnings(as.numeric(d$ratio))), ]
  d$ratio <- as.numeric(d$ratio)
  raw$n_trials[i] <- nrow(d)
  a <- d[d$ratio != 3, ]
  rev <- a$ratio[which(diff(a$`key_resp.corr`) != 0) + 1]
  x <- rev[-c(1, 2)]
  raw$n_rev[i] <- length(rev)
  if (length(x) > 6) raw$score[i] <- mean(x[(length(x) - 6):length(x)])
  if (length(x) >= 1 & length(x) <= 6) raw$score[i] <- mean(x)
}
comp <- raw[which(raw$n_trials == 36), ]

# -------------------------
# Match to the database
# -------------------------
out <- data.frame(Code = db$Code, RatioTD_db = db$RatioTD, N_rev_db = db$N..Reversal,
                  file = NA, days_from_test = NA, RatioTD_raw = NA, n_rev_raw = NA)
for (i in 1:nrow(db)) {
  cc <- comp[comp$id == db$id[i], ]
  if (nrow(cc) == 0) next
  gap <- abs(as.numeric(cc$fdate - db$DOTindiv_d[i]))
  gap[is.na(gap)] <- 9999
  k <- order(gap)[1]
  out$file[i] <- cc$file[k]; out$days_from_test[i] <- gap[k]
  out$RatioTD_raw[i] <- cc$score[k]; out$n_rev_raw[i] <- cc$n_rev[k]
}
# matches that are not by exact code
mt <- read.csv(here("scoring/TD_file_matches.csv"))
i <- match(mt$Code, out$Code); k <- match(mt$file, comp$file)
stopifnot(!anyNA(i), !anyNA(k))
out$file[i] <- comp$file[k]
out$days_from_test[i] <- abs(as.numeric(comp$fdate[k] - db$DOTindiv_d[i]))
out$RatioTD_raw[i] <- comp$score[k]; out$n_rev_raw[i] <- comp$n_rev[k]
stopifnot(!anyDuplicated(na.omit(out$file)))
cat("Matched files more than 30 days from DOTindiv:
"); print(out[which(out$days_from_test > 30), c("Code", "file", "days_from_test", "RatioTD_db", "RatioTD_raw")])

out$action <- "keep"
out$action[!is.na(out$RatioTD_raw) & is.na(out$RatioTD_db)] <- "added"
out$action[!is.na(out$RatioTD_raw) & !is.na(out$RatioTD_db) & abs(out$RatioTD_raw - out$RatioTD_db) >= .0005] <- "corrected"
# interrupted protocols: no complete file, but an incomplete file with the same code
inc <- raw[which(raw$n_trials < 36 & raw$n_trials > 3), ]
k <- which(is.na(out$file) & !is.na(out$RatioTD_db) & db$id %in% inc$id)
out$action[k] <- "removed"
out$RatioTD_R3 <- ifelse(out$action == "keep", out$RatioTD_db, round(out$RatioTD_raw, 3))
out$RatioTD_R3[out$action == "removed"] <- NA
cat("Scores removed (interrupted protocol):
")
print(data.frame(Code = out$Code[k], RatioTD_db = out$RatioTD_db[k],
                 n_trials = sapply(db$id[k], function(x) paste(inc$n_trials[inc$id == x], collapse = "/"))), row.names = FALSE)

cat("Children with a matched complete file:", sum(!is.na(out$file)), "\n")
print(table(out$action))
cat("RatioTD available: database", sum(!is.na(out$RatioTD_db)), "-> R3", sum(!is.na(out$RatioTD_R3)), "\n")
print(out[out$action == "corrected", c("Code", "RatioTD_db", "N_rev_db", "RatioTD_raw", "n_rev_raw", "file")])
# the corrected database values coincide with the score of another child (copy errors) or have transposed digits
for (k in which(out$action == "corrected")) {
  same <- out$Code[which(abs(out$RatioTD_db - out$RatioTD_db[k]) < 1e-6 & out$Code != out$Code[k])]
  cat(out$Code[k], ": database value also found for", if (length(same)) paste(same, collapse = ", ") else "no other child", "\n")
}

write.csv(out[out$action != "keep" | !is.na(out$file), ], here("scoring/TD_RatioTD_rescored.csv"), row.names = FALSE)
message("Saved scoring/TD_RatioTD_rescored.csv")
