# =====================================================================
# STEP 1 - CLEAN THE RAW DATA  (R version)
# Run from the project root:   Rscript R/01_clean_data.R
#
# Input : data/raw/hospital_raw.csv, data/raw/holidays.csv
# Output: data/processed/clean_records.csv      record-level, cleaned
#         data/processed/weekly_series.csv      weekly counts per segment (gaps filled, outliers treated)
#         data/processed/weekly_diagnosis_groups.csv, diagnosis_mapping.csv, los_by_hospital.csv
#         data/processed/cleaning_log.txt       what was fixed and how many rows were touched
# =====================================================================
suppressPackageStartupMessages({ library(data.table); library(zoo) })

ROOT <- if (basename(getwd()) %in% c("R", "notebooks")) normalizePath("..") else getwd()
RAW  <- file.path(ROOT, "data", "raw"); OUT <- file.path(ROOT, "data", "processed")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

LOG <- character(0)
say <- function(...) { msg <- paste0(...); cat(msg, "\n"); LOG <<- c(LOG, msg) }
fmt <- function(x) format(x, big.mark = ",", scientific = FALSE)

df <- fread(file.path(RAW, "hospital_raw.csv"), na.strings = c("", "NA"), colClasses = list(character = c("visit_date", "discharge_date", "age_or_dob")))
say("Raw rows: ", fmt(nrow(df)))

# ---------------------------------------------------------------- 1. duplicates
n <- nrow(df); df <- unique(df);                       say("Exact duplicate rows removed: ", fmt(n - nrow(df)))
n <- nrow(df); df <- df[!duplicated(record_id)];       say("Duplicate record_id removed: ", fmt(n - nrow(df)))

# ---------------------------------------------------------------- 2. dates
df[, visit_date := as.Date(visit_date, format = "%Y-%m-%d")]
bad <- is.na(df$visit_date) | df$visit_date < as.Date("2020-01-01") | df$visit_date > as.Date("2030-01-01")
say("Rows with impossible visit_date (1900 / 2099 / unparseable) dropped: ", fmt(sum(bad)))
df <- df[!bad]
df[, discharge_date := as.Date(discharge_date, format = "%Y-%m-%d")]

# ---------------------------------------------------------------- 3. age: a number OR a date of birth (ISO yyyy-mm-dd or dd/mm/yyyy)
raw_age <- trimws(df$age_or_dob)
num     <- suppressWarnings(as.numeric(raw_age))
dob     <- as.Date(ifelse(is.na(num), raw_age, NA_character_), format = "%Y-%m-%d")
dob2    <- as.Date(ifelse(is.na(num) & is.na(dob), raw_age, NA_character_), format = "%d/%m/%Y")
dob     <- fifelse(is.na(dob), dob2, dob)
age     <- fifelse(is.na(num), as.numeric(df$visit_date - dob) / 365.25, num)
say("Ages converted from date-of-birth: ", fmt(sum(is.na(num) & !is.na(dob))))
invalid_age <- !is.na(age) & (age < 0 | age > 110)
say("Impossible ages (<0 or >110, e.g. 999) set to missing: ", fmt(sum(invalid_age)))
age[invalid_age] <- NA
df[, age := round(age, 1)]
df[, age_group := as.character(cut(age, c(-0.1, 5, 17, 39, 59, 200), labels = c("0-5", "6-17", "18-39", "40-59", "60+")))]
df[is.na(age_group), age_group := "unknown"]
df[, age_or_dob := NULL]

# ---------------------------------------------------------------- 4. diagnosis free text -> clinical group
norm <- function(t) {
  t <- tolower(trimws(as.character(t))); t[is.na(t)] <- ""
  t <- gsub("[^a-z0-9/ ]", " ", t); trimws(gsub("\\s+", " ", t))
}
RULES <- list(                                   # first match wins - order matters
  "Dengue/Febrile" = "dengu|chikungunya|fever|fvr|febrile|malaria|typhoid|ns1",
  "Respiratory"    = "cough|cold|asthma|bronch|pneumon|urti|resp|breathless|copd|sore throat|chest infection",
  "Gastro"         = "gastr|diarrh|loose motion|^lm|vomit|food poison|hepatitis|abdominal",
  "Maternal"       = "^anc|antenatal|pregnan|deliver|labour|lscs|post natal|pnc",
  "Chronic"        = "diabet|^dm|t2dm|htn|hypertens|thyroid|ckd|arthritis|back pain|anaemia",
  "Injury/Trauma"  = "fracture|sprain|wound|laceration|burn|rta|road traffic|head injury|fall injury|dog bite",
  "Other"          = "headache|migraine|allergy|skin|ear pain|eye|dental|uti|weakness|checkup")
UNKNOWN <- c("", "unknown", "xyz", "ntg", "see notes", "pt c/o pain", "radius")
group_of <- function(t) {
  if (t %in% UNKNOWN) return("Unknown")
  for (g in names(RULES)) if (grepl(RULES[[g]], t)) return(g)
  "Other"
}
df[, diagnosis_clean := norm(diagnosis_text)]
lookup <- data.table(diagnosis_clean = unique(df$diagnosis_clean))
lookup[, group := vapply(diagnosis_clean, group_of, character(1))]
df <- merge(df, lookup, by = "diagnosis_clean", all.x = TRUE, sort = FALSE); setnames(df, "group", "diagnosis_group")
say("Unique free-text diagnoses: ", uniqueN(df$diagnosis_text), " raw -> ", uniqueN(df$diagnosis_clean), " normalised -> ", uniqueN(df$diagnosis_group), " groups")
say("Diagnosis group counts: ", paste(names(table(df$diagnosis_group)), table(df$diagnosis_group), sep = "=", collapse = ", "))
fwrite(lookup[order(group)], file.path(OUT, "diagnosis_mapping.csv"))   # open this file and sanity-check the mapping!

# ---------------------------------------------------------------- 5. billing
neg <- df$bill_amount <= 0
say("Zero/negative bills (refunds / entry errors) set to missing: ", fmt(sum(neg, na.rm = TRUE)))
df[neg, bill_amount := NA_real_]
df[, cap := quantile(bill_amount, 0.999, na.rm = TRUE), by = service]
capped <- !is.na(df$bill_amount) & df$bill_amount > df$cap
say("Extreme bills winsorised at per-service P99.9: ", fmt(sum(capped)))
df[capped, bill_amount := cap]; df[, cap := NULL]

# ---------------------------------------------------------------- 6. discharge date / length of stay
df[, los_days := as.numeric(discharge_date - visit_date)]
wrong <- !is.na(df$los_days) & (df$los_days < 0 | df$los_days > 60)
say("Discharge before admission or LOS>60d set to missing: ", fmt(sum(wrong)))
df[wrong, `:=`(discharge_date = as.Date(NA), los_days = NA_real_)]
is_adm <- df$service == "Admission"; miss <- is_adm & is.na(df$los_days)
say("Admissions with missing discharge date: ", fmt(sum(miss)), " (", sprintf("%.1f%%", 100 * sum(miss) / sum(is_adm)), ") -> hospital mean LOS used in planning")
df[, diagnosis_text := NULL]
fwrite(df, file.path(OUT, "clean_records.csv"))
say("Clean rows saved: ", fmt(nrow(df)))

# ---------------------------------------------------------------- 7. weekly aggregation (weeks run Mon-Sun, label = Monday)
df[, week := visit_date - (as.integer(format(visit_date, "%u")) - 1L)]
mon <- function(d) as.integer(format(d, "%u")) == 1L
first_full <- min(df$week); if (!mon(min(df$visit_date))) first_full <- first_full + 7        # first week starts mid-week -> drop it
last_day <- max(df$visit_date); last_full <- if (as.integer(format(last_day, "%u")) == 7L) max(df$week) else max(df$week) - 7
say("Complete weeks used: ", first_full, " -> ", last_full, " (partial first/last weeks dropped)")
w <- df[week >= first_full & week <= last_full]

weekly <- w[, .(visits = .N, tests = sum(tests_ordered), followups = sum(follow_up_needed), revenue = sum(bill_amount, na.rm = TRUE)), by = .(week, hospital, service)]
grid   <- CJ(week = seq(first_full, last_full, by = 7), hospital = sort(unique(df$hospital)), service = sort(unique(df$service)))
weekly <- merge(grid, weekly, by = c("week", "hospital", "service"), all.x = TRUE)
say("Missing hospital-service-weeks (gaps) found: ", sum(is.na(weekly$visits)))
setorder(weekly, hospital, service, week)
weekly[, c("visits", "tests", "followups", "revenue") := lapply(.SD, as.numeric), .SDcols = c("visits", "tests", "followups", "revenue")]
# a gap is MISSING, not zero -> interpolate inside each segment
for (col in c("visits", "tests", "followups", "revenue"))
  weekly[, (col) := na.approx(get(col), rule = 2, na.rm = FALSE), by = .(hospital, service)]

# outliers: robust z-score vs a centred 9-week rolling median (seasonal peaks survive, one-week spikes do not)
hol <- fread(file.path(RAW, "holidays.csv")); hol[, ds := as.Date(ds)]
protected <- unique(unlist(lapply(seq_len(nrow(hol)), function(i) {
  d <- seq(hol$ds[i] + hol$lower_window[i], hol$ds[i] + hol$upper_window[i], by = 1); as.character(d - (as.integer(format(d, "%u")) - 1L)) })))
weekly[, visits_raw := visits]; weekly[, outlier_flag := FALSE]
for (k in unique(weekly[, .(hospital, service)])[, paste(hospital, service)]) {
  idx <- which(paste(weekly$hospital, weekly$service) == k); s <- weekly$visits[idx]
  med <- rollapply(s, 9, median, partial = TRUE, align = "center"); res <- s - med
  sc <- mad(res); if (sc == 0) sc <- 1
  flag <- abs(res) / sc > 4.5 & !(as.character(weekly$week[idx]) %in% protected)       # festival weeks are REAL demand shocks
  weekly$visits[idx][flag] <- med[flag]; weekly$outlier_flag[idx] <- flag
}
say("Weekly outliers replaced by rolling median: ", sum(weekly$outlier_flag))
fwrite(weekly, file.path(OUT, "weekly_series.csv"))
fwrite(w[, .(visits = .N), by = .(week, diagnosis_group)][order(week)], file.path(OUT, "weekly_diagnosis_groups.csv"))
adm <- df[service == "Admission" & !is.na(los_days)]
fwrite(adm[, .(median_los = median(los_days), mean_los = mean(los_days)), by = hospital], file.path(OUT, "los_by_hospital.csv"))
writeLines(LOG, file.path(OUT, "cleaning_log.txt"))
cat("\nDONE. Files written to", OUT, "\n")
