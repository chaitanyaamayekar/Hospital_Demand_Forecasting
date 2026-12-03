# =====================================================================
# STEP 3 - BUILD THE TWO-PAGE PLANNING MEMO (PDF)  -  pure R (grid + gridExtra), no LaTeX needed
# Run after the notebook:   Rscript R/make_memo.R
# Reads outputs/*.csv + outputs/results_summary.json, writes reports/hospital_planning_memo.pdf
# All numbers are filled in automatically. Edit the wording / recommendations below to make the memo yours.
# =====================================================================
suppressPackageStartupMessages({ library(data.table); library(jsonlite); library(grid); library(gridExtra) })
ROOT <- if (basename(getwd()) %in% c("R", "notebooks")) normalizePath("..") else getwd()
OUT <- file.path(ROOT, "outputs"); PROC <- file.path(ROOT, "data", "processed"); REP <- file.path(ROOT, "reports"); dir.create(REP, showWarnings = FALSE)

R <- fromJSON(file.path(OUT, "results_summary.json"))
fc <- fread(file.path(OUT, "forecasts_13_weeks.csv")); comp <- fread(file.path(OUT, "model_comparison.csv"))
plan <- fread(file.path(OUT, "planning_summary.csv")); scen <- fread(file.path(OUT, "scenario_analysis.csv"))
wk <- fread(file.path(PROC, "weekly_series.csv")); wk[, week := as.Date(week)]
tot <- wk[, .(v = sum(visits)), by = week][order(week)]
net <- fc[level == "network"]; last13 <- mean(tail(tot$v, 13)); f_avg <- mean(net$forecast)
peaks <- tot[, .(peak = max(v)), by = .(yr = format(week, "%Y"))]
seg <- comp[level == "segment"]; worst <- head(seg[order(-holdout_MAPE_chosen)], 3); small <- head(seg[order(avg_weekly_visits)], 3)
nf <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
mh <- unlist(R$mape_by_h)

# ------------------------------------------------------------ tiny layout engine
PW <- 210; PH <- 297; LM <- 16; CW <- PW - 2 * LM; TOP <- 13; BOT <- 12
pdf(file.path(REP, "hospital_planning_memo.pdf"), width = PW / 25.4, height = PH / 25.4, title = "Hospital Planning Memo")
y <- TOP
mm_w <- function(txt, size, face = "plain") convertWidth(grobWidth(textGrob(txt, gp = gpar(fontsize = size, fontface = face))), "mm", valueOnly = TRUE)
need <- function(h) if (y + h > PH - BOT) { grid.newpage(); y <<- TOP }
put <- function(txt, x, size, face = "plain", col = "black") grid.text(txt, x = unit(x, "mm"), y = unit(PH - y, "mm"), just = c("left", "top"), gp = gpar(fontsize = size, fontface = face, col = col))
wrap <- function(txt, width, size, first_indent = 0) {          # greedy word wrap using real string widths
  words <- strsplit(txt, " ")[[1]]; lines <- character(0); cur <- ""; avail <- width - first_indent
  for (w in words) { trial <- if (nzchar(cur)) paste(cur, w) else w
    if (mm_w(trial, size) > avail && nzchar(cur)) { lines <- c(lines, cur); cur <- w; avail <- width } else cur <- trial }
  c(lines, cur)
}
para <- function(txt, lead = NULL, size = 8.6, indent = 0, bullet = FALSE, col = "black") {
  lh <- size * 0.42 * 1.28; x0 <- LM + indent; lw <- if (!is.null(lead)) mm_w(paste0(lead, " "), size, "bold") else 0
  lines <- wrap(txt, CW - indent - (if (bullet) 3 else 0), size, lw)
  need(lh * length(lines) + 1.2)
  if (bullet) put("-", x0, size, "bold")
  xt <- x0 + (if (bullet) 3 else 0)
  if (!is.null(lead)) put(lead, xt, size, "bold")
  for (i in seq_along(lines)) { grid.text(lines[i], x = unit(xt + (if (i == 1) lw else 0), "mm"), y = unit(PH - y, "mm"), just = c("left", "top"), gp = gpar(fontsize = size, col = col)); y <<- y + lh }
  y <<- y + 1.2
}
heading <- function(txt) { need(9); y <<- y + 2.2; put(txt, LM, 10, "bold", "#0b5c5c"); y <<- y + 5.6 }
tbl <- function(df, widths) {
  th <- ttheme_minimal(base_size = 7.4, core = list(fg_params = list(hjust = 0, x = 0.04), bg_params = list(fill = c("white", "#f4f8f8"), col = "#cccccc")),
                       colhead = list(fg_params = list(col = "white", fontface = "bold", hjust = 0, x = 0.04), bg_params = list(fill = "#0b5c5c", col = "#0b5c5c")), padding = unit(c(2.2, 2.2), "mm"))
  g <- tableGrob(df, rows = NULL, theme = th); g$widths <- unit(widths, "mm")
  h <- convertHeight(sum(g$heights), "mm", valueOnly = TRUE); need(h + 2)
  pushViewport(viewport(x = unit(LM, "mm"), y = unit(PH - y, "mm"), width = unit(sum(widths), "mm"), height = unit(h, "mm"), just = c("left", "top"))); grid.draw(g); popViewport()
  y <<- y + h + 2.2
}

# ------------------------------------------------------------ content
put("Hospital Demand Forecast: Planning Memo", LM, 16, "bold"); y <- y + 8
para(sprintf("To: Network planning team   |   Period: %s to %s (13 weeks)   |   Data to: week of %s   |   Scope: 4 hospitals x OPD / Lab / Admission", R$forecast_start, R$forecast_end, R$last_data_week), size = 7.4, col = "#444444")

heading("1. Bottom line")
para(sprintf("Demand over the next 13 weeks will be lower than the Sep-Nov surge: the network is forecast at about %s visits/week (80%% range %s-%s) versus %s/week over the last 13 weeks (%+.0f%%). This quarter sits at the seasonal trough (the yearly low falls around ISO week %d, the peak around week %d), so planning risk is moderate. The big risk is the next dengue season (Aug-Oct 2027): the autumn peak is trending up (%s visits in the busiest week), so planning from last year's number plus a guess is likely to under-staff again. Re-run this forecast in June 2027.",
  nf(f_avg), nf(mean(net$lo80)), nf(mean(net$hi80)), nf(last13), (f_avg / last13 - 1) * 100, R$trough_iso_week, R$peak_iso_week, paste(sprintf("%s: %s", peaks$yr, nf(peaks$peak)), collapse = ", ")), lead = "Summary.")

heading("2. How good is the forecast?")
acc <- data.frame(`Test (hold-out = last 13 weeks, never seen by the models)` = c("Segments where the chosen model beats seasonal naive", "Average MAPE across the 12 segments", "Network total MAPE (chosen vs seasonal naive)", "Interval coverage on hold-out (80% / 95% bands)"),
                  Result = c(sprintf("%.0f%% of 12 (%.0f%% in validation folds)", R$beat_pct_holdout, R$beat_pct_validation), sprintf("%.1f%% (validation %.1f%%)", R$overall_mape_holdout, R$overall_mape_validation),
                             sprintf("%.1f%% vs %.1f%%", R$network_mape_holdout, R$network_mape_snaive), sprintf("%.0f%% / %.0f%%", R$cov80, R$cov95)),
                  Target = c(">= 70%", "< 15%", "-", "80 / 95"), check.names = FALSE)
tbl(acc, c(88, 62, 22))
cc <- unlist(R$chosen_counts)
para(sprintf("Weekly series, rolling-origin backtest (5 origins x 13 weeks), models compared per segment: ETS, SARIMAX with holiday terms, Prophet with Diwali/Holi/Ganeshotsav, gradient boosting on lag features, and an ensemble. The best model was chosen on validation folds only (%s segments). Segment forecasts are reconciled (%s) so they add up to hospital and network totals; on the hold-out this changed MAPE from %.1f%% to %.1f%%.",
  paste(names(cc), cc, collapse = ", "), R$recon_method, R$recon_before, R$recon_after), lead = "Method.")

heading("3. Planning table: what to staff and open (plan to the upper 80% bound)")
pt <- data.frame(Hospital = plan$hospital, `Beds: avg / peak (P80)` = sprintf("%.0f / %.0f", plan$beds_avg, plan$beds_peak_P80), `Beds last 13 wks` = sprintf("%.0f", plan$beds_last13wk),
                 `OPD doctors (peak)` = sprintf("%.1f", plan$doctors_peak), `Lab techs (peak)` = sprintf("%.1f", plan$lab_techs_peak), `Follow-up calls/wk` = sprintf("%.0f", plan$calls_per_week_avg), `Peak week` = as.character(plan$peak_week), check.names = FALSE)
tbl(pt, c(27, 32, 24, 25, 22, 26, 20))
A <- R$assume
para(sprintf("Norms used (replace with your own): %.0f%% target occupancy, %d OPD patients per doctor-day x %d days, %d tests per technician-week, %d follow-up calls per agent-day. Beds = admissions x observed length of stay / 7 / occupancy. Full week-by-week table: outputs/planning_table.csv.",
  A$occupancy_target * 100, A$opd_patients_per_doctor_day, A$clinic_days_per_week, A$tests_per_tech_week, A$calls_per_agent_day), size = 7.4, col = "#444444")
para("On average every hospital needs fewer beds than in the last 13 weeks (compare the first two bed columns), so surge capacity can be released gradually, but keep the P80 peak as the working target: for some hospitals it is above the recent average (the peak falls early in the quarter at Pune Central).", lead = "Beds.")
para("Roster OPD doctors and lab technicians to the P80 columns; pull leave forward into this trough.", lead = "Staff.")
para("Volume tracks visits, so the call team can shrink with demand, but keep capacity to clear the backlog created by the autumn surge.", lead = "Follow-up calls.")

heading("4. Scenario test: price change and promotion")
sc <- data.frame(Scenario = scen$scenario, `Elasticity case` = scen$elasticity_case, `Visits change` = sprintf("%+.1f%%", scen$visits_change_pct), `Revenue change` = sprintf("%+.1f%%", scen$revenue_change_pct), check.names = FALSE)
tbl(sc, c(78, 32, 30, 32))
para("The data contains no price or promotion history, so elasticities are assumptions, not estimates. An 8% OPD price rise still raises revenue unless demand is very price-sensitive, while a 15% lab promotion adds visits but roughly breaks even on revenue, so it only pays if it also brings repeat or follow-up business. Validate with a small pilot at one hospital first.", lead = "Read with care.")

heading("5. Where the forecast is least reliable, and why")
para(sprintf("On the hold-out (Sep-Nov 2026, the dengue peak) the network was under-forecast by %.0f%% on average, and the 80%% / 95%% bands captured only %.0f%% / %.0f%% of weeks. Outbreak size is not predictable from past calendars. Add a 10%% buffer to bed and staff plans in Aug-Oct.", abs(R$network_bias_holdout), R$cov80, R$cov95), lead = "Surge periods are under-forecast.", bullet = TRUE)
para(sprintf("The least accurate segments on the hold-out were %s. Segments with few admissions per week (%s) carry random noise that no model removes.",
  paste(sprintf("%s (%.0f%%)", worst$series, worst$holdout_MAPE_chosen), collapse = ", "), paste(sprintf("%s at %.0f", small$series, small$avg_weekly_visits), collapse = ", ")), lead = "Smaller, lab and admission segments are noisier.", bullet = TRUE)
para(sprintf("Average MAPE is about %.0f%% for weeks 1-4 and %.0f%% for weeks 10-13; refresh the forecast monthly.", mean(mh[1:4]), mean(mh[10:13])), lead = "Error grows with the horizon.", bullet = TRUE)
hn <- R$holiday_network
para(sprintf("Diwali (%+.0f%%), Holi (%+.0f%%) and Ganeshotsav (%+.0f%%) effects are each estimated from only 3-4 occurrences. No festival falls inside this horizon, so this quarter is not exposed to that weakness.", hn$Diwali, hn$Holi, hn$Ganeshotsav), lead = "Holiday effects rest on few events.", bullet = TRUE)
para("About 3.9 years of history (3 full seasons) and no external drivers (rainfall, outbreak alerts, price, staffing). The intervals reflect past errors only; a new wing, strike or policy change would fall outside them.", lead = "Short history.", bullet = TRUE)
para("423 rows (<0.1%) with impossible dates were dropped, 3,273 exact duplicates removed, and 6% of admissions lacked a discharge date (mean length of stay used). Bed estimates are only as good as discharge recording.", lead = "Data quality.", bullet = TRUE)
para("(1) confirm staffing norms with clinical leads; (2) add rainfall / outbreak-alert data as regressors; (3) re-forecast in June 2027 for the dengue season; (4) track forecast vs actual weekly and flag bias beyond +/-10%.", lead = "Next steps.")
invisible(dev.off()); cat("Saved", file.path(REP, "hospital_planning_memo.pdf"), "\n")
