#!/usr/bin/env Rscript
# ==============================================================================
# summarizeOutputs.R - build report tables/plots from a study output folder.
#
# Usage:
#   Rscript extras/summarizeOutputs.R <outputFolder> [reportFolder]
#   reportFolder defaults to <outputFolder>/report
#
# Produces:
#   report/cohortSummary/     1) cohort counts: 1926 vs treatments 1929-1935,
#                              shares as % (2 dp); share of all treatments
#                              excludes 1926; total + by index year
#                             2) same for age-75+ derived subcohorts
#   report/<group>/<stratum>/ 3) IR summary, KM + MCF curves (<=5y, in-plot risk
#                              table between y=0.25 and 0, curves stop when
#                              n_risk < 10), risk table + probabilities at
#                              0.5/1/2/3/4/5 y
#     groups:  outcomes | outcomes_75plus | treatment_initiation | treatment_initiation_75plus
#     strata:  overall | by_charlson | by_age   (overall also has combined
#              per-outcome plots; stratified folders never combine treatments)
#
# Plot style follows the km-multiplot house rules for individual (non-combined)
# plots: hand-rolled ggplot2 geom_step + CI ribbon, risk numbers inside the
# plot, 4x4 in @ dpi 150 PNGs, black panel border.
# ==============================================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Usage: Rscript extras/summarizeOutputs.R <outputFolder> [reportFolder]")
outputFolder <- args[1]
reportFolder <- if (length(args) >= 2) args[2] else file.path(outputFolder, "report")
MIN_CELL     <- if (length(args) >= 3) as.integer(args[3]) else 5L   # small-cell suppression threshold
dir.create(reportFolder, recursive = TRUE, showWarnings = FALSE)

suppressMessages({ library(readr); library(dplyr); library(ggplot2); library(tidyr) })
SKIP_PLOTS <- identical(Sys.getenv("SKIP_PLOTS"), "TRUE")
GROUPS_ONLY <- if (nzchar(Sys.getenv("GROUPS"))) strsplit(Sys.getenv("GROUPS"), ",")[[1]] else NULL

BASE_PCA    <- 1926
TREATMENTS  <- 1929:1935
OUTCOMES    <- c(869,853,870,872,877,881,883,868,871,874,888,873,777,887,889,813,855,890,833,891,896)
YR          <- 365.25
TIMEPOINTS  <- c(0.5, 1, 2, 3, 4, 5) * YR   # days
MIN_RISK    <- 10
XT          <- 0:5                          # risk-table times / x labels (years)
# readable, distinct palette (template-style) for up to 8 curves per plot
PALETTE     <- c("#3868A8", "#5CB85C", "#F00070", "#A88FD0", "#B0B820", "#E08214", "#666666", "#000000")

counts <- read_csv(file.path(outputFolder, "CohortCounts.csv"), show_col_types = FALSE)
der    <- read_csv(file.path(outputFolder, "DerivedCohortsCounts.csv"), show_col_types = FALSE)
ir     <- read_csv(file.path(outputFolder, "incidenceRates/incidenceRates.csv"), show_col_types = FALSE)
km     <- read_csv(file.path(outputFolder, "timeToEvent/kmTable.csv"), show_col_types = FALSE)

cleanName <- function(x) trimws(gsub("\\[[^]]*\\]", "", x))   # drop [..] tags for legends/titles
nameOf <- function(id) vapply(id, function(i) {
  n <- unique(c(ir$target[ir$targetId == i], ir$outcome[ir$outcomeId == i],
                der$cohortName[der$cohortId == i | der$anchorCohortId == i]))
  n <- n[nzchar(n)]
  if (length(n)) cleanName(n[1]) else as.character(i)
}, character(1), USE.NAMES = FALSE)
age75Ids <- der$cohortId[!is.na(der$ageGroup) & der$ageGroup == "75-200"]
cat("age-75+ derived ids:", paste(age75Ids, collapse = ","), "\n")

# ------------------------------------------------------------- 1) + 2) ------
cohortSummary <- function(anchors, d, byYear) {
  base <- d %>% filter(anchorCohortId %in% anchors)
  if (!byYear) {
    out <- base %>% group_by(anchorCohortId) %>% summarise(subjects = sum(cohortSubjects), .groups = "drop")
  } else {
    # wide: one column per index year
    yr <- base %>% filter(!is.na(indexYear)) %>% group_by(anchorCohortId, indexYear) %>% summarise(n = sum(cohortSubjects), .groups = "drop")
    out <- yr %>% tidyr::pivot_wider(names_from = indexYear, values_from = n, names_prefix = "year_", values_fill = 0) %>%
      group_by(anchorCohortId) %>% summarise(across(starts_with("year_"), sum), .groups = "drop")
    out$subjects <- rowSums(out[, grep("^year_", names(out))])
  }
  n1926 <- sum(out$subjects[out$anchorCohortId == BASE_PCA])
  sumTr <- sum(out$subjects[out$anchorCohortId %in% TREATMENTS])
  out %>% mutate(
    cohort = nameOf(anchorCohortId),
    share_of_1926_pct = round(100 * subjects / n1926, 2),
    share_of_all_treatments_pct = ifelse(anchorCohortId == BASE_PCA, NA_real_, round(100 * subjects / sumTr, 2))) %>%
    select(anchorCohortId, cohort, subjects, share_of_1926_pct, share_of_all_treatments_pct, everything()) %>%
    arrange(anchorCohortId)
}

csDir <- file.path(reportFolder, "cohortSummary"); dir.create(csDir, showWarnings = FALSE)
write_csv(cohortSummary(c(BASE_PCA, TREATMENTS), der, FALSE), file.path(csDir, "cohort_counts_total.csv"))
write_csv(cohortSummary(c(BASE_PCA, TREATMENTS), der, TRUE),  file.path(csDir, "cohort_counts_by_year.csv"))
d75 <- der %>% filter(!is.na(ageGroup) & ageGroup == "75-200", anchorCohortId %in% c(BASE_PCA, TREATMENTS))
write_csv(cohortSummary(c(BASE_PCA, TREATMENTS), d75, FALSE), file.path(csDir, "cohort_counts_75plus_total.csv"))
write_csv(cohortSummary(c(BASE_PCA, TREATMENTS), d75, TRUE),  file.path(csDir, "cohort_counts_75plus_by_year.csv"))
cat("cohort summary written to", csDir, "\n")

# ------------------------------------------------------------------- 3) -----
groups <- list(
  outcomes                    = list(targets = TREATMENTS, outcomes = OUTCOMES),
  outcomes_75plus             = list(targets = age75Ids,  outcomes = OUTCOMES),
  treatment_initiation        = list(targets = BASE_PCA,  outcomes = TREATMENTS),
  treatment_initiation_75plus = list(targets = age75Ids,  outcomes = TREATMENTS)
)
strata <- list(overall = NA_character_, by_charlson = "charlson", by_age = "ageGroup")

# truncate each curve at the last time with n_risk >= MIN_RISK
kmPrep <- function(df) {
  df %>% mutate(years = time / YR, mcf = 1 - surv) %>% filter(years <= 5) %>%
    group_by(targetId, outcomeId, stratum, stratumValue) %>%
    filter(years <= max(years[n_risk >= MIN_RISK])) %>%
    ungroup()
}
stepAt <- function(times, values, t) { idx <- findInterval(t, times); if (idx == 0) values[1] else values[idx] }

# house-style KM/MCF plot with in-plot risk table (km-multiplot rules)
kmPlot <- function(d, yvar, ylab, title, cols, legend = FALSE) {
  grps <- unique(d$grp); grps <- grps[order(match(grps, names(cols)))]
  interval <- if (length(grps) > 1) min(0.045, 0.24 / (length(grps) - 1)) else 0.045
  tabs <- do.call(rbind, lapply(seq_along(grps), function(i) {
    g <- grps[i]; sub <- d[d$grp == g, ]
    tmax <- max(sub$years)
    data.frame(grp = g, x = XT,
               n = sapply(XT, function(t) if (t <= tmax) stepAt(sub$years * YR, sub$n_risk, t * YR) else NA_real_),
               y = 0.25 - interval * (i - 1))
  }))
  ggplot() +
    geom_ribbon(data = d, aes(x = years, ymin = ci_lower, ymax = ci_upper, fill = grp), alpha = 0.15, color = NA) +
    geom_step(data = d, aes(x = years, y = .data[[yvar]], color = grp), direction = "hv", linewidth = 0.9) +
    geom_text(data = tabs, aes(x = x, y = y, label = ifelse(is.na(n) | n < MIN_RISK, "", as.character(n)), color = grp), size = 3.4) +
    scale_color_manual(values = cols, drop = FALSE) + scale_fill_manual(values = cols, drop = FALSE) +
    coord_cartesian(xlim = c(0, max(XT)), ylim = c(0, 1)) +
    scale_x_continuous(breaks = seq(0, max(XT), 0.5), labels = function(x) ifelse(x == floor(x), as.character(x), ""), expand = expansion(mult = 0.12)) +
    scale_y_continuous(breaks = seq(0, 1, 0.1), labels = function(y) ifelse(y %in% c(0, 0.5, 1), sprintf("%.2f", y), "")) +
    labs(x = "Time (years)", y = ylab, title = title) +
    theme_minimal(base_size = 13) +
    theme(legend.position = if (legend) "right" else "none",
          legend.text = element_text(size = 11),
          axis.text = element_text(size = 11),
          axis.title = element_text(size = 12),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "grey88", linewidth = 0.3),
          plot.title = element_text(face = "bold", size = 12))
}

for (g in if (SKIP_PLOTS) character(0) else if (!is.null(GROUPS_ONLY)) GROUPS_ONLY else names(groups)) {
  tg <- groups[[g]]
  # treatment-initiation data lives in its own subfolders when present
  # (otherwise it is appended at the end of the main IR/TTE files)
  irSrc <- file.path(outputFolder, "incidenceRates_treatmentInitiation", "incidenceRates.csv")
  kmSrc <- file.path(outputFolder, "timeToEvent_treatmentInitiation", "kmTable.csv")
  if (grepl("treatment_initiation", g) && file.exists(irSrc) && file.exists(kmSrc)) {
    irG <- read_csv(irSrc, show_col_types = FALSE) %>% filter(targetId %in% tg$targets, outcomeId %in% tg$outcomes)
    kmG <- read_csv(kmSrc, show_col_types = FALSE) %>% filter(targetId %in% tg$targets, outcomeId %in% tg$outcomes)
  } else {
    irG <- ir %>% filter(targetId %in% tg$targets, outcomeId %in% tg$outcomes)
    kmG <- km %>% filter(targetId %in% tg$targets, outcomeId %in% tg$outcomes)
  }
  if (nrow(irG) == 0 && nrow(kmG) == 0) { cat("group", g, ": no data, skipped\n"); next }
  for (s in names(strata)) {
    sdir <- file.path(reportFolder, g, s); dir.create(sdir, recursive = TRUE, showWarnings = FALSE)
    inStratum <- function(df) if (is.na(strata[[s]])) (is.na(df$stratum) | df$stratum == "") else (df$stratum == strata[[s]])
    irS <- irG[inStratum(irG), ]
    write_csv(irS %>% select(targetId, target, outcomeId, outcome, type, nPersons, nEvents, personYears,
                            incidenceRatePer1000Py, stratumValue),
              file.path(sdir, "incidenceRates.csv"))
    kmS <- kmPrep(kmG[inStratum(kmG), ]) %>% mutate(grp = paste(targetId, cleanName(target)))
    # probabilities + risk table at 0.5..5 y
    pt <- data.frame()
    for (key in unique(paste(kmS$targetId, kmS$outcomeId, kmS$stratumValue, sep = " "))) {
      p <- strsplit(key, " ", fixed = TRUE)[[1]]
      sub <- kmS %>% filter(targetId == as.numeric(p[1]), outcomeId == as.numeric(p[2]),
                            (stratumValue == p[3] | (is.na(stratumValue) & p[3] == "NA")))
      if (nrow(sub) == 0) next
      vals <- sapply(TIMEPOINTS, function(t) c(risk = 1 - stepAt(sub$time, sub$surv, t), n_risk = stepAt(sub$time, sub$n_risk, t)))
      pt <- rbind(pt, data.frame(targetId = sub$targetId[1], target = sub$target[1],
                                 outcomeId = sub$outcomeId[1], outcome = sub$outcome[1],
                                 stratumValue = sub$stratumValue[1],
                                 matrix(c(vals[1, ], vals[2, ]), nrow = 1)))
    }
    if (nrow(pt)) names(pt)[6:ncol(pt)] <- c(paste0("risk_", TIMEPOINTS / YR, "y"), paste0("n_risk_", TIMEPOINTS / YR, "y"))
    write_csv(pt, file.path(sdir, "probabilities_and_risk_table.csv"))
    # individual plots: one curve per plot
    tids <- unique(kmS$targetId)
    cols1 <- setNames(PALETTE[seq_along(tids)], paste(tids, nameOf(tids)))
    for (key in unique(paste(kmS$targetId, kmS$outcomeId, kmS$stratumValue, sep = " "))) {
      p <- strsplit(key, " ", fixed = TRUE)[[1]]
      sub <- kmS %>% filter(targetId == as.numeric(p[1]), outcomeId == as.numeric(p[2]),
                            (stratumValue == p[3] | (is.na(stratumValue) & p[3] == "NA")))
      if (nrow(sub) == 0) next
      one <- sub %>% mutate(grp = paste(targetId, target))
      cc <- cols1[unique(one$grp)]
      lbl <- paste0("target", p[1], "_outcome", p[2], if (!is.na(sub$stratumValue[1])) paste0("_", gsub("[^A-Za-z0-9+]", "", sub$stratumValue[1])))
      ttl <- paste0(sub$target[1], " -> ", sub$outcome[1], if (!is.na(sub$stratumValue[1])) paste0(" [", sub$stratumValue[1], "]"))
      ggsave(file.path(sdir, paste0("KM_", lbl, ".png")),
             kmPlot(one, "surv", "Event-free survival probability", paste("KM:", ttl), cc), width = 6, height = 5, dpi = 150, bg = "white")
      ggsave(file.path(sdir, paste0("MCF_", lbl, ".png")),
             kmPlot(one, "mcf", "Cumulative incidence", paste("MCF:", ttl), cc), width = 6, height = 5, dpi = 150, bg = "white")
    }
    # combined plots ONLY in overall (stratified folders never combine treatments)
    if (s == "overall") {
      if (grepl("treatment_initiation", g)) {
        # one combined plot with ALL treatment curves (one curve per treatment)
        sub <- kmS %>% mutate(grp = cleanName(outcome))
        cg <- unique(sub$grp)
        colsT <- setNames(PALETTE[seq_along(cg)], cg)
        ttl <- paste0("Time to treatment initiation (target ", tg$targets[1], ")")
        ggsave(file.path(sdir, "KM_combined_allTreatments.png"),
               kmPlot(sub, "surv", "Treatment-free survival probability", paste("KM:", ttl), colsT, legend = TRUE),
               width = 7, height = 5, dpi = 150, bg = "white")
        ggsave(file.path(sdir, "MCF_combined_allTreatments.png"),
               kmPlot(sub, "mcf", "Cumulative incidence of treatment start", paste("MCF:", ttl), colsT, legend = TRUE),
               width = 7, height = 5, dpi = 150, bg = "white")
      } else
      for (oc in unique(kmS$outcomeId)) {
        sub <- kmS %>% filter(outcomeId == oc)
        if (nrow(sub) == 0) next
        ttl <- paste("combined:", sub$outcome[1])
        ggsave(file.path(sdir, paste0("KM_combined_outcome", oc, ".png")),
               kmPlot(sub, "surv", "Event-free survival probability", ttl, cols1, legend = TRUE), width = 7, height = 5, dpi = 150, bg = "white")
        ggsave(file.path(sdir, paste0("MCF_combined_outcome", oc, ".png")),
               kmPlot(sub, "mcf", "Cumulative incidence", ttl, cols1, legend = TRUE), width = 7, height = 5, dpi = 150, bg = "white")
      }
    }
  }
  cat("group", g, "done\n")
}
cat("Report written to:", normalizePath(reportFolder), "\n")
