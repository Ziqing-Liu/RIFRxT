install.packages("boot")
library(installr)
updateR()

###

library(tidyverse)
library(grow96)
library(rstatix)
library(outliers)
library(dunn.test)
library(car)
library(writexl)
library(patchwork)
library(rTPC)
library(nls.multstart)
library(broom)
library(boot)

source("R/Code_T.R")

filter <- dplyr::filter

data <- processODData(specPath="specs", dataPath="data")

qcODData(data, path = "qc")

data <- blankODs(data, method = "fixed", value = 0.05)

growthAnalysis <- analyseODData(data, h = 20)

###
growthAnalysis$pars |>
  dplyr::filter(mutant_ID == "M6", SetTemperature == 42)
###

result <- summariseGrowth(growthAnalysis, temps = 42, media = "LB")

result

write_xlsx(result, "growth_summary_42C_LB.xlsx")

rate = mumax * 60


### Functions

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Heat map showing maxOD and mumax

plot_heatmap(growthAnalysis, "plots/max_od_heatmap_LB_and_M9.pdf", metric = "max_od")

plot_heatmap(growthAnalysis, "plots/mumax_plot_heatmap_LB_and_M9.pdf", metric = "mumax")

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Individual heat map 

# LB only
plot_heatmap_individual(growthAnalysis, "plots/maxOD_plot_heatmap.pdf", metric = "max_od", medium = "LB")
plot_heatmap_individual(growthAnalysis, "plots/mumax_plot_heatmap.pdf", metric = "mumax", medium = "LB")

# M9gluc only
plot_heatmap_individual(growthAnalysis, "plots/maxOD_plot_heatmap.pdf", metric = "max_od", medium = "M9gluc")
plot_heatmap_individual(growthAnalysis, "plots/mumax_plot_heatmap.pdf", metric = "mumax", medium = "M9gluc")

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Big facet plots showing the growth curve using OD for LB and M9 

plot_OD_facet(data, "plots/all_replicate_facet_LB_plot.pdf", growth_media = "LB")

plot_OD_facet(data, "plots/all_replicate_facet_M9_plot.pdf", growth_media = "M9gluc")

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Facet wrap plots looking at the OD level of each mutant at each temperature 

plot_facet_wrap(growthAnalysis, "plots/LB_M9_maxOD_of_mutants_at_each_temperature_facetplot.pdf")

plot_facet_wrap(growthAnalysis, "plots/LB_maxOD_of_mutants_at_each_temperature_facetplot.pdf", growth_media = "LB")

plot_facet_wrap(growthAnalysis, "plots/M9_maxOD_of_mutants_at_each_temperature_facetplot.pdf", growth_media = "M9gluc")

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Facet wrap plots looking at the mumax of each mutant at each temperature 

plot_facet_wrap(growthAnalysis, "plots/LB_M9_mumax_of_mutants_at_each_temperature_facetplot.pdf", metric = "mumax")

plot_facet_wrap(growthAnalysis, "plots/LB_mumax_of_mutants_at_each_temperature_facetplot.pdf", metric = "mumax", growth_media = "LB")

plot_facet_wrap(growthAnalysis, "plots/M9_mumax_of_mutants_at_each_temperature_facetplot.pdf", metric = "mumax", growth_media = "M9gluc")

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════

# RTPC thermal performance curves 
source("R/TPC_rTPC.R")



# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Two-group comparison (key: M1, LB/M9gluc, 30/45)
compareTwoGroups(
  growthData = growthAnalysis$pars,
  param      = "maxOD",
  group1 = list(strain = "WT",  medium = "LB", temp = 46),
  group2 = list(strain = "M6", medium = "LB", temp = 46)
)

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Multi_group comparison (all 406) (key: M1, LB/M9gluc, 30/45)

#Compare strains at a fixed temperature and medium
compareMultipleGroups(
  growthData       = growthAnalysis$pars,
  param            = "maxOD",
  strainsToCompare = c(NULL),
  media            = "LB",
  temperatures     = 36,
  groupBy          = "strain"
)

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Comparing 1 mutant with the other 28 mutant (just 28)

compare1with28(
  growthAnalysis$pars,
  groupBy          = "strain",
  reference_strain = "WT",
  media            = "LB",
  temperatures     = 45
)

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Compare one strain across temperatures in one medium
compareMultipleGroups(
  growthData       = growthAnalysis$pars,
  param            = "maxOD",
  strainsToCompare = "M3",
  media            = "LB",
  temperatures     = c(30, 32, 34),
  groupBy          = "temperature"
)

# ══════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════════

# Custom group comparison (strain, media and temperature are all different)

compareCustomGroups(
  growthData = growthAnalysis$pars,
  param      = "maxOD",
  groups     = list(
    list(strain = "WT", medium = "LB",     temp = 30),
    list(strain = "M1", medium = "M9gluc", temp = 32),
    list(strain = "M2", medium = "LB",     temp = 42)
  )
)

### view

shinyPlate(data)

view(growthAnalysis)

view(data)

names(growthAnalysis$pars)

######################################################################################################test 
source("R/Compare_heatmaps.R")
layout <- make_layout(data, ref_temp = 43, ref_rep = 1)

nrow(layout)                                              # one row per assigned well
sum(is.na(layout$mutant_ID))                              # expect 0
dplyr::count(layout, Well) |> dplyr::filter(n > 1)        # expect 0 rows

nb_pars <- analyse_person(
  c("data_others/RIFRxT_37c_rep1_NB.csv", "data_others/RIFRxT_43c_rep1_NB.csv"),
  person = "NB", layout = layout, template = data)

vp_pars <- analyse_person(
  "data_others/RIFRxT_43c_rep1_VP.csv",
  person = "VP", layout = layout, template = data)

compare_dat <- bind_rows(
  summarise_for_compare(growthAnalysis$pars, "Me", temps = c(37, 43)),
  summarise_for_compare(nb_pars, "NB", temps = c(37, 43)),
  summarise_for_compare(vp_pars, "VP", temps = c(37, 43))
)

# side-by-side values: rows = Me / NB / VP, one block per temperature, A/B tags per medium
plot_heatmap_compare(compare_dat, "plots/compare_mumax_heatmap.pdf",  metric = "mumax")
plot_heatmap_compare(compare_dat, "plots/compare_maxOD_heatmap.pdf",  metric = "max_od")

# difference heat maps: NB − Me and VP − Me (red = they're higher than you)
plot_heatmap_compare(compare_dat, "plots/compare_mumax_diff.pdf", metric = "mumax",  display = "difference")
plot_heatmap_compare(compare_dat, "plots/compare_maxOD_diff.pdf", metric = "max_od", display = "difference")

source("R/Compare_stats.R")

stats <- compare_people_stats(
  pars_list = list(Me = growthAnalysis$pars, NB = nb_pars, VP = vp_pars),
  temps = c(37, 43)
)

print(stats$tests, n = Inf)
write_xlsx(stats$tests, "growth_comparison_stats.xlsx")

#NB

compare_temperatures <- function(pars, person = "NB",
                                 temp_a = 37, temp_b = 43,
                                 params = c("mumax", "maxOD"),
                                 alpha = 0.05) {
  
  dat <- pars |>
    dplyr::mutate(SetTemperature = as.numeric(as.character(SetTemperature))) |>
    dplyr::filter(SetTemperature %in% c(temp_a, temp_b)) |>
    dplyr::mutate(dplyr::across(c(mumax, maxOD), ~ ifelse(is.finite(.x), .x, NA_real_))) |>
    dplyr::group_by(mutant_ID, growth_medium, SetTemperature) |>
    dplyr::summarise(mumax = mean(mumax, na.rm = TRUE),
                     maxOD = mean(maxOD, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(dplyr::across(c(mumax, maxOD), ~ ifelse(is.finite(.x), .x, NA_real_))) |>
    tidyr::pivot_longer(c(mumax, maxOD), names_to = "param", values_to = "value") |>
    dplyr::filter(param %in% params)
  
  # one row per strain, with the two temperatures side by side
  paired <- dat |>
    dplyr::mutate(SetTemperature = ifelse(SetTemperature == temp_a, "val_a", "val_b")) |>
    tidyr::pivot_wider(names_from = SetTemperature, values_from = value) |>
    dplyr::filter(!is.na(val_a), !is.na(val_b))
  
  run_test <- function(d) {
    n <- nrow(d)
    out <- tibble::tibble(n = n, mean_a = NA_real_, mean_b = NA_real_, mean_diff = NA_real_,
                          pct_change = NA_real_, method = NA_character_, p.value = NA_real_,
                          spearman_rho = NA_real_, spearman_p = NA_real_)
    if (n < 5) return(out)
    
    diffs  <- d$val_b - d$val_a
    normal <- tryCatch(shapiro.test(diffs)$p.value > alpha, error = function(e) FALSE)
    if (normal) {
      p <- t.test(d$val_b, d$val_a, paired = TRUE)$p.value;  m <- "Paired t-test"
    } else {
      p <- suppressWarnings(wilcox.test(d$val_b, d$val_a, paired = TRUE, exact = FALSE))$p.value
      m <- "Wilcoxon signed-rank"
    }
    ct <- suppressWarnings(cor.test(d$val_a, d$val_b, method = "spearman", exact = FALSE))
    
    tibble::tibble(n = n, mean_a = mean(d$val_a), mean_b = mean(d$val_b),
                   mean_diff = mean(diffs), pct_change = 100 * mean(diffs) / mean(d$val_a),
                   method = m, p.value = p,
                   spearman_rho = unname(ct$estimate), spearman_p = ct$p.value)
  }
  
  tests <- paired |>
    dplyr::group_by(param, growth_medium) |>
    dplyr::group_modify(~ run_test(.x)) |>
    dplyr::ungroup() |>
    dplyr::group_by(param) |>
    dplyr::mutate(p.adj = p.adjust(p.value, method = "BH")) |>
    dplyr::ungroup() |>
    dplyr::mutate(person = person, comparison = paste0(temp_b, "°C vs ", temp_a, "°C"),
                  sig_label = dplyr::case_when(is.na(p.adj) ~ NA_character_,
                                               p.adj < 0.001 ~ "***", p.adj < 0.01 ~ "**",
                                               p.adj < 0.05 ~ "*", TRUE ~ "ns")) |>
    dplyr::select(person, comparison, dplyr::everything())
  
  strain_changes <- paired |>
    dplyr::mutate(diff = val_b - val_a, log2_ratio = log2(val_b / val_a)) |>
    dplyr::rename(!!paste0("at_", temp_a) := val_a, !!paste0("at_", temp_b) := val_b) |>
    dplyr::arrange(param, growth_medium, dplyr::desc(abs(log2_ratio)))
  
  list(tests = tests, strain_changes = strain_changes)
}

nb_temp <- compare_temperatures(nb_pars, person = "NB", temp_a = 37, temp_b = 43)

print(nb_temp$tests, n = Inf)
nb_temp$strain_changes |> print(n = 20)    # strains that changed most

write_xlsx(nb_temp$tests, "NB_37_vs_43_stats.xlsx")

plot_heatmap_compare(compare_dat, "plots/NB_37_vs_43_mumax.pdf",  metric = "mumax", people = "NB")
plot_heatmap_compare(compare_dat, "plots/NB_37_vs_43_maxOD.pdf",  metric = "max_od", people = "NB")

# wrap NB's results the way plot_facet_wrap expects, turning failed fits (-Inf) into NA
nb_growth <- list(
  pars = nb_pars |>
    dplyr::mutate(dplyr::across(c(maxOD, mumax), ~ ifelse(is.finite(.x), .x, NA_real_)))
)

# maxOD, LB (A) and M9gluc (B)
plot_facet_wrap(nb_growth, "plots/NB_37_43_maxOD_facetplot.pdf")

# mumax
plot_facet_wrap(nb_growth, "plots/NB_37_43_mumax_facetplot.pdf", metric = "mumax")

# single medium if you want it
plot_facet_wrap(nb_growth, "plots/NB_37_43_maxOD_LB.pdf", growth_media = "LB")



