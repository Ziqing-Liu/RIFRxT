# ══════════════════════════════════════════════════════════════════════════════
# Is your mumax / maxOD significantly different from NB's and VP's?
#
# Design: each person has ONE well per strain x medium x temperature (replicate 1),
# so strains are the "pairs": for each medium and temperature, your 29 strain
# values are compared with NB's (or VP's) 29 strain values, paired by strain.
#
# Per comparison it reports:
#   - mean difference (other - you) and % difference
#   - paired t-test if the differences look normal (Shapiro-Wilk), otherwise
#     Wilcoxon signed-rank (same logic as compareTwoGroups in Code_T.R)
#   - Spearman correlation: do the strains rank the same way?
#   - BH-adjusted p-value across all the comparisons for that parameter
#
# Needs tidyverse. Source after Compare_heatmaps.R.
# ══════════════════════════════════════════════════════════════════════════════

compare_people_stats <- function(pars_list,
                                 reference = "Me",
                                 temps     = c(37, 43),
                                 params    = c("mumax", "maxOD"),
                                 ref_rep   = "1",
                                 alpha     = 0.05) {
  
  # ── 1. One value per person x strain x medium x temperature ────────────────
  all_dat <- purrr::imap_dfr(pars_list, function(p, nm) {
    p |>
      dplyr::mutate(
        SetTemperature = as.numeric(as.character(SetTemperature)),
        Replicate      = as.character(Replicate)
      ) |>
      dplyr::filter(SetTemperature %in% temps, Replicate == as.character(ref_rep)) |>
      dplyr::transmute(
        person = nm, mutant_ID, growth_medium, SetTemperature,
        mumax  = as.numeric(mumax),
        maxOD  = as.numeric(maxOD)
      )
  }) |>
    dplyr::mutate(dplyr::across(c(mumax, maxOD),
                                ~ ifelse(is.finite(.x), .x, NA_real_))) |>   # -Inf / NaN -> NA
    dplyr::group_by(person, mutant_ID, growth_medium, SetTemperature) |>
    dplyr::summarise(mumax = mean(mumax, na.rm = TRUE),
                     maxOD = mean(maxOD, na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::mutate(dplyr::across(c(mumax, maxOD),
                                ~ ifelse(is.finite(.x), .x, NA_real_)))
  
  long <- all_dat |>
    tidyr::pivot_longer(c(mumax, maxOD), names_to = "param", values_to = "value") |>
    dplyr::filter(param %in% params)
  
  ref <- long |>
    dplyr::filter(person == reference) |>
    dplyr::select(mutant_ID, growth_medium, SetTemperature, param, ref_value = value)
  
  paired <- long |>
    dplyr::filter(person != reference) |>
    dplyr::inner_join(ref, by = c("mutant_ID", "growth_medium", "SetTemperature", "param")) |>
    dplyr::filter(!is.na(value), !is.na(ref_value))
  
  # ── 2. Test one block (one person, parameter, medium, temperature) ─────────
  run_test <- function(d) {
    n     <- nrow(d)
    empty <- tibble::tibble(n = n, mean_ref = NA_real_, mean_other = NA_real_,
                            mean_diff = NA_real_, pct_diff = NA_real_,
                            method = NA_character_, p.value = NA_real_,
                            spearman_rho = NA_real_, spearman_p = NA_real_)
    if (n < 5) return(empty)
    
    diffs  <- d$value - d$ref_value
    normal <- tryCatch(shapiro.test(diffs)$p.value > alpha, error = function(e) FALSE)
    
    if (normal) {
      tt     <- t.test(d$value, d$ref_value, paired = TRUE)
      method <- "Paired t-test"
      p      <- tt$p.value
    } else {
      ww     <- suppressWarnings(wilcox.test(d$value, d$ref_value, paired = TRUE, exact = FALSE))
      method <- "Wilcoxon signed-rank"
      p      <- ww$p.value
    }
    
    ct <- suppressWarnings(cor.test(d$value, d$ref_value, method = "spearman", exact = FALSE))
    
    tibble::tibble(
      n            = n,
      mean_ref     = mean(d$ref_value),
      mean_other   = mean(d$value),
      mean_diff    = mean(diffs),
      pct_diff     = 100 * mean(diffs) / mean(d$ref_value),
      method       = method,
      p.value      = p,
      spearman_rho = unname(ct$estimate),
      spearman_p   = ct$p.value
    )
  }
  
  tests <- paired |>
    dplyr::group_by(person, param, growth_medium, SetTemperature) |>
    dplyr::group_modify(~ run_test(.x)) |>
    dplyr::ungroup() |>
    dplyr::group_by(param) |>
    dplyr::mutate(p.adj = p.adjust(p.value, method = "BH")) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      sig_label = dplyr::case_when(
        is.na(p.adj)  ~ NA_character_,
        p.adj < 0.001 ~ "***",
        p.adj < 0.01  ~ "**",
        p.adj < 0.05  ~ "*",
        p.adj < 0.1   ~ ".",
        TRUE          ~ "ns"
      )
    ) |>
    dplyr::arrange(param, growth_medium, SetTemperature, person)
  
  # ── 3. Strain-by-strain differences (descriptive only: n = 1 per person) ───
  strain_diffs <- paired |>
    dplyr::mutate(diff = value - ref_value,
                  log2_ratio = log2(value / ref_value)) |>
    dplyr::arrange(param, growth_medium, SetTemperature, person, dplyr::desc(abs(log2_ratio)))
  
  list(tests = tests, strain_diffs = strain_diffs)
}
