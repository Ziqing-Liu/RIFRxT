# ══════════════════════════════════════════════════════════════════════════════
# Compare your growth data with NB and VP (heat maps)
#
# Put this file in R/ next to Code_T.R and source() it from Master_T.R.
# Needs: tidyverse, patchwork, and grow96 (for blankODs / analyseODData) loaded.
#
# The NB / VP files are raw Gen5 plate-reader exports. They contain the OD
# readings per well but NOT the plate layout (which well is which mutant /
# medium), so the layout is borrowed from your own plate (see make_layout()).
# ══════════════════════════════════════════════════════════════════════════════

# ── Helpers ───────────────────────────────────────────────────────────────────

# "A01" and "A1" both become "A1" so wells can be matched between sources
norm_well <- function(w) {
  paste0(toupper(substr(w, 1, 1)), as.integer(sub("^[A-Za-z]", "", w)))
}

# ══════════════════════════════════════════════════════════════════════════════
# make_layout(): well -> mutant / medium / replicate map taken from YOUR data
# ══════════════════════════════════════════════════════════════════════════════
# data      : your processed data (output of processODData / blankODs)
# ref_temp  : a temperature that has the same plate map as the NB/VP plates
# ref_plate : which of your plates to copy the map from (NULL = first one found)
make_layout <- function(data, ref_temp = 43, ref_rep = 1, ref_plate = NULL) {
  d <- data |>
    dplyr::mutate(SetTemperature = as.numeric(as.character(SetTemperature))) |>
    dplyr::filter(SetTemperature == ref_temp,
                  as.character(Replicate) == as.character(ref_rep),
                  !is.na(mutant_ID), !is.na(growth_medium))
  
  if (nrow(d) == 0) {
    stop("No wells with a mutant_ID at ", ref_temp, "°C, replicate ", ref_rep, ".")
  }
  
  if (is.null(ref_plate)) {
    ref_plate <- d |>
      dplyr::group_by(Plate) |>
      dplyr::summarise(n = dplyr::n_distinct(Well)) |>
      dplyr::arrange(dplyr::desc(n)) |>
      dplyr::pull(Plate) |>
      dplyr::first()
  }
  
  layout <- d |>
    dplyr::filter(Plate == ref_plate) |>
    dplyr::distinct(Well, Replicate, mutant_ID, growth_medium)
  
  dup <- layout |> dplyr::count(Well) |> dplyr::filter(n > 1)
  if (nrow(dup) > 0) {
    warning("Wells appearing more than once: ", paste(dup$Well, collapse = ", "))
  }
  
  message("Layout from plate '", ref_plate, "', replicate ", ref_rep, ": ",
          nrow(layout), " wells, ",
          dplyr::n_distinct(layout$mutant_ID), " strains, media: ",
          paste(unique(layout$growth_medium), collapse = ", "))
  layout
}

# ══════════════════════════════════════════════════════════════════════════════
# read_gen5_od(): read one raw Gen5 CSV into long format
# ══════════════════════════════════════════════════════════════════════════════
read_gen5_od <- function(file, person, layout) {
  
  n_col <- max(count.fields(file, sep = ",", quote = "\"",
                            blank.lines.skip = FALSE), na.rm = TRUE)
  
  raw <- read.csv(file, header = FALSE, colClasses = "character", fill = TRUE,
                  col.names = paste0("V", seq_len(n_col)),
                  blank.lines.skip = FALSE, strip.white = TRUE,
                  fileEncoding = "UTF-8-BOM")
  
  # Metadata
  plate_label <- raw$V2[which(raw$V1 == "Plate Number")[1]]
  temp_line   <- raw$V2[which(raw$V1 == "Set Temperature")[1]]
  set_temp    <- as.numeric(sub(".*Setpoint\\s*([0-9.]+).*", "\\1", temp_line))
  if (is.na(set_temp)) stop("Could not read the set temperature from ", basename(file))
  
  # Kinetic table: header row is the one with "Time" in column 2 (then T°, A1..H12)
  hdr   <- which(raw$V2 == "Time")[1]
  wells <- unlist(raw[hdr, 4:n_col], use.names = FALSE)
  wells <- wells[wells != ""]
  n_w   <- length(wells)
  
  body_rows <- (hdr + 1):nrow(raw)
  stop_at   <- which(raw$V2[body_rows] == "")[1]          # first blank line = end of table
  if (!is.na(stop_at)) body_rows <- body_rows[seq_len(stop_at - 1)]
  
  # Time "h:mm:ss" -> hours
  time_h <- vapply(strsplit(raw$V2[body_rows], ":", fixed = TRUE), function(p) {
    p <- as.numeric(p)
    p[1] + p[2] / 60 + p[3] / 3600
  }, numeric(1))
  
  od <- raw[body_rows, 4:(3 + n_w), drop = FALSE]
  
  long <- tibble::tibble(
    Time_h   = rep(time_h, times = n_w),
    Well_raw = rep(wells, each = length(time_h)),
    OD       = suppressWarnings(as.numeric(unlist(od, use.names = FALSE)))   # OVRFLW -> NA
  )
  
  lay <- layout |> dplyr::mutate(.key = norm_well(Well))
  
  long |>
    dplyr::mutate(.key = norm_well(Well_raw)) |>
    dplyr::inner_join(lay, by = ".key") |>
    dplyr::mutate(
      Plate          = paste(person, plate_label, sep = "_"),
      SetTemperature = set_temp
    ) |>
    dplyr::select(Plate, Well, Replicate, mutant_ID, growth_medium,
                  SetTemperature, Time_h, OD)
}

# ══════════════════════════════════════════════════════════════════════════════
# analyse_person(): raw files -> same pipeline you use (blankODs + analyseODData)
# ══════════════════════════════════════════════════════════════════════════════
# files    : one or more Gen5 CSV paths for this person
# template : your own `data` object, used so the column names match what
#            blankODs()/analyseODData() expect
analyse_person <- function(files, person, layout, template,
                           h = 20, blank_value = 0.05) {
  
  od_candidates <- setdiff(grep("^od", names(template), ignore.case = TRUE, value = TRUE),
                           "blankedOD")
  if (length(od_candidates) == 0) {
    stop("Couldn't find a raw OD column in your data. Columns are: ",
         paste(names(template), collapse = ", "))
  }
  od_name <- od_candidates[1]
  
  long <- purrr::map_dfr(files, read_gen5_od, person = person, layout = layout)
  names(long)[names(long) == "OD"] <- od_name
  
  pad <- setdiff(names(template), c(names(long), "blankedOD"))
  if ("Temperature" %in% pad) long$Temperature <- long$SetTemperature
  if ("Time_min"    %in% pad) long$Time_min    <- long$Time_h * 60
  if ("Row"         %in% pad) long$Row         <- substr(long$Well, 1, 1)
  if ("Column"      %in% pad) long$Column      <- sub("^[A-Za-z]", "", long$Well)
  if ("WellType"    %in% pad) long$WellType    <- "DATA"
  pad <- setdiff(pad, c("Temperature", "Time_min", "Row", "Column", "WellType"))
  if (length(pad) > 0) {
    message("[", person, "] padding columns not in the raw file with NA: ",
            paste(pad, collapse = ", "))
    for (p in pad) long[[p]] <- NA
  }
  long <- long[, intersect(names(template), names(long))]
  
  # make every column the same type as in your own data
  for (nm in names(long)) {
    long[[nm]] <- as(long[[nm]], class(template[[nm]])[1])
  }
  
  long$blankedOD <- NA_real_       # placeholder that blankODs() fills in
  
  long <- blankODs(long, method = "fixed", value = blank_value)
  ga   <- analyseODData(long, h = h)
  
  ga$pars |> dplyr::mutate(person = person)
}
# ══════════════════════════════════════════════════════════════════════════════
# summarise_for_compare(): mean maxOD / mumax per mutant x temp x medium
# ══════════════════════════════════════════════════════════════════════════════
summarise_for_compare <- function(pars, person, temps = c(37, 43)) {
  pars |>
    dplyr::mutate(SetTemperature = as.numeric(as.character(SetTemperature))) |>
    dplyr::filter(SetTemperature %in% temps) |>
    dplyr::group_by(mutant_ID, SetTemperature, growth_medium) |>
    dplyr::summarise(
      max_OD = mean(maxOD, na.rm = TRUE),
      mumax  = mean(mumax, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(person = person)
}

# ══════════════════════════════════════════════════════════════════════════════
# plot_heatmap_compare(): heat maps of Me vs NB vs VP
# ══════════════════════════════════════════════════════════════════════════════
# compare_dat : bind_rows() of summarise_for_compare() outputs
# display     : "values"     -> each person's actual maxOD / mumax
#               "difference" -> (NB - Me) and (VP - Me); red = they are higher
# people      : row order (top to bottom) within each temperature
plot_heatmap_compare <- function(compare_dat, file_name,
                                 metric    = c("mumax", "max_od"),
                                 display   = c("values", "difference"),
                                 temps     = c(37, 43),
                                 people    = c("Me", "NB", "VP"),
                                 reference = "Me") {
  metric  <- match.arg(metric)
  display <- match.arg(display)
  
  fill_var    <- if (metric == "mumax") "mumax" else "max_OD"
  legend_base <- if (metric == "mumax") "mumax" else "maxOD"
  
  dat <- compare_dat |>
    dplyr::filter(SetTemperature %in% temps, person %in% people) |>
    dplyr::mutate(
      mutant_ID      = forcats::fct(mutant_ID, levels = c("WT", paste0("M", 1:28))),
      SetTemperature = factor(paste0(SetTemperature, "°C"),
                              levels = paste0(sort(temps), "°C")),
      person         = factor(person, levels = people)
    )
  
  if (display == "difference") {
    ref <- dat |>
      dplyr::filter(person == reference) |>
      dplyr::select(mutant_ID, SetTemperature, growth_medium,
                    ref_val = dplyr::all_of(fill_var))
    dat <- dat |>
      dplyr::filter(person != reference) |>
      dplyr::left_join(ref, by = c("mutant_ID", "SetTemperature", "growth_medium")) |>
      dplyr::mutate(delta = .data[[fill_var]] - ref_val) |>
      dplyr::mutate(person = droplevels(person))
  }
  
  media      <- sort(unique(dat$growth_medium))
  media_tags <- setNames(LETTERS[seq_along(media)], media)   # same tagging as plot_heatmap()
  
  make_panel <- function(med) {
    dat_med <- dat |> dplyr::filter(growth_medium == med)
    
    p <- ggplot(dat_med, aes(x = mutant_ID, y = person))
    
    if (display == "values") {
      p <- p +
        geom_tile(aes(fill = .data[[fill_var]]), colour = "white", linewidth = 0.5) +
        scale_fill_gradientn(
          colours  = colorRampPalette(c("#f7f7f7", "steelblue", "firebrick"))(100),
          name     = legend_base,
          na.value = "grey85"
        )
    } else {
      lim <- max(abs(dat_med$delta), na.rm = TRUE)
      p <- p +
        geom_tile(aes(fill = delta), colour = "white", linewidth = 0.5) +
        scale_fill_gradient2(
          low = "steelblue", mid = "#f7f7f7", high = "firebrick",
          midpoint = 0, limits = c(-lim, lim),
          name     = paste0("\u0394 ", legend_base, "\nvs ", reference),
          na.value = "grey85"
        )
    }
    
    p +
      facet_grid(SetTemperature ~ ., scales = "free_y", space = "free_y") +
      scale_x_discrete(drop = FALSE) +
      scale_y_discrete(limits = rev) +                  # first person listed on top
      labs(x = NULL, y = NULL, title = med, tag = media_tags[[med]]) +
      theme_minimal(base_size = 11) +
      theme(
        axis.text.x     = element_text(angle = 45, hjust = 1, size = 8),
        panel.grid      = element_blank(),
        strip.text      = element_text(face = "bold"),
        plot.title      = element_text(face = "bold"),
        legend.position = "right",
        plot.tag        = element_text(face = "bold", size = 16)
      )
  }
  
  panels <- lapply(media, make_panel)
  p <- patchwork::wrap_plots(panels, ncol = 1)
  
  ggsave(file_name, p, height = 4.5 * length(media), width = 11, create.dir = TRUE)
  return(p)
}
