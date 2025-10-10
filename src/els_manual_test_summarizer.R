#!/usr/bin/env Rscript
# ELS manual test summarizer — standalone Rscript with progress messages

# options(error = function() { traceback(2); quit(status = 1) })
# options(warn = 1)

# ---- helpers ----
msg <- function(x, type = "INFO") cat(sprintf("[%s] %s\n", type, x))

# ---- packages ----
need <- c(
  "tidyverse", "here", "devparext", "openxlsx",
  "readxl", "data.table", "fs"
)

load_or_install <- function(pkgs) {
  to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(to_install)) {
    msg(paste("Installing missing packages:", paste(to_install, collapse = ", ")), "SETUP")
    install.packages(to_install, repos = "https://cloud.r-project.org")
  }
  invisible(lapply(pkgs, require, character.only = TRUE))
}

msg("Loading required packages...")
suppressPackageStartupMessages(load_or_install(need))
theme_set(theme_bw())
msg("Packages loaded successfully.", "DONE")

# ---- helper scripts ----
msg("Sourcing local helper scripts...")
source(here::here("src", "combine_raw_csv.r"))
source(here::here("src", "judge_spec_compliance.r"))
msg("Helper scripts sourced.", "DONE")

# ---- load ELS specs ----
msg("Reading ELS specification sheet...")
df_spec <- readxl::read_xlsx(
  path  = here::here("doc", "ELS test specification table v0.xlsx"),
  sheet = "manual tester spec"
) |>
  dplyr::filter(
    !(symbol %in% c("dLp")),
    !is.na(symbol)
  )
msg("Specification table loaded.", "DONE")

# ---- wavelength targets ----
df_wl <- tibble::tribble(
  ~ch_oe, ~Lpspec,
  0,      1568.77,
  1,      1572.06,
  2,      1575.37,
  3,      1578.69,
  4,      1582.02
)
msg("Wavelength reference table prepared.", "DONE")

# =========================
# Load raw data (LIV, OSA)
# =========================
msg("Checking for pre-combined LIV data...")
combined_liv_path <- here::here("data", "processed", "ELS manual test - combined liv data.csv")

if (fs::file_exists(combined_liv_path)) {
  msg("Found combined LIV data. Loading from CSV...")
  df_liv <- data.table::fread(file = combined_liv_path) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      test_id = as.factor(test_id),
      test_id = forcats::fct_relevel(test_id, "UVcure", "OvenRamp", "TC10", "FinalTest")
    )
  msg("LIV data loaded successfully.", "DONE")
} else {
  msg("No combined LIV file found — generating it from raw CSVs...", "WARN")
  liv_dir <- here::here("..", "manual test", "LIV")
  df_liv  <- combine_raw_liv_csv(raw_dir = liv_dir, output_path = combined_liv_path)
  msg("Raw LIV files combined and saved.", "DONE")
}

msg("Checking for pre-combined OSA data...")
combined_osa_path <- here::here("data", "processed", "ELS manual test - combined osa data.csv")

if (fs::file_exists(combined_osa_path)) {
  msg("Found combined OSA data. Loading from CSV...")
  df_osa <- data.table::fread(file = combined_osa_path) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      test_id = as.factor(test_id),
      test_id = forcats::fct_relevel(test_id, "UVcure", "OvenRamp", "TC10", "FinalTest")
    )
  msg("OSA data loaded successfully.", "DONE")
} else {
  msg("No combined OSA file found — generating it from raw CSVs...", "WARN")
  osa_dir <- here::here("..", "manual test", "OSA")
  df_osa  <- combine_raw_osa_csv(raw_dir = osa_dir, output_path = combined_osa_path)
  msg("Raw OSA files combined and saved.", "DONE")
}

# =========================
# Filtering (latest per group)
# =========================
msg("Filtering LIV and OSA data to most recent measurements...")
df_liv <- df_liv |>
  dplyr::filter(
    .by = c(els_id, ch, test_id),
    str_detect(els_id, "ELSM"),
    test_id %in% c("UVcure", "OvenRamp", "TC10", "FinalTest"),
    timestamp == max(timestamp)
  )

df_osa <- df_osa |>
  dplyr::filter(
    .by = c(els_id, ch, test_id),
    str_detect(els_id, "ELSM"),
    test_id %in% c("UVcure", "OvenRamp", "TC10", "FinalTest"),
    timestamp == max(timestamp)
  )
msg("Filtering complete.", "DONE")

# =========================
# Summarization
# =========================
msg("Summarizing LIV data...")

Ifvec <- c(100, 200, 300, 400, 500) * 1e-3
Ixvec <- 50e-3
Popvec <- c(50, 63) * 1e-3
Ik1 <- 250
Ik2 <- 495

# good
df_summary_liv <- df_liv |>
  dplyr::group_by(dplyr::across(-c(current:mpd_current))) |>
  summarize_raw_liv_data(
    If_vec = Ifvec,
    Ix_vec = Ixvec,
    Pop_vec = Popvec,
    Ik1 = Ik1,
    Ik2 = Ik2,
    n1_smooth = 3,
    n2_smooth = 3
  ) |>
  dplyr::ungroup() |>
  dplyr::mutate(KINK = abs(KINK))

# good
msg("Extracting MPD summary...")
df_summary_mpd_long <- df_liv |>
  dplyr::group_by(dplyr::across(-c(current:mpd_current))) |>
  dplyr::reframe(
    Idark = extract_pf_from_pi(current, mpd_current, I0 = 1e-3),
    Ifpd_index = seq_along(Ifvec),
    Ipd = purrr::map_dbl(Ifvec, \(x) extract_pf_from_pi(current, mpd_current, I0 = x) / 1e-3)
  )

# good
df_summary_mpd <- df_summary_mpd_long |>
  tidyr::pivot_wider(
    names_from  = Ifpd_index,
    values_from = Ipd,
    names_sep   = "",
    names_prefix = "Ipd"
  )

# fixed
df_summary_liv <- dplyr::full_join(df_summary_liv, df_summary_mpd) #, by = dplyr::join_by())
msg("LIV summarization complete.", "DONE")

msg("Summarizing OSA data...")
df_summary_osa <- df_osa |>
  dplyr::group_by(dplyr::across(-c(wavelength, power))) |>
  dplyr::summarize(
    Lp    = extract_peak_wav(wavelength, power),
    SMSR  = extract_smsr(wavelength, power),
    Pp    = extract_peak_power(power),
    BW20dB = extract_full_width(wavelength, power, threshold = -20, plot_debug = FALSE),
    .groups = "drop"
  )

# join the WL spec and create relative wavelength column
df_summary_osa = df_summary_osa |> 
  left_join(df_wl) |> 
  relocate(Lpspec, .after = Lp) |> 
  mutate(Lprel = Lp - Lpspec, .after = Lpspec)

# pivot wider so each channel data is a single row
df_summary_osa_wide = df_summary_osa |>
  rename(If_osa = If) |> 
  mutate(
    .by = c(els_id, ch, timestamp),
    If_index = seq_along(If_osa)
  ) |> 
  # arrange(els_id, ch, timestamp) |> 
  pivot_wider(
    names_from = If_index,
    values_from = c(If_osa, Lp, Lprel, SMSR, Pp, BW20dB),
    names_sep = ""
  )

# add channel wavelength spacing column
df_summary_osa_wide = df_summary_osa_wide |> 
  mutate(
    .by = c(els_id, test_id, oe_position),
    dLp7 = Lp7 - lag(Lp7, order_by = ch_oe)
  )
msg("OSA summarization complete.", "DONE")

msg("Joining LIV and OSA summaries...")
df_summary <- dplyr::full_join(
  df_summary_liv, df_summary_osa_wide,
  by = dplyr::join_by(els_id, els_num, oe_position, ch, ch_oe, dut_id, test_id, temperature),
  suffix = c("_liv", "_osa")
) |>
  dplyr::mutate(
    test_id = forcats::fct_relevel(test_id, "UVcure", "OvenRamp", "TC10", "FinalTest")
  ) |>
  dplyr::arrange(els_id, test_id, ch)
msg("Combined summary ready.", "DONE")

# =========================
# In-process parameter change
# =========================
msg("Calculating in-process parameter changes...")
df_summary <- df_summary |>
  dplyr::mutate(
    .by = c(els_id, ch),
    dPf4_pct = 100 * (Pf4 / dplyr::first(Pf4, order_by = test_id) - 1)
  )
msg("Parameter change calculations done.", "DONE")

# =========================
# PASS / FAIL Judgement
# =========================
msg("Applying PASS/FAIL criteria...")
df_summary_final <- judge_spec_compliance(df_summary, df_spec)
msg("PASS/FAIL judgement complete.", "DONE")

# =========================
# Output Excel
# =========================
msg("Writing summary Excel file...")
summary_output_path <- here::here("data", "output", "ELS summary data.xlsx")
dir.create(dirname(summary_output_path), showWarnings = FALSE, recursive = TRUE)

data_rows <- 2:(nrow(df_summary_final) + 1)
pf_cols   <- 125:136

wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "summary data")
openxlsx::writeData(wb, "summary data", df_summary_final)

fail_style <- openxlsx::createStyle(bgFill = "#F2DCDB", fontColour = "#9C0006")
pass_style <- openxlsx::createStyle(bgFill = "#C6EFCE", fontColour = "#006100")

openxlsx::conditionalFormatting(
  wb, "summary data", cols = pf_cols, rows = data_rows,
  rule = "TRUE", type = "contains", style = pass_style
)
openxlsx::conditionalFormatting(
  wb, "summary data", cols = pf_cols, rows = data_rows,
  rule = "FALSE", type = "contains", style = fail_style
)
openxlsx::freezePane(wb, "summary data", firstActiveRow = 2, firstActiveCol = 11)
openxlsx::addFilter(wb, "summary data", row = 1, cols = 1:ncol(df_summary_final))
openxlsx::saveWorkbook(wb, summary_output_path, overwrite = TRUE)
msg(paste("Summary Excel written to:", summary_output_path), "DONE")

msg("All processing complete! ✅", "SUCCESS")
