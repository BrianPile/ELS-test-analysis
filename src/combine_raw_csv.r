# ================================================
# Script Name: combine_raw_csv.R
# Author: Brian Pile
# Date Created: 2025-09-22
# Last Updated: 2025-09-22
# Purpose:
#   Combine individual raw csv files into one big csv file.
#
# Inputs:
#   - Path to csv file location.
#
# Outputs:
#   - Combined LIV csv file.
#
# Dependencies:
#   - List required R packages or sourced scripts.
#
# Notes:
#   - Any assumptions, caveats, or usage instructions.
#
# ================================================

combine_raw_liv_csv = function(
    raw_dir = here::here("..", "manual test", "LIV"),
    output_path = here::here("data", "processed", "ELS manual test - combined liv data.csv"),
    save_flag = FALSE
) {
  
  
  # get list of liv csv files, then load and combine data ----
  liv_files = list.files(
    path = raw_dir,
    pattern = "-LIV[.]csv",
    full.names = TRUE
  )
  
  df_liv0 = liv_files |> 
    set_names() |> 
    map(\(x) data.table::fread(x)) |> 
    list_rbind(names_to = "fullpath") |> 
    as_tibble()
  
  
  # transform data ----
  df_liv = df_liv0 |> 
    rename(
      current = `current[mA]`,
      power = `power[mW]`,
      voltage = `voltage[V]`,
      mpd_current = `mpd_current[mA]`
    ) |> 
    mutate(
      current = current * 1e-3,
      power = power * 1e-3,
      mpd_current = mpd_current * 1e-3
    ) |> 
    mutate(
      fname = basename(fullpath),
      .after = fullpath
    ) |>
    separate_wider_regex(
      cols = fname,
      patterns = c(
        els_id = "[^-]+", "-",
        ch = "[^-]+", "-",
        temperature = "[^-]+", "-",
        timestamp = "\\d{4}-\\d{2}-\\d{2}_\\d{2}-\\d{2}-\\d{2}", "-",
        test_id = "[^-]+", "-LIV[.]csv$"
      ),
      too_few = "error",
      cols_remove = FALSE
    ) |> 
    relocate(fname, .before = els_id) |>
    mutate(els_id = toupper(els_id)) |> 
    mutate(els_num = parse_number(els_id), .after = els_id) |> 
    mutate(ch = parse_number(ch)) |>
    mutate(ch_oe = (ch-1) %% 4 + 1, .after = ch) |> 
    mutate(oe_position = (ch-1) %/% 4 + 1, .after = els_num) |> 
    select(-fullpath)
  
  # convert test_id to factor, for sorting properly in sequence
  df_liv = df_liv |> 
    mutate(
      test_id = as.factor(test_id),
      test_id = fct_relevel(test_id, "UVcure", "OvenRamp", "TC10", "FinalTest")
    )
  
  # adjust ELS channel numbering for pre production builds that use CH0-CH3
  ELS_NUM_START_PRODUCTION = 0
  df_liv = df_liv |> 
    mutate(ch_oe = if_else(els_num <= ELS_NUM_START_PRODUCTION, ch_oe - 1, ch_oe, NA)) |>
    mutate(dut_id = paste(sep = "-", els_id, ch), .after = els_num)    
  
  # write combined data to csv file ----
  if (save_flag) {
    message("writing LIV csv file!!!")
    data.table::fwrite(df_liv, file = output_path)
  }
  
  return(df_liv)
  
}


combine_raw_osa_csv = function(
    raw_dir = here::here("..", "manual test", "OSA"),
    output_path = here::here("data", "processed", "ELS manual test - combined osa data.csv"),
    save_flag = FALSE
) {
  
  # wavelength targets
  df_wl = tribble(
    ~ch_oe, ~Lpspec,
    0,      1568.77,
    1,      1572.06,
    2,      1575.37,
    3,      1578.69,
    4,      1582.02
  )
  
  # get list of osa csv files, then load and combine data ----
  osa_files = list.files(
    path = raw_dir,
    pattern = "-OSA[.]csv",
    full.names = TRUE
  )
  
  df_osa0 = osa_files |> 
    set_names() |> 
    map(\(x) data.table::fread(x)) |> 
    list_rbind(names_to = "fullpath") |> 
    as_tibble()
  
  # transform data ----
  df_osa = df_osa0 |> 
    mutate(
      fname = basename(fullpath), .after = fullpath,
    ) |> 
    rename(
      wavelength = `wavelength[nm]`,
      power = `power[dBm]`
    ) |> 
    separate_wider_regex(
      cols = fname,
      patterns = c(
        els_id = "^[^_]+", "-",
        ch = "CH\\d", "-",
        temperature = "\\d{2}C", "-",
        If = "\\d{3}", "mA-",
        timestamp = "\\d{4}-\\d{2}-\\d{2}_\\d{2}-\\d{2}-\\d{2}", "-",
        test_id = "[^-]+", "-OSA[.]csv"
      ),
      too_few = "error"
    ) |> 
    mutate(els_id = toupper(els_id)) |> 
    mutate(els_num = parse_number(els_id), .after = els_id) |> 
    mutate(ch = parse_number(ch)) |> 
    mutate(ch_oe = (ch-1) %% 4 + 1, .after = ch) |> 
    mutate(oe_position = (ch-1) %/% 4 + 1, .after = els_num) |> 
    select(-fullpath)
  
  # convert test_id to factor
  df_osa = df_osa |> 
    mutate(
      test_id = as.factor(test_id),
      test_id = fct_expand(test_id, "UVcure", "OvenRamp", "TC10", "FinalTest"), # this adds levels so that the next line doesn't produce warnings
      test_id = fct_relevel(test_id, "UVcure", "OvenRamp", "TC10", "FinalTest")
    )
  
  # adjust ELS channel numbering for pre production builds that use CH0-CH3
  ELS_NUM_START_PRODUCTION = 0
  df_osa = df_osa |> 
    mutate(ch_oe = if_else(els_num <= ELS_NUM_START_PRODUCTION, ch_oe - 1, ch_oe, NA)) |> 
    mutate(dut_id = paste(sep = "-", els_id, ch), .after = els_num)
  
  # join WL spec so that relative wavelength calculations can be done
  df_osa = left_join(df_osa, df_wl, by = "ch_oe") |> 
    relocate(Lpspec, .after = ch_oe)
  
  # write combined data to csv file ----
  if (save_flag) {
    message("Saving OSA csv file!!!")
    data.table::fwrite(df_osa, file = output_path)
  }
  
  return(df_osa)
  
}


