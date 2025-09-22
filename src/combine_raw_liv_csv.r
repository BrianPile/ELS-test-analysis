# ================================================
# Script Name: combine_raw_liv_csv.R
# Author: Brian Pile
# Date Created: 2025-09-22
# Last Updated: 2025-09-22
# Purpose:
#   Combine individual raw LIV csv files into one big csv file.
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
    output_path = here::here("data", "processed", "ELS manual test - combined liv data.csv")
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
  ELS_NUM_START_PRODUCTION = 20
  df_liv = df_liv |> 
    mutate(ch_oe = if_else(els_num <= ELS_NUM_START_PRODUCTION, ch_oe - 1, ch_oe, NA)) |>
    mutate(dut_id = paste(sep = "-", els_id, ch), .after = els_num)    
  
  # write combined data to csv file ----
  data.table::fwrite(df_liv, file = output_path)
  
  return(df_liv)
  
}