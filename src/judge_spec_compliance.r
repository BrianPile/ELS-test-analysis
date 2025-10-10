# els pass fail judgement

judge_spec_compliance = function(df_summary, df_spec) {
  
  # values to assign for conditional results
  cond_true    = TRUE
  cond_false   = FALSE
  cond_missing = NA
  
  # ensure df_spec has one row per symbol (keep the first if there are duplicates)
  df_spec_clean = df_spec %>%
    distinct(symbol, .keep_all = TRUE)
  
  # calculate pass/fail results
  df_spec
  df_summary_pf = df_summary |> 
    # select enough columns for a unique ID, and the columns to judge
    select(els_id, ch, test_id, timestamp_liv, df_spec_clean$symbol) |>
    
    # pivot longer only the measurement columns that also appear as symbols in df_spec
    pivot_longer(
      cols = any_of(df_spec_clean$symbol),
      names_to = "symbol",
      values_to = "value"
    ) |> 
    
    # join the spec limits for each parameter symbol
    left_join(df_spec_clean |> select(symbol, LSL, USL), by = "symbol") |> 
    
    # compute pass/fail per row by assigning the cond_* values
    mutate(
      pf_value = if_else(
        condition = between(value, LSL, USL),
        true      = cond_true,
        false     = cond_false,
        missing   = cond_missing
      ),
      pf_col = paste0("pf_", symbol)
    ) |>
    
    # keep the unique ID columns and pf_value and pf_col, then pivot wider
    select(-LSL, -USL, -symbol, -value) |> 
    pivot_wider(
      names_from  = pf_col,
      values_from = pf_value
    ) |> 
    replace_na(list(pf_Ith1d = FALSE, pf_Iop1 = FALSE))
  
  
  # join the pass fail columns onto the summary data
  not_final_test_params = c("pf_Ith1d", "pf_Iop1", "pf_Pf4", "pf_Vf4", "pf_KINK", "pf_Idark", "pf_Ipd4", "pf_dPf4_pct") # only these parameters are checked at tests other than FinalTest
  df_summary_final = left_join(df_summary, df_summary_pf, by = join_by(els_id, ch, timestamp_liv, test_id)) |> 
    mutate(
      pf_final = case_when(
        test_id == "FinalTest" ~
          if_all(
            .cols = starts_with("pf_"),
            .fns = \(x) x == TRUE
          ),
        .default =
          if_all(
            .cols = any_of(not_final_test_params),
            .fns = \(x) x == TRUE
          )
      )
    )
  
}