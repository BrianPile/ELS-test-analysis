# rename files

# add a test_id field to file names that don't have it
library(tidyverse)
library(here)


dir = here("..", "OSA")

csv_paths = list.files(
  path = dir,
  pattern = "-OSA[.]csv$",
  full.names = TRUE
)

file_info = tibble(
  full_path = csv_paths,
  file_name = basename(full_path)
) |> 
  mutate(
    timestamp = str_extract(file_name, "\\d{4}-\\d{2}-\\d{2}_\\d{2}-\\d{2}-\\d{2}") |> ymd_hms(),
    has_test_id = str_detect(file_name, "_\\d{2}-\\d{2}-\\d{2}-[^-]+-OSA[.]csv"),
    test_id = str_extract(file_name, "_\\d{2}-\\d{2}-\\d{2}-([^-]+)-OSA[.]csv", group = 1)
  ) |> 
  mutate(
    new_test_id = case_when(
      has_test_id == FALSE ~ case_when(
        timestamp >= ymd_hms("2025-08-01_13-27-14") & timestamp <= ymd_hms("2025-08-04_01-02-33") ~ "NSM_setup_op1",
        timestamp >= ymd_hms("2025-08-04_01-30-42") & timestamp <= ymd_hms("2025-08-04_03-07-10") ~ "NSM_setup_op2",
        timestamp >= ymd_hms("2025-08-07_16-10-38") & timestamp <= ymd_hms("2025-08-07 16-10-38") ~ "change_to_POETSG_OSA"
      ),
      .default = test_id
    )
  ) |>
  # select(-full_path) |> 
  arrange(timestamp) |> 
  print(n = 5000)

file_info = file_info |> 
  mutate(
    new_file_name = if_else(
      condition = has_test_id,
      true = file_name,
      false = str_replace(
        string = file_name,
        pattern = "(\\d{4}-\\d{2}-\\d{2}_\\d{2}-\\d{2}-\\d{2})-OSA",
        replacement = paste0("\\1-", new_test_id, "-OSA")
      )
    )
  )

# preview the result
file_info |> 
  select(file_name, new_file_name) |> 
  print(n = 1000)

# perform rename only where the name actually changes
to_move = file.path(dir, file_info |> filter(!has_test_id) |> pull(file_name))
targets = file.path(dir, file_info |> filter(!has_test_id) |> pull(new_file_name))

file.rename(from = to_move, to = targets)

