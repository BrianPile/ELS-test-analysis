# rename files

# change underscore right after timestamp to hyphen
library(tidyverse)
library(here)


dir = here("..", "LIV")

csv_paths = list.files(
  path = dir,
  pattern = "-LIV[.]csv$",
  full.names = TRUE
)

# create new file names with underscore after timestamp replaced with a hyphen
new_fnames = str_replace(basename(csv_paths), "(\\d{4}-\\d{2}-\\d{2}_\\d{2}-\\d{2}-\\d{2})_", "\\1-") # \\1 refers to the first group in the regex pattern

# create full new paths
new_paths = file.path(dir, new_fnames)

# preview changes
tibble(old = basename(csv_paths), new = basename(new_paths)) |> print(n = Inf)

# perform rename only where the name actually changes
to_move = csv_paths[csv_paths != new_paths]
targets = new_paths[csv_paths != new_paths]

file.rename(from = to_move, to = targets)

