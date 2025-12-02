# save data to kink investigation dirs

data.table::fwrite(
  x = df_liv,
  file = file.path('/Users/brianpile/POET Technologies Dropbox/Brian Pile/Brian Pile/Documents/ELS project/investigation - kink/data/processed', "20251129 els combined liv.csv")
)

data.table::fwrite(
  x = df_osa,
  file = file.path('/Users/brianpile/Desktop/ELS kink issue/data/processed', "20251114 els combined osa.csv")
)


# data.table::fwrite(
#   x = df_summary_final,
#   file = here('/Users/brianpile/POET Technologies Dropbox/Brian Pile/Brian Pile/Documents/ELS project/investigation - kink/data', "20251120 ELS summary data.csv")
# )


