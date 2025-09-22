# load and tidy LeiQi fiber aligner data

library(tidyverse)
library(here)
theme_set(theme_bw())

plot_param_change = function(data, x, y, ylim = c(-2, 2), hlines = c(-1, 1)) {
  
  ggplot(data, aes(x = {{ x }}, y = {{ y }}, group = dut_id, color = as.factor(ch))) +
    geom_line(alpha = 1) +
    geom_point(alpha = 1) +
    geom_hline(yintercept = hlines) +
    scale_color_manual(values = c("black", "red", "gray70", "gray40", "brown", "green", "orange", "blue")) +
    facet_wrap(~ els_id)
}


file_path = here("..", "docs", "LeiQi fiber aligner data")

aa_files = list.files(
  path = file_path,
  pattern = "bp edit",
  full.names = TRUE
)

df0 = aa_files |> 
  set_names() |> 
  map(\(x) readxl::read_excel(
    x,
    col_types = c("date", rep("text", 46))
  )) |> 
  list_rbind() |> 
  # janitor::clean_names(case = "old_janitor") |> 
  select(
    -starts_with("PER")
  ) |> 
  mutate(
    across(AA1:UVDrop8, as.numeric)
  ) |> 
  glimpse()

df1 = df0 |>
  pivot_longer(
    cols = AA1:UVDrop8,
    names_to = c("process_step", "ch"),
    values_to = "power",
    names_pattern = "(.+)(\\d)"
  ) |> 
  rename(
    els_id = SN
  ) |> 
  mutate(
    els_id = paste0("ELS", sprintf("%04d", parse_number(els_id)))
  ) |> 
  mutate(
    ch = paste0("CH", ch),
    dut_id = paste(sep = "-", els_id, ch)
  ) |> 
  relocate(ch, dut_id, .after = els_id) |> 
  mutate(
    process_step = as.factor(process_step) |>
      fct_relevel("AA", "BeforeUV", "AfterUV", "UVDrop")
  ) |> 
  print()


df2 = df1 |> 
  mutate(
    .by = c(els_id, ch),
    dP = power - first(power, order_by = process_step)
  ) |> 
  print(n = Inf)

# power tracking
df2 |> 
  filter(
    # power > 0,
    process_step != "UVDrop"
  ) |> 
  ggplot(aes(x = process_step, y = power, color = ch, group = dut_id)) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = c("black", "red", "gray70", "gray40", "brown", "green", "orange", "blue")) + 
  coord_cartesian(ylim = c(-3, 15)) +
  facet_wrap(~ els_id) +
  labs(
    title = "LeiQi Auto Fiber Aligner Power Data",
    y = "Power (dBm)"
  )

# delta power tracking
df2 |> 
  filter(
    # power > 0,
    process_step != "UVDrop"
  ) |> 
  ggplot(aes(x = process_step, y = dP, color = ch, group = dut_id)) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = c("black", "red", "gray70", "gray40", "brown", "green", "orange", "blue")) + 
  coord_cartesian(ylim = c(-2, 2)) +
  facet_wrap(~ els_id) +
  labs(
    title = "LeiQi Auto Fiber Aligner Power Data",
    y = "dP (dB)"
  )
