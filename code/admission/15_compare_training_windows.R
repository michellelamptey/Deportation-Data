comparison <- list.files(data_dir, paste0("^results_(long|short)", suffix, "\\.rds$"), full.names = TRUE) |>
  map(readRDS) |>
  list_rbind()
write_csv(comparison,"outputs/full/window_comparison.csv")
comparison |>
  mutate(across(where(is.double), \(x) round(x, 3))) |>
  pivot_longer(-window, names_to = "measure", values_transform = as.character) |>
  pivot_wider(names_from = window, values_from = value) |>
  print(n = Inf)
