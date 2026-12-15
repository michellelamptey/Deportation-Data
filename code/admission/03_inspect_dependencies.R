report$redundant_stays$fd |> filter(!two_way) |> print(n = Inf)   # hierarchies
nrow(report$redundant_stays$fd_combo)                              # A + B -> C (full list in cleaning_report.rds)
report$redundant_stays$lin_deps                                    # exact linear combinations
