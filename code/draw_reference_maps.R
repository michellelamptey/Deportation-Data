# Map inputs are fixed geographic and label-position snapshots.
render_snapshot <- function(folder,script) {
  previous <- setwd(file.path("maps",folder))
  on.exit(setwd(previous))
  source(script,local=globalenv(),encoding="UTF-8")
}
render_snapshot("geographic","plot_geographic_flows.R")
for (name in c("Admissions","Return-rates")) {
  render_snapshot("overview",paste0(name,".R"))
  render_snapshot("top10",paste0(name,"-Top10.R"))
}
