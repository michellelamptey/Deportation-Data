# Runs the whole pipeline top to bottom: cleaning -> processing (long window) -> processing (short window).
# Set dev_mode to FALSE for the final run on the full data.
dev_mode <- TRUE

rmarkdown::render("data_cleaning.Rmd", params = list(dev_mode = dev_mode))

# long first, so the short-window report's comparison table shows both windows
for (w in c("long", "short")) {
  rmarkdown::render("circular_transfers_processing.Rmd",
                    params = list(window = w, dev_mode = dev_mode),
                    output_file = paste0("circular_transfers_processing_", w, ".pdf"))
}
