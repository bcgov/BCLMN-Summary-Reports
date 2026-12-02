library(rmarkdown)
library(dplyr)

# --- Define the list of lakes to render ---
all_bclmn_locations <- read.csv("BCLMN_Sites.csv")

# --- Path to the report template and parameter CSV ---
rmd_path        <- "lake_report.Rmd"
parameter_file  <- "parameters_with_BCWQG_AquaticLife.csv"   # same categorisation file used for every lake
output_dir      <- "rendered_reports"

if (!dir.exists(output_dir)) dir.create(output_dir)

# --- Loop through each lake and render ---
for (i in seq_len(nrow(all_bclmn_locations))) {

  this_lake <- all_bclmn_locations[i, ]

  # Build a safe file name from the title (spaces -> underscores, strip punctuation)
  safe_name <- gsub("[[:punct:] ]+", "_", this_lake$Map_Label)
  out_file  <- paste0(safe_name, "_", this_lake$EMS_ID, ".html")

  message("Rendering: ", this_lake$Map_Label, " (", this_lake$EMS_ID, ") -> ", out_file)

  tryCatch({
    rmarkdown::render(
      input       = rmd_path,
      intermediates_dir = tempdir(),
      clean = TRUE,
      output_file = out_file,
      output_dir  = output_dir,
      params = list(
        title           = this_lake$Map_Label,
        ems_id          = this_lake$EMS_ID,
        parameter_file  = parameter_file
      ),
      envir = new.env()   # ensures a clean environment for each render
    )
  }, error = function(e) {
    message("  FAILED: ", this_lake$Map_Label, " — ", conditionMessage(e))
  })
}

message("Done. Reports saved to: ", output_dir)
