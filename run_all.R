# Run from the repository root: Rscript run_all.R

source(
  file.path(
    "R",
    "00_validate_inputs.R"
  ),
  encoding = "UTF-8"
)

source(
  file.path(
    "R",
    "01_analysis.R"
  ),
  encoding = "UTF-8"
)

session_path <- file.path(
  "output",
  "session_info.txt"
)

writeLines(
  capture.output(
    sessionInfo()
  ),
  con = session_path,
  useBytes = TRUE
)

message("Replication completed. Session information: ", session_path)
