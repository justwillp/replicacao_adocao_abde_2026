# Creates the first renv.lock. Run once, inspect it, and commit it.

if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv", repos = "https://cloud.r-project.org")
}

if (!file.exists("renv.lock")) {
  renv::init(bare = TRUE, restart = FALSE)
}

packages <- c(
  "tidyverse",
  "janitor",
  "scales",
  "MASS",
  "fs",
  "here",
  "digest"
)

renv::install(packages)
renv::settings$snapshot.type("explicit")
renv::snapshot(prompt = FALSE)
message("Created/updated renv.lock. Test run_all.R before committing.")
