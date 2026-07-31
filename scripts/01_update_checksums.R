# Run after adding or intentionally replacing the five files under data/raw/.

required <- c("readr", "digest", "fs", "here", "tibble")
missing <- setdiff(required, rownames(installed.packages()))

if (length(missing) > 0L) {
  stop(
    paste("Missing packages:", paste(missing, collapse = ", ")),
    call. = FALSE
  )
}

root <- here::here()
data_dir <- fs::path(root, "data", "raw")
checksum_path <- fs::path(root, "config", "data_checksums.csv")

file_names <- c(
  "para_adocao_por_faixa_etaria.csv",
  "para_busca_ativa_por_faixa_etaria.csv",
  "em_processo_por_faixa_etaria.csv",
  "pretendentes_ativos_por_idade_aceita.csv",
  "pretendentes_ativos_perfil_da_familia.csv"
)

paths <- fs::path(data_dir, file_names)
missing_files <- file_names[!fs::file_exists(paths)]

if (length(missing_files) > 0L) {
  stop(
    paste0(
      "Missing local inputs: ",
      paste(missing_files, collapse = ", ")
    ),
    call. = FALSE
  )
}

checksums <- tibble::tibble(
  file_name = file_names,
  sha256 = vapply(
    paths,
    digest::digest,
    FUN.VALUE = character(1),
    algo = "sha256",
    serialize = FALSE
  )
)

readr::write_csv(
  checksums,
  checksum_path
)

message("SHA-256 values written to ", checksum_path)
