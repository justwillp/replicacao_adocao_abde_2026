# Validate the five input CSV files committed under data/raw/.

pacotes_necessarios <- c(
  "readr",
  "janitor",
  "fs",
  "here",
  "digest",
  "tibble",
  "purrr",
  "dplyr"
)

faltantes <- setdiff(
  pacotes_necessarios,
  rownames(installed.packages())
)

if (length(faltantes) > 0L) {
  stop(
    paste0(
      "Pacotes ausentes: ",
      paste(faltantes, collapse = ", "),
      ". Execute renv::restore() ou scripts/00_initialize_renv.R."
    ),
    call. = FALSE
  )
}

raiz_projeto <- Sys.getenv(
  "REPLICATION_ROOT",
  unset = ""
)

if (!nzchar(raiz_projeto)) {
  raiz_projeto <- here::here()
}

pasta_dados <- fs::path(
  raiz_projeto,
  "data",
  "raw"
)

arquivo_checksums <- fs::path(
  raiz_projeto,
  "config",
  "data_checksums.csv"
)

esquema_bases <- list(
  "para_adocao_por_faixa_etaria.csv" =
    c("faixa_etaria", "quantidade"),
  "para_busca_ativa_por_faixa_etaria.csv" =
    c("faixa_etaria", "quantidade"),
  "em_processo_por_faixa_etaria.csv" =
    c("faixa_etaria", "quantidade"),
  "pretendentes_ativos_por_idade_aceita.csv" =
    c("idade_aceita", "quantidade"),
  "pretendentes_ativos_perfil_da_familia.csv" =
    c("perfil_da_familia", "quantidade")
)

arquivos_esperados <- names(esquema_bases)

caminhos <- fs::path(
  pasta_dados,
  arquivos_esperados
)

arquivos_ausentes <- arquivos_esperados[
  !fs::file_exists(caminhos)
]

if (length(arquivos_ausentes) > 0L) {
  stop(
    paste0(
      "Inclua os seguintes arquivos em data/raw/: ",
      paste(arquivos_ausentes, collapse = ", ")
    ),
    call. = FALSE
  )
}

validar_arquivo <- function(nome_arquivo) {

  caminho <- fs::path(
    pasta_dados,
    nome_arquivo
  )

  dados <- readr::read_csv(
    caminho,
    locale = readr::locale(encoding = "UTF-8"),
    show_col_types = FALSE,
    progress = FALSE
  ) |>
    janitor::clean_names()

  colunas_ausentes <- setdiff(
    esquema_bases[[nome_arquivo]],
    names(dados)
  )

  if (length(colunas_ausentes) > 0L) {
    stop(
      paste0(
        "Colunas ausentes em ",
        nome_arquivo,
        ": ",
        paste(colunas_ausentes, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  quantidade <- suppressWarnings(
    as.numeric(dados$quantidade)
  )

  if (
    anyNA(quantidade) ||
    any(!is.finite(quantidade)) ||
    any(quantidade < 0)
  ) {
    stop(
      paste0(
        "A coluna quantidade contém valores ausentes, não numéricos ou negativos em ",
        nome_arquivo,
        "."
      ),
      call. = FALSE
    )
  }

  tibble::tibble(
    file_name = nome_arquivo,
    rows = nrow(dados),
    sha256_observed = digest::digest(
      file = caminho,
      algo = "sha256",
      serialize = FALSE
    )
  )
}

registro_validacao <- purrr::map_dfr(
  arquivos_esperados,
  validar_arquivo
)

if (fs::file_exists(arquivo_checksums)) {

  checksums <- readr::read_csv(
    arquivo_checksums,
    show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  )

  if (!all(c("file_name", "sha256") %in% names(checksums))) {
    stop(
      "config/data_checksums.csv deve conter as colunas file_name e sha256.",
      call. = FALSE
    )
  }

  comparacao <- registro_validacao |>
    dplyr::left_join(
      checksums,
      by = "file_name"
    ) |>
    dplyr::filter(
      !is.na(sha256),
      nzchar(sha256),
      tolower(sha256_observed) != tolower(sha256)
    )

  if (nrow(comparacao) > 0L) {
    stop(
      paste0(
        "Checksum divergente para: ",
        paste(comparacao$file_name, collapse = ", "),
        ". Rode scripts/01_update_checksums.R apenas se a alteração das bases for intencional."
      ),
      call. = FALSE
    )
  }
}

fs::dir_create(
  fs::path(raiz_projeto, "output"),
  recurse = TRUE
)

readr::write_csv(
  registro_validacao,
  fs::path(
    raiz_projeto,
    "output",
    "input_validation.csv"
  )
)

message("Arquivos de entrada validados em: ", pasta_dados)
