# ============================================================
# ANÁLISE INTEGRADA DO MATCHING ADOTIVO
# Diagnóstico de Hall + simulação de mecanismos + extensão ECR
#
# CORREÇÕES PRINCIPAIS:
#   1. As quatro políticas ECR são aplicadas à MESMA população
#      simulada em cada cenário e repetição.
#   2. O cenário central da ECR utiliza médias agregadas
#      disponíveis para o Brasil.
#   3. O suporte está sujeito a uma restrição agregada de
#      capacidade/orçamento.
#   4. As comparações com o benchmark aleatório são pareadas.
#   5. A avaliação dos contratos foi vetorizada para reduzir o
#      tempo computacional.
#   6. O risco de ruptura usa coeficientes ECR-R ancorados em
#      Harkins (2014); os demais efeitos são identificados como
#      componentes estruturais e submetidos a sensibilidade.
#   7. Os três cenários ECR reutilizam a mesma população estrutural
#      em cada repetição; apenas as médias da ECR são alteradas.
#
# IMPORTANTE:
#   - A compatibilidade observada é reduzida à dimensão etária.
#   - Os coeficientes ECR do risco de ruptura são transportados
#     de uma amostra norte-americana de cuidadores adotivos.
#   - Relação segura, necessidade regulatória e suporte continuam
#     sendo componentes estruturais, não efeitos causais brasileiros.
# ============================================================


# ============================================================
# 0. PACOTES
# ============================================================

pacotes_instalar <- c(
  "tidyverse",
  "janitor",
  "scales",
  "MASS"
)

pacotes_carregar <- c(
  "tidyverse",
  "janitor",
  "scales"
)

faltantes <- setdiff(
  pacotes_instalar,
  rownames(installed.packages())
)

if (length(faltantes) > 0L) {
  install.packages(faltantes)
}

invisible(
  lapply(
    pacotes_carregar,
    library,
    character.only = TRUE
  )
)


# ============================================================
# 1. CAMINHOS
# ============================================================

pasta_dados <- "G:/Meu Drive/Projetos/Paper AED adoção"

pasta_saida <- file.path(
  pasta_dados,
  "resultados_empiricos_corrigidos"
)

pasta_saida_geral <- file.path(
  pasta_saida,
  "simulacao_geral"
)

pasta_saida_ecr <- file.path(
  pasta_saida,
  "simulacao_ecr"
)

dir.create(
  pasta_saida_geral,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  pasta_saida_ecr,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# 2. LEITURA DOS CSVs
# ============================================================

indice_csv <- tibble::tibble(
  caminho = list.files(
    path = pasta_dados,
    pattern = "\\.csv$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
) |>
  dplyr::mutate(
    arquivo = basename(caminho)
  )


ler_csv_projeto <- function(nome_arquivo) {

  encontrados <- indice_csv |>
    dplyr::filter(
      arquivo == nome_arquivo
    )

  if (nrow(encontrados) == 0L) {
    stop(
      paste0(
        "Arquivo não encontrado: ",
        nome_arquivo
      )
    )
  }

  if (nrow(encontrados) > 1L) {
    warning(
      paste0(
        "Mais de um arquivo chamado ",
        nome_arquivo,
        ". Será utilizado: ",
        encontrados$caminho[[1]]
      )
    )
  }

  readr::read_csv(
    encontrados$caminho[[1]],
    locale = readr::locale(
      encoding = "UTF-8"
    ),
    show_col_types = FALSE
  ) |>
    janitor::clean_names()
}


# ============================================================
# 3. BASES OBSERVADAS
# ============================================================

faixas_idade <- tibble::tribble(
  ~ordem, ~faixa_etaria,       ~idade_representativa, ~idade_maxima, ~limiar,
  1L,     "Até 2 anos",                    1,                 2,      "Todas as idades",
  2L,     "De 2 a 4 anos",                 3,                 4,      "2 anos ou mais",
  3L,     "De 4 a 6 anos",                 5,                 6,      "4 anos ou mais",
  4L,     "De 6 a 8 anos",                 7,                 8,      "6 anos ou mais",
  5L,     "De 8 a 10 anos",                9,                10,      "8 anos ou mais",
  6L,     "De 10 a 12 anos",              11,                12,      "10 anos ou mais",
  7L,     "De 12 a 14 anos",              13,                14,      "12 anos ou mais",
  8L,     "De 14 a 16 anos",              15,                16,      "14 anos ou mais",
  9L,     "Maior de 16 anos",             17,                18,      "Mais de 16 anos"
)


criancas_para_adocao <- ler_csv_projeto(
  "para_adocao_por_faixa_etaria.csv"
) |>
  dplyr::transmute(
    faixa_etaria = stringr::str_squish(
      faixa_etaria
    ),
    criancas_para_adocao = as.numeric(
      quantidade
    )
  )


criancas_busca_ativa <- ler_csv_projeto(
  "para_busca_ativa_por_faixa_etaria.csv"
) |>
  dplyr::transmute(
    faixa_etaria = stringr::str_squish(
      faixa_etaria
    ),
    busca_ativa = as.numeric(
      quantidade
    )
  )


criancas_em_processo <- ler_csv_projeto(
  "em_processo_por_faixa_etaria.csv"
) |>
  dplyr::transmute(
    faixa_etaria = stringr::str_squish(
      faixa_etaria
    ),
    em_processo = as.numeric(
      quantidade
    )
  )


familias_idade_aceita <- ler_csv_projeto(
  "pretendentes_ativos_por_idade_aceita.csv"
) |>
  dplyr::transmute(
    faixa_etaria = stringr::str_squish(
      idade_aceita
    ),
    familias_aceitam = as.numeric(
      quantidade
    )
  )


base_idade <- faixas_idade |>
  dplyr::left_join(
    criancas_para_adocao,
    by = "faixa_etaria"
  ) |>
  dplyr::left_join(
    criancas_busca_ativa,
    by = "faixa_etaria"
  ) |>
  dplyr::left_join(
    criancas_em_processo,
    by = "faixa_etaria"
  ) |>
  dplyr::left_join(
    familias_idade_aceita,
    by = "faixa_etaria"
  ) |>
  dplyr::mutate(
    dplyr::across(
      c(
        criancas_para_adocao,
        busca_ativa,
        em_processo,
        familias_aceitam
      ),
      ~ tidyr::replace_na(
        as.numeric(.x),
        0
      )
    )
  ) |>
  dplyr::arrange(
    ordem
  )


readr::write_csv(
  base_idade,
  file.path(
    pasta_saida,
    "base_consolidada_por_idade.csv"
  )
)


# Perfil familiar: utilizado somente para calibrar a proporção
# de famílias simuladas com um ou dois cuidadores.

perfil_familiar <- ler_csv_projeto(
  "pretendentes_ativos_perfil_da_familia.csv"
) |>
  dplyr::transmute(
    perfil_da_familia,
    quantidade = as.numeric(
      quantidade
    ),
    dois_cuidadores = dplyr::case_when(
      stringr::str_detect(
        stringr::str_to_lower(
          perfil_da_familia
        ),
        "casal"
      ) ~ 1,
      stringr::str_detect(
        stringr::str_to_lower(
          perfil_da_familia
        ),
        "solo"
      ) ~ 0,
      TRUE ~ NA_real_
    )
  )


proporcao_dois_conhecida <- perfil_familiar |>
  dplyr::filter(
    !is.na(dois_cuidadores)
  ) |>
  dplyr::summarise(
    valor = stats::weighted.mean(
      dois_cuidadores,
      quantidade
    )
  ) |>
  dplyr::pull(
    valor
  )


proporcao_dois_cuidadores <- perfil_familiar |>
  dplyr::mutate(
    probabilidade_dois = dplyr::case_when(
      dois_cuidadores == 1 ~ 1,
      dois_cuidadores == 0 ~ 0,
      TRUE ~ proporcao_dois_conhecida
    )
  ) |>
  dplyr::summarise(
    valor = stats::weighted.mean(
      probabilidade_dois,
      quantidade
    )
  ) |>
  dplyr::pull(
    valor
  )


# ============================================================
# 4. DIAGNÓSTICO DA CONDIÇÃO DE HALL
# ============================================================

# Hipótese:
# "idade aceita" é interpretada como idade máxima admitida.
# Uma família que aceita até uma faixa mais alta também é
# potencialmente compatível com as faixas mais jovens.

resultado_hall <- base_idade |>
  dplyr::arrange(
    dplyr::desc(ordem)
  ) |>
  dplyr::mutate(
    criancas_no_limiar = cumsum(
      criancas_para_adocao
    ),
    familias_compativeis = cumsum(
      familias_aceitam
    )
  ) |>
  dplyr::arrange(
    ordem
  ) |>
  dplyr::mutate(
    razao_cobertura =
      familias_compativeis /
      criancas_no_limiar,

    deficit_hall = pmax(
      criancas_no_limiar -
        familias_compativeis,
      0
    ),

    violacao_hall =
      familias_compativeis <
      criancas_no_limiar
  )


readr::write_csv(
  resultado_hall,
  file.path(
    pasta_saida_geral,
    "resultado_condicao_hall.csv"
  )
)


tabela_hall_artigo <- resultado_hall |>
  dplyr::filter(
    limiar %in% c(
      "Todas as idades",
      "6 anos ou mais",
      "8 anos ou mais",
      "10 anos ou mais",
      "12 anos ou mais",
      "14 anos ou mais",
      "Mais de 16 anos"
    )
  ) |>
  dplyr::select(
    limiar,
    criancas_no_limiar,
    familias_compativeis,
    razao_cobertura,
    deficit_hall,
    violacao_hall
  )


readr::write_csv(
  tabela_hall_artigo,
  file.path(
    pasta_saida_geral,
    "tabela_hall_artigo.csv"
  )
)


base_resultados_idade <- base_idade |>
  dplyr::mutate(
    nao_busca_ativa = pmax(
      criancas_para_adocao -
        busca_ativa,
      0
    ),

    proporcao_busca_ativa =
      busca_ativa /
      criancas_para_adocao,

    proporcao_em_processo =
      em_processo /
      (
        em_processo +
          criancas_para_adocao
      )
  )


readr::write_csv(
  base_resultados_idade,
  file.path(
    pasta_saida_geral,
    "resultados_descritivos_por_idade.csv"
  )
)


grafico_hall <- ggplot2::ggplot(
  resultado_hall,
  ggplot2::aes(
    x = factor(
      limiar,
      levels = faixas_idade$limiar
    ),
    y = razao_cobertura,
    group = 1
  )
) +
  ggplot2::geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.5
  ) +
  ggplot2::scale_y_log10(
    labels = scales::label_number(
      accuracy = 0.01
    )
  ) +
  ggplot2::labs(
    title = "Cobertura potencial por limiar etário",
    subtitle = "Famílias potencialmente compatíveis por criança disponível",
    x = NULL,
    y = "Razão de cobertura — escala logarítmica",
    caption = "Valores abaixo de 1 indicam violação agregada da condição de Hall."
  ) +
  ggplot2::theme_minimal(
    base_size = 12
  ) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 35,
      hjust = 1
    )
  )


ggplot2::ggsave(
  filename = file.path(
    pasta_saida_geral,
    "figura_1_hall.png"
  ),
  plot = grafico_hall,
  width = 10,
  height = 6,
  dpi = 300
)


# ============================================================
# 5. SIMULAÇÃO GERAL DOS MECANISMOS
# ============================================================

criancas_vetor <- as.integer(
  base_idade$criancas_para_adocao
)

familias_vetor <- as.integer(
  base_idade$familias_aceitam
)


parear_prioridade_crianca <- function(
    criancas,
    familias
) {

  n_tipos <- length(
    criancas
  )

  criancas_restantes <- as.integer(
    criancas
  )

  familias_restantes <- as.integer(
    familias
  )

  pareados <- integer(
    n_tipos
  )

  for (i in n_tipos:1L) {

    demanda <- criancas_restantes[[i]]

    if (demanda <= 0L) {
      next
    }

    for (j in i:n_tipos) {

      quantidade <- min(
        demanda,
        familias_restantes[[j]]
      )

      pareados[[i]] <-
        pareados[[i]] +
        quantidade

      demanda <-
        demanda -
        quantidade

      familias_restantes[[j]] <-
        familias_restantes[[j]] -
        quantidade

      if (demanda <= 0L) {
        break
      }
    }
  }

  tibble::tibble(
    ordem = seq_len(
      n_tipos
    ),
    pareados = pareados
  )
}


parear_adulto_flexivel <- function(
    criancas,
    familias
) {

  n_tipos <- length(
    criancas
  )

  criancas_restantes <- as.integer(
    criancas
  )

  pareados <- integer(
    n_tipos
  )

  for (j in n_tipos:1L) {

    oferta <- familias[[j]]

    if (oferta <= 0L) {
      next
    }

    for (i in seq_len(j)) {

      quantidade <- min(
        oferta,
        criancas_restantes[[i]]
      )

      pareados[[i]] <-
        pareados[[i]] +
        quantidade

      oferta <-
        oferta -
        quantidade

      criancas_restantes[[i]] <-
        criancas_restantes[[i]] -
        quantidade

      if (oferta <= 0L) {
        break
      }
    }
  }

  tibble::tibble(
    ordem = seq_len(
      n_tipos
    ),
    pareados = pareados
  )
}


parear_fila_aleatoria <- function(
    criancas,
    familias
) {

  n_tipos <- length(
    criancas
  )

  fila_familias <- sample(
    rep(
      seq_len(
        n_tipos
      ),
      times = familias
    )
  )

  criancas_restantes <- as.integer(
    criancas
  )

  pareados <- integer(
    n_tipos
  )

  for (tipo_familia in fila_familias) {

    disponiveis <- which(
      criancas_restantes[
        seq_len(
          tipo_familia
        )
      ] > 0L
    )

    if (length(disponiveis) == 0L) {
      next
    }

    # Benchmark estilizado orientado pelas famílias:
    # escolhe a criança mais jovem ainda disponível.
    tipo_crianca <- disponiveis[[1]]

    criancas_restantes[[tipo_crianca]] <-
      criancas_restantes[[tipo_crianca]] -
      1L

    pareados[[tipo_crianca]] <-
      pareados[[tipo_crianca]] +
      1L
  }

  tibble::tibble(
    ordem = seq_len(
      n_tipos
    ),
    pareados = pareados
  )
}


resultado_prioridade_crianca <-
  parear_prioridade_crianca(
    criancas_vetor,
    familias_vetor
  )


resultado_adulto_flexivel <-
  parear_adulto_flexivel(
    criancas_vetor,
    familias_vetor
  )


numero_simulacoes_gerais <- 200L

set.seed(
  20260730
)

resultados_aleatorios <- purrr::map_dfr(
  seq_len(
    numero_simulacoes_gerais
  ),
  function(simulacao) {

    parear_fila_aleatoria(
      criancas_vetor,
      familias_vetor
    ) |>
      dplyr::mutate(
        simulacao = simulacao
      )
  }
)


resultado_aleatorio_faixa <- resultados_aleatorios |>
  # Preserva os valores individuais das simulações.
  dplyr::rename(
    pareados_simulacao = pareados
  ) |>
  dplyr::group_by(
    ordem
  ) |>
  dplyr::summarise(
    pareados = mean(
      pareados_simulacao
    ),
    
    percentil_05 = stats::quantile(
      pareados_simulacao,
      probs = 0.05,
      names = FALSE
    ),
    
    percentil_95 = stats::quantile(
      pareados_simulacao,
      probs = 0.95,
      names = FALSE
    ),
    
    .groups = "drop"
  ) |>
  dplyr::mutate(
    mecanismo =
      "Fila aleatória orientada pelas famílias"
  )

resultado_simulacao_faixa <- dplyr::bind_rows(

  resultado_prioridade_crianca |>
    dplyr::mutate(
      mecanismo =
        "Prioridade da criança / máximo",
      percentil_05 = pareados,
      percentil_95 = pareados
    ),

  resultado_adulto_flexivel |>
    dplyr::mutate(
      mecanismo =
        "Famílias flexíveis escolhem primeiro",
      percentil_05 = pareados,
      percentil_95 = pareados
    ),

  resultado_aleatorio_faixa

) |>
  dplyr::left_join(
    faixas_idade |>
      dplyr::select(
        ordem,
        faixa_etaria
      ),
    by = "ordem"
  ) |>
  dplyr::left_join(
    base_idade |>
      dplyr::select(
        ordem,
        criancas_para_adocao
      ),
    by = "ordem"
  ) |>
  dplyr::mutate(
    taxa_pareamento =
      pareados /
      criancas_para_adocao,

    faixa_etaria = factor(
      faixa_etaria,
      levels = faixas_idade$faixa_etaria
    )
  )


readr::write_csv(
  resultado_simulacao_faixa,
  file.path(
    pasta_saida_geral,
    "simulacao_mecanismos_por_idade.csv"
  )
)


totais_aleatorios <- resultados_aleatorios |>
  dplyr::group_by(
    simulacao
  ) |>
  dplyr::summarise(
    total_pareado = sum(
      pareados
    ),
    .groups = "drop"
  )


resultado_simulacao_total <- dplyr::bind_rows(

  tibble::tibble(
    mecanismo =
      "Prioridade da criança / máximo",
    pareamentos_esperados =
      sum(
        resultado_prioridade_crianca$pareados
      ),
    percentil_05 =
      sum(
        resultado_prioridade_crianca$pareados
      ),
    percentil_95 =
      sum(
        resultado_prioridade_crianca$pareados
      )
  ),

  tibble::tibble(
    mecanismo =
      "Famílias flexíveis escolhem primeiro",
    pareamentos_esperados =
      sum(
        resultado_adulto_flexivel$pareados
      ),
    percentil_05 =
      sum(
        resultado_adulto_flexivel$pareados
      ),
    percentil_95 =
      sum(
        resultado_adulto_flexivel$pareados
      )
  ),

  tibble::tibble(
    mecanismo =
      "Fila aleatória orientada pelas famílias",
    pareamentos_esperados =
      mean(
        totais_aleatorios$total_pareado
      ),
    percentil_05 =
      stats::quantile(
        totais_aleatorios$total_pareado,
        0.05
      ),
    percentil_95 =
      stats::quantile(
        totais_aleatorios$total_pareado,
        0.95
      )
  )

) |>
  dplyr::mutate(
    total_criancas =
      sum(
        criancas_vetor
      ),
    taxa_pareamento =
      pareamentos_esperados /
      total_criancas
  )


readr::write_csv(
  resultado_simulacao_total,
  file.path(
    pasta_saida_geral,
    "simulacao_mecanismos_total.csv"
  )
)


grafico_mecanismos <- ggplot2::ggplot(
  resultado_simulacao_faixa,
  ggplot2::aes(
    x = faixa_etaria,
    y = taxa_pareamento,
    group = mecanismo,
    linetype = mecanismo,
    shape = mecanismo
  )
) +
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.4
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(
      accuracy = 1
    ),
    limits = c(
      0,
      1
    )
  ) +
  ggplot2::labs(
    title = "Pareamentos simulados por mecanismo",
    subtitle = "Compatibilidade reduzida à idade máxima aceita",
    x = NULL,
    y = "Proporção das crianças pareadas",
    linetype = NULL,
    shape = NULL,
    caption = "A fila orientada pelos adultos é um benchmark estilizado, não uma reprodução literal do SNA."
  ) +
  ggplot2::theme_minimal(
    base_size = 12
  ) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 35,
      hjust = 1
    ),
    legend.position = "bottom"
  )


ggplot2::ggsave(
  filename = file.path(
    pasta_saida_geral,
    "figura_2_mecanismos_por_idade.png"
  ),
  plot = grafico_mecanismos,
  width = 11,
  height = 6,
  dpi = 300
)


# ------------------------------------------------------------
# 5.1 Ampliação contrafactual das compatibilidades
# ------------------------------------------------------------

ampliar_compatibilidade_um_nivel <- function(
    familias,
    proporcao
) {

  n_tipos <- length(
    familias
  )

  familias_novas <- as.integer(
    familias
  )

  quantidade_movida <- round(
    familias[
      seq_len(
        n_tipos - 1L
      )
    ] *
      proporcao
  )

  familias_novas[
    seq_len(
      n_tipos - 1L
    )
  ] <-
    familias_novas[
      seq_len(
        n_tipos - 1L
      )
    ] -
    quantidade_movida

  familias_novas[
    2:n_tipos
  ] <-
    familias_novas[
      2:n_tipos
    ] +
    quantidade_movida

  familias_novas
}


cenarios_ampliacao <- tibble::tibble(
  proporcao_familias_ampliadas =
    seq(
      0,
      0.30,
      by = 0.05
    )
) |>
  dplyr::mutate(
    pareamentos_maximos = purrr::map_int(
      proporcao_familias_ampliadas,
      function(proporcao) {

        familias_novas <-
          ampliar_compatibilidade_um_nivel(
            familias_vetor,
            proporcao
          )

        sum(
          parear_prioridade_crianca(
            criancas_vetor,
            familias_novas
          )$pareados
        )
      }
    ),

    ganho_pareamentos =
      pareamentos_maximos -
      dplyr::first(
        pareamentos_maximos
      ),

    taxa_pareamento =
      pareamentos_maximos /
      sum(
        criancas_vetor
      )
  )


readr::write_csv(
  cenarios_ampliacao,
  file.path(
    pasta_saida_geral,
    "cenarios_ampliacao_compatibilidade.csv"
  )
)


# ============================================================
# 6. SIMULAÇÃO ECR CORRIGIDA
# ============================================================

# ------------------------------------------------------------
# 6.1 Configuração principal
# ------------------------------------------------------------

configuracao_ecr <- list(

  escala_populacional = 0.01,

  numero_repeticoes = 100L,

  candidatos_avaliados_por_crianca = 20L,

  limite_inferior_ecr = 1,

  limite_superior_ecr = 7,

  correlacao_dimensoes = 0.20,

  correlacao_parceiros = 0.35,

  proporcao_dois_cuidadores =
    proporcao_dois_cuidadores,

  custo_unitario_suporte = 0.30,

  # Capacidade central: suporte para, no máximo, metade das
  # crianças simuladas. O orçamento é custo × capacidade.
  fracao_capacidade_suporte = 0.50,

  seed_base = 20260730L
)


# ------------------------------------------------------------
# 6.2 Cenários ECR calibrados pela média brasileira agregada
# ------------------------------------------------------------

media_ansiedade_br <- 3.99
dp_ansiedade_br <- 1.37

media_evitacao_br <- 2.20
dp_evitacao_br <- 1.09


cenarios_ecr <- tibble::tribble(
  ~id_cenario, ~cenario_ecr,                  ~media_ansiedade,                         ~media_evitacao,
  1L,          "Brasil: menor insegurança",   media_ansiedade_br - 0.5 * dp_ansiedade_br, media_evitacao_br - 0.5 * dp_evitacao_br,
  2L,          "Brasil: média observada",     media_ansiedade_br,                         media_evitacao_br,
  3L,          "Brasil: maior insegurança",   media_ansiedade_br + 0.5 * dp_ansiedade_br, media_evitacao_br + 0.5 * dp_evitacao_br
)


# ------------------------------------------------------------
# 6.3 Âncoras empíricas para o risco de ruptura
# ------------------------------------------------------------

# Harkins (2014), regressão logística com:
#   desfecho 0 = adoção malsucedida; 1 = adoção bem-sucedida.
#
# Coeficientes publicados para o sucesso:
#   ansiedade ECR-R total: B = -0.040; SE = 0.018;
#   evitação ECR-R total:  B = -0.030; SE = 0.021.
#
# Para modelar ruptura, os sinais são invertidos. Como a
# simulação utiliza escores padronizados, cada coeficiente é
# multiplicado pelo desvio-padrão observado na dissertação.
#
# A taxa 21/113 é utilizada apenas para ancorar o risco de uma
# família de referência: ECR na média brasileira, criança com
# necessidade regulatória igual a 0.5 e ausência de suporte.

taxa_ruptura_harkins <- 21 / 113

b_sucesso_ansiedade_total <- -0.040
se_sucesso_ansiedade_total <- 0.018
dp_ansiedade_harkins_total <- 24.81

b_sucesso_evitacao_total <- -0.030
se_sucesso_evitacao_total <- 0.021
dp_evitacao_harkins_total <- 21.56

beta_ruptura_ansiedade_z <-
  -b_sucesso_ansiedade_total *
  dp_ansiedade_harkins_total

beta_ruptura_evitacao_z <-
  -b_sucesso_evitacao_total *
  dp_evitacao_harkins_total

beta_ruptura_ansiedade_z_inferior <-
  pmax(
    0,
    -(
      b_sucesso_ansiedade_total +
      1.96 *
      se_sucesso_ansiedade_total
    ) *
    dp_ansiedade_harkins_total
  )

beta_ruptura_ansiedade_z_superior <-
  -(
    b_sucesso_ansiedade_total -
    1.96 *
    se_sucesso_ansiedade_total
  ) *
  dp_ansiedade_harkins_total

# A evitação não foi estatisticamente significativa. O cenário
# conservador utiliza efeito nulo; o central preserva a estimativa
# pontual e o elevado utiliza o limite superior aproximado de 95%.

beta_ruptura_evitacao_z_superior <-
  -(
    b_sucesso_evitacao_total -
    1.96 *
    se_sucesso_evitacao_total
  ) *
  dp_evitacao_harkins_total

ancoras_empiricas_harkins <- tibble::tibble(
  parametro = c(
    "Taxa amostral de adoção malsucedida",
    "Efeito de 1 DP de ansiedade sobre log-odds de ruptura",
    "Efeito de 1 DP de evitação sobre log-odds de ruptura",
    "Limite inferior aproximado: ansiedade",
    "Limite superior aproximado: ansiedade",
    "Limite superior aproximado: evitação"
  ),
  valor = c(
    taxa_ruptura_harkins,
    beta_ruptura_ansiedade_z,
    beta_ruptura_evitacao_z,
    beta_ruptura_ansiedade_z_inferior,
    beta_ruptura_ansiedade_z_superior,
    beta_ruptura_evitacao_z_superior
  ),
  natureza = c(
    "prevalência na amostra de Harkins",
    "estimativa transportada e padronizada",
    "estimativa transportada e padronizada; p = 0.147",
    "aproximação pelo IC de 95%",
    "aproximação pelo IC de 95%",
    "aproximação pelo IC de 95%"
  )
)

readr::write_csv(
  ancoras_empiricas_harkins,
  file.path(
    pasta_saida_ecr,
    "ancoras_empiricas_harkins.csv"
  )
)


# ------------------------------------------------------------
# 6.4 Componente relacional estrutural
# ------------------------------------------------------------

# A dissertação estima o efeito do ECR-R sobre o resultado da
# adoção, mas não uma equação para a formação de vínculo seguro
# com cada cuidador. Para preservar a rede de apego, a equação
# relacional anterior é reparametrizada em escores padronizados e
# centrados, sem alterar seus valores na calibração central.
#
# A probabilidade de ao menos uma relação segura e a probabilidade
# de relações seguras com ambos os cuidadores entram na função de
# valor do contrato. Elas não entram novamente na equação de
# ruptura, evitando contar duas vezes a mesma associação do ECR.

coeficientes_centrais <- list(

  seguro_intercepto = 0.3727,

  seguro_ansiedade_z = -0.6439,

  seguro_evitacao_z = -0.4469,

  seguro_necessidade_centrada = -2.1262,

  seguro_interacao_ansiedade_z = -0.2466,

  seguro_interacao_evitacao_z = -0.1526,

  seguro_suporte = 0.95,

  ruptura_intercepto =
    stats::qlogis(
      taxa_ruptura_harkins
    ),

  ruptura_ansiedade_z =
    beta_ruptura_ansiedade_z,

  ruptura_evitacao_z =
    beta_ruptura_evitacao_z,

  # Parâmetros ainda estruturais: a dissertação não permite
  # estimar separadamente necessidade da criança e suporte.
  ruptura_necessidade_centrada = 1.10,

  ruptura_suporte = -0.70,

  peso_ao_menos_um_seguro = 1.00,

  peso_duas_relacoes_seguras = 0.50,

  peso_ruptura = 2.00,

  peso_custo_suporte = 1.00
)


gerar_coeficientes <- function(
    multiplicador_ecr = 1,
    multiplicador_rede = 1,
    multiplicador_suporte = 1,
    beta_ansiedade_ruptura =
      coeficientes_centrais$
        ruptura_ansiedade_z,
    beta_evitacao_ruptura =
      coeficientes_centrais$
        ruptura_evitacao_z
) {

  coeficientes <- coeficientes_centrais

  coeficientes$ruptura_ansiedade_z <-
    beta_ansiedade_ruptura *
    multiplicador_ecr

  coeficientes$ruptura_evitacao_z <-
    beta_evitacao_ruptura *
    multiplicador_ecr

  nomes_rede <- c(
    "seguro_ansiedade_z",
    "seguro_evitacao_z",
    "seguro_necessidade_centrada",
    "seguro_interacao_ansiedade_z",
    "seguro_interacao_evitacao_z"
  )

  nomes_suporte <- c(
    "seguro_suporte",
    "ruptura_suporte"
  )

  coeficientes[
    nomes_rede
  ] <- lapply(
    coeficientes[
      nomes_rede
    ],
    function(valor) {
      valor *
        multiplicador_rede
    }
  )

  coeficientes[
    nomes_suporte
  ] <- lapply(
    coeficientes[
      nomes_suporte
    ],
    function(valor) {
      valor *
        multiplicador_suporte
    }
  )

  coeficientes
}


calibracoes_estruturais <- tibble::tribble(
  ~id_calibracao, ~calibracao,  ~multiplicador_ecr, ~multiplicador_rede, ~multiplicador_suporte,
  1L,             "Conservadora",              1.00,                 0.75,                    0.50,
  2L,             "Central",                   1.00,                 1.00,                    1.00,
  3L,             "Elevada",                   1.00,                 1.25,                    1.50
)


calibracoes_ecr_empiricas <- tibble::tribble(
  ~id_ecr, ~calibracao_ecr, ~beta_ansiedade_ruptura,                 ~beta_evitacao_ruptura,
  1L,      "Conservadora",  beta_ruptura_ansiedade_z_inferior,       0,
  2L,      "Central",       beta_ruptura_ansiedade_z,                beta_ruptura_evitacao_z,
  3L,      "Elevada",       beta_ruptura_ansiedade_z_superior,       beta_ruptura_evitacao_z_superior
)


# ============================================================
# 7. FUNÇÕES DE SIMULAÇÃO ECR
# ============================================================

limitar_valor <- function(
    x,
    inferior,
    superior
) {
  pmin(
    pmax(
      x,
      inferior
    ),
    superior
  )
}


# Sorteio multinomial preserva o total escalado sem obrigar
# artificialmente uma observação em todas as faixas.

amostrar_contagens <- function(
    contagens,
    escala
) {

  total_simulado <- max(
    1L,
    as.integer(
      round(
        sum(contagens) *
          escala
      )
    )
  )

  as.integer(
    stats::rmultinom(
      n = 1L,
      size = total_simulado,
      prob = contagens
    )[, 1]
  )
}


simular_criancas_ecr <- function(
    base,
    configuracao
) {

  contagens <- amostrar_contagens(
    base$criancas_para_adocao,
    configuracao$escala_populacional
  )

  criancas <- base |>
    dplyr::transmute(
      ordem_idade = ordem,
      faixa_etaria,
      idade = idade_representativa,
      quantidade = contagens
    ) |>
    tidyr::uncount(
      weights = quantidade
    ) |>
    dplyr::mutate(
      id_crianca = dplyr::row_number(),

      necessidade_latente =
        -0.90 +
        0.10 * idade +
        stats::rnorm(
          dplyr::n(),
          mean = 0,
          sd = 0.85
        ),

      necessidade_regulatoria =
        stats::plogis(
          necessidade_latente
        ),

      prioridade_crianca =
        0.60 *
        necessidade_regulatoria +
        0.40 *
        scales::rescale(
          idade,
          to = c(
            0,
            1
          )
        )
    )

  criancas[["necessidade_latente"]] <- NULL

  criancas
}


simular_familias_ecr <- function(
    base,
    media_ansiedade,
    media_evitacao,
    configuracao
) {

  contagens <- amostrar_contagens(
    base$familias_aceitam,
    configuracao$escala_populacional
  )

  familias <- base |>
    dplyr::transmute(
      ordem_idade_maxima = ordem,
      faixa_idade_maxima = faixa_etaria,
      idade_maxima_aceita = idade_maxima,
      quantidade = contagens
    ) |>
    tidyr::uncount(
      weights = quantidade
    ) |>
    dplyr::mutate(
      id_familia = dplyr::row_number(),

      numero_cuidadores =
        1L +
        stats::rbinom(
          dplyr::n(),
          size = 1L,
          prob =
            configuracao$
              proporcao_dois_cuidadores
        )
    )

  n_familias <- nrow(
    familias
  )

  sigma_dimensoes <- matrix(
    c(
      1,
      configuracao$correlacao_dimensoes,
      configuracao$correlacao_dimensoes,
      1
    ),
    nrow = 2L,
    byrow = TRUE
  )

  fator_familiar <- MASS::mvrnorm(
    n = n_familias,
    mu = c(
      0,
      0
    ),
    Sigma = sigma_dimensoes
  )

  erro_cuidador_1 <- MASS::mvrnorm(
    n = n_familias,
    mu = c(
      0,
      0
    ),
    Sigma = sigma_dimensoes
  )

  erro_cuidador_2 <- MASS::mvrnorm(
    n = n_familias,
    mu = c(
      0,
      0
    ),
    Sigma = sigma_dimensoes
  )

  componente_1 <-
    sqrt(
      configuracao$correlacao_parceiros
    ) *
    fator_familiar +
    sqrt(
      1 -
        configuracao$correlacao_parceiros
    ) *
    erro_cuidador_1

  componente_2 <-
    sqrt(
      configuracao$correlacao_parceiros
    ) *
    fator_familiar +
    sqrt(
      1 -
        configuracao$correlacao_parceiros
    ) *
    erro_cuidador_2

  ansiedade_1 <- limitar_valor(
    media_ansiedade +
      dp_ansiedade_br *
      componente_1[, 1],
    configuracao$limite_inferior_ecr,
    configuracao$limite_superior_ecr
  )

  evitacao_1 <- limitar_valor(
    media_evitacao +
      dp_evitacao_br *
      componente_1[, 2],
    configuracao$limite_inferior_ecr,
    configuracao$limite_superior_ecr
  )

  ansiedade_2 <- limitar_valor(
    media_ansiedade +
      dp_ansiedade_br *
      componente_2[, 1],
    configuracao$limite_inferior_ecr,
    configuracao$limite_superior_ecr
  )

  evitacao_2 <- limitar_valor(
    media_evitacao +
      dp_evitacao_br *
      componente_2[, 2],
    configuracao$limite_inferior_ecr,
    configuracao$limite_superior_ecr
  )

  familias |>
    dplyr::mutate(
      ansiedade_1 = ansiedade_1,
      evitacao_1 = evitacao_1,

      ansiedade_2 = dplyr::if_else(
        numero_cuidadores == 2L,
        ansiedade_2,
        NA_real_
      ),

      evitacao_2 = dplyr::if_else(
        numero_cuidadores == 2L,
        evitacao_2,
        NA_real_
      ),

      ansiedade_media = rowMeans(
        cbind(
          ansiedade_1,
          ansiedade_2
        ),
        na.rm = TRUE
      ),

      evitacao_media = rowMeans(
        cbind(
          evitacao_1,
          evitacao_2
        ),
        na.rm = TRUE
      ),

      ansiedade_z_1 =
        (
          ansiedade_1 -
          media_ansiedade_br
        ) /
        dp_ansiedade_br,

      evitacao_z_1 =
        (
          evitacao_1 -
          media_evitacao_br
        ) /
        dp_evitacao_br,

      ansiedade_z_2 = dplyr::if_else(
        numero_cuidadores == 2L,
        (
          ansiedade_2 -
          media_ansiedade_br
        ) /
        dp_ansiedade_br,
        NA_real_
      ),

      evitacao_z_2 = dplyr::if_else(
        numero_cuidadores == 2L,
        (
          evitacao_2 -
          media_evitacao_br
        ) /
        dp_evitacao_br,
        NA_real_
      ),

      ansiedade_z_media = rowMeans(
        cbind(
          ansiedade_z_1,
          ansiedade_z_2
        ),
        na.rm = TRUE
      ),

      evitacao_z_media = rowMeans(
        cbind(
          evitacao_z_1,
          evitacao_z_2
        ),
        na.rm = TRUE
      )
    )
}


# Avaliação vetorizada de todas as famílias candidatas para
# uma mesma criança.

avaliar_contratos_vetor <- function(
    crianca,
    familias_candidatas,
    suporte,
    coeficientes,
    custo_unitario_suporte
) {

  necessidade <-
    crianca$
      necessidade_regulatoria[[1]]

  necessidade_centrada <-
    necessidade -
    0.50

  eta_segura_1 <-
    coeficientes$seguro_intercepto +
    coeficientes$seguro_ansiedade_z *
    familias_candidatas$ansiedade_z_1 +
    coeficientes$seguro_evitacao_z *
    familias_candidatas$evitacao_z_1 +
    coeficientes$seguro_necessidade_centrada *
    necessidade_centrada +
    coeficientes$seguro_interacao_ansiedade_z *
    familias_candidatas$ansiedade_z_1 *
    necessidade_centrada +
    coeficientes$seguro_interacao_evitacao_z *
    familias_candidatas$evitacao_z_1 *
    necessidade_centrada +
    coeficientes$seguro_suporte *
    suporte

  prob_segura_1 <- stats::plogis(
    eta_segura_1
  )

  eta_segura_2 <-
    coeficientes$seguro_intercepto +
    coeficientes$seguro_ansiedade_z *
    familias_candidatas$ansiedade_z_2 +
    coeficientes$seguro_evitacao_z *
    familias_candidatas$evitacao_z_2 +
    coeficientes$seguro_necessidade_centrada *
    necessidade_centrada +
    coeficientes$seguro_interacao_ansiedade_z *
    familias_candidatas$ansiedade_z_2 *
    necessidade_centrada +
    coeficientes$seguro_interacao_evitacao_z *
    familias_candidatas$evitacao_z_2 *
    necessidade_centrada +
    coeficientes$seguro_suporte *
    suporte

  prob_segura_2 <- stats::plogis(
    eta_segura_2
  )

  prob_ao_menos_uma_segura <- dplyr::if_else(
    familias_candidatas$numero_cuidadores == 2L,
    1 -
      (
        1 -
          prob_segura_1
      ) *
      (
        1 -
          prob_segura_2
      ),
    prob_segura_1
  )

  prob_duas_seguras <- dplyr::if_else(
    familias_candidatas$numero_cuidadores == 2L,
    prob_segura_1 *
      prob_segura_2,
    0
  )

  # Risco empiricamente ancorado no ECR-R:
  #   - coeficientes de ansiedade e evitação transportados de
  #     Harkins (2014) e expressos por desvio-padrão;
  #   - necessidade regulatória e suporte permanecem estruturais;
  #   - as probabilidades de relação segura não são incluídas
  #     novamente no risco para evitar dupla contagem do ECR.

  eta_ruptura <-
    coeficientes$ruptura_intercepto +
    coeficientes$ruptura_ansiedade_z *
    familias_candidatas$ansiedade_z_media +
    coeficientes$ruptura_evitacao_z *
    familias_candidatas$evitacao_z_media +
    coeficientes$ruptura_necessidade_centrada *
    necessidade_centrada +
    coeficientes$ruptura_suporte *
    suporte

  prob_ruptura <- stats::plogis(
    eta_ruptura
  )

  valor_social <-
    coeficientes$peso_ao_menos_um_seguro *
    prob_ao_menos_uma_segura +
    coeficientes$peso_duas_relacoes_seguras *
    prob_duas_seguras -
    coeficientes$peso_ruptura *
    prob_ruptura -
    coeficientes$peso_custo_suporte *
    custo_unitario_suporte *
    suporte

  tibble::tibble(
    id_crianca =
      crianca$id_crianca[[1]],

    id_familia =
      familias_candidatas$id_familia,

    suporte =
      as.integer(
        suporte
      ),

    prob_segura_cuidador_1 =
      prob_segura_1,

    prob_segura_cuidador_2 =
      prob_segura_2,

    prob_ao_menos_uma_segura =
      prob_ao_menos_uma_segura,

    prob_duas_seguras =
      prob_duas_seguras,

    prob_ruptura =
      prob_ruptura,

    valor_social =
      valor_social
  )
}

# Chave determinística de pseudoaleatoriedade por par.
# Evita que diferenças entre políticas sejam produzidas apenas
# por sorteios distintos de conjuntos candidatos.

chave_par <- function(
    id_crianca,
    id_familia,
    constante_1,
    constante_2
) {
  abs(
    sin(
      id_crianca *
        constante_1 +
        id_familia *
        constante_2
    )
  )
}


parear_politica_ecr <- function(
    criancas,
    familias,
    politica = c(
      "aleatorio",
      "menor_ecr",
      "relacional",
      "relacional_com_suporte"
    ),
    numero_candidatos,
    coeficientes,
    configuracao
) {

  politica <- match.arg(
    politica
  )

  familias_disponiveis <- familias

  fila_criancas <- criancas |>
    dplyr::arrange(
      dplyr::desc(
        idade
      ),
      dplyr::desc(
        necessidade_regulatoria
      ),
      id_crianca
    )

  capacidade_maxima_suporte <- floor(
    nrow(
      criancas
    ) *
      configuracao$
        fracao_capacidade_suporte
  )

  orcamento_inicial <-
    capacidade_maxima_suporte *
    configuracao$
      custo_unitario_suporte

  orcamento_restante <- if (
    politica ==
      "relacional_com_suporte"
  ) {
    orcamento_inicial
  } else {
    0
  }

  resultados <- vector(
    mode = "list",
    length = nrow(
      fila_criancas
    )
  )

  for (
    posicao in seq_len(
      nrow(
        fila_criancas
      )
    )
  ) {

    crianca <- fila_criancas[
      posicao,
    ]

    admissiveis <- familias_disponiveis |>
      dplyr::filter(
        idade_maxima_aceita >=
          crianca$idade[[1]]
      )

    if (nrow(admissiveis) == 0L) {
      next
    }

    admissiveis <- admissiveis |>
      dplyr::mutate(
        chave_candidatura = chave_par(
          crianca$id_crianca[[1]],
          id_familia,
          67.345,
          93.989
        )
      ) |>
      dplyr::slice_min(
        order_by = chave_candidatura,
        n = min(
          numero_candidatos,
          nrow(admissiveis)
        ),
        with_ties = FALSE
      )

    if (
      politica ==
        "aleatorio"
    ) {

      familia_escolhida <- admissiveis |>
        dplyr::mutate(
          chave_escolha = chave_par(
            crianca$id_crianca[[1]],
            id_familia,
            78.233,
            12.9898
          )
        ) |>
        dplyr::slice_min(
          order_by = chave_escolha,
          n = 1L,
          with_ties = FALSE
        )

      contrato_escolhido <-
        avaliar_contratos_vetor(
          crianca = crianca,
          familias_candidatas = familia_escolhida,
          suporte = 0L,
          coeficientes = coeficientes,
          custo_unitario_suporte =
            configuracao$
              custo_unitario_suporte
        )

    } else if (
      politica ==
        "menor_ecr"
    ) {

      familia_escolhida <- admissiveis |>
        dplyr::mutate(
          risco_ecr =
            coeficientes$ruptura_ansiedade_z *
            ansiedade_z_media +
            coeficientes$ruptura_evitacao_z *
            evitacao_z_media
        ) |>
        dplyr::slice_min(
          order_by = risco_ecr,
          n = 1L,
          with_ties = FALSE
        )

      contrato_escolhido <-
        avaliar_contratos_vetor(
          crianca = crianca,
          familias_candidatas = familia_escolhida,
          suporte = 0L,
          coeficientes = coeficientes,
          custo_unitario_suporte =
            configuracao$
              custo_unitario_suporte
        )

    } else {

      contratos_sem_suporte <-
        avaliar_contratos_vetor(
          crianca = crianca,
          familias_candidatas = admissiveis,
          suporte = 0L,
          coeficientes = coeficientes,
          custo_unitario_suporte =
            configuracao$
              custo_unitario_suporte
        )

      contratos_possiveis <-
        contratos_sem_suporte

      pode_oferecer_suporte <-
        politica ==
        "relacional_com_suporte" &&
        orcamento_restante +
        1e-12 >=
        configuracao$
          custo_unitario_suporte

      if (
        pode_oferecer_suporte
      ) {

        contratos_com_suporte <-
          avaliar_contratos_vetor(
            crianca = crianca,
            familias_candidatas = admissiveis,
            suporte = 1L,
            coeficientes = coeficientes,
            custo_unitario_suporte =
              configuracao$
                custo_unitario_suporte
          )

        contratos_possiveis <-
          dplyr::bind_rows(
            contratos_sem_suporte,
            contratos_com_suporte
          )
      }

      contrato_escolhido <-
        contratos_possiveis |>
        dplyr::slice_max(
          order_by = valor_social,
          n = 1L,
          with_ties = FALSE
        )

      familia_escolhida <- admissiveis |>
        dplyr::filter(
          id_familia ==
            contrato_escolhido$
              id_familia[[1]]
        )

      if (
        contrato_escolhido$
          suporte[[1]] == 1L
      ) {

        orcamento_restante <-
          orcamento_restante -
          configuracao$
            custo_unitario_suporte
      }
    }

    resultados[[posicao]] <-
      contrato_escolhido |>
      dplyr::mutate(
        politica = politica,

        idade_crianca =
          crianca$idade[[1]],

        faixa_etaria =
          crianca$faixa_etaria[[1]],

        necessidade_regulatoria =
          crianca$
            necessidade_regulatoria[[1]],

        numero_cuidadores =
          familia_escolhida$
            numero_cuidadores[[1]],

        ansiedade_media =
          familia_escolhida$
            ansiedade_media[[1]],

        evitacao_media =
          familia_escolhida$
            evitacao_media[[1]],

        ansiedade_z_media =
          familia_escolhida$
            ansiedade_z_media[[1]],

        evitacao_z_media =
          familia_escolhida$
            evitacao_z_media[[1]]
      )

    familias_disponiveis <-
      familias_disponiveis |>
      dplyr::filter(
        id_familia !=
          familia_escolhida$
            id_familia[[1]]
      )
  }

  contratos <- dplyr::bind_rows(
    resultados
  )

  attr(
    contratos,
    "orcamento_inicial"
  ) <- orcamento_inicial

  attr(
    contratos,
    "orcamento_restante"
  ) <- orcamento_restante

  contratos
}


resumir_politica <- function(
    contratos,
    repeticao,
    cenario,
    calibracao,
    fracao_capacidade_suporte,
    total_criancas
) {

  if (nrow(contratos) == 0L) {

    return(
      tibble::tibble(
        repeticao = repeticao,
        cenario_ecr =
          cenario$cenario_ecr[[1]],
        calibracao =
          calibracao,
        fracao_capacidade_suporte =
          fracao_capacidade_suporte,
        politica = NA_character_,
        total_criancas =
          total_criancas,
        total_pareado = 0L,
        taxa_pareamento = 0,
        media_prob_ruptura =
          NA_real_,
        rupturas_esperadas = 0,
        colocacoes_estaveis_esperadas = 0,
        media_prob_uma_segura =
          NA_real_,
        media_prob_duas_seguras =
          NA_real_,
        proporcao_com_suporte = 0,
        custo_total_suporte = 0,
        pareadas_10_mais = 0L,
        pareadas_14_mais = 0L
      )
    )
  }

  tibble::tibble(
    repeticao = repeticao,

    cenario_ecr =
      cenario$cenario_ecr[[1]],

    calibracao =
      calibracao,

    fracao_capacidade_suporte =
      fracao_capacidade_suporte,

    politica =
      contratos$politica[[1]],

    total_criancas =
      total_criancas,

    total_pareado =
      nrow(contratos),

    taxa_pareamento =
      nrow(contratos) /
      total_criancas,

    media_prob_ruptura =
      mean(
        contratos$prob_ruptura,
        na.rm = TRUE
      ),

    rupturas_esperadas =
      sum(
        contratos$prob_ruptura,
        na.rm = TRUE
      ),

    colocacoes_estaveis_esperadas =
      sum(
        1 -
          contratos$prob_ruptura,
        na.rm = TRUE
      ),

    media_prob_uma_segura =
      mean(
        contratos$
          prob_ao_menos_uma_segura,
        na.rm = TRUE
      ),

    media_prob_duas_seguras =
      mean(
        contratos$
          prob_duas_seguras,
        na.rm = TRUE
      ),

    proporcao_com_suporte =
      mean(
        contratos$suporte,
        na.rm = TRUE
      ),

    custo_total_suporte =
      sum(
        contratos$suporte,
        na.rm = TRUE
      ) *
      configuracao_ecr$
        custo_unitario_suporte,

    pareadas_10_mais =
      sum(
        contratos$idade_crianca >= 10,
        na.rm = TRUE
      ),

    pareadas_14_mais =
      sum(
        contratos$idade_crianca >= 14,
        na.rm = TRUE
      )
  )
}


# ------------------------------------------------------------
# Compartilhamento da população entre políticas e cenários.
#
# Para uma mesma repetição, a semente não depende do cenário.
# Assim, os três cenários reutilizam exatamente:
#   - as mesmas contagens de crianças por faixa etária;
#   - as mesmas necessidades regulatórias individuais;
#   - as mesmas contagens de famílias por idade máxima aceita;
#   - os mesmos números de cuidadores;
#   - os mesmos componentes aleatórios padronizados da ECR.
#
# Entre cenários, mudam somente as médias de ansiedade e evitação.
# Dentro de cada cenário, as quatro políticas continuam aplicadas
# à mesma população simulada.
# ------------------------------------------------------------

rodar_repeticao_compartilhada <- function(
    repeticao,
    cenario,
    calibracao = "Central",
    multiplicador_ecr = 1,
    multiplicador_rede = 1,
    multiplicador_suporte = 1,
    fracao_capacidade_suporte =
      configuracao_ecr$
        fracao_capacidade_suporte,
    numero_candidatos =
      configuracao_ecr$
        candidatos_avaliados_por_crianca
) {

  # A semente identifica a população da repetição, e não o
  # cenário. Reexecutar esta função para cenários diferentes com
  # o mesmo `repeticao` reproduz os mesmos sorteios estruturais.
  seed_repeticao <-
    configuracao_ecr$seed_base +
    as.integer(repeticao)

  set.seed(
    seed_repeticao
  )

  configuracao_local <-
    configuracao_ecr

  configuracao_local$
    fracao_capacidade_suporte <-
    fracao_capacidade_suporte

  criancas <- simular_criancas_ecr(
    base_idade,
    configuracao_local
  )

  familias <- simular_familias_ecr(
    base_idade,
    media_ansiedade =
      cenario$media_ansiedade[[1]],
    media_evitacao =
      cenario$media_evitacao[[1]],
    configuracao =
      configuracao_local
  )

  coeficientes <- gerar_coeficientes(
    multiplicador_ecr,
    multiplicador_rede,
    multiplicador_suporte
  )

  politicas <- c(
    "aleatorio",
    "menor_ecr",
    "relacional",
    "relacional_com_suporte"
  )

  assinatura_criancas <- paste(
    tabulate(
      criancas$ordem_idade,
      nbins = nrow(base_idade)
    ),
    collapse = "|"
  )

  assinatura_familias <- paste(
    tabulate(
      familias$ordem_idade_maxima,
      nbins = nrow(base_idade)
    ),
    collapse = "|"
  )

  assinatura_cuidadores <- paste(
    sum(
      familias$numero_cuidadores == 1L
    ),
    sum(
      familias$numero_cuidadores == 2L
    ),
    sep = "|"
  )

  resultados_politicas <- purrr::map_dfr(
    politicas,
    function(politica_atual) {

      contratos <- parear_politica_ecr(
        criancas = criancas,
        familias = familias,
        politica = politica_atual,
        numero_candidatos =
          numero_candidatos,
        coeficientes =
          coeficientes,
        configuracao =
          configuracao_local
      )

      resumir_politica(
        contratos =
          contratos,
        repeticao =
          repeticao,
        cenario =
          cenario,
        calibracao =
          calibracao,
        fracao_capacidade_suporte =
          fracao_capacidade_suporte,
        total_criancas =
          nrow(criancas)
      )
    }
  )

  resultados_politicas |>
    dplyr::mutate(
      seed_populacao = seed_repeticao,
      total_familias = nrow(familias),
      assinatura_criancas = assinatura_criancas,
      assinatura_familias = assinatura_familias,
      assinatura_cuidadores = assinatura_cuidadores
    )
}


# ============================================================
# 8. MONTE CARLO PRINCIPAL
# ============================================================

grade_principal <- tidyr::crossing(
  repeticao = seq_len(
    configuracao_ecr$
      numero_repeticoes
  ),
  id_cenario =
    cenarios_ecr$id_cenario
) |>
  dplyr::left_join(
    cenarios_ecr,
    by = "id_cenario"
  )


tempo_principal <- system.time({

  resultados_ecr <- purrr::pmap_dfr(
    grade_principal,
    function(
        repeticao,
        id_cenario,
        cenario_ecr,
        media_ansiedade,
        media_evitacao
    ) {

      cenario <- tibble::tibble(
        id_cenario =
          id_cenario,
        cenario_ecr =
          cenario_ecr,
        media_ansiedade =
          media_ansiedade,
        media_evitacao =
          media_evitacao
      )

      rodar_repeticao_compartilhada(
        repeticao =
          repeticao,
        cenario =
          cenario,
        calibracao =
          "Central",
        multiplicador_ecr =
          1,
        multiplicador_rede =
          1,
        multiplicador_suporte =
          1,
        fracao_capacidade_suporte =
          configuracao_ecr$
            fracao_capacidade_suporte,
        numero_candidatos =
          configuracao_ecr$
            candidatos_avaliados_por_crianca
      )
    }
  )

})


print(
  tempo_principal
)


readr::write_csv(
  resultados_ecr,
  file.path(
    pasta_saida_ecr,
    "resultados_monte_carlo_compartilhado.csv"
  )
)


# Auditoria do compartilhamento entre cenários. Para cada repetição,
# as assinaturas estruturais devem ser únicas entre os três cenários.
# A taxa de pareamento também deve permanecer invariável por política,
# pois o cenário altera somente a distribuição da ECR.

diagnostico_compartilhamento_cenarios <- resultados_ecr |>
  dplyr::group_by(
    repeticao,
    politica
  ) |>
  dplyr::summarise(
    numero_cenarios = dplyr::n_distinct(
      cenario_ecr
    ),
    sementes_distintas = dplyr::n_distinct(
      seed_populacao
    ),
    assinaturas_criancas_distintas = dplyr::n_distinct(
      assinatura_criancas
    ),
    assinaturas_familias_distintas = dplyr::n_distinct(
      assinatura_familias
    ),
    assinaturas_cuidadores_distintas = dplyr::n_distinct(
      assinatura_cuidadores
    ),
    totais_familias_distintos = dplyr::n_distinct(
      total_familias
    ),
    taxas_pareamento_distintas = dplyr::n_distinct(
      round(
        taxa_pareamento,
        digits = 12
      )
    ),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    populacao_estrutural_compartilhada =
      numero_cenarios == nrow(cenarios_ecr) &
      sementes_distintas == 1L &
      assinaturas_criancas_distintas == 1L &
      assinaturas_familias_distintas == 1L &
      assinaturas_cuidadores_distintas == 1L &
      totais_familias_distintos == 1L,
    taxa_pareamento_invariante =
      taxas_pareamento_distintas == 1L
  )

readr::write_csv(
  diagnostico_compartilhamento_cenarios,
  file.path(
    pasta_saida_ecr,
    "diagnostico_compartilhamento_cenarios.csv"
  )
)

if (
  any(
    !diagnostico_compartilhamento_cenarios$
      populacao_estrutural_compartilhada
  )
) {
  warning(
    paste(
      "Falha no compartilhamento da população entre cenários.",
      "Consulte diagnostico_compartilhamento_cenarios.csv."
    )
  )
}

if (
  any(
    !diagnostico_compartilhamento_cenarios$
      taxa_pareamento_invariante
  )
) {
  warning(
    paste(
      "A taxa de pareamento variou entre cenários para a mesma",
      "repetição e política. Consulte o diagnóstico exportado."
    )
  )
}


# ============================================================
# 9. COMPARAÇÕES PAREADAS
# ============================================================

resultados_pareados <- resultados_ecr |>
  dplyr::group_by(
    repeticao,
    cenario_ecr,
    calibracao,
    fracao_capacidade_suporte
  ) |>
  dplyr::mutate(
    ruptura_aleatoria =
      media_prob_ruptura[
        politica ==
          "aleatorio"
      ][[1]],

    estaveis_aleatorio =
      colocacoes_estaveis_esperadas[
        politica ==
          "aleatorio"
      ][[1]],

    uma_segura_aleatorio =
      media_prob_uma_segura[
        politica ==
          "aleatorio"
      ][[1]],

    diferenca_ruptura =
      media_prob_ruptura -
      ruptura_aleatoria,

    ganho_estaveis =
      colocacoes_estaveis_esperadas -
      estaveis_aleatorio,

    ganho_uma_segura =
      media_prob_uma_segura -
      uma_segura_aleatorio
  ) |>
  dplyr::ungroup()


readr::write_csv(
  resultados_pareados,
  file.path(
    pasta_saida_ecr,
    "resultados_pareados.csv"
  )
)


resumo_ecr <- resultados_pareados |>
  # Evita que a média esconda a coluna original.
  dplyr::rename(
    prob_ruptura_repeticao =
      media_prob_ruptura
  ) |>
  dplyr::group_by(
    cenario_ecr,
    politica
  ) |>
  dplyr::summarise(
    repeticoes =
      dplyr::n(),
    
    media_taxa_pareamento =
      mean(
        taxa_pareamento,
        na.rm = TRUE
      ),
    
    media_prob_ruptura =
      mean(
        prob_ruptura_repeticao,
        na.rm = TRUE
      ),
    
    erro_padrao_mc_ruptura =
      stats::sd(
        prob_ruptura_repeticao,
        na.rm = TRUE
      ) /
      sqrt(
        sum(
          is.finite(
            prob_ruptura_repeticao
          )
        )
      ),
    
    margem_95_mc_ruptura =
      stats::qt(
        0.975,
        df =
          sum(
            is.finite(
              prob_ruptura_repeticao
            )
          ) -
          1L
      ) *
      erro_padrao_mc_ruptura,
    
    media_colocacoes_estaveis =
      mean(
        colocacoes_estaveis_esperadas,
        na.rm = TRUE
      ),
    
    media_prob_uma_segura =
      mean(
        media_prob_uma_segura,
        na.rm = TRUE
      ),
    
    media_prob_duas_seguras =
      mean(
        media_prob_duas_seguras,
        na.rm = TRUE
      ),
    
    media_proporcao_suporte =
      mean(
        proporcao_com_suporte,
        na.rm = TRUE
      ),
    
    media_custo_suporte =
      mean(
        custo_total_suporte,
        na.rm = TRUE
      ),
    
    media_diferenca_ruptura =
      mean(
        diferenca_ruptura,
        na.rm = TRUE
      ),
    
    erro_padrao_diferenca_ruptura =
      stats::sd(
        diferenca_ruptura,
        na.rm = TRUE
      ) /
      sqrt(
        sum(
          is.finite(
            diferenca_ruptura
          )
        )
      ),
    
    media_ganho_estaveis =
      mean(
        ganho_estaveis,
        na.rm = TRUE
      ),
    
    media_ganho_uma_segura =
      mean(
        ganho_uma_segura,
        na.rm = TRUE
      ),
    
    media_pareadas_10_mais =
      mean(
        pareadas_10_mais,
        na.rm = TRUE
      ),
    
    media_pareadas_14_mais =
      mean(
        pareadas_14_mais,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) |>
  dplyr::mutate(
    politica_rotulo = dplyr::recode(
      politica,
      
      aleatorio =
        "Aleatório entre compatíveis",
      
      menor_ecr =
        "Menores escores ECR",
      
      relacional =
        "Qualidade relacional esperada",
      
      relacional_com_suporte =
        "Qualidade relacional + suporte"
    ),
    
    limite_inferior_ruptura =
      media_prob_ruptura -
      margem_95_mc_ruptura,
    
    limite_superior_ruptura =
      media_prob_ruptura +
      margem_95_mc_ruptura,
    
    precisao_mc_adequada =
      margem_95_mc_ruptura <= 0.01
  )

readr::write_csv(
  resumo_ecr,
  file.path(
    pasta_saida_ecr,
    "resumo_ecr_principal.csv"
  )
)


# ============================================================
# 10. GRÁFICOS PRINCIPAIS ECR
# ============================================================

grafico_ruptura <- ggplot2::ggplot(
  resumo_ecr,
  ggplot2::aes(
    x = politica_rotulo,
    y = media_prob_ruptura,
    shape = cenario_ecr,
    group = cenario_ecr
  )
) +
  ggplot2::geom_point(
    position = ggplot2::position_dodge(
      width = 0.45
    ),
    size = 2.7
  ) +
  ggplot2::geom_errorbar(
    ggplot2::aes(
      ymin =
        limite_inferior_ruptura,
      ymax =
        limite_superior_ruptura
    ),
    position = ggplot2::position_dodge(
      width = 0.45
    ),
    width = 0.15
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(
      accuracy = 0.1
    )
  ) +
  ggplot2::labs(
    title = "Risco esperado de ruptura por política",
    subtitle = "Mesmas populações simuladas são utilizadas nas quatro políticas",
    x = NULL,
    y = "Probabilidade média de ruptura",
    shape = "Cenário ECR",
    caption = "Magnitudes condicionais à calibração; não constituem estimativas causais do sistema brasileiro."
  ) +
  ggplot2::theme_minimal(
    base_size = 12
  ) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 25,
      hjust = 1
    ),
    legend.position = "bottom"
  )

grafico_ruptura
ggplot2::ggsave(
  filename = file.path(
    pasta_saida_ecr,
    "figura_ecr_1_risco_ruptura_corrigido.png"
  ),
  plot = grafico_ruptura,
  width = 11,
  height = 6,
  dpi = 300
)


grafico_diferenca_pareada <- resumo_ecr |>
  dplyr::filter(
    politica !=
      "aleatorio"
  ) |>
  ggplot2::ggplot(
    ggplot2::aes(
      x = politica_rotulo,
      y = media_diferenca_ruptura,
      shape = cenario_ecr,
      group = cenario_ecr
    )
  ) +
  ggplot2::geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  ggplot2::geom_point(
    position = ggplot2::position_dodge(
      width = 0.45
    ),
    size = 2.7
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(
      accuracy = 0.1
    )
  ) +
  ggplot2::labs(
    title = "Diferença pareada no risco de ruptura",
    subtitle = "Em relação ao benchmark aleatório na mesma população simulada",
    x = NULL,
    y = "Diferença em relação ao aleatório",
    shape = "Cenário ECR"
  ) +
  ggplot2::theme_minimal(
    base_size = 12
  ) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 25,
      hjust = 1
    ),
    legend.position = "bottom"
  )
grafico_diferenca_pareada

ggplot2::ggsave(
  filename = file.path(
    pasta_saida_ecr,
    "figura_ecr_2_diferenca_pareada.png"
  ),
  plot = grafico_diferenca_pareada,
  width = 10,
  height = 6,
  dpi = 300
)


grafico_rede <- resumo_ecr |>
  dplyr::select(
    cenario_ecr,
    politica_rotulo,
    media_prob_uma_segura,
    media_prob_duas_seguras
  ) |>
  tidyr::pivot_longer(
    cols = c(
      media_prob_uma_segura,
      media_prob_duas_seguras
    ),
    names_to = "configuracao_rede",
    values_to = "probabilidade"
  ) |>
  dplyr::mutate(
    configuracao_rede = dplyr::recode(
      configuracao_rede,
      media_prob_uma_segura =
        "Ao menos uma relação segura",
      media_prob_duas_seguras =
        "Duas relações seguras"
    )
  ) |>
  ggplot2::ggplot(
    ggplot2::aes(
      x = politica_rotulo,
      y = probabilidade,
      shape = cenario_ecr,
      linetype = configuracao_rede,
      group = interaction(
        cenario_ecr,
        configuracao_rede
      )
    )
  ) +
  ggplot2::geom_point(
    position = ggplot2::position_dodge(
      width = 0.35
    ),
    size = 2.4
  ) +
  ggplot2::geom_line(
    position = ggplot2::position_dodge(
      width = 0.35
    )
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(
      accuracy = 1
    )
  ) +
  ggplot2::labs(
    title = "Configuração esperada da rede de apego",
    x = NULL,
    y = "Probabilidade média",
    shape = "Cenário ECR",
    linetype = "Rede relacional"
  ) +
  ggplot2::theme_minimal(
    base_size = 12
  ) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 25,
      hjust = 1
    ),
    legend.position = "bottom"
  )
grafico_rede

ggplot2::ggsave(
  filename = file.path(
    pasta_saida_ecr,
    "figura_ecr_3_rede_apego.png"
  ),
  plot = grafico_rede,
  width = 11,
  height = 6,
  dpi = 300
)


grafico_suporte <- resumo_ecr |>
  dplyr::filter(
    politica ==
      "relacional_com_suporte"
  ) |>
  ggplot2::ggplot(
    ggplot2::aes(
      x = cenario_ecr,
      y = media_proporcao_suporte
    )
  ) +
  ggplot2::geom_col() +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(
      accuracy = 0.1
    )
  ) +
  ggplot2::labs(
    title = "Utilização do suporte sob restrição de capacidade",
    subtitle = paste0(
      "Capacidade máxima: ",
      scales::percent(
        configuracao_ecr$
          fracao_capacidade_suporte,
        accuracy = 1
      ),
      " das crianças simuladas"
    ),
    x = NULL,
    y = "Proporção dos pareamentos com suporte"
  ) +
  ggplot2::theme_minimal(
    base_size = 12
  )
grafico_suporte

ggplot2::ggsave(
  filename = file.path(
    pasta_saida_ecr,
    "figura_ecr_4_uso_suporte_com_orcamento.png"
  ),
  plot = grafico_suporte,
  width = 8,
  height = 5,
  dpi = 300
)


# ============================================================
# 11. ANÁLISES DE SENSIBILIDADE OPCIONAIS
# ============================================================

RODAR_SENSIBILIDADE_ECR_EMPIRICA <- FALSE
RODAR_SENSIBILIDADE_ESTRUTURAL <- FALSE
RODAR_SENSIBILIDADE_ORCAMENTO <- FALSE
RODAR_SENSIBILIDADE_CANDIDATOS <- FALSE

numero_repeticoes_sensibilidade_ecr <- 100L
numero_repeticoes_sensibilidade <- 30L


# ------------------------------------------------------------
# 11.1 Sensibilidade à incerteza dos coeficientes ECR empíricos
# ------------------------------------------------------------

if (
  RODAR_SENSIBILIDADE_ECR_EMPIRICA
) {

  cenario_central <- cenarios_ecr |>
    dplyr::filter(
      cenario_ecr ==
        "Brasil: média observada"
    )

  grade_ecr_empirica <- tidyr::crossing(
    repeticao = seq_len(
      numero_repeticoes_sensibilidade_ecr
    ),
    id_ecr =
      calibracoes_ecr_empiricas$
        id_ecr
  ) |>
    dplyr::left_join(
      calibracoes_ecr_empiricas,
      by = "id_ecr"
    )

  sensibilidade_ecr_empirica <- purrr::pmap_dfr(
    grade_ecr_empirica,
    function(
        repeticao,
        id_ecr,
        calibracao_ecr,
        beta_ansiedade_ruptura,
        beta_evitacao_ruptura
    ) {

      seed_repeticao <-
        configuracao_ecr$seed_base +
        as.integer(repeticao) +
        20000L

      set.seed(
        seed_repeticao
      )

      criancas <- simular_criancas_ecr(
        base_idade,
        configuracao_ecr
      )

      familias <- simular_familias_ecr(
        base_idade,
        media_ansiedade =
          cenario_central$
            media_ansiedade[[1]],
        media_evitacao =
          cenario_central$
            media_evitacao[[1]],
        configuracao =
          configuracao_ecr
      )

      coeficientes <- gerar_coeficientes(
        beta_ansiedade_ruptura =
          beta_ansiedade_ruptura,
        beta_evitacao_ruptura =
          beta_evitacao_ruptura
      )

      purrr::map_dfr(
        c(
          "aleatorio",
          "menor_ecr",
          "relacional",
          "relacional_com_suporte"
        ),
        function(politica_atual) {

          contratos <- parear_politica_ecr(
            criancas = criancas,
            familias = familias,
            politica = politica_atual,
            numero_candidatos =
              configuracao_ecr$
                candidatos_avaliados_por_crianca,
            coeficientes =
              coeficientes,
            configuracao =
              configuracao_ecr
          )

          resumir_politica(
            contratos =
              contratos,
            repeticao =
              repeticao,
            cenario =
              cenario_central,
            calibracao =
              paste0(
                "ECR ",
                calibracao_ecr
              ),
            fracao_capacidade_suporte =
              configuracao_ecr$
                fracao_capacidade_suporte,
            total_criancas =
              nrow(criancas)
          ) |>
            dplyr::mutate(
              calibracao_ecr =
                calibracao_ecr,
              beta_ansiedade_ruptura =
                beta_ansiedade_ruptura,
              beta_evitacao_ruptura =
                beta_evitacao_ruptura
            )
        }
      )
    }
  )

  readr::write_csv(
    sensibilidade_ecr_empirica,
    file.path(
      pasta_saida_ecr,
      "sensibilidade_ecr_empirica.csv"
    )
  )
}


# ------------------------------------------------------------
# 11.2 Sensibilidade aos coeficientes estruturais
# Cenário brasileiro central e orçamento central.
# ------------------------------------------------------------

if (
  RODAR_SENSIBILIDADE_ESTRUTURAL
) {

  cenario_central <- cenarios_ecr |>
    dplyr::filter(
      cenario_ecr ==
        "Brasil: média observada"
    )

  grade_estrutural <- tidyr::crossing(
    repeticao = seq_len(
      numero_repeticoes_sensibilidade
    ),
    id_calibracao =
      calibracoes_estruturais$
        id_calibracao
  ) |>
    dplyr::left_join(
      calibracoes_estruturais,
      by = "id_calibracao"
    )

  sensibilidade_estrutural <- purrr::pmap_dfr(
    grade_estrutural,
    function(
        repeticao,
        id_calibracao,
        calibracao,
        multiplicador_ecr,
        multiplicador_rede,
        multiplicador_suporte
    ) {

      rodar_repeticao_compartilhada(
        repeticao =
          repeticao,
        cenario =
          cenario_central,
        calibracao =
          calibracao,
        multiplicador_ecr =
          multiplicador_ecr,
        multiplicador_rede =
          multiplicador_rede,
        multiplicador_suporte =
          multiplicador_suporte,
        fracao_capacidade_suporte =
          configuracao_ecr$
            fracao_capacidade_suporte,
        numero_candidatos =
          configuracao_ecr$
            candidatos_avaliados_por_crianca
      )
    }
  )

  readr::write_csv(
    sensibilidade_estrutural,
    file.path(
      pasta_saida_ecr,
      "sensibilidade_coeficientes.csv"
    )
  )
}


# ------------------------------------------------------------
# 11.3 Sensibilidade à capacidade de suporte
# ------------------------------------------------------------

if (
  RODAR_SENSIBILIDADE_ORCAMENTO
) {

  cenario_central <- cenarios_ecr |>
    dplyr::filter(
      cenario_ecr ==
        "Brasil: média observada"
    )

  cenarios_orcamento <- tibble::tribble(
    ~cenario_orcamento, ~fracao_capacidade_suporte,
    "Baixa",                              0.25,
    "Média",                              0.50,
    "Alta",                               1.00
  )

  grade_orcamento <- tidyr::crossing(
    repeticao = seq_len(
      numero_repeticoes_sensibilidade
    ),
    cenario_orcamento =
      cenarios_orcamento$
        cenario_orcamento
  ) |>
    dplyr::left_join(
      cenarios_orcamento,
      by = "cenario_orcamento"
    )

  sensibilidade_orcamento <- purrr::pmap_dfr(
    grade_orcamento,
    function(
        repeticao,
        cenario_orcamento,
        fracao_capacidade_suporte
    ) {

      rodar_repeticao_compartilhada(
        repeticao =
          repeticao,
        cenario =
          cenario_central,
        calibracao =
          "Central",
        multiplicador_ecr =
          1,
        multiplicador_rede =
          1,
        multiplicador_suporte =
          1,
        fracao_capacidade_suporte =
          fracao_capacidade_suporte,
        numero_candidatos =
          configuracao_ecr$
            candidatos_avaliados_por_crianca
      ) |>
        dplyr::mutate(
          cenario_orcamento =
            cenario_orcamento
        )
    }
  )

  readr::write_csv(
    sensibilidade_orcamento,
    file.path(
      pasta_saida_ecr,
      "sensibilidade_orcamento.csv"
    )
  )
}


# ------------------------------------------------------------
# 11.4 Sensibilidade ao número de famílias candidatas
# ------------------------------------------------------------

if (
  RODAR_SENSIBILIDADE_CANDIDATOS
) {

  cenario_central <- cenarios_ecr |>
    dplyr::filter(
      cenario_ecr ==
        "Brasil: média observada"
    )

  valores_candidatos <- c(
    10L,
    20L,
    40L
  )

  grade_candidatos <- tidyr::crossing(
    repeticao = seq_len(
      numero_repeticoes_sensibilidade
    ),
    numero_candidatos =
      valores_candidatos
  )

  sensibilidade_candidatos <- purrr::pmap_dfr(
    grade_candidatos,
    function(
        repeticao,
        numero_candidatos
    ) {

      rodar_repeticao_compartilhada(
        repeticao =
          repeticao,
        cenario =
          cenario_central,
        calibracao =
          "Central",
        multiplicador_ecr =
          1,
        multiplicador_rede =
          1,
        multiplicador_suporte =
          1,
        fracao_capacidade_suporte =
          configuracao_ecr$
            fracao_capacidade_suporte,
        numero_candidatos =
          numero_candidatos
      ) |>
        dplyr::mutate(
          numero_candidatos =
            numero_candidatos
        )
    }
  )

  readr::write_csv(
    sensibilidade_candidatos,
    file.path(
      pasta_saida_ecr,
      "sensibilidade_numero_candidatos.csv"
    )
  )
}


# ============================================================
# 12. EXPORTAÇÃO DOS PARÂMETROS E NOTAS
# ============================================================

parametros_exportados <- dplyr::bind_rows(

  tibble::enframe(
    unlist(
      configuracao_ecr
    ),
    name = "parametro",
    value = "valor"
  ) |>
    dplyr::mutate(
      bloco =
        "configuracao"
    ),

  tibble::enframe(
    unlist(
      coeficientes_centrais
    ),
    name = "parametro",
    value = "valor"
  ) |>
    dplyr::mutate(
      bloco =
        "coeficientes_centrais"
    ),

  ancoras_empiricas_harkins |>
    dplyr::transmute(
      bloco =
        "ancoras_empiricas_harkins",
      parametro,
      valor
    )

) |>
  dplyr::select(
    bloco,
    parametro,
    valor
  )


readr::write_csv(
  parametros_exportados,
  file.path(
    pasta_saida_ecr,
    "parametros_simulacao.csv"
  )
)


notas_metodologicas <- c(
  "ANÁLISE INTEGRADA DO MATCHING ADOTIVO",
  "",
  "1. A condição de Hall e a simulação geral utilizam marginais observadas por faixa etária.",
  "2. A idade aceita é interpretada como idade máxima admitida pelo pretendente.",
  "3. A simulação não reconstrói a compatibilidade conjunta por idade, irmãos, raça, deficiência, saúde e localização.",
  "4. A fila orientada pelos adultos é um benchmark estilizado e não reproduz literalmente o procedimento do SNA.",
  "5. Em cada repetição ECR, as quatro políticas são aplicadas à mesma população de crianças, famílias e cuidadores.",
  "6. As comparações com a política aleatória são pareadas dentro da mesma repetição e do mesmo cenário.",
  "7. O cenário ECR central usa médias agregadas disponíveis para o Brasil; não representa especificamente os pretendentes à adoção.",
  "8. Ansiedade e evitação são mantidas como dimensões contínuas; estilos categóricos não são critérios eliminatórios.",
  "9. Famílias com dois cuidadores podem formar nenhuma, uma ou duas relações seguras; a probabilidade de duas relações seguras permanece resultado explícito.",
  "10. Os efeitos padronizados de ansiedade e evitação no risco de ruptura são transportados da regressão ECR-R de Harkins (2014).",
  "11. A taxa de 21 adoções malsucedidas em 113 casos ancora apenas o risco da família e criança de referência; não é uma estimativa brasileira.",
  "12. As probabilidades de relação segura entram na qualidade do contrato, mas não novamente na equação de ruptura, evitando dupla contagem do ECR.",
  "13. Necessidade regulatória, formação de relação segura e efeito do suporte permanecem parâmetros estruturais submetidos a sensibilidade.",
  "14. O suporte está sujeito a capacidade agregada; sua oferta reduz o orçamento disponível para os pares seguintes.",
  "15. As magnitudes devem ser apresentadas como contrafactuais condicionais, não previsões individuais ou efeitos causais para o Brasil.",
  "16. A ECR deve orientar preparação, suporte e acompanhamento, não exclusão automática de pretendentes.",
  "17. A especificação principal usa a distribuição brasileira agregada; diferenças por sexo podem ser examinadas em robustez posterior."
)


writeLines(
  notas_metodologicas,
  con = file.path(
    pasta_saida,
    "LEIA_ME_metodologia.txt"
  ),
  useBytes = TRUE
)


# ============================================================
# 13. RESUMO NO CONSOLE
# ============================================================

cat("\n")
cat("Análise concluída.\n")
cat("Resultados em:\n")
cat(pasta_saida)
cat("\n\n")

cat("Total observado de crianças por idade: ")
cat(
  sum(
    criancas_vetor
  )
)
cat("\n")

cat("Máximo de pareamentos no grafo etário: ")
cat(
  sum(
    resultado_prioridade_crianca$
      pareados
  )
)
cat("\n")

cat("Déficit estrutural mínimo: ")
cat(
  sum(
    criancas_vetor
  ) -
  sum(
    resultado_prioridade_crianca$
      pareados
  )
)
cat("\n\n")

print(
  tabela_hall_artigo
)

print(
  resultado_simulacao_total
)

print(
  resumo_ecr
)

# ============================================================
# RECALCULAR A PRECISÃO MONTE CARLO
# ============================================================

precisao_ruptura <- resultados_pareados |>
  dplyr::group_by(
    cenario_ecr,
    politica
  ) |>
  dplyr::summarise(
    n_mc = sum(
      is.finite(media_prob_ruptura)
    ),
    
    media_ruptura_mc = mean(
      media_prob_ruptura,
      na.rm = TRUE
    ),
    
    dp_ruptura_mc = stats::sd(
      media_prob_ruptura,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) |>
  dplyr::mutate(
    erro_padrao_mc_ruptura =
      dp_ruptura_mc / sqrt(n_mc),
    
    margem_95_mc_ruptura =
      stats::qt(
        0.975,
        df = n_mc - 1L
      ) *
      erro_padrao_mc_ruptura,
    
    limite_inferior_ruptura =
      media_ruptura_mc -
      margem_95_mc_ruptura,
    
    limite_superior_ruptura =
      media_ruptura_mc +
      margem_95_mc_ruptura,
    
    precisao_mc_adequada =
      margem_95_mc_ruptura <= 0.01
  )

precisao_ruptura |>
  dplyr::select(
    cenario_ecr,
    politica,
    n_mc,
    media_ruptura_mc,
    dp_ruptura_mc,
    erro_padrao_mc_ruptura,
    margem_95_mc_ruptura,
    precisao_mc_adequada
  )

colunas_precisao <- c(
  "erro_padrao_mc_ruptura",
  "margem_95_mc_ruptura",
  "limite_inferior_ruptura",
  "limite_superior_ruptura",
  "precisao_mc_adequada"
)

resumo_ecr <- resumo_ecr |>
  dplyr::select(
    -dplyr::any_of(
      colunas_precisao
    )
  ) |>
  dplyr::left_join(
    precisao_ruptura |>
      dplyr::select(
        cenario_ecr,
        politica,
        erro_padrao_mc_ruptura,
        margem_95_mc_ruptura,
        limite_inferior_ruptura,
        limite_superior_ruptura,
        precisao_mc_adequada
      ),
    by = c(
      "cenario_ecr",
      "politica"
    )
  )

resumo_ecr |>
  dplyr::select(
    cenario_ecr,
    politica,
    repeticoes,
    media_prob_ruptura,
    erro_padrao_mc_ruptura,
    margem_95_mc_ruptura,
    limite_inferior_ruptura,
    limite_superior_ruptura,
    precisao_mc_adequada
  ) |>
  print(n = Inf)
