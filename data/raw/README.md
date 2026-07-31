# Input data

Place and commit the following five UTF-8 CSV files in this directory:

1. `para_adocao_por_faixa_etaria.csv`
2. `para_busca_ativa_por_faixa_etaria.csv`
3. `em_processo_por_faixa_etaria.csv`
4. `pretendentes_ativos_por_idade_aceita.csv`
5. `pretendentes_ativos_perfil_da_familia.csv`

Their required columns and interpretation are documented in `../../DATA_DICTIONARY.md`.
After adding or replacing any input, run `source("scripts/01_update_checksums.R")` and commit the updated `config/data_checksums.csv`.
