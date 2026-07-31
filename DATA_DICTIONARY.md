# Data dictionary

The analysis requires five aggregate CSV files committed under `data/raw/`. All files must be UTF-8 encoded and use a header row.

| File | Required columns | Unit of observation | Use |
|---|---|---|---|
| `para_adocao_por_faixa_etaria.csv` | `faixa_etaria`, `quantidade` | Age group | Stock of children available for adoption |
| `para_busca_ativa_por_faixa_etaria.csv` | `faixa_etaria`, `quantidade` | Age group | Stock of children in active family search |
| `em_processo_por_faixa_etaria.csv` | `faixa_etaria`, `quantidade` | Age group | Stock of children already in an adoption process |
| `pretendentes_ativos_por_idade_aceita.csv` | `idade_aceita`, `quantidade` | Maximum accepted age group | Active prospective adopters by age acceptance |
| `pretendentes_ativos_perfil_da_familia.csv` | `perfil_da_familia`, `quantidade` | Family profile | Calibration of one- versus two-caregiver households |

`quantidade` must be numeric, finite, non-missing, and non-negative.

## Expected age labels

The first four files must map to these nine labels after trimming whitespace:

1. `Até 2 anos`
2. `De 2 a 4 anos`
3. `De 4 a 6 anos`
4. `De 6 a 8 anos`
5. `De 8 a 10 anos`
6. `De 10 a 12 anos`
7. `De 12 a 14 anos`
8. `De 14 a 16 anos`
9. `Maior de 16 anos`

The family-profile file is parsed by searching case-insensitively for `casal` and `solo`. Other categories are imputed using the observed composition among classified profiles, matching the original script.

## Empirical anchors

`config/empirical_anchors.csv` contains values previously embedded in the R script: Brazilian ECR-R means and standard deviations and the Harkins (2014) disruption anchors. These are model inputs, not CNJ databases, and should remain version-controlled in GitHub with complete bibliographic provenance.
