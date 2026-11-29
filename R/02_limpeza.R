# ==============================================================================
# 02_limpeza.R
# Limpeza, padronização e criação de variáveis
# ==============================================================================

library(readr)
library(dplyr)
source("R/01_coleta.R")

# 1. Leitura dos dados brutos e teste
dados <- get_df_cholesterol()
 View(dados)

# 2. Padronização
ciclos <- c(
  "1999-2000", "2001-2002", "2003-2004", "2005-2006", "2007-2008",
  "2009-2010", "2011-2012", "2013-2014", "2015-2016", "2017-2018"
)

dados_limpos <- dados |>
  mutate(
    # Tempo / ciclo - NHANES (National Health and Nutrition Examination Survey)
    cycle = factor(cycle, levels = ciclos, ordered = TRUE),
    ano_inicio_ciclo = as.integer(substr(as.character(cycle), 1, 4)),

    # Demográficas (para português)
    sexo = factor(sex, levels = c("Male", "Female"), labels = c("Masculino", "Feminino")),
    raca_etnia = factor(
      race,
      levels = c("Non-Hispanic White", "Non-Hispanic Black", "Mexican American",
                 "Other Hispanic", "Other/Multi"),
      labels = c("Branco não hispânico", "Negro não hispânico", "Mexicano-americano",
                 "Outro hispânico", "Outro / Multirracial")
    ),
    faixa_etaria = cut(
      age,
      breaks = c(18, 40, 60, 75, Inf),
      labels = c("18-39", "40-59", "60-74", "75+"),
      right = FALSE,
      include.lowest = TRUE
    ),

    # Desfecho e acompanhamento (em português e categórico)
    status_obito   = factor(died, levels = c(0, 1), labels = c("Vivo", "Óbito")),
    followup_years = followup_months / 12,
    causa_obito    = factor(
      cause_of_death,
      levels = c(
        "Heart disease", "Cancer", "Cerebrovascular (stroke)",
        "Chronic respiratory disease", "Accidents", "Alzheimer's disease",
        "Diabetes", "Influenza and pneumonia", "Kidney disease", "All other causes"
      ),
      labels = c(
        "Doença cardíaca", "Câncer", "AVC (cerebrovascular)",
        "Doença respiratória crônica", "Acidentes", "Doença de Alzheimer",
        "Diabetes", "Influenza e pneumonia", "Doença renal", "Outras causas"
      )
    ),

    # Faixas clínicas dos lipídios (NCEP ATP III / AHA) de acordo com 
    # Lipid Panel do Johns Hopkins:
    
    # Colesterol total
    cat_total_chol = cut(
      total_chol,
      breaks = c(-Inf, 200, 240, Inf),
      labels = c("< 200 (Desejável)", "200-239 (Limítrofe elevado)", ">= 240 (Alto)"),
      right = FALSE
    ),
    
    # HDL (colesterol "bom")
    cat_hdl = cut(
      hdl,
      breaks = c(-Inf, 40, 60, Inf),
      labels = c("< 40 (Baixo)", "40-59 (Aceitável)", ">= 60 (Protetor / Desejável)"),
      right = FALSE
    ),
    
    # LDL (colesterol "ruim")
    cat_ldl = cut(
      ldl,
      breaks = c(-Inf, 100, 130, 160, 190, Inf),
      labels = c("< 100 (Ótimo)", "100-129 (Quase ótimo)", "130-159 (Limítrofe)",
                 "160-189 (Alto)", ">= 190 (Muito alto)"),
      right = FALSE
    ),
    
    # Triglicerídeos
    cat_triglycerides = cut(
      triglycerides,
      breaks = c(-Inf, 150, 200, 500, Inf),
      labels = c("< 150 (Normal)", "150-199 (Limítrofe)", "200-499 (Alto)", ">= 500 (Muito alto)"),
      right = FALSE
    ),

    # No NHANES, LDL e triglicerídeos são avaliados principalmente 
    # na subamostra de participantes sorteados para coleta de sangue em jejum.
    subamostra_jejum       = !is.na(ldl) & !is.na(triglycerides),
    
    # Deixando pronto o peso amostral de 10 ciclos
    peso_amostral_10ciclos = survey_weight / 10
  )

# 3. Exportação dos dados para uma nova pasta dos dados já processados
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(dados_limpos, "data/processed/cholesterol_clean.rds")

# 4. Conferência rápida
cat("Base salva em data/processed/cholesterol_clean.rds\n")
cat("Dimensões:", nrow(dados_limpos), "linhas x", ncol(dados_limpos), "colunas\n")
cat("Total de óbitos:", sum(dados_limpos$died == 1), "\n")
cat("Subamostra em jejum:", sum(dados_limpos$subamostra_jejum), "\n")
