# ==============================================================================
# 01_coleta.R
# Leitura dos dados locais: Cholesterol and Mortality in US Adults
# ==============================================================================

library(readr)

# Função pra reutilizar
get_df_cholesterol <- function () {
  return(read_csv("data/raw/cholesterol_mortality.csv"))
}

# Testando leitura do arquivo já baixado em data/raw/
cholesterol_mortality <- get_df_cholesterol()

# Conferência rápida das dimensões
dim(cholesterol_mortality)
#View(cholesterol_mortality)
