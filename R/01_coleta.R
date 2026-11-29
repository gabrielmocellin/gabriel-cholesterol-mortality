# ==============================================================================
# 01_coleta.R
# Leitura dos dados locais: Cholesterol and Mortality in US Adults
# ==============================================================================

library(readr)

# Leitura do arquivo já baixado em data/raw/
cholesterol_mortality <- read_csv("data/raw/cholesterol_mortality.csv")

# Conferência rápida das dimensões
dim(cholesterol_mortality)
