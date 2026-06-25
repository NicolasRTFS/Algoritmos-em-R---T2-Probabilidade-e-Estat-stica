# ============================================================
# MÉDIA DA PRODUÇÃO ROM E DA QUANTIDADE VENDIDA DO OURO
# Apenas registros com venda direta
# ============================================================

# 1. Carregar a base
dados <- read.csv(
  "Producao_Bruta.csv",
  sep = ",",
  dec = ",",
  fileEncoding = "latin1",
  stringsAsFactors = FALSE
)

# 2. Definir colunas usadas
col_material <- "Substância.Mineral"
col_rom <- "Quantidade.Produção...Minério.ROM..t."
col_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."

# 3. Converter colunas numéricas
dados[[col_rom]] <- as.numeric(dados[[col_rom]])
dados[[col_venda]] <- as.numeric(dados[[col_venda]])
dados[[col_valor_venda]] <- as.numeric(dados[[col_valor_venda]])

# 4. Filtrar apenas Ouro com venda direta
dados_ouro_venda_direta <- dados[
  dados[[col_material]] == "Ouro" &
    !is.na(dados[[col_rom]]) &
    !is.na(dados[[col_venda]]) &
    !is.na(dados[[col_valor_venda]]) &
    dados[[col_rom]] > 0 &
    dados[[col_venda]] > 0 &
    dados[[col_valor_venda]] > 0,
]

# 5. Calcular médias
media_rom_ouro <- mean(
  dados_ouro_venda_direta[[col_rom]],
  na.rm = TRUE
)

media_quantidade_vendida_ouro <- mean(
  dados_ouro_venda_direta[[col_venda]],
  na.rm = TRUE
)

# 6. Exibir resultados
cat("\n===== OURO - REGISTROS COM VENDA DIRETA =====\n\n")

cat(
  "Quantidade de registros válidos:",
  nrow(dados_ouro_venda_direta),
  "\n"
)

cat(
  "Média da Produção ROM (t):",
  round(media_rom_ouro, 2),
  "\n"
)

cat(
  "Média da Quantidade Vendida (t):",
  round(media_quantidade_vendida_ouro, 2),
  "\n"
)