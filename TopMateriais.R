# ============================================================
# MATERIAL COM MAIOR VALOR MÉDIO DE VENDA POR TONELADA
# EM CADA CLASSE DE SUBSTÂNCIA
# ============================================================

# 1. Carregar a base
dados <- read.csv(
  "Producao_Bruta.csv",
  sep = ",",
  dec = ",",
  fileEncoding = "latin1",
  stringsAsFactors = FALSE
)

# 2. Definir os nomes das colunas usadas
col_classe <- "Classe.Substância"
col_material <- "Substância.Mineral"
col_qtd_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."

# 3. Converter as colunas numéricas
dados[[col_qtd_venda]] <- as.numeric(dados[[col_qtd_venda]])
dados[[col_valor_venda]] <- as.numeric(dados[[col_valor_venda]])

# 4. Filtrar registros válidos
dados_validos <- dados[
  !is.na(dados[[col_classe]]) &
    !is.na(dados[[col_material]]) &
    !is.na(dados[[col_qtd_venda]]) &
    !is.na(dados[[col_valor_venda]]) &
    dados[[col_qtd_venda]] > 0 &
    dados[[col_valor_venda]] > 0,
]

# 5. Contar registros válidos totais
quantidade_registros_validos <- nrow(dados_validos)

# 6. Agrupar por classe e material
resultado <- aggregate(
  cbind(
    Quantidade.Total.Vendida = dados_validos[[col_qtd_venda]],
    Valor.Total.Venda = dados_validos[[col_valor_venda]]
  ) ~ Classe + Material,
  data = data.frame(
    Classe = dados_validos[[col_classe]],
    Material = dados_validos[[col_material]],
    Quantidade.Total.Vendida = dados_validos[[col_qtd_venda]],
    Valor.Total.Venda = dados_validos[[col_valor_venda]]
  ),
  FUN = sum,
  na.rm = TRUE
)

# 7. Calcular valor médio de venda por tonelada
resultado$Valor.Medio.Por.Tonelada <-
  resultado$Valor.Total.Venda / resultado$Quantidade.Total.Vendida

# 8. Ordenar por classe e maior valor médio por tonelada dentro da classe
resultado_ordenado <- resultado[
  order(
    resultado$Classe,
    -resultado$Valor.Medio.Por.Tonelada
  ),
]

# 9. Selecionar o material com maior valor médio por tonelada de cada classe
melhores_por_classe <- resultado_ordenado[
  !duplicated(resultado_ordenado$Classe),
  c(
    "Classe",
    "Material",
    "Valor.Medio.Por.Tonelada"
  )
]

# 10. Arredondar valores
melhores_por_classe$Valor.Medio.Por.Tonelada <- round(
  melhores_por_classe$Valor.Medio.Por.Tonelada,
  2
)

# 11. Renomear colunas para exibição
names(melhores_por_classe) <- c(
  "Classe de substância",
  "Material com maior valor médio",
  "Valor médio de venda por tonelada (R$/t)"
)

# 12. Exibir resultado no terminal
cat("\n===== MATERIAL COM MAIOR VALOR MÉDIO DE VENDA POR TONELADA EM CADA CLASSE =====\n\n")

print(
  melhores_por_classe,
  row.names = FALSE
)

cat(
  "\nQuantidade total de registros válidos utilizados:",
  quantidade_registros_validos,
  "\n"
)