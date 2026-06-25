# ============================================================
# HIPÓTESE 2 - TESTE DE PROPORÇÕES
#
# Pergunta:
# A proporção de registros com venda direta de Ouro é maior
# do que a proporção dos demais materiais selecionados?
#
# Importante:
# Total do grupo = registros com ROM > 0 e campos classificáveis.
# Venda direta = registros com Quantidade Venda > 0 e Valor Venda > 0.
#
# H0: p_ouro = p_material
# H1: p_ouro > p_material
# ============================================================

# 0. Carregar a base
dados <- read.csv(
  "Producao_Bruta.csv",
  sep = ",",
  dec = ",",
  fileEncoding = "latin1",
  stringsAsFactors = FALSE
)

# 1. Definir colunas usadas
col_material <- "Substância.Mineral"
col_rom <- "Quantidade.Produção...Minério.ROM..t."
col_qtd_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."

# 2. Materiais selecionados
materiais <- c(
  "Carvão Mineral",
  "Cobre",
  "Diamante",
  "Ferro",
  "Ouro",
  "Turfa"
)

# 3. Filtrar apenas os materiais selecionados
dados_h2 <- dados[
  dados[[col_material]] %in% materiais,
]

# 4. Converter colunas numéricas
dados_h2[[col_rom]] <- as.numeric(dados_h2[[col_rom]])
dados_h2[[col_qtd_venda]] <- as.numeric(dados_h2[[col_qtd_venda]])
dados_h2[[col_valor_venda]] <- as.numeric(dados_h2[[col_valor_venda]])

# 5. Remover apenas registros que não podem entrar no denominador
# Aqui NÃO filtramos apenas venda direta.
# Mantemos registros com venda zero, pois eles são "fracassos" no teste de proporção.
#
# Critério para entrar no total:
# Substância conhecida, ROM > 0, Quantidade Venda não nula e Valor Venda não nulo.
dados_h2 <- dados_h2[
  !is.na(dados_h2[[col_material]]) &
    !is.na(dados_h2[[col_rom]]) &
    !is.na(dados_h2[[col_qtd_venda]]) &
    !is.na(dados_h2[[col_valor_venda]]) &
    dados_h2[[col_rom]] > 0,
]

# 6. Criar variável de venda direta
# Sucesso no teste = venda direta dentro dos registros com ROM > 0.
dados_h2$venda_direta <- dados_h2[[col_qtd_venda]] > 0 &
  dados_h2[[col_valor_venda]] > 0

# ============================================================
# 7. Diagnóstico dos registros
# ============================================================

cat("\n===== DIAGNÓSTICO DE REGISTROS DA H2 =====\n\n")
cat("Critério do denominador: ROM > 0 e campos classificáveis\n")
cat("Critério de venda direta: Quantidade Venda > 0 e Valor Venda > 0\n\n")

cat("Total de registros no denominador da H2:", nrow(dados_h2), "\n\n")

cat("Total de registros por material:\n")
print(table(dados_h2[[col_material]]))

cat("\nRegistros com venda direta por material:\n")
print(
  tapply(
    dados_h2$venda_direta,
    dados_h2[[col_material]],
    sum
  )
)

cat("\nProporção de venda direta por material:\n")
print(
  round(
    tapply(
      dados_h2$venda_direta,
      dados_h2[[col_material]],
      mean
    ),
    4
  )
)

cat("\n")

# ============================================================
# 8. Definir material-base
# ============================================================

material_base <- "Ouro"

materiais_comparacao <- setdiff(
  materiais,
  material_base
)

# ============================================================
# 9. Criar tabela para guardar resultados
# ============================================================

resultados_h2 <- data.frame(
  Comparacao = character(),
  Hipotese.H0 = character(),
  Hipotese.H1 = character(),
  Vendas.Diretas.Ouro = numeric(),
  Total.Ouro = numeric(),
  Proporcao.Ouro = numeric(),
  Vendas.Diretas.Material = numeric(),
  Total.Material = numeric(),
  Proporcao.Material = numeric(),
  Estatistica = numeric(),
  P.valor = numeric(),
  stringsAsFactors = FALSE
)

# ============================================================
# 10. Fazer um teste para cada material
# ============================================================

for (material_atual in materiais_comparacao) {
  
  dados_ouro <- dados_h2[
    dados_h2[[col_material]] == material_base,
  ]
  
  dados_material <- dados_h2[
    dados_h2[[col_material]] == material_atual,
  ]
  
  vendas_diretas_ouro <- sum(dados_ouro$venda_direta, na.rm = TRUE)
  total_ouro <- nrow(dados_ouro)
  
  vendas_diretas_material <- sum(dados_material$venda_direta, na.rm = TRUE)
  total_material <- nrow(dados_material)
  
  if (total_ouro == 0 | total_material == 0) {
    cat("Teste não executado para", material_base, "vs", material_atual, ": grupo vazio.\n")
    next
  }
  
  teste <- prop.test(
    x = c(vendas_diretas_ouro, vendas_diretas_material),
    n = c(total_ouro, total_material),
    alternative = "greater",
    correct = FALSE
  )
  
  resultados_h2 <- rbind(
    resultados_h2,
    data.frame(
      Comparacao = paste(material_base, "vs", material_atual),
      Hipotese.H0 = paste(
        "H0: proporção de venda direta do Ouro = proporção de venda direta de",
        material_atual
      ),
      Hipotese.H1 = paste(
        "H1: proporção de venda direta do Ouro > proporção de venda direta de",
        material_atual
      ),
      Vendas.Diretas.Ouro = vendas_diretas_ouro,
      Total.Ouro = total_ouro,
      Proporcao.Ouro = vendas_diretas_ouro / total_ouro,
      Vendas.Diretas.Material = vendas_diretas_material,
      Total.Material = total_material,
      Proporcao.Material = vendas_diretas_material / total_material,
      Estatistica = as.numeric(teste$statistic),
      P.valor = teste$p.value,
      stringsAsFactors = FALSE
    )
  )
}

# ============================================================
# 11. Ajustar p-valores por múltiplas comparações
# ============================================================

resultados_h2$P.valor.ajustado <- p.adjust(
  resultados_h2$P.valor,
  method = "holm"
)

# ============================================================
# 12. Decisão do teste
# ============================================================

alpha <- 0.05

resultados_h2$Decisao <- ifelse(
  resultados_h2$P.valor.ajustado < alpha,
  "Rejeita H0",
  "Não rejeita H0"
)

# ============================================================
# 13. Arredondar valores
# ============================================================

resultados_h2$Proporcao.Ouro <- round(resultados_h2$Proporcao.Ouro, 4)
resultados_h2$Proporcao.Material <- round(resultados_h2$Proporcao.Material, 4)
resultados_h2$Estatistica <- round(resultados_h2$Estatistica, 4)
resultados_h2$P.valor <- round(resultados_h2$P.valor, 6)
resultados_h2$P.valor.ajustado <- round(resultados_h2$P.valor.ajustado, 6)

# 14. Ordenar pelo menor p-valor ajustado
resultados_h2 <- resultados_h2[
  order(resultados_h2$P.valor.ajustado),
]

# ============================================================
# 15. Exibir resumo
# ============================================================

cat("\n===== HIPÓTESE 2 - TESTE DE DUAS PROPORÇÕES =====\n")
cat("Pergunta: a proporção de registros com venda direta de Ouro é maior?\n\n")

print(
  resultados_h2[
    ,
    c(
      "Comparacao",
      "Vendas.Diretas.Ouro",
      "Total.Ouro",
      "Proporcao.Ouro",
      "Vendas.Diretas.Material",
      "Total.Material",
      "Proporcao.Material",
      "Estatistica",
      "P.valor",
      "P.valor.ajustado",
      "Decisao"
    )
  ],
  row.names = FALSE
)

# ============================================================
# 16. Exibir hipóteses e interpretação
# ============================================================

cat("\n===== HIPÓTESES TESTADAS =====\n\n")

for (i in 1:nrow(resultados_h2)) {
  cat("Comparação:", resultados_h2$Comparacao[i], "\n")
  cat(resultados_h2$Hipotese.H0[i], "\n")
  cat(resultados_h2$Hipotese.H1[i], "\n")
  cat("p-valor ajustado:", resultados_h2$P.valor.ajustado[i], "\n")
  cat("Decisão:", resultados_h2$Decisao[i], "\n\n")
}