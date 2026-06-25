# ============================================================
# H1 - TESTE DE MÉDIAS
#
# Pergunta:
# O ouro possui valor médio por tonelada maior do que
# cada um dos demais materiais selecionados?
#
# Registro válido para H1:
# Quantidade.Venda..t. > 0
# Valor.Venda..R.. > 0
# Quantidade.Produção...Minério.ROM..t. > 0
#
# H0: média do Ouro = média do material comparado
# H1: média do Ouro > média do material comparado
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
col_qtd_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."
col_rom <- "Quantidade.Produção...Minério.ROM..t."

# 2. Materiais selecionados
materiais <- c(
  "Carvão Mineral",
  "Cobre",
  "Diamante",
  "Ferro",
  "Ouro",
  "Turfa"
)

# 3. Converter colunas numéricas
dados[[col_qtd_venda]] <- as.numeric(dados[[col_qtd_venda]])
dados[[col_valor_venda]] <- as.numeric(dados[[col_valor_venda]])
dados[[col_rom]] <- as.numeric(dados[[col_rom]])

# 4. Filtrar apenas materiais selecionados
dados_h1 <- dados[
  dados[[col_material]] %in% materiais,
]

# 5. Filtrar registros válidos
# Agora todos os testes usam:
# venda direta + ROM > 0
dados_h1 <- dados_h1[
  !is.na(dados_h1[[col_qtd_venda]]) &
    !is.na(dados_h1[[col_valor_venda]]) &
    !is.na(dados_h1[[col_rom]]) &
    dados_h1[[col_qtd_venda]] > 0 &
    dados_h1[[col_valor_venda]] > 0 &
    dados_h1[[col_rom]] > 0,
]

# 6. Calcular valor por tonelada
dados_h1$valor_por_tonelada <- dados_h1[[col_valor_venda]] /
  dados_h1[[col_qtd_venda]]

# 7. Remover valores inválidos de valor por tonelada
dados_h1 <- dados_h1[
  !is.na(dados_h1$valor_por_tonelada) &
    is.finite(dados_h1$valor_por_tonelada) &
    dados_h1$valor_por_tonelada > 0,
]

# 8. Criar variável em escala logarítmica
dados_h1$log_valor_por_tonelada <- log10(
  dados_h1$valor_por_tonelada + 1
)

dados_h1 <- dados_h1[
  !is.na(dados_h1$log_valor_por_tonelada) &
    is.finite(dados_h1$log_valor_por_tonelada),
]

# ============================================================
# 9. Diagnóstico dos registros válidos
# ============================================================

cat("\n===== DIAGNÓSTICO DE REGISTROS DA H1 =====\n\n")

cat("Critério usado: venda direta + ROM > 0\n")
cat("Quantidade Venda > 0, Valor Venda > 0 e Produção ROM > 0\n\n")

cat("Total de registros usados na H1:", nrow(dados_h1), "\n\n")

cat("Registros válidos por material na H1:\n")
print(table(dados_h1[[col_material]]))
cat("\n")

# ============================================================
# 10. Testes t múltiplos: Ouro vs cada material
# ============================================================

alpha <- 0.05
material_base <- "Ouro"

materiais_comparacao <- setdiff(
  materiais,
  material_base
)

resultados_testes <- data.frame(
  Comparacao = character(),
  Material.Base = character(),
  Material.Comparado = character(),
  Hipotese.Nula.H0 = character(),
  Hipotese.Alternativa.H1 = character(),
  N.Ouro = numeric(),
  Media.Ouro.Log = numeric(),
  Desvio.Ouro.Log = numeric(),
  Media.Ouro.RS.Ton = numeric(),
  N.Comparado = numeric(),
  Media.Comparado.Log = numeric(),
  Desvio.Comparado.Log = numeric(),
  Media.Comparado.RS.Ton = numeric(),
  Estatistica.t = numeric(),
  P.valor = numeric(),
  stringsAsFactors = FALSE
)

for (material_atual in materiais_comparacao) {
  
  dados_ouro <- dados_h1[
    dados_h1[[col_material]] == material_base,
  ]
  
  dados_comparado <- dados_h1[
    dados_h1[[col_material]] == material_atual,
  ]
  
  grupo_ouro <- dados_ouro$log_valor_por_tonelada
  grupo_comparado <- dados_comparado$log_valor_por_tonelada
  
  grupo_ouro <- grupo_ouro[
    !is.na(grupo_ouro) &
      is.finite(grupo_ouro)
  ]
  
  grupo_comparado <- grupo_comparado[
    !is.na(grupo_comparado) &
      is.finite(grupo_comparado)
  ]
  
  if (length(grupo_ouro) < 2 | length(grupo_comparado) < 2) {
    cat(
      "Teste não executado para",
      material_base,
      "vs",
      material_atual,
      ": poucos registros válidos.\n"
    )
    next
  }
  
  hipotese_h0 <- paste(
    "H0: média do Ouro = média de",
    material_atual
  )
  
  hipotese_h1 <- paste(
    "H1: média do Ouro > média de",
    material_atual
  )
  
  teste <- t.test(
    grupo_ouro,
    grupo_comparado,
    alternative = "greater"
  )
  
  resultados_testes <- rbind(
    resultados_testes,
    data.frame(
      Comparacao = paste(material_base, "vs", material_atual),
      Material.Base = material_base,
      Material.Comparado = material_atual,
      Hipotese.Nula.H0 = hipotese_h0,
      Hipotese.Alternativa.H1 = hipotese_h1,
      N.Ouro = length(grupo_ouro),
      Media.Ouro.Log = mean(grupo_ouro),
      Desvio.Ouro.Log = sd(grupo_ouro),
      Media.Ouro.RS.Ton = mean(
        dados_ouro$valor_por_tonelada,
        na.rm = TRUE
      ),
      N.Comparado = length(grupo_comparado),
      Media.Comparado.Log = mean(grupo_comparado),
      Desvio.Comparado.Log = sd(grupo_comparado),
      Media.Comparado.RS.Ton = mean(
        dados_comparado$valor_por_tonelada,
        na.rm = TRUE
      ),
      Estatistica.t = as.numeric(teste$statistic),
      P.valor = teste$p.value,
      stringsAsFactors = FALSE
    )
  )
}

# ============================================================
# 11. Ajuste por múltiplas comparações
# ============================================================

resultados_testes$P.valor.ajustado <- p.adjust(
  resultados_testes$P.valor,
  method = "holm"
)

resultados_testes$Decisao <- ifelse(
  resultados_testes$P.valor.ajustado < alpha,
  "Rejeita H0",
  "Não rejeita H0"
)

resultados_testes$Interpretacao <- ifelse(
  resultados_testes$P.valor.ajustado < alpha,
  paste(
    "Há evidência de que o Ouro tem valor médio por tonelada maior que",
    resultados_testes$Material.Comparado
  ),
  paste(
    "Não há evidência suficiente de que o Ouro tem valor médio por tonelada maior que",
    resultados_testes$Material.Comparado
  )
)

# ============================================================
# 12. Arredondar valores
# ============================================================

resultados_testes$Media.Ouro.Log <- round(
  resultados_testes$Media.Ouro.Log,
  4
)

resultados_testes$Desvio.Ouro.Log <- round(
  resultados_testes$Desvio.Ouro.Log,
  4
)

resultados_testes$Media.Ouro.RS.Ton <- round(
  resultados_testes$Media.Ouro.RS.Ton,
  2
)

resultados_testes$Media.Comparado.Log <- round(
  resultados_testes$Media.Comparado.Log,
  4
)

resultados_testes$Desvio.Comparado.Log <- round(
  resultados_testes$Desvio.Comparado.Log,
  4
)

resultados_testes$Media.Comparado.RS.Ton <- round(
  resultados_testes$Media.Comparado.RS.Ton,
  2
)

resultados_testes$Estatistica.t <- round(
  resultados_testes$Estatistica.t,
  4
)

resultados_testes$P.valor <- round(
  resultados_testes$P.valor,
  6
)

resultados_testes$P.valor.ajustado <- round(
  resultados_testes$P.valor.ajustado,
  6
)

# Ordenar pelo menor p-valor ajustado
resultados_testes <- resultados_testes[
  order(resultados_testes$P.valor.ajustado),
]

# ============================================================
# 13. Exibir resultados
# ============================================================

cat("\n===== RESULTADOS DOS TESTES T: OURO VS CADA MATERIAL =====\n\n")

print(
  resultados_testes[
    ,
    c(
      "Comparacao",
      "N.Ouro",
      "Media.Ouro.Log",
      "Media.Ouro.RS.Ton",
      "N.Comparado",
      "Media.Comparado.Log",
      "Media.Comparado.RS.Ton",
      "Estatistica.t",
      "P.valor",
      "P.valor.ajustado",
      "Decisao"
    )
  ],
  row.names = FALSE
)

cat("\n===== HIPÓTESES TESTADAS =====\n\n")

for (i in 1:nrow(resultados_testes)) {
  cat("Comparação:", resultados_testes$Comparacao[i], "\n")
  cat(resultados_testes$Hipotese.Nula.H0[i], "\n")
  cat(resultados_testes$Hipotese.Alternativa.H1[i], "\n")
  cat("p-valor ajustado:", resultados_testes$P.valor.ajustado[i], "\n")
  cat("Decisão:", resultados_testes$Decisao[i], "\n\n")
}

cat("\n===== INTERPRETAÇÕES =====\n\n")

for (i in 1:nrow(resultados_testes)) {
  cat(resultados_testes$Interpretacao[i], "\n")
}