# ============================================================
# DESCRIÇÃO DOS DADOS COM ESTIMATIVAS PONTUAIS E INTERVALARES
#
# Item d:
# Fazer uma breve descrição dos dados, calculando estatísticas
# descritivas, utilizando estimativas pontuais e intervalares
# especialmente para média e proporção, quando for o caso.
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
col_contido <- "Quantidade.Contido"
col_qtd_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."

# 3. Converter colunas numéricas
dados[[col_rom]] <- as.numeric(dados[[col_rom]])
dados[[col_contido]] <- as.numeric(dados[[col_contido]])
dados[[col_qtd_venda]] <- as.numeric(dados[[col_qtd_venda]])
dados[[col_valor_venda]] <- as.numeric(dados[[col_valor_venda]])

# 4. Materiais selecionados
materiais <- c(
  "Carvão Mineral",
  "Cobre",
  "Diamante",
  "Ferro",
  "Ouro",
  "Turfa"
)

dados_sel <- dados[
  dados[[col_material]] %in% materiais,
]

# ============================================================
# 5. Criar variável de venda direta
# Venda direta = Quantidade Vendida > 0 e Valor de Venda > 0
# ============================================================

dados_sel$venda_direta <- !is.na(dados_sel[[col_qtd_venda]]) &
  !is.na(dados_sel[[col_valor_venda]]) &
  dados_sel[[col_qtd_venda]] > 0 &
  dados_sel[[col_valor_venda]] > 0

# ============================================================
# 6. Função para IC da média
# ============================================================

calcular_ic_media <- function(vetor) {
  vetor <- vetor[!is.na(vetor)]
  
  if (length(vetor) < 2) {
    return(c(
      media = NA,
      desvio = NA,
      n = length(vetor),
      ic_inferior = NA,
      ic_superior = NA
    ))
  }
  
  teste <- t.test(vetor, conf.level = 0.95)
  
  return(c(
    media = mean(vetor),
    desvio = sd(vetor),
    n = length(vetor),
    ic_inferior = teste$conf.int[1],
    ic_superior = teste$conf.int[2]
  ))
}

# ============================================================
# 7. Função para IC da proporção
# ============================================================

calcular_ic_proporcao <- function(sucessos, total) {
  if (total == 0) {
    return(c(
      sucessos = sucessos,
      total = total,
      proporcao = NA,
      ic_inferior = NA,
      ic_superior = NA
    ))
  }
  
  teste <- prop.test(
    x = sucessos,
    n = total,
    conf.level = 0.95,
    correct = FALSE
  )
  
  return(c(
    sucessos = sucessos,
    total = total,
    proporcao = sucessos / total,
    ic_inferior = teste$conf.int[1],
    ic_superior = teste$conf.int[2]
  ))
}

# ============================================================
# 8. Tabela 1: médias e IC 95% para variáveis quantitativas
# Usando apenas registros de venda direta
# ============================================================

dados_venda_direta <- dados_sel[
  dados_sel$venda_direta == TRUE,
]

variaveis_quantitativas <- list(
  "Produção ROM (t)" = col_rom,
  "Quantidade Vendida (t)" = col_qtd_venda,
  "Valor de Venda (R$)" = col_valor_venda
)

tabela_medias <- data.frame(
  Variavel = character(),
  Media = numeric(),
  Desvio_Padrao = numeric(),
  N = numeric(),
  IC_95_Inferior = numeric(),
  IC_95_Superior = numeric(),
  stringsAsFactors = FALSE
)

for (nome_variavel in names(variaveis_quantitativas)) {
  coluna <- variaveis_quantitativas[[nome_variavel]]
  
  resultado <- calcular_ic_media(
    dados_venda_direta[[coluna]]
  )
  
  tabela_medias <- rbind(
    tabela_medias,
    data.frame(
      Variavel = nome_variavel,
      Media = resultado["media"],
      Desvio_Padrao = resultado["desvio"],
      N = resultado["n"],
      IC_95_Inferior = resultado["ic_inferior"],
      IC_95_Superior = resultado["ic_superior"],
      stringsAsFactors = FALSE
    )
  )
}

# ============================================================
# 9. Tabela 2: média e IC 95% por material
# Para valor médio por tonelada vendida
# ============================================================

dados_venda_direta$valor_por_tonelada <- dados_venda_direta[[col_valor_venda]] /
  dados_venda_direta[[col_qtd_venda]]

tabela_valor_tonelada_material <- data.frame(
  Material = character(),
  Media_Valor_Por_Tonelada = numeric(),
  Desvio_Padrao = numeric(),
  N = numeric(),
  IC_95_Inferior = numeric(),
  IC_95_Superior = numeric(),
  stringsAsFactors = FALSE
)

for (material in materiais) {
  dados_material <- dados_venda_direta[
    dados_venda_direta[[col_material]] == material &
      !is.na(dados_venda_direta$valor_por_tonelada) &
      is.finite(dados_venda_direta$valor_por_tonelada),
  ]
  
  resultado <- calcular_ic_media(
    dados_material$valor_por_tonelada
  )
  
  tabela_valor_tonelada_material <- rbind(
    tabela_valor_tonelada_material,
    data.frame(
      Material = material,
      Media_Valor_Por_Tonelada = resultado["media"],
      Desvio_Padrao = resultado["desvio"],
      N = resultado["n"],
      IC_95_Inferior = resultado["ic_inferior"],
      IC_95_Superior = resultado["ic_superior"],
      stringsAsFactors = FALSE
    )
  )
}

# ============================================================
# 10. Tabela 3: proporção de venda direta por material
# ============================================================

tabela_proporcoes <- data.frame(
  Material = character(),
  Vendas_Diretas = numeric(),
  Total_Registros = numeric(),
  Proporcao = numeric(),
  IC_95_Inferior = numeric(),
  IC_95_Superior = numeric(),
  stringsAsFactors = FALSE
)

for (material in materiais) {
  dados_material <- dados_sel[
    dados_sel[[col_material]] == material,
  ]
  
  sucessos <- sum(dados_material$venda_direta, na.rm = TRUE)
  total <- nrow(dados_material)
  
  resultado <- calcular_ic_proporcao(
    sucessos = sucessos,
    total = total
  )
  
  tabela_proporcoes <- rbind(
    tabela_proporcoes,
    data.frame(
      Material = material,
      Vendas_Diretas = resultado["sucessos"],
      Total_Registros = resultado["total"],
      Proporcao = resultado["proporcao"],
      IC_95_Inferior = resultado["ic_inferior"],
      IC_95_Superior = resultado["ic_superior"],
      stringsAsFactors = FALSE
    )
  )
}

# ============================================================
# 11. Arredondar valores para exibição
# ============================================================

tabela_medias$Media <- round(tabela_medias$Media, 2)
tabela_medias$Desvio_Padrao <- round(tabela_medias$Desvio_Padrao, 2)
tabela_medias$IC_95_Inferior <- round(tabela_medias$IC_95_Inferior, 2)
tabela_medias$IC_95_Superior <- round(tabela_medias$IC_95_Superior, 2)

tabela_valor_tonelada_material$Media_Valor_Por_Tonelada <- round(
  tabela_valor_tonelada_material$Media_Valor_Por_Tonelada,
  2
)

tabela_valor_tonelada_material$Desvio_Padrao <- round(
  tabela_valor_tonelada_material$Desvio_Padrao,
  2
)

tabela_valor_tonelada_material$IC_95_Inferior <- round(
  tabela_valor_tonelada_material$IC_95_Inferior,
  2
)

tabela_valor_tonelada_material$IC_95_Superior <- round(
  tabela_valor_tonelada_material$IC_95_Superior,
  2
)

tabela_proporcoes$Proporcao <- round(tabela_proporcoes$Proporcao, 4)
tabela_proporcoes$IC_95_Inferior <- round(tabela_proporcoes$IC_95_Inferior, 4)
tabela_proporcoes$IC_95_Superior <- round(tabela_proporcoes$IC_95_Superior, 4)

# ============================================================
# 12. Exibir no terminal
# ============================================================

cat("\n===== TABELA 1: ESTIMATIVAS DE MÉDIA COM IC 95% =====\n")
cat("Base: registros dos materiais selecionados com venda direta\n\n")
print(tabela_medias, row.names = FALSE)

cat("\n===== TABELA 2: VALOR MÉDIO POR TONELADA COM IC 95% POR MATERIAL =====\n")
cat("Base: registros com venda direta\n\n")
print(tabela_valor_tonelada_material, row.names = FALSE)

cat("\n===== TABELA 3: PROPORÇÃO DE VENDA DIRETA COM IC 95% POR MATERIAL =====\n\n")
print(tabela_proporcoes, row.names = FALSE)

cat("\n===== RESUMO GERAL =====\n\n")
cat("Total de registros dos materiais selecionados:", nrow(dados_sel), "\n")
cat("Total de registros com venda direta:", nrow(dados_venda_direta), "\n")
cat("Proporção geral de venda direta:", round(nrow(dados_venda_direta) / nrow(dados_sel), 4), "\n")