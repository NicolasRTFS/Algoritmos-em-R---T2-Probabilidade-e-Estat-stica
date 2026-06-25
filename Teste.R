# ============================================================
# ANÁLISE DOS MATERIAIS SELECIONADOS
# Materiais: Carvão Mineral, Cobre, Diamante, Ferro, Ouro e Turfa
# ============================================================

# 1. Carregar a base
dados <- read.csv(
  "Producao_Bruta.csv",
  sep = ",",
  dec = ",",
  fileEncoding = "latin1",
  stringsAsFactors = FALSE
)

# 2. Definir nomes das colunas usadas
col_material <- "Substância.Mineral"
col_classe <- "Classe.Substância"

col_rom <- "Quantidade.Produção...Minério.ROM..t."
col_qtd_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."

col_qtd_contido <- "Quantidade.Contido"
col_unidade_contido <- "Unidade.de.Medida...Contido"

# 3. Materiais analisados
materiais_selecionados <- c(
  "Carvão Mineral",
  "Cobre",
  "Diamante",
  "Ferro",
  "Ouro",
  "Turfa"
)

# 4. Filtrar apenas os materiais desejados
dados_filtrados <- dados[
  dados[[col_material]] %in% materiais_selecionados,
]

# 5. Converter colunas numéricas
dados_filtrados[[col_rom]] <- as.numeric(dados_filtrados[[col_rom]])
dados_filtrados[[col_qtd_venda]] <- as.numeric(dados_filtrados[[col_qtd_venda]])
dados_filtrados[[col_valor_venda]] <- as.numeric(dados_filtrados[[col_valor_venda]])
dados_filtrados[[col_qtd_contido]] <- as.numeric(dados_filtrados[[col_qtd_contido]])

# 6. Remover registros inválidos para as tabelas principais
# Mantém apenas registros com quantidade vendida > 0 e valor de venda > 0
dados_validos <- dados_filtrados[
  !is.na(dados_filtrados[[col_qtd_venda]]) &
    !is.na(dados_filtrados[[col_valor_venda]]) &
    dados_filtrados[[col_qtd_venda]] > 0 &
    dados_filtrados[[col_valor_venda]] > 0,
]

# 7. Contar quantidade total de registros válidos
quantidade_dados_validos <- nrow(dados_validos)

# 8. Somar quantidade vendida e valor de venda por material
soma_por_material <- aggregate(
  cbind(
    Quantidade.Venda = dados_validos[[col_qtd_venda]],
    Valor.Venda = dados_validos[[col_valor_venda]]
  ) ~ Substancia,
  data = data.frame(
    Substancia = dados_validos[[col_material]],
    Quantidade.Venda = dados_validos[[col_qtd_venda]],
    Valor.Venda = dados_validos[[col_valor_venda]]
  ),
  FUN = sum,
  na.rm = TRUE
)

# 9. Calcular média de quantidade vendida e média de valor de venda por material
media_por_material <- aggregate(
  cbind(
    Quantidade.Venda = dados_validos[[col_qtd_venda]],
    Valor.Venda = dados_validos[[col_valor_venda]]
  ) ~ Substancia,
  data = data.frame(
    Substancia = dados_validos[[col_material]],
    Quantidade.Venda = dados_validos[[col_qtd_venda]],
    Valor.Venda = dados_validos[[col_valor_venda]]
  ),
  FUN = mean,
  na.rm = TRUE
)

# 10. Contar registros válidos por material
contagem_por_material <- aggregate(
  Quantidade.Venda ~ Substancia,
  data = data.frame(
    Substancia = dados_validos[[col_material]],
    Quantidade.Venda = dados_validos[[col_qtd_venda]]
  ),
  FUN = length
)

names(contagem_por_material) <- c(
  "Substancia",
  "Registros.Validos"
)

# 11. Montar tabela-base das três primeiras análises
resultado <- data.frame(
  Material = soma_por_material$Substancia,
  
  Quantidade.Total.Vendida = soma_por_material$Quantidade.Venda,
  Valor.Total.Venda = soma_por_material$Valor.Venda,
  
  Media.Quantidade.Vendida = media_por_material$Quantidade.Venda,
  Media.Valor.Venda = media_por_material$Valor.Venda,
  
  Registros.Validos = contagem_por_material$Registros.Validos
)

# 12. Calcular valor médio por tonelada vendida
resultado$Valor.Medio.Por.Tonelada <-
  resultado$Valor.Total.Venda / resultado$Quantidade.Total.Vendida

# 13. Tabela 1: valor médio por tonelada vendida
tabela_valor_medio_tonelada <- resultado[
  order(resultado$Valor.Medio.Por.Tonelada, decreasing = TRUE),
  c(
    "Material",
    "Valor.Medio.Por.Tonelada"
  )
]

# 14. Tabela 2: média de quantidade vendida por registro válido
tabela_media_quantidade_vendida <- resultado[
  order(resultado$Media.Quantidade.Vendida, decreasing = TRUE),
  c(
    "Material",
    "Media.Quantidade.Vendida"
  )
]

# 15. Tabela 3: média de valor de venda por registro válido
tabela_media_valor_venda <- resultado[
  order(resultado$Media.Valor.Venda, decreasing = TRUE),
  c(
    "Material",
    "Media.Valor.Venda"
  )
]

# ============================================================
# TABELA 4
# Metálicos: valor médio / quantidade contida média
# Não metálicos: valor médio / produção ROM média
# ============================================================

# 16. Criar base específica para a Tabela 4
dados_tabela4 <- dados_filtrados[
  !is.na(dados_filtrados[[col_valor_venda]]) &
    dados_filtrados[[col_valor_venda]] > 0,
]

# - Metálicos usam Quantidade Contida
# - Gemas e Diamantes também usam Quantidade Contida
# - Demais classes usam Produção ROM
classes_que_usam_contido <- c(
  "Metálicos",
  "Gemas e Diamantes"
)

dados_tabela4$Quantidade.Referencia <- ifelse(
  dados_tabela4[[col_classe]] %in% classes_que_usam_contido,
  dados_tabela4[[col_qtd_contido]],
  dados_tabela4[[col_rom]]
)

# 18. Criar uma coluna indicando qual referência foi usada
dados_tabela4$Tipo.Referencia <- ifelse(
  dados_tabela4[[col_classe]] %in% classes_que_usam_contido,
  "Quantidade contida",
  "Produção ROM"
)

# 19. Remover registros inválidos da Tabela 4
dados_tabela4 <- dados_tabela4[
  !is.na(dados_tabela4$Quantidade.Referencia) &
    dados_tabela4$Quantidade.Referencia > 0,
]

# 20. Calcular médias para a Tabela 4
media_tabela4 <- aggregate(
  cbind(
    Media.Valor.Venda = dados_tabela4[[col_valor_venda]],
    Media.Quantidade.Referencia = dados_tabela4$Quantidade.Referencia
  ) ~ Material + Classe + Tipo.Referencia,
  data = data.frame(
    Material = dados_tabela4[[col_material]],
    Classe = dados_tabela4[[col_classe]],
    Tipo.Referencia = dados_tabela4$Tipo.Referencia,
    Media.Valor.Venda = dados_tabela4[[col_valor_venda]],
    Media.Quantidade.Referencia = dados_tabela4$Quantidade.Referencia
  ),
  FUN = mean,
  na.rm = TRUE
)

# 21. Calcular valor médio por quantidade de referência
media_tabela4$Valor.Medio.Por.Referencia <-
  media_tabela4$Media.Valor.Venda / media_tabela4$Media.Quantidade.Referencia

# 22. Montar Tabela 4
tabela_valor_por_referencia <- media_tabela4[
  order(media_tabela4$Valor.Medio.Por.Referencia, decreasing = TRUE),
  c(
    "Material",
    "Classe",
    "Tipo.Referencia",
    "Valor.Medio.Por.Referencia"
  )
]

# 23. Arredondar valores
tabela_valor_medio_tonelada$Valor.Medio.Por.Tonelada <- round(
  tabela_valor_medio_tonelada$Valor.Medio.Por.Tonelada,
  2
)

tabela_media_quantidade_vendida$Media.Quantidade.Vendida <- round(
  tabela_media_quantidade_vendida$Media.Quantidade.Vendida,
  2
)

tabela_media_valor_venda$Media.Valor.Venda <- round(
  tabela_media_valor_venda$Media.Valor.Venda,
  2
)

tabela_valor_por_referencia$Valor.Medio.Por.Referencia <- round(
  tabela_valor_por_referencia$Valor.Medio.Por.Referencia,
  2
)

# 24. Renomear colunas para saída
names(tabela_valor_medio_tonelada) <- c(
  "Material",
  "Valor médio por tonelada vendida (R$/t)"
)

names(tabela_media_quantidade_vendida) <- c(
  "Material",
  "Média de quantidade vendida por registro válido (t)"
)

names(tabela_media_valor_venda) <- c(
  "Material",
  "Média de valor de venda por registro válido (R$)"
)

names(tabela_valor_por_referencia) <- c(
  "Material",
  "Classe",
  "Referência usada",
  "Valor médio por referência (R$/unidade)"
)

# 25. Tabela de registros válidos por material
tabela_registros_validos <- resultado[
  order(resultado$Registros.Validos, decreasing = TRUE),
  c(
    "Material",
    "Registros.Validos"
  )
]

names(tabela_registros_validos) <- c(
  "Material",
  "Registros válidos"
)

# ============================================================
# PRINTS NO TERMINAL
# ============================================================

cat("\n===== TABELA 1: VALOR MÉDIO POR TONELADA VENDIDA =====\n\n")
print(
  tabela_valor_medio_tonelada,
  row.names = FALSE
)

cat("\n===== TABELA 2: MÉDIA DE QUANTIDADE VENDIDA POR REGISTRO VÁLIDO =====\n\n")
print(
  tabela_media_quantidade_vendida,
  row.names = FALSE
)

cat("\n===== TABELA 3: MÉDIA DE VALOR DE VENDA POR REGISTRO VÁLIDO =====\n\n")
print(
  tabela_media_valor_venda,
  row.names = FALSE
)

cat("\n===== TABELA 4: VALOR MÉDIO POR QUANTIDADE CONTIDA OU PRODUÇÃO ROM =====\n\n")
print(
  tabela_valor_por_referencia,
  row.names = FALSE
)

cat("\n===== REGISTROS VÁLIDOS POR MATERIAL =====\n\n")
print(
  tabela_registros_validos,
  row.names = FALSE
)

cat("\n===== CONCLUSÕES =====\n\n")

cat(
  "Material com maior valor médio por tonelada vendida:",
  tabela_valor_medio_tonelada$Material[1],
  "\n"
)

cat(
  "Valor médio por tonelada vendida: R$",
  tabela_valor_medio_tonelada$`Valor médio por tonelada vendida (R$/t)`[1],
  "\n\n"
)

cat(
  "Material com maior média de quantidade vendida por registro válido:",
  tabela_media_quantidade_vendida$Material[1],
  "\n"
)

cat(
  "Média de quantidade vendida:",
  tabela_media_quantidade_vendida$`Média de quantidade vendida por registro válido (t)`[1],
  "t\n\n"
)

cat(
  "Material com maior média de valor de venda por registro válido:",
  tabela_media_valor_venda$Material[1],
  "\n"
)

cat(
  "Média de valor de venda: R$",
  tabela_media_valor_venda$`Média de valor de venda por registro válido (R$)`[1],
  "\n\n"
)

cat(
  "Material com maior valor médio por referência da Tabela 4:",
  tabela_valor_por_referencia$Material[1],
  "\n"
)

cat(
  "Referência usada:",
  tabela_valor_por_referencia$`Referência usada`[1],
  "\n"
)

cat(
  "Valor médio por referência: R$",
  tabela_valor_por_referencia$`Valor médio por referência (R$/unidade)`[1],
  "\n\n"
)

cat(
  "Quantidade total de registros válidos utilizados nas tabelas principais:",
  quantidade_dados_validos,
  "\n"
)