# ============================================================
# HIPÓTESE 4 - REGRESSÃO LINEAR
#
# Pergunta:
# A produção ROM do Ouro e do Carvão Mineral explica suas
# respectivas quantidades vendidas?
#
# Modelo 1: Ouro
# log10(Quantidade Vendida + 1) ~ log10(Produção ROM + 1)
#
# Modelo 2: Carvão Mineral
# log10(Quantidade Vendida + 1) ~ log10(Produção ROM + 1)
#
# Registro válido = registro com venda direta:
# Quantidade.Venda..t. > 0 e Valor.Venda..R.. > 0
#
# H0: beta1 = 0
# H1: beta1 > 0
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
col_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."

# 2. Converter colunas numéricas
dados[[col_rom]] <- as.numeric(dados[[col_rom]])
dados[[col_venda]] <- as.numeric(dados[[col_venda]])
dados[[col_valor_venda]] <- as.numeric(dados[[col_valor_venda]])

# ============================================================
# 3. Função para executar regressão linear por material
# ============================================================

executar_regressao_h4 <- function(
    dados_base,
    material,
    nome_teste
) {
  
  # 3.1 Filtrar apenas o material analisado
  dados_material <- dados_base[
    dados_base[[col_material]] == material,
  ]
  
  total_antes <- nrow(dados_material)
  
  # 3.2 Filtrar registros válidos
  # Registro válido = registro com venda direta:
  # Quantidade Vendida > 0 e Valor de Venda > 0.
  #
  # Além disso, Produção ROM também precisa existir e ser > 0,
  # pois será a variável explicativa do modelo.
  dados_teste <- dados_material[
    !is.na(dados_material[[col_rom]]) &
      !is.na(dados_material[[col_venda]]) &
      !is.na(dados_material[[col_valor_venda]]) &
      dados_material[[col_rom]] > 0 &
      dados_material[[col_venda]] > 0 &
      dados_material[[col_valor_venda]] > 0,
  ]
  
  total_depois <- nrow(dados_teste)
  
  cat("\n============================================================\n")
  cat(nome_teste, "\n")
  cat("============================================================\n\n")
  
  cat("Material analisado:", material, "\n")
  cat("Variável explicativa X: Produção ROM\n")
  cat("Variável resposta Y: Quantidade Vendida\n\n")
  
  cat("Critério de registro válido:\n")
  cat("Produção ROM > 0, Quantidade Vendida > 0 e Valor de Venda > 0\n\n")
  
  cat("Hipóteses do teste:\n")
  cat("H0: beta1 = 0, a Produção ROM não explica a Quantidade Vendida\n")
  cat("H1: beta1 > 0, a Produção ROM explica positivamente a Quantidade Vendida\n\n")
  
  cat("Registros do material antes do filtro:", total_antes, "\n")
  cat("Registros válidos usados no modelo:", total_depois, "\n\n")
  
  if (total_depois < 3) {
    cat("Modelo não executado: menos de 3 registros válidos.\n")
    return(NULL)
  }
  
  # 3.3 Criar variáveis logarítmicas
  # Usamos log10(x + 1) para reduzir a diferença de escala
  # e manter coerência com as análises anteriores.
  dados_teste$log_rom <- log10(dados_teste[[col_rom]] + 1)
  dados_teste$log_venda <- log10(dados_teste[[col_venda]] + 1)
  
  dados_teste <- dados_teste[
    is.finite(dados_teste$log_rom) &
      is.finite(dados_teste$log_venda),
  ]
  
  if (nrow(dados_teste) < 3) {
    cat("Modelo não executado: menos de 3 registros válidos após transformação logarítmica.\n")
    return(NULL)
  }
  
  # 3.4 Estatísticas descritivas
  cat("Resumo de Produção ROM em log10(x + 1):\n")
  cat("Média:", round(mean(dados_teste$log_rom), 4), "\n")
  cat("Desvio padrão:", round(sd(dados_teste$log_rom), 4), "\n")
  cat("Mínimo:", round(min(dados_teste$log_rom), 4), "\n")
  cat("Máximo:", round(max(dados_teste$log_rom), 4), "\n\n")
  
  cat("Resumo de Quantidade Vendida em log10(x + 1):\n")
  cat("Média:", round(mean(dados_teste$log_venda), 4), "\n")
  cat("Desvio padrão:", round(sd(dados_teste$log_venda), 4), "\n")
  cat("Mínimo:", round(min(dados_teste$log_venda), 4), "\n")
  cat("Máximo:", round(max(dados_teste$log_venda), 4), "\n\n")
  
  # 3.5 Ajustar modelo de regressão linear
  modelo <- lm(
    log_venda ~ log_rom,
    data = dados_teste
  )
  
  resumo <- summary(modelo)
  
  cat("Resultado completo do modelo:\n")
  print(resumo)
  
  # 3.6 Extrair informações principais
  beta0 <- coef(modelo)[1]
  beta1 <- coef(modelo)[2]
  
  erro_padrao_beta1 <- resumo$coefficients["log_rom", "Std. Error"]
  t_beta1 <- resumo$coefficients["log_rom", "t value"]
  p_valor_bilateral <- resumo$coefficients["log_rom", "Pr(>|t|)"]
  
  # Como summary(lm) dá p-valor bilateral,
  # fazemos ajuste manual para hipótese unilateral à direita.
  if (beta1 > 0) {
    p_valor_unilateral <- p_valor_bilateral / 2
  } else {
    p_valor_unilateral <- 1 - (p_valor_bilateral / 2)
  }
  
  r2 <- resumo$r.squared
  r2_ajustado <- resumo$adj.r.squared
  
  cat("\nInformações para o relatório:\n")
  cat("Intercepto beta0:", round(beta0, 4), "\n")
  cat("Coeficiente beta1:", round(beta1, 4), "\n")
  cat("Erro padrão de beta1:", round(erro_padrao_beta1, 4), "\n")
  cat("Estatística t de beta1:", round(t_beta1, 4), "\n")
  cat("p-valor bilateral de beta1:", p_valor_bilateral, "\n")
  cat("p-valor unilateral à direita de beta1:", p_valor_unilateral, "\n")
  cat("R²:", round(r2, 4), "\n")
  cat("R² ajustado:", round(r2_ajustado, 4), "\n\n")
  
  # 3.7 Decisão automática
  alpha <- 0.05
  
  cat("Decisão do teste:\n")
  
  if (p_valor_unilateral < alpha & beta1 > 0) {
    cat("Como p-valor unilateral <", alpha, "e beta1 é positivo, rejeitamos H0.\n")
    cat("Há evidência estatística de que a Produção ROM explica positivamente a Quantidade Vendida de", material, ".\n")
  } else {
    cat("Como p-valor unilateral >=", alpha, "ou beta1 não é positivo, não rejeitamos H0.\n")
    cat("Não há evidência estatística suficiente para afirmar que a Produção ROM explica positivamente a Quantidade Vendida de", material, ".\n")
  }
  
  # 3.8 Gráfico de dispersão com reta de regressão
  plot(
    dados_teste$log_rom,
    dados_teste$log_venda,
    xlab = "log10(Produção ROM + 1)",
    ylab = "log10(Quantidade Vendida + 1)",
    main = nome_teste,
    pch = 19
  )
  
  abline(
    modelo,
    col = "red",
    lwd = 2
  )
  
  return(modelo)
}

# ============================================================
# 4. Executar os modelos da Hipótese 4
# ============================================================

modelo_h4_ouro <- executar_regressao_h4(
  dados_base = dados,
  material = "Ouro",
  nome_teste = "H4a: Ouro - Produção ROM explica Quantidade Vendida?"
)

modelo_h4_carvao <- executar_regressao_h4(
  dados_base = dados,
  material = "Carvão Mineral",
  nome_teste = "H4b: Carvão Mineral - Produção ROM explica Quantidade Vendida?"
)