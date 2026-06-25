# ============================================================
# HIPÓTESE 3 - TESTES DE CORRELAÇÃO ESPECÍFICOS
#
# Teste 1: Ouro - Produção ROM x Quantidade Vendida
# Teste 2: Ouro - Quantidade Contida x Quantidade Vendida
# Teste 3: Carvão Mineral - Produção ROM x Quantidade Vendida
#
# Registro válido = registro com venda direta:
# Quantidade.Venda..t. > 0 e Valor.Venda..R.. > 0
#
# H0: rho = 0
# H1: rho > 0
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
col_contido <- "Quantidade.Contido"
col_venda <- "Quantidade.Venda..t."
col_valor_venda <- "Valor.Venda..R.."

# 2. Converter colunas numéricas
dados[[col_rom]] <- as.numeric(dados[[col_rom]])
dados[[col_contido]] <- as.numeric(dados[[col_contido]])
dados[[col_venda]] <- as.numeric(dados[[col_venda]])
dados[[col_valor_venda]] <- as.numeric(dados[[col_valor_venda]])

# ============================================================
# 3. Função para executar teste de correlação
# ============================================================

executar_teste_correlacao <- function(
    dados_base,
    material,
    coluna_x,
    coluna_y,
    nome_x,
    nome_y,
    nome_teste
) {
  
  # 3.1 Filtrar apenas o material analisado
  dados_material <- dados_base[
    dados_base[[col_material]] == material,
  ]
  
  total_antes <- nrow(dados_material)
  
  # 3.2 Filtrar registros válidos
  # Registro válido = registro com venda direta:
  # Quantidade de venda > 0 e Valor de venda > 0
  #
  # Além disso, a variável X do teste também precisa ser > 0.
  dados_teste <- dados_material[
    !is.na(dados_material[[coluna_x]]) &
      !is.na(dados_material[[coluna_y]]) &
      !is.na(dados_material[[col_valor_venda]]) &
      dados_material[[coluna_x]] > 0 &
      dados_material[[coluna_y]] > 0 &
      dados_material[[col_valor_venda]] > 0,
  ]
  
  total_depois <- nrow(dados_teste)
  
  cat("\n============================================================\n")
  cat(nome_teste, "\n")
  cat("============================================================\n\n")
  
  cat("Material analisado:", material, "\n")
  cat("Variável X:", nome_x, "\n")
  cat("Variável Y:", nome_y, "\n\n")
  
  cat("Critério de registro válido:\n")
  cat("Quantidade Vendida > 0 e Valor de Venda > 0\n")
  cat("Além disso,", nome_x, "> 0\n\n")
  
  cat("Hipóteses do teste:\n")
  cat("H0: rho = 0, não há correlação positiva entre", nome_x, "e", nome_y, "\n")
  cat("H1: rho > 0, há correlação positiva entre", nome_x, "e", nome_y, "\n\n")
  
  cat("Registros do material antes do filtro:", total_antes, "\n")
  cat("Registros válidos usados no teste:", total_depois, "\n\n")
  
  if (total_depois < 3) {
    cat("Teste não executado: menos de 3 registros válidos.\n")
    return(NULL)
  }
  
  # 3.3 Transformação logarítmica
  # Como os registros válidos são > 0, poderíamos usar log10(x).
  # Mantemos log10(x + 1) para estabilidade e coerência com códigos anteriores.
  dados_teste$log_x <- log10(dados_teste[[coluna_x]] + 1)
  dados_teste$log_y <- log10(dados_teste[[coluna_y]] + 1)
  
  dados_teste <- dados_teste[
    is.finite(dados_teste$log_x) &
      is.finite(dados_teste$log_y),
  ]
  
  if (nrow(dados_teste) < 3) {
    cat("Teste não executado: menos de 3 registros válidos após transformação logarítmica.\n")
    return(NULL)
  }
  
  # 3.4 Estatísticas descritivas
  cat("Resumo de", nome_x, "em log10(x + 1):\n")
  cat("Média:", round(mean(dados_teste$log_x), 4), "\n")
  cat("Desvio padrão:", round(sd(dados_teste$log_x), 4), "\n")
  cat("Mínimo:", round(min(dados_teste$log_x), 4), "\n")
  cat("Máximo:", round(max(dados_teste$log_x), 4), "\n\n")
  
  cat("Resumo de", nome_y, "em log10(x + 1):\n")
  cat("Média:", round(mean(dados_teste$log_y), 4), "\n")
  cat("Desvio padrão:", round(sd(dados_teste$log_y), 4), "\n")
  cat("Mínimo:", round(min(dados_teste$log_y), 4), "\n")
  cat("Máximo:", round(max(dados_teste$log_y), 4), "\n\n")
  
  # 3.5 Teste de correlação
  teste <- cor.test(
    dados_teste$log_x,
    dados_teste$log_y,
    method = "pearson",
    alternative = "greater"
  )
  
  cat("Resultado do teste:\n")
  print(teste)
  
  # 3.6 Decisão automática
  alpha <- 0.05
  
  cat("\nDecisão do teste:\n")
  
  if (teste$p.value < alpha) {
    cat("Como p-valor <", alpha, ", rejeitamos H0.\n")
    cat("Há evidência estatística de correlação positiva entre", nome_x, "e", nome_y, ".\n")
  } else {
    cat("Como p-valor >=", alpha, ", não rejeitamos H0.\n")
    cat("Não há evidência estatística suficiente para afirmar correlação positiva entre", nome_x, "e", nome_y, ".\n")
  }
  
  cat("\nInformações para o relatório:\n")
  cat("Coeficiente de correlação r:", round(as.numeric(teste$estimate), 4), "\n")
  cat("Estatística t:", round(as.numeric(teste$statistic), 4), "\n")
  cat("Graus de liberdade:", as.numeric(teste$parameter), "\n")
  cat("p-valor:", teste$p.value, "\n")
  
  # 3.7 Gráfico de dispersão
  plot(
    dados_teste$log_x,
    dados_teste$log_y,
    xlab = paste0("log10(", nome_x, " + 1)"),
    ylab = paste0("log10(", nome_y, " + 1)"),
    main = nome_teste,
    pch = 19
  )
  
  abline(
    lm(log_y ~ log_x, data = dados_teste),
    col = "red",
    lwd = 2
  )
  
  return(teste)
}

# ============================================================
# 4. Executar os três testes
# ============================================================

teste_ouro_rom_venda <- executar_teste_correlacao(
  dados_base = dados,
  material = "Ouro",
  coluna_x = col_rom,
  coluna_y = col_venda,
  nome_x = "Produção ROM",
  nome_y = "Quantidade Vendida",
  nome_teste = "Teste 1: Ouro - Produção ROM x Quantidade Vendida"
)

teste_ouro_contido_venda <- executar_teste_correlacao(
  dados_base = dados,
  material = "Ouro",
  coluna_x = col_contido,
  coluna_y = col_venda,
  nome_x = "Quantidade Contida",
  nome_y = "Quantidade Vendida",
  nome_teste = "Teste 2: Ouro - Quantidade Contida x Quantidade Vendida"
)

teste_carvao_rom_venda <- executar_teste_correlacao(
  dados_base = dados,
  material = "Carvão Mineral",
  coluna_x = col_rom,
  coluna_y = col_venda,
  nome_x = "Produção ROM",
  nome_y = "Quantidade Vendida",
  nome_teste = "Teste 3: Carvão Mineral - Produção ROM x Quantidade Vendida"
)