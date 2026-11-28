# Trabalho-de-An-lise-de-Dados-
# ============================================================
# EXAME NORMAL DE ANALISE DE DADOS - UEM 2026
# TEMA: ANALISE DOS FACTORES ASSOCIADOS AO ESTADO VACINAL
# DAS CRIANCAS COM MENOS DE UM ANO DE IDADE EM MOCAMBIQUE
# ============================================================


# ============================================================
# 1. INSTALACAO E CARREGAMENTO DOS PACOTES
# ============================================================

pacotes <- c(
  "tidyverse",
  "survey",
  "MASS",
  "broom",
  "car",
  "dplyr",
  "pROC",
  "ResourceSelection"
)

novos <- pacotes[
  !pacotes %in% installed.packages()[, "Package"]
]

if(length(novos) > 0){
  install.packages(novos)
}

library(tidyverse)
library(survey)
library(MASS)
library(broom)
library(car)
library(dplyr)
library(pROC)
library(ResourceSelection)

options(survey.lonely.psu = "adjust")


# ============================================================
# 2. IMPORTACAO DOS DADOS
# ============================================================

dados <- read.csv(
  "C:/Users/asus/Downloads/dados_criancas_menores_1ano.csv",
  header = TRUE,
  sep = ",",
  na.strings = c("", "NA"),
  check.names = FALSE
)

dicionario <- read.csv(
  "C:/Users/asus/Downloads/dicionario_variaveis.csv"
)

dim(dados)
head(dados)
str(dados)
names(dados)

View(dicionario)


# ============================================================
# 3. VERIFICACAO DA QUALIDADE DOS DADOS
# ============================================================

# Valores omissos
colSums(is.na(dados))

# Percentagem de valores omissos
round(colMeans(is.na(dados)) * 100, 2)

# Observacoes duplicadas
sum(duplicated(dados))

# Verificacao dos codigos das variaveis
table(dados$M14, useNA = "ifany")
table(dados$M15, useNA = "ifany")
table(dados$M70, useNA = "ifany")
table(dados$V717, useNA = "ifany")

# Verificacao das vacinas
vacinas <- c(
  "H2", "H3", "H5", "H7",
  "H4", "H6", "H8", "H9"
)

lapply(
  dados[, vacinas, drop = FALSE],
  table,
  useNA = "ifany"
)


# ============================================================
# 4. CONSTRUCAO DA VARIAVEL DEPENDENTE
# ============================================================

# Codigos 1, 2 e 3 = dose recebida
# Codigo 0 = dose nao recebida
# Codigos 8 e outros desconhecidos = NA

dados <- dados %>%
  mutate(
    across(
      all_of(vacinas),
      ~ ifelse(
        .x %in% c(0, 1, 2, 3),
        as.numeric(.x),
        NA_real_
      )
    )
  )

# Calculo do numero de doses recebidas

dados <- dados %>%
  mutate(
    total_doses = ifelse(
      rowSums(is.na(across(all_of(vacinas)))) == 0,
      rowSums(
        across(
          all_of(vacinas),
          ~ .x %in% c(1, 2, 3)
        )
      ),
      NA_real_
    ),
    
    estado_vacinal = case_when(
      total_doses == 8 ~ 1,
      total_doses < 8 & !is.na(total_doses) ~ 0,
      TRUE ~ NA_real_
    ),
    
    estado_vacinal = factor(
      estado_vacinal,
      levels = c(0, 1),
      labels = c(
        "Parcialmente vacinada",
        "Completamente vacinada"
      )
    )
  )

# Distribuicao do estado vacinal

table(dados$estado_vacinal, useNA = "ifany")

round(
  prop.table(table(dados$estado_vacinal)) * 100,
  2
)

# Distribuicao do numero de doses
table(dados$total_doses, useNA = "ifany")

# Criar variavel binaria
dados <- dados %>%
  mutate(
    estado_bin = case_when(
      estado_vacinal == "Completamente vacinada" ~ 1,
      estado_vacinal == "Parcialmente vacinada" ~ 0,
      TRUE ~ NA_real_
    )
  )


# ============================================================
# 5. PREPARACAO DAS VARIAVEIS INDEPENDENTES
# ============================================================

dados <- dados %>%
  mutate(
    
    # Sexo da crianca
    sexo_crianca = factor(
      B4,
      levels = c(1, 2),
      labels = c("Masculino", "Feminino")
    ),
    
    # Area de residencia
    residencia = factor(
      V025,
      levels = c(1, 2),
      labels = c("Urbana", "Rural")
    ),
    
    # Escolaridade da mae
    escolaridade_mae = factor(
      V106,
      levels = c(0, 1, 2, 3),
      labels = c(
        "Sem escolaridade",
        "Primario",
        "Secundario",
        "Superior"
      )
    ),
    
    # Idade da mae
    idade_mae = factor(
      V013,
      levels = 1:7,
      labels = c(
        "15-19 anos",
        "20-24 anos",
        "25-29 anos",
        "30-34 anos",
        "35-39 anos",
        "40-44 anos",
        "45-49 anos"
      )
    ),
    
    # Consultas pre-natais
    consultas_prenatais = case_when(
      M14 == 98 ~ NA_real_,
      TRUE ~ as.numeric(M14)
    ),
    
    # Consulta pos-natal
    consulta_posnatal = case_when(
      M70 == 1 ~ "Sim",
      M70 == 0 ~ "Nao",
      TRUE ~ NA_character_
    ),
    
    consulta_posnatal = factor(
      consulta_posnatal,
      levels = c("Nao", "Sim")
    ),
    
    # Local do parto
    local_parto = case_when(
      M15 %in% c(11, 12) ~ "Casa",
      M15 %in% c(21, 22, 23, 24, 31, 36) ~
        "Unidade sanitaria",
      TRUE ~ NA_character_
    ),
    
    local_parto = factor(
      local_parto,
      levels = c("Casa", "Unidade sanitaria")
    ),
    
    # Religiao
    religiao = case_when(
      V130 == 1 ~ "Catolica",
      V130 == 2 ~ "Protestante",
      V130 == 3 ~ "Islamica",
      V130 %in% c(4, 5, 6, 96) ~ "Outra",
      TRUE ~ NA_character_
    ),
    
    religiao = factor(religiao),
    
    # Numero de criancas menores de cinco anos
    num_criancas = as.numeric(V137),
    
    # Indice de riqueza
    riqueza = factor(
      V190,
      levels = 1:5,
      labels = c(
        "Mais pobre",
        "Segundo nivel",
        "Nivel intermedio",
        "Quarto nivel",
        "Mais rico"
      )
    ),
    
    # Estado civil
    estado_civil = factor(V501),
    
    # Ocupacao da mae
    ocupacao_mae = case_when(
      V717 == 0 ~ "Sem ocupacao",
      V717 %in% 1:9 ~ "Com ocupacao",
      TRUE ~ NA_character_
    ),
    
    ocupacao_mae = factor(ocupacao_mae),
    
    # Ocupacao do parceiro
    ocupacao_parceiro = case_when(
      V705 == 0 ~ "Sem ocupacao",
      V705 %in% 1:9 ~ "Com ocupacao",
      TRUE ~ NA_character_
    ),
    
    ocupacao_parceiro = factor(ocupacao_parceiro),
    
    # Exposicao aos meios de comunicacao
    exposicao_media = case_when(
      V157 %in% 1:3 |
        V158 %in% 1:3 |
        V159 %in% 1:3 ~ 1,
      
      V157 == 0 &
        V158 == 0 &
        V159 == 0 ~ 0,
      
      TRUE ~ NA_real_
    ),
    
    exposicao_media = factor(
      exposicao_media,
      levels = c(0, 1),
      labels = c("Nao exposta", "Exposta")
    ),
    
    # Peso amostral
    peso = V005 / 1000000
  )


# ============================================================
# 6. CATEGORIZACAO DAS CONSULTAS PRE-NATAIS
# ============================================================

dados <- dados %>%
  mutate(
    consultas_cat = case_when(
      is.na(consultas_prenatais) ~ NA_character_,
      consultas_prenatais == 0 ~ "Nenhuma",
      consultas_prenatais %in% 1:3 ~ "1 a 3 consultas",
      consultas_prenatais >= 4 &
        consultas_prenatais < 98 ~ "4 ou mais consultas",
      TRUE ~ NA_character_
    ),
    
    consultas_cat = factor(
      consultas_cat,
      levels = c(
        "Nenhuma",
        "1 a 3 consultas",
        "4 ou mais consultas"
      )
    )
  )


# ============================================================
# 7. CONSTRUCAO DA BASE DE ANALISE
# ============================================================

base <- dados %>%
  dplyr::select(
    CASEID,
    BIDX,
    estado_vacinal,
    estado_bin,
    sexo_crianca,
    residencia,
    escolaridade_mae,
    idade_mae,
    consultas_prenatais,
    consultas_cat,
    consulta_posnatal,
    local_parto,
    religiao,
    num_criancas,
    riqueza,
    estado_civil,
    ocupacao_mae,
    ocupacao_parceiro,
    exposicao_media,
    peso,
    V005,
    V021,
    V022
  )

dim(base)
str(base)

# Valores omissos na base
colSums(is.na(base))


# ============================================================
# 8. ANALISE DOS VALORES OMISSOS
# ============================================================

resumo_na <- data.frame(
  Variavel = names(base),
  Quantidade_NA = colSums(is.na(base)),
  Percentagem_NA = round(
    colMeans(is.na(base)) * 100,
    2
  )
)

resumo_na <- resumo_na %>%
  filter(Quantidade_NA > 0) %>%
  arrange(desc(Quantidade_NA))

print(resumo_na)

# Variaveis utilizadas nos modelos
variaveis_modelo <- c(
  "sexo_crianca",
  "residencia",
  "escolaridade_mae",
  "idade_mae",
  "consultas_cat",
  "consulta_posnatal",
  "local_parto",
  "religiao",
  "num_criancas",
  "riqueza",
  "estado_civil",
  "ocupacao_mae",
  "exposicao_media"
)

# Identificar observacoes com valores omissos
linhas_na <- base %>%
  mutate(linha = row_number()) %>%
  filter(
    !complete.cases(
      dplyr::select(
        .,
        estado_bin,
        all_of(variaveis_modelo),
        peso, V021, V022
      )
    )
  ) %>%
  dplyr::select(
    linha,
    CASEID,
    BIDX,
    estado_vacinal,
    all_of(variaveis_modelo)
  )

# Visualizar todas as observacoes com valores omissos
View(linhas_na)

# Numero de observacoes com valores omissos
nrow(linhas_na)

# Mostrar as primeiras observacoes
head(linhas_na)

# Padroes de valores omissos

padrao_na <- base %>%
  transmute(
    estado = is.na(estado_bin),
    consultas = is.na(consultas_cat),
    posnatal = is.na(consulta_posnatal),
    parto = is.na(local_parto),
    ocupacao = is.na(ocupacao_mae)
  ) %>%
  count(
    estado,
    consultas,
    posnatal,
    parto,
    ocupacao,
    name = "Frequencia"
  )

print(padrao_na)


# ============================================================
# 9. BASE DE CASOS COMPLETOS
# ============================================================

base$incluir_modelo <- complete.cases(
  base[, c(
    "estado_bin",
    variaveis_modelo,
    "peso",
    "V021",
    "V022"
  )]
)

base_modelo <- base %>%
  filter(incluir_modelo)

dim(base_modelo)

# Distribuicao do estado vacinal
table(base_modelo$estado_vacinal)

round(
  prop.table(table(base_modelo$estado_vacinal)) * 100,
  2
)

cat(
  "Observacoes excluidas:",
  sum(!base$incluir_modelo),
  "\n"
)

cat(
  "Observacoes incluidas:",
  sum(base$incluir_modelo),
  "\n"
)


# ============================================================
# 10. ANALISE EXPLORATORIA
# ============================================================

# Distribuicao das variaveis

table(base_modelo$estado_vacinal)
table(base_modelo$sexo_crianca)
table(base_modelo$residencia)
table(base_modelo$escolaridade_mae)
table(base_modelo$idade_mae)
table(base_modelo$consultas_cat)
table(base_modelo$consulta_posnatal)
table(base_modelo$local_parto)
table(base_modelo$religiao)
table(base_modelo$riqueza)
table(base_modelo$estado_civil)
table(base_modelo$ocupacao_mae)
table(base_modelo$exposicao_media)

# Estatisticas descritivas

summary(base_modelo$num_criancas)

summary(base_modelo$consultas_prenatais)

mean(
  base_modelo$consultas_prenatais,
  na.rm = TRUE
)

sd(
  base_modelo$consultas_prenatais,
  na.rm = TRUE
)

median(
  base_modelo$consultas_prenatais,
  na.rm = TRUE
)


# ============================================================
# 11. TABELAS DE FREQUENCIAS
# ============================================================

frequencia <- function(x){
  
  tabela <- table(x, useNA = "ifany")
  
  data.frame(
    Categoria = names(tabela),
    Frequencia = as.numeric(tabela),
    Percentagem = round(
      prop.table(tabela) * 100,
      2
    )
  )
}

frequencia(base_modelo$estado_vacinal)
frequencia(base_modelo$sexo_crianca)
frequencia(base_modelo$residencia)
frequencia(base_modelo$escolaridade_mae)
frequencia(base_modelo$idade_mae)
frequencia(base_modelo$consultas_cat)
frequencia(base_modelo$local_parto)
frequencia(base_modelo$religiao)
frequencia(base_modelo$riqueza)
frequencia(base_modelo$estado_civil)
frequencia(base_modelo$ocupacao_mae)
frequencia(base_modelo$exposicao_media)


# ============================================================
# 12. GRAFICOS
# ============================================================

# Estado vacinal

ggplot(
  base_modelo,
  aes(x = estado_vacinal)
) +
  geom_bar(fill = "#009E73") +
  labs(
    title = "Distribuicao do Estado Vacinal",
    x = "Estado vacinal",
    y = "Frequencia"
  ) +
  theme_minimal()


# Estado vacinal segundo o sexo

ggplot(
  base_modelo,
  aes(
    x = sexo_crianca,
    fill = estado_vacinal
  )
) +
  geom_bar(position = "dodge") +
  labs(
    title = "Estado Vacinal Segundo o Sexo",
    x = "Sexo da crianca",
    y = "Frequencia",
    fill = "Estado vacinal"
  ) +
  theme_minimal()


# Estado vacinal segundo a residencia

ggplot(
  base_modelo,
  aes(
    x = residencia,
    fill = estado_vacinal
  )
) +
  geom_bar(position = "dodge") +
  labs(
    title = "Estado Vacinal Segundo a Residencia",
    x = "Area de residencia",
    y = "Frequencia",
    fill = "Estado vacinal"
  ) +
  theme_minimal()


# Estado vacinal segundo a escolaridade

ggplot(
  base_modelo,
  aes(
    x = escolaridade_mae,
    fill = estado_vacinal
  )
) +
  geom_bar(position = "dodge") +
  labs(
    title = "Estado Vacinal Segundo a Escolaridade da Mae",
    x = "Escolaridade da mae",
    y = "Frequencia",
    fill = "Estado vacinal"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )


# Estado vacinal segundo a riqueza

ggplot(
  base_modelo,
  aes(
    x = riqueza,
    fill = estado_vacinal
  )
) +
  geom_bar(position = "dodge") +
  labs(
    title = "Estado Vacinal Segundo o Nivel de Riqueza",
    x = "Nivel de riqueza",
    y = "Frequencia",
    fill = "Estado vacinal"
  ) +
  theme_minimal()


# ============================================================
# 13. CONSTRUCAO DO PLANO AMOSTRAL
# ============================================================

desenho <- svydesign(
  ids = ~V021,
  strata = ~V022,
  weights = ~peso,
  data = base,
  nest = TRUE
)

desenho

# Proporcoes ponderadas do estado vacinal

proporcoes_ponderadas <- svymean(
  ~estado_vacinal,
  desenho,
  na.rm = TRUE
)

print(proporcoes_ponderadas)

# Intervalos de confianca

confint(proporcoes_ponderadas)

# Frequencias ponderadas

svytable(
  ~estado_vacinal,
  desenho
)

# Percentagens ponderadas

prop.table(
  svytable(~estado_vacinal, desenho)
) * 100


# ============================================================
# 14. TESTES DE ASSOCIACAO - RAO-SCOTT
# ============================================================

variaveis <- c(
  "sexo_crianca",
  "residencia",
  "escolaridade_mae",
  "idade_mae",
  "consultas_cat",
  "consulta_posnatal",
  "local_parto",
  "religiao",
  "riqueza",
  "estado_civil",
  "ocupacao_mae",
  "exposicao_media"
)

teste_associacao <- function(variavel){
  
  formula <- as.formula(
    paste("~estado_vacinal +", variavel)
  )
  
  teste <- svychisq(
    formula,
    design = desenho,
    statistic = "F"
  )
  
  data.frame(
    Variavel = variavel,
    Estatistica = unname(teste$statistic),
    Valor_p = teste$p.value
  )
}

resultados_testes <- bind_rows(
  lapply(variaveis, teste_associacao)
)

resultados_testes <- resultados_testes %>%
  mutate(
    Decisao = ifelse(
      Valor_p < 0.05,
      "Associacao significativa",
      "Sem associacao significativa"
    ),
    Valor_p = signif(Valor_p, 4)
  )

rownames(resultados_testes) <- NULL

print(resultados_testes)


# ============================================================
# 15. CONSTRUCAO DO DESENHO PARA A REGRESSAO
# ============================================================

desenho_modelo <- subset(
  desenho,
  incluir_modelo
)

# Confirmar a dimensao da amostra
nrow(base_modelo)

desenho_modelo


# ============================================================
# 16. MODELO DE REGRESSAO LOGISTICA COMPLETO
# ============================================================

modelo_completo <- glm(
  
  estado_bin ~
    sexo_crianca +
    residencia +
    escolaridade_mae +
    idade_mae +
    consultas_cat +
    consulta_posnatal +
    local_parto +
    religiao +
    num_criancas +
    riqueza +
    estado_civil +
    ocupacao_mae +
    exposicao_media,
  
  data = base_modelo,
  
  family = binomial(link = "logit")
)

summary(modelo_completo)


# ============================================================
# 17. SELECCAO DO MODELO PELO METODO STEPWISE
# ============================================================

modelo_step <- stepAIC(
  modelo_completo,
  direction = "both",
  trace = TRUE
)

# Resumo
summary(modelo_step)

# Formula seleccionada
formula(modelo_step)

# AIC
AIC(modelo_completo, modelo_step)


# ============================================================
# 18. MODELO 1 - MODELO INICIAL PONDERADO
# ============================================================

modelo1 <- svyglm(
  formula(modelo_completo),
  design = desenho_modelo,
  family = quasibinomial(link = "logit")
)

summary(modelo1)


# ============================================================
# 19. MODELO 2 - VARIAVEIS ASSOCIADAS NO RAO-SCOTT
# ============================================================

# Seleccionar variaveis com valor-p inferior a 0.05

variaveis_significativas <- resultados_testes %>%
  filter(Valor_p < 0.05) %>%
  pull(Variavel)

print(variaveis_significativas)

# Construir a formula do segundo modelo

if(length(variaveis_significativas) > 0){
  
  formula_modelo2 <- reformulate(
    variaveis_significativas,
    response = "estado_bin"
  )
  
} else {
  
  formula_modelo2 <- estado_bin ~ 1
  
}

# Ajustar o modelo

modelo2 <- svyglm(
  formula_modelo2,
  design = desenho_modelo,
  family = quasibinomial(link = "logit")
)

summary(modelo2)


# ============================================================
# 20. MODELO 3 - MODELO FINAL STEPWISE PONDERADO
# ============================================================

modelo3 <- svyglm(
  formula(modelo_step),
  design = desenho_modelo,
  family = quasibinomial(link = "logit")
)

summary(modelo3)

# Formula final
formula(modelo3)


# ============================================================
# 21. TESTES INDIVIDUAIS DE WALD
# ============================================================

coeficientes <- summary(modelo3)$coefficients

wald_individual <- data.frame(
  Variavel = rownames(coeficientes),
  Estimativa = coeficientes[, 1],
  Erro_Padrao = coeficientes[, 2],
  Estatistica_t = coeficientes[, 3],
  Estatistica_Wald = coeficientes[, 3]^2,
  Valor_p = coeficientes[, 4]
)

wald_individual <- wald_individual %>%
  mutate(
    Decisao = ifelse(
      Valor_p < 0.05,
      "Significativo",
      "Nao significativo"
    )
  )

print(wald_individual)


# ============================================================
# 22. ODDS RATIOS E INTERVALOS DE CONFIANCA
# ============================================================

estimativas <- coef(modelo3)

erros <- sqrt(diag(vcov(modelo3)))

gl <- modelo3$df.residual

valor_critico <- qt(
  0.975,
  df = gl
)

OR <- exp(estimativas)

limite_inferior <- exp(
  estimativas - valor_critico * erros
)

limite_superior <- exp(
  estimativas + valor_critico * erros
)

tabela_OR <- data.frame(
  Variavel = names(estimativas),
  Estimativa = estimativas,
  Erro_Padrao = erros,
  Odds_Ratio = OR,
  IC_95_Inferior = limite_inferior,
  IC_95_Superior = limite_superior,
  Valor_p = coeficientes[, 4]
)

tabela_OR <- tabela_OR %>%
  mutate(
    Significancia = case_when(
      Valor_p < 0.001 ~ "***",
      Valor_p < 0.01 ~ "**",
      Valor_p < 0.05 ~ "*",
      TRUE ~ "Nao significativo"
    )
  )

print(tabela_OR)


# ============================================================
# 23. MULTICOLINEARIDADE - VIF
# ============================================================

vif_resultado <- car::vif(modelo_step)

print(vif_resultado)

# Interpretacao de GVIF quando existem factores
if(is.matrix(vif_resultado)){
  
  vif_tabela <- data.frame(
    Variavel = rownames(vif_resultado),
    GVIF = vif_resultado[, 1],
    Graus_liberdade = vif_resultado[, 2],
    GVIF_ajustado = vif_resultado[, 3]
  )
  
  print(vif_tabela)
  
} else {
  
  vif_tabela <- data.frame(
    Variavel = names(vif_resultado),
    VIF = as.numeric(vif_resultado)
  )
  
  print(vif_tabela)
}


# ============================================================
# 24. COMPARACAO DOS MODELOS
# ============================================================

# AIC dos modelos convencionais
AIC(modelo_completo, modelo_step)

# Deviance dos modelos convencionais
modelo_completo$deviance
modelo_step$deviance

# Numero de parametros
length(coef(modelo_completo))
length(coef(modelo_step))


# ============================================================
# 25. PSEUDO R2 DOS TRES MODELOS
# ============================================================

pseudo_r2 <- function(modelo){
  
  dev <- modelo$deviance
  dev_nulo <- modelo$null.deviance
  
  if(
    is.null(dev_nulo) ||
    is.na(dev_nulo) ||
    dev_nulo == 0
  ){
    return(NA_real_)
  }
  
  1 - (dev / dev_nulo)
}

comparacao_modelos <- data.frame(
  Modelo = c(
    "Modelo 1: Inicial",
    "Modelo 2: Baseado no Qui-quadrado",
    "Modelo 3: Modelo final"
  ),
  
  Pseudo_R2 = c(
    pseudo_r2(modelo1),
    pseudo_r2(modelo2),
    pseudo_r2(modelo3)
  )
)

comparacao_modelos$Pseudo_R2 <- round(
  comparacao_modelos$Pseudo_R2,
  3
)

print(comparacao_modelos)


# ============================================================
# 26. TESTE DE HOSMER-LEMESHOW
# ============================================================

# O teste convencional sera aplicado ao modelo Stepwise.
# Nao corrige o desenho amostral complexo.

# Valores observados
observado_HL <- modelo_step$model$estado_bin

# Probabilidades estimadas
probabilidades_HL <- fitted(modelo_step)

# Teste de Hosmer-Lemeshow
teste_HL <- ResourceSelection::hoslem.test(
  x = observado_HL,
  y = probabilidades_HL,
  g = 10
)

print(teste_HL)

# Extrair resultados
resultados_HL <- data.frame(
  Teste = "Hosmer-Lemeshow",
  Estatistica = as.numeric(teste_HL$statistic),
  Graus_liberdade = as.numeric(teste_HL$parameter),
  Valor_p = teste_HL$p.value
)

print(resultados_HL)

# Hipoteses
# H0: O modelo apresenta ajustamento adequado.
# H1: O modelo nao apresenta ajustamento adequado.

if(teste_HL$p.value > 0.05){
  
  cat(
    "Nao se rejeita H0: nao existem evidencias ",
    "estatisticas de falta de ajustamento.\n"
  )
  
} else {
  
  cat(
    "Rejeita-se H0: existem evidencias ",
    "estatisticas de falta de ajustamento.\n"
  )
  
}


# ============================================================
# 27. MATRIZ DE CONFUSAO DO MODELO FINAL PONDERADO
# ============================================================

# Probabilidades estimadas pelo modelo ponderado
probabilidades_final <- as.numeric(
  predict(
    modelo3,
    newdata = base_modelo,
    type = "response"
  )
)

# Classificacao pelo ponto de corte 0.5

base_modelo$classe_predita <- ifelse(
  probabilidades_final >= 0.5,
  "Completamente vacinada",
  "Parcialmente vacinada"
)

base_modelo$classe_predita <- factor(
  base_modelo$classe_predita,
  levels = c(
    "Parcialmente vacinada",
    "Completamente vacinada"
  )
)

# Matriz de confusao
matriz_confusao <- table(
  "Classe Real" = base_modelo$estado_vacinal,
  "Classe Predita" = base_modelo$classe_predita
)

print(matriz_confusao)


# ============================================================
# 28. METRICAS DE DESEMPENHO NAO PONDERADAS
# ============================================================

VN_np <- matriz_confusao[
  "Parcialmente vacinada",
  "Parcialmente vacinada"
]

FP_np <- matriz_confusao[
  "Parcialmente vacinada",
  "Completamente vacinada"
]

FN_np <- matriz_confusao[
  "Completamente vacinada",
  "Parcialmente vacinada"
]

VP_np <- matriz_confusao[
  "Completamente vacinada",
  "Completamente vacinada"
]

acuracia_np <- (VP_np + VN_np) /
  sum(matriz_confusao)

sensibilidade_np <- VP_np /
  (VP_np + FN_np)

especificidade_np <- VN_np /
  (VN_np + FP_np)

metricas_nao_ponderadas <- data.frame(
  Metrica = c(
    "Acuracia",
    "Sensibilidade",
    "Especificidade"
  ),
  
  Valor = round(
    c(
      acuracia_np,
      sensibilidade_np,
      especificidade_np
    ) * 100,
    2
  )
)

print(metricas_nao_ponderadas)


# ============================================================
# 29. MATRIZ DE CONFUSAO PONDERADA
# ============================================================

matriz_ponderada <- xtabs(
  peso ~ estado_vacinal + classe_predita,
  data = base_modelo
)

print(round(matriz_ponderada, 2))


# ============================================================
# 30. METRICAS DE DESEMPENHO PONDERADAS
# ============================================================

VN <- matriz_ponderada[
  "Parcialmente vacinada",
  "Parcialmente vacinada"
]

FP <- matriz_ponderada[
  "Parcialmente vacinada",
  "Completamente vacinada"
]

FN <- matriz_ponderada[
  "Completamente vacinada",
  "Parcialmente vacinada"
]

VP <- matriz_ponderada[
  "Completamente vacinada",
  "Completamente vacinada"
]

acuracia <- (VP + VN) /
  sum(matriz_ponderada)

sensibilidade <- VP /
  (VP + FN)

especificidade <- VN /
  (VN + FP)

precisao <- VP /
  (VP + FP)

f1_score <- 2 * (
  precisao * sensibilidade
) / (
  precisao + sensibilidade
)

metricas_desempenho <- data.frame(
  Metrica = c(
    "Acuracia",
    "Sensibilidade (Recall)",
    "Especificidade",
    "Precisao",
    "F1-Score"
  ),
  
  Valor = round(
    c(
      acuracia,
      sensibilidade,
      especificidade,
      precisao,
      f1_score
    ) * 100,
    2
  )
)

print(metricas_desempenho)


# ============================================================
# 31. CURVA ROC E AREA SOB A CURVA
# ============================================================

# Curva ROC nao ponderada
roc_modelo <- pROC::roc(
  response = base_modelo$estado_bin,
  predictor = probabilidades_final,
  levels = c(0, 1),
  direction = "<"
)

# Area sob a curva
area_roc <- pROC::auc(roc_modelo)

print(area_roc)

# Intervalo de confianca
ci.auc(roc_modelo)

# Grafico
plot(
  roc_modelo,
  col = "blue",
  lwd = 2,
  main = "Curva ROC do Modelo Logistico Final"
)

abline(
  a = 0,
  b = 1,
  lty = 2,
  col = "red"
)


# ============================================================
# 32. GRAFICO DOS ODDS RATIOS
# ============================================================

dados_OR <- tabela_OR %>%
  filter(Variavel != "(Intercept)")

ggplot(
  dados_OR,
  aes(
    x = Odds_Ratio,
    y = reorder(Variavel, Odds_Ratio)
  )
) +
  
  geom_point(
    size = 3,
    color = "#009E73"
  ) +
  
  geom_errorbarh(
    aes(
      xmin = IC_95_Inferior,
      xmax = IC_95_Superior
    ),
    height = 0.2
  ) +
  
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "red"
  ) +
  
  labs(
    title = "Odds Ratios do Modelo Final",
    x = "Odds Ratio e IC de 95%",
    y = "Variaveis explicativas"
  ) +
  
  theme_minimal()


# ============================================================
# 33. EXPORTACAO DOS RESULTADOS
# ============================================================

write.csv(
  resumo_na,
  "Resumo_valores_omissos.csv",
  row.names = FALSE
)

write.csv(
  linhas_na,
  "Observacoes_com_NA.csv",
  row.names = FALSE
)

write.csv(
  padrao_na,
  "Padroes_valores_omissos.csv",
  row.names = FALSE
)

write.csv(
  resultados_testes,
  "Resultados_Rao_Scott.csv",
  row.names = FALSE
)

write.csv(
  wald_individual,
  "Testes_Wald_individuais.csv",
  row.names = FALSE
)

write.csv(
  tabela_OR,
  "Odds_Ratios_modelo_final.csv",
  row.names = FALSE
)

write.csv(
  comparacao_modelos,
  "Comparacao_Pseudo_R2.csv",
  row.names = FALSE
)

write.csv(
  resultados_HL,
  "Teste_Hosmer_Lemeshow.csv",
  row.names = FALSE
)

write.csv(
  as.data.frame.matrix(matriz_confusao),
  "Matriz_confusao.csv"
)

write.csv(
  as.data.frame.matrix(matriz_ponderada),
  "Matriz_confusao_ponderada.csv"
)

write.csv(
  metricas_desempenho,
  "Metricas_desempenho_ponderadas.csv",
  row.names = FALSE
)

write.csv(
  metricas_nao_ponderadas,
  "Metricas_desempenho_nao_ponderadas.csv",
  row.names = FALSE
)

write.csv(
  data.frame(AUC = as.numeric(area_roc)),
  "Area_sob_curva_ROC.csv",
  row.names = FALSE
)

# Guardar modelos
saveRDS(modelo_completo, "modelo_completo.rds")
saveRDS(modelo_step, "modelo_stepwise.rds")
saveRDS(modelo1, "modelo1_ponderado.rds")
saveRDS(modelo2, "modelo2_ponderado.rds")
saveRDS(modelo3, "modelo_final_ponderado.rds")

cat("\nANALISE CONCLUIDA COM SUCESSO!\n")

# ============================================================
# FIM DO SCRIPT
# ============================================================


# Frequencia absoluta
freq_criancas <- table(base_modelo$num_criancas)

# Frequencia relativa (%)
perc_criancas <- prop.table(freq_criancas) * 100

# Tabela completa
tabela_criancas <- data.frame(
  Numero_criancas = names(freq_criancas),
  Frequencia = as.numeric(freq_criancas),
  Percentagem = round(as.numeric(perc_criancas), 2)
)

print(tabela_criancas)

# Frequencia absoluta
freq_consultas <- table(base_modelo$consultas_prenatais)

# Frequencia relativa (%)
perc_consultas <- prop.table(freq_consultas) * 100

# Tabela completa
tabela_consultas <- data.frame(
  Consultas_prenatais = names(freq_consultas),
  Frequencia = as.numeric(freq_consultas),
  Percentagem = round(as.numeric(perc_consultas), 2)
)

print(tabela_consultas)


print(matriz_confusao)
table(base_modelo$estado_bin)


# =============================================================================
# CORRECÇÕES FINAIS
# =============================================================================

# --- 1. Pseudo R² de Nagelkerke CORRECTO ---
pseudo_R2_nagelkerke <- function(modelo) {
  LL1 <- as.numeric(logLik(modelo))
  LL0 <- as.numeric(logLik(update(modelo, . ~ 1)))
  n   <- nobs(modelo)
  R2_cs <- 1 - exp((2/n) * (LL0 - LL1))
  R2_nk <- R2_cs / (1 - exp((2/n) * LL0))
  return(list(LL0 = LL0, LL1 = LL1, n = n,
              R2_CoxSnell = R2_cs, R2_Nagelkerke = R2_nk))
}

r2_final <- pseudo_R2_nagelkerke(modelo3)
print(r2_final)

write.csv(
  data.frame(Metrica = c("LL0","LL1","n","R2_CoxSnell","R2_Nagelkerke"),
             Valor   = unlist(r2_final)),
  "Pseudo_R2_Nagelkerke_correcto.csv", row.names = FALSE
)

# --- 2. Matriz de confusão com ponto de corte ajustado ---
corte <- mean(base_modelo$estado_bin, na.rm = TRUE)  # ~0.098
base_modelo$classe_predita2 <- ifelse(
  probabilidades_final >= corte,
  "Completamente vacinada", "Parcialmente vacinada"
)
base_modelo$classe_predita2 <- factor(
  base_modelo$classe_predita2,
  levels = c("Parcialmente vacinada","Completamente vacinada")
)

matriz_confusao2 <- table(
  "Real" = base_modelo$estado_vacinal,
  "Predita" = base_modelo$classe_predita2
)
print(matriz_confusao2)

# Métricas com o novo corte
VP <- matriz_confusao2["Completamente vacinada","Completamente vacinada"]
VN <- matriz_confusao2["Parcialmente vacinada","Parcialmente vacinada"]
FP <- matriz_confusao2["Parcialmente vacinada","Completamente vacinada"]
FN <- matriz_confusao2["Completamente vacinada","Parcialmente vacinada"]

acuracia       <- (VP+VN)/sum(matriz_confusao2)
sensibilidade  <- VP/(VP+FN)
especificidade <- VN/(VN+FP)
precisao       <- VP/(VP+FP)
f1             <- 2*(precisao*sensibilidade)/(precisao+sensibilidade)

metricas_corretas <- data.frame(
  Metrica = c("Acuracia","Sensibilidade","Especificidade","Precisao","F1"),
  Valor   = round(c(acuracia,sensibilidade,especificidade,precisao,f1)*100, 2)
)
print(metricas_corretas)

write.csv(metricas_corretas, "Metricas_com_corte_ajustado.csv", row.names = FALSE)

# --- 3. Recodificar estado_civil com rótulos legíveis (opcional mas recomendado) ---
# Consulta o dicionário do IDS para os rótulos correctos; exemplo:
# base_modelo$estado_civil <- factor(base_modelo$estado_civil,
#   levels = c(0,1,2,3,4,5),
#   labels = c("Nunca casada","Casada","União de facto",
#              "Viúva","Divorciada","Separada"))

# --- 4. Reajustar modelo final com estado_civil recodificado ---
# modelo3_final <- svyglm(formula(modelo_step), design = desenho_modelo,
#                         family = quasibinomial())
# summary(modelo3_final)

cat("\n=== CORRECÇÕES APLICADAS ===\n")
