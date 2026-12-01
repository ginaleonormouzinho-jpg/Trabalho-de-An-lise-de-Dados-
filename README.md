# =============================================================================
# EXAME NORMAL DE ANÁLISE DE DADOS — UEM 2026
# Tema: Analise dos  Factores associados ao estado vacinal das crianças < 1 ano em Moçambique
# Fonte: IDS 2022-23
# =============================================================================

# =============================================================================
# 0. CONFIGURAÇÃO INICIAL
# =============================================================================
set.seed(2026)                          # reprodutibilidade
options(survey.lonely.psu = "adjust")   # estratos com um único PSU

pasta <- "C:/Users/asus/Downloads"      # pasta com os dois CSV

# --- Escolhas que podes mudar (e justificar no texto) ---
agrupar_estado_civil  <- FALSE   # FALSE: as 6 categorias originais da V501 (como no enunciado)
# TRUE : Casada / União de facto / Sem parceiro
incluir_idade_crianca <- TRUE    # TRUE: força a idade da criança (<9 / >=9 meses) no modelo
inter_todas           <- FALSE   # TRUE: procura interacções entre TODAS as variáveis (pesado)
k_step <- 2                      # 2 = AIC; usa log(nrow(base_modelo)) para BIC

# Religião (V130): o dicionário NÃO dá os códigos. Nos dados, o código 2 está 94% em
# Niassa, Cabo Delgado e Nampula -> Islâmica. Os restantes são suposições: CONFIRMA no codebook.
mapa_relig <- c("1" = "Catolica", "2" = "Islamica", "3" = "Protestante",
                "4" = "Protestante", "5" = "Protestante", "6" = "Outra", "96" = "Outra")

# Criar pasta de outputs
if (!dir.exists("outputs")) dir.create("outputs")
if (!dir.exists("outputs/figuras")) dir.create("outputs/figuras")

# =============================================================================
# 1. PACOTES
# =============================================================================
pacotes <- c("tidyverse", "survey", "MASS", "broom", "car",
             "dplyr", "pROC", "ResourceSelection")

novos <- pacotes[!pacotes %in% installed.packages()[, "Package"]]
if (length(novos) > 0) install.packages(novos)

library(tidyverse)
library(survey)
library(MASS)
library(broom)
library(car)
library(dplyr)
library(pROC)
library(ResourceSelection)

# =============================================================================
# 2. IMPORTAÇÃO DOS DADOS
# =============================================================================
dados <- read.csv("C:/Users/asus/Downloads/dados_criancas_menores_1ano.csv",
                  header = TRUE, sep = ",",
                  na.strings = c("", "NA"),
                  check.names = FALSE)

dicionario <-read.csv("C:/Users/asus/Downloads/dicionario_variaveis.csv")

cat("\n=== DIMENSÃO DOS DADOS (esperado: 1948 linhas) ===\n")
print(dim(dados))
str(dados)

# =============================================================================
# 3. VERIFICAÇÃO DA QUALIDADE DOS DADOS
# =============================================================================

# 3.1 Valores omissos
cat("\n=== VALORES OMISSOS ===\n")
print(colSums(is.na(dados)))
print(round(colMeans(is.na(dados)) * 100, 2))

# 3.2 Duplicados
cat("\nDuplicados:", sum(duplicated(dados)), "\n")

# 3.3 Códigos das variáveis principais
cat("\n=== CÓDIGOS DAS VARIÁVEIS ===\n")
print(table(dados$M14, useNA = "ifany"))
print(table(dados$M15, useNA = "ifany"))
print(table(dados$M70, useNA = "ifany"))
print(table(dados$V717, useNA = "ifany"))
print(table(dados$V705, useNA = "ifany"))
print(table(dados$V701, useNA = "ifany"))
print(table(dados$V130, useNA = "ifany"))

# 3.4 Vacinas
vacinas <- c("H2","H3","H5","H7","H4","H6","H8","H9")
cat("\n=== DISTRIBUIÇÃO DAS VACINAS ===\n")
print(lapply(dados[, vacinas, drop = FALSE], table, useNA = "ifany"))

# 3.5 A pentavalente (H51-H53) repete as doses de DPT (H3, H5, H7): conta-se só uma série
cat("\n=== CONCORDÂNCIA DPT x PENTAVALENTE ===\n")
for (par in list(c("H3","H51"), c("H5","H52"), c("H7","H53"))) {
  ok <- complete.cases(dados[, par])
  cat(par[1], "vs", par[2], ": concordância =",
      round(mean(dados[[par[1]]][ok] == dados[[par[2]]][ok]), 4), "\n")
}

# =============================================================================
# 4. CONSTRUÇÃO DA VARIÁVEL DEPENDENTE  (seguindo o enunciado)
# =============================================================================
# Dose recebida = código 1, 2 ou 3.  Código 0, código 8 (não sabe) e NA = NÃO recebida.
# Completamente vacinada = 8 doses recebidas (BCG, DPT1-3, polio 1-3, sarampo).
# Parcialmente vacinada  = falta pelo menos uma. Séries usadas: DPT (H3, H5, H7);
# a polio à nascença (H0) não entra. Nenhuma criança é excluída.

dados <- dados %>%
  mutate(
    total_doses = rowSums(across(all_of(vacinas), ~ .x %in% c(1,2,3))),
    estado_bin = as.numeric(total_doses == 8),
    estado_vacinal = factor(
      estado_bin,
      levels = c(0,1),
      labels = c("Parcialmente vacinada","Completamente vacinada")
    )
  )

cat("\n=== DISTRIBUIÇÃO DA VARIÁVEL DEPENDENTE ===\n")
print(table(dados$estado_vacinal, useNA = "ifany")) # esperado: 1774 / 174, sem NA
print(round(prop.table(table(dados$estado_vacinal)) * 100, 2))
print(table(dados$total_doses, useNA = "ifany"))

# =============================================================================
# 5. PREPARAÇÃO DAS VARIÁVEIS INDEPENDENTES
# =============================================================================
lab7 <- c("15-19 anos","20-24 anos","25-29 anos","30-34 anos",
          "35-39 anos","40-44 anos","45-49 anos")

dados <- dados %>%
  mutate(
    # Sexo da criança
    sexo_crianca = factor(B4, levels = c(1,2),
                          labels = c("Masculino","Feminino")),
    
    # Idade da criança (o sarampo só se dá aos 9 meses)
    idade_crianca = factor(ifelse(B19 >= 9, ">=9 meses", "<9 meses"),
                           levels = c("<9 meses", ">=9 meses")),
    
    # Área de residência
    residencia = factor(V025, levels = c(1,2),
                        labels = c("Urbana","Rural")),
    
    # Escolaridade da mãe
    escolaridade_mae = factor(V106, levels = c(0,1,2,3),
                              labels = c("Sem escolaridade","Primario",
                                         "Secundario","Superior")),
    
    # Idade da mãe (grupos de 5 anos da V013)
    idade_mae = factor(V013, levels = 1:7, labels = lab7),
    
    # Número de consultas pré-natais (numérica; 98 e 99 = não sabe/missing)
    consultas_prenatais = case_when(
      M14 %in% c(98, 99) ~ NA_real_,
      TRUE ~ as.numeric(M14)
    ),
    
    # Consulta pós-natal (binária; código 8 -> NA)
    consulta_posnatal = factor(
      case_when(M70 == 1 ~ "Sim", M70 == 0 ~ "Nao", TRUE ~ NA_character_),
      levels = c("Nao","Sim")
    ),
    
    # Local do parto (duas categorias; 96 = outro -> NA)
    local_parto = factor(
      case_when(
        M15 %in% c(11,12) ~ "Casa",
        M15 %in% c(21,22,23,24,31,36) ~ "Unidade sanitaria",
        TRUE ~ NA_character_
      ),
      levels = c("Casa","Unidade sanitaria")
    ),
    
    # Religião (4 grupos pedidos; códigos em mapa_relig, no topo)
    religiao = factor(unname(mapa_relig[as.character(V130)]),
                      levels = c("Catolica","Protestante","Islamica","Outra")),
    
    # Número de crianças <= 5 anos no agregado (numérica)
    num_criancas = as.numeric(V137),
    
    # Índice de riqueza
    riqueza = factor(V190, levels = 1:5,
                     labels = c("Mais pobre","Segundo nivel",
                                "Nivel intermedio","Quarto nivel","Mais rico")),
    
    # Estado civil: 6 categorias originais (V501) e versão agrupada
    estado_civil = factor(
      V501, levels = c(0,1,2,3,4,5),
      labels = c("Nunca casada","Casada","Uniao de facto",
                 "Viuva","Divorciada","Separada")
    ),
    estado_civil_g = factor(
      case_when(V501 == 1 ~ "Casada", V501 == 2 ~ "Uniao de facto", TRUE ~ "Sem parceiro"),
      levels = c("Casada","Uniao de facto","Sem parceiro")
    ),
    # Só mães com parceiro (para o modelo complementar da secção 24)
    estado_civil_p = factor(
      case_when(V501 == 1 ~ "Casada", V501 == 2 ~ "Uniao de facto", TRUE ~ NA_character_),
      levels = c("Casada","Uniao de facto")
    ),
    
    # Ocupação da mãe: sem ocupação (0) / com ocupação (qualquer outro código)
    ocupacao_mae = factor(
      case_when(
        is.na(V717) | V717 %in% c(98, 99) ~ NA_character_,
        V717 == 0 ~ "Sem ocupacao",
        TRUE ~ "Com ocupacao"
      ),
      levels = c("Sem ocupacao","Com ocupacao")
    ),
    
    # Variáveis do parceiro (só existem para mães casadas ou em união; NA nas restantes)
    ocup_parceiro = factor(
      case_when(
        is.na(V705) | V705 == 98 ~ NA_character_,
        V705 == 0 ~ "Sem ocupacao",
        TRUE ~ "Com ocupacao"
      ),
      levels = c("Sem ocupacao","Com ocupacao")
    ),
    # Idade do parceiro: grupos de 5 anos, como a V013 (último grupo aberto: 50 ou mais)
    idade_parceiro = cut(V730, breaks = c(15,20,25,30,35,40,45,50,Inf), right = FALSE,
                         labels = c(lab7, "50 ou mais")),
    # Escolaridade do parceiro (V701) sem recategorização; 8 = não sabe
    esc_parceiro = factor(
      case_when(V701 == 0 ~ "Nenhuma", V701 == 1 ~ "Primaria",
                V701 == 2 ~ "Secundaria", V701 == 3 ~ "Superior",
                V701 == 8 ~ "Nao sabe", TRUE ~ NA_character_),
      levels = c("Nenhuma","Primaria","Secundaria","Superior","Nao sabe")
    ),
    
    # Exposição aos media: 1 se lê jornais, ouve rádio ou vê televisão; 0 se nenhuma
    exposicao_media = factor(
      case_when(
        V157 %in% 1:3 | V158 %in% 1:3 | V159 %in% 1:3 ~ 1,
        V157 == 0 & V158 == 0 & V159 == 0 ~ 0,
        TRUE ~ NA_real_
      ),
      levels = c(0,1),
      labels = c("Nao exposta","Exposta")
    ),
    
    # Peso amostral
    peso = V005 / 1e6
  )

# Estado civil usado nos modelos (6 categorias originais ou versão agrupada)
dados$estado_civil_mod <- if (agrupar_estado_civil) dados$estado_civil_g else dados$estado_civil

# ---- Listas de variáveis (uma única definição, usada em todo o script) ----
vars_modelo <- c("sexo_crianca","residencia","escolaridade_mae","idade_mae",
                 "consultas_prenatais","consulta_posnatal","local_parto","religiao",
                 "num_criancas","riqueza","estado_civil_mod","ocupacao_mae",
                 "exposicao_media")
if (incluir_idade_crianca) vars_modelo <- c(vars_modelo, "idade_crianca")

vars_assoc          <- unique(c(vars_modelo, "estado_civil"))   # testes: inclui as 6 categorias
vars_parceiro_assoc <- c("idade_parceiro","esc_parceiro","ocup_parceiro")
vars_parceiro_mod   <- vars_parceiro_assoc
vars_modelo_parc    <- c(setdiff(vars_modelo, c("estado_civil","estado_civil_mod")),
                         "estado_civil_p", vars_parceiro_mod)
lower_f <- if (incluir_idade_crianca) ~ idade_crianca else ~ 1   # termo que fica sempre no modelo

# =============================================================================
# 6. BASE DE ANÁLISE
# =============================================================================
cols_base <- unique(c("CASEID","BIDX","estado_vacinal","estado_bin","total_doses",
                      vars_assoc, vars_modelo_parc, vars_parceiro_assoc,
                      "num_criancas","consultas_prenatais","estado_civil_g",
                      "B19","V501","peso","V005","V021","V022"))
base <- dados %>% dplyr::select(all_of(cols_base))

cat("\n=== DIMENSÃO DA BASE ===\n")
print(dim(base))
print(colSums(is.na(base)))

# =============================================================================
# 7. ANÁLISE DOS VALORES OMISSOS
# =============================================================================
resumo_na <- data.frame(
  Variavel       = names(base),
  Quantidade_NA  = colSums(is.na(base)),
  Percentagem_NA = round(colMeans(is.na(base)) * 100, 2)
) %>% filter(Quantidade_NA > 0) %>% arrange(desc(Quantidade_NA))

cat("\n=== RESUMO DOS VALORES OMISSOS ===\n")
print(resumo_na)

# Casos completos: modelo principal (mães/crianças) e modelo complementar (mães com parceiro)
base$incluir_modelo <- complete.cases(
  base[, c("estado_bin", vars_modelo, "peso","V021","V022")]
)
base$incluir_parceiro <- base$V501 %in% 1:2 & complete.cases(
  base[, c("estado_bin", vars_modelo_parc, "peso","V021","V022")]
)

base_modelo <- base %>% filter(incluir_modelo)

cat("\n=== AMOSTRA FINAL (esperado ~1784, com 163 completas) ===\n")
cat("Observações excluídas:", sum(!base$incluir_modelo), "\n")
cat("Observações incluídas :", sum(base$incluir_modelo), "\n")
print(dim(base_modelo))
print(table(base_modelo$estado_vacinal))
print(round(prop.table(table(base_modelo$estado_vacinal)) * 100, 2))

# =============================================================================
# 8. ANÁLISE EXPLORATÓRIA — DESCRITIVA
# =============================================================================
cat("\n=== DESCRITIVA DAS VARIÁVEIS CATEGÓRICAS (amostra do modelo, sem pesos) ===\n")

frequencia <- function(x) {
  tabela <- table(x, useNA = "ifany")
  data.frame(Categoria   = names(tabela),
             Frequencia  = as.numeric(tabela),
             Percentagem = round(100 * as.numeric(prop.table(tabela)), 2),
             row.names   = NULL)
}

vars_fatores <- vars_assoc[sapply(base_modelo[vars_assoc], is.factor)]
for (v in c("estado_vacinal", vars_fatores)) {
  cat("\n---", v, "---\n")
  print(frequencia(base_modelo[[v]]))
}

cat("\n=== DESCRITIVA DAS CONTÍNUAS ===\n")
print(summary(base_modelo$num_criancas))
print(summary(base_modelo$consultas_prenatais))
cat("Média consultas:", mean(base_modelo$consultas_prenatais, na.rm=TRUE), "\n")
cat("DP consultas   :", sd(base_modelo$consultas_prenatais, na.rm=TRUE), "\n")
cat("Mediana        :", median(base_modelo$consultas_prenatais, na.rm=TRUE), "\n")

# =============================================================================
# 9. PLANO AMOSTRAL  (ponderador = V005/1e6, conglomerado = V021, estrato = V022)
# =============================================================================
desenho <- svydesign(ids = ~V021, strata = ~V022, weights = ~peso,
                     data = base, nest = TRUE)
print(desenho)

# Prevalência ponderada (todas as 1948 crianças)
prop_pond <- svymean(~estado_vacinal, desenho, na.rm = TRUE)
cat("\n=== PREVALÊNCIA PONDERADA (esperado: completa ~ 0.0755) ===\n")
print(prop_pond)
print(confint(prop_pond))

prev_logit <- svyciprop(~I(estado_bin == 1), desenho, method = "logit")
cat("\nPrevalência de vacinação completa com IC 95% (escala logit):\n")
print(prev_logit); print(confint(prev_logit))

cat("\n=== FREQUÊNCIAS PONDERADAS ===\n")
print(svytable(~estado_vacinal, desenho))
print(round(prop.table(svytable(~estado_vacinal, desenho)) * 100, 2))

# 9.1 Descritiva ponderada: distribuição e % de vacinação completa por categoria (IC logit)
tab_pond <- function(v) {
  ok <- !is.na(base[[v]])
  ds <- desenho[ok, ]
  ds$variables[[v]] <- droplevels(ds$variables[[v]])
  niv <- levels(ds$variables[[v]])
  m   <- svymean(as.formula(paste0("~", v)), ds)
  bind_rows(lapply(seq_along(niv), function(i) {
    sub <- ds[ds$variables[[v]] == niv[i], ]
    ci  <- tryCatch(svyciprop(~I(estado_bin == 1), sub, method = "logit"),
                    error = function(e) NULL)
    data.frame(Variavel = v, Categoria = niv[i],
               n = sum(ds$variables[[v]] == niv[i]),
               Pct_pond = round(100 * as.numeric(m)[i], 2),
               Pct_completa_pond = if (is.null(ci)) NA_real_ else round(100 * as.numeric(coef(ci)), 2),
               IC_inf = if (is.null(ci)) NA_real_ else round(100 * confint(ci)[1], 2),
               IC_sup = if (is.null(ci)) NA_real_ else round(100 * confint(ci)[2], 2))
  }))
}
vars_fatores_todas <- c(vars_assoc, vars_parceiro_assoc)
vars_fatores_todas <- vars_fatores_todas[sapply(base[vars_fatores_todas], is.factor)]
descritiva_pond <- bind_rows(lapply(vars_fatores_todas, function(v)
  tryCatch(tab_pond(v), error = function(e) NULL)))
cat("\n=== DESCRITIVA PONDERADA (% e % de vacinação completa, IC 95% logit) ===\n")
print(descritiva_pond)

cat("\n=== MÉDIAS PONDERADAS DAS NUMÉRICAS, POR ESTADO VACINAL ===\n")
print(svyby(~consultas_prenatais + num_criancas, ~estado_vacinal, desenho,
            svymean, na.rm = TRUE))

# =============================================================================
# 10. TESTES DE ASSOCIAÇÃO (ajustados ao plano amostral)
# =============================================================================
# Variáveis categóricas: Rao-Scott (F). Variáveis numéricas: teste de Wald num svyglm.
# Cada variável é testada nas crianças com valor observado. As variáveis do parceiro
# só existem para mães com parceiro.
teste_associacao <- function(variavel) {
  ok <- !is.na(base[[variavel]])
  ds <- desenho[ok, ]
  if (is.factor(base[[variavel]])) {
    ds$variables[[variavel]] <- droplevels(ds$variables[[variavel]])
    teste <- tryCatch(svychisq(as.formula(paste("~estado_vacinal +", variavel)),
                               design = ds, statistic = "F"),
                      error = function(e) NULL)
    est  <- if (is.null(teste)) NA_real_ else as.numeric(teste$statistic)
    p    <- if (is.null(teste)) NA_real_ else as.numeric(teste$p.value)
    tipo <- "Rao-Scott (F)"
  } else {
    m <- tryCatch(svyglm(as.formula(paste("estado_bin ~", variavel)), design = ds,
                         family = quasibinomial()),
                  error = function(e) NULL)
    est  <- if (is.null(m)) NA_real_ else summary(m)$coefficients[2, 3]
    p    <- if (is.null(m)) NA_real_ else summary(m)$coefficients[2, 4]
    tipo <- "Wald (variavel numerica)"
  }
  data.frame(Variavel = variavel, n = sum(ok), Teste = tipo,
             Estatistica = est, Valor_p = p)
}

resultados_testes <- bind_rows(lapply(c(vars_assoc, vars_parceiro_assoc), teste_associacao)) %>%
  mutate(Decisao = ifelse(Valor_p < 0.05,
                          "Associacao significativa",
                          "Sem associacao significativa"),
         Valor_p = signif(Valor_p, 4))

cat("\n=== TESTES DE ASSOCIAÇÃO ===\n")
print(resultados_testes)

# =============================================================================
# 11. DESENHO PARA A REGRESSÃO (subconjunto com casos completos)
# =============================================================================
desenho_modelo <- subset(desenho, incluir_modelo)
print(desenho_modelo)

# =============================================================================
# 12. MODELO COMPLETO (glm — sem survey)
# =============================================================================
formula_completa <- reformulate(vars_modelo, response = "estado_bin")

modelo_completo <- glm(formula_completa, data = base_modelo,
                       family = binomial(link = "logit"))
cat("\n=== MODELO COMPLETO ===\n")
print(summary(modelo_completo))

# =============================================================================
# 13. MODELO COM TODAS AS INTERACÇÕES DE 2ª ORDEM (conforme enunciado) — viabilidade
# =============================================================================
# O enunciado sugere começar com todas as interacções. Aqui verifica-se se é estimável.
formula_todas_inter <- as.formula(paste("estado_bin ~ (", paste(vars_modelo, collapse = " + "), ")^2"))
n_param <- ncol(model.matrix(formula_todas_inter, base_modelo))
cat("\n=== MODELO COM TODAS AS INTERACÇÕES ===\n")
cat("Parâmetros:", n_param, "| eventos (completamente vacinadas):", sum(base_modelo$estado_bin),
    "| n:", nrow(base_modelo), "\n")
if (n_param > sum(base_modelo$estado_bin)) {
  cat("Há mais parâmetros do que eventos: o modelo com todas as interacções não é estimável de\n",
      "forma fiável. As interacções são procuradas por stepwise forward (secção 14).\n")
}

# =============================================================================
# 14. SELEÇÃO STEPWISE (sem plano amostral): efeitos principais + interacções
# =============================================================================
# Detecta separação quase completa (coeficientes ou erros-padrão exagerados), típica de
# células com poucos eventos. Usada também na análise do parceiro (secção 24).
sep_detectada <- function(g) {
  co <- summary(g)$coefficients[-1, , drop = FALSE]
  any(!is.finite(co[, 1])) || any(abs(co[, 1]) > 8) || any(co[, 2] > 5)
}
tem_interaccao <- function(g) any(grepl(":", attr(terms(g), "term.labels")))

# Passo 1: efeitos principais
modelo_step <- stepAIC(modelo_completo, scope = list(lower = lower_f),
                       direction = "both", k = k_step, trace = FALSE)
cat("\n=== MODELO STEPWISE (efeitos principais) ===\n")
print(summary(modelo_step))
print(formula(modelo_step))
print(AIC(modelo_completo, modelo_step))

# Passo 2: interacções de 2ª ordem (stepwise forward)
sel   <- attr(terms(modelo_step), "term.labels")
alvo  <- if (inter_todas) vars_modelo else sel
modelo_step_inter <- tryCatch(
  stepAIC(
    modelo_step,
    scope = list(lower = reformulate(sel),
                 upper = as.formula(paste("~ (", paste(alvo, collapse = " + "), ")^2"))),
    direction = "forward", k = k_step, trace = FALSE
  ),
  error = function(e) {
    cat("Falhou a procura de interacções:", conditionMessage(e), "\n")
    modelo_step
  }
)
if (tem_interaccao(modelo_step_inter) && sep_detectada(modelo_step_inter)) {
  cat("AVISO: o modelo com interacções tem separação quase completa (coeficientes ou erros-padrão\n",
      "exagerados). Mantém-se o modelo só com efeitos principais; justifica no texto.\n")
  modelo_step_inter <- modelo_step
}
cat("\n=== MODELO COM INTERACÇÕES (stepwise forward) ===\n")
print(summary(modelo_step_inter))

modelo_final_glm <- modelo_step_inter
termos_final <- attr(terms(modelo_final_glm), "term.labels")
cat("\nTermos do modelo seleccionado:\n"); print(termos_final)
if (any(grepl(":", termos_final))) {
  cat("ATENÇÃO: entraram interacções. Os efeitos são multiplicativos: interpreta os OR\n",
      "dos efeitos principais só para a categoria de referência da outra variável.\n")
} else {
  cat("Nenhuma interacção entrou: o modelo final tem só efeitos principais (justifica no texto).\n")
}

# =============================================================================
# 15. MODELOS PONDERADOS (svyglm)
# =============================================================================

# Modelo 1 — completo ponderado
modelo1 <- svyglm(formula(modelo_completo), design = desenho_modelo,
                  family = quasibinomial(link = "logit"))
cat("\n=== MODELO 1 (completo, ponderado) ===\n")
print(summary(modelo1))

# Modelo 2 — variáveis significativas nos testes de associação
vars_sig <- resultados_testes %>%
  filter(Valor_p < 0.05, Variavel %in% vars_modelo) %>% pull(Variavel)
formula_modelo2 <- if (length(vars_sig) > 0)
  reformulate(vars_sig, response = "estado_bin") else estado_bin ~ 1

modelo2 <- svyglm(formula_modelo2, design = desenho_modelo,
                  family = quasibinomial(link = "logit"))
cat("\n=== MODELO 2 (testes de associação, ponderado) ===\n")
print(summary(modelo2))

# Modelo 3 — o seleccionado no stepwise, reajustado com o plano amostral (MODELO FINAL)
modelo3 <- svyglm(formula(modelo_final_glm), design = desenho_modelo,
                  family = quasibinomial(link = "logit"))
cat("\n=== MODELO 3 (FINAL, ponderado) ===\n")
print(summary(modelo3))
print(formula(modelo3))

# =============================================================================
# 16. TESTES DE WALD
# =============================================================================
coeficientes <- summary(modelo3)$coefficients

# 16.1 Individuais (um por coeficiente)
wald_individual <- data.frame(
  Variavel         = rownames(coeficientes),
  Estimativa       = coeficientes[,1],
  Erro_Padrao      = coeficientes[,2],
  Estatistica_t    = coeficientes[,3],
  Estatistica_Wald = coeficientes[,3]^2,
  Valor_p          = coeficientes[,4]
) %>% mutate(Decisao = ifelse(Valor_p < 0.05,
                              "Significativo","Nao significativo"))

cat("\n=== TESTES DE WALD (individuais) ===\n")
print(wald_individual)

# 16.2 Globais (um por variável com várias categorias: usar ESTE para decidir sobre a variável)
wald_global <- bind_rows(lapply(termos_final, function(t) {
  r <- regTermTest(modelo3, as.formula(paste("~", t)), method = "Wald")
  data.frame(Termo = t, F = unname(r$Ftest), gl = unname(r$df), Valor_p = as.numeric(r$p))
}))
cat("\n=== TESTES DE WALD (globais por termo) ===\n")
print(wald_global)

# =============================================================================
# 17. ODDS RATIOS E IC 95%
# =============================================================================
tabela_or <- function(m) {
  co <- summary(m)$coefficients
  vc <- qt(0.975, df = m$df.residual)
  data.frame(
    Variavel       = rownames(co),
    Estimativa     = co[,1],
    Erro_Padrao    = co[,2],
    Odds_Ratio     = exp(co[,1]),
    IC_95_Inferior = exp(co[,1] - vc * co[,2]),
    IC_95_Superior = exp(co[,1] + vc * co[,2]),
    Valor_p        = co[,4],
    row.names      = NULL
  ) %>% mutate(Significancia = case_when(
    Valor_p < 0.001 ~ "***",
    Valor_p < 0.01  ~ "**",
    Valor_p < 0.05  ~ "*",
    TRUE            ~ "Nao significativo"
  ))
}

tabela_OR <- tabela_or(modelo3)
cat("\n=== ODDS RATIOS ===\n")
print(tabela_OR)

# =============================================================================
# 18. MULTICOLINEARIDADE — VIF
# =============================================================================
vif_resultado <- tryCatch(car::vif(modelo_final_glm), error = function(e) NULL)
cat("\n=== VIF ===\n")
print(vif_resultado)

if (is.null(vif_resultado)) {
  vif_tabela <- data.frame(Variavel = NA, VIF = NA)
} else if (is.matrix(vif_resultado)) {
  vif_tabela <- data.frame(
    Variavel        = rownames(vif_resultado),
    GVIF            = vif_resultado[,1],
    Graus_liberdade = vif_resultado[,2],
    GVIF_ajustado   = vif_resultado[,3]
  )
} else {
  vif_tabela <- data.frame(
    Variavel = names(vif_resultado),
    VIF      = as.numeric(vif_resultado)
  )
}
print(vif_tabela)

# =============================================================================
# 19. PSEUDO R² DE NAGELKERKE (calculado no glm equivalente, sem pesos: indicativo)
# =============================================================================
nagelkerke <- function(m) {
  g <- glm(formula(m), data = base_modelo, family = binomial)
  n <- nrow(base_modelo)
  (1 - exp((g$deviance - g$null.deviance) / n)) / (1 - exp(-g$null.deviance / n))
}

comparacao_modelos <- data.frame(
  Modelo = c("Modelo 1: Inicial",
             "Modelo 2: Testes de associacao",
             "Modelo 3: Final"),
  R2_Nagelkerke = round(c(nagelkerke(modelo1), nagelkerke(modelo2), nagelkerke(modelo3)), 3)
)
cat("\n=== PSEUDO R² DE NAGELKERKE ===\n")
print(comparacao_modelos)

# =============================================================================
# 20. TESTE DE HOSMER-LEMESHOW (sobre o glm equivalente, SEM pesos: é só indicativo)
# =============================================================================
observado_HL       <- modelo_final_glm$y
probabilidades_HL  <- fitted(modelo_final_glm)

teste_HL <- ResourceSelection::hoslem.test(observado_HL, probabilidades_HL, g = 10)
cat("\n=== HOSMER-LEMESHOW ===\n")
print(teste_HL)

resultados_HL <- data.frame(
  Teste           = "Hosmer-Lemeshow",
  Estatistica     = as.numeric(teste_HL$statistic),
  Graus_liberdade = as.numeric(teste_HL$parameter),
  Valor_p         = teste_HL$p.value
)
print(resultados_HL)

cat(if (teste_HL$p.value > 0.05)
  "Não se rejeita H0: ajustamento adequado.\n"
  else "Rejeita-se H0: falta de ajustamento.\n")

# =============================================================================
# 21. MATRIZ DE CONFUSÃO COM CORTE AJUSTADO
# =============================================================================
probabilidades_final <- as.numeric(predict(modelo3, newdata = base_modelo,
                                           type = "response"))

corte <- mean(base_modelo$estado_bin, na.rm = TRUE)
cat("\nCorte ajustado (prevalência média):", round(corte, 3), "\n")

base_modelo$classe_predita <- factor(
  ifelse(probabilidades_final >= corte,
         "Completamente vacinada","Parcialmente vacinada"),
  levels = c("Parcialmente vacinada","Completamente vacinada")
)

matriz_confusao <- table(
  "Real"    = base_modelo$estado_vacinal,
  "Predita" = base_modelo$classe_predita
)
cat("\n=== MATRIZ DE CONFUSÃO (corte ajustado) ===\n")
print(matriz_confusao)

VP <- matriz_confusao["Completamente vacinada","Completamente vacinada"]
VN <- matriz_confusao["Parcialmente vacinada","Parcialmente vacinada"]
FP <- matriz_confusao["Parcialmente vacinada","Completamente vacinada"]
FN <- matriz_confusao["Completamente vacinada","Parcialmente vacinada"]

acuracia       <- (VP + VN) / sum(matriz_confusao)
sensibilidade  <- VP / (VP + FN)
especificidade <- VN / (VN + FP)
precisao       <- VP / (VP + FP)
f1             <- 2 * (precisao * sensibilidade) / (precisao + sensibilidade)

metricas <- data.frame(
  Metrica = c("Acuracia","Sensibilidade","Especificidade","Precisao","F1"),
  Valor   = round(c(acuracia, sensibilidade, especificidade,
                    precisao, f1) * 100, 2)
)
cat("\n=== MÉTRICAS DE DESEMPENHO ===\n")
print(metricas)

# =============================================================================
# 22. CURVA ROC E AUC
# =============================================================================
roc_modelo <- pROC::roc(base_modelo$estado_bin, probabilidades_final,
                        levels = c(0,1), direction = "<", quiet = TRUE)
area_roc   <- pROC::auc(roc_modelo)

cat("\n=== AUC ===\n")
print(area_roc)
print(ci.auc(roc_modelo))

# Guardar curva ROC em PNG
png("outputs/figuras/curva_roc.png", width = 600, height = 500, res = 100)
plot(roc_modelo, col = "blue", lwd = 2,
     main = "Curva ROC do Modelo Logístico Final")
abline(a = 0, b = 1, lty = 2, col = "red")
dev.off()

# =============================================================================
# 23. GRÁFICOS
# =============================================================================

# 23.1 Gráfico pizza — estado vacinal
prop_df <- data.frame(estado = levels(dados$estado_vacinal),
                      prop   = as.numeric(prop_pond)) %>%
  mutate(label = paste0(estado, "\n", round(prop*100,1), "%"))

p_pizza <- ggplot(prop_df, aes(x = "", y = prop, fill = estado)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  scale_fill_manual(values = c("Parcialmente vacinada" = "#E69F00",
                               "Completamente vacinada" = "#009E73")) +
  geom_text(aes(label = label), position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold") +
  labs(title = "Estado vacinal das crianças < 1 ano",
       subtitle = "Moçambique, IDS 2022-23 (ponderado)",
       fill = "Estado vacinal") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))
ggsave("outputs/figuras/grafico_pizza.png", p_pizza, width = 6, height = 5, dpi = 300)

# 23.2 Forest plot dos OR
dados_OR <- tabela_OR %>% filter(Variavel != "(Intercept)")

p_forest <- ggplot(dados_OR, aes(x = Odds_Ratio,
                                 y = reorder(Variavel, Odds_Ratio))) +
  geom_point(size = 3, color = "#009E73") +
  geom_errorbar(aes(xmin = IC_95_Inferior, xmax = IC_95_Superior),
                orientation = "y", width = 0.2) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "red") +
  scale_x_log10() +
  labs(title = "Odds Ratios do Modelo Final",
       x = "Odds Ratio e IC 95% (escala log)", y = "Variáveis") +
  theme_minimal()
ggsave("outputs/figuras/forest_plot.png", p_forest, width = 8, height = 6, dpi = 300)

# 23.3 Barras por escolaridade
prev_educ <- svyby(~I(estado_vacinal == "Completamente vacinada"),
                   ~escolaridade_mae, desenho, svymean, na.rm = TRUE)
prev_educ_df <- as.data.frame(prev_educ)
names(prev_educ_df)[2] <- "prop"

p_educ <- ggplot(prev_educ_df, aes(x = escolaridade_mae, y = prop,
                                   fill = escolaridade_mae)) +
  geom_col(width = 0.6, color = "black") +
  geom_text(aes(label = scales::percent(prop, accuracy = 0.1)),
            vjust = -0.5, size = 4) +
  scale_y_continuous(labels = scales::percent, limits = c(0, max(prev_educ_df$prop) * 1.2)) +
  labs(title = "Vacinação completa por escolaridade materna",
       x = "Escolaridade da mãe", y = "Proporção") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5, face = "bold"))
ggsave("outputs/figuras/bar_escolaridade.png", p_educ,
       width = 7, height = 5, dpi = 300)

# =============================================================================
# 24. MODELO COMPLEMENTAR: VARIÁVEIS DO PARCEIRO (só mães com parceiro)
# =============================================================================
# As variáveis do parceiro (V730, V701, V705) só existem para mães casadas ou em união
# (V501 = 1 ou 2). Incluí-las no modelo principal obrigaria a criar uma categoria "sem
# parceiro", colinear com o estado civil. Por isso o mesmo procedimento (stepwise com
# efeitos principais e interacções, reajuste com plano amostral, Wald, OR) é repetido
# aqui, só para as mães com parceiro.
base_parc <- droplevels(base[base$incluir_parceiro, ])
cat("\n=== MODELO COMPLEMENTAR (mães com parceiro) ===\n")
cat("n =", nrow(base_parc), "| eventos =", sum(base_parc$estado_bin), "(esperado ~1440 e 135)\n")

formula_parc <- reformulate(vars_modelo_parc, response = "estado_bin")
mp0 <- glm(formula_parc, data = base_parc, family = binomial)
cat("\n--- Modelo completo (parceiro) ---\n"); print(summary(mp0))

mp_step <- stepAIC(mp0, scope = list(lower = lower_f), direction = "both",
                   k = k_step, trace = FALSE)
cat("\n--- Stepwise, efeitos principais (parceiro) ---\n")
print(formula(mp_step)); print(summary(mp_step))

sel_p  <- attr(terms(mp_step), "term.labels")
alvo_p <- if (inter_todas) vars_modelo_parc else sel_p
mp <- tryCatch(
  stepAIC(mp_step,
          scope = list(lower = reformulate(sel_p),
                       upper = as.formula(paste("~ (", paste(alvo_p, collapse = " + "), ")^2"))),
          direction = "forward", k = k_step, trace = FALSE),
  error = function(e) {
    cat("Falhou a procura de interacções (parceiro):", conditionMessage(e), "\n")
    mp_step
  }
)
if (tem_interaccao(mp) && sep_detectada(mp)) {
  cat("AVISO: o modelo do parceiro com interacções tem separação quase completa. Mantém-se o\n",
      "modelo só com efeitos principais; justifica no texto.\n")
  mp <- mp_step
}
termos_parc <- attr(terms(mp), "term.labels")
cat("\nTermos do modelo seleccionado (parceiro):\n"); print(termos_parc)

desenho_parc <- subset(desenho, incluir_parceiro)
mp_svy <- svyglm(formula(mp), design = desenho_parc, family = quasibinomial())
cat("\n--- Modelo final com plano amostral (parceiro) ---\n"); print(summary(mp_svy))

wald_global_parc <- bind_rows(lapply(termos_parc, function(t) {
  r <- regTermTest(mp_svy, as.formula(paste("~", t)), method = "Wald")
  data.frame(Termo = t, F = unname(r$Ftest), gl = unname(r$df), Valor_p = as.numeric(r$p))
}))
cat("\n--- Wald globais (parceiro) ---\n"); print(wald_global_parc)

tabela_OR_parc <- tabela_or(mp_svy)
cat("\n--- Odds ratios (parceiro) ---\n"); print(tabela_OR_parc)

# =============================================================================
# 25. ANÁLISE DE SENSIBILIDADE: CRIANÇAS COM 9 OU MAIS MESES
# =============================================================================
# O sarampo só é administrado aos 9 meses; esta análise isola as crianças já elegíveis
# para todas as doses e permite ver os factores sem o efeito da idade.
cob_9 <- svyciprop(~I(estado_bin == 1), subset(desenho, B19 >= 9), method = "logit")
cat("\n=== COBERTURA PONDERADA, CRIANÇAS COM >= 9 MESES ===\n")
print(cob_9); print(confint(cob_9))

termos_9 <- setdiff(termos_final, "idade_crianca")
termos_9 <- termos_9[!grepl("idade_crianca", termos_9)]
tabela_OR_9 <- tryCatch({
  m9 <- svyglm(reformulate(c(termos_9, "B19"), response = "estado_bin"),
               design = subset(desenho_modelo, B19 >= 9),
               family = quasibinomial())
  cat("\n=== MODELO PONDERADO, CRIANÇAS COM >= 9 MESES ===\n")
  print(summary(m9))
  tabela_or(m9)
}, error = function(e) {
  message("Modelo >= 9 meses não estimado: ", conditionMessage(e))
  NULL
})
if (!is.null(tabela_OR_9)) print(tabela_OR_9)

# =============================================================================
# 26. EXPORTAÇÃO DOS RESULTADOS
# =============================================================================

# Tabelas
write.csv(resumo_na,           "outputs/Resumo_NA.csv", row.names = FALSE)
write.csv(descritiva_pond,     "outputs/Descritiva_ponderada.csv", row.names = FALSE)
write.csv(resultados_testes,   "outputs/Testes_associacao.csv", row.names = FALSE)
write.csv(wald_individual,     "outputs/Wald_individual.csv", row.names = FALSE)
write.csv(wald_global,         "outputs/Wald_global.csv", row.names = FALSE)
write.csv(tabela_OR,           "outputs/Odds_Ratios.csv", row.names = FALSE)
write.csv(tabela_OR_parc,      "outputs/Odds_Ratios_parceiro.csv", row.names = FALSE)
write.csv(wald_global_parc,    "outputs/Wald_global_parceiro.csv", row.names = FALSE)
if (!is.null(tabela_OR_9))
  write.csv(tabela_OR_9,       "outputs/Odds_Ratios_9meses_ou_mais.csv", row.names = FALSE)
write.csv(comparacao_modelos,  "outputs/Comparacao_Pseudo_R2.csv", row.names = FALSE)
write.csv(resultados_HL,       "outputs/Hosmer_Lemeshow.csv", row.names = FALSE)
write.csv(vif_tabela,          "outputs/VIF.csv", row.names = FALSE)
write.csv(metricas,            "outputs/Metricas_desempenho.csv", row.names = FALSE)
write.csv(as.data.frame.matrix(matriz_confusao),
          "outputs/Matriz_confusao.csv")
write.csv(data.frame(AUC = as.numeric(area_roc)),
          "outputs/AUC.csv", row.names = FALSE)

# Modelos
saveRDS(modelo_completo, "outputs/modelo_completo.rds")
saveRDS(modelo_step,     "outputs/modelo_stepwise.rds")
saveRDS(modelo_final_glm,"outputs/modelo_final_glm.rds")
saveRDS(modelo1,         "outputs/modelo1_ponderado.rds")
saveRDS(modelo2,         "outputs/modelo2_ponderado.rds")
saveRDS(modelo3,         "outputs/modelo3_final.rds")
saveRDS(mp_svy,          "outputs/modelo_parceiro.rds")

# =============================================================================
# 27. RESUMO FINAL NO CONSOLE
# =============================================================================
cat("\n=========================================================\n")
cat("ANÁLISE CONCLUÍDA\n")
cat("=========================================================\n")
cat("Tabelas em outputs/ (CSV) e figuras em outputs/figuras/ (PNG).\n")
cat("Antes de escrever o texto, confirma:\n")
cat(" - 174 completas / 1774 parciais e cobertura ponderada ~ 0.0755\n")
cat(" - mapeamento da religião no codebook (códigos 3 a 6)\n")
cat(" - se entraram interacções nos modelos finais (secções 14 e 24)\n")
cat("=========================================================\n")
