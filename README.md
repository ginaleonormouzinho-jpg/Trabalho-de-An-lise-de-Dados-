###############################################################################
# EXAME DE RECORRÊNCIA - ANÁLISE DE DADOS (UEM)
# Analise dos Factores associados ao estado vacinal de crianças com menos de 1 ano
# IDS Moçambique 2022-23
#
# Estrutura:
#   1. Configuração e importação
#   2. Variável dependente (regra do enunciado)
#   3. Recodificação das variáveis explicativas
#   4. Plano amostral
#   5. Análise exploratória ponderada e testes de Rao-Scott
#   5b. Caracterização do estado vacinal (objectivo 2)
#   6. Selecção de variáveis (stepwise, com interacções) e modelo final
#   7. Odds ratios, testes de Wald, multicolinearidade
#   8. Qualidade do ajustamento (ROC, calibração, R2)
#   9. Análise de sensibilidade (9-11 meses) e modelo com variáveis do parceiro
#  10. Gráficos e resumo da amostra
###############################################################################

#==============================================================================
# 1. CONFIGURAÇÃO E IMPORTAÇÃO
#==============================================================================
rm(list = ls())
options(scipen = 999, digits = 4, width = 120)
options(survey.lonely.psu = "adjust")

pacotes <- c("survey", "dplyr", "ggplot2", "pROC", "car")
faltam <- pacotes[!pacotes %in% rownames(installed.packages())]
if (length(faltam) > 0) install.packages(faltam, dependencies = TRUE)
invisible(lapply(pacotes, library, character.only = TRUE))

cat("Seleccione o ficheiro dados_criancas_menores_1ano.csv\n")
arquivo_base <- file.choose()
pasta_resultados <- file.path(dirname(arquivo_base), "resultados_exame_recorrencia")
if (!dir.exists(pasta_resultados)) dir.create(pasta_resultados, recursive = TRUE)

guardar <- function(x, nome) {
  write.csv(x, file.path(pasta_resultados, nome),
            row.names = FALSE, fileEncoding = "UTF-8")
}


base_original <- read.csv("C:/Users/asus/Downloads/dados_criancas_menores_1ano.csv")

names(base_original) <- sub("^\ufeff", "", names(base_original))


variaveis_necessarias <- c(
  "CASEID", "BIDX", "B19", "B4", "V005", "V021", "V022", "V024",
  "H2", "H3", "H5", "H7", "H4", "H6", "H8", "H9",
  "M14", "M70", "M15", "V130", "V025", "V137", "V106",
  "V013", "V730", "V701", "V501", "V190", "V705", "V717",
  "V157", "V158", "V159"
)
em_falta <- setdiff(variaveis_necessarias, names(base_original))
if (length(em_falta) > 0) stop("Faltam variáveis: ", paste(em_falta, collapse = ", "))

num <- setdiff(variaveis_necessarias, "CASEID")
base_original[num] <- lapply(base_original[num],
                             function(x) suppressWarnings(as.numeric(as.character(x))))

# Auditoria inicial
auditoria <- data.frame(
  indicador = c("Observações", "Linhas duplicadas", "CASEID+BIDX duplicados",
                "Idade fora de 0-11 ou omissa", "Peso omisso ou não positivo",
                "Conglomerado (V021) omisso", "Estrato (V022) omisso"),
  valor = c(nrow(base_original),
            sum(duplicated(base_original)),
            sum(duplicated(base_original[c("CASEID", "BIDX")])),
            sum(is.na(base_original$B19) | base_original$B19 < 0 | base_original$B19 > 11),
            sum(is.na(base_original$V005) | base_original$V005 <= 0),
            sum(is.na(base_original$V021)),
            sum(is.na(base_original$V022)))
)
print(auditoria)
guardar(auditoria, "01_auditoria.csv")

# DPT e pentavalente repetem as mesmas doses nesta base: conta-se só uma série
if (all(c("H51", "H52", "H53") %in% names(base_original))) {
  concord <- data.frame(
    comparacao = c("H3/H51", "H5/H52", "H7/H53"),
    discordancias = c(sum(base_original$H3 != base_original$H51, na.rm = TRUE),
                      sum(base_original$H5 != base_original$H52, na.rm = TRUE),
                      sum(base_original$H7 != base_original$H53, na.rm = TRUE))
  )
  print(concord)
  guardar(concord, "02_concordancia_DPT_pentavalente.csv")
}

#==============================================================================
# 2. VARIÁVEL DEPENDENTE
#==============================================================================
# Regra do enunciado:
#  - Dose recebida: códigos 1, 2 ou 3.
#  - Dose NÃO recebida: código 0, código 8 (não sabe) e valores em falta.
#  - Completa = BCG + 3 DPT + 3 pólio + 1 sarampo (8 doses).
#  - H0 (pólio à nascença) não entra; H51-H53 não entram (repetem H3, H5, H7).
indicador_dose <- function(x) as.integer(x %in% c(1, 2, 3))

base <- base_original %>%
  mutate(
    bcg = indicador_dose(H2),
    dpt1 = indicador_dose(H3), dpt2 = indicador_dose(H5), dpt3 = indicador_dose(H7),
    polio1 = indicador_dose(H4), polio2 = indicador_dose(H6), polio3 = indicador_dose(H8),
    sarampo = indicador_dose(H9),
    total_doses = bcg + dpt1 + dpt2 + dpt3 + polio1 + polio2 + polio3 + sarampo,
    vacinacao_completa = as.integer(total_doses == 8),
    estado_vacinal = factor(vacinacao_completa, levels = c(0, 1),
                            labels = c("Parcialmente vacinada", "Completamente vacinada")),
    # Marcador: pelo menos uma dose com código 8 ou em falta (informação incerta)
    dose_incerta = as.integer(if_any(c(H2, H3, H5, H7, H4, H6, H8, H9),
                                     ~ is.na(.x) | .x == 8)),
    idade_grupo = factor(
      case_when(B19 <= 5 ~ "0-5 meses", B19 <= 8 ~ "6-8 meses", TRUE ~ "9-11 meses"),
      levels = c("0-5 meses", "6-8 meses", "9-11 meses")),
    peso = V005 / 1000000
  )

cat("\nDistribuição do desfecho (não ponderada):\n")
print(table(base$estado_vacinal))
cat("Crianças com pelo menos uma dose incerta (código 8 ou em falta):",
    sum(base$dose_incerta), "\n")

#==============================================================================
# 3. RECODIFICAÇÃO DAS VARIÁVEIS EXPLICATIVAS
#==============================================================================
base <- base %>%
  mutate(
    sexo_crianca = factor(B4, levels = 1:2, labels = c("Masculino", "Feminino")),
    residencia   = factor(V025, levels = 1:2, labels = c("Urbana", "Rural")),
    provincia    = factor(V024),   # códigos de V024; confirmar os rótulos no codebook do IDS
    riqueza = factor(V190, levels = 1:5,
                     labels = c("Mais pobre", "Segundo", "Intermédio", "Quarto", "Mais rico")),
    criancas_ate5 = factor(
      case_when(V137 %in% 0:1 ~ "0-1 criança", V137 >= 2 ~ "2 ou mais crianças"),
      levels = c("0-1 criança", "2 ou mais crianças")),
    
    escolaridade_mae = factor(
      case_when(V106 == 0 ~ "Sem escolaridade", V106 == 1 ~ "Primário",
                V106 %in% 2:3 ~ "Secundário ou superior"),
      levels = c("Sem escolaridade", "Primário", "Secundário ou superior")),
    # Idade da mãe em grupos de 5 anos (descrição e testes de associação)
    idade_mae = factor(V013, levels = 1:7,
                       labels = c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")),
    # Versão agrupada para o modelo (poucos eventos: 164)
    idade_mae_mod = factor(
      case_when(V013 %in% 1:2 ~ "15-24 anos", V013 %in% 3:4 ~ "25-34 anos", V013 %in% 5:7 ~ "35-49 anos"),
      levels = c("15-24 anos", "25-34 anos", "35-49 anos")),
    estado_civil = factor(
      case_when(V501 %in% 1:2 ~ "Em união", V501 %in% c(0, 3, 4, 5) ~ "Sem união actual"),
      levels = c("Sem união actual", "Em união")),
    ocupacao_mae = factor(
      case_when(V717 == 0 ~ "Sem ocupação", V717 >= 1 & V717 <= 96 ~ "Com ocupação"),
      levels = c("Sem ocupação", "Com ocupação")),
    
    consultas_antenatais = factor(
      case_when(is.na(M14) | M14 >= 98 ~ NA_character_,
                M14 == 0 ~ "Nenhuma", M14 <= 3 ~ "1-3 consultas", TRUE ~ "4 ou mais"),
      levels = c("Nenhuma", "1-3 consultas", "4 ou mais")),
    consulta_posnatal = factor(
      case_when(M70 == 0 ~ "Não", M70 == 1 ~ "Sim"), levels = c("Não", "Sim")),
    # 11-12 domicílio; 21-36 unidade sanitária; 96 (outro) fica omisso
    local_parto = factor(
      case_when(M15 %in% 11:12 ~ "Casa", M15 %in% 21:36 ~ "Unidade sanitária"),
      levels = c("Casa", "Unidade sanitária")),
    
    exposicao_media = factor(
      case_when(V157 %in% 1:3 | V158 %in% 1:3 | V159 %in% 1:3 ~ "Exposta",
                V157 %in% 0 & V158 %in% 0 & V159 %in% 0 ~ "Não exposta"),
      levels = c("Não exposta", "Exposta")),
    
    # Parceiro (modelo complementar)
    idade_parceiro = factor(
      case_when(is.na(V730) | V730 < 15 | V730 > 94 ~ NA_character_,
                V730 <= 19 ~ "15-19", V730 <= 24 ~ "20-24", V730 <= 29 ~ "25-29",
                V730 <= 34 ~ "30-34", V730 <= 39 ~ "35-39", V730 <= 44 ~ "40-44",
                TRUE ~ "45 ou mais"),
      levels = c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45 ou mais")),
    idade_parceiro_mod = factor(
      case_when(is.na(V730) | V730 < 15 | V730 > 94 ~ NA_character_,
                V730 <= 24 ~ "15-24 anos", V730 <= 34 ~ "25-34 anos",
                V730 <= 44 ~ "35-44 anos", TRUE ~ "45 ou mais"),
      levels = c("15-24 anos", "25-34 anos", "35-44 anos", "45 ou mais")),
    escolaridade_parceiro = factor(
      case_when(V701 == 0 ~ "Sem escolaridade", V701 == 1 ~ "Primário",
                V701 %in% 2:3 ~ "Secundário ou superior"),
      levels = c("Sem escolaridade", "Primário", "Secundário ou superior")),
    ocupacao_parceiro = factor(
      case_when(V705 == 0 ~ "Sem ocupação", V705 >= 1 & V705 <= 96 ~ "Com ocupação"),
      levels = c("Sem ocupação", "Com ocupação"))
  )

# ---- RELIGIÃO -----------------------------------------------------------------
# O dicionário não traz os rótulos de V130.
mapa_religiao <- c("1" = "Católica", "2" = "Islâmica", "3" = "Protestante",
                   "4" = "Protestante", "5" = "Outra", "6" = "Outra", "96" = "Outra")
cat("\nCódigos de V130 na base:\n"); print(table(base$V130, useNA = "ifany"))
stopifnot(all(as.character(na.omit(base$V130)) %in% names(mapa_religiao)))

base$religiao <- factor(unname(mapa_religiao[as.character(base$V130)]),
                        levels = c("Católica", "Protestante", "Islâmica", "Outra"))
usar_religiao <- TRUE

#==============================================================================
# 4. PLANO AMOSTRAL
#==============================================================================
vars_candidatas <- c("idade_grupo", "sexo_crianca", "residencia", "riqueza",
                     "criancas_ate5", "escolaridade_mae", "idade_mae_mod",
                     "estado_civil", "consultas_antenatais", "consulta_posnatal",
                     "local_parto", "ocupacao_mae", "exposicao_media", "religiao")
vars_bivariadas <- c("idade_grupo", "sexo_crianca", "residencia", "riqueza",
                     "criancas_ate5", "escolaridade_mae", "idade_mae",
                     "estado_civil", "consultas_antenatais", "consulta_posnatal",
                     "local_parto", "ocupacao_mae", "exposicao_media", "religiao",
                     "idade_parceiro", "escolaridade_parceiro", "ocupacao_parceiro")
vars_parceiro <- c("idade_parceiro_mod", "escolaridade_parceiro", "ocupacao_parceiro")

stopifnot(all(!is.na(base$peso) & base$peso > 0), all(!is.na(base$V021)), all(!is.na(base$V022)))

# Casos completos nas variáveis do modelo (o desenho é construído na base
# inteira; os subconjuntos são domínios, nunca amostras novas)
base$cc_principal <- as.integer(complete.cases(base[, vars_candidatas]))
base$cc_parceiro  <- as.integer(base$cc_principal == 1 & complete.cases(base[, vars_parceiro]))

criar_desenho <- function(dados) {
  svydesign(ids = ~V021, strata = ~V022, weights = ~peso, data = dados, nest = TRUE)
}
desenho_base <- criar_desenho(base)
cat("\nDesenho amostral:\n"); print(summary(desenho_base))

#==============================================================================
# 5. ANÁLISE EXPLORATÓRIA PONDERADA E TESTES DE ASSOCIAÇÃO
#==============================================================================
cobertura <- function(desenho) {
  r <- svyciprop(~I(vacinacao_completa == 1), desenho, method = "logit", na.rm = TRUE)
  ic <- confint(r)
  data.frame(cobertura_pct = 100 * as.numeric(r), IC95_inf = 100 * ic[1], IC95_sup = 100 * ic[2])
}

# Resultado principal: regra do enunciado (8 e NA = dose não recebida)
cob_global <- cobertura(desenho_base)
cat("\nCobertura ponderada de vacinação completa (regra do enunciado):\n"); print(cob_global)

# Para comparação: excluindo as crianças com dose incerta
cob_excl <- cobertura(subset(desenho_base, dose_incerta == 0))
cat("Cobertura excluindo crianças com dose incerta (apenas comparação):\n"); print(cob_excl)

guardar(rbind(cbind(criterio = "Regra do enunciado (N = 1948)", cob_global),
              cbind(criterio = "Excluindo dose incerta", cob_excl)),
        "03_cobertura_global_ponderada.csv")

# Tabela descritiva: n, % ponderada da amostra e cobertura ponderada por categoria
tabela_descritiva <- function(v, desenho) {
  f <- as.formula(paste0("~", v))
  n_cat <- table(desenho$variables[[v]])
  pond <- svytable(f, desenho)
  cob <- tryCatch(
    svyby(~vacinacao_completa, f, desenho, svyciprop, vartype = "ci",
          method = "logit", na.rm = TRUE),
    error = function(e)
      svyby(~vacinacao_completa, f, desenho, svymean, vartype = "ci", na.rm = TRUE))
  i <- match(names(n_cat), as.character(cob[[v]]))
  data.frame(variavel = v, categoria = names(n_cat), n = as.integer(n_cat),
             pct_ponderada = 100 * as.numeric(pond) / sum(pond),
             cobertura_pct = 100 * cob$vacinacao_completa[i],
             IC95_inf = pmax(0, 100 * cob$ci_l[i]),
             IC95_sup = pmin(100, 100 * cob$ci_u[i]),
             row.names = NULL, stringsAsFactors = FALSE)
}
descritiva <- do.call(rbind, lapply(vars_bivariadas, function(v) {
  tryCatch(tabela_descritiva(v, desenho_base),
           error = function(e) { message("Descritiva falhou em ", v, ": ", e$message); NULL })
}))
print(descritiva)
guardar(descritiva, "04_descritiva_ponderada.csv")

# Testes de associação de Rao-Scott
teste_raoscott <- function(v, desenho) {
  tryCatch({
    z <- svychisq(as.formula(paste("~vacinacao_completa +", v)), desenho, statistic = "F")
    data.frame(variavel = v, F = unname(z$statistic), p_valor = z$p.value)
  }, error = function(e) data.frame(variavel = v, F = NA_real_, p_valor = NA_real_))
}
raoscott <- do.call(rbind, lapply(vars_bivariadas, teste_raoscott, desenho = desenho_base))
raoscott$decisao <- ifelse(is.na(raoscott$p_valor), "Não estimado",
                           ifelse(raoscott$p_valor < 0.05, "Significativa", "Não significativa"))
rownames(raoscott) <- NULL
print(raoscott)
guardar(raoscott, "05_testes_Rao_Scott.csv")

#==============================================================================
# 5b. CARACTERIZAÇÃO DO ESTADO VACINAL (OBJECTIVO 2)
#==============================================================================
# Estimativas ponderadas com IC 95% na escala logit, sempre no desenho da base
# inteira. O subconjunto das crianças de 9-11 meses é um domínio do desenho
# (subset), nunca uma base nova.
desenho_obj2 <- update(desenho_base, zero_dose = as.integer(dpt1 == 0))
desenho_obj2_9_11 <- subset(desenho_obj2, B19 >= 9)

nomes_doses <- c(bcg = "BCG", dpt1 = "DPT 1", dpt2 = "DPT 2", dpt3 = "DPT 3",
                 polio1 = "Poliomielite 1", polio2 = "Poliomielite 2",
                 polio3 = "Poliomielite 3", sarampo = "Sarampo")

# Proporção (%) com IC 95% logit de uma variável 0/1 do desenho
prop_logit <- function(v, desenho) {
  r  <- svyciprop(as.formula(paste0("~I(", v, " == 1)")), desenho, method = "logit")
  ic <- confint(r)
  c(pct = 100 * as.numeric(r), inf = 100 * as.numeric(ic[1]), sup = 100 * as.numeric(ic[2]))
}

# (a) Cobertura por dose: todas as crianças (0-11 meses) e só as de 9-11 meses
cob_doses <- do.call(rbind, lapply(names(nomes_doses), function(v) {
  t0 <- prop_logit(v, desenho_obj2)
  t9 <- prop_logit(v, desenho_obj2_9_11)
  data.frame(dose = nomes_doses[[v]],
             n_recebeu = sum(base[[v]]),
             cobertura_pct = t0[["pct"]], IC95_inf = t0[["inf"]], IC95_sup = t0[["sup"]],
             cobertura_9_11_pct = t9[["pct"]],
             IC95_9_11_inf = t9[["inf"]], IC95_9_11_sup = t9[["sup"]],
             row.names = NULL, stringsAsFactors = FALSE)
}))
cat("\nCobertura por dose (ponderada, IC 95%):\n"); print(cob_doses)
guardar(cob_doses, "05b_cobertura_por_dose.csv")

# (b) Número de doses recebidas (0 a 8): contagem sem pesos e percentagem ponderada
n_bruto <- as.data.frame(table(n_doses = base$total_doses), stringsAsFactors = FALSE)
names(n_bruto)[2] <- "n"
tb_doses <- svytable(~total_doses, desenho_obj2)
dist_doses <- data.frame(n_doses = names(tb_doses),
                         pct_ponderada = 100 * as.numeric(prop.table(tb_doses)),
                         stringsAsFactors = FALSE)
dist_doses <- merge(n_bruto, dist_doses, by = "n_doses", all = TRUE)
dist_doses <- dist_doses[order(as.numeric(dist_doses$n_doses)), ]
cat("\nDistribuição do número de doses recebidas (0-8):\n"); print(dist_doses, row.names = FALSE)
guardar(dist_doses, "05c_numero_de_doses.csv")

# (c) Crianças zero-dose (sem a 1.ª dose de DPT; definição operacional) e crianças
#     sem nenhuma das oito doses
base$nenhuma_dose <- as.integer(base$total_doses == 0)
desenho_obj2 <- update(desenho_obj2, nenhuma_dose = as.integer(total_doses == 0))
desenho_obj2_9_11 <- subset(desenho_obj2, B19 >= 9)
linha_ind <- function(nome, v, desenho, grupo) {
  p <- prop_logit(v, desenho)
  data.frame(indicador = nome, grupo = grupo, pct = p[["pct"]],
             IC95_inf = p[["inf"]], IC95_sup = p[["sup"]])
}
zero_tab <- rbind(
  linha_ind("Zero-dose (sem DPT 1)", "zero_dose", desenho_obj2, "0-11 meses"),
  linha_ind("Zero-dose (sem DPT 1)", "zero_dose", desenho_obj2_9_11, "9-11 meses"),
  linha_ind("Nenhuma das 8 doses", "nenhuma_dose", desenho_obj2, "0-11 meses"),
  linha_ind("Nenhuma das 8 doses", "nenhuma_dose", desenho_obj2_9_11, "9-11 meses"))
cat("\nCrianças zero-dose e sem nenhuma dose (ponderado):\n"); print(zero_tab, row.names = FALSE)
guardar(zero_tab, "05d_zero_dose.csv")

# (d) Perda ao longo do calendário nas crianças de 9-11 meses, que já tiveram
#     tempo para receber todas as doses (estimativas pontuais, sem IC)
cob9 <- function(d) cob_doses$cobertura_9_11_pct[cob_doses$dose == d]
perda_tab <- data.frame(
  indicador = c("Abandono DPT 1 a DPT 3", "Abandono Poliomielite 1 a 3", "Perda DPT 3 a Sarampo"),
  calculo = c("(DPT1 - DPT3) / DPT1", "(Polio1 - Polio3) / Polio1", "(DPT3 - Sarampo) / DPT3"),
  perda_relativa_pct = c(100 * (cob9("DPT 1") - cob9("DPT 3")) / cob9("DPT 1"),
                         100 * (cob9("Poliomielite 1") - cob9("Poliomielite 3")) / cob9("Poliomielite 1"),
                         100 * (cob9("DPT 3") - cob9("Sarampo")) / cob9("DPT 3")))
cat("\nPerda ao longo do calendário (9-11 meses):\n"); print(perda_tab, row.names = FALSE)
guardar(perda_tab, "05e_perda_calendario.csv")

# (e) Vacinação completa por mês de idade (0 a 11 meses)
por_mes <- tryCatch(
  svyby(~vacinacao_completa, ~B19, desenho_base, svyciprop, vartype = "ci",
        method = "logit", na.rm = TRUE),
  error = function(e)
    svyby(~vacinacao_completa, ~B19, desenho_base, svymean, vartype = "ci", na.rm = TRUE))
meses <- as.numeric(as.character(por_mes$B19))
por_mes_tab <- data.frame(
  idade_meses = meses,
  n = as.integer(table(base$B19)[as.character(meses)]),
  cobertura_pct = 100 * por_mes$vacinacao_completa,
  IC95_inf = pmax(0, 100 * por_mes$ci_l),
  IC95_sup = pmin(100, 100 * por_mes$ci_u))
cat("\nVacinação completa por mês de idade:\n"); print(por_mes_tab, row.names = FALSE)
guardar(por_mes_tab, "05f_cobertura_por_mes_de_idade.csv")

# (f) Vacinação completa por província (descritivo; poucos casos por província)
prov_tab <- tabela_descritiva("provincia", desenho_base)
prov_rs <- teste_raoscott("provincia", desenho_base)
cat("\nVacinação completa por província (código V024):\n"); print(prov_tab)
cat("Teste de Rao-Scott (província): F =", round(prov_rs$F, 2),
    "| p =", signif(prov_rs$p_valor, 3), "\n")
guardar(prov_tab, "05g_cobertura_por_provincia.csv")

# Gráficos do objectivo 2
graf_dose_dados <- rbind(
  data.frame(dose = cob_doses$dose, grupo = "0-11 meses", pct = cob_doses$cobertura_pct,
             inf = cob_doses$IC95_inf, sup = cob_doses$IC95_sup),
  data.frame(dose = cob_doses$dose, grupo = "9-11 meses", pct = cob_doses$cobertura_9_11_pct,
             inf = cob_doses$IC95_9_11_inf, sup = cob_doses$IC95_9_11_sup))
graf_dose_dados$dose <- factor(graf_dose_dados$dose, levels = unname(nomes_doses))
graf_dose <- ggplot(graf_dose_dados, aes(x = dose, y = pct, fill = grupo)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = inf, ymax = sup),
                position = position_dodge(width = 0.8), width = 0.25) +
  labs(title = "Cobertura ponderada por dose (IC 95%)", x = NULL,
       y = "Cobertura (%)", fill = "Idade") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(pasta_resultados, "05h_cobertura_por_dose.png"),
       graf_dose, width = 9, height = 5, dpi = 300)

graf_mes <- ggplot(por_mes_tab, aes(x = idade_meses, y = cobertura_pct)) +
  geom_ribbon(aes(ymin = IC95_inf, ymax = IC95_sup), alpha = 0.2, fill = "steelblue") +
  geom_line(colour = "steelblue", linewidth = 1) +
  geom_point(colour = "steelblue", size = 2) +
  scale_x_continuous(breaks = 0:11) +
  labs(title = "Vacinação completa segundo a idade da criança (ponderada, IC 95%)",
       x = "Idade (meses)", y = "Vacinação completa (%)") +
  theme_minimal()
ggsave(file.path(pasta_resultados, "05i_cobertura_por_mes.png"),
       graf_mes, width = 8, height = 5, dpi = 300)

#==============================================================================
# 6. SELECÇÃO DE VARIÁVEIS (STEPWISE) E MODELO FINAL
#==============================================================================
# Passo 1: selecção SEM plano amostral (permitido pelo enunciado), com glm.
# Parte-se do modelo com todos os efeitos principais e permite-se que o stepwise
# (critério AIC, nos dois sentidos) adicione interacções de 1.ª ordem.
# Não se usam TODAS as interacções possíveis: com cerca de 160 eventos o modelo
# seria instável. A idade da criança fica sempre no modelo (limite inferior).
dados_cc <- base %>% filter(cc_principal == 1)

interaccoes <- c("residencia:riqueza", "residencia:escolaridade_mae",
                 "residencia:local_parto", "escolaridade_mae:local_parto")

f_min   <- as.formula("vacinacao_completa ~ idade_grupo")
f_main  <- as.formula(paste("vacinacao_completa ~", paste(vars_candidatas, collapse = " + ")))
f_upper <- as.formula(paste("vacinacao_completa ~",
                            paste(c(vars_candidatas, interaccoes), collapse = " + ")))

glm_inicial <- suppressWarnings(glm(f_main, data = dados_cc, family = binomial))
modelo_step <- suppressWarnings(step(glm_inicial,
                                     scope = list(lower = f_min, upper = f_upper),
                                     direction = "both", trace = 0))
cat("\nModelo seleccionado pelo stepwise (AIC):\n"); print(formula(modelo_step))
guardar(as.data.frame(modelo_step$anova), "06_passos_stepwise.csv")

formula_final <- formula(modelo_step)
termos_final  <- attr(terms(modelo_step), "term.labels")
cat("Interacções retidas:", ifelse(any(grepl(":", termos_final)),
                                   paste(grep(":", termos_final, value = TRUE), collapse = ", "),
                                   "nenhuma"), "\n")

# Passo 2: reajustar o modelo seleccionado com o plano amostral
desenho_cc <- subset(desenho_base, cc_principal == 1)
modelo_final <- svyglm(formula_final, design = desenho_cc, family = quasibinomial(link = "logit"))
print(summary(modelo_final))

#==============================================================================
# 7. ODDS RATIOS, TESTES DE WALD E MULTICOLINEARIDADE
#==============================================================================
# IC com distribuição t e graus de liberdade do desenho
extrair_or <- function(modelo) {
  co <- summary(modelo)$coefficients
  tcrit <- qt(0.975, df = modelo$df.residual)
  data.frame(termo = rownames(co), beta = co[, 1], erro_padrao = co[, 2],
             OR = exp(co[, 1]),
             IC95_inf = exp(co[, 1] - tcrit * co[, 2]),
             IC95_sup = exp(co[, 1] + tcrit * co[, 2]),
             estatistica_t = co[, 3], p_valor = co[, 4], row.names = NULL)
}
or_final <- extrair_or(modelo_final)
print(or_final)
guardar(or_final, "07_modelo_final_OR_IC95.csv")
# ATENÇÃO: se houver interacções, os OR dos efeitos principais referem-se à
# categoria de referência da outra variável. Interpretar as combinações.

or_interaccoes <- function(modelo, dados) {
  b <- coef(modelo)
  tcrit <- qt(0.975, df = modelo$df.residual)
  saida <- list()
  for (t in grep(":", attr(terms(modelo), "term.labels"), value = TRUE)) {
    v <- strsplit(t, ":")[[1]]
    for (ord in list(v, rev(v))) {
      A <- ord[1]; B <- ord[2]
      la <- levels(dados[[A]]); lb <- levels(dados[[B]])
      for (a in la) for (bb in lb[-1]) {
        nB <- paste0(B, bb); nA <- paste0(A, a)
        cand <- c(paste0(nA, ":", nB), paste0(nB, ":", nA))
        ni <- cand[cand %in% names(b)]
        nomes <- c(nB, if (a != la[1]) ni)
        if (!all(nomes %in% names(b))) next
        cc <- svycontrast(modelo, setNames(rep(1, length(nomes)), nomes))
        est <- as.numeric(cc); se <- as.numeric(SE(cc))
        saida[[length(saida) + 1]] <- data.frame(
          interaccao = t,
          efeito_de = paste0(B, ": ", bb, " vs ", lb[1]),
          dentro_de = paste0(A, " = ", a),
          OR = exp(est), IC95_inf = exp(est - tcrit * se), IC95_sup = exp(est + tcrit * se))
      }
    }
  }
  if (length(saida) > 0) do.call(rbind, saida) else NULL
}
or_inter <- or_interaccoes(modelo_final, dados_cc)
if (!is.null(or_inter)) {
  cat("\nRazões de chances combinadas (interpretar estas, não os efeitos principais):\n")
  print(or_inter)
  guardar(or_inter, "07b_OR_combinadas_interaccoes.csv")
} else {
  cat("\nO modelo final não tem interacções.\n")
}

wald_termos <- function(modelo, termos) {
  do.call(rbind, lapply(termos, function(t) {
    tryCatch({
      z <- regTermTest(modelo, as.formula(paste("~", t)))
      data.frame(termo = t, F = as.numeric(z$Ftest[1]), p_valor = as.numeric(z$p))
    }, error = function(e) data.frame(termo = t, F = NA_real_, p_valor = NA_real_))
  }))
}
wald_final <- wald_termos(modelo_final, termos_final)
print(wald_final)
guardar(wald_final, "08_testes_Wald_por_termo.csv")

# VIF (modelo sem interacções, com os mesmos efeitos principais)
termos_principais <- setdiff(termos_final, grep(":", termos_final, value = TRUE))
vif_tab <- tryCatch({
  g <- glm(reformulate(termos_principais, response = "vacinacao_completa"),
           data = dados_cc, family = binomial)
  v <- as.data.frame(car::vif(g)); v$termo <- rownames(v); rownames(v) <- NULL; v
}, error = function(e) NULL)
print(vif_tab)
if (!is.null(vif_tab)) guardar(vif_tab, "09_VIF.csv")

#==============================================================================
# 8. QUALIDADE DO AJUSTAMENTO
#==============================================================================
y_obs <- as.numeric(modelo_final$y)
p_prev <- as.numeric(modelo_final$fitted.values)
stopifnot(length(p_prev) == nrow(dados_cc))

curva_roc <- roc(response = y_obs, predictor = p_prev, levels = c(0, 1),
                 direction = "<", quiet = TRUE)
auc_ic <- ci.auc(curva_roc)
corte <- as.data.frame(coords(curva_roc, "best", best.method = "youden",
                              ret = c("threshold", "sensitivity", "specificity")))
cat("\nAUC do modelo principal (ROC não ponderada, amostra de ajuste):",
    round(as.numeric(auc(curva_roc)), 4), "\n")
print(auc_ic)
cat("ATENÇÃO: este AUC é inflacionado pela idade (quem tem <9 meses quase não pode estar completo).\n")
print(corte)

png(file.path(pasta_resultados, "10_curva_ROC_principal.png"), width = 1200, height = 900, res = 140)
plot(curva_roc, legacy.axes = TRUE, col = "blue", lwd = 3, print.auc = TRUE,
     main = "Curva ROC - modelo principal")
dev.off()

# Calibração descritiva por decis de risco (ponderada)
calibracao <- dados_cc %>%
  mutate(prev = p_prev, decil = ntile(p_prev, 10)) %>%
  group_by(decil) %>%
  summarise(n = n(),
            observada_pct = 100 * weighted.mean(vacinacao_completa, peso),
            prevista_pct  = 100 * weighted.mean(prev, peso), .groups = "drop")
print(calibracao)
guardar(calibracao, "11_calibracao_decis.csv")

# Pseudo-R2 (Nagelkerke)
n_cc <- nrow(dados_cc)
r2_cox <- 1 - exp((modelo_step$deviance - modelo_step$null.deviance) / n_cc)
r2_max <- 1 - exp(-modelo_step$null.deviance / n_cc)
r2_nagelkerke <- r2_cox / r2_max
cat("R2 de Nagelkerke (glm sem pesos):", round(r2_nagelkerke, 4), "\n")
guardar(data.frame(medida = c("AUC", "AUC_IC95_inf", "AUC_IC95_sup", "R2_Nagelkerke_sem_pesos"),
                   valor = c(as.numeric(auc(curva_roc)), auc_ic[1], auc_ic[3], r2_nagelkerke)),
        "11b_AUC_R2.csv")

#==============================================================================
# 9. SENSIBILIDADE (9-11 MESES) E MODELO COM VARIÁVEIS DO PARCEIRO
#==============================================================================
# 9a. Só crianças com 9-11 meses: já podem ter recebido todas as doses, logo a
#     idade deixa de definir o desfecho. B19 entra como variável contínua.
termos_sens <- setdiff(termos_final, "idade_grupo")
vars_sens <- unique(unlist(strsplit(termos_sens, ":")))
base$cc_sens <- as.integer(base$B19 >= 9 & complete.cases(base[, vars_sens, drop = FALSE]))
desenho_base2 <- criar_desenho(base)           # mesma amostra, com a nova marca de domínio
desenho_sens <- subset(desenho_base2, cc_sens == 1)
n_sens <- sum(base$cc_sens == 1)
ev_sens <- sum(base$vacinacao_completa[base$cc_sens == 1])
cat("\nSensibilidade 9-11 meses: N =", n_sens, "| completas =", ev_sens, "\n")

modelo_sens <- tryCatch(
  svyglm(reformulate(c("B19", termos_sens), response = "vacinacao_completa"),
         design = desenho_sens, family = quasibinomial(link = "logit")),
  error = function(e) { message("Modelo de sensibilidade falhou: ", e$message); NULL })

if (!is.null(modelo_sens)) {
  print(summary(modelo_sens))
  or_sens <- extrair_or(modelo_sens)
  print(or_sens)
  guardar(or_sens, "12_sensibilidade_9_11_OR_IC95.csv")
  guardar(wald_termos(modelo_sens, c("B19", termos_sens)), "13_sensibilidade_Wald.csv")
  dados_sens <- base %>% filter(cc_sens == 1)
  or_inter_sens <- or_interaccoes(modelo_sens, dados_sens)
  if (!is.null(or_inter_sens)) {
    print(or_inter_sens)
    guardar(or_inter_sens, "12b_sensibilidade_OR_combinadas.csv")
  }
  
  roc_sens <- roc(response = as.numeric(modelo_sens$y),
                  predictor = as.numeric(modelo_sens$fitted.values),
                  levels = c(0, 1), direction = "<", quiet = TRUE)
  cat("AUC no modelo 9-11 meses:", round(as.numeric(auc(roc_sens)), 4), "\n")
  print(ci.auc(roc_sens))
}

# 9b. Modelo complementar com variáveis do parceiro (só mulheres com parceiro)
desenho_parceiro <- subset(desenho_base, cc_parceiro == 1)
n_parc <- sum(base$cc_parceiro == 1)
ev_parc <- sum(base$vacinacao_completa[base$cc_parceiro == 1])
cat("\nSubamostra com parceiro: N =", n_parc, "| completas =", ev_parc, "\n")

modelo_parc <- tryCatch(
  svyglm(reformulate(c(termos_final, vars_parceiro), response = "vacinacao_completa"),
         design = desenho_parceiro, family = quasibinomial(link = "logit")),
  error = function(e) { message("Modelo do parceiro falhou: ", e$message); NULL })
if (!is.null(modelo_parc)) {
  print(summary(modelo_parc))
  guardar(extrair_or(modelo_parc), "14_modelo_parceiro_OR_IC95.csv")
}

#==============================================================================
# 10. GRÁFICOS E RESUMO DA AMOSTRA
#==============================================================================
graf_idade <- descritiva %>%
  filter(variavel == "idade_grupo") %>%
  ggplot(aes(x = categoria, y = cobertura_pct)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = IC95_inf, ymax = IC95_sup), width = 0.2) +
  labs(title = "Cobertura ponderada de vacinação completa por idade",
       x = "Idade da criança", y = "Vacinação completa (%)") +
  theme_minimal()
ggsave(file.path(pasta_resultados, "15_cobertura_por_idade.png"),
       graf_idade, width = 8, height = 5, dpi = 300)

fluxo <- data.frame(
  etapa = c("Base recebida (crianças 0-11 meses)",
            "Com pelo menos uma dose incerta (8 ou em falta) - mantidas como não recebidas",
            "Casos completos nas variáveis do modelo principal",
            "  das quais vacinação completa",
            "Crianças com 9-11 meses na base",
            "Casos completos no modelo de sensibilidade (9-11 meses)",
            "  das quais vacinação completa",
            "Casos completos no modelo com parceiro",
            "  das quais vacinação completa"),
  n = c(nrow(base), sum(base$dose_incerta), sum(base$cc_principal),
        sum(base$vacinacao_completa[base$cc_principal == 1]),
        sum(base$B19 >= 9), n_sens, ev_sens, n_parc, ev_parc)
)
print(fluxo)
guardar(fluxo, "16_fluxo_da_amostra.csv")

guardar(base, "17_base_com_variaveis_derivadas.csv")
cat("\nSCRIPT CONCLUÍDO. Resultados em:", pasta_resultados, "\n")
