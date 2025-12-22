# Trabalho-de-An-lise-de-Dados-
library(dplyr) library(ggplot2) library(readr) library(mice) library(pROC) library(car) library(survey)

IMPORTAÇÃO E LIMPEZA
base <- read_csv("C:/Users/asus/Downloads/base_de_dados_IDS.csv") base$X <- NULL base <- subset(base, !is.na(underweight)) factors <- c("sex","education","marital_status","residence","religion", "wealth_index","region","house_head","work_status","fever","cough", "terminated_preg","place_delivery","size_birth","anemia_level") base[factors] <- lapply(base[factors], factor) b <- base b$fever <- ifelse(b$fever=="Yes",1,0) b$cough <- ifelse(b$cough=="Yes",1,0) b$terminated_preg <- ifelse(b$terminated_preg=="Yes",1,0) b$child_age_num <- dplyr::recode(b$child_age,"0-6"=3,"6-12"=9, "12-24"=18,"greater_24"=36,.default=NA_real_) b$child_age_num[is.na(b$child_age_num)] <- median(b$child_age_num,na.rm=TRUE) b$duration_breast_num <- dplyr::recode(b$duration_breast, "less_six_month"=3,"greater_six"=9,.default=NA_real_) b$duration_breast_num[is.na(b$duration_breast_num)] <- median(b$duration_breast_num,na.rm=TRUE) b$birth_interval_num <- dplyr::recode(b$birth_interval, "greater_24"=36,.default=NA_real_) b$birth_interval_num[is.na(b$birth_interval_num)] <- 36 b$size_household_num <- dplyr::recode(b$size_household, "small"=3,"medium"=6,"large"=9,.default=NA_real_) b$size_household_num[is.na(b$size_household_num)] <- median(b$size_household_num,na.rm=TRUE)

BASE FINAL
vars <- c("underweight","sex","education","marital_status","residence","religion", "wealth_index","region","house_head","work_status","fever","cough", "terminated_preg","place_delivery","duration_breast_num","size_birth", "anemia_level","size_household_num","birth_interval_num","child_age_num") base_modelo <- na.omit(b[vars])

Análise Exploratória
Variável dependente:
table(base$underweight) prop.table(table(base$underweight))

Função para frequências e percentagens
freq_percent <- function(var){ tab <- table(var) prop <- prop.table(tab) * 100 cbind(Frequencia = tab, Percentagem = round(prop,2)) }

Aplicar para todas as variáveis independentes
lapply(base_modelo[, vars], freq_percent)

for(v in vars){ cat("\nTabela cruzada: underweight vs", v, "\n") print(addmargins(table(base_modelo$underweight, base_modelo[[v]]))) }

Gráficos simples
ggplot(base, aes(x = factor(underweight))) + geom_bar() + labs(title = "Distribuição da ", x = "underweight (0 = Não, 1 = Sim)", y = "Contagem")

ggplot(base, aes(x = sex, fill = factor(underweight))) + geom_bar(position = "fill") + labs(title = "underweight por sexo", y = "Proporção")

ggplot(base, aes(x = child_age, fill = factor(underweight))) + geom_density(alpha = 0.4) + labs(title = "Distribuição da idade por estado de underweight ")

Variáveis independentes (exclui a dependente)
vars_indep <- vars[vars != "underweight"]

Lista para guardar resultados
resultados_testes <- list()

for(v in vars_indep){

cat("\n========================================\n") cat("Teste de associação: underweight vs", v, "\n") cat("========================================\n")

Tabela de contingência
tab <- table(base_modelo$underweight, base_modelo[[v]]) print(tab)

Teste Qui-quadrado
teste_chi <- chisq.test(tab)

Verificar condição das frequências esperadas
if(any(teste_chi$expected < 5)){

cat("⚠️ Frequências esperadas < 5 → Aplicando teste exato de Fisher\n")
teste_fisher <- fisher.test(tab)
print(teste_fisher)

# Guardar resultado
resultados_testes[[v]] <- list(
  teste = "Fisher",
  estatistica = NA,
  p_valor = teste_fisher$p.value
)
} else {

cat("✔️ Teste Qui-quadrado aplicado\n")
print(teste_chi)

# Guardar resultado
resultados_testes[[v]] <- list(
  teste = "Qui-quadrado",
  estatistica = teste_chi$statistic,
  gl = teste_chi$parameter,
  p_valor = teste_chi$p.value
)
} }

MODELO COMPLETO
library(gamlss); library(gamlss.dist) reg_full <- gamlss( underweight ~ sex + education + marital_status + residence + religion + wealth_index + region + house_head + work_status + fever + cough + terminated_preg + place_delivery + duration_breast_num + size_birth + anemia_level + size_household_num + birth_interval_num + child_age_num, family = BI(), data = base_modelo) summary(reg_full)

stepGAIC
reg_step1 <- stepGAIC(reg_full, what="mu") summary(reg_step1)

INTERAÇÕES
formula_inter <- underweight ~ (sex + education + marital_status + wealth_index + region + fever + size_birth + anemia_level + + size_birth + child_age_num)^2 reg_inter <- gamlss(formula_inter, family=BI(), data=base_modelo)

MODELO FINAL
reg_final <- gamlss( underweight ~ sex + education + wealth_index + region + work_status + duration_breast_num + size_birth + child_age_num + sex:region + education:region + region:child_age_num + work_status:duration_breast_num, family=BI(), data=base_modelo) summary(reg_final)

TABELA FINAL
coef <- reg_final$mu.coefficients vc <- vcov(reg_final, what="mu"); SE <- sqrt(diag(vc)) OR <- exp(coef) IC_low <- exp(coef - 1.96SE) IC_high <- exp(coef + 1.96SE) pval <- 2*(1 - pnorm(abs(coef/SE))) tabela_final <- data.frame( Var=names(coef), Coef=round(coef,4), OR=round(OR,4), IC2.5=round(IC_low,4), IC97.5=round(IC_high,4), p=round(pval,4))

tabela_final

PREVISÃO DE PROBABILIDADES
prob <- fitted(reg_final) head(prob)

CURVA ROC E AUC (COMO NOS SLIDES)
library(pROC)

roc_obj <- roc(base_modelo$underweight, prob)

plot(roc_obj, main = "Curva ROC - Modelo Final") auc(roc_obj)

CLASSIFICAÇÃO (CORTE 0.5)
Matriz de confusão
prob_prev <- fitted(reg_final) y_real <- as.numeric(as.character(base_modelo$underweight)) y_pred <- ifelse(prob_prev > 0.5, 1, 0)

table(Predito = y_pred, Real = y_real)

Forçar todas as combinações de 0 e 1
table(Predito = factor(y_pred, levels = c(0,1)), Real = factor(y_real, levels = c(0,1)))

DEV(Deviance), AIC e Comparações
AIC(reg_full) AIC(reg_step1) AIC(reg_inter) AIC(reg_final)

Deviance do modelo final
dev_modelo <- deviance(reg_step1)

Deviance do modelo nulo (apenas intercepto)
dev_nulo <- deviance(update(reg_step1, . ~ 1))

Pseudo R² de McFadden
pseudoR2 <- 1 - (dev_modelo / dev_nulo) pseudoR2

modelo_glm_corrigido <- glm(underweight ~ sex + education + marital_status + residence + religion + wealth_index + region + house_head + work_status + fever + cough + terminated_preg + place_delivery + size_birth + anemia_level, data = base_modelo, family = binomial)

vif_valores <- vif(modelo_glm_corrigido) vif_valores if(all(vif_valores < 5)){ cat("Cumpre: Não há multicolinearidade severa (VIF < 5).\n") } else cat("Atenção: Existe possível multicolinearidade (VIF ≥ 5).\n")

6. AJUSTAMENTO DO MODELO (Hosmer-Lemeshow)
cat("\n6) Ajustamento do modelo – Teste Hosmer-Lemeshow:\n") library(ResourceSelection) prob_prev <- fitted(modelo_glm_corrigido) y_real <- as.numeric(as.character(base_modelo$underweight))

hl <- hoslem.test(y_real, prob_prev) print(hl)

if(hl$p.value > 0.05){ cat("Bom ajustamento: p-valor >", 0.05, "\n") } else cat("Possível mau ajustamento: p-valor ≤ 0.05\n")