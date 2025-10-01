# =============================================================================
# ANÁLISE ESTATÍSTICA SIMPLES - EXERCÍCIO DE R
# =============================================================================

# Carregar bibliotecas necessárias
library(readr)

# Ler o arquivo CSV
dados <- read_csv("planilha_exercicio_r.csv")

# Renomear colunas para facilitar o uso
dados <- data.frame(
  trabalho = dados$Trabalho,
  inovacao = dados$`Inovação(X1)`,
  clareza = dados$`Clareza(X2)`,
  relevancia = dados$`Relevância(X3)`,
  nota = dados$`Nota Final (Y)`
)

# -------------------------
# Questão 1 – Correlação
cor(dados[,c("inovacao","clareza","relevancia")])

# -------------------------
# Questão 2 – Regressão Linear Múltipla
modelo_linear <- lm(nota ~ inovacao + clareza + relevancia, data=dados)
summary(modelo_linear)

# -------------------------
# Questão 3 – Regressão Logística
dados$destaque <- ifelse(dados$nota >= 8, 1, 0)

modelo_log <- glm(destaque ~ inovacao + clareza + relevancia,
                  data=dados, family=binomial)
summary(modelo_log)

# Probabilidade para um novo trabalho (9,8,9)
predict(modelo_log,
        newdata=data.frame(inovacao=9, clareza=8, relevancia=9),
        type="response")

