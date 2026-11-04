#### Trabalho prático MEP: Parte 1 (Victor) ####
### Série: Taxa de Consulta Geral, atendimento de diabetes mellitus no SUS,
### Medicina, Brasil, mensal, jan/2017 a dez/2024 (aba MedicinaBR).
### Objetivo: análise exploratória e modelagem com regressão e suavização
### exponencial.

if(!require(dplyr)) install.packages("dplyr")
if(!require(tidyr)) install.packages("tidyr")
if(!require(readxl)) install.packages("readxl")
if(!require(forecast)) install.packages("forecast")
if(!require(ggplot2)) install.packages("ggplot2")

if(!requireNamespace("tseries", quietly = TRUE)) install.packages("tseries")

library(dplyr)
library(tidyr)
library(readxl)
library(forecast)
library(ggplot2)

#### 1. Leitura e preparação dos dados ####
## A coluna Competência vem no formato AAAAMM (201701 = jan/2017).
## As colunas são renomeadas sem acento para o código não depender da
## codificação do computador (starts_with evita digitar o "ê").
serie_dados <- read_excel("dados/dados_3082.xlsx", sheet = "MedicinaBR") %>%
  rename(
    competencia = starts_with("Compet"),
    taxa_geral = "Taxa Consulta Geral"
  ) %>%
  mutate(
    competencia = as.character(competencia),
    Ano = as.integer(substr(competencia, 1, 4)),
    Mes = as.integer(substr(competencia, 5, 6)),
    data = as.Date(sprintf("%d-%02d-01", Ano, Mes))
  ) %>%
  arrange(data)

## Conferência: devem ser 96 meses, de 2017-01 a 2024-12, sem valores faltando.
nrow(serie_dados)
range(serie_dados$data)
sum(is.na(serie_dados$taxa_geral))

ts_serie <- ts(serie_dados$taxa_geral, start = c(2017, 1), frequency = 12)

#### 2. Análise exploratória ####

### 2.1 Gráfico da série ####
g <- autoplot(ts_serie) +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral"
  ) +
  theme_minimal()
g
ggsave("figuras/01_serie.png", g, width = 8, height = 5)

### 2.2 Estatísticas descritivas ####
## Série inteira: summary + desvio-padrão
summary(ts_serie)
sd(ts_serie)

desc_geral <- data.frame(
  Periodo = "2017-2024",
  n = length(ts_serie),
  Minimo = min(ts_serie),
  Q1 = quantile(ts_serie, 0.25),
  Mediana = median(ts_serie),
  Media = mean(ts_serie),
  Q3 = quantile(ts_serie, 0.75),
  Maximo = max(ts_serie),
  Desvio_padrao = sd(ts_serie),
  row.names = NULL
)
desc_geral
write.csv(desc_geral, "figuras/02_descritivas_geral.csv", row.names = FALSE)

## Por ano: mostra mudanças de patamar ao longo do tempo
desc_ano <- serie_dados %>%
  group_by(Ano) %>%
  summarise(
    n = n(),
    Minimo = min(taxa_geral),
    Q1 = quantile(taxa_geral, 0.25),
    Mediana = median(taxa_geral),
    Media = mean(taxa_geral),
    Q3 = quantile(taxa_geral, 0.75),
    Maximo = max(taxa_geral),
    Desvio_padrao = sd(taxa_geral)
  )
print(desc_ano)
write.csv(desc_ano, "figuras/03_descritivas_por_ano.csv", row.names = FALSE)

### 2.3 Autocorrelação (ACF) e autocorrelação parcial (PACF) ####

acf(ts_serie)
Acf(ts_serie, main = "ACF da taxa de consulta geral")
dev.copy(png, "figuras/04_acf.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

Pacf(ts_serie, main = "PACF da taxa de consulta geral")
dev.copy(png, "figuras/05_pacf.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

### 2.4 Decomposição ####
decomposicao <- decompose(ts_serie)
plot(decomposicao)
dev.copy(png, "figuras/06_decomposicao.png", width = 8, height = 7, units = "in", res = 150)
dev.off()

### 2.5 Testes de estacionariedade ####
## ADF   -> H0: a série possui raiz unitária (não estacionária)
## KPSS  -> H0: a série é estacionária (em nível)
## Nível de significância: 5%.
teste_adf <- tseries::adf.test(ts_serie)
teste_adf
teste_kpss <- tseries::kpss.test(ts_serie)
teste_kpss

testes_estacionariedade <- data.frame(
  Teste = c("ADF", "KPSS"),
  H0 = c("possui raiz unitaria", "estacionaria em nivel"),
  Estatistica = c(teste_adf$statistic, teste_kpss$statistic),
  p_valor = c(teste_adf$p.value, teste_kpss$p.value)
)
testes_estacionariedade
write.csv(testes_estacionariedade, "figuras/07_testes_estacionariedade.csv", row.names = FALSE)


#### 3. Modelos de regressão com tendência e sazonalidade ####
## Diagnóstico dos resíduos em cada modelo:
## checkresiduals (resíduos x tempo, ACF, histograma e Ljung-Box),
## gráfico Q-Q e teste de Shapiro-Wilk (H0: resíduos com distribuição normal).

### 3.1 Modelo apenas com tendência ####
modelo_tendencia <- tslm(ts_serie ~ trend)

g <- autoplot(ts_serie, series = "Observado") +
  autolayer(
    fitted(modelo_tendencia),
    series = "Ajuste"
  ) +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/08_reg_tendencia_ajuste.png", g, width = 8, height = 5)

summary(modelo_tendencia)

lb_tendencia <- checkresiduals(modelo_tendencia, test = 'LB')
dev.copy(png, "figuras/09_reg_tendencia_residuos.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

qqnorm(residuals(modelo_tendencia), main = "Q-Q dos resíduos: regressão com tendência")
qqline(residuals(modelo_tendencia))
dev.copy(png, "figuras/10_reg_tendencia_qq.png", width = 6, height = 5, units = "in", res = 150)
dev.off()
sw_tendencia <- shapiro.test(residuals(modelo_tendencia))
sw_tendencia

### 3.2 Modelo com tendência e sazonalidade ####
## Parametrização com categoria de referência
modelo_sazonal_referencia <- tslm(ts_serie ~ trend + season)
summary(modelo_sazonal_referencia)

## Parametrização com restrição de soma zero
sazonalidade <- factor(cycle(ts_serie))
contrasts(sazonalidade) <- contr.sum(12)
modelo_sazonal_soma_zero <- tslm(
  ts_serie ~ trend + sazonalidade
)

summary(modelo_sazonal_soma_zero)

lb_sazonal <- checkresiduals(modelo_sazonal_soma_zero, test = 'LB')
dev.copy(png, "figuras/11_reg_sazonal_residuos.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

qqnorm(residuals(modelo_sazonal_soma_zero), main = "Q-Q dos resíduos: tendência + sazonalidade")
qqline(residuals(modelo_sazonal_soma_zero))
dev.copy(png, "figuras/12_reg_sazonal_qq.png", width = 6, height = 5, units = "in", res = 150)
dev.off()
sw_sazonal <- shapiro.test(residuals(modelo_sazonal_soma_zero))
sw_sazonal

## Os coeficientes mudam, mas os valores ajustados são equivalentes
all.equal(
  as.numeric(fitted(modelo_sazonal_referencia)),
  as.numeric(fitted(modelo_sazonal_soma_zero))
)

## Visualização do ajuste do modelo
g <- autoplot(ts_serie, series = "Observado") +
  autolayer(
    fitted(modelo_sazonal_soma_zero),
    series = "Tendencia + sazonalidade"
  ) +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/13_reg_sazonal_ajuste.png", g, width = 8, height = 5)

## Comparando os dois ajustes no mesmo gráfico
g <- autoplot(ts_serie, series = "Observado") +
  autolayer(
    fitted(modelo_tendencia),
    series = "Tendencia"
  ) +
  autolayer(
    fitted(modelo_sazonal_soma_zero),
    series = "Tendencia + sazonalidade"
  ) +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/14_reg_comparacao_ajustes.png", g, width = 8, height = 5)

### 3.3 Modelo com tendência ao quadrado e sazonalidade ####
sazonalidade <- factor(cycle(ts_serie))
contrasts(sazonalidade) <- contr.sum(12)
modelo_reg_quadratico <- tslm(ts_serie ~ trend + I(trend^2) + sazonalidade)

summary(modelo_reg_quadratico)

lb_quadratico <- checkresiduals(modelo_reg_quadratico, test = 'LB')
dev.copy(png, "figuras/15_reg_quadratico_residuos.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

qqnorm(residuals(modelo_reg_quadratico), main = "Q-Q dos resíduos: tendência quadrática + sazonalidade")
qqline(residuals(modelo_reg_quadratico))
dev.copy(png, "figuras/16_reg_quadratico_qq.png", width = 6, height = 5, units = "in", res = 150)
dev.off()
sw_quadratico <- shapiro.test(residuals(modelo_reg_quadratico))
sw_quadratico

## Visualização do ajuste do modelo
g <- autoplot(ts_serie, series = "Observado") +
  autolayer(
    fitted(modelo_reg_quadratico),
    series = "Tendencia quadratica + sazonalidade"
  ) +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/17_reg_quadratico_ajuste.png", g, width = 8, height = 5)


### 3.4 Análise de previsões com regressão ####

## Separação treino/teste 80/20: 20% de 96 meses = 19,2 -> 19 meses de teste
## (jun/2023 a dez/2024) e 77 de treino (jan/2017 a mai/2023).
n_teste <- 19
n <- length(ts_serie)

serie_treino <- window(
  ts_serie,
  end = time(ts_serie)[n - n_teste]
)

serie_teste <- window(
  ts_serie,
  start = time(ts_serie)[n - n_teste + 1]
)

## Conferência dos tamanhos e das datas de início e fim
length(serie_treino); start(serie_treino); end(serie_treino)
length(serie_teste); start(serie_teste); end(serie_teste)

## Visualização das amostras de treino e teste
g <- autoplot(serie_treino, series = "Treino") +
  autolayer(serie_teste, series = "Teste") +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/18_treino_teste.png", g, width = 8, height = 5)

## Ajuste apenas com tendência
modelo_tendencia_treino <- tslm(serie_treino ~ trend)
prev_tendencia <- forecast(modelo_tendencia_treino, h = n_teste)

## Ajuste com tendência e sazonalidade
modelo_reg_sazonal_treino <- tslm(serie_treino ~ trend + season)
prev_sazonal <- forecast(modelo_reg_sazonal_treino, h = n_teste)

## Ajuste com tendência quadrática e sazonalidade
modelo_reg_quadratico_treino <- tslm(
  serie_treino ~ trend + I(trend^2) + season
)

prev_quadratico <- forecast(
  modelo_reg_quadratico_treino,
  h = n_teste
)

## Coeficientes estimados na base de treino (usados nas previsões)
coef(modelo_tendencia_treino)
coef(modelo_reg_sazonal_treino)
coef(modelo_reg_quadratico_treino)

## Comparação das previsões na base de teste
g <- autoplot(serie_treino, series = "Treino") +
  autolayer(serie_teste, series = "Teste") +
  autolayer(prev_tendencia$mean, series = "Tendencia") +
  autolayer(prev_sazonal$mean, series = "Tendencia + sazonalidade") +
  autolayer(prev_quadratico$mean, series = "Tendencia quadratica + sazonalidade") +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/19_reg_previsoes_teste.png", g, width = 8, height = 5)

## Medidas na base de treino (ajuste) e de teste (previsão)
accuracy(prev_tendencia, serie_teste)
accuracy(prev_sazonal, serie_teste)
accuracy(prev_quadratico, serie_teste)


#### 4. Modelos de suavização exponencial ####

### 4.1 Suavização exponencial simples ####

# Nível local: ETS(A,N,N)
modelo_ANN <- ets(ts_serie, model = "ANN", damped = FALSE)
summary(modelo_ANN)
modelo_ANN$par

# Diagnóstico dos resíduos 
lb_ANN <- checkresiduals(modelo_ANN)
dev.copy(png, "figuras/20_ses_residuos.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

qqnorm(residuals(modelo_ANN), main = "Q-Q dos resíduos: suavização simples")
qqline(residuals(modelo_ANN))
dev.copy(png, "figuras/21_ses_qq.png", width = 6, height = 5, units = "in", res = 150)
dev.off()
sw_ANN <- shapiro.test(residuals(modelo_ANN))
sw_ANN

### 4.2 Método de Holt ####
# Tendência aditiva: ETS(A,A,N)
modelo_AAN <- ets(ts_serie, model = "AAN", damped = FALSE)
summary(modelo_AAN)
modelo_AAN$par
modelo_AAN$states[1:3,]

alpha <- modelo_AAN$par[1]
beta <- modelo_AAN$par[2]/alpha
nivel_0 <- modelo_AAN$par[3]
tend_0 <- modelo_AAN$par[4]

nivel_1 <- alpha*ts_serie[1] + (1-alpha)*(nivel_0+tend_0)
tend_1 <- beta*(nivel_1-nivel_0) + (1-beta)*tend_0
nivel_1
tend_1

modelo_AAN$states[1:3,]

# Observado e valores ajustados
g <- autoplot(ts_serie, series = "Observado") +
  autolayer(
    fitted(modelo_AAN),
    series = "ETS(A,A,N)"
  ) +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/22_holt_ajuste.png", g, width = 8, height = 5)

lb_AAN <- checkresiduals(modelo_AAN)
dev.copy(png, "figuras/23_holt_residuos.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

qqnorm(residuals(modelo_AAN), main = "Q-Q dos resíduos: Holt")
qqline(residuals(modelo_AAN))
dev.copy(png, "figuras/24_holt_qq.png", width = 6, height = 5, units = "in", res = 150)
dev.off()
sw_AAN <- shapiro.test(residuals(modelo_AAN))
sw_AAN


### 4.3 Método de Holt-Winters ####

# Tendência e sazonalidade aditivas: ETS(A,A,A)
modelo_AAA <- ets(ts_serie, model = "AAA", damped = FALSE)
summary(modelo_AAA)

# Parâmetros de suavização
modelo_AAA$par

# Estados estimados: nível, tendência e componentes sazonais
modelo_AAA$states

## Conta manual do primeiro passo
alpha <- modelo_AAA$par[1]
beta <- modelo_AAA$par[2]/alpha
gamma <- modelo_AAA$par[3]/(1-alpha)
nivel_0 <- modelo_AAA$par[4]
tend_0 <- modelo_AAA$par[5]
saz_ini <- modelo_AAA$states[1,14]

nivel_1 <- alpha*(ts_serie[1]-saz_ini) + (1-alpha)*(nivel_0+tend_0)
tend_1 <- beta*(nivel_1-nivel_0) + (1-beta)*tend_0
saz_1 <- gamma*(ts_serie[1]-nivel_1) + (1-gamma)*saz_ini

nivel_1
tend_1
saz_1

modelo_AAA$states[1:3,1:3]

# Ajuste do modelo sazonal
g <- autoplot(ts_serie, series = "Observado") +
  autolayer(
    fitted(modelo_AAA),
    series = "Holt-Winters"
  ) +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/25_holtwinters_ajuste.png", g, width = 8, height = 5)

# Diagnóstico dos resíduos
lb_AAA <- checkresiduals(modelo_AAA)
dev.copy(png, "figuras/26_holtwinters_residuos.png", width = 8, height = 5, units = "in", res = 150)
dev.off()

qqnorm(residuals(modelo_AAA), main = "Q-Q dos resíduos: Holt-Winters")
qqline(residuals(modelo_AAA))
dev.copy(png, "figuras/27_holtwinters_qq.png", width = 6, height = 5, units = "in", res = 150)
dev.off()
sw_AAA <- shapiro.test(residuals(modelo_AAA))
sw_AAA

# Comparação entre modelos de suavização pelo critério de informação
modelo_ANN$aicc
modelo_AAN$aicc
modelo_AAA$aicc

### 4.4 Análise de previsões com modelos de suavização ####

## Ajustando os modelos somente na amostra de treino
modelo_ANN_treino <- ets(
  serie_treino,
  model = "ANN",
  damped = FALSE
)

modelo_AAN_treino <- ets(
  serie_treino,
  model = "AAN",
  damped = FALSE
)

modelo_AAA_treino <- ets(
  serie_treino,
  model = "AAA",
  damped = FALSE
)

## Parâmetros estimados na base de treino (usados nas previsões)
modelo_ANN_treino$par
modelo_AAN_treino$par
modelo_AAA_treino$par

## Previsões para a base de teste
prev_ANN <- forecast(modelo_ANN_treino, h = n_teste)
prev_AAN <- forecast(modelo_AAN_treino, h = n_teste)
prev_AAA <- forecast(modelo_AAA_treino, h = n_teste)

## Comparação das previsões na base de teste
g <- autoplot(serie_treino, series = "Treino") +
  autolayer(serie_teste, series = "Teste") +
  autolayer(prev_ANN$mean, series = "Suavizacao simples") +
  autolayer(prev_AAN$mean, series = "Holt") +
  autolayer(prev_AAA$mean, series = "Holt-Winters") +
  labs(
    x = "Tempo",
    y = "Taxa de consulta geral",
    colour = ""
  ) +
  theme_minimal()
g
ggsave("figuras/28_suav_previsoes_teste.png", g, width = 8, height = 5)

## Medidas na base de treino (ajuste) e de teste (previsão)
accuracy(prev_ANN, serie_teste)
accuracy(prev_AAN, serie_teste)
accuracy(prev_AAA, serie_teste)


#### 5. Comparação dos modelos ####

### 5.1 Métricas no teste e no treino ####
## Linha 1 do accuracy = treino (ajuste); linha 2 = teste (previsão)

## Regressão
acc_tendencia <- accuracy(prev_tendencia, serie_teste)[2, ]
acc_sazonal <- accuracy(prev_sazonal, serie_teste)[2, ]
acc_quadratico <- accuracy(prev_quadratico, serie_teste)[2, ]

## Suavização
acc_ANN <- accuracy(prev_ANN, serie_teste)[2, ]
acc_AAN <- accuracy(prev_AAN, serie_teste)[2, ]
acc_AAA <- accuracy(prev_AAA, serie_teste)[2, ]

comparacao <- data.frame(
  Grupo = c(rep("Regressao", 3), rep("Suavizacao", 3)),
  Modelo = c(
    "Regressao com tendencia",
    "Regressao com tendencia + sazonalidade",
    "Regressao com tendencia quadratica + sazonalidade",
    "Suavizacao simples",
    "Holt",
    "Holt-Winters"
  ),
  RMSE = c(
    acc_tendencia["RMSE"],
    acc_sazonal["RMSE"],
    acc_quadratico["RMSE"],
    acc_ANN["RMSE"],
    acc_AAN["RMSE"],
    acc_AAA["RMSE"]
  ),
  MAE = c(
    acc_tendencia["MAE"],
    acc_sazonal["MAE"],
    acc_quadratico["MAE"],
    acc_ANN["MAE"],
    acc_AAN["MAE"],
    acc_AAA["MAE"]
  ),
  MAPE = c(
    acc_tendencia["MAPE"],
    acc_sazonal["MAPE"],
    acc_quadratico["MAPE"],
    acc_ANN["MAPE"],
    acc_AAN["MAPE"],
    acc_AAA["MAPE"]
  )
)

comparacao
write.csv(comparacao, "figuras/29_comparacao_teste.csv", row.names = FALSE)

## Métricas no treino (qualidade do ajuste dentro da amostra)
acc_treino <- rbind(
  accuracy(prev_tendencia, serie_teste)[1, c("RMSE", "MAE", "MAPE")],
  accuracy(prev_sazonal, serie_teste)[1, c("RMSE", "MAE", "MAPE")],
  accuracy(prev_quadratico, serie_teste)[1, c("RMSE", "MAE", "MAPE")],
  accuracy(prev_ANN, serie_teste)[1, c("RMSE", "MAE", "MAPE")],
  accuracy(prev_AAN, serie_teste)[1, c("RMSE", "MAE", "MAPE")],
  accuracy(prev_AAA, serie_teste)[1, c("RMSE", "MAE", "MAPE")]
)
comparacao_treino <- data.frame(
  Grupo = comparacao$Grupo,
  Modelo = comparacao$Modelo,
  acc_treino,
  row.names = NULL
)
comparacao_treino
write.csv(comparacao_treino, "figuras/30_comparacao_treino.csv", row.names = FALSE)

### 5.2 Resumo do diagnóstico dos resíduos (modelos ajustados na série inteira) ####
## p-valor < 0,05 no Ljung-Box: resíduos com autocorrelação (não são ruído branco)
## p-valor < 0,05 no Shapiro-Wilk: resíduos sem distribuição normal
diagnostico <- data.frame(
  Grupo = comparacao$Grupo,
  Modelo = comparacao$Modelo,
  p_LjungBox = c(
    lb_tendencia$p.value, lb_sazonal$p.value, lb_quadratico$p.value,
    lb_ANN$p.value, lb_AAN$p.value, lb_AAA$p.value
  ),
  p_ShapiroWilk = c(
    sw_tendencia$p.value, sw_sazonal$p.value, sw_quadratico$p.value,
    sw_ANN$p.value, sw_AAN$p.value, sw_AAA$p.value
  )
)
diagnostico
write.csv(diagnostico, "figuras/31_diagnostico_residuos.csv", row.names = FALSE)

### 5.3 Melhor modelo de cada grupo ####
## Critério: menor RMSE na base de teste
melhores <- comparacao %>%
  group_by(Grupo) %>%
  slice_min(RMSE, n = 1) %>%
  ungroup()
melhores
write.csv(melhores, "figuras/32_melhor_por_grupo.csv", row.names = FALSE)

### 5.4 Parâmetros dos modelos ajustados na base de treino ####
## Coeficientes das regressões e parâmetros da suavização, na forma do R
parametros_treino <- rbind(
  data.frame(
    Modelo = "Regressao com tendencia",
    Parametro = names(coef(modelo_tendencia_treino)),
    Valor = unname(coef(modelo_tendencia_treino))
  ),
  data.frame(
    Modelo = "Regressao com tendencia + sazonalidade",
    Parametro = names(coef(modelo_reg_sazonal_treino)),
    Valor = unname(coef(modelo_reg_sazonal_treino))
  ),
  data.frame(
    Modelo = "Regressao com tendencia quadratica + sazonalidade",
    Parametro = names(coef(modelo_reg_quadratico_treino)),
    Valor = unname(coef(modelo_reg_quadratico_treino))
  ),
  data.frame(
    Modelo = "Suavizacao simples",
    Parametro = names(modelo_ANN_treino$par),
    Valor = unname(modelo_ANN_treino$par)
  ),
  data.frame(
    Modelo = "Holt",
    Parametro = names(modelo_AAN_treino$par),
    Valor = unname(modelo_AAN_treino$par)
  ),
  data.frame(
    Modelo = "Holt-Winters",
    Parametro = names(modelo_AAA_treino$par),
    Valor = unname(modelo_AAA_treino$par)
  )
)
parametros_treino
write.csv(parametros_treino, "figuras/33_parametros_treino.csv", row.names = FALSE)