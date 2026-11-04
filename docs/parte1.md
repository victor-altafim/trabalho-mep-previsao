# Parte 1: análise exploratória, regressão e suavização exponencial

## Resumo

- A série é a taxa de consulta geral de diabetes no SUS (Medicina, Brasil), mensal, de jan/2017 a dez/2024 (96 meses).
- A série **não é estacionária** (ADF e KPSS) e tem **sazonalidade modesta**: em média, pico em agosto.
- Ela tem duas mudanças de nível: uma **queda em 2020** (assumida como efeito da pandemia) e um **salto a partir de mar/2022** que não volta.
- **Melhor de regressão:** tendência + sazonalidade (RMSE no teste = 11,03).
- **Melhor de suavização:** suavização exponencial simples (RMSE no teste = 11,87).
- Nenhum modelo descreve o salto de 2022. Essa é a principal limitação e a principal pista para o ARIMA.

**Como rodar:** abra `trabalho-mep-previsao.Rproj` no RStudio e rode `scripts/parte1_regressao_suavizacao.R` inteiro. Todos os gráficos e tabelas vão para `figuras/`, numerados na ordem do script.

## 1. Dados

| Item     | Valor                                                                      |
|----------|----------------------------------------------------------------------------|
| Arquivo  | dados/dados_3082.xlsx, aba MedicinaBR                                      |
| Variável | Taxa Consulta Geral (agendada + demanda espontânea, sem separar DM1 e DM2) |
| Tempo    | Competência (AAAAMM), mensal, jan/2017 a dez/2024                          |
| Fonte    | Base da iniciação científica da Júlia                                      |

Três observações sobre os dados:

- **Arredondamento.** A soma das duas parcelas difere da taxa geral em até 0,01 de 2017 a 2022, em até 0,07 em 2023 e em até 0,20 em 2024. Tratei isso como arredondamento e usei a coluna geral como está.
- **Queda de 2020.** Assumi que é efeito da pandemia. A base não informa a causa.
- **Salto de 2022.** A causa é desconhecida, e seria importante conseguir explicá-la. Defini **mar/2022** como o início do patamar novo: é o primeiro mês acima do máximo de todo o período anterior (97,50, em out/2018).

## 2. Análise exploratória

![Série](../figuras/01_serie.png)

| Ano           | 2017 | 2018 | 2019 | 2020 | 2021 | 2022  | 2023  | 2024  |
|---------------|------|------|------|------|------|-------|-------|-------|
| Média         | 62,2 | 74,5 | 70,1 | 52,7 | 60,7 | 117,6 | 109,8 | 103,4 |
| Desvio-padrão | 10,8 | 10,5 | 9,5  | 10,5 | 8,9  | 22,9  | 12,5  | 8,1   |

Na série inteira: média 81,38, desvio-padrão 26,46, mínimo 30,50 (abr/2020) e máximo 159,05 (ago/2022).

- **Tendência.** Não é uma reta, mas fases: sobe até 2018, cai até 2020, se recupera em 2021, salta em 2022 e recua aos poucos em 2023 e 2024 (gráfico da série e componente de tendência da decomposição).
- **Sazonalidade.** Na decomposição, em média, agosto é o mês mais alto e dezembro o mais baixo. O padrão não se repete igual todo ano: agosto ficou entre os 2 maiores meses em 5 dos 8 anos, e dezembro foi o menor em 3 dos 8.
- **ACF.** Decai devagar e fica acima da banda até o lag 16. É o comportamento de série não estacionária (Aula 2, passeio aleatório).
- **PACF.** Lag 1 grande (cerca de 0,88), lag 2 logo acima da banda e lag 13 negativo. A PACF serve para identificar ARIMA (Aulas 7 a 9), então fica para a parte 2, depois de diferenciar a série.
- **Estacionariedade (Aula 9).**
  - ADF: p = 0,565, não rejeita H0 (raiz unitária).
  - KPSS: p < 0,01, rejeita H0 (estacionária).
  - Leitura conjunta: **evidência de não estacionariedade**.

## 3. Treino e teste

20% de 96 meses dá 19,2, arredondado para 19. **Treino:** 77 meses (jan/2017 a mai/2023). **Teste:** 19 meses (jun/2023 a dez/2024). O teste inteiro está no patamar novo, e o treino tem só 15 meses nele.

## 4. Regressão

| Modelo                              | RMSE treino | RMSE teste | MAE teste | MAPE teste | Ljung-Box p | Shapiro p |
|-------------------------------------|-------------|------------|-----------|------------|-------------|-----------|
| Tendência                           | 21,32       | 12,70      | 9,31      | 8,47%      | < 0,001    | 0,63      |
| **Tendência + sazonalidade**        | 20,12       | **11,03**  | **8,96**  | **8,18%**  | < 0,001    | 0,56      |
| Tendência quadrática + sazonalidade | 16,05       | 55,29      | 49,70     | 47,99%     | < 0,001    | 0,19      |

As métricas vêm dos modelos ajustados no treino. Ljung-Box e Shapiro vêm dos modelos ajustados na série inteira, como no script da aula.

![Previsões da regressão](../figuras/19_reg_previsoes_teste.png)

- **Coeficientes (série inteira).**
  - A tendência sobe 0,62 por mês no modelo linear.
  - Na soma zero, agosto fica +14,46 acima da média do ano e dezembro −9,74. Dezembro não aparece no `summary` porque é calculado como menos a soma dos outros 11.
  - As duas parametrizações dão os mesmos valores ajustados (`all.equal` = TRUE).
  - Na parametrização com referência, o R usa **janeiro** como referência; o exemplo do slide (Aula 3) usa dezembro (acho que não muda em nada, mas resolve deixar isso aqui).
- **Resíduos.** Nos três modelos o Ljung-Box rejeita: os resíduos não são ruído branco, então **o modelo não é adequado** (Lista 1; Aula 2, slide 32). Os resíduos mostram as mudanças de nível que ficaram de fora. A normalidade não é rejeitada.
- **O quadrático é o melhor no treino e o pior no teste.**
  - No treino, que termina logo depois do salto, o termo t² sai mais de 3 vezes maior (0,0279) do que na série inteira (0,0083).
  - A parábola fica mais curva e dispara no teste, passando de 180.
- **Os dois modelos lineares acertam o patamar do teste, mas não a direção.** A reta continua subindo enquanto a série cai ao longo de 2024.
- **Melhor de regressão: tendência + sazonalidade.** Tem o menor RMSE no teste, e MAE e MAPE concordam. A ressalva é que os resíduos não são ruído branco.

## 5. Suavização exponencial

| Modelo       | RMSE treino | RMSE teste | MAE teste | MAPE teste | Ljung-Box p | Shapiro p | AICc  |
|--------------|-------------|------------|-----------|------------|-------------|-----------|-------|
| **SES**      | 12,17       | **11,87**  | **9,71**  | **9,42%**  | 0,125       | 0,49      | 921,0 |
| Holt         | 12,11       | 20,03      | 17,09     | 16,74%     | 0,129       | 0,47      | 925,0 |
| Holt-Winters | 9,90        | 21,79      | 18,71     | 18,23%     | 0,298       | 0,034     | 914,4 |

**Parâmetros**, com β e γ convertidos para a parametrização do slide (β = βR/α e γ = γR/(1 − α), Aula 5):

| Modelo       | Ajuste                 | α             | β               | γ               | Tendência inicial (b) |
|--------------|------------------------|---------------|-----------------|-----------------|-----------------------|
| SES          | série inteira / treino | 0,639 / 0,685 |                 |                 |                       |
| Holt         | série inteira / treino | 0,633 / 0,674 | 0,0002 / 0,0001 |                 | 0,470 / 0,869         |
| Holt-Winters | série inteira / treino | 0,609 / 0,674 | 0,0002 / 0,0001 | 0,0003 / 0,0003 | 0,561 / 0,887         |

![Previsões da suavização](../figuras/28_suav_previsoes_teste.png)

- **α alto (cerca de 0,6 a 0,7).** O nível dá muito peso ao que é recente (Aula 4, slide 20). É isso que deixa a suavização acompanhar a queda de 2020 e o salto de 2022.
- **β e γ praticamente zero.** A inclinação e o padrão sazonal ficam quase fixos nos valores iniciais.
- **No treino, a inclinação inicial é bem maior** (Holt: de 0,47 para 0,87 por mês; Holt-Winters: de 0,56 para 0,89). Como β é quase zero, essa inclinação quase não muda, e por isso os dois projetam subida no teste.
- **Conta manual do primeiro passo.** Bate com os estados calculados pelo R no Holt e no Holt-Winters. Isso confirma as fórmulas e a conversão de parâmetros do slide.
- **Índices sazonais do Holt-Winters.** Agosto é o maior nos dois ajustes (+15,14 e +14,62). O menor é dezembro na série inteira e abril no treino.
- **Resíduos.**
  - SES e Holt passam no Ljung-Box, mas a ACF mostra um pico no lag 12: é a sazonalidade que esses modelos não têm componente para captar.
  - O Holt-Winters limpa o lag 12, mas rejeita a normalidade (p = 0,034), o que afeta inferência e intervalos (`Diagnostico.pdf`).
- **AICc.** O Holt-Winters ajusta melhor a série inteira. O AICc é ajuste dentro da amostra, então fica só como informação.
- **Melhor de suavização: SES.** Tem o menor RMSE no teste, e MAE e MAPE concordam. A ressalva é o lag 12. Ele ganha por não projetar inclinação num período em que a série parou de subir.

## 6. Melhor de cada grupo

**Critério:** menor RMSE no teste, que é a raiz do EQM usado pelo professor na Lista 2. Os resíduos de cada modelo são reportados, e uma falha no diagnóstico entra como ressalva (Lista 1).

| Grupo      | Melhor modelo            | RMSE teste | Ressalva                           |
|------------|--------------------------|------------|------------------------------------|
| Regressão  | Tendência + sazonalidade | 11,03      | Resíduos não são ruído branco      |
| Suavização | SES                      | 11,87      | Pico no lag 12 da ACF dos resíduos |

A regra fechou sem caso especial: na regressão os três modelos falham no Ljung-Box, e na suavização o melhor em RMSE também passa nele. A comparação entre os grupos fica para depois do ARIMA.

## 7. Limitações e possíveis melhorias

- **Mudanças de nível.** Os modelos da Aula Prática 1 não têm componente para a queda de 2020 nem para o salto de 2022. A Aula 1 (slide 45) já aponta que a regressão é sensível a mudanças estruturais.
- **Os melhores acertam o patamar, não a dinâmica.** A tendência + sazonalidade sobe enquanto a série cai, e a SES é uma linha reta no último nível.
- **Teste curto.** São 19 meses, todos no patamar novo, e o treino tem só 15 meses nesse patamar.
- **Diagnóstico com o período de teste.** O diagnóstico é feito nos modelos da série inteira, que incluem o teste, como no script da aula.
- **Melhorias possíveis.**
  - Dummy de mudança de nível a partir de mar/2022 (Aula 1, slide 44). Optei por não fazer.
  - Modelos ARIMA com diferenciação (com as senhoritas).

## 8. Para vocês continuarem

1.  **Usem a mesma separação:** `n_teste <- 19`, com `serie_treino` e `serie_teste` da seção 3.4.
2.  **Usem as mesmas métricas:** `accuracy(previsao, serie_teste)`, linha 2, colunas RMSE, MAE e MAPE.
3.  **Para comparar com a parte 1:** acrescentem o modelo novo nas tabelas `comparacao`, `diagnostico` e `parametros_treino` (seção 5 do script).
4.  **Pistas da exploratória para o ARIMA:**
    - A série não é estacionária: diferenciar e refazer ADF e KPSS (Aula 9).
    - Há sazonalidade em agosto e um lag 12 que sobra nos resíduos do SES e do Holt: vale olhar a parte sazonal.
5.  **Ljung-Box em ARIMA:** os graus de liberdade devem descontar os parâmetros estimados (Aula 2, slide 32). Na parte 1 não houve desconto.
6.  **Se voltarem à regressão depois do ARIMA:** a dummy em degrau a partir de mar/2022 me parece ser o próximo passo natural (item 7).
7.  **Perguntas em aberto:**
    - O salto de 2022 tem causa conhecida, como uma mudança no registro ou no indicador?

## 9. Registro de decisões

Cada decisão vem do material da disciplina (coluna Fonte) ou foi tomada por mim (Fonte vazia). Aqui ficam só as escolhas que mudam o resultado ou que podem ser questionadas.

| ID | Decisão | Por quê | Fonte | Alternativa |
|---|---|---|---|---|
| D01 | Base inteira, jan/2017 a dez/2024 | Lidar com a mudança de patamar faz parte do problema | Instruções (especificar o período) | Cortar o período |
| D02 | Diferenças de até 0,20 entre a soma das parcelas e a taxa geral tratadas como arredondamento | Diferenças pequenas, maiores só em 2023 e 2024 | | Recalcular a taxa pela soma |
| D03 | Queda de 2020 atribuída à pandemia | Coincide com o início da pandemia; a base não informa a causa | Assumido | Não atribuir causa |
| D04 | Salto de 2022 sem causa conhecida; início do patamar novo em mar/2022 | Primeiro mês acima do máximo anterior (97,50) | | Jan/2022 |
| D05 | ADF e KPSS com opções padrão, lidos em conjunto | O ADF do `tseries` inclui constante e tendência; o KPSS testa nível. O KPSS é reportado como p < 0,01 | Aula 9 | KPSS em torno de tendência |
| D06 | Sem Ljung-Box na série e sem testes que não estão nos slides | No material, o Ljung-Box é usado só nos resíduos | Aula 2, slide 32 | Aplicar na série |
| D07 | Treino 77 meses, teste 19 (19,2 arredondado para baixo) | Regra 80/20 | Instruções | Teste de 20 meses |
| D08 | Diagnóstico e AICc nos modelos da série inteira; previsões nos modelos de treino | Igual ao script | AulaPratica1.R | Diagnóstico nos modelos de treino |
| D09 | Ljung-Box com 19 lags (menor entre 24 e 96/5), sem desconto de parâmetros | Padrão do `checkresiduals`; o desconto é só para ARIMA | AulaPratica1.R; Aula 2, slide 32 | Outro número de lags |
| D10 | Diagnóstico também no SES | O script não faz, mas todos os modelos precisam ser avaliados | | Seguir o script |
| D11 | Normalidade também pelo Q-Q e pelo Shapiro-Wilk | Métodos citados no material | `Diagnostico.pdf` | Kolmogorov-Smirnov |
| D12 | `ets` estima os parâmetros por máxima verossimilhança | Padrão do script; o slide cita minimizar EQM ou MAE | AulaPratica1.R; Aula 4 | Minimizar EQM |
| D13 | β e γ apresentados na parametrização do slide (β = βR/α e γ = γR/(1 − α)) | O R usa outra parametrização | Aula 5 | Mostrar os valores do R |
| D14 | Melhor de cada grupo: menor RMSE no teste; resíduos como ressalva; AICc só como informação | O professor escolhe pelo menor EQM no teste e avalia os resíduos em exercícios separados; o material não diz qual prevalece | Lista 2; Lista 1; Aula 1 | Exigir resíduo de ruído branco |
| D15 | Sem dummy de mudança de nível | Não afeta o ARIMA; fica como melhoria | Aula 1, slide 44 | Incluir a dummy |
