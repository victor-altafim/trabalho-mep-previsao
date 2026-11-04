# trabalho-mep-previsao

Trabalho prático de EST038 Métodos Estatísticos de Previsão (UFMG, 2026/2).

**Série:** taxa de consulta geral de diabetes mellitus no SUS (Medicina, Brasil), mensal, de jan/2017 a dez/2024.

## Como rodar

1. Abra `trabalho-mep-previsao.Rproj` no RStudio.
2. Rode `scripts/parte1_regressao_suavizacao.R` inteiro. Os pacotes que faltarem são instalados automaticamente.
3. Gráficos e tabelas são salvos em `figuras/`.

## Estrutura

```
dados/      base de dados (dados_3082.xlsx, aba MedicinaBR)
scripts/    scripts em R
figuras/    gráficos e tabelas gerados pelos scripts
docs/       explicação de cada parte (decisões, resultados, limitações)
```

## Andamento

| Parte | Conteúdo | Status |
|---|---|---|
| 1 | Análise exploratória, regressão e suavização exponencial | Concluída: ver [`docs/parte1.md`](docs/parte1.md) |
| 2 | ARIMA e SARIMA | Em andamento |
| Final | Comparação entre os grupos de modelos e relatório | A fazer |

