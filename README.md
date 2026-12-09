# Determinantes da adoção do regime de metas de inflação

Trabalho da disciplina de **Modelos Lineares Generalizados**: regressão binomial (logística) para explicar
por que alguns países adotaram o regime de metas de inflação e outros não.

- **Slides:** https://igor-millis.github.io/metas-inflacao-mlg/
- **Relatório (PDF):** [`relatorio/relatorio.pdf`](relatorio/relatorio.pdf) · fonte LaTeX em [`relatorio/relatorio.tex`](relatorio/relatorio.tex)
- **Guia explicativo (PDF):** [`relatorio/guia_explicacao.pdf`](relatorio/guia_explicacao.pdf): o porquê de cada passo, com fórmulas, interpretações e perguntas prováveis
- **Roteiro de fala (PDF):** [`relatorio/roteiro_apresentacao.pdf`](relatorio/roteiro_apresentacao.pdf): o que falar em cada um dos 54 slides

## Resultado principal

Amostra de 101 países com política monetária própria (42 adotantes); preditores medidos em 1990–1997.

```
logit(π) = −6,457 − 3,325·MENA + 0,441·log(pop) + 0,870·(logPIB − 8,154) − 0,343·(logPIB − 8,154)²
```

- Países maiores adotam mais (dobrar a população multiplica a chance por 1,36).
- A renda tem efeito em **U invertido**, com máximo perto de US$ 12,4 mil per capita.
- O Oriente Médio e Norte da África (MENA) adotou muito menos (RC = 0,036).
- Ajuste: Hosmer–Lemeshow p = 0,24; AUC = 0,84 (0,80 em validação leave-one-out); nenhum ponto fora do envelope simulado.

## Estrutura

| Arquivo | Conteúdo |
|---|---|
| `build_dataset.py` | Monta a base a partir das fontes (Zhang 2025, Banco Mundial, FMI) |
| `metas_inflacao.csv` | Base com política monetária própria (156 países; os 61 sem ela estão em `paises_excluidos.csv`) |
| `metas_inflacao_modelo.csv` / `.xlsx` | Base do modelo (101 países, sem faltantes) |
| `paises_excluidos.csv` | Países sem política monetária própria |
| `DICIONARIO.md` | Dicionário de variáveis |
| `mlgtrabalho.R` | Script original: percurso de seleção de variáveis |
| `analise_mlg.R` | Análise completa: gera `figuras/`, `tabelas/` e `resultados/numeros.txt` |
| `relatorio/` | Relatório técnico e guia explicativo em LaTeX |
| `docs/` | Slides (HTML próprio, 1920×1080), publicados no GitHub Pages |

## Como reproduzir

No R (≥ 4.1), na pasta do projeto:

```r
install.packages(c("readxl", "ggplot2", "patchwork", "car", "pROC", "logistf", "scales"))
source("analise_mlg.R", encoding = "UTF-8")
```

Para compilar o relatório (precisa do pacote `babel-portuges`):

```
cd relatorio
pdflatex relatorio.tex
pdflatex relatorio.tex
```

## Fontes

- Zhang, Z. (2025). *Inflation targets, bands, and track records: a dataset of inflation targeting countries*. Data in Brief, 61, 111753.
- Banco Mundial: World Development Indicators e Worldwide Governance Indicators.
- FMI: Historical Public Debt Database.
