# Dataset: adoção do regime de metas de inflação

Corte transversal de países (uma linha por país) para modelar, com regressão logística,
a probabilidade de um país adotar o regime de metas de inflação.
Gerado por `build_dataset.py` (rode de novo para atualizar).

| | |
|---|---|
| Países na amostra | 156 (46 adotantes, 110 não adotantes) |
| Com todos os 6 preditores principais | **101 países (42 adotantes)** |
| Excluídos (sem política monetária própria) | 61, listados em `paises_excluidos.csv` |

## Variável resposta

`metas = 1` se o país é classificado como adotante do regime de metas de inflação, conforme a
classificação do FMI (AREAER) reproduzida por **Zhang (2025)**: 41 países da base, mais
5 economias pequenas que o artigo cita como adotantes, mas deixa fora da base
(República Dominicana, Guatemala, Maurício, Mongólia e Uganda). O status vale até 2024.

`ano_adocao` é o primeiro ano com `IT = 1` na base de Zhang. Ele pode diferir de datas
citadas em outras fontes (ex.: Israel aparece em 2002, embora tenha metas informais desde 1992),
porque cada fonte usa um critério diferente para "regime pleno". Os 5 países pequenos não têm ano.

## Preditores (médias de 1990–1997)

Os preditores são medidos **antes** da maioria das adoções, para reduzir a causalidade reversa
(o regime de metas reduz a inflação; usar a inflação atual inverteria o efeito).

| Coluna | Descrição | Fonte | Sinal esperado |
|---|---|---|---|
| `log_pib_pc` | log do PIB per capita (US$ constantes de 2015) | Banco Mundial `NY.GDP.PCAP.KD` | + |
| `log_inflacao` | log(1 + inflação/100), inflação média anual | Banco Mundial `FP.CPI.TOTL.ZG` (deflator do PIB se faltar o IPC) | + |
| `abertura` | Comércio (exportações + importações), % PIB | Banco Mundial `NE.TRD.GNFS.ZS` | − |
| `credito_privado` | Crédito bancário ao setor privado, % PIB | Banco Mundial `FD.AST.PRVT.GD.ZS` | + |
| `divida_publica` | Dívida pública bruta, % PIB | FMI, Historical Public Debt Database (`DEBT1`) | − |
| `governanca` | Efetividade do governo (de −2,5 a +2,5), **média de 1996–1998** | Banco Mundial, Worldwide Governance Indicators | + |
| `log_populacao` | log da população (controle de tamanho) | Banco Mundial `SP.POP.TOTL` | + |

As colunas `pib_pc`, `inflacao_media` e `populacao` trazem os valores sem transformação.
`inflacao_fonte` indica se a inflação veio do IPC ou do deflator.

## Colunas de apoio

| Coluna | Uso |
|---|---|
| `regiao` | Região do Banco Mundial (para dummies ou efeitos regionais) |
| `renda_atual` | Classificação de renda **atual** do Banco Mundial (não é de 1990–97; não use como preditor) |
| `adotou_ate_1997` | 1 para os pioneiros (Austrália, Canadá, Nova Zelândia, Reino Unido, Suécia). Para eles os preditores são **pós-adoção**: faça uma análise de robustez excluindo-os |
| `ultimo_ano_metas` | Último ano com metas na base (Ucrânia: 2021) |
| `caso_fronteira` | Explica casos ambíguos: EUA, Argentina e Ucrânia |
| `pequeno_pop_1mi` | População abaixo de 1 milhão (dados mais frágeis) |
| `fonte_classificacao` | De onde veio o `metas = 1` |

## Países excluídos

Países que **não podem** adotar metas, por não terem política monetária própria:
zona do euro (inclui Bulgária, que entrou em 2026), uniões monetárias (UEMOA, CEMAC, ECCU),
países sem moeda própria (Equador, El Salvador, Panamá etc.) e conselhos da moeda
(Hong Kong, Bósnia, Djibuti, Brunei). Incluí-los como 0 distorceria o modelo.

## Limitações

- Com 42 adotantes na amostra completa, o modelo comporta cerca de **4 a 5 preditores**.
- A classificação do FMI envolve julgamento; há casos de fronteira (veja `caso_fronteira`).
- A governança só existe a partir de 1996, então é medida em 1996–1998, depois de alguns adotantes.
- O corte transversal mostra **associação** com características pré-adoção, não o momento da adoção.

## Referências

- Zhang, Z. (2025). *Inflation targets, bands, and track records: a dataset of inflation targeting
  countries*. Data in Brief, 61, 111753. Dados: Mendeley Data, doi:10.17632/g9m7rnvtw7.2.
- Banco Mundial. World Development Indicators e Worldwide Governance Indicators.
- FMI. Historical Public Debt Database (Abbas et al.).
- Literatura de determinantes da adoção: Carare & Stone (2006); Hu (2006); Lin & Ye (2007);
  Samarina & De Haan (2014).
