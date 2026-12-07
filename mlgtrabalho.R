# livraria ----
library(readxl)
library(esquisse)
library(ggplot2)
library(patchwork)

# dados ----
dados <- read_excel("metas_inflacao_modelo.xlsx")

# utilizado para gerar os gráficos: esquisser(dados)

# plots, visualizando comportamento ----
# regiao fill
ggplot(dados) +
  aes(x = regiao, fill = factor(metas), group = metas) +
  geom_bar(position = "fill") +
  scale_fill_manual(
    values = c("0" = "#18186C", "1" = "#67A29E"),
    labels = c("0" = "Não adota", "1" = "Adota")
  ) +
  labs(
    x = "",
    y = "Percentual",
    fill = "Meta de Inflação", # Coloque aqui o título desejado (ou NULL para remover)
    title = "Percentual de cada Região por Modelo de Metas de Inflação",
    subtitle = "dados de XXXX até XXXX",
    caption = "Dados extraídos de XXXX"
  ) +
  coord_flip() +
  ggthemes::theme_economist_white()

# Tema enxuto para painéis pequenos
tema_painel <- ggthemes::theme_economist_white() +
  theme(
    plot.title   = element_text(size = 11, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 8, hjust = 0),
    axis.title.y = element_text(size = 8),
    axis.text    = element_text(size = 8),
    axis.title.x = element_blank(),              # os rótulos do eixo já dizem o grupo
    legend.position = "none"
  )

dados$grupo <- factor(dados$metas, levels = c(0, 1),
                      labels = c("Não adotou", "Adotou"))

# Função para não repetir o mesmo bloco 7 vezes
box_metas <- function(var, titulo, rotulo_y, periodo = "1990–97") {
  ggplot(dados, aes(x = grupo, y = .data[[var]], fill = grupo)) +
    geom_boxplot(width = 0.6, outlier.size = 0.8) +
    scale_fill_manual(values = c("#9E9AC8", "#46337E")) +
    labs(title = titulo, subtitle = periodo, y = rotulo_y) +
    tema_painel
}

b <- box_metas("log_pib_pc",      "Renda",              "log PIB per capita")
c <- box_metas("log_inflacao",    "Inflação",           "log(1 + inflação)")
d <- box_metas("abertura",        "Abertura comercial", "Comércio (% PIB)")
e <- box_metas("credito_privado", "Crédito privado",    "Crédito (% PIB)")
f <- box_metas("divida_publica",  "Dívida pública",     "Dívida bruta (% PIB)")
g <- box_metas("governanca",      "Governança",         "Efetividade do governo", "1996–98")
h <- box_metas("log_populacao",   "Tamanho",            "log população")

# Variável binária: barras, não boxplot
i <- ggplot(dados, aes(x = grupo, fill = factor(adotou_ate_1997))) +
  geom_bar(width = 0.6) +
  scale_fill_manual(values = c("0" = "#9E9AC8", "1" = "#8FD744"),
                    labels = c("Não", "Sim"), name = "Até 1997?") +
  labs(title = "Pioneiros", subtitle = "Adoção até 1997", y = "Nº de países") +
  tema_painel +
  theme(legend.position = "bottom",
        legend.title = element_text(size = 7),
        legend.text  = element_text(size = 7))

(b + c + d + e) / (f + g + h + i) +
  plot_annotation(
    title    = "Características pré-adoção dos países, por regime de metas de inflação",
    subtitle = "101 países; 42 adotantes e 59 não adotantes",
    caption  = paste("Fontes: Banco Mundial (WDI e WGI); FMI, Historical Public Debt Database;",
                     "classificação de metas: FMI/AREAER via Zhang (2025)."),
    theme = ggthemes::theme_economist_white() +
      theme(plot.title = element_text(size = 14, face = "bold"),
            plot.caption = element_text(size = 7, hjust = 0))
  )

ggsave("eda_boxplots.png", width = 14, height = 8, dpi = 300)

# correlacao entre os preditores, o que espero
preditores <- c("log_pib_pc", "log_inflacao", "abertura",
"credito_privado", "divida_publica", "governanca", "log_populacao")
round(cor(dados[, preditores]), 2)

# modelos com uma variavel ----
glm(metas ~ log_pib_pc, data = dados, family = binomial)
glm(metas ~ log_inflacao, data = dados, family = binomial)
glm(metas ~ abertura, data = dados, family = binomial)
glm(metas ~ credito_privado, data = dados, family = binomial)
glm(metas ~ divida_publica, data = dados, family = binomial) # segunda melhor variavel no teste unico
glm(metas ~ governanca, data = dados, family = binomial)
glm(metas ~ regiao, data= dados, family = binomial) # segunda melhor variavel no teste unico

# divida publica: juntando duas a duas com divida publica ----
glm(metas ~ divida_publica + log_pib_pc, data = dados, family = binomial) 
glm(metas ~ divida_publica + log_inflacao, data = dados, family = binomial) 
glm(metas ~ divida_publica + abertura, data = dados, family = binomial) 
glm(metas ~ divida_publica + credito_privado, data = dados, family = binomial) 
glm(metas ~ divida_publica + governanca, data = dados, family = binomial)
glm(metas ~ divida_publica + regiao, data = dados, family = binomial) # melhor juncao em Deviance e AIC

# regiao: juntando duas a duas com regiao ----
glm(metas ~ regiao + log_pib_pc, data = dados, family = binomial) 
glm(metas ~ regiao + log_inflacao, data = dados, family = binomial) 
glm(metas ~ regiao + abertura, data = dados, family = binomial) 
glm(metas ~ regiao + credito_privado, data = dados, family = binomial) 
glm(metas ~ regiao + governanca, data = dados, family = binomial) 

# teste da verossimilhanca para modelos aninhados ----
modelo_dp_r <- glm(metas ~ divida_publica + regiao, data = dados, family = binomial) # completo
modelo_r <- glm(metas ~ regiao, data = dados, family = binomial) # completo

deviance <- deviance(modelo_r) - deviance(modelo_dp_r)
gl <- df.residual(modelo_r) - df.residual(modelo_dp_r)

pchisq(deviance, df = gl, lower.tail = FALSE)
anova(modelo_dp_r, modelo_r, test = "Chisq")

# anova indicou que a queda de deviance eh grande demais para ser ao acaso

# verificar a insercao de uma terceira variavel ----
glm(metas ~ divida_publica + regiao + log_pib_pc, data = dados, family = binomial)
glm(metas ~ divida_publica + regiao + log_inflacao, data = dados, family = binomial)
glm(metas ~ divida_publica + regiao + log_populacao, data = dados, family = binomial) # esse aqui, testar a entrada desse novo beta
glm(metas ~ divida_publica + regiao + abertura, data = dados, family = binomial)
glm(metas ~ divida_publica + regiao + credito_privado, data = dados, family = binomial)
glm(metas ~ divida_publica + regiao + divida_publica, data = dados, family = binomial)
glm(metas ~ divida_publica + regiao + governanca, data = dados, family = binomial)

# testando na verossimilhanca a inclusao da variavel
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao, data = dados, family = binomial) 
modelo_reduzido <- glm(metas ~ divida_publica + regiao, data = dados, family = binomial) 
anova(modelo_reduzido, modelo_completo, test = "Chisq")

# testando a inclusao de mais uma variavel
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + log_pib_pc, data = dados, family = binomial) # 96.31 , 116.3
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + log_inflacao, data = dados, family = binomial) # 101.4 , 121.4
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + log_populacao, data = dados, family = binomial) # 101.5 , 119.5
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + abertura, data = dados, family = binomial) # 100.6 , 120.6
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + credito_privado, data = dados, family = binomial) # 100.9 , 120.9
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + governanca, data = dados, family = binomial) # 96.6 , 116.6

# comparando o adicao de log pib pc
summary(glm(metas ~ divida_publica + regiao + log_populacao + log_pib_pc, data = dados, family = binomial)) # 96.31 , 116.3
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + log_pib_pc, data = dados, family = binomial)
modelo_reduzido <- glm(metas ~regiao + log_populacao + log_pib_pc, data = dados, family = binomial) # divida publica perdeu significancia
anova(modelo_reduzido, modelo_completo, test = "Chisq")

# comparando com a adicao de governanca
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao , data = dados, family = binomial) # 96.6 , 116.6
modelo_reduzido <- glm(metas ~ regiao + log_populacao + governanca, data = dados, family = binomial)
anova(modelo_reduzido, modelo_completo, test = "Chisq") # divida publica perdeu significancia # 99.601

# como os dois deram a mesma coisa
cor(dados$log_pib_pc, dados$governanca)

# ajustando conjunto de dados de novo ---
# Tabela de correspondência: região original -> grupo
mapa_regiao <- c(
  "Europe & Central Asia"                             = "Europa_AmNorte",
  "North America"                                     = "Europa_AmNorte",
  "Latin America & Caribbean"                         = "America_Latina",
  "East Asia & Pacific"                               = "Asia",
  "South Asia"                                        = "Asia",
  "Middle East, North Africa, Afghanistan & Pakistan" = "OrMedio_Africa",
  "Sub-Saharan Africa"                                = "OrMedio_Africa"
)

dados$regiao_ag <- factor(mapa_regiao[as.character(dados$regiao)])

# Confere se algum país ficou sem grupo (nome digitado errado, por exemplo)
stopifnot(!anyNA(dados$regiao_ag))

# Categoria de referência
dados$regiao_ag <- relevel(dados$regiao_ag, ref = "OrMedio_Africa")

table(dados$regiao_ag, dados$metas)

# Modelo pos agrupamento ----
modelo_completo <- glm(metas ~ divida_publica + regiao + log_populacao + log_pib_pc, data = dados, family = binomial) # 96.6 , 116.6
modelo_reduzido <- glm(metas ~ regiao + log_populacao + log_pib_pc, data = dados, family = binomial)
anova(modelo_reduzido, modelo_completo, test = "Chisq") # divida publica perdeu significancia # 99.601
AIC(modelo_reduzido, modelo_completo)


# Avaliando funcao de ligação ----
m_logit  <- glm(metas ~ regiao + log_populacao + log_pib_pc, family = binomial(link = "logit"),  data = dados)
m_probit  <- glm(metas ~ regiao + log_populacao + log_pib_pc, family = binomial(link = "probit"),  data = dados)
m_cloglog  <- glm(metas ~ regiao + log_populacao + log_pib_pc, family = binomial(link = "cloglog"),  data = dados)
AIC(m_logit, m_probit, m_cloglog)

# adicao de termos quadraticos ----
modelo_completo <- glm(metas ~ regiao + log_populacao + I(log_pib_pc^2) + log_pib_pc, family = binomial(link = "logit"),  data = dados)
modelo_reduzido <- glm(metas ~ regiao + log_populacao + log_pib_pc, family = binomial(link = "logit"),  data = dados)
anova(modelo_reduzido, modelo_completo, test = "Chisq")
summary(glm(metas ~ regiao + log_populacao + I(log_pib_pc^2) + log_pib_pc, family = binomial(link = "logit"),  data = dados))

# parei no meio do processo de entendimetno sobre a linearidade (ou nao) no logit