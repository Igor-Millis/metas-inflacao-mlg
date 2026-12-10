# =============================================================================
# Determinantes da adoção do regime de metas de inflação
# Modelos Lineares Generalizados: regressão binomial (logística)
#
# Script reprodutível: gera todas as figuras (figuras/), as tabelas LaTeX
# (tabelas/) e um resumo numérico (resultados/numeros.txt) usados no
# relatório (relatorio/relatorio.tex) e nos slides (docs/index.html).
#
# Roteiro da modelagem:
#   1. Análise exploratória (natureza de Y, média-variância, correlação)
#   2. Especificação dos três componentes do MLG
#   3. Estimação por máxima verossimilhança (IRLS)
#   4. Seleção de variáveis e comparação de modelos
#   5. Diagnóstico (resíduos, envelope, influência, sensibilidade)
#   6. Interpretação (razões de chances, probabilidades previstas)
#
# Como rodar (na pasta do projeto):
#   source("analise_mlg.R", encoding = "UTF-8")
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(ggplot2)
  library(patchwork)
  library(ggrepel)
  library(ggdist)
  library(car)       # vif
  library(pROC)      # curva ROC
  library(logistf)   # regressão de Firth (sensibilidade)
  library(splines)   # splines naturais
  library(maps)      # mapa-múndi
})

set.seed(2026)
for (p in c("figuras", "tabelas", "resultados")) dir.create(p, showWarnings = FALSE)
unlink(list.files("figuras", pattern = "\\.png$", full.names = TRUE))

# ---- Paleta (validada para daltonismo nos três primeiros tons) ---------------
ADOTA  <- "#2e598f"   # azul-marinho: adota metas
NAO    <- "#824717"   # marrom: não adota
TERC   <- "#1c7b5a"   # verde: terceira série
TINTA  <- "#191919"   # texto principal
TINTA2 <- "#666666"   # texto secundário
GRADE  <- "#e7e7e7"   # linhas de grade
EIXO   <- "#c2c2c2"   # eixo / linhas de referência
CINZA1 <- "#bdbdbd"
CINZA2 <- "#e9e9e9"
AZUL_ESC <- "#14273f"
VERM   <- "#a8322d"
cores_grupo <- c("Não adota" = NAO, "Adota" = ADOTA)

FONTE <- "Segoe UI"
tema <- theme_minimal(base_size = 13, base_family = FONTE) +
  theme(text = element_text(colour = TINTA),
        axis.text = element_text(colour = TINTA2, size = 11),
        axis.title = element_text(colour = TINTA2, size = 12),
        panel.grid.major = element_line(colour = GRADE, linewidth = 0.35),
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 14, colour = TINTA),
        plot.title.position = "plot",
        plot.subtitle = element_text(colour = TINTA2, size = 11.5),
        plot.caption = element_text(colour = TINTA2, size = 10, hjust = 0),
        plot.caption.position = "plot",
        strip.text = element_text(face = "bold", colour = TINTA, size = 12, hjust = 0),
        legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.text = element_text(colour = TINTA2, size = 11.5),
        plot.margin = margin(10, 14, 10, 10))
theme_set(tema)
update_geom_defaults("text", list(family = FONTE, colour = TINTA))
update_geom_defaults("label", list(family = FONTE, colour = TINTA))

salvar <- function(nome, p, w = 11.5, h = 5.4) {
  ggsave(file.path("figuras", paste0(nome, ".png")), p, width = w, height = h,
         dpi = 200, bg = "white", device = ragg::agg_png)
}

# ---- Saída numérica ----------------------------------------------------------
out <- file("resultados/numeros.txt", open = "wt", encoding = "UTF-8")
say <- function(...) { cat(..., "\n", file = out, sep = ""); invisible() }
fmt <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = "")
fmtp <- function(p) ifelse(p < 0.001, "< 0,001", sub("\\.", ",", formatC(p, format = "f", digits = 3)))
br <- function(x, d = 2) sub("\\.", ",", fmt(x, d))     # vírgula decimal
virg <- function(x) format(x, decimal.mark = ",", big.mark = ".")

# ---- Tabelas LaTeX (booktabs) ----------------------------------------------
tab_tex <- function(df, arquivo, alinh = NULL, dest = NULL) {
  if (is.null(alinh)) alinh <- paste0("l", strrep("r", ncol(df) - 1))
  linhas <- apply(df, 1, function(r) paste(r, collapse = " & "))
  if (!is.null(dest)) linhas[dest] <- paste0("\\rowcolor{destaque} ", linhas[dest])
  txt <- c(sprintf("\\begin{tabular}{%s}", alinh), "\\toprule",
           paste(paste0("\\textbf{", names(df), "}"), collapse = " & "), "\\\\ \\midrule",
           paste0(linhas, " \\\\"), "\\bottomrule", "\\end{tabular}")
  writeLines(enc2utf8(txt), file.path("tabelas", arquivo), useBytes = TRUE)
}
esc <- function(x) gsub("&", "\\\\&", gsub("_", "\\\\_", x))

# =============================================================================
# 1. DADOS
# =============================================================================
dados <- as.data.frame(read_excel("metas_inflacao_modelo.xlsx"))
base_completa <- read.csv("metas_inflacao.csv", encoding = "UTF-8")
excluidos <- read.csv("paises_excluidos.csv", encoding = "UTF-8")
n <- nrow(dados); n1 <- sum(dados$metas); n0 <- n - n1
say("n = ", n, "; adotantes = ", n1, "; nao adotantes = ", n0, "; proporcao = ", fmt(n1 / n, 3))
say("base completa = ", nrow(base_completa), " paises (", sum(base_completa$metas), " adotantes); excluidos = ", nrow(excluidos))

dados$grupo <- factor(dados$metas, 0:1, c("Não adota", "Adota"))
nomes_reg <- c("East Asia & Pacific" = "Leste Asiático e Pacífico",
               "Europe & Central Asia" = "Europa e Ásia Central",
               "Latin America & Caribbean" = "América Latina e Caribe",
               "Middle East, North Africa, Afghanistan & Pakistan" = "Oriente Médio e Norte da África",
               "North America" = "América do Norte", "South Asia" = "Sul da Ásia",
               "Sub-Saharan Africa" = "África Subsaariana")
dados$regiao_pt <- unname(nomes_reg[dados$regiao])

preditores <- c("log_pib_pc", "log_inflacao", "abertura", "credito_privado",
                "divida_publica", "governanca", "log_populacao")
rotulos <- c(log_pib_pc = "log PIB per capita", log_inflacao = "log(1 + inflação)",
             abertura = "Abertura comercial (% PIB)", credito_privado = "Crédito privado (% PIB)",
             divida_publica = "Dívida pública (% PIB)", governanca = "Governança",
             log_populacao = "log população")

# =============================================================================
# 2. ANÁLISE EXPLORATÓRIA
# =============================================================================

# ---- 2.1 Mapa: quem adota ----------------------------------------------------
mundo <- map_data("world")
mundo <- mundo[mundo$region != "Antarctica", ]
mundo$iso3 <- suppressWarnings(iso.alpha(mundo$region, n = 3))
status <- rbind(
  data.frame(iso3 = excluidos$iso3, st = "Sem política monetária própria"),
  data.frame(iso3 = base_completa$iso3[!base_completa$iso3 %in% dados$iso3],
             st = "Fora da amostra (dados incompletos)"),
  data.frame(iso3 = dados$iso3, st = ifelse(dados$metas == 1, "Adota metas", "Não adota")))
mundo$st <- status$st[match(mundo$iso3, status$iso3)]
mundo$st[is.na(mundo$st)] <- "Fora da amostra (dados incompletos)"
mundo$st <- factor(mundo$st, c("Adota metas", "Não adota", "Sem política monetária própria",
                               "Fora da amostra (dados incompletos)"))
p_mapa <- ggplot(mundo, aes(long, lat, group = group, fill = st)) +
  geom_polygon(colour = "white", linewidth = 0.12) +
  scale_fill_manual(values = c(ADOTA, NAO, CINZA1, CINZA2), drop = FALSE) +
  coord_quickmap(xlim = c(-170, 190), ylim = c(-56, 84), expand = FALSE) +
  guides(fill = guide_legend(nrow = 1)) +
  theme_void(base_family = FONTE, base_size = 13) +
  theme(legend.position = "top", legend.title = element_blank(), legend.justification = "left",
        legend.text = element_text(colour = TINTA2, size = 11.5), plot.margin = margin(6, 6, 6, 6))
salvar("fig01_mapa", p_mapa, 12, 5.6)

# ---- 2.2 Linha do tempo das adoções ------------------------------------------
adot <- base_completa[!is.na(base_completa$ano_adocao), c("pais", "iso3", "ano_adocao")]
anos <- 1988:2024
acum <- data.frame(ano = anos, n = sapply(anos, function(a) sum(adot$ano_adocao <= a)))
nomes_pt <- c(NZL = "Nova Zelândia", CAN = "Canadá", GBR = "Reino Unido", BRA = "Brasil",
              CHL = "Chile", MEX = "México", KOR = "Coreia do Sul", JPN = "Japão", IND = "Índia",
              RUS = "Rússia", UZB = "Uzbequistão")
marc <- adot[adot$iso3 %in% names(nomes_pt), ]
marc$nome <- nomes_pt[marc$iso3]
marc$n <- acum$n[match(marc$ano_adocao, acum$ano)]
p_tempo <- ggplot(acum, aes(ano, n)) +
  annotate("rect", xmin = 1990, xmax = 1997.99, ymin = -Inf, ymax = Inf, fill = "#e7edf4") +
  annotate("text", x = 1994, y = 39, label = "Janela dos preditores\n(médias de 1990–1997)",
           colour = AZUL_ESC, size = 3.9, family = FONTE, lineheight = 0.95) +
  geom_step(colour = ADOTA, linewidth = 1.1) +
  geom_point(data = marc, aes(ano_adocao, n), colour = ADOTA, size = 2.8) +
  geom_text_repel(data = marc, aes(ano_adocao, n, label = paste0(nome, " (", ano_adocao, ")")),
                  size = 3.6, family = FONTE, colour = TINTA, nudge_y = 6, nudge_x = -1.5, segment.colour = EIXO,
                  min.segment.length = 0, seed = 1, box.padding = 0.6, force = 3, direction = "both") +
  scale_x_continuous(breaks = seq(1990, 2024, 5), expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(limits = c(0, 45), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Países com metas (acumulado)")
salvar("fig02_linha_tempo", p_tempo, 11.5, 4.9)
say("Adocoes ate 1997: ", sum(adot$ano_adocao <= 1997), "; ate 2024: ", nrow(adot), " (com ano)")

# ---- 2.3 Natureza de Y e relação média-variância ------------------------------
reg_mv <- do.call(rbind, lapply(split(dados, dados$regiao_pt), function(g)
  data.frame(regiao = g$regiao_pt[1], n = nrow(g), p = mean(g$metas),
             v = if (nrow(g) > 1) var(g$metas) else NA)))
curva <- data.frame(mu = seq(0, 1, length = 200)); curva$v <- curva$mu * (1 - curva$mu)
p_mv <- ggplot() +
  geom_line(data = curva, aes(mu, v), colour = EIXO, linewidth = 1.1) +
  geom_point(data = reg_mv, aes(p, v * (n - 1) / n, size = n), colour = ADOTA, alpha = 0.9) +
  geom_text_repel(data = reg_mv, aes(p, v * (n - 1) / n, label = regiao), size = 3.5, family = FONTE,
                  colour = TINTA, seed = 2, box.padding = 0.5, min.segment.length = 0, segment.colour = EIXO) +
  annotate("text", x = 0.9, y = 0.215, label = "V(\u03bc) = \u03bc(1 \u2212 \u03bc)", colour = TINTA2,
           size = 4, family = FONTE) +
  scale_size_continuous(range = c(2.5, 6), guide = "none") +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 0.27)) +
  labs(x = "Média: proporção de adotantes na região", y = "Variância de Y na região",
       title = "Com Y 0/1, a variância é função da média",
       subtitle = "Em qualquer grupo, var = p(1 \u2212 p): os pontos caem na curva por construção
Cada ponto é uma região (tamanho = nº de países)")
lpm <- lm(metas ~ regiao + log_populacao + log_pib_pc, dados)
lp <- data.frame(ajuste = fitted(lpm), ordem = rank(fitted(lpm), ties.method = "first"), grupo = dados$grupo)
fora_lpm <- sum(lp$ajuste < 0 | lp$ajuste > 1)
say("Modelo linear (MQO) regiao+pop+pib: ", fora_lpm, " previsoes fora de [0,1]; faixa ", fmt(min(lp$ajuste), 3), " a ", fmt(max(lp$ajuste), 3))
p_lpm <- ggplot(lp, aes(ordem, ajuste)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 1, fill = "#f1f4f8") +
  geom_hline(yintercept = c(0, 1), colour = EIXO, linewidth = 0.5) +
  geom_point(aes(colour = ajuste < 0 | ajuste > 1), size = 2.3) +
  scale_colour_manual(values = c(`FALSE` = CINZA1, `TRUE` = VERM), labels = c("dentro de [0, 1]", "fora de [0, 1]")) +
  scale_y_continuous(labels = scales::percent, breaks = seq(-0.2, 1.2, 0.2)) +
  labs(x = "Países ordenados pela previsão", y = "“Probabilidade” prevista",
       title = "Regressão linear comum prevê fora de [0, 1]",
       subtitle = paste0("MQO com região, log população e log PIB: ", fora_lpm, " países fora do intervalo"))
salvar("fig03_media_variancia", p_mv + p_lpm + plot_layout(widths = c(1, 1)), 12.5, 5.2)

# ---- 2.4 Diferenças padronizadas entre os grupos -------------------------------
desc <- do.call(rbind, lapply(preditores, function(v) {
  x0 <- dados[[v]][dados$metas == 0]; x1 <- dados[[v]][dados$metas == 1]
  sp <- sqrt(((length(x0) - 1) * var(x0) + (length(x1) - 1) * var(x1)) / (n - 2))
  dd <- (mean(x1) - mean(x0)) / sp
  se <- sqrt(n / (n1 * n0) + dd^2 / (2 * n))
  w <- suppressWarnings(wilcox.test(x1, x0))
  data.frame(var = v, rot = rotulos[v], m0 = median(x0), q0 = IQR(x0), m1 = median(x1), q1 = IQR(x1),
             media = mean(dados[[v]]), dp = sd(dados[[v]]), d = dd, lo = dd - 1.96 * se, hi = dd + 1.96 * se,
             p = w$p.value)
}))
say("\n# Descritiva (mediana (IIQ) nao/sim, d de Cohen, p Wilcoxon)")
for (i in seq_len(nrow(desc))) say(desc$rot[i], " | ", br(desc$m0[i]), " (", br(desc$q0[i]), ") | ", br(desc$m1[i]), " (", br(desc$q1[i]), ") | d=", br(desc$d[i]), " [", br(desc$lo[i]), "; ", br(desc$hi[i]), "] | p=", fmtp(desc$p[i]))
tab_tex(data.frame(`Variável` = gsub("%", "\\%", desc$rot, fixed = TRUE),
                   `Não adota: med. (IIQ)` = paste0(br(desc$m0), " (", br(desc$q0), ")"),
                   `Adota: med. (IIQ)` = paste0(br(desc$m1), " (", br(desc$q1), ")"),
                   `$d$ de Cohen` = br(desc$d), `p (Wilcoxon)` = fmtp(desc$p), check.names = FALSE),
        "descritiva.tex")
desc$rot <- factor(desc$rot, desc$rot[order(desc$d)])
desc$sig <- ifelse(desc$p < 0.05, "Diferença significativa (Wilcoxon, 5%)", "Não significativa")
p_d <- ggplot(desc, aes(d, rot)) +
  annotate("rect", xmin = -0.2, xmax = 0.2, ymin = -Inf, ymax = Inf, fill = "#f3f3f3") +
  geom_vline(xintercept = 0, colour = EIXO, linewidth = 0.6) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, colour = CINZA1, linewidth = 1.6) +
  geom_point(aes(fill = sig), shape = 21, size = 4.6, colour = "white", stroke = 1.2) +
  scale_fill_manual(values = c(ADOTA, CINZA1)) +
  annotate("text", x = -0.95, y = 0.55, label = "\u2190 maior entre os que NÃO adotam", hjust = 0,
           colour = TINTA2, size = 3.7, family = FONTE) +
  annotate("text", x = 0.95, y = 0.55, label = "maior entre os que adotam \u2192", hjust = 1,
           colour = TINTA2, size = 3.7, family = FONTE) +
  scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.25), labels = function(x) sub("\\.", ",", x)) +
  labs(x = "Diferença padronizada das médias (d de Cohen) com IC 95%", y = NULL)
salvar("fig04_diferencas", p_d, 11.5, 5)

# ---- 2.5 Distribuições por grupo ---------------------------------------------
longo <- do.call(rbind, lapply(preditores, function(v)
  data.frame(var = unname(rotulos[v]), x = dados[[v]], grupo = dados$grupo)))
longo$var <- factor(longo$var, rotulos[preditores])
p_dist <- ggplot(longo, aes(x = x, y = grupo, fill = grupo, colour = grupo)) +
  stat_slab(alpha = 0.35, scale = 0.8, colour = NA, normalize = "panels") +
  geom_point(position = position_nudge(y = -0.13), size = 1.4, alpha = 0.55, shape = 16) +
  stat_pointinterval(.width = 0.5, point_size = 3, interval_size = 3.2, position = position_nudge(y = -0.02),
                     point_interval = "median_qi") +
  scale_fill_manual(values = cores_grupo) + scale_colour_manual(values = cores_grupo) +
  facet_wrap(~var, scales = "free_x", ncol = 4) +
  labs(x = NULL, y = NULL) +
  theme(legend.position = "none", panel.spacing.x = unit(1.4, "lines"), axis.text.y = element_text(colour = TINTA))
salvar("fig05_distribuicoes", p_dist, 13, 6.2)

# ---- 2.6 Proporção de adotantes por quintil -----------------------------------
quint <- do.call(rbind, lapply(preditores, function(v) {
  q <- cut(dados[[v]], unique(quantile(dados[[v]], 0:5 / 5)), include.lowest = TRUE, labels = FALSE)
  data.frame(var = unname(rotulos[v]), q = as.vector(tapply(q, q, function(z) z[1])),
             p = as.vector(tapply(dados$metas, q, mean)), m = as.vector(tapply(dados$metas, q, length)))
}))
quint$var <- factor(quint$var, rotulos[preditores])
quint$lab <- c("Q1", "Q2", "Q3", "Q4", "Q5")[quint$q]
p_quint <- ggplot(quint, aes(lab, p)) +
  geom_hline(yintercept = n1 / n, colour = EIXO, linewidth = 0.6) +
  geom_col(fill = ADOTA, width = 0.68) +
  geom_text(aes(label = scales::percent(p, accuracy = 1)), vjust = -0.45, size = 3.4, colour = TINTA2) +
  facet_wrap(~var, ncol = 4) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1), breaks = c(0, 0.5, 1)) +
  labs(x = "Quintil do preditor (Q1 = 20% menores)", y = "Proporção de adotantes",
       caption = "Linha cinza: proporção geral de adotantes (41,6%).") +
  theme(panel.grid.major.x = element_blank(), panel.spacing.x = unit(1.2, "lines"))
salvar("fig06_quintis", p_quint, 13, 6.2)

# ---- 2.7 Regiões ---------------------------------------------------------------
tr <- table(dados$regiao_pt, dados$metas)
pr <- data.frame(regiao = rownames(tr), adota = tr[, 2], n = rowSums(tr)); pr$prop <- pr$adota / pr$n
pr$regiao <- reorder(pr$regiao, pr$prop)
p_reg <- ggplot(pr, aes(prop, regiao)) +
  geom_col(fill = ADOTA, width = 0.62) +
  geom_vline(xintercept = n1 / n, colour = TINTA2, linewidth = 0.5, linetype = "solid") +
  geom_text(aes(label = paste0(scales::percent(prop, accuracy = 1), "  (", adota, " de ", n, ")")),
            hjust = -0.08, size = 3.8, colour = TINTA) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1.05), breaks = seq(0, 1, 0.25)) +
  labs(x = "Proporção de adotantes", y = NULL, caption = "Linha vertical: proporção geral de adotantes (42%).") +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA, size = 12))
salvar("fig07_regioes", p_reg, 11.5, 4.8)
treg <- data.frame(Regiao = rownames(tr), Nao = tr[, 1], Sim = tr[, 2], Total = rowSums(tr), Prop = br(tr[, 2] / rowSums(tr), 2))
names(treg) <- c("Região", "Não adota", "Adota", "Total", "Prop. adotantes")
tab_tex(treg, "regioes.tex")
say("Fisher regiao p = ", fmtp(fisher.test(tr, simulate.p.value = TRUE, B = 1e5)$p.value))

# ---- 2.8 Correlação e multicolinearidade -------------------------------------
cm <- cor(dados[, preditores])
say("\n# Correlacoes"); say("cor(log_pib_pc, governanca) = ", br(cm["log_pib_pc", "governanca"]))
for (i in 1:6) for (j in (i + 1):7) if (abs(cm[i, j]) > 0.5) say(preditores[i], " x ", preditores[j], " = ", br(cm[i, j]))
cdf <- expand.grid(a = seq_along(preditores), b = seq_along(preditores))
cdf <- cdf[cdf$a > cdf$b, ]
cdf$r <- cm[cbind(cdf$a, cdf$b)]
curto <- c("log PIB pc", "log inflação", "Abertura", "Crédito", "Dívida", "Governança", "log pop.")
cdf$A <- factor(curto[cdf$a], curto); cdf$B <- factor(curto[cdf$b], rev(curto))
p_cor <- ggplot(cdf, aes(B, A, fill = r)) + geom_tile(colour = "white", linewidth = 1.2) +
  geom_text(aes(label = sub("\\.", ",", sprintf("%.2f", r))), size = 4, colour = ifelse(abs(cdf$r) > 0.55, "white", TINTA)) +
  scale_fill_gradient2(low = NAO, mid = "#efefef", high = ADOTA, limits = c(-1, 1), name = "r de Pearson") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL) + coord_fixed() +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 30, hjust = 0, colour = TINTA),
        axis.text.y = element_text(colour = TINTA), legend.position = "right", legend.title = element_text(colour = TINTA2, size = 11))
g_full <- glm(metas ~ log_pib_pc + log_inflacao + abertura + credito_privado + divida_publica + governanca + log_populacao,
              binomial, dados)
vf <- vif(g_full)
vdf <- data.frame(v = factor(curto, rev(curto)), vif = as.numeric(vf[preditores]))
say("\n# VIF (modelo com os 7 preditores)"); for (i in seq_len(nrow(vdf))) say(curto[i], " = ", br(vdf$vif[i]))
p_vif <- ggplot(vdf, aes(vif, v)) +
  geom_col(fill = ADOTA, width = 0.6) +
  geom_vline(xintercept = 5, colour = VERM, linewidth = 0.6) +
  annotate("text", x = 5.1, y = 7.4, label = "VIF = 5 (alerta)", hjust = 0, size = 3.6, colour = TINTA2) +
  geom_text(aes(label = br(vif)), hjust = -0.25, size = 3.8, colour = TINTA) +
  scale_x_continuous(limits = c(0, 7), breaks = 0:7) +
  labs(x = "Fator de inflação da variância (VIF)", y = NULL) +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = TINTA))
salvar("fig08_correlacao", p_cor + p_vif + plot_layout(widths = c(1.15, 1)), 12.5, 5.4)

# ---- 2.9 Renda × tamanho -------------------------------------------------------
dest_iso <- c("USA", "CHN", "IND", "BRA", "CHE", "ISR", "UGA", "NZL", "CHL", "SAU", "JPN", "NOR",
              "SGP", "ARG", "GBR", "IRN", "ISL", "MEX", "DNK", "QAT")
dados$nome_pt <- dados$pais
trad <- c("United States" = "EUA", "China" = "China", "India" = "Índia", "Brazil" = "Brasil",
          "Switzerland" = "Suíça", "Israel" = "Israel", "Uganda" = "Uganda", "New Zealand" = "Nova Zelândia",
          "Chile" = "Chile", "Saudi Arabia" = "Arábia Saudita", "Japan" = "Japão", "Norway" = "Noruega",
          "Singapore" = "Singapura", "Argentina" = "Argentina", "United Kingdom" = "Reino Unido",
          "Iran, Islamic Rep." = "Irã", "Iceland" = "Islândia", "Mexico" = "México", "Denmark" = "Dinamarca",
          "Qatar" = "Catar", "Canada" = "Canadá", "Kenya" = "Quênia", "Ghana" = "Gana", "Armenia" = "Armênia",
          "Mongolia" = "Mongólia", "Albania" = "Albânia", "Georgia" = "Geórgia", "Moldova" = "Moldávia",
          "Malaysia" = "Malásia", "Venezuela, RB" = "Venezuela", "Belarus" = "Belarus",
          "Mauritius" = "Maurício", "Sri Lanka" = "Sri Lanka", "Seychelles" = "Seicheles")
dados$nome_pt <- ifelse(dados$pais %in% names(trad), trad[dados$pais], dados$pais)
dados$mena_lab <- ifelse(grepl("Middle East", dados$regiao), "MENA", "Demais")
p_sc <- ggplot(dados, aes(exp(log_pib_pc), exp(log_populacao) / 1e6)) +
  geom_point(aes(fill = grupo, shape = mena_lab), size = 3.6, colour = "white", stroke = 0.7, alpha = 0.95) +
  geom_text_repel(data = dados[dados$iso3 %in% dest_iso, ], aes(label = nome_pt), size = 3.4, family = FONTE,
                  colour = TINTA, seed = 3, box.padding = 0.4, min.segment.length = 0, segment.colour = EIXO, max.overlaps = 30) +
  scale_fill_manual(values = cores_grupo) +
  scale_shape_manual(values = c(Demais = 21, MENA = 24), labels = c("Demais regiões", "Oriente Médio e N. África")) +
  scale_x_log10(labels = scales::dollar_format(accuracy = 1, big.mark = ".", decimal.mark = ","),
                breaks = c(300, 1000, 3000, 10000, 30000, 100000)) +
  scale_y_log10(breaks = c(0.1, 1, 10, 100, 1000), labels = c("0,1", "1", "10", "100", "1.000")) +
  guides(fill = guide_legend(override.aes = list(shape = 21, size = 4)), shape = guide_legend(override.aes = list(fill = CINZA1, size = 4))) +
  labs(x = "PIB per capita, média 1990–97 (US$ de 2015, escala log)", y = "População (milhões, escala log)")
salvar("fig09_renda_tamanho", p_sc, 11.5, 5.6)

# =============================================================================
# 3. COMPONENTES DO MLG: funções de ligação
# =============================================================================
eta <- seq(-5, 5, length = 300)
lig <- rbind(data.frame(eta = eta, p = plogis(eta), l = "logit"),
             data.frame(eta = eta, p = pnorm(eta / 1.6), l = "probit (\u03b7/1,6)"),
             data.frame(eta = eta, p = 1 - exp(-exp(eta / 1.3 - 0.37)), l = "complemento log-log"))
lig$l <- factor(lig$l, c("logit", "probit (\u03b7/1,6)", "complemento log-log"))
p_lig <- ggplot(lig, aes(eta, p, colour = l)) + geom_hline(yintercept = c(0, 1), colour = EIXO, linewidth = 0.4) +
  geom_line(linewidth = 1.3) +
  scale_colour_manual(values = c(ADOTA, NAO, TERC)) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Preditor linear \u03b7", y = "\u03c0 = g\u207b¹(\u03b7)")
salvar("fig10_ligacoes", p_lig, 6.4, 4.2)

# =============================================================================
# 4. SELEÇÃO DE VARIÁVEIS
# =============================================================================
ajusta <- function(f, link = "logit", data = dados) {
  m <- glm(as.formula(f), binomial(link), data)
  m$call$formula <- formula(m); m$call$family <- call("binomial", link); m$call$data <- quote(dados)
  m
}
linha <- function(f) { m <- ajusta(paste("metas ~", f))
  data.frame(Modelo = f, p = length(coef(m)), Deviance = deviance(m), gl = df.residual(m), AIC = AIC(m), BIC = BIC(m)) }
tab_modelos <- function(fs, arquivo, dest = NULL) {
  t <- do.call(rbind, lapply(fs, linha))
  t2 <- data.frame(Modelo = paste0("\\texttt{", esc(t$Modelo), "}"), p = t$p, Deviance = br(t$Deviance),
                   gl = t$gl, AIC = br(t$AIC), BIC = br(t$BIC))
  tab_tex(t2, arquivo, "lrrrrr", dest)
  say("\n# ", arquivo); for (i in seq_len(nrow(t))) say(paste(t$Modelo[i], t$p[i], fmt(t$Deviance[i]), t$gl[i], fmt(t$AIC[i]), fmt(t$BIC[i]), sep = " | "))
  t
}
m_nulo <- glm(metas ~ 1, binomial, dados)
say("\nDeviance nula = ", fmt(deviance(m_nulo)), " (gl ", df.residual(m_nulo), "), AIC = ", fmt(AIC(m_nulo)))
t1 <- tab_modelos(c("regiao", "divida_publica", "log_populacao", "governanca", "log_pib_pc", "credito_privado",
                    "abertura", "log_inflacao"), "passo1_univariados.tex", 1:2)
t2 <- tab_modelos(paste("divida_publica +", c("regiao", "log_populacao", "abertura", "governanca", "log_inflacao",
                                              "log_pib_pc", "credito_privado")), "passo2_pares_divida.tex", 1)
t2b <- tab_modelos(paste("regiao +", c("log_populacao", "abertura", "log_pib_pc", "governanca", "credito_privado",
                                       "log_inflacao")), "passo2_pares_regiao.tex", 1)
t3 <- tab_modelos(paste("divida_publica + regiao +", c("log_populacao", "abertura", "governanca", "log_pib_pc",
                                                       "credito_privado", "log_inflacao")), "passo3_terceira.tex", 1)
t4 <- tab_modelos(paste("divida_publica + regiao + log_populacao +", c("log_pib_pc", "governanca", "abertura",
                                                                      "credito_privado", "log_inflacao")), "passo4_quarta.tex", 1:2)
trv <- function(f0, f1, rot) {
  m0 <- ajusta(paste("metas ~", f0)); m1 <- ajusta(paste("metas ~", f1))
  dd <- deviance(m0) - deviance(m1); g <- df.residual(m0) - df.residual(m1)
  data.frame(Teste = rot, dD = dd, gl = g, p = pchisq(dd, g, lower.tail = FALSE))
}
tr_path <- rbind(
  trv("1", "divida_publica", "nulo $\\to$ + dívida"),
  trv("regiao", "divida_publica + regiao", "região $\\to$ + dívida"),
  trv("divida_publica + regiao", "divida_publica + regiao + log_populacao", "dív. + reg. $\\to$ + log pop."),
  trv("divida_publica + regiao + log_populacao", "divida_publica + regiao + log_populacao + log_pib_pc", "dív. + reg. + pop. $\\to$ + log PIB"),
  trv("regiao + log_populacao + log_pib_pc", "divida_publica + regiao + log_populacao + log_pib_pc", "dívida dado reg. + pop. + PIB"),
  trv("regiao + log_populacao + governanca", "divida_publica + regiao + log_populacao + governanca", "dívida dado reg. + pop. + gov."))
say("\n# TRV percurso"); for (i in seq_len(nrow(tr_path))) say(tr_path$Teste[i], " | ", fmt(tr_path$dD[i]), " | ", tr_path$gl[i], " | ", fmtp(tr_path$p[i]))
tab_tex(data.frame(Teste = tr_path$Teste, `$\\Delta D$` = br(tr_path$dD), gl = tr_path$gl, `valor-p` = fmtp(tr_path$p),
                   check.names = FALSE), "trv_percurso.tex", "lrrr", 5:6)

# ---- Forma funcional -----------------------------------------------------------
media_pib <- mean(dados$log_pib_pc)
dados$pib_c <- dados$log_pib_pc - media_pib
say("\nmedia log_pib_pc = ", fmt(media_pib, 3), " (US$ ", fmt(exp(media_pib), 0), ")")
say("cor(x, x^2) bruto = ", fmt(cor(dados$log_pib_pc, dados$log_pib_pc^2), 3), "; centralizado = ", fmt(cor(dados$pib_c, dados$pib_c^2), 3))
mA <- ajusta("metas ~ regiao + log_populacao + log_pib_pc")
mQ <- ajusta("metas ~ regiao + log_populacao + pib_c + I(pib_c^2)")
mS <- ajusta("metas ~ regiao + log_populacao + ns(log_pib_pc, df = 3)")
mBT <- ajusta("metas ~ regiao + log_populacao + log_pib_pc + I(log_pib_pc * log(log_pib_pc)) + I(log_populacao * log(log_populacao))")
mP2 <- ajusta("metas ~ regiao + log_populacao + I(log_populacao^2) + log_pib_pc")
bt <- summary(mBT)$coefficients
ff <- rbind(data.frame(Teste = "Quadrático em log PIB (vs. linear)", dD = deviance(mA) - deviance(mQ), gl = 1),
            data.frame(Teste = "Spline natural (3 gl) vs. linear", dD = deviance(mA) - deviance(mS), gl = 2),
            data.frame(Teste = "Quadrático em log pop. (vs. linear)", dD = deviance(mA) - deviance(mP2), gl = 1))
ff$p <- pchisq(ff$dD, ff$gl, lower.tail = FALSE)
say("\n# Forma funcional"); for (i in 1:3) say(ff$Teste[i], " | ", fmt(ff$dD[i]), " | ", fmtp(ff$p[i]))
say("Box-Tidwell PIB: z = ", fmt(bt[nrow(bt) - 1, 3]), ", p = ", fmtp(bt[nrow(bt) - 1, 4]))
say("Box-Tidwell pop: z = ", fmt(bt[nrow(bt), 3]), ", p = ", fmtp(bt[nrow(bt), 4]))
say("AIC linear ", fmt(AIC(mA)), " quad ", fmt(AIC(mQ)), " spline ", fmt(AIC(mS)), "; D spline ", fmt(deviance(mS)))
ff_t <- rbind(ff, data.frame(Teste = c("Box-Tidwell: log PIB", "Box-Tidwell: log população"), dD = NA, gl = 1,
                             p = bt[(nrow(bt) - 1):nrow(bt), 4]))
tab_tex(data.frame(Teste = ff_t$Teste, `$\\Delta D$` = ifelse(is.na(ff_t$dD), "---", br(ff_t$dD)), gl = ff_t$gl,
                   `valor-p` = fmtp(ff_t$p), check.names = FALSE), "forma_funcional.tex", "lrrr", 1)

# Resíduos parciais (ggplot)
rp_df <- do.call(rbind, lapply(c("log_pib_pc", "log_populacao"), function(v) {
  rp <- residuals(mA, "working") + coef(mA)[v] * dados[[v]]
  data.frame(var = unname(rotulos[v]), x = dados[[v]], rp = rp, reta = coef(mA)[v] * dados[[v]], grupo = dados$grupo)
}))
lim <- quantile(rp_df$rp, c(0.03, 0.97))
p_cr <- ggplot(rp_df, aes(x, rp)) +
  geom_point(aes(colour = grupo), size = 2, alpha = 0.75) +
  geom_line(aes(y = reta), colour = TINTA2, linewidth = 0.8) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, span = 0.8, colour = TINTA, linewidth = 1.4) +
  facet_wrap(~var, scales = "free_x") +
  coord_cartesian(ylim = lim) +
  scale_colour_manual(values = cores_grupo) +
  labs(x = NULL, y = "Componente + resíduo de trabalho",
       caption = "Linha fina: efeito linear do modelo. Linha grossa: suavização lowess dos resíduos parciais.")
salvar("fig11_residuos_parciais", p_cr, 9.5, 4.8)

# ---- Agrupamento das regiões ---------------------------------------------------
mapa_ag <- c("Europe & Central Asia" = "Europa_AmNorte", "North America" = "Europa_AmNorte",
             "Latin America & Caribbean" = "America_Latina", "East Asia & Pacific" = "Asia",
             "South Asia" = "Asia", "Middle East, North Africa, Afghanistan & Pakistan" = "OrMedio_Africa",
             "Sub-Saharan Africa" = "OrMedio_Africa")
dados$regiao_ag <- relevel(factor(mapa_ag[dados$regiao]), ref = "OrMedio_Africa")
dados$mena <- as.integer(grepl("Middle East", dados$regiao))
dados$reg3 <- factor(ifelse(dados$mena == 1, "MENA", ifelse(dados$regiao %in% c("Europe & Central Asia", "North America"),
                     "Europa_AmNorte", "Demais")), c("MENA", "Demais", "Europa_AmNorte"))
coef7 <- summary(mA)$coefficients[grep("^regiao", names(coef(mA))), ]
say("\n# Coeficientes das 7 regioes (ref. Leste Asiatico), modelo linear")
for (i in seq_len(nrow(coef7))) say(rownames(coef7)[i], " | ", fmt(coef7[i, 1]), " (", fmt(coef7[i, 2]), ")")
c7 <- data.frame(reg = c("Leste Asiático e Pacífico", nomes_reg[sub("^regiao", "", rownames(coef7))]),
                 b = c(0, coef7[, 1]), se = c(0, coef7[, 2]))
c7$reg <- factor(c7$reg, c7$reg[order(c7$b)])
c7$mena <- grepl("Oriente", c7$reg)
p_c7 <- ggplot(c7, aes(b, reg)) + geom_vline(xintercept = 0, colour = EIXO) +
  geom_errorbarh(aes(xmin = b - 1.96 * se, xmax = b + 1.96 * se), height = 0, colour = CINZA1, linewidth = 1.6) +
  geom_point(aes(fill = mena), shape = 21, size = 4.4, colour = "white", stroke = 1) +
  scale_fill_manual(values = c(`FALSE` = ADOTA, `TRUE` = NAO), guide = "none") +
  labs(x = "Coeficiente (logit) com IC 95% · referência: Leste Asiático", y = NULL) +
  theme(axis.text.y = element_text(colour = TINTA))
salvar("fig12_regioes_coef", p_c7, 7.4, 4.6)

base <- "log_populacao + log_pib_pc"
m7 <- mA; mAg <- ajusta(paste("metas ~ regiao_ag +", base)); m3 <- ajusta(paste("metas ~ reg3 +", base))
m2 <- ajusta(paste("metas ~ mena +", base)); m0r <- ajusta(paste("metas ~", base))
cmp <- function(ma, mb) { dd <- deviance(ma) - deviance(mb); g <- df.residual(ma) - df.residual(mb); c(dd, g, pchisq(dd, g, lower.tail = FALSE)) }
agr <- as.data.frame(rbind(
  c("7 regiões", length(coef(m7)), deviance(m7), AIC(m7), BIC(m7), NA, NA, NA),
  c("4 grupos (Europa+AmN / AmL / Ásia / OrM+África)", length(coef(mAg)), deviance(mAg), AIC(mAg), BIC(mAg), cmp(mAg, m7)),
  c("3 grupos: MENA / Europa+AmN / demais", length(coef(m3)), deviance(m3), AIC(m3), BIC(m3), cmp(m3, m7)),
  c("2 grupos: MENA / demais", length(coef(m2)), deviance(m2), AIC(m2), BIC(m2), cmp(m2, m7)),
  c("sem região", length(coef(m0r)), deviance(m0r), AIC(m0r), BIC(m0r), cmp(m0r, m7))), stringsAsFactors = FALSE)
num <- function(x) as.numeric(x)
say("\n# Agrupamento das regioes (vs 7 regioes)")
for (i in 1:5) say(agr[i, 1], " | p=", agr[i, 2], " | D=", fmt(num(agr[i, 3])), " | AIC=", fmt(num(agr[i, 4])), " | BIC=", fmt(num(agr[i, 5])),
                   " | dD=", fmt(num(agr[i, 6])), " gl=", agr[i, 7], " p=", ifelse(is.na(agr[i, 8]), "-", fmtp(num(agr[i, 8]))))
c32 <- cmp(m2, m3); say("2 grupos vs 3 grupos: dD = ", fmt(c32[1]), ", gl = 1, p = ", fmtp(c32[3]))
say("4 grupos vs 7 (modelo linear no PIB): p = ", fmtp(cmp(ajusta("metas ~ regiao_ag + log_populacao + log_pib_pc"), mA)[3]),
    "; dD = ", fmt(cmp(ajusta("metas ~ regiao_ag + log_populacao + log_pib_pc"), mA)[1]))
tab_tex(data.frame(Agrupamento = agr[, 1], p = agr[, 2], Deviance = br(num(agr[, 3])), AIC = br(num(agr[, 4])),
                   BIC = br(num(agr[, 5])), `$\\Delta D$ vs 7` = ifelse(is.na(agr[, 6]), "---", br(num(agr[, 6]))),
                   gl = ifelse(is.na(agr[, 7]), "---", agr[, 7]), `valor-p` = ifelse(is.na(agr[, 8]), "---", fmtp(num(agr[, 8]))),
                   check.names = FALSE), "agrupamento_regioes.tex", "lrrrrrrr", 4)

# =============================================================================
# 5. MODELO FINAL
# =============================================================================
mf <- m2; f_final <- formula(mf)
say("\n# MODELO FINAL: ", deparse(f_final))
extras <- c("divida_publica", "governanca", "abertura", "credito_privado", "log_inflacao",
            "I(regiao == 'Europe & Central Asia')", "mena:log_populacao", "mena:log_pib_pc", "log_populacao:log_pib_pc",
            "I(log_populacao^2)", "I(pib_c^2)")
rot_extras <- c("+ dívida pública", "+ governança", "+ abertura", "+ crédito privado", "+ log inflação",
                "+ dummy Europa e Ásia Central", "MENA $\\times$ log pop.", "MENA $\\times$ PIB", "log pop. $\\times$ PIB",
                "+ (log pop.)$^2$", "+ (log PIB centralizado)$^2$")
ext <- do.call(rbind, lapply(seq_along(extras), function(i) {
  mm <- update(mf, as.formula(paste(". ~ . +", extras[i]))); dd <- deviance(mf) - deviance(mm)
  data.frame(Termo = rot_extras[i], dD = dd, AIC = AIC(mm), p = pchisq(dd, 1, lower.tail = FALSE)) }))
say("\n# Termos adicionais sobre o modelo final (AIC final = ", fmt(AIC(mf)), ")")
for (i in seq_len(nrow(ext))) say(ext$Termo[i], " | dD=", fmt(ext$dD[i]), " | AIC=", fmt(ext$AIC[i]), " | p=", fmtp(ext$p[i]))
tab_tex(data.frame(`Termo acrescentado` = ext$Termo, `$\\Delta D$` = br(ext$dD), AIC = br(ext$AIC), `valor-p` = fmtp(ext$p),
                   check.names = FALSE), "termos_adicionais.tex", "lrrr")

links <- c(logit = "logit", probit = "probit", cloglog = "complemento log-log", cauchit = "Cauchy")
lk <- do.call(rbind, lapply(names(links), function(l) { mm <- glm(f_final, binomial(l), dados)
  data.frame(Ligacao = links[l], Deviance = deviance(mm), AIC = AIC(mm)) }))
say("\n# Ligacoes"); for (i in 1:4) say(lk$Ligacao[i], " | D=", fmt(lk$Deviance[i]), " | AIC=", fmt(lk$AIC[i]))
lkA <- do.call(rbind, lapply(c("logit", "probit", "cloglog"), function(l) { mm <- glm(formula(mA), binomial(l), dados)
  data.frame(l = l, D = deviance(mm), AIC = AIC(mm)) }))
for (i in 1:3) say("Ligacao no modelo regiao+pop+pib (linear): ", lkA$l[i], " D=", fmt(lkA$D[i]), " AIC=", fmt(lkA$AIC[i]))
eta_hat <- predict(mf, type = "link")
mlink <- glm(metas ~ eta_hat + I(eta_hat^2), binomial, dados)
say("Pregibon link test: coef eta^2 = ", fmt(coef(mlink)[3], 3), ", p = ", fmtp(summary(mlink)$coefficients[3, 4]))
tab_tex(data.frame(`Ligação` = lk$Ligacao, Deviance = br(lk$Deviance), AIC = br(lk$AIC), check.names = FALSE), "ligacoes.tex", "lrr", 1)

# ---- IRLS passo a passo (mostra a estimação) -----------------------------------
X <- model.matrix(mf); yv <- dados$metas
beta <- setNames(rep(0, ncol(X)), colnames(X)); hist_irls <- list()
for (it in 0:8) {
  et <- drop(X %*% beta); mu_i <- plogis(et)
  dev_i <- -2 * sum(yv * log(mu_i) + (1 - yv) * log(1 - mu_i))
  hist_irls[[it + 1]] <- data.frame(it = it, dev = dev_i, t(beta))
  w <- mu_i * (1 - mu_i); z <- et + (yv - mu_i) / w
  beta <- drop(solve(crossprod(X, w * X), crossprod(X, w * z)))
}
hi <- do.call(rbind, hist_irls)
say("\n# IRLS"); for (i in seq_len(nrow(hi))) say("iter ", hi$it[i], " | D = ", fmt(hi$dev[i], 4))
say("max |beta IRLS - glm| = ", format(max(abs(beta - coef(mf))), digits = 3))
p_irls <- ggplot(hi, aes(it, dev)) +
  geom_hline(yintercept = deviance(mf), colour = EIXO) +
  geom_line(colour = ADOTA, linewidth = 1.1) + geom_point(colour = ADOTA, size = 3) +
  geom_text(data = hi[hi$it <= 4, ], aes(label = br(dev)), vjust = -0.9, hjust = -0.15, size = 3.6, colour = TINTA2) +
  scale_x_continuous(breaks = 0:8) + scale_y_continuous(limits = c(95, 145)) +
  labs(x = "Iteração do escore de Fisher (IRLS)", y = "Deviance")
salvar("fig13_irls", p_irls, 6.4, 4.4)

# ---- Coeficientes ----------------------------------------------------------------
s <- summary(mf)$coefficients
ci_perf <- suppressMessages(confint(mf)); ci_wald <- confint.default(mf)
d1 <- drop1(mf, test = "Chisq")
nomes_coef <- c("(Intercept)" = "Intercepto", mena = "MENA (Or. Médio e N. África)", log_populacao = "log população",
                log_pib_pc = "log PIB pc")
trv_termo <- c(NA, d1$`Pr(>Chi)`[-1])
coefs <- data.frame(Termo = nomes_coef[rownames(s)], Est = br(s[, 1], 3), EP = br(s[, 2], 3), z = br(s[, 3]),
                    pW = fmtp(s[, 4]), pTRV = ifelse(is.na(trv_termo), "---", fmtp(trv_termo)), OR = br(exp(s[, 1]), 3),
                    IC = paste0("[", br(exp(ci_perf[, 1]), 3), "; ", br(exp(ci_perf[, 2]), 3), "]"), check.names = FALSE)
names(coefs) <- c("Termo", "$\\hat\\beta$", "EP", "$z$", "$p$ (Wald)", "$p$ (TRV)", "RC = $e^{\\hat\\beta}$", "IC 95\\% (perfil)")
tab_tex(coefs, "coeficientes_final.tex", "lrrrrrrr")
say("\n# Coeficientes finais")
for (i in seq_len(nrow(s))) say(rownames(s)[i], " | b=", fmt(s[i, 1], 4), " | ep=", fmt(s[i, 2], 4), " | z=", fmt(s[i, 3]), " | pW=", fmtp(s[i, 4]),
                                " | pTRV=", ifelse(is.na(trv_termo[i]), "-", fmtp(trv_termo[i])), " | OR=", fmt(exp(s[i, 1]), 3),
                                " [", fmt(exp(ci_perf[i, 1]), 3), "; ", fmt(exp(ci_perf[i, 2]), 3), "]")
b <- coef(mf)
say("RC dobrar pop: ", fmt(2^b["log_populacao"], 3), "; RC dobrar PIB: ", fmt(2^b["log_pib_pc"], 3),
    "; RC +10% PIB: ", fmt(1.1^b["log_pib_pc"], 3), "; RC +10% pop: ", fmt(1.1^b["log_populacao"], 3))
# curvatura da renda: quanto depende dos países mais ricos?
curv <- function(sub, rot) { dd <- dados[sub, ]; a <- glm(f_final, binomial, dd); q <- update(a, . ~ . + I(pib_c^2))
  x <- deviance(a) - deviance(q); say("Curvatura (", rot, "): n = ", nrow(dd), ", dD = ", fmt(x), ", p = ", fmtp(pchisq(x, 1, lower.tail = FALSE))) }
say("\n# Curvatura da renda sobre o modelo final")
ricos <- dados$pais[order(-dados$log_pib_pc)][1:5]; say("5 mais ricos: ", paste(ricos, collapse = ", "))
curv(rep(TRUE, n), "todos"); curv(dados$adotou_ate_1997 == 0, "sem pioneiros")
curv(!(dados$pais %in% ricos), "sem os 5 mais ricos"); curv(rank(-dados$log_pib_pc) > 10, "sem os 10 mais ricos")
# dívida: robustez do TRV
say("\n# Divida sobre o modelo final")
mdv <- update(mf, . ~ . + divida_publica); say("Wald p = ", fmtp(summary(mdv)$coefficients["divida_publica", 4]), "; coef = ", fmt(coef(mdv)["divida_publica"], 4))
ext3 <- dados$pais[order(-dados$divida_publica)][1:3]; say("3 maiores dividas: ", paste(ext3, " (", round(sort(-dados$divida_publica)[1:3] * -1), "%)", sep = "", collapse = ", "))
sub3 <- !(dados$pais %in% ext3); a3 <- glm(f_final, binomial, dados[sub3, ]); b3 <- update(a3, . ~ . + divida_publica)
say("TRV divida sem os 3: dD = ", fmt(deviance(a3) - deviance(b3)), ", p = ", fmtp(pchisq(deviance(a3) - deviance(b3), 1, lower.tail = FALSE)))
bl <- update(mf, . ~ . + log(divida_publica)); say("TRV log(divida): dD = ", fmt(deviance(mf) - deviance(bl)), ", p = ", fmtp(pchisq(deviance(mf) - deviance(bl), 1, lower.tail = FALSE)))
say("BIC final = ", fmt(BIC(mf)), "; BIC + divida = ", fmt(BIC(mdv)), "; AIC + divida = ", fmt(AIC(mdv)))
v <- vif(mf); say("\n# GVIF final"); for (i in seq_along(v)) say(names(v)[i], " = ", fmt(v[i], 3))
G <- deviance(m_nulo) - deviance(mf); gG <- df.residual(m_nulo) - df.residual(mf)
say("TRV global: G = ", fmt(G), ", gl = ", gG, ", p = ", format(pchisq(G, gG, lower.tail = FALSE), digits = 3))

# ---- Gráfico do percurso de seleção --------------------------------------------
caminho <- data.frame(
  passo = c("Nulo", "+ dívida", "+ região", "+ log pop.", "+ log PIB", "\u2212 dívida", "7 \u2192 2 regiões"))
mods_cam <- list(m_nulo, ajusta("metas ~ divida_publica"), ajusta("metas ~ divida_publica + regiao"),
                 ajusta("metas ~ divida_publica + regiao + log_populacao"),
                 ajusta("metas ~ divida_publica + regiao + log_populacao + log_pib_pc"), mA, mf)
caminho$p <- sapply(mods_cam, function(m) length(coef(m)))
caminho$D <- sapply(mods_cam, deviance); caminho$AIC <- sapply(mods_cam, AIC); caminho$BIC <- sapply(mods_cam, BIC)
caminho$passo <- factor(caminho$passo, caminho$passo)
cl <- rbind(data.frame(passo = caminho$passo, crit = "Deviance", v = caminho$D),
            data.frame(passo = caminho$passo, crit = "AIC", v = caminho$AIC),
            data.frame(passo = caminho$passo, crit = "BIC", v = caminho$BIC))
cl$crit <- factor(cl$crit, c("Deviance", "AIC", "BIC"))
p_cam <- ggplot(cl, aes(passo, v, colour = crit, group = crit)) +
  geom_line(linewidth = 1.2) + geom_point(size = 3.2) +
  geom_text(data = cl[cl$passo == levels(cl$passo)[nlevels(cl$passo)], ], aes(label = br(v, 1)), hjust = -0.35, size = 3.8, show.legend = FALSE, colour = TINTA) +
  geom_text(data = data.frame(passo = caminho$passo, v = 150, lab = paste0(caminho$p, " parâm.")), aes(passo, v, label = lab),
            inherit.aes = FALSE, size = 3.3, colour = TINTA2) +
  scale_colour_manual(values = c(ADOTA, NAO, TERC)) +
  scale_x_discrete(expand = expansion(add = c(0.4, 0.8))) +
  scale_y_continuous(limits = c(88, 151)) +
  labs(x = NULL, y = NULL) + theme(axis.text.x = element_text(colour = TINTA, size = 11.5))
salvar("fig14_percurso", p_cam, 11.5, 5)
say("\n# Caminho"); for (i in seq_len(nrow(caminho))) say(caminho$passo[i], " | p=", caminho$p[i], " | D=", fmt(caminho$D[i]), " | AIC=", fmt(caminho$AIC[i]), " | BIC=", fmt(caminho$BIC[i]))

# ---- Razões de chances -------------------------------------------------------------
orr <- data.frame(termo = c("Oriente Médio e N. África (MENA)", "log população (+1)", "log PIB per capita (+1)"),
                  OR = exp(b[-1]), lo = exp(ci_perf[-1, 1]), hi = exp(ci_perf[-1, 2]))
orr$termo <- factor(orr$termo, rev(orr$termo)); orr$pos <- orr$OR > 1
p_or <- ggplot(orr, aes(OR, termo)) + geom_vline(xintercept = 1, colour = EIXO, linewidth = 0.7) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, colour = CINZA1, linewidth = 1.8) +
  geom_point(aes(fill = pos), shape = 21, size = 5, colour = "white", stroke = 1.2) +
  geom_text(aes(label = paste0("RC = ", br(OR, 3))), vjust = -1.3, size = 3.8, colour = TINTA) +
  scale_fill_manual(values = c(`FALSE` = NAO, `TRUE` = ADOTA), guide = "none") +
  scale_x_log10(breaks = c(0.003, 0.01, 0.03, 0.1, 0.3, 1, 3), labels = function(x) sub("\\.", ",", x)) +
  labs(x = "Razão de chances (escala log) com IC 95% de perfil", y = NULL) +
  theme(axis.text.y = element_text(colour = TINTA, size = 12))
salvar("fig15_razoes_chances", p_or, 8.8, 3.6)

# ---- Probabilidades previstas ---------------------------------------------------------
grade <- expand.grid(log_pib_pc = seq(min(dados$log_pib_pc), max(dados$log_pib_pc), length = 200), mena = 0:1,
                     log_populacao = median(dados$log_populacao))
grade$pib_c <- grade$log_pib_pc - media_pib
pr <- predict(mf, grade, type = "link", se.fit = TRUE)
grade$p <- plogis(pr$fit); grade$lo <- plogis(pr$fit - 1.96 * pr$se.fit); grade$hi <- plogis(pr$fit + 1.96 * pr$se.fit)
grade$grupo <- factor(grade$mena, 0:1, c("Demais regiões", "Oriente Médio e N. África"))
p_ef1 <- ggplot(grade, aes(exp(log_pib_pc), p, colour = grupo, fill = grupo)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.16, colour = NA) + geom_line(linewidth = 1.4) +
  scale_x_log10(labels = scales::dollar_format(accuracy = 1, big.mark = ".", decimal.mark = ","), breaks = c(300, 1000, 3000, 10000, 30000)) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_colour_manual(values = c(ADOTA, NAO)) + scale_fill_manual(values = c(ADOTA, NAO)) +
  labs(x = "PIB per capita 1990–97 (escala log)", y = "P(adotar metas)", title = "Renda: quanto mais rico, mais adota",
       subtitle = "População na mediana; faixa = IC 95%")
grade2 <- expand.grid(log_populacao = seq(min(dados$log_populacao), max(dados$log_populacao), length = 200), mena = 0:1, log_pib_pc = media_pib)
pr2 <- predict(mf, grade2, type = "link", se.fit = TRUE)
grade2$p <- plogis(pr2$fit); grade2$lo <- plogis(pr2$fit - 1.96 * pr2$se.fit); grade2$hi <- plogis(pr2$fit + 1.96 * pr2$se.fit)
grade2$grupo <- factor(grade2$mena, 0:1, c("Demais regiões", "Oriente Médio e N. África"))
p_ef2 <- ggplot(grade2, aes(exp(log_populacao) / 1e6, p, colour = grupo, fill = grupo)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.16, colour = NA) + geom_line(linewidth = 1.4) +
  scale_x_log10(breaks = c(0.1, 1, 10, 100, 1000), labels = c("0,1", "1", "10", "100", "1.000")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_colour_manual(values = c(ADOTA, NAO)) + scale_fill_manual(values = c(ADOTA, NAO)) +
  labs(x = "População (milhões, escala log)", y = NULL, title = "Tamanho: quanto maior, mais adota",
       subtitle = "PIB per capita na média (US$ 3,5 mil)")
salvar("fig16_efeitos", (p_ef1 + p_ef2) + plot_layout(guides = "collect") & theme(legend.position = "top"), 12.5, 5.2)

# =============================================================================
# 6. QUALIDADE DO AJUSTE
# =============================================================================
y <- dados$metas; mu <- fitted(mf); p_par <- length(coef(mf))
ll <- as.numeric(logLik(mf)); ll0 <- as.numeric(logLik(m_nulo))
r2_mcf <- 1 - ll / ll0; r2_cs <- 1 - exp(2 * (ll0 - ll) / n); r2_nag <- r2_cs / (1 - exp(2 * ll0 / n))
brier <- mean((y - mu)^2); X2 <- sum(residuals(mf, "pearson")^2)
hl <- function(y, p, g = 10) {
  grp <- cut(p, unique(quantile(p, 0:g / g)), include.lowest = TRUE)
  o1 <- tapply(y, grp, sum); e1 <- tapply(p, grp, sum); m <- tapply(y, grp, length)
  st <- sum((o1 - e1)^2 / (e1 * (1 - e1 / m)))
  list(stat = st, gl = nlevels(grp) - 2, p = pchisq(st, nlevels(grp) - 2, lower.tail = FALSE),
       tab = data.frame(grupo = seq_along(o1), m = as.vector(m), obs = as.vector(o1), esp = as.vector(e1)))
}
H <- hl(y, mu)
roc_f <- roc(y, mu, quiet = TRUE, ci = TRUE)
youden <- coords(roc_f, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"))
conf <- function(corte) { pr <- as.integer(mu >= corte)
  c(VN = sum(pr == 0 & y == 0), FP = sum(pr == 1 & y == 0), FN = sum(pr == 0 & y == 1), VP = sum(pr == 1 & y == 1)) }
c05 <- conf(0.5)
p_loo <- sapply(seq_len(n), function(i) predict(glm(f_final, binomial, dados[-i, ]), dados[i, ], type = "response"))
roc_l <- roc(y, p_loo, quiet = TRUE)
auc_loo <- as.numeric(auc(roc_l)); brier_loo <- mean((y - p_loo)^2); acc_loo <- mean((p_loo >= 0.5) == y)
say("\n# Qualidade do ajuste")
say("D = ", fmt(deviance(mf)), " gl = ", df.residual(mf), "; X2 Pearson = ", fmt(X2), "; X2/gl = ", fmt(X2 / df.residual(mf), 3))
say("logLik = ", fmt(ll, 3), "; logLik nulo = ", fmt(ll0, 3), "; AIC = ", fmt(AIC(mf)), "; BIC = ", fmt(BIC(mf)))
say("McFadden = ", fmt(r2_mcf, 3), "; Cox-Snell = ", fmt(r2_cs, 3), "; Nagelkerke = ", fmt(r2_nag, 3))
say("Brier = ", fmt(brier, 3), " (nulo: ", fmt(mean((y - mean(y))^2), 3), ")")
say("HL = ", fmt(H$stat), ", gl = ", H$gl, ", p = ", fmtp(H$p))
say("AUC = ", fmt(roc_f$auc, 3), " IC95 [", fmt(roc_f$ci[1], 3), "; ", fmt(roc_f$ci[3], 3), "]")
say("Youden: corte = ", fmt(youden$threshold[1], 3), ", sens = ", fmt(youden$sensitivity[1], 3), ", esp = ", fmt(youden$specificity[1], 3))
say("Corte 0,5: ", paste(names(c05), c05, collapse = " "), "; acuracia = ", fmt((c05["VN"] + c05["VP"]) / n, 3),
    "; sens = ", fmt(c05["VP"] / n1, 3), "; esp = ", fmt(c05["VN"] / n0, 3))
say("LOO: AUC = ", fmt(auc_loo, 3), "; Brier = ", fmt(brier_loo, 3), "; acuracia(0,5) = ", fmt(acc_loo, 3))
say("\n# Tabela HL"); for (i in seq_len(nrow(H$tab))) say(paste(H$tab[i, 1], H$tab[i, 2], H$tab[i, 3], fmt(H$tab[i, 4]), sep = " | "))
tab_tex(data.frame(Grupo = H$tab$grupo, `Países` = H$tab$m, `Observados` = H$tab$obs, Esperados = br(H$tab$esp),
                   `Não adot. obs.` = H$tab$m - H$tab$obs, `Não adot. esp.` = br(H$tab$m - H$tab$esp), check.names = FALSE),
        "hosmer_lemeshow.tex", "rrrrrr")

rocd <- rbind(data.frame(fpr = 1 - roc_f$specificities, tpr = roc_f$sensitivities, t = "Ajuste na amostra"),
              data.frame(fpr = 1 - roc_l$specificities, tpr = roc_l$sensitivities, t = "Validação leave-one-out"))
rocd <- rocd[order(rocd$t, rocd$fpr, rocd$tpr), ]
p_roc <- ggplot(rocd, aes(fpr, tpr, colour = t)) + geom_abline(colour = EIXO) +
  geom_step(linewidth = 1.2, direction = "vh") +
  annotate("text", x = 0.97, y = 0.08, hjust = 1, size = 4, colour = TINTA,
           label = paste0("AUC = ", br(roc_f$auc, 2), "  ·  LOO = ", br(auc_loo, 2))) +
  scale_colour_manual(values = c(ADOTA, NAO)) + coord_equal() +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  labs(x = "1 \u2212 especificidade", y = "Sensibilidade", title = "Discriminação: curva ROC")
cal <- H$tab; cal$pm <- cal$esp / cal$m; cal$po <- cal$obs / cal$m
cal$se <- sqrt(cal$pm * (1 - cal$pm) / cal$m)
p_cal <- ggplot(cal, aes(pm, po)) + geom_abline(colour = EIXO) +
  geom_errorbar(aes(ymin = pmax(0, pm - 1.96 * se), ymax = pmin(1, pm + 1.96 * se)), width = 0, colour = CINZA1, linewidth = 1.4) +
  geom_point(colour = ADOTA, size = 3.6) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  labs(x = "Probabilidade média prevista (decil)", y = "Proporção observada", title = "Calibração por decis",
       subtitle = paste0("Hosmer–Lemeshow: ", br(H$stat), " com ", H$gl, " gl, p = ", fmtp(H$p), ""))
salvar("fig17_roc_calibracao", p_roc + p_cal, 10, 5)

# Separação das probabilidades previstas
cls <- data.frame(mu = mu, grupo = dados$grupo, nome = dados$nome_pt)
cls$erro <- (cls$mu >= 0.5) != (y == 1)
p_cls <- ggplot(cls, aes(mu, grupo, colour = grupo)) +
  annotate("rect", xmin = 0.5, xmax = 1, ymin = -Inf, ymax = Inf, fill = "#f1f4f8") +
  geom_vline(xintercept = 0.5, colour = TINTA2) +
  geom_point(position = position_jitter(height = 0.18, seed = 4), size = 3, alpha = 0.85) +
  geom_text_repel(data = cls[cls$erro & (cls$mu < 0.15 | cls$mu > 0.8), ], aes(label = nome),
                  position = position_jitter(height = 0.18, seed = 4), size = 3.5, colour = TINTA, family = FONTE, seed = 5,
                  min.segment.length = 0, segment.colour = EIXO, box.padding = 0.5) +
  annotate("text", x = 0.25, y = 2.55, label = "previsto: não adota", colour = TINTA2, size = 3.8) +
  annotate("text", x = 0.75, y = 2.55, label = "previsto: adota", colour = TINTA2, size = 3.8) +
  scale_colour_manual(values = cores_grupo) + scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = "Probabilidade prevista de adotar", y = NULL) +
  theme(legend.position = "none", axis.text.y = element_text(colour = TINTA, size = 12))
salvar("fig18_classificacao", p_cls, 11.5, 4.2)

# =============================================================================
# 7. RESÍDUOS
# =============================================================================
h <- hatvalues(mf); rD <- residuals(mf, "deviance"); rDs <- rstandard(mf, type = "deviance")
u <- runif(n, pbinom(y - 1, 1, mu), pbinom(y, 1, mu)); rQ <- qnorm(u)
sw <- shapiro.test(rQ)
say("\n# Residuos"); say("Shapiro-Wilk residuo quantilico: W = ", fmt(sw$statistic, 4), ", p = ", fmtp(sw$p.value))
say("|rD padronizado| > 2: ", paste(dados$pais[abs(rDs) > 2], collapse = ", "), "; max ", fmt(max(abs(rDs))))

envelope <- function(modelo, B = 500) {
  X <- model.matrix(modelo); mu <- fitted(modelo)
  obs <- sort(abs(rstandard(modelo, type = "deviance")))
  sim <- replicate(B, {
    ys <- rbinom(length(mu), 1, mu); ms <- suppressWarnings(glm.fit(X, ys, family = binomial()))
    w <- ms$weights; Xw <- X * sqrt(w); hs <- rowSums((Xw %*% solve(crossprod(Xw))) * Xw)
    rd <- sign(ys - ms$fitted.values) * sqrt(binomial()$dev.resids(ys, ms$fitted.values, 1))
    sort(abs(rd / sqrt(1 - hs))) })
  i <- seq_along(obs); q <- qnorm((i + length(obs) - 1 / 8) / (2 * length(obs) + 1 / 2))
  data.frame(q = q, obs = obs, lo = apply(sim, 1, quantile, 0.025), med = apply(sim, 1, median), hi = apply(sim, 1, quantile, 0.975),
             mn = apply(sim, 1, min), mx = apply(sim, 1, max))
}
env <- envelope(mf, 500)
fora <- sum(env$obs < env$mn | env$obs > env$mx); fora95 <- sum(env$obs < env$lo | env$obs > env$hi)
say("Envelope: pontos fora (min-max) = ", fora, "; fora da banda 95% = ", fora95, " de ", n)
p_env <- ggplot(env, aes(q)) +
  geom_ribbon(aes(ymin = mn, ymax = mx), fill = "#e7edf4") +
  geom_line(aes(y = med), colour = TINTA2, linewidth = 0.6) +
  geom_point(aes(y = obs), colour = ADOTA, size = 2.2) +
  labs(x = "Quantis teóricos meio-normais", y = "|resíduo deviance padronizado|", title = "Envelope simulado (500 réplicas)",
       subtitle = paste0(fora, " de ", n, " pontos fora das bandas"))
qq <- data.frame(t = qnorm(ppoints(n)), r = sort(rQ))
p_qq <- ggplot(qq, aes(t, r)) + geom_abline(colour = EIXO, linewidth = 0.7) + geom_point(colour = ADOTA, size = 2.2) +
  labs(x = "Quantis da N(0, 1)", y = "Resíduo quantílico", title = "Q-Q normal dos resíduos quantílicos",
       subtitle = paste0("Shapiro–Wilk: W = ", br(sw$statistic, 3), ", p = ", fmtp(sw$p.value)))
salvar("fig19_envelope_qq", p_env + p_qq, 12.5, 5.2)

rd <- data.frame(mu = mu, eta = predict(mf), rDs = rDs, rQ = rQ, pais = dados$nome_pt, grupo = dados$grupo)
lab <- abs(rDs) > 2
p_r1 <- ggplot(rd, aes(mu, rDs, colour = grupo)) + geom_hline(yintercept = c(-2, 2), colour = EIXO) + geom_hline(yintercept = 0, colour = TINTA2, linewidth = 0.4) +
  geom_point(size = 2.3, alpha = 0.9) +
  geom_text_repel(data = rd[lab, ], aes(label = pais), size = 3.5, colour = TINTA, family = FONTE, seed = 6, min.segment.length = 0, segment.colour = EIXO) +
  scale_colour_manual(values = cores_grupo) + scale_x_continuous(labels = scales::percent) +
  labs(x = "Valor ajustado \u03bc\u0302", y = "Resíduo deviance padronizado", title = "Resíduos deviance × ajustados",
       subtitle = "As duas faixas vêm da resposta binária (y = 0 e y = 1)")
p_r2 <- ggplot(rd, aes(mu, rQ)) + geom_hline(yintercept = 0, colour = TINTA2, linewidth = 0.4) + geom_hline(yintercept = c(-2, 2), colour = EIXO) +
  geom_point(colour = ADOTA, size = 2.3, alpha = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, se = TRUE, colour = TINTA, fill = CINZA2, linewidth = 1.1) +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "Valor ajustado \u03bc\u0302", y = "Resíduo quantílico", title = "Resíduos quantílicos × ajustados",
       subtitle = "Suavização cai nos ajustados altos: países ricos sem metas")
nb <- 10
bins <- cut(mu, unique(quantile(mu, 0:nb / nb)), include.lowest = TRUE)
bdf <- data.frame(pm = as.vector(tapply(mu, bins, mean)), r = as.vector(tapply(y - mu, bins, mean)),
                  se = as.vector(2 * sqrt(tapply(mu * (1 - mu), bins, mean) / tapply(mu, bins, length))))
p_r3 <- ggplot(bdf, aes(pm, r)) + geom_ribbon(aes(ymin = -se, ymax = se), fill = "#f1f4f8") +
  geom_hline(yintercept = 0, colour = TINTA2, linewidth = 0.4) + geom_point(colour = ADOTA, size = 3.2) +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "Probabilidade prevista média (decil)", y = "Resíduo médio y \u2212 \u03bc\u0302", title = "Resíduos agrupados por decil",
       subtitle = "Faixa: ± 2 erros-padrão")
salvar("fig20_residuos_ajustados", (p_r1 + p_r2 + p_r3) + plot_layout(guides = "collect") & theme(legend.position = "top"), 14, 5.2)
say("Residuos agrupados fora de +-2EP: ", sum(abs(bdf$r) > bdf$se), " de ", nrow(bdf))

rc <- do.call(rbind, lapply(preditores, function(v) data.frame(var = unname(rotulos[v]), x = dados[[v]], r = rQ)))
rc$var <- factor(rc$var, rotulos[preditores])
p_rc <- ggplot(rc, aes(x, r)) + geom_hline(yintercept = 0, colour = TINTA2, linewidth = 0.4) +
  geom_point(colour = ADOTA, size = 1.6, alpha = 0.7) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = TINTA, linewidth = 1.1) +
  facet_wrap(~var, scales = "free_x", ncol = 4) + labs(x = NULL, y = "Resíduo quantílico") +
  theme(panel.spacing.x = unit(1.2, "lines"))
salvar("fig21_residuos_covariaveis", p_rc, 13, 6)

# =============================================================================
# 8. INFLUÊNCIA
# =============================================================================
ck <- cooks.distance(mf); dfb <- dfbetas(mf)
corte_h <- 2 * p_par / n; corte_ck <- 4 / n; corte_dfb <- 2 / sqrt(n)
inf <- data.frame(i = seq_len(n), pais = dados$nome_pt, h = h, ck = ck, rDs = rDs, grupo = dados$grupo)
say("\n# Influencia")
say("corte h = 2p/n = ", fmt(corte_h, 3), ": ", paste(dados$pais[h > corte_h], collapse = ", "))
say("corte Cook = 4/n = ", fmt(corte_ck, 3), ": ", paste(dados$pais[ck > corte_ck], collapse = ", "))
top <- order(-ck)[1:6]
for (j in top) say(dados$pais[j], " | metas=", y[j], " | mu=", fmt(mu[j], 3), " | h=", fmt(h[j], 3), " | Cook=", fmt(ck[j], 3), " | rDs=", fmt(rDs[j]))
for (k in colnames(dfb)) say("DFBETAS ", k, ": max |.| = ", fmt(max(abs(dfb[, k])), 3), " (", dados$pais[which.max(abs(dfb[, k]))], ")")
say("Mediana F(p, n-p) = ", fmt(qf(0.5, p_par, n - p_par), 3))
tab_tex(data.frame(`País` = dados$nome_pt[top], Adota = ifelse(y[top] == 1, "sim", "não"), `$\\hat\\mu$` = br(mu[top], 3),
                   `$h_{ii}$` = br(h[top], 3), Cook = br(ck[top], 3), `$r_{D,i}^*$` = br(rDs[top]), check.names = FALSE),
        "influentes.tex", "lrrrrr")
p_i1 <- ggplot(inf, aes(h, rDs)) +
  geom_hline(yintercept = c(-2, 2), colour = EIXO) + geom_vline(xintercept = corte_h, colour = VERM, linewidth = 0.5) +
  geom_point(aes(size = ck, fill = grupo), shape = 21, colour = "white", stroke = 0.8, alpha = 0.9) +
  geom_text_repel(data = inf[inf$ck > corte_ck | inf$h > corte_h, ], aes(label = pais), size = 3.4, colour = TINTA,
                  family = FONTE, seed = 7, min.segment.length = 0, segment.colour = EIXO, box.padding = 0.45) +
  annotate("text", x = corte_h + 0.003, y = -2.6, label = "2p/n", hjust = 0, colour = TINTA2, size = 3.5) +
  scale_size_continuous(range = c(1.8, 11), name = "Distância de Cook") +
  guides(size = guide_legend(override.aes = list(fill = CINZA1, colour = TINTA2))) + scale_fill_manual(values = cores_grupo, guide = "none") +
  scale_y_continuous(limits = c(-2.8, 2.9)) +
  labs(x = expression("Alavancagem " * h[ii]), y = "Resíduo deviance padronizado", title = "Resíduo × alavancagem",
       subtitle = "Área do círculo proporcional à distância de Cook") +
  theme(legend.position = "right", legend.title = element_text(colour = TINTA2, size = 11))
ckd <- inf[order(-inf$ck), ][1:12, ]; ckd$pais <- factor(ckd$pais, rev(ckd$pais))
p_i2 <- ggplot(ckd, aes(ck, pais)) + geom_vline(xintercept = corte_ck, colour = VERM, linewidth = 0.5) +
  geom_segment(aes(x = 0, xend = ck, yend = pais), colour = CINZA1, linewidth = 1.2) +
  geom_point(aes(colour = grupo), size = 3.4) + scale_colour_manual(values = cores_grupo, guide = "none") +
  annotate("text", x = corte_ck + 0.004, y = 1, label = "4/n", hjust = 0, colour = TINTA2, size = 3.5) +
  labs(x = "Distância de Cook", y = NULL, title = "Os 12 maiores Cook", subtitle = "Todos muito abaixo de 1 · cor: azul = adota, marrom = não adota") +
  theme(axis.text.y = element_text(colour = TINTA))
salvar("fig22_influencia", p_i1 + p_i2 + plot_layout(widths = c(1.6, 1)), 13, 5.6)

dfl <- do.call(rbind, lapply(colnames(dfb)[-1], function(k) data.frame(termo = k, i = seq_len(n), v = dfb[, k], pais = dados$nome_pt)))
dfl$termo <- factor(dfl$termo, colnames(dfb)[-1], c("MENA", "log população", "log PIB"))
p_dfb <- ggplot(dfl, aes(i, v)) + geom_hline(yintercept = c(-corte_dfb, corte_dfb), colour = VERM, linewidth = 0.4) +
  geom_hline(yintercept = 0, colour = EIXO) +
  geom_segment(aes(xend = i, yend = 0), colour = CINZA1, linewidth = 0.5) + geom_point(colour = ADOTA, size = 1.3) +
  geom_text_repel(data = dfl[abs(dfl$v) > 0.42, ], aes(label = pais), size = 3.3, colour = TINTA, family = FONTE, seed = 8, min.segment.length = 0) +
  facet_wrap(~termo, nrow = 1) + labs(x = "País (ordem alfabética)", y = "DFBETAS", caption = "Linhas vermelhas: ± 2/\u221an.")
salvar("fig23_dfbetas", p_dfb, 13, 4.4)

# =============================================================================
# 9. SENSIBILIDADE
# =============================================================================
ajusta_sub <- function(sub) glm(f_final, binomial, dados[sub, ])
sens <- list("Modelo final" = mf, "Sem pioneiros (até 1997)" = ajusta_sub(dados$adotou_ate_1997 == 0),
             "Sem os 3 de maior Cook" = ajusta_sub(-order(-ck)[1:3]), "Sem Israel" = ajusta_sub(dados$pais != "Israel"),
             "Probit (coef. × 1,6)" = glm(f_final, binomial("probit"), dados), "3 grupos de região" = m3)
mfirth <- logistf(f_final, data = dados)
tsens <- do.call(rbind, lapply(names(sens), function(k) { m <- sens[[k]]; cf <- coef(m); se <- sqrt(diag(vcov(m)))
  if (grepl("Probit", k)) { cf <- cf * 1.6; se <- se * 1.6 }
  data.frame(Ajuste = k, n = length(m$y), MENA = if ("mena" %in% names(cf)) cf["mena"] else NA, pop = cf["log_populacao"],
             pib = cf["log_pib_pc"], se_pop = se["log_populacao"], se_pib = se["log_pib_pc"]) }))
sef <- sqrt(diag(vcov(mfirth))); names(sef) <- names(coef(mfirth))
tsens <- rbind(tsens, data.frame(Ajuste = "Firth (verossimilhança penalizada)", n = n, MENA = coef(mfirth)["mena"], pop = coef(mfirth)["log_populacao"],
                                 pib = coef(mfirth)["log_pib_pc"], se_pop = sef["log_populacao"], se_pib = sef["log_pib_pc"]))
say("\n# Sensibilidade")
for (i in seq_len(nrow(tsens))) say(tsens$Ajuste[i], " | n=", tsens$n[i], " | MENA=", fmt(tsens$MENA[i], 3), " | pop=", fmt(tsens$pop[i], 3),
                                    " | pib=", fmt(tsens$pib[i], 3))
say("Sem Israel: convergiu = ", sens[["Sem Israel"]]$converged)
ptab <- tsens
ptab$MENA <- ifelse(is.na(ptab$MENA), "---", ifelse(abs(ptab$MENA) > 10, paste0(br(ptab$MENA), "$^\\dagger$"), br(ptab$MENA, 3)))
tab_tex(data.frame(Ajuste = ptab$Ajuste, n = ptab$n, MENA = ptab$MENA, `log pop.` = br(ptab$pop, 3), `log PIB` = br(ptab$pib, 3),
                   check.names = FALSE), "sensibilidade.tex", "lrrrr", 1)
sl <- rbind(data.frame(aj = tsens$Ajuste, termo = "log população", b = tsens$pop, se = tsens$se_pop),
            data.frame(aj = tsens$Ajuste, termo = "log PIB per capita", b = tsens$pib, se = tsens$se_pib))
sl$termo <- factor(sl$termo, c("log população", "log PIB per capita"))
sl$aj <- factor(sl$aj, rev(tsens$Ajuste)); sl$final <- sl$aj == "Modelo final"
p_sens <- ggplot(sl, aes(b, aj)) + geom_vline(xintercept = 0, colour = EIXO, linewidth = 0.7) +
  geom_errorbarh(aes(xmin = b - 1.96 * se, xmax = b + 1.96 * se), height = 0, colour = CINZA1, linewidth = 1.4) +
  geom_point(aes(fill = final), shape = 21, size = 3.8, colour = "white", stroke = 1) +
  scale_fill_manual(values = c(`FALSE` = ADOTA, `TRUE` = NAO), guide = "none") +
  facet_wrap(~termo, scales = "free_x") + labs(x = "Coeficiente com IC 95% (Wald)", y = NULL) +
  theme(axis.text.y = element_text(colour = TINTA), panel.spacing.x = unit(1.5, "lines"))
salvar("fig24_sensibilidade", p_sens, 10.5, 4.8)
# versão dos slides: sem a linha de Firth
sl_sl <- droplevels(sl[sl$aj != "Firth (verossimilhança penalizada)", ])
salvar("fig24_sensibilidade_slides", p_sens %+% sl_sl, 10.5, 4.3)

# ---- Mal classificados e previsões selecionadas ----------------------------------
mal <- dados[(mu >= 0.5) != (y == 1), c("pais", "metas")]; mal$mu <- mu[(mu >= 0.5) != (y == 1)]
mal <- mal[order(-abs(mal$metas - mal$mu)), ]
say("\n# Mal classificados (corte 0,5): ", nrow(mal)); for (i in seq_len(nrow(mal))) say(mal$pais[i], " | metas=", mal$metas[i], " | mu=", fmt(mal$mu[i], 3))
alvo <- c("Brazil", "Chile", "Mexico", "United States", "Switzerland", "China", "India", "Israel", "Uganda", "Saudi Arabia")
pv <- dados[dados$pais %in% alvo, c("pais", "metas")]; pv$mu <- mu[dados$pais %in% alvo]
say("\n# Previsoes selecionadas"); for (i in seq_len(nrow(pv))) say(pv$pais[i], " | ", pv$metas[i], " | ", fmt(pv$mu[i], 3))

close(out)
cat("Pronto: figuras/, tabelas/ e resultados/numeros.txt gerados.\n")
