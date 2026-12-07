# =============================================================================
# Determinantes da adoção do regime de metas de inflação
# Modelos Lineares Generalizados — regressão binomial (logística)
#
# Script reprodutível: gera todas as figuras (figuras/), tabelas LaTeX
# (tabelas/) e um resumo numérico (resultados/numeros.txt) usados no
# relatório (relatorio/relatorio.tex) e nos slides (docs/index.html).
#
# Segue o percurso de modelagem do script original (mlgtrabalho.R) e o
# completa: linearidade, agrupamento de regiões, função de ligação,
# qualidade do ajuste, resíduos, influência e sensibilidade.
#
# Como rodar (na pasta do projeto):
#   source("analise_mlg.R", encoding = "UTF-8")
# ou no terminal:
#   Rscript -e "source('analise_mlg.R', encoding = 'UTF-8')"
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(ggplot2)
  library(patchwork)
  library(car)       # crPlots / vif
  library(pROC)      # curva ROC
  library(logistf)   # regressão de Firth (sensibilidade)
  library(splines)   # splines naturais
})

set.seed(2026)
dir.create("figuras",    showWarnings = FALSE)
dir.create("tabelas",    showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)

# ---- Paleta e tema (cores do script original) ------------------------------
COR_NAO  <- "#18186C"   # não adota
COR_SIM  <- "#67A29E"   # adota
COR_DEST <- "#D1495B"   # destaque
COR_CINZA <- "#8C8C9A"

tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "grey35"),
        panel.grid.minor = element_blank(),
        legend.position = "bottom")
theme_set(tema)

salvar <- function(nome, p, w = 9, h = 5.5) {
  ggsave(file.path("figuras", paste0(nome, ".png")), p, width = w, height = h,
         dpi = 200, bg = "white")
}

# ---- Saída numérica ----------------------------------------------------------
out <- file("resultados/numeros.txt", open = "wt", encoding = "UTF-8")
say <- function(...) { cat(..., "\n", file = out, sep = ""); invisible() }
fmt <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = "")
fmtp <- function(p) ifelse(p < 0.001, "< 0,001", sub("\\.", ",", formatC(p, format = "f", digits = 3)))
br <- function(x, d = 2) sub("\\.", ",", fmt(x, d))     # vírgula decimal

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
n <- nrow(dados); n1 <- sum(dados$metas); n0 <- n - n1
say("n = ", n, "; adotantes = ", n1, "; nao adotantes = ", n0,
    "; proporcao = ", fmt(n1 / n, 3))

dados$grupo <- factor(dados$metas, 0:1, c("Não adota", "Adota"))
dados$regiao_pt <- factor(dados$regiao,
  levels = c("East Asia & Pacific", "Europe & Central Asia", "Latin America & Caribbean",
             "Middle East, North Africa, Afghanistan & Pakistan", "North America",
             "South Asia", "Sub-Saharan Africa"),
  labels = c("Leste Asiático e Pacífico", "Europa e Ásia Central", "América Latina e Caribe",
             "Oriente Médio e Norte da África", "América do Norte", "Sul da Ásia",
             "África Subsaariana"))

preditores <- c("log_pib_pc", "log_inflacao", "abertura", "credito_privado",
                "divida_publica", "governanca", "log_populacao")
rotulos <- c(log_pib_pc = "log PIB per capita", log_inflacao = "log(1 + inflação)",
             abertura = "Abertura comercial (% PIB)", credito_privado = "Crédito privado (% PIB)",
             divida_publica = "Dívida pública (% PIB)", governanca = "Governança (efetividade)",
             log_populacao = "log população")

# =============================================================================
# 2. ANÁLISE DESCRITIVA
# =============================================================================
desc <- do.call(rbind, lapply(preditores, function(v) {
  x0 <- dados[[v]][dados$metas == 0]; x1 <- dados[[v]][dados$metas == 1]
  w <- suppressWarnings(wilcox.test(x1, x0))
  data.frame(Variavel = gsub("%", "\\%", rotulos[v], fixed = TRUE),
             Nao = paste0(br(median(x0)), " (", br(IQR(x0)), ")"),
             Sim = paste0(br(median(x1)), " (", br(IQR(x1)), ")"),
             Media_geral = br(mean(dados[[v]])), DP = br(sd(dados[[v]])),
             p = fmtp(w$p.value), stringsAsFactors = FALSE)
}))
names(desc) <- c("Variável", "Não adota: med. (IIQ)", "Adota: med. (IIQ)",
                 "Média", "DP", "p (Wilcoxon)")
tab_tex(desc, "descritiva.tex")
say("\n# Descritiva"); for (i in seq_len(nrow(desc))) say(paste(desc[i, ], collapse = " | "))

# Tabela de regiões
tr <- table(dados$regiao_pt, dados$metas)
treg <- data.frame(Regiao = rownames(tr), Nao = tr[, 1], Sim = tr[, 2],
                   Total = rowSums(tr), Prop = br(tr[, 2] / rowSums(tr), 2))
names(treg) <- c("Região", "Não adota", "Adota", "Total", "Prop. adotantes")
tab_tex(treg, "regioes.tex")
say("\n# Regioes"); for (i in seq_len(nrow(treg))) say(paste(treg[i, ], collapse = " | "))
say("Fisher regiao p = ", fmtp(fisher.test(tr, simulate.p.value = TRUE, B = 1e5)$p.value))

# Figura: proporção de adotantes por região
pr <- data.frame(regiao = rownames(tr), adota = tr[, 2], n = rowSums(tr))
pr$prop <- pr$adota / pr$n
pr$regiao <- reorder(pr$regiao, pr$prop)
p_reg <- ggplot(pr, aes(prop, regiao)) +
  geom_col(fill = COR_SIM, width = 0.65) +
  geom_text(aes(label = paste0(adota, "/", n)), hjust = -0.15, size = 3.6) +
  geom_vline(xintercept = n1 / n, linetype = 2, colour = COR_NAO) +
  annotate("text", x = n1 / n, y = 0.6, label = "média geral", hjust = -0.1,
           size = 3.2, colour = COR_NAO) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = "Proporção de adotantes", y = NULL,
       title = "Adoção do regime de metas por região",
       subtitle = "Rótulos: adotantes / países da região")
salvar("fig01_regioes", p_reg, 9, 4.8)

# Figura: boxplots (painel do script original)
box_metas <- function(var, titulo, rotulo_y) {
  ggplot(dados, aes(grupo, .data[[var]], fill = grupo)) +
    geom_boxplot(width = 0.6, outlier.size = 0.9, alpha = 0.9) +
    geom_jitter(width = 0.12, size = 0.7, alpha = 0.35) +
    scale_fill_manual(values = c(COR_NAO, COR_SIM)) +
    labs(title = titulo, y = rotulo_y, x = NULL) +
    theme(legend.position = "none", plot.title = element_text(size = 11))
}
p_box <- (box_metas("log_pib_pc", "Renda", "log PIB per capita") +
          box_metas("log_inflacao", "Inflação", "log(1 + inflação)") +
          box_metas("abertura", "Abertura comercial", "Comércio (% PIB)") +
          box_metas("credito_privado", "Crédito privado", "Crédito (% PIB)")) /
         (box_metas("divida_publica", "Dívida pública", "Dívida bruta (% PIB)") +
          box_metas("governanca", "Governança (1996–98)", "Efetividade do governo") +
          box_metas("log_populacao", "Tamanho", "log população") +
          plot_spacer()) +
  plot_annotation(title = "Características pré-adoção (médias 1990–1997), por grupo",
                  subtitle = paste0(n, " países; ", n1, " adotantes e ", n0, " não adotantes"))
salvar("fig02_boxplots", p_box, 13, 7.5)

# Figura: correlações
cm <- cor(dados[, preditores])
say("\n# Correlacoes (|r| > 0,5)")
for (i in 1:6) for (j in (i + 1):7) if (abs(cm[i, j]) > 0.5)
  say(preditores[i], " x ", preditores[j], " = ", br(cm[i, j]))
say("cor(log_pib_pc, governanca) = ", br(cm["log_pib_pc", "governanca"]))
cdf <- expand.grid(a = preditores, b = preditores)
cdf$r <- as.vector(cm)
cdf$a <- factor(rotulos[as.character(cdf$a)], rotulos)
cdf$b <- factor(rotulos[as.character(cdf$b)], rev(rotulos))
p_cor <- ggplot(cdf, aes(a, b, fill = r)) + geom_tile(colour = "white") +
  geom_text(aes(label = sub("\\.", ",", sprintf("%.2f", r))), size = 3.4,
            colour = ifelse(abs(cdf$r) > 0.55, "white", "black")) +
  scale_fill_gradient2(low = COR_DEST, mid = "white", high = COR_NAO, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL, fill = "r", title = "Correlação de Pearson entre os preditores") +
  theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")
salvar("fig03_correlacao", p_cor, 9, 6.5)

# Figura: logit empírico por quintis (sinal da forma funcional)
logit_emp <- do.call(rbind, lapply(preditores, function(v) {
  q <- cut(dados[[v]], unique(quantile(dados[[v]], 0:5 / 5)), include.lowest = TRUE)
  y <- tapply(dados$metas, q, sum); m <- tapply(dados$metas, q, length)
  data.frame(var = unname(rotulos[v]), x = as.vector(tapply(dados[[v]], q, mean)),
             le = as.vector(log((y + 0.5) / (m - y + 0.5))))
}))
logit_emp$var <- factor(logit_emp$var, rotulos)
p_le <- ggplot(logit_emp, aes(x, le)) + geom_line(colour = COR_CINZA) +
  geom_point(size = 2.4, colour = COR_NAO) +
  facet_wrap(~var, scales = "free_x", ncol = 4) +
  labs(x = "Média do quintil", y = "logit empírico",
       title = "Logit empírico por quintis de cada preditor",
       subtitle = expression(log((y + 0.5) / (m - y + 0.5))))
salvar("fig04_logit_empirico", p_le, 12, 6)

# =============================================================================
# 3. PERCURSO DE SELEÇÃO (reprodução do script original)
# =============================================================================
ajusta <- function(f, link = "logit", data = dados) {
  m <- glm(as.formula(f), binomial(link), data)
  m$call$formula <- formula(m); m$call$family <- call("binomial", link); m$call$data <- quote(dados)
  m
}
linha <- function(f, rot = NULL) {
  m <- ajusta(paste("metas ~", f))
  data.frame(Modelo = if (is.null(rot)) f else rot, p = length(coef(m)),
             Deviance = deviance(m), gl = df.residual(m), AIC = AIC(m), BIC = BIC(m))
}
tab_modelos <- function(fs, arquivo, dest = NULL) {
  t <- do.call(rbind, lapply(fs, linha))
  t2 <- data.frame(Modelo = paste0("\\texttt{", esc(t$Modelo), "}"), p = t$p,
                   Deviance = br(t$Deviance), gl = t$gl, AIC = br(t$AIC), BIC = br(t$BIC))
  tab_tex(t2, arquivo, "lrrrrr", dest)
  say("\n# ", arquivo); for (i in seq_len(nrow(t))) say(paste(t$Modelo[i], t$p[i], fmt(t$Deviance[i]), t$gl[i], fmt(t$AIC[i]), fmt(t$BIC[i]), sep = " | "))
  t
}
m_nulo <- glm(metas ~ 1, binomial, dados)
say("\nDeviance nula = ", fmt(deviance(m_nulo)), " (gl ", df.residual(m_nulo), "), AIC = ", fmt(AIC(m_nulo)))

t1 <- tab_modelos(c("regiao", "divida_publica", "log_populacao", "governanca", "log_pib_pc",
                    "credito_privado", "abertura", "log_inflacao"), "passo1_univariados.tex", 1:2)
t2 <- tab_modelos(paste("divida_publica +", c("regiao", "log_populacao", "abertura", "governanca",
                        "log_inflacao", "log_pib_pc", "credito_privado")), "passo2_pares_divida.tex", 1)
t2b <- tab_modelos(paste("regiao +", c("log_populacao", "abertura", "log_pib_pc", "governanca",
                         "credito_privado", "log_inflacao")), "passo2_pares_regiao.tex", 1)
t3 <- tab_modelos(paste("divida_publica + regiao +", c("log_populacao", "abertura", "governanca",
                        "log_pib_pc", "credito_privado", "log_inflacao")), "passo3_terceira.tex", 1)
t4 <- tab_modelos(paste("divida_publica + regiao + log_populacao +", c("log_pib_pc", "governanca",
                        "abertura", "credito_privado", "log_inflacao")), "passo4_quarta.tex", 1:2)

# Testes da razão de verossimilhanças ao longo do percurso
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
tab_tex(data.frame(Teste = tr_path$Teste, `$\\Delta D$` = br(tr_path$dD), gl = tr_path$gl,
                   `valor-p` = fmtp(tr_path$p), check.names = FALSE), "trv_percurso.tex", "lrrr", 5:6)

# =============================================================================
# 4. FORMA FUNCIONAL (linearidade no preditor linear)
# =============================================================================
media_pib <- mean(dados$log_pib_pc)
dados$pib_c <- dados$log_pib_pc - media_pib       # centralizado: reduz colinearidade x e x^2
say("\nmedia log_pib_pc = ", fmt(media_pib, 3), " (US$ ", fmt(exp(media_pib), 0), ")")
say("cor(x, x^2) bruto = ", fmt(cor(dados$log_pib_pc, dados$log_pib_pc^2), 3),
    "; centralizado = ", fmt(cor(dados$pib_c, dados$pib_c^2), 3))

mA <- ajusta("metas ~ regiao + log_populacao + log_pib_pc")                 # fim do percurso original
mQ <- ajusta("metas ~ regiao + log_populacao + pib_c + I(pib_c^2)")         # + termo quadrático
mS <- ajusta("metas ~ regiao + log_populacao + ns(log_pib_pc, df = 3)")      # spline natural
mBT <- ajusta("metas ~ regiao + log_populacao + log_pib_pc + I(log_pib_pc * log(log_pib_pc)) + I(log_populacao * log(log_populacao))")
mP2 <- ajusta("metas ~ regiao + log_populacao + I(log_populacao^2) + pib_c + I(pib_c^2)")
bt <- summary(mBT)$coefficients
ff <- rbind(
  data.frame(Teste = "Quadrático em log PIB (vs. linear)", dD = deviance(mA) - deviance(mQ), gl = 1),
  data.frame(Teste = "Spline natural (3 gl) vs. linear", dD = deviance(mA) - deviance(mS), gl = 2),
  data.frame(Teste = "Quadrático em log pop. (dado PIB quadr.)", dD = deviance(mQ) - deviance(mP2), gl = 1))
ff$p <- pchisq(ff$dD, ff$gl, lower.tail = FALSE)
say("\n# Forma funcional"); for (i in 1:3) say(ff$Teste[i], " | ", fmt(ff$dD[i]), " | ", fmtp(ff$p[i]))
say("Box-Tidwell PIB: z = ", fmt(bt[nrow(bt) - 1, 3]), ", p = ", fmtp(bt[nrow(bt) - 1, 4]))
say("Box-Tidwell pop: z = ", fmt(bt[nrow(bt), 3]), ", p = ", fmtp(bt[nrow(bt), 4]))
say("AIC mA ", fmt(AIC(mA)), " mQ ", fmt(AIC(mQ)), " mS ", fmt(AIC(mS)))
ff_t <- rbind(ff, data.frame(Teste = c("Box-Tidwell: log PIB", "Box-Tidwell: log população"),
              dD = NA, gl = 1, p = bt[(nrow(bt) - 1):nrow(bt), 4]))
tab_tex(data.frame(Teste = ff_t$Teste,
                   `$\\Delta D$` = ifelse(is.na(ff_t$dD), "---", br(ff_t$dD)), gl = ff_t$gl,
                   `valor-p` = fmtp(ff_t$p), check.names = FALSE), "forma_funcional.tex", "lrrr", 1)

# Gráficos de resíduos parciais (componente + resíduo) no modelo linear
png("figuras/fig05_residuos_parciais.png", width = 1800, height = 800, res = 170)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1))
for (v in c("log_pib_pc", "log_populacao")) {
  rp <- residuals(mA, "working") + coef(mA)[v] * dados[[v]]
  plot(dados[[v]], rp, pch = 19, col = adjustcolor(ifelse(dados$metas == 1, COR_SIM, COR_NAO), 0.7),
       xlab = rotulos[v], ylab = "Componente + resíduo (de trabalho)",
       main = paste("Resíduos parciais:", rotulos[v]), ylim = quantile(rp, c(0.02, 0.98)))
  abline(a = 0, b = coef(mA)[v], lty = 2, col = "grey40", lwd = 2)
  lines(lowess(dados[[v]], rp, f = 0.75), col = COR_DEST, lwd = 3)
  legend("topleft", c("ajuste linear", "lowess"), lty = c(2, 1), col = c("grey40", COR_DEST), lwd = 2, bty = "n")
}
dev.off()

# =============================================================================
# 5. AGRUPAMENTO DAS REGIÕES
# =============================================================================
mapa_ag <- c("Europe & Central Asia" = "Europa_AmNorte", "North America" = "Europa_AmNorte",
             "Latin America & Caribbean" = "America_Latina", "East Asia & Pacific" = "Asia",
             "South Asia" = "Asia", "Middle East, North Africa, Afghanistan & Pakistan" = "OrMedio_Africa",
             "Sub-Saharan Africa" = "OrMedio_Africa")
dados$regiao_ag <- relevel(factor(mapa_ag[dados$regiao]), ref = "OrMedio_Africa")
dados$mena <- as.integer(grepl("Middle East", dados$regiao))
dados$reg3 <- factor(ifelse(dados$mena == 1, "MENA",
                     ifelse(dados$regiao %in% c("Europe & Central Asia", "North America"),
                            "Europa_AmNorte", "Demais")), c("MENA", "Demais", "Europa_AmNorte"))

coef7 <- summary(mQ)$coefficients[grep("^regiao", names(coef(mQ))), ]
say("\n# Coeficientes das 7 regioes (ref. Leste Asiatico), modelo quadratico")
for (i in seq_len(nrow(coef7))) say(rownames(coef7)[i], " | ", fmt(coef7[i, 1]), " (", fmt(coef7[i, 2]), ")")

base <- "log_populacao + pib_c + I(pib_c^2)"
m7 <- mQ
mAg <- ajusta(paste("metas ~ regiao_ag +", base))
m3 <- ajusta(paste("metas ~ reg3 +", base))
m2 <- ajusta(paste("metas ~ mena +", base))
m0r <- ajusta(paste("metas ~", base))
cmp <- function(ma, mb) { dd <- deviance(ma) - deviance(mb); g <- df.residual(ma) - df.residual(mb)
  c(dd, g, pchisq(dd, g, lower.tail = FALSE)) }
agr <- rbind(
  c("7 regiões (original)", length(coef(m7)), deviance(m7), AIC(m7), BIC(m7), NA, NA, NA),
  c("4 grupos (\\texttt{regiao\\_ag}, script)", length(coef(mAg)), deviance(mAg), AIC(mAg), BIC(mAg), cmp(mAg, m7)),
  c("3 grupos: MENA / Europa+AmN / demais", length(coef(m3)), deviance(m3), AIC(m3), BIC(m3), cmp(m3, m7)),
  c("2 grupos: MENA / demais", length(coef(m2)), deviance(m2), AIC(m2), BIC(m2), cmp(m2, m7)),
  c("sem região", length(coef(m0r)), deviance(m0r), AIC(m0r), BIC(m0r), cmp(m0r, m7)))
agr <- as.data.frame(agr, stringsAsFactors = FALSE)
num <- function(x) as.numeric(x)
say("\n# Agrupamento das regioes (vs 7 regioes)")
for (i in 1:5) say(agr[i, 1], " | p=", agr[i, 2], " | D=", fmt(num(agr[i, 3])), " | AIC=", fmt(num(agr[i, 4])),
                   " | BIC=", fmt(num(agr[i, 5])), " | dD=", fmt(num(agr[i, 6])), " gl=", agr[i, 7], " p=", ifelse(is.na(agr[i, 8]), "-", fmtp(num(agr[i, 8]))))
c32 <- cmp(m2, m3)
say("2 grupos vs 3 grupos: dD = ", fmt(c32[1]), ", gl = 1, p = ", fmtp(c32[3]))
tab_tex(data.frame(Agrupamento = agr[, 1], p = agr[, 2], Deviance = br(num(agr[, 3])),
                   AIC = br(num(agr[, 4])), BIC = br(num(agr[, 5])),
                   `$\\Delta D$ vs 7` = ifelse(is.na(agr[, 6]), "---", br(num(agr[, 6]))),
                   gl = ifelse(is.na(agr[, 7]), "---", agr[, 7]),
                   `valor-p` = ifelse(is.na(agr[, 8]), "---", fmtp(num(agr[, 8]))), check.names = FALSE),
        "agrupamento_regioes.tex", "lrrrrrrr", 4)

# =============================================================================
# 6. MODELO FINAL
# =============================================================================
mf <- m2
f_final <- formula(mf)
say("\n# MODELO FINAL: ", deparse(f_final))

# Variáveis omitidas e interações, testadas sobre o modelo final
extras <- c("divida_publica", "governanca", "abertura", "credito_privado", "log_inflacao",
            "I(regiao == 'Europe & Central Asia')", "mena:log_populacao", "mena:pib_c",
            "log_populacao:pib_c", "I(log_populacao^2)", "I(pib_c^3)")
rot_extras <- c("+ dívida pública", "+ governança", "+ abertura", "+ crédito privado",
                "+ log inflação", "+ dummy Europa e Ásia Central", "MENA $\\times$ log pop.",
                "MENA $\\times$ PIB", "log pop. $\\times$ PIB", "+ (log pop.)$^2$", "+ PIB$^3$")
ext <- do.call(rbind, lapply(seq_along(extras), function(i) {
  mm <- update(mf, as.formula(paste(". ~ . +", extras[i])))
  dd <- deviance(mf) - deviance(mm)
  data.frame(Termo = rot_extras[i], dD = dd, AIC = AIC(mm), p = pchisq(dd, 1, lower.tail = FALSE))
}))
say("\n# Termos adicionais sobre o modelo final (AIC final = ", fmt(AIC(mf)), ")")
for (i in seq_len(nrow(ext))) say(ext$Termo[i], " | dD=", fmt(ext$dD[i]), " | AIC=", fmt(ext$AIC[i]), " | p=", fmtp(ext$p[i]))
tab_tex(data.frame(`Termo acrescentado` = ext$Termo, `$\\Delta D$` = br(ext$dD), AIC = br(ext$AIC),
                   `valor-p` = fmtp(ext$p), check.names = FALSE), "termos_adicionais.tex", "lrrr")

# Função de ligação
links <- c(logit = "logit", probit = "probit", cloglog = "complemento log-log", cauchit = "Cauchy")
lk <- do.call(rbind, lapply(names(links), function(l) {
  mm <- glm(f_final, binomial(l), dados)
  data.frame(Ligacao = links[l], Deviance = deviance(mm), AIC = AIC(mm))
}))
say("\n# Ligacoes"); for (i in 1:4) say(lk$Ligacao[i], " | D=", fmt(lk$Deviance[i]), " | AIC=", fmt(lk$AIC[i]))
# Teste de Pregibon (link test): eta^2 acrescentado ao preditor linear
eta <- predict(mf, type = "link")
mlink <- glm(metas ~ eta + I(eta^2), binomial, dados)
pl <- summary(mlink)$coefficients[3, 4]
say("Pregibon link test: coef eta^2 = ", fmt(coef(mlink)[3], 3), ", p = ", fmtp(pl))
tab_tex(data.frame(`Ligação` = lk$Ligacao, Deviance = br(lk$Deviance), AIC = br(lk$AIC), check.names = FALSE),
        "ligacoes.tex", "lrr", 1)

# Coeficientes
s <- summary(mf)$coefficients
ci_perf <- suppressMessages(confint(mf))
ci_wald <- confint.default(mf)
d1 <- drop1(mf, test = "Chisq")
nomes_coef <- c("(Intercept)" = "Intercepto", mena = "MENA (Or. Médio e N. África)",
                log_populacao = "log população", pib_c = "log PIB pc (centralizado)",
                "I(pib_c^2)" = "(log PIB pc centralizado)$^2$")
trv_termo <- c(NA, d1$`Pr(>Chi)`[-1])
coefs <- data.frame(Termo = nomes_coef[rownames(s)], Est = br(s[, 1], 3), EP = br(s[, 2], 3),
                    z = br(s[, 3]), pW = fmtp(s[, 4]),
                    pTRV = ifelse(is.na(trv_termo), "---", fmtp(trv_termo)),
                    OR = br(exp(s[, 1]), 3),
                    IC = paste0("[", br(exp(ci_perf[, 1]), 3), "; ", br(exp(ci_perf[, 2]), 3), "]"),
                    check.names = FALSE)
names(coefs) <- c("Termo", "$\\hat\\beta$", "EP", "$z$", "$p$ (Wald)", "$p$ (TRV)", "RC = $e^{\\hat\\beta}$", "IC 95\\% (perfil)")
tab_tex(coefs, "coeficientes_final.tex", "lrrrrrrr")
say("\n# Coeficientes finais")
for (i in seq_len(nrow(s))) say(rownames(s)[i], " | b=", fmt(s[i, 1], 4), " | ep=", fmt(s[i, 2], 4), " | z=", fmt(s[i, 3]),
                                " | pW=", fmtp(s[i, 4]), " | pTRV=", ifelse(is.na(trv_termo[i]), "-", fmtp(trv_termo[i])),
                                " | OR=", fmt(exp(s[i, 1]), 3), " [", fmt(exp(ci_perf[i, 1]), 3), "; ", fmt(exp(ci_perf[i, 2]), 3), "]",
                                " | wald [", fmt(exp(ci_wald[i, 1]), 3), "; ", fmt(exp(ci_wald[i, 2]), 3), "]")
b <- coef(mf)
vert_c <- -b["pib_c"] / (2 * b["I(pib_c^2)"])
vert <- vert_c + media_pib
say("Vertice: pib_c = ", fmt(vert_c, 3), "; log PIB = ", fmt(vert, 3), "; US$ ", fmt(exp(vert), 0))
say("Paises com log PIB acima do vertice: ", sum(dados$log_pib_pc > vert))
# efeito de +10% na população: OR = exp(b*log(1.1))
say("RC para +10% pop: ", fmt(exp(b["log_populacao"] * log(1.1)), 3), "; para dobrar pop: ", fmt(exp(b["log_populacao"] * log(2)), 3))
# efeito marginal do PIB: derivada de eta em relação a log PIB
for (xx in c(7, 8, 9, 10, 11)) say("d eta / d logPIB em logPIB=", xx, ": ", fmt(b["pib_c"] + 2 * b["I(pib_c^2)"] * (xx - media_pib), 3),
                                   "; RC para +10% PIB: ", fmt(exp((b["pib_c"] + 2 * b["I(pib_c^2)"] * (xx - media_pib)) * log(1.1)), 3))
# Covariância e VIF
say("\n# GVIF"); v <- vif(mf); for (i in seq_along(v)) say(names(v)[i], " = ", fmt(v[i], 3))
say("Iteracoes Fisher scoring: ", mf$iter, "; convergiu: ", mf$converged)

# Teste global (razão de verossimilhanças)
G <- deviance(m_nulo) - deviance(mf); gG <- df.residual(m_nulo) - df.residual(mf)
say("\nTRV global: G = ", fmt(G), ", gl = ", gG, ", p = ", format(pchisq(G, gG, lower.tail = FALSE), digits = 3))

# Caminho completo da deviance (para gráfico)
caminho <- data.frame(
  passo = c("Nulo", "dívida", "dív. + região", "+ log pop.", "+ log PIB", "\u2212 dívida",
            "+ log PIB²", "região: 7 \u2192 2 grupos"),
  D = c(deviance(m_nulo), deviance(ajusta("metas ~ divida_publica")), deviance(ajusta("metas ~ divida_publica + regiao")),
        deviance(ajusta("metas ~ divida_publica + regiao + log_populacao")),
        deviance(ajusta("metas ~ divida_publica + regiao + log_populacao + log_pib_pc")),
        deviance(mA), deviance(mQ), deviance(mf)),
  AIC = c(AIC(m_nulo), AIC(ajusta("metas ~ divida_publica")), AIC(ajusta("metas ~ divida_publica + regiao")),
          AIC(ajusta("metas ~ divida_publica + regiao + log_populacao")),
          AIC(ajusta("metas ~ divida_publica + regiao + log_populacao + log_pib_pc")),
          AIC(mA), AIC(mQ), AIC(mf)),
  p = c(1, 2, 8, 9, 10, 9, 10, 5))
caminho$BIC <- c(BIC(m_nulo), BIC(ajusta("metas ~ divida_publica")), BIC(ajusta("metas ~ divida_publica + regiao")),
                 BIC(ajusta("metas ~ divida_publica + regiao + log_populacao")),
                 BIC(ajusta("metas ~ divida_publica + regiao + log_populacao + log_pib_pc")),
                 BIC(mA), BIC(mQ), BIC(mf))
caminho$passo <- factor(caminho$passo, caminho$passo)
cl <- reshape(caminho[, c("passo", "D", "AIC", "BIC")], direction = "long", varying = c("D", "AIC", "BIC"),
              v.names = "valor", timevar = "crit", times = c("Deviance", "AIC", "BIC"))
cl$crit <- factor(cl$crit, c("Deviance", "AIC", "BIC"))
p_cam <- ggplot(cl, aes(passo, valor, colour = crit, group = crit)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2.8) +
  geom_vline(xintercept = 7, linetype = 3, colour = "grey50") +
  annotate("text", x = 6.95, y = max(cl$valor), label = "onde o script original parou", hjust = 1, size = 3.3, colour = "grey30") +
  scale_colour_manual(values = c(COR_NAO, COR_SIM, COR_DEST)) +
  labs(x = NULL, y = NULL, colour = NULL, title = "Percurso de modelagem: deviance, AIC e BIC a cada passo") +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))
salvar("fig06_percurso", p_cam, 10, 5.5)
say("\n# Caminho"); for (i in seq_len(nrow(caminho))) say(caminho$passo[i], " | p=", caminho$p[i], " | D=", fmt(caminho$D[i]), " | AIC=", fmt(caminho$AIC[i]), " | BIC=", fmt(caminho$BIC[i]))

# Gráfico de razões de chances
orr <- data.frame(termo = c("MENA", "log população (+1)", "log PIB pc (linear, na média)", "(log PIB pc)²"),
                  OR = exp(b[-1]), lo = exp(ci_perf[-1, 1]), hi = exp(ci_perf[-1, 2]))
orr$termo <- factor(orr$termo, rev(orr$termo))
p_or <- ggplot(orr, aes(OR, termo)) + geom_vline(xintercept = 1, linetype = 2) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.2, colour = COR_NAO, linewidth = 1) +
  geom_point(size = 3.5, colour = COR_SIM) + scale_x_log10() +
  labs(x = "Razão de chances (escala log) com IC 95% de perfil", y = NULL,
       title = "Razões de chances do modelo final")
salvar("fig07_razoes_chances", p_or, 9, 4.2)

# Curvas de probabilidade prevista
grade <- expand.grid(log_pib_pc = seq(min(dados$log_pib_pc), max(dados$log_pib_pc), length = 200),
                     mena = 0:1, log_populacao = median(dados$log_populacao))
grade$pib_c <- grade$log_pib_pc - media_pib
pr <- predict(mf, grade, type = "link", se.fit = TRUE)
grade$p <- plogis(pr$fit); grade$lo <- plogis(pr$fit - 1.96 * pr$se.fit); grade$hi <- plogis(pr$fit + 1.96 * pr$se.fit)
grade$grupo <- factor(grade$mena, 0:1, c("Demais regiões", "MENA"))
p_ef1 <- ggplot(grade, aes(exp(log_pib_pc), p, colour = grupo, fill = grupo)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, colour = NA) + geom_line(linewidth = 1.2) +
  geom_rug(data = dados, aes(x = exp(log_pib_pc), y = NULL, fill = NULL), colour = "grey50",
           sides = "b", inherit.aes = FALSE) +
  geom_vline(xintercept = exp(vert), linetype = 3) +
  scale_x_log10(labels = scales::dollar_format(accuracy = 1, big.mark = ".", decimal.mark = ",")) + scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = c(COR_SIM, COR_DEST)) + scale_fill_manual(values = c(COR_SIM, COR_DEST)) +
  labs(x = "PIB per capita 1990–97 (US$ de 2015, escala log)", y = "P(adotar metas)", colour = NULL, fill = NULL,
       title = "Probabilidade prevista × renda", subtitle = "População na mediana; faixa = IC 95%")
grade2 <- expand.grid(log_populacao = seq(min(dados$log_populacao), max(dados$log_populacao), length = 200),
                      mena = 0, pib_c = 0)
pr2 <- predict(mf, grade2, type = "link", se.fit = TRUE)
grade2$p <- plogis(pr2$fit); grade2$lo <- plogis(pr2$fit - 1.96 * pr2$se.fit); grade2$hi <- plogis(pr2$fit + 1.96 * pr2$se.fit)
p_ef2 <- ggplot(grade2, aes(exp(log_populacao) / 1e6, p)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.18, fill = COR_NAO) + geom_line(linewidth = 1.2, colour = COR_NAO) +
  geom_rug(data = dados, aes(x = exp(log_populacao) / 1e6, y = NULL), colour = "grey50", sides = "b", inherit.aes = FALSE) +
  scale_x_log10(breaks = c(0.1, 1, 10, 100, 1000), labels = c("0,1", "1", "10", "100", "1.000")) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "População (milhões, escala log)", y = "P(adotar metas)",
       title = "Probabilidade prevista × tamanho", subtitle = "Fora do MENA; PIB na média")
salvar("fig08_efeitos", p_ef1 + p_ef2, 12, 5)

# =============================================================================
# 7. QUALIDADE DO AJUSTE
# =============================================================================
y <- dados$metas; mu <- fitted(mf); p_par <- length(coef(mf))
ll <- as.numeric(logLik(mf)); ll0 <- as.numeric(logLik(m_nulo))
r2_mcf <- 1 - ll / ll0
r2_cs <- 1 - exp(2 * (ll0 - ll) / n)
r2_nag <- r2_cs / (1 - exp(2 * ll0 / n))
brier <- mean((y - mu)^2)
X2 <- sum(residuals(mf, "pearson")^2)

# Hosmer–Lemeshow (g = 10)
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
c05 <- conf(0.5); cpv <- conf(n1 / n)

# Validação cruzada leave-one-out
p_loo <- sapply(seq_len(n), function(i) {
  mi <- glm(f_final, binomial, dados[-i, ]); predict(mi, dados[i, ], type = "response") })
auc_loo <- as.numeric(auc(roc(y, p_loo, quiet = TRUE)))
brier_loo <- mean((y - p_loo)^2)
acc_loo <- mean((p_loo >= 0.5) == y)

say("\n# Qualidade do ajuste")
say("D = ", fmt(deviance(mf)), " gl = ", df.residual(mf), "; X2 Pearson = ", fmt(X2), "; X2/gl = ", fmt(X2 / df.residual(mf), 3))
say("logLik = ", fmt(ll, 3), "; logLik nulo = ", fmt(ll0, 3))
say("AIC = ", fmt(AIC(mf)), "; BIC = ", fmt(BIC(mf)))
say("McFadden = ", fmt(r2_mcf, 3), "; Cox-Snell = ", fmt(r2_cs, 3), "; Nagelkerke = ", fmt(r2_nag, 3))
say("Brier = ", fmt(brier, 3), " (nulo: ", fmt(mean((y - mean(y))^2), 3), ")")
say("HL = ", fmt(H$stat), ", gl = ", H$gl, ", p = ", fmtp(H$p))
say("AUC = ", fmt(roc_f$auc, 3), " IC95 [", fmt(roc_f$ci[1], 3), "; ", fmt(roc_f$ci[3], 3), "]")
say("Youden: corte = ", fmt(youden$threshold[1], 3), ", sens = ", fmt(youden$sensitivity[1], 3), ", esp = ", fmt(youden$specificity[1], 3))
say("Corte 0,5: ", paste(names(c05), c05, collapse = " "), "; acuracia = ", fmt((c05["VN"] + c05["VP"]) / n, 3),
    "; sens = ", fmt(c05["VP"] / n1, 3), "; esp = ", fmt(c05["VN"] / n0, 3))
say("Corte prevalencia (", fmt(n1 / n, 3), "): ", paste(names(cpv), cpv, collapse = " "), "; acuracia = ", fmt((cpv["VN"] + cpv["VP"]) / n, 3),
    "; sens = ", fmt(cpv["VP"] / n1, 3), "; esp = ", fmt(cpv["VN"] / n0, 3))
say("LOO: AUC = ", fmt(auc_loo, 3), "; Brier = ", fmt(brier_loo, 3), "; acuracia(0,5) = ", fmt(acc_loo, 3))
say("\n# Tabela HL"); for (i in seq_len(nrow(H$tab))) say(paste(H$tab[i, 1], H$tab[i, 2], H$tab[i, 3], fmt(H$tab[i, 4]), sep = " | "))

tab_tex(data.frame(Grupo = H$tab$grupo, `Países` = H$tab$m, `Observados` = H$tab$obs,
                   Esperados = br(H$tab$esp), `Não adot. obs.` = H$tab$m - H$tab$obs,
                   `Não adot. esp.` = br(H$tab$m - H$tab$esp), check.names = FALSE), "hosmer_lemeshow.tex", "rrrrrr")

# ROC + calibração
rocd <- data.frame(fpr = 1 - roc_f$specificities, tpr = roc_f$sensitivities)
rocl <- data.frame(fpr = 1 - roc(y, p_loo, quiet = TRUE)$specificities, tpr = roc(y, p_loo, quiet = TRUE)$sensitivities)
p_roc <- ggplot() + geom_abline(linetype = 2, colour = "grey60") +
  geom_step(data = rocl[order(rocl$fpr, rocl$tpr), ], aes(fpr, tpr), colour = COR_CINZA, linewidth = 0.9, direction = "vh") +
  geom_step(data = rocd[order(rocd$fpr, rocd$tpr), ], aes(fpr, tpr), colour = COR_NAO, linewidth = 1.2, direction = "vh") +
  annotate("text", x = 0.55, y = 0.25, hjust = 0, size = 3.8,
           label = paste0("AUC = ", br(roc_f$auc, 3), "\nAUC (LOO) = ", br(auc_loo, 3))) +
  coord_equal() + labs(x = "1 \u2212 especificidade", y = "Sensibilidade", title = "Curva ROC",
                       subtitle = "Azul: ajuste; cinza: validação leave-one-out")
cal <- H$tab; cal$pm <- cal$esp / cal$m; cal$po <- cal$obs / cal$m
p_cal <- ggplot(cal, aes(pm, po)) + geom_abline(linetype = 2, colour = "grey60") +
  geom_line(colour = COR_CINZA) + geom_point(aes(size = m), colour = COR_SIM) +
  scale_size_continuous(range = c(2.5, 5), guide = "none") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Probabilidade média prevista (decil)", y = "Proporção observada",
       title = "Calibração (grupos de Hosmer–Lemeshow)", subtitle = paste0("HL = ", br(H$stat), ", gl = ", H$gl, ", p = ", fmtp(H$p)))
salvar("fig09_roc_calibracao", p_roc + p_cal, 12, 5.5)

# =============================================================================
# 8. RESÍDUOS
# =============================================================================
h <- hatvalues(mf)
rD <- residuals(mf, "deviance"); rP <- residuals(mf, "pearson")
rDs <- rstandard(mf, type = "deviance")         # rD / sqrt(1 - h)
rPs <- rstandard(mf, type = "pearson")
# Resíduo quantílico aleatorizado (Dunn & Smyth, 1996)
u <- runif(n, pbinom(y - 1, 1, mu), pbinom(y, 1, mu))
rQ <- qnorm(u)
sw <- shapiro.test(rQ)
say("\n# Residuos")
say("Shapiro-Wilk residuo quantilico: W = ", fmt(sw$statistic, 4), ", p = ", fmtp(sw$p.value))
say("|rD padronizado| > 2: ", paste(dados$pais[abs(rDs) > 2], collapse = ", "))
say("max |rDs| = ", fmt(max(abs(rDs))), " (", dados$pais[which.max(abs(rDs))], ")")

# Envelope simulado (gráfico meio-normal, Atkinson 1985)
envelope <- function(modelo, B = 200) {
  X <- model.matrix(modelo); mu <- fitted(modelo)
  obs <- sort(abs(rstandard(modelo, type = "deviance")))
  sim <- replicate(B, {
    ys <- rbinom(length(mu), 1, mu)
    ms <- suppressWarnings(glm.fit(X, ys, family = binomial()))
    class(ms) <- c("glm", "lm"); ms$call <- modelo$call
    hs <- { w <- ms$weights; Xw <- X * sqrt(w); diag(Xw %*% solve(crossprod(Xw)) %*% t(Xw)) }
    rd <- sign(ys - ms$fitted.values) * sqrt(binomial()$dev.resids(ys, ms$fitted.values, 1))
    sort(abs(rd / sqrt(1 - hs)))
  })
  i <- seq_along(obs); q <- qnorm((i + length(obs) - 1 / 8) / (2 * length(obs) + 1 / 2))
  data.frame(q = q, obs = obs, lo = apply(sim, 1, min), med = apply(sim, 1, median), hi = apply(sim, 1, max))
}
env <- envelope(mf, 500)
fora <- sum(env$obs < env$lo | env$obs > env$hi)
say("Envelope: pontos fora = ", fora, " de ", n)
p_env <- ggplot(env, aes(q)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = COR_SIM, alpha = 0.25) +
  geom_line(aes(y = lo), colour = COR_SIM) + geom_line(aes(y = hi), colour = COR_SIM) +
  geom_line(aes(y = med), linetype = 2, colour = "grey40") + geom_point(aes(y = obs), colour = COR_NAO, size = 1.8) +
  labs(x = "Quantis teóricos meio-normais", y = "|resíduo componente da deviance padronizado|",
       title = "Gráfico meio-normal com envelope simulado",
       subtitle = paste0("500 réplicas do modelo ajustado; ", fora, " de ", n, " pontos fora das bandas"))

qq <- data.frame(t = qnorm(ppoints(n)), r = sort(rQ))
p_qq <- ggplot(qq, aes(t, r)) + geom_abline(linetype = 2, colour = "grey50") + geom_point(colour = COR_NAO, size = 1.8) +
  labs(x = "Quantis N(0,1)", y = "Resíduo quantílico", title = "Q-Q dos resíduos quantílicos",
       subtitle = paste0("Shapiro–Wilk: W = ", br(sw$statistic, 3), ", p = ", fmtp(sw$p.value)))
salvar("fig10_envelope_qq", p_env + p_qq, 12, 5.5)

rd <- data.frame(eta = predict(mf), mu = mu, rDs = rDs, rQ = rQ, i = seq_len(n), pais = dados$pais, y = factor(y))
lab <- abs(rDs) > 2
p_r1 <- ggplot(rd, aes(eta, rDs, colour = y)) + geom_hline(yintercept = c(-2, 0, 2), linetype = c(3, 1, 3), colour = "grey60") +
  geom_point(size = 2) + geom_text(data = rd[lab, ], aes(label = pais), size = 3, vjust = -0.8, show.legend = FALSE) +
  scale_colour_manual(values = c(COR_NAO, COR_SIM), labels = c("não adota", "adota")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(x = expression(hat(eta)), y = "Resíduo deviance padronizado", colour = NULL,
       title = "Resíduos × preditor linear", subtitle = "As duas faixas são inerentes à resposta binária")
p_r2 <- ggplot(rd, aes(i, rDs, colour = y)) + geom_hline(yintercept = c(-2, 0, 2), linetype = c(3, 1, 3), colour = "grey60") +
  geom_point(size = 2) + geom_text(data = rd[lab, ], aes(label = pais), size = 3, vjust = -0.8, show.legend = FALSE) +
  scale_colour_manual(values = c(COR_NAO, COR_SIM), labels = c("não adota", "adota")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(x = "Índice (ordem alfabética)", y = "Resíduo deviance padronizado", colour = NULL, title = "Resíduos × índice")
p_r3 <- ggplot(rd, aes(eta, rQ)) + geom_hline(yintercept = 0, colour = "grey60") +
  geom_point(colour = COR_NAO, size = 2) + geom_smooth(method = "loess", formula = y ~ x, se = TRUE, colour = COR_DEST, fill = COR_DEST, alpha = 0.15) +
  labs(x = expression(hat(eta)), y = "Resíduo quantílico", title = "Resíduo quantílico × preditor linear",
       subtitle = "Sem tendência: média condicional \u2248 0")
# Resíduo agrupado (binned residuals, Gelman & Hill)
nb <- 10
bins <- cut(mu, unique(quantile(mu, 0:nb / nb)), include.lowest = TRUE)
bdf <- data.frame(pm = tapply(mu, bins, mean), r = tapply(y - mu, bins, mean),
                  se = 2 * sqrt(tapply(mu * (1 - mu), bins, mean) / tapply(mu, bins, length)))
p_r4 <- ggplot(bdf, aes(pm, r)) + geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(aes(y = se), linetype = 2, colour = COR_CINZA) + geom_line(aes(y = -se), linetype = 2, colour = COR_CINZA) +
  geom_point(colour = COR_DEST, size = 2.6) +
  labs(x = "Probabilidade prevista média (decil)", y = "Resíduo médio (y \u2212 \u03bc)",
       title = "Resíduos agrupados", subtitle = "Linhas tracejadas: ± 2 erros-padrão")
salvar("fig11_residuos", (p_r1 + p_r2) / (p_r3 + p_r4), 12, 9)
say("Residuos agrupados fora de +-2EP: ", sum(abs(bdf$r) > bdf$se), " de ", nrow(bdf))

# Resíduo × cada covariável (inclusive as que ficaram de fora)
rc <- do.call(rbind, lapply(preditores, function(v) data.frame(var = unname(rotulos[v]), x = dados[[v]], r = rQ)))
rc$var <- factor(rc$var, rotulos)
p_rc <- ggplot(rc, aes(x, r)) + geom_hline(yintercept = 0, colour = "grey60") + geom_point(colour = COR_NAO, size = 1.3, alpha = 0.7) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = COR_DEST) +
  facet_wrap(~var, scales = "free_x", ncol = 4) +
  labs(x = NULL, y = "Resíduo quantílico", title = "Resíduos quantílicos × covariáveis (incluídas e omitidas)")
salvar("fig12_residuos_covariaveis", p_rc, 12, 6)

# =============================================================================
# 9. ALAVANCAGEM E INFLUÊNCIA
# =============================================================================
ck <- cooks.distance(mf)
dfb <- dfbetas(mf)
corte_h <- 2 * p_par / n; corte_ck <- 4 / n; corte_dfb <- 2 / sqrt(n)
inf <- data.frame(i = seq_len(n), pais = dados$pais, h = h, ck = ck, rDs = rDs, y = y, mu = mu)
say("\n# Influencia")
say("corte h = 2p/n = ", fmt(corte_h, 3), ": ", paste(dados$pais[h > corte_h], collapse = ", "))
say("corte Cook = 4/n = ", fmt(corte_ck, 3), ": ", paste(dados$pais[ck > corte_ck], collapse = ", "))
top <- order(-ck)[1:6]
for (j in top) say(dados$pais[j], " | metas=", y[j], " | mu=", fmt(mu[j], 3), " | h=", fmt(h[j], 3), " | Cook=", fmt(ck[j], 3),
                   " | rDs=", fmt(rDs[j]), " | regiao=", dados$regiao[j], " | logPIB=", fmt(dados$log_pib_pc[j]), " | logpop=", fmt(dados$log_populacao[j]))
for (k in colnames(dfb)) say("DFBETAS ", k, ": max |.| = ", fmt(max(abs(dfb[, k])), 3), " (", dados$pais[which.max(abs(dfb[, k]))], ")")
tab_inf <- data.frame(`País` = dados$pais[top], `Adota` = ifelse(y[top] == 1, "sim", "não"),
                      `$\\hat\\mu$` = br(mu[top], 3), `$h_{ii}$` = br(h[top], 3), `Cook` = br(ck[top], 3),
                      `$r_{D,i}^*$` = br(rDs[top]), check.names = FALSE)
tab_tex(tab_inf, "influentes.tex", "lrrrrr")

lab_i <- inf$ck > corte_ck | inf$h > corte_h
p_i1 <- ggplot(inf, aes(i, h)) + geom_hline(yintercept = corte_h, linetype = 2, colour = COR_DEST) +
  geom_segment(aes(xend = i, yend = 0), colour = COR_CINZA) + geom_point(colour = COR_NAO, size = 1.6) +
  geom_text(data = inf[inf$h > corte_h, ], aes(label = pais), size = 3, vjust = -0.7) +
  labs(x = "Índice", y = expression(h[ii]), title = "Alavancagem", subtitle = "Linha: 2p/n")
p_i2 <- ggplot(inf, aes(i, ck)) + geom_hline(yintercept = corte_ck, linetype = 2, colour = COR_DEST) +
  geom_segment(aes(xend = i, yend = 0), colour = COR_CINZA) + geom_point(colour = COR_NAO, size = 1.6) +
  geom_text(data = inf[inf$ck > corte_ck, ], aes(label = pais), size = 3, vjust = -0.7) +
  labs(x = "Índice", y = "Distância de Cook", title = "Distância de Cook", subtitle = "Linha: 4/n")
p_i3 <- ggplot(inf, aes(h, rDs, size = ck)) + geom_hline(yintercept = c(-2, 2), linetype = 3, colour = "grey60") +
  geom_vline(xintercept = corte_h, linetype = 2, colour = COR_DEST) +
  geom_point(colour = COR_SIM, alpha = 0.7) + scale_size_continuous(range = c(1, 9), name = "Cook") +
  geom_text(data = inf[lab_i, ], aes(label = pais), size = 3, vjust = -1.1) +
  scale_y_continuous(expand = expansion(mult = c(0.08, 0.12))) +
  labs(x = expression(h[ii]), y = "Resíduo deviance padronizado", title = "Resíduo × alavancagem")
dfl <- do.call(rbind, lapply(colnames(dfb)[-1], function(k) data.frame(termo = k, i = seq_len(n), v = dfb[, k], pais = dados$pais)))
dfl$termo <- factor(dfl$termo, colnames(dfb)[-1], c("MENA", "log pop.", "log PIB (c)", "log PIB (c)²"))
p_i4 <- ggplot(dfl, aes(i, v)) + geom_hline(yintercept = c(-corte_dfb, corte_dfb), linetype = 2, colour = COR_DEST) +
  geom_segment(aes(xend = i, yend = 0), colour = COR_CINZA) +
  geom_text(data = dfl[abs(dfl$v) > 0.45, ], aes(label = pais), size = 2.6, vjust = -0.5) +
  facet_wrap(~termo, nrow = 1) + labs(x = "Índice", y = "DFBETAS", title = "DFBETAS por coeficiente", subtitle = "Linhas: ±2/\u221an")
salvar("fig13_influencia", (p_i1 + p_i2) / p_i3, 12, 9)
salvar("fig14_dfbetas", p_i4, 13, 4.5)

# =============================================================================
# 10. SENSIBILIDADE
# =============================================================================
ajusta_sub <- function(sub) glm(f_final, binomial, dados[sub, ])
sens <- list(
  "Modelo final" = mf,
  "Sem pioneiros (até 1997)" = ajusta_sub(dados$adotou_ate_1997 == 0),
  "Sem os 3 de maior Cook" = ajusta_sub(-order(-ck)[1:3]),
  "Sem Israel" = ajusta_sub(dados$pais != "Israel"),
  "Probit (coef. × 1,6)" = glm(f_final, binomial("probit"), dados),
  "3 grupos de região" = m3)
mfirth <- logistf(f_final, data = dados)
tsens <- do.call(rbind, lapply(names(sens), function(k) {
  m <- sens[[k]]; cf <- coef(m)
  if (grepl("Probit", k)) cf <- cf * 1.6
  data.frame(Ajuste = k, n = length(m$y),
             MENA = if ("mena" %in% names(cf)) cf["mena"] else NA,
             pop = cf["log_populacao"], pib = cf["pib_c"], pib2 = cf["I(pib_c^2)"])
}))
tsens <- rbind(tsens, data.frame(Ajuste = "Firth (verossimilhança penalizada)", n = n, MENA = coef(mfirth)["mena"],
                                 pop = coef(mfirth)["log_populacao"], pib = coef(mfirth)["pib_c"], pib2 = coef(mfirth)["I(pib_c^2)"]))
say("\n# Sensibilidade")
for (i in seq_len(nrow(tsens))) say(tsens$Ajuste[i], " | n=", tsens$n[i], " | MENA=", fmt(tsens$MENA[i], 3), " | pop=", fmt(tsens$pop[i], 3),
                                    " | pib=", fmt(tsens$pib[i], 3), " | pib2=", fmt(tsens$pib2[i], 3))
say("Pioneiros: ", paste(dados$pais[dados$adotou_ate_1997 == 1], collapse = ", "))
say("Sem Israel: MENA nao tem nenhum adotante -> separacao completa; convergiu = ", sens[["Sem Israel"]]$converged)
ptab <- tsens
ptab$MENA <- ifelse(is.na(ptab$MENA), "---", ifelse(abs(ptab$MENA) > 10, paste0(br(ptab$MENA), "$^\\dagger$"), br(ptab$MENA, 3)))
tab_tex(data.frame(Ajuste = ptab$Ajuste, n = ptab$n, MENA = ptab$MENA, `log pop.` = br(ptab$pop, 3),
                   `log PIB (c)` = br(ptab$pib, 3), `log PIB (c)$^2$` = br(ptab$pib2, 3), check.names = FALSE),
        "sensibilidade.tex", "lrrrrr", 1)
say("Separacao: proporcao adotantes MENA = ", sum(dados$metas[dados$mena == 1]), "/", sum(dados$mena))

# Predições: países mal classificados
mal <- dados[(mu >= 0.5) != (y == 1), c("pais", "metas")]
mal$mu <- mu[(mu >= 0.5) != (y == 1)]
mal <- mal[order(-abs(mal$metas - mal$mu)), ]
say("\n# Mal classificados (corte 0,5): ", nrow(mal))
for (i in seq_len(nrow(mal))) say(mal$pais[i], " | metas=", mal$metas[i], " | mu=", fmt(mal$mu[i], 3))

# Tabela de previsões para alguns países conhecidos
alvo <- c("Brazil", "Chile", "Mexico", "United States", "Switzerland", "China", "India", "Israel", "Uganda", "Saudi Arabia")
pv <- dados[dados$pais %in% alvo, c("pais", "metas")]; pv$mu <- mu[dados$pais %in% alvo]
say("\n# Previsoes selecionadas"); for (i in seq_len(nrow(pv))) say(pv$pais[i], " | ", pv$metas[i], " | ", fmt(pv$mu[i], 3))

# Comparação final dos modelos-chave
chave <- list("Script original (7 reg. + pop + PIB)" = mA, "+ PIB² (7 regiões)" = mQ,
              "Agrupamento do script (4 grupos)" = mAg, "3 grupos" = m3, "Final: MENA + pop + PIB + PIB²" = mf)
say("\n# Modelos-chave")
for (k in names(chave)) { m <- chave[[k]]
  say(k, " | p=", length(coef(m)), " | D=", fmt(deviance(m)), " | AIC=", fmt(AIC(m)), " | BIC=", fmt(BIC(m)),
      " | AUC=", fmt(as.numeric(auc(roc(y, fitted(m), quiet = TRUE))), 3)) }

close(out)
cat("Pronto: figuras/, tabelas/ e resultados/numeros.txt gerados.\n")
