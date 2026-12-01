# =============================================================================
# Renda relativa, composição racial e horas de trabalho doméstico
# PNAD Contínua 2022 (5ª visita) - versão final, enxuta
#
# Modelo (MQO ponderado com o desenho amostral), estimado separadamente para
# as horas domésticas das ESPOSAS e dos MARIDOS:
#
#   horas ~ composição racial x anos de estudo (da própria pessoa)
#         + idade + diferença de idade
#         + participação do marido na renda + o quadrado + renda do casal
#         + crianças por faixa etária
#         + horas de trabalho pago, desocupado e fora da força (dos dois)
#         + urbano + região
#
# Referências: Bittman et al. (2003) para a renda relativa;
# Tomás & Silveira (2025) para a composição racial e a interação com o estudo.
#
# Saídas (pasta trabalho_domestico_pnadc/):
#   graficos_final/grafico_horas_por_renda_2022.png
#   graficos_final/grafico_diferenca_vs_casal_branco_esposas_2022.png
#   graficos_final/grafico_horas_por_estudo_esposas_2022.png
#   resultados_final/resultados_modelos_2022.txt
#   boxplots_final/  (7 boxplots descritivos + estatisticas_boxplots_2022.txt)
#   graficos_slides/ (os gráficos da apresentação, sem título, no tamanho dos slides)
# =============================================================================


# ---- 1. Pacotes e parâmetros -------------------------------------------------
pacotes <- c("PNADcIBGE", "dplyr", "tidyr", "ggplot2", "scales", "survey")
novos <- pacotes[!pacotes %in% rownames(installed.packages())]
if (length(novos) > 0) install.packages(novos)

library(PNADcIBGE)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(survey)

ano       <- 2022
idade_min <- 20
idade_max <- 64

pasta_projeto    <- "trabalho_domestico_pnadc"
pasta_dados      <- file.path(pasta_projeto, "dados")
pasta_graficos   <- file.path(pasta_projeto, "graficos_final")
pasta_resultados <- file.path(pasta_projeto, "resultados_final")
pasta_boxplots   <- file.path(pasta_projeto, "boxplots_final")
for (p in c(pasta_dados, pasta_graficos, pasta_resultados, pasta_boxplots)) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

options(survey.lonely.psu = "adjust")


# ---- 2. Dados ----------------------------------------------------------------
variaveis <- c("UF", "UPA", "Estrato", "V1008", "V1014", "V1022", "V1032",
               "V2003", "V2005", "V2007", "V2009", "V2010", "VD3005",
               "VD4001", "VD4002", "VD4019", "VD4031", "V4121B")

# Reaproveita o arquivo baixado pelos scripts anteriores, se existir
arquivo_rds <- file.path(pasta_dados, paste0("pnadc_visita5_", ano, "_racial.rds"))
if (file.exists(arquivo_rds)) {
  pnad <- readRDS(arquivo_rds)
} else {
  pnad <- get_pnadc(year = ano, interview = 5, vars = variaveis,
                    design = FALSE, labels = FALSE, savedir = pasta_dados)
  saveRDS(pnad, arquivo_rds)
}

pnad <- pnad %>%
  mutate(across(c(V1022, V1032, V2005, V2007, V2009, V2010, VD3005, VD4001,
                  VD4002, VD4019, VD4031, V4121B), as.numeric),
         id_dom = paste(UPA, V1008, V1014, sep = "_"))


# ---- 3. Base de casais -------------------------------------------------------
# Crianças no domicílio, por faixa etária
criancas <- pnad %>%
  group_by(id_dom) %>%
  summarise(criancas_0a1   = sum(V2009 <= 1),
            criancas_2a4   = sum(V2009 >= 2  & V2009 <= 4),
            criancas_5a9   = sum(V2009 >= 5  & V2009 <= 9),
            criancas_10a14 = sum(V2009 >= 10 & V2009 <= 14),
            .groups = "drop")

# Responsável e cônjuge (V2005 = 1 e 2)
pessoas <- pnad %>%
  filter(V2005 %in% c(1, 2)) %>%
  mutate(sexo       = ifelse(V2007 == 1, "h", "m"),
         renda      = ifelse(is.na(VD4019), 0, VD4019),   # renda do trabalho
         horas_dom  = ifelse(is.na(V4121B), 0, V4121B),   # afazeres/cuidados
         horas_trab = ifelse(is.na(VD4031), 0, VD4031),   # trabalho pago
         estudo     = VD3005,                             # anos de estudo
         desocupado = as.integer(!is.na(VD4002) & VD4002 == 2),
         fora_ft    = as.integer(!is.na(VD4001) & VD4001 == 2),
         raca       = case_when(V2010 == 1 ~ "Branca",
                                V2010 == 4 ~ "Parda",
                                V2010 == 2 ~ "Preta"))     # demais = NA

# Domicílios com exatamente um casal de homem e mulher
ids_casais <- pessoas %>%
  group_by(id_dom) %>%
  summarise(ok = n() == 2 & sum(sexo == "m") == 1 & any(V2005 == 2),
            .groups = "drop") %>%
  filter(ok) %>%
  pull(id_dom)

# Composição racial do casal (referência: homem branco + mulher branca)
masc <- c(Branca = "branco", Parda = "pardo", Preta = "preto")
fem  <- c(Branca = "branca", Parda = "parda", Preta = "preta")
rotulo_comp <- function(rh, rm) {
  paste0("Homem ", unname(masc[rh]), " + mulher ", unname(fem[rm]))
}
niveis_comp <- rotulo_comp(
  c("Branca", "Parda", "Preta", "Branca", "Branca", "Parda", "Parda", "Preta", "Preta"),
  c("Branca", "Parda", "Preta", "Parda",  "Preta",  "Branca", "Preta", "Branca", "Parda"))

regioes <- c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")

casais <- pessoas %>%
  filter(id_dom %in% ids_casais) %>%
  select(id_dom, UF, UPA, Estrato, V1022, sexo, idade = V2009, renda, horas_dom,
         horas_trab, estudo, desocupado, fora_ft, raca, peso = V1032) %>%
  pivot_wider(names_from = sexo,
              values_from = c(idade, renda, horas_dom, horas_trab, estudo,
                              desocupado, fora_ft, raca, peso)) %>%
  filter(between(idade_m, idade_min, idade_max),
         between(idade_h, idade_min, idade_max),
         renda_m + renda_h > 0,
         !is.na(estudo_m), !is.na(estudo_h),
         !is.na(raca_m), !is.na(raca_h)) %>%
  left_join(criancas, by = "id_dom") %>%
  mutate(composicao  = factor(rotulo_comp(raca_h, raca_m), levels = niveis_comp),
         s_marido    = renda_h / (renda_m + renda_h),   # participação dele na renda
         renda_total = (renda_m + renda_h) / 1000,      # R$ mil por mês
         dif_idade   = idade_h - idade_m,
         urbano      = as.integer(V1022 == 1),
         regiao      = factor(regioes[as.integer(substr(as.character(UF), 1, 1))],
                              levels = c("Sudeste", "Norte", "Nordeste", "Sul",
                                         "Centro-Oeste")),   # referência: Sudeste
         peso        = peso_m)                           # peso do domicílio

cat("Casais na amostra:", format(nrow(casais), big.mark = "."), "\n")


# ---- 4. Modelos --------------------------------------------------------------
desenho <- svydesign(ids = ~UPA, strata = ~Estrato, weights = ~peso,
                     data = casais, nest = TRUE)

formula_modelo <- function(sx) {
  as.formula(paste0(
    "horas_dom_", sx, " ~ composicao * estudo_", sx,
    " + idade_", sx, " + dif_idade",
    " + s_marido + I(s_marido^2) + renda_total",
    " + criancas_0a1 + criancas_2a4 + criancas_5a9 + criancas_10a14",
    " + horas_trab_h + horas_trab_m + desocupado_h + fora_ft_h",
    " + desocupado_m + fora_ft_m + urbano + regiao"))
}

modelos <- list(
  Esposas = svyglm(formula_modelo("m"), design = desenho),
  Maridos = svyglm(formula_modelo("h"), design = desenho)
)


# ---- 5. Funções de previsão --------------------------------------------------
# Matriz do modelo para todos os casais, com algumas variáveis alteradas
matriz_modelo <- function(m, muda) {
  nd <- casais
  for (v in names(muda)) nd[[v]] <- muda[[v]]
  nd$composicao <- factor(as.character(nd$composicao), levels = niveis_comp)
  tt <- delete.response(terms(m))
  mf <- model.frame(tt, nd, xlev = m$xlevels)
  X  <- model.matrix(tt, mf, contrasts.arg = m$contrasts)
  X[, names(coef(m)), drop = FALSE]
}

# Média ponderada da previsão (ou da diferença entre duas previsões), com IC 95%
media_prevista <- function(m, X) {
  d   <- colSums(casais$peso * X) / sum(casais$peso)
  est <- sum(d * coef(m))
  ep  <- sqrt(drop(t(d) %*% vcov(m) %*% d))
  c(valor = est, ic95_inf = est - 1.96 * ep, ic95_sup = est + 1.96 * ep)
}

num_br     <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
cores_conj <- c(Esposas = "#B5532F", Maridos = "#1F4E79")
fonte      <- paste0("Fonte: IBGE, PNAD Contínua (5ª visita), ", ano,
                     ". MQO ponderado com o desenho amostral; faixas: IC de 95%.")

# Quebra textos longos em linhas, para não ficarem cortados na imagem.
# n = número máximo de caracteres por linha; quebras já escritas (\n) ficam.
quebrar <- function(txt, n) {
  if (is.null(txt)) return(NULL)
  linhas <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  paste(vapply(linhas, function(l) paste(strwrap(l, width = n), collapse = "\n"), ""),
        collapse = "\n")
}

# Salva o gráfico ajustando título, subtítulo e nota à largura da imagem
# (caracteres por polegada aproximados para cada tamanho de fonte usado).
salvar_grafico <- function(g, arquivo, largura, altura) {
  lb <- g$labels
  g  <- g + labs(title    = quebrar(lb$title,    floor(largura * 8.5)),
                 subtitle = quebrar(lb$subtitle, floor(largura * 11)),
                 caption  = quebrar(lb$caption,  floor(largura * 12.5)))
  print(g)
  ggsave(arquivo, g, width = largura, height = altura, dpi = 300, bg = "white")
}


# ---- 6. Gráfico 1: horas de esposas e maridos pela renda relativa ------------
# Margens preditivas: para cada participação do marido na renda, prevê as
# horas de todos os casais com aquele valor e tira a média ponderada.
grade_s <- seq(0, 1, by = 0.02)

prev_renda <- bind_rows(lapply(names(modelos), function(conj) {
  m <- modelos[[conj]]
  bind_rows(lapply(grade_s, function(v) {
    data.frame(conjuge = conj, s_marido = v,
               t(media_prevista(m, matriz_modelo(m, list(s_marido = v)))))
  }))
}))

# Ponto em que as horas das esposas são mínimas: -b1 / (2 * b2)
b_esp <- coef(modelos$Esposas)
s_min <- unname(-b_esp["s_marido"] / (2 * b_esp["I(s_marido^2)"]))

pontos <- bind_rows(
  prev_renda %>% filter(round(s_marido, 2) %in% c(0, 1)),
  bind_rows(lapply(names(modelos), function(conj) {
    m <- modelos[[conj]]
    data.frame(conjuge = conj, s_marido = s_min,
               t(media_prevista(m, matriz_modelo(m, list(s_marido = s_min)))))
  })))

grafico_renda <- ggplot(prev_renda, aes(x = s_marido, y = valor,
                                        colour = conjuge, fill = conjuge)) +
  geom_vline(xintercept = s_min, linetype = "dotted", colour = "grey60") +
  geom_ribbon(aes(ymin = ic95_inf, ymax = ic95_sup), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1.3) +
  geom_point(data = pontos, size = 3, show.legend = FALSE) +
  geom_text(data = pontos, aes(label = num_br(valor)), vjust = -1, size = 4,
            fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(NULL, values = cores_conj) +
  scale_fill_manual(NULL, values = cores_conj) +
  scale_x_continuous("Participação do MARIDO na renda do trabalho do casal",
                     labels = percent_format(decimal.mark = ","),
                     breaks = seq(0, 1, 0.1), expand = expansion(mult = 0.02)) +
  scale_y_continuous("Horas semanais previstas de\nafazeres domésticos e/ou cuidados",
                     limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Horas domésticas previstas de esposas e maridos, por renda relativa",
       subtitle = paste0("Controlando composição racial, escolaridade, crianças, ",
                         "horas de trabalho, região e demais características, ", ano),
       caption = paste(fonte, "Médias das previsões entre os casais.")) +
  theme_classic(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(colour = "grey35", size = 11),
        plot.caption = element_text(colour = "grey45", size = 10, hjust = 0),
        plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top", legend.justification = "left",
        plot.margin = margin(15, 20, 10, 15))

salvar_grafico(grafico_renda,
               file.path(pasta_graficos, paste0("grafico_horas_por_renda_", ano, ".png")),
               largura = 11, altura = 6.5)


# ---- 7. Gráfico 2: diferença em relação ao casal branco, por escolaridade ----
# Para cada composição e cada ano de estudo da esposa: horas previstas com
# aquela composição menos horas previstas no casal branco (mesmos casais,
# mesma escolaridade), com o IC 95% da diferença.
dif_estudo <- bind_rows(lapply(niveis_comp[-1], function(cp) {
  bind_rows(lapply(0:16, function(e) {
    m  <- modelos$Esposas
    X1 <- matriz_modelo(m, list(composicao = cp,             estudo_m = e))
    X0 <- matriz_modelo(m, list(composicao = niveis_comp[1], estudo_m = e))
    data.frame(composicao = cp, estudo = e, t(media_prevista(m, X1 - X0)))
  }))
})) %>%
  mutate(composicao    = factor(composicao, levels = niveis_comp[-1]),
         significativo = ic95_inf > 0 | ic95_sup < 0)

# Função para poder desenhar todas as composições ou só algumas (slides)
fazer_grafico_diferenca <- function(dados, ncol = 3) {
  ggplot(dados, aes(x = estudo, y = valor)) +
    geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.6) +
    geom_ribbon(aes(ymin = ic95_inf, ymax = ic95_sup),
                fill = cores_conj[["Esposas"]], alpha = 0.18) +
    geom_line(colour = cores_conj[["Esposas"]], linewidth = 1.1) +
    geom_point(data = filter(dados, significativo),
               colour = cores_conj[["Esposas"]], size = 1.6) +
    facet_wrap(~ composicao, ncol = ncol) +
    scale_x_continuous("Anos de estudo da esposa", breaks = c(0, 4, 8, 11, 15)) +
    labs(y = "Diferença de horas semanais da esposa\nem relação ao casal homem branco + mulher branca",
         title = "Diferença nas horas domésticas da esposa em relação ao casal branco, por escolaridade",
         subtitle = paste0("Acima de 0: mais horas que no casal branco. Pontos: diferença ",
                           "significativa a 5% (a faixa não cruza o 0), ", ano),
         caption = paste0("Fonte: IBGE, PNAD Contínua (5ª visita), ", ano,
                          ". MQO ponderado com o desenho amostral. Faixas: IC de 95% da ",
                          "diferença; demais características mantidas.")) +
    theme_bw(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 15),
          plot.subtitle = element_text(colour = "grey35", size = 11),
          plot.caption = element_text(colour = "grey45", size = 9.5, hjust = 0),
          plot.title.position = "plot", plot.caption.position = "plot",
          strip.background = element_rect(fill = "grey95"),
          panel.grid.minor = element_blank())
}

grafico_diferenca <- fazer_grafico_diferenca(dif_estudo)

salvar_grafico(grafico_diferenca,
               file.path(pasta_graficos,
                         paste0("grafico_diferenca_vs_casal_branco_esposas_", ano, ".png")),
               largura = 12, altura = 9)


# ---- 7b. Gráfico 3: efeito do estudo sobre as horas da própria esposa -------
# Aqui não se compara com o casal branco: mede-se quanto as horas previstas
# da esposa mudam a cada ano de estudo dentro de cada composição racial.
# Inclinação = coeficiente de estudo_m (casal branco) + interação da
# composição; o erro-padrão usa a variância conjunta dos dois coeficientes.
inclinacoes <- bind_rows(lapply(niveis_comp, function(cp) {
  m <- modelos$Esposas
  w <- setNames(rep(0, length(coef(m))), names(coef(m)))
  w["estudo_m"] <- 1
  termo <- paste0("composicao", cp, ":estudo_m")
  if (termo %in% names(w)) w[termo] <- 1          # casal branco: só estudo_m
  est <- sum(w * coef(m))
  ep  <- sqrt(drop(t(w) %*% vcov(m) %*% w))
  data.frame(composicao = cp, horas_por_ano_estudo = est, erro_padrao = ep,
             ic95_inf = est - 1.96 * ep, ic95_sup = est + 1.96 * ep,
             p_valor = 2 * pnorm(-abs(est / ep)))
}))

# Horas previstas (médias entre os casais) por anos de estudo da esposa
# Ordem dos painéis: cada linha é uma raça da esposa (branca, parda, preta)
# e cada coluna, uma raça do marido (branco, pardo, preto)
racas       <- c("Branca", "Parda", "Preta")
comp_estudo <- rotulo_comp(rep(racas, times = 3), rep(racas, each = 3))
prev_estudo <- bind_rows(lapply(comp_estudo, function(cp) {
  bind_rows(lapply(0:16, function(e) {
    m <- modelos$Esposas
    data.frame(composicao = cp, estudo = e,
               t(media_prevista(m, matriz_modelo(m, list(composicao = cp, estudo_m = e)))))
  }))
})) %>%
  mutate(composicao = factor(composicao, levels = comp_estudo))

rotulos_incl <- inclinacoes %>%
  filter(composicao %in% comp_estudo) %>%
  mutate(composicao = factor(composicao, levels = comp_estudo),
         rotulo = paste0(ifelse(horas_por_ano_estudo > 0, "+", ""),
                         num_br(horas_por_ano_estudo, 2), " h por ano de estudo\n",
                         ifelse(p_valor < 0.001, "p < 0,001",
                                paste0("p = ", num_br(p_valor, 3)))))

grafico_estudo <- ggplot(prev_estudo, aes(x = estudo, y = valor)) +
  geom_ribbon(aes(ymin = ic95_inf, ymax = ic95_sup),
              fill = cores_conj[["Esposas"]], alpha = 0.18) +
  geom_line(colour = cores_conj[["Esposas"]], linewidth = 1.2) +
  geom_text(data = rotulos_incl, aes(x = 0, y = Inf, label = rotulo),
            hjust = 0, vjust = 1.3, size = 3.6, colour = "grey20", lineheight = 0.95) +
  facet_wrap(~ composicao, ncol = 3) +
  scale_x_continuous("Anos de estudo da esposa", breaks = c(0, 4, 8, 11, 15)) +
  scale_y_continuous("Horas semanais previstas de\nafazeres domésticos e/ou cuidados",
                     limits = c(0, NA), expand = expansion(mult = c(0, 0.3))) +
  labs(title = "Horas domésticas previstas da esposa por anos de estudo",
       subtitle = paste0("Por composição racial do casal; demais características mantidas, ", ano),
       caption = paste(fonte, "Médias das previsões entre os casais.")) +
  theme_bw(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(colour = "grey35", size = 11),
        plot.caption = element_text(colour = "grey45", size = 9.5, hjust = 0),
        plot.title.position = "plot", plot.caption.position = "plot",
        strip.background = element_rect(fill = "grey95"),
        panel.grid.minor = element_blank())

salvar_grafico(grafico_estudo,
               file.path(pasta_graficos, paste0("grafico_horas_por_estudo_esposas_", ano, ".png")),
               largura = 12, altura = 10)


# ---- 8. Boxplots descritivos -------------------------------------------------
# Distribuição das horas domésticas observadas (sem modelo), ponderada pelo
# peso amostral. Como os pesos não entram no geom_boxplot padrão, os
# quantis ponderados são calculados antes e desenhados diretamente:
#   caixa = do 25º ao 75º percentil (Q1 a Q3); linha = mediana;
#   hastes = limites inferior e superior, como no boxplot tradicional:
#     vão até o menor e o maior valor observado dentro de
#     Q1 - 1,5 x IQR e Q3 + 1,5 x IQR (IQR = Q3 - Q1);
#   valores além dos limites (outliers) não são desenhados, porque seriam
#   milhares de pontos; a % de pessoas acima do limite superior fica no TXT;
#   losango = média.
q_pond <- function(x, w, p) {
  o  <- order(x)
  cw <- cumsum(w[o]) / sum(w)
  sapply(p, function(pp) x[o][which(cw >= pp)[1]])
}

resumo_box <- function(dados, ...) {
  dados %>%
    group_by(...) %>%
    summarise(pessoas_na_amostra = n(),
              p25 = q_pond(horas, peso, 0.25),
              p50 = q_pond(horas, peso, 0.50),
              p75 = q_pond(horas, peso, 0.75),
              lim_inf = min(horas[horas >= p25 - 1.5 * (p75 - p25)]),
              lim_sup = max(horas[horas <= p75 + 1.5 * (p75 - p25)]),
              pct_acima_lim_sup = round(100 * weighted.mean(horas > lim_sup, peso), 1),
              media = weighted.mean(horas, peso), .groups = "drop")
}

rotulo_raca <- c(Branca = "Branco(a)", Parda = "Pardo(a)", Preta = "Preto(a)")

# Uma linha por pessoa (esposa ou marido)
pessoas_box <- bind_rows(
  casais %>% transmute(sexo = "Esposas", horas = horas_dom_m, horas_trab = horas_trab_m,
                       raca = raca_m, estudo = estudo_m, composicao, s_marido, peso),
  casais %>% transmute(sexo = "Maridos", horas = horas_dom_h, horas_trab = horas_trab_h,
                       raca = raca_h, estudo = estudo_h, composicao, s_marido, peso)) %>%
  mutate(sexo   = factor(sexo, levels = c("Esposas", "Maridos")),
         raca   = factor(unname(rotulo_raca[raca]), levels = unname(rotulo_raca)),
         faixa_estudo = cut(estudo, breaks = c(-Inf, 4, 8, 11, 15, Inf),
                            labels = c("0 a 4", "5 a 8", "9 a 11", "12 a 15", "16 ou mais")),
         faixa_renda  = cut(s_marido, breaks = c(-Inf, 0.2, 0.4, 0.6, 0.8, Inf),
                            labels = c("Até 20%", "20 a 40%", "40 a 60%",
                                       "60 a 80%", "Mais de 80%")))

legenda_box <- paste0("Caixa: 25º a 75º percentil; linha: mediana; hastes: limites inferior e ",
                      "superior (até 1,5 x a altura da caixa);\nlosango: média. Valores além ",
                      "dos limites não exibidos. Ponderado pelo peso amostral.")

grafico_box <- function(res, xvar, xlab, titulo, subtitulo, horizontal = FALSE,
                        ylab = "Horas semanais de afazeres\ndomésticos e/ou cuidados") {
  dodge <- position_dodge(width = 0.8)
  g <- ggplot(res, aes(x = .data[[xvar]], fill = sexo, group = interaction(.data[[xvar]], sexo))) +
    # barras horizontais nas pontas das hastes (limites inferior e superior)
    geom_errorbar(aes(ymin = lim_inf, ymax = lim_sup), position = dodge, width = 0.3,
                  colour = "grey25", linewidth = 0.6) +
    geom_boxplot(aes(ymin = lim_inf, lower = p25, middle = p50, upper = p75, ymax = lim_sup),
                 stat = "identity", position = dodge, width = 0.7,
                 alpha = 0.85, colour = "grey25") +
    geom_point(aes(y = media), position = dodge, shape = 23, size = 2.4,
               fill = "white", colour = "grey15") +
    scale_fill_manual(NULL, values = cores_conj) +
    scale_y_continuous(ylab, breaks = seq(0, 120, 10)) +
    labs(x = xlab, title = titulo, subtitle = subtitulo,
         caption = paste0("Fonte: IBGE, PNAD Contínua (5ª visita), ", ano, ".\n",
                          legenda_box)) +
    theme_bw(base_size = 13) +
    theme(plot.title = element_text(face = "bold", size = 15),
          plot.subtitle = element_text(colour = "grey35", size = 11),
          plot.caption = element_text(colour = "grey45", size = 9.5, hjust = 0),
          plot.title.position = "plot", plot.caption.position = "plot",
          legend.position = "top", legend.justification = "left",
          panel.grid.minor = element_blank())
  # Na horizontal, inverte a legenda para seguir a ordem das barras (de cima para baixo)
  if (horizontal) g <- g + coord_flip() + scale_x_discrete(limits = rev) +
    guides(fill = guide_legend(reverse = TRUE))
  g
}

salvar_box <- function(g, nome, largura = 10, altura = 6.5) {
  salvar_grafico(g, file.path(pasta_boxplots, paste0(nome, "_", ano, ".png")),
                 largura = largura, altura = altura)
}

box_sexo   <- resumo_box(pessoas_box, sexo)

# Trabalho doméstico e trabalho remunerado (mercado), lado a lado.
# Horas de trabalho remunerado = horas habituais em todos os trabalhos
# (VD4031); quem não trabalha entra com 0, como no modelo.
pessoas_trab <- bind_rows(
  pessoas_box %>% transmute(sexo, peso, horas,
                            tipo = "Trabalho doméstico\n(afazeres e cuidados)"),
  pessoas_box %>% transmute(sexo, peso, horas = horas_trab,
                            tipo = "Trabalho remunerado\n(mercado de trabalho)")) %>%
  mutate(tipo = factor(tipo, levels = unique(tipo)))
box_tipo   <- resumo_box(pessoas_trab, tipo, sexo)
box_raca   <- resumo_box(pessoas_box, sexo, raca)
box_comp   <- resumo_box(pessoas_box, sexo, composicao)
box_estudo <- resumo_box(pessoas_box, sexo, faixa_estudo)
box_renda  <- resumo_box(pessoas_box, sexo, faixa_renda)
# Mesmas faixas de renda relativa, mas com as horas de trabalho REMUNERADO
box_renda_trab <- resumo_box(pessoas_box %>% mutate(horas = horas_trab), sexo, faixa_renda)

salvar_box(grafico_box(box_sexo, "sexo", NULL,
                       "Horas domésticas de esposas e maridos",
                       paste("Casais heterossexuais de", idade_min, "a", idade_max, "anos,", ano)),
           "boxplot_1_sexo", largura = 7)

salvar_box(grafico_box(box_tipo, "tipo", NULL,
                       "Horas de trabalho doméstico e remunerado de esposas e maridos",
                       paste0("Casais heterossexuais de ", idade_min, " a ", idade_max, " anos, ",
                              ano, ". Trabalho remunerado: horas habituais em todos os ",
                              "trabalhos; 0 para quem não trabalha"),
                       ylab = "Horas semanais"),
           "boxplot_1b_sexo_domestico_e_remunerado", largura = 9)

salvar_box(grafico_box(box_raca, "raca", "Cor ou raça da própria pessoa",
                       "Horas domésticas por sexo e cor ou raça",
                       paste("Esposas e maridos, por cor ou raça da própria pessoa,", ano)),
           "boxplot_2_sexo_raca")

salvar_box(grafico_box(box_comp, "composicao", NULL,
                       "Horas domésticas por composição racial do casal",
                       paste("Esposas e maridos, pela combinação de cor ou raça do casal,", ano),
                       horizontal = TRUE),
           "boxplot_3_composicao_racial", largura = 10, altura = 8)

salvar_box(grafico_box(box_estudo, "faixa_estudo", "Anos de estudo da própria pessoa",
                       "Horas domésticas por sexo e escolaridade",
                       paste("Esposas e maridos, por faixa de anos de estudo,", ano)),
           "boxplot_4_sexo_escolaridade")

salvar_box(grafico_box(box_renda, "faixa_renda", "Participação do MARIDO na renda do trabalho do casal",
                       "Horas domésticas por sexo e renda relativa",
                       paste("Esposas e maridos, por faixa de participação do marido na renda,", ano)),
           "boxplot_5_sexo_renda_relativa")

salvar_box(grafico_box(box_renda_trab, "faixa_renda",
                       "Participação do MARIDO na renda do trabalho do casal",
                       "Horas de trabalho remunerado por sexo e renda relativa",
                       paste0("Esposas e maridos, por faixa de participação do marido na renda, ",
                              ano, ". Horas habituais em todos os trabalhos; 0 para quem não trabalha"),
                       ylab = "Horas semanais de\ntrabalho remunerado"),
           "boxplot_5b_sexo_renda_relativa_trabalho_remunerado")

capture.output({
  cat("Estatísticas dos boxplots (horas semanais, ponderadas pelo peso amostral)\n")
  cat("p25/p50/p75 = percentis (p50 = mediana); lim_inf/lim_sup = limites das hastes\n")
  cat("pct_acima_lim_sup = % de pessoas acima do limite superior (outliers)\n")
  for (nm in c("box_sexo", "box_tipo", "box_raca", "box_comp", "box_estudo", "box_renda",
               "box_renda_trab")) {
    cat("\n---", nm, "---\n")
    print(as.data.frame(get(nm) %>% mutate(media = round(media, 1))), row.names = FALSE)
  }
}, file = file.path(pasta_boxplots, paste0("estatisticas_boxplots_", ano, ".txt")))


# ---- 9. TXT com os resultados ------------------------------------------------
teste <- function(m, termos) signif(as.numeric(regTermTest(m, termos)$p), 4)

capture.output({
  cat("Resultados dos modelos - PNAD Contínua", ano, "(5ª visita)\n")
  cat("Casais na amostra:", nrow(casais), "| idades:", idade_min, "a", idade_max, "anos\n")
  cat("Referências: casal homem branco + mulher branca; região Sudeste\n")

  for (conj in names(modelos)) {
    m  <- modelos[[conj]]
    sx <- ifelse(conj == "Esposas", "m", "h")
    b  <- coef(m)
    cat("\n\n==========", conj, ": horas domésticas", ifelse(sx == "m", "da esposa", "do marido"),
        "==========\n")
    print(summary(m))

    cat("\n--- Testes de Wald conjuntos (p-valores) ---\n")
    cat("Renda relativa (s_marido e s_marido^2 juntos):",
        teste(m, ~ s_marido + I(s_marido^2)), "\n")
    cat("Composição racial (com as interações):",
        teste(m, c("composicao", paste0("composicao:estudo_", sx))), "\n")
    cat("Interação composição x anos de estudo:",
        teste(m, paste0("composicao:estudo_", sx)), "\n")
    cat("Ponto de virada da renda relativa (-b1 / 2b2):",
        round(-b["s_marido"] / (2 * b["I(s_marido^2)"]), 3), "\n")
  }

  cat("\n\n--- Gráfico 1: horas previstas por participação do marido na renda ---\n")
  print(pontos %>% mutate(across(where(is.numeric), ~ round(.x, 2))), row.names = FALSE)

  cat("\n--- Gráfico 2: diferença das esposas em relação ao casal branco ---\n")
  print(dif_estudo %>%
          filter(estudo %in% c(0, 4, 8, 11, 15, 16)) %>%
          mutate(across(c(valor, ic95_inf, ic95_sup), ~ round(.x, 2))),
        row.names = FALSE)

  cat("\n--- Gráfico 3: efeito de 1 ano de estudo nas horas da própria esposa ---\n")
  cat("(coeficiente de estudo_m + interação da composição; p = teste de que é zero)\n")
  print(inclinacoes %>%
          mutate(across(c(horas_por_ano_estudo, erro_padrao, ic95_inf, ic95_sup),
                        ~ round(.x, 3)),
                 p_valor = signif(p_valor, 3)),
        row.names = FALSE)
  cat("\nHoras previstas da esposa por anos de estudo:\n")
  print(prev_estudo %>%
          filter(estudo %in% c(0, 4, 8, 11, 15, 16)) %>%
          mutate(across(c(valor, ic95_inf, ic95_sup), ~ round(.x, 2))),
        row.names = FALSE)
}, file = file.path(pasta_resultados, paste0("resultados_modelos_", ano, ".txt")))

# ---- 10. Versões dos gráficos para os slides -------------------------------
# Os mesmos gráficos, sem título, subtítulo e nota (o slide tem título e
# fonte próprios), com letras maiores e no formato do espaço de cada slide.
pasta_slides <- file.path(pasta_projeto, "graficos_slides")
dir.create(pasta_slides, recursive = TRUE, showWarnings = FALSE)

para_slide <- function(g) {
  g + labs(title = NULL, subtitle = NULL, caption = NULL) +
    theme(axis.text    = element_text(size = 13),
          axis.title   = element_text(size = 14),
          legend.text  = element_text(size = 14),
          strip.text   = element_text(size = 13),
          plot.margin  = margin(10, 15, 10, 10))
}

salvar_slide <- function(g, nome, largura, altura) {
  ggsave(file.path(pasta_slides, paste0(nome, ".png")), para_slide(g),
         width = largura, height = altura, dpi = 300, bg = "white")
}

# Slide "o problema": trabalho doméstico e remunerado
salvar_slide(grafico_box(box_tipo, "tipo", NULL, NULL, NULL, ylab = "Horas semanais"),
             "slide_problema_domestico_e_remunerado", largura = 8.5, altura = 5)

# Slide "dados brutos": horas domésticas por renda relativa
salvar_slide(grafico_box(box_renda, "faixa_renda",
                         "Participação do MARIDO na renda do trabalho do casal", NULL, NULL),
             "slide_brutos_renda_relativa", largura = 9.2, altura = 5)

# Slide "resultado 1": curva das horas previstas pela renda relativa
salvar_slide(grafico_renda, "slide_resultado_renda", largura = 10.5, altura = 5)

# Slide "resultado 2": só as três composições discutidas na apresentação
tres_comp <- niveis_comp[c(2, 3, 4)]   # pardo + parda, preto + preta, branco + parda
salvar_slide(fazer_grafico_diferenca(
               dif_estudo %>% filter(composicao %in% tres_comp) %>%
                 mutate(composicao = factor(composicao, levels = tres_comp))) +
               labs(y = "Diferença em relação\nao casal branco (h)"),
             "slide_resultado_raca_3_composicoes", largura = 13, altura = 3.6)

# Slide "resultado 2": horas previstas da própria esposa por anos de estudo (todas as composições)
salvar_slide(grafico_estudo, "slide_horas_por_estudo_esposas", largura = 10, altura = 7.4)

# Apêndice: todas as composições
salvar_slide(grafico_diferenca, "slide_apendice_todas_composicoes", largura = 10, altura = 6.8)

cat("\nPronto. Arquivos salvos em:\n  ", normalizePath(pasta_graficos), "\n  ",
    normalizePath(pasta_resultados), "\n  ", normalizePath(pasta_slides), "\n")
