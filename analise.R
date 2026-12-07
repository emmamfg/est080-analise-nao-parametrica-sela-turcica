####################################
### EST080 - Estatística Não Paramétrica
### Trabalho Prático - Análise de Dados Longitudinais (Dentes.csv)
### Script Completo (Aulas 05 e 07A - Profa. Ilka Afonso Reis)
####################################

## 1. Carregamento dos pacotes
if(!require(agricolae)){install.packages("agricolae"); require(agricolae)}  # Friedman e Conover (post-hoc)
if(!require(ggplot2)){install.packages("ggplot2"); require(ggplot2)}        # Gráficos

## 2. Leitura e preparação dos dados (formato longo)
dados <- read.csv("Dentes.csv", sep = ";", dec = ",")

dados$SUJEITO <- factor(dados$SUJEITO)
dados$SEXO    <- factor(dados$SEXO, levels = c("F", "M"), labels = c("Feminino", "Masculino"))
dados$IDADE   <- factor(dados$IDADE, levels = c("d8", "d10", "d12", "d14"),
                        labels = c("8 anos", "10 anos", "12 anos", "14 anos"))

str(dados)
head(dados)

####################################
### 3. Análise Descritiva e Gráficos Iniciais
####################################

## Resumo por Sexo e Idade (mediana e quartis)
aggregate(DISTANCIA ~ SEXO + IDADE, data = dados, FUN = function(x) {
  c(n = length(x),
    Mediana = median(x),
    Q1 = quantile(x, 0.25, names = FALSE),
    Q3 = quantile(x, 0.75, names = FALSE),
    IIQ = IQR(x))
})

## Gráfico de pontos com jitter por Sexo e Idade (estilo Aula 07A)
p <- ggplot(dados, aes(x = IDADE, y = DISTANCIA))
p1 <- p + geom_jitter(aes(shape = SEXO, color = SEXO),
                      width = 0.15, height = 0.01, size = 2.5) +
  facet_wrap(~ SEXO) +
  ylab("Distância (mm)") +
  xlab("Idade") +
  scale_shape_manual(values = c(16, 17)) +
  scale_color_manual(values = c("orange2", "#56B4E9")) +
  theme_bw()
print(p1)

## Boxplot comparativo por Idade e Sexo (estilo Aula 05)
boxplot(DISTANCIA ~ SEXO * IDADE, data = dados,
        col = c("orange2", "#56B4E9"),
        ylab = "Distância (mm)",
        xlab = "Sexo e Idade")

####################################
### 4. PERGUNTA 1: Evolução ao longo das idades por sexo
### Teste de Friedman e Pós-teste de Conover (Aula 07A)
####################################

## --- A) Sexo Feminino ---
dados_F <- droplevels(subset(dados, SEXO == "Feminino"))

friedman.test(DISTANCIA ~ IDADE | SUJEITO, data = dados_F)

saida_F <- with(dados_F, friedman(SUJEITO, IDADE, DISTANCIA,
                                  alpha = 0.05, group = TRUE,
                                  console = TRUE))

plot(saida_F, variation = "IQR",
     ylab = "Distância (mm)", xlab = "Idade - Sexo Feminino",
     main = "Medianas e IIQ - Meninas")

## --- B) Sexo Masculino ---
dados_M <- droplevels(subset(dados, SEXO == "Masculino"))

friedman.test(DISTANCIA ~ IDADE | SUJEITO, data = dados_M)

saida_M <- with(dados_M, friedman(SUJEITO, IDADE, DISTANCIA,
                                  alpha = 0.05, group = TRUE,
                                  console = TRUE))

plot(saida_M, variation = "IQR",
     ylab = "Distância (mm)", xlab = "Idade - Sexo Masculino",
     main = "Medianas e IIQ - Meninos")

####################################
### 5. PERGUNTA 2: Comparação entre sexos em cada idade
### Teste da Soma de Postos de Mann-Whitney (Aula 05)
####################################

dados_8  <- droplevels(subset(dados, IDADE == "8 anos"))
dados_10 <- droplevels(subset(dados, IDADE == "10 anos"))
dados_12 <- droplevels(subset(dados, IDADE == "12 anos"))
dados_14 <- droplevels(subset(dados, IDADE == "14 anos"))

wilcox.test(DISTANCIA ~ SEXO, data = dados_8,  conf.int = TRUE)
wilcox.test(DISTANCIA ~ SEXO, data = dados_10, conf.int = TRUE)
wilcox.test(DISTANCIA ~ SEXO, data = dados_12, conf.int = TRUE)
wilcox.test(DISTANCIA ~ SEXO, data = dados_14, conf.int = TRUE)

## Ajuste dos 4 valores-p para múltiplas comparações (Holm e Bonferroni)
p_brutos <- c(
  wilcox.test(DISTANCIA ~ SEXO, data = dados_8)$p.value,
  wilcox.test(DISTANCIA ~ SEXO, data = dados_10)$p.value,
  wilcox.test(DISTANCIA ~ SEXO, data = dados_12)$p.value,
  wilcox.test(DISTANCIA ~ SEXO, data = dados_14)$p.value
)

tabela_p <- data.frame(
  Idade = c("8 anos", "10 anos", "12 anos", "14 anos"),
  p_bruto = p_brutos,
  p_holm = p.adjust(p_brutos, method = "holm"),
  p_bonferroni = p.adjust(p_brutos, method = "bonferroni")
)
tabela_p

library(ggplot2)

# 1. Carregamento e preparação dos dados
dados <- read.csv("Dentes.csv", sep = ";", dec = ",")
dados$SEXO  <- factor(dados$SEXO, levels = c("F", "M"), labels = c("Feminino", "Masculino"))
dados$IDADE <- factor(dados$IDADE, levels = c("d8", "d10", "d12", "d14"),
                      labels = c("8 anos", "10 anos", "12 anos", "14 anos"))

# ==============================================================================
# FIGURA 1: Gráfico de dispersão com jitter da distância por idade e sexo
# ==============================================================================
fig1 <- ggplot(dados, aes(x = IDADE, y = DISTANCIA, color = SEXO, shape = SEXO)) +
  geom_jitter(width = 0.15, height = 0.01, size = 2.8, alpha = 0.85) +
  stat_summary(fun = median, geom = "crossbar", width = 0.45, linewidth = 0.6,
               show.legend = FALSE) +
  facet_wrap(~ SEXO) +
  labs(title = "Figura 1: Distribuição individual da distância por idade e sexo",
       subtitle = "Pontos representam as medições individuais; barras horizontais indicam a mediana",
       x = "Idade",
       y = "Distância (mm)",
       color = "Sexo",
       shape = "Sexo") +
  scale_shape_manual(values = c(16, 17)) +
  scale_color_manual(values = c("orange2", "#56B4E9")) +
  theme_bw(base_size = 12) +
  theme(legend.position = "none",
        strip.background = element_rect(fill = "grey92"),
        strip.text = element_text(face = "bold"))

print(fig1)
ggsave("Figura1_Dispersao_Jitter.png", plot = fig1, width = 8, height = 4.5, dpi = 300)

# ==============================================================================
# FIGURA 2: Boxplots comparativos da distância entre os sexos ao longo das idades
# ==============================================================================
fig2 <- ggplot(dados, aes(x = IDADE, y = DISTANCIA, fill = SEXO)) +
  geom_boxplot(width = 0.6, position = position_dodge(width = 0.72), alpha = 0.85,
               outlier.shape = 21, outlier.size = 2.2) +
  labs(title = "Figura 2: Boxplots comparativos da distância entre os sexos por idade",
       x = "Idade",
       y = "Distância (mm)",
       fill = "Sexo") +
  scale_fill_manual(values = c("orange2", "#56B4E9")) +
  theme_bw(base_size = 12) +
  theme(legend.position = "top",
        legend.title = element_text(face = "bold"))

print(fig2)
ggsave("Figura2_Boxplots_Comparativos.png", plot = fig2, width = 8, height = 4.8, dpi = 300)

library(agricolae)
library(ggplot2)

# 1. Carregamento e preparação dos dados
dados <- read.csv("Dentes.csv", sep = ";", dec = ",")
dados$SUJEITO <- factor(dados$SUJEITO)
dados$SEXO    <- factor(dados$SEXO, levels = c("F", "M"), labels = c("Feminino", "Masculino"))
dados$IDADE   <- factor(dados$IDADE, levels = c("d8", "d10", "d12", "d14"),
                        labels = c("8 anos", "10 anos", "12 anos", "14 anos"))

# Função auxiliar para montar o gráfico de Medianas + IIQ + Letras de Conover em ordem cronológica
gerar_grafico_conover <- function(df_sub, cor_grupo, titulo_fig, nome_arquivo) {
  # Executa o teste de Friedman + Conover do pacote agricolae
  saida <- with(df_sub, friedman(SUJEITO, IDADE, DISTANCIA,
                                 alpha = 0.05, group = TRUE, console = FALSE))
  
  # Extrai medianas, quartis (Q25 e Q75) e as letras de agrupamento do agricolae
  resumo <- data.frame(
    IDADE   = factor(rownames(saida$means), levels = levels(df_sub$IDADE)),
    Mediana = saida$means$Q50,
    Q1      = saida$means$Q25,
    Q3      = saida$means$Q75
  )
  
  grupos <- data.frame(
    IDADE = rownames(saida$groups),
    Letra = saida$groups$groups
  )
  
  df_plot <- merge(resumo, grupos, by = "IDADE")
  
  # Cria o gráfico no mesmo padrão visual das Figuras 1 e 2
  fig <- ggplot(df_plot, aes(x = IDADE, y = Mediana)) +
    geom_errorbar(aes(ymin = Q1, ymax = Q3), width = 0.14, linewidth = 0.9, color = cor_grupo) +
    geom_point(size = 3.5, color = cor_grupo) +
    geom_text(aes(y = Q3, label = Letra), vjust = -0.7, size = 4.5, fontface = "bold", color = "black") +
    scale_y_continuous(limits = c(18, 31), breaks = seq(18, 30, 2)) +
    labs(title = titulo_fig,
         subtitle = "Pontos indicam a mediana; barras verticais representam o intervalo interquartílico (Q1 a Q3).\nIdades com letras distintas diferem significativamente entre si (pós-teste de Conover, α = 0,05).",
         x = "Idade",
         y = "Distância (mm)") +
    theme_bw(base_size = 12)
  
  print(fig)
  ggsave(nome_arquivo, plot = fig, width = 7.5, height = 4.5, dpi = 300)
}

# ==============================================================================
# FIGURA 3: Medianas e IIQ com agrupamento de Conover - Sexo Feminino
# ==============================================================================
dados_F <- droplevels(subset(dados, SEXO == "Feminino"))
gerar_grafico_conover(
  df_sub       = dados_F,
  cor_grupo    = "orange2",
  titulo_fig   = "Figura 3: Medianas e IIQ com agrupamento de Conover — Sexo Feminino",
  nome_arquivo = "Figura3_Conover_Feminino.png"
)

# ==============================================================================
# FIGURA 4: Medianas e IIQ com agrupamento de Conover - Sexo Masculino
# ==============================================================================
dados_M <- droplevels(subset(dados, SEXO == "Masculino"))
gerar_grafico_conover(
  df_sub       = dados_M,
  cor_grupo    = "#56B4E9",
  titulo_fig   = "Figura 4: Medianas e IIQ com agrupamento de Conover — Sexo Masculino",
  nome_arquivo = "Figura4_Conover_Masculino.png"
)