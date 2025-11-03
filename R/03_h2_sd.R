## _____ 03 - H3 - Os regenerantes do tratamento de seca irão apresentar estratégias mais aquisitivas de uso dos recursos durante a fase de recuperação comparado ao controle por meio dos ajustes positivos dos atributos funcionais (Conduntância epidérmica mínima (gmin), Área Foliar Específica (sla), Densidade de Estomâtos (SD) e Concentrações de Nutrientes (Nutrients))? _____ ##

##### _____ sd _____ #####

# 1. CONFIGURAÇÃO DO ARQUIVO DE TRABALHO
library(here)

library(openxlsx)

library(tidyverse)

# Importação dos dados de sla
sd_cax <- readxl::read_xlsx(here("data/cleaning//sd.xlsx"))

# Exploração da estrutura dos dados
str(sd_cax)



# 2. PROCESSAMENTOS DE DADOS
sd <- sd_cax %>% 
  select("code", "plot", "species", "leaf", "month", "year", "sd_20x", "sd_40x")

# Calcular a média da densidade de estomâtos por indivíduo para cada objetiva
sd_mean_time <- sd %>%
  group_by(plot, code, species, year, month) %>%
  summarise(
    mean_sd_40x = mean(sd_40x, na.rm = TRUE),
    mean_sd_20x = mean(sd_20x, na.rm = TRUE),
    .groups = "drop"
  )

# Explorar a estrutura dos dados calculados
glimpse(sd_mean_time)

# Definição correta dos valores e seus respectivos vetores
sd_mean_time$plot <- as.factor(sd_mean_time$plot)
sd_mean_time$year <- as.factor(sd_mean_time$year)

# Salvar dataset preparado
write.csv(sd_mean_time, here("data/processed/sd_mean.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")


# 3. VISUALIZAÇÃO EXPLORATÓRA DO SLA POR TRATAMENTO E ANO

library(viridis)

library(patchwork)

figure_sd_40x <- ggplot(sd_mean_time, aes(x = factor(year), y = mean_sd_40x, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~plot) + 
  scale_fill_viridis_d(option = "viridis") +
  labs(title = "SD by Treatment and Year (40x)",
       x = "Year",
       y = "SD (stomata/mm²)") +
  theme_classic() +
  theme(
    legend.position = "none",
    text = element_text(size = 12),
    axis.text = element_text(color = "black"),
    strip.background = element_blank()
  )

figure_sd_20x <- ggplot(sd_mean_time, aes(x = factor(year), y = mean_sd_20x, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~plot) +
  scale_fill_viridis_d(option = "viridis") +
  labs(title = "SD by Treatment and Year (20x)",
       x = "Year",
       y = "SD (stomata/mm²)") +
  theme_classic() +
  theme(
    legend.position = "none",
    text = element_text(size = 12),
    axis.text = element_text(color = "black"),
    strip.background = element_blank()
  )

# Unidade de plotagem
library(patchwork)
combined_figure_sd <- figure_sd_40x + figure_sd_20x + plot_layout(ncol = 1)

print(combined_figure_sd)

# Salvar figura
ggsave("output/figures/03_sd_exploratory_analysis_qqplot.png", combined_figure_sd, width = 10, height = 8)



# 4. TESTES DE PRESSUPOSTOS ESTATÍSTICOS

# Transformação logarítmica
sd_log <- sd_mean_time %>%
  mutate(log_mean_sd_20x = log(mean_sd_20x + 1))  

# Teste de normalidade Shapiro-Wilk por grupo
library(dplyr)

shapiro_results_sd <- sd_log %>%
  group_by(plot, year) %>%
  summarise(
    p_value = shapiro.test(log_mean_sd_20x)$p.value,
    normal = ifelse(p_value > 0.05, "Yes", "No"),
    .groups = "drop"
  )

print(shapiro_results_sd)

# Teste de homogeneidade de variâncias (Levene)
library(car)

# Teste de homogeneidade de variâncias (Levene) para variância por plot
sd_log %>%
  group_by(plot) %>%
  summarise(
    p_value = leveneTest(log_mean_sd_20x ~ year, data = cur_data())$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"),
    .groups = "drop"
  )

# Teste de homogeneidade de variâncias (Levene) para variância por ano
sd_log %>%
  group_by(year) %>%
  summarise(
    p_value = leveneTest(log_mean_sd_20x ~ plot, data = cur_data())$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"),
    .groups = "drop"
  )

# Teste de homogeneidade de variâncias (Levene) para interação ano x plot
sd_log %>%
  summarise(
    p_value = leveneTest(log_mean_sd_20x ~ interaction(year, plot), data = sd_mean_time)$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"
    )
  )

# Visualização dos QQ-plots para normalidade
# Função para criar QQ plot com título incluindo valor-p formatado
create_qq_plot <- function(df, group_plot, group_year, p_val) {
  ggplot(df, aes(sample = log_mean_sd_20x)) +
    stat_qq() +
    stat_qq_line() +
    ggtitle(paste0("Q-Q Plot: ", group_plot, " ", group_year, "\n(p = ", format(p_val, scientific = FALSE, digits = 4), ")")) +
    theme_minimal()
}

# Lista para armazenar os QQ-plots
qq_plots <- list()

# Loop por combinações de plot e year para criar gráficos
for(i in 1:nrow(shapiro_results_sd)) {
  grp_plot <- shapiro_results_sd$plot[i]
  grp_year <- shapiro_results_sd$year[i]
  p_val <- shapiro_results_sd$p_value[i]
  
  df_sub <- sd_log %>% filter(plot == grp_plot, year == grp_year)
  
  qq_plots[[length(qq_plots)+1]] <- create_qq_plot(df_sub, grp_plot, grp_year, p_val)
}

# Combinar todos os QQ-plots em uma grade (2 colunas)
figure_test_sd <- gridExtra::grid.arrange(grobs = qq_plots, ncol = 2)

# Exibir figura
print(figure_test_sd)

# Salvar figura
ggsave("output/figures/03_sd_normality_test_qqplot.png", figure_test_sd, width = 10, height = 8)



# 5. PRESSUPOSTOS ESTATISTICOS FORAM ATENDIDOS
# Esses dados foram coletados duas nos mesmos indivíduos em diferentes momentos; portanto, será realizado o teste de ANOVA para medidas repetidas.

library(afex)

# Converter para fatores - usando a base de dados não logaritimizada
sd_log_factor <- sd_log %>%
  mutate(
    year = as.factor(year),
    plot = as.factor(plot),
    code = as.factor(code)  # identifica sujeito/repetição
  )

# Rodar ANOVA de medidas repetidas com afex::aov_ez
anova_result_sd <- aov_ez(
  id = "code",            # identificador da unidade repetida
  dv = "log_mean_sd_20x",  # variável resposta transformada
  data = sd_log_factor,
  within = "year",      # fator intra-sujeito (medidas repetidas em anos)
  between = "plot"      # fator entre-sujeitos (tratamento)
)

# Resumo dos resultados
print(anova_result_sd)

# Para efeitos principais e interação
summary(anova_result_sd)

# Extrair tabela ANOVA
anova_table <- anova_result_sd$anova_table

# Extrair valores p dos fatores
p_value_plot <- anova_table["plot", "Pr(>F)"]
p_value_year <- anova_table["year", "Pr(>F)"]
p_value_interaction <- anova_table["plot:year", "Pr(>F)"]

# Formatar texto para exibir
p_text <- paste0(
  "ANOVA p-values:\n",
  "Plot: ", signif(p_value_plot, 3), "\n",
  "Year: ", signif(p_value_year, 3), "\n",
  "Interaction: ", signif(p_value_interaction, 3)
)

# 6. FIGURAS FINAIS COM TEST ESTATISTICOS

# Boxplot final do SD não logaritimizado entre tratamento e ano

library(ggplot2)

library(viridis)

figure_sd <- ggplot(sd_log_factor, aes(x = factor(year), y = mean_sd_20x, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~plot) +
  scale_fill_viridis_d(option = "viridis") +
  labs(
    title = "SD by Treatment and Year (20x)",
    x = "Year",
    y = "SD (stomata/mm²)",
    fill = "Treatment"
  ) +
  theme_classic() +
  theme(
    legend.position = "none",
    text = element_text(size = 12),
    axis.text = element_text(color = "black"),
    strip.background = element_blank(),
    strip.text = element_text(size = 12, margin = margin(t = 5, b = 5))
  )

print(figure_sd)

# Adicionar texto com valores p no lado do eixo y, fora das facetas
library(gridExtra)
library(grid)  # carregar para poder usar grid.text()

# Supondo que p_text e parâmetros x, y estejam definidos
grid.text(p_text, x = unit(0.09, "npc"), y = unit(0.85, "npc"),
          just = c("left", "top"), gp = gpar(fontsize = 10))


# Criar uma "grob" do gráfico
g <- ggplotGrob(figure_sd)

# Criar texto como grob
text_grob <- textGrob(p_text,
                      x = unit(0.09, "npc"),
                      y = unit(0.80, "npc"),
                      just = c("left", "top"),
                      gp = gpar(fontsize = 10))

# Combinar gráfico e texto na mesma página
combined <- arrangeGrob(g, top = NULL)

# Salvar no arquivo, incluindo texto, desenhando com grid
png("output/figures/03_sd_boxplot.png", width = 10, height = 6, units = "in", res = 300)
grid.draw(combined)
grid.draw(text_grob)
dev.off()

#Verificação dos resíduos do modelo ANOVA de medidas repetidas

# Extrair resíduos e valores ajustados
residuos_sd <- residuals(anova_result_sd$lm)
ajustados_sd <- fitted(anova_result_sd$lm)

# Gráficos de diagnóstico baseados no modelo linear interno
par(mfrow = c(2, 2))
plot(ajustados_sd, residuos_sd, main = "Resíduos vs Ajustados")
abline(h = 0, col = "red")
hist(residuos_sd, main = "Histograma dos Resíduos", xlab = "Resíduos")
qqnorm(residuos_sd)
qqline(residuos_sd, col = "red")
plot(density(residuos_sd, na.rm = TRUE), main = "Densidade dos Resíduos")


# Defina o caminho e o nome do arquivo para salvar
png("output/figures/03_sd_anova_diagnostics_waste.png", width = 800, height = 800, res = 100)

# Definir layout 2x2 para os gráficos
par(mfrow = c(2, 2))

# Plotagem dos gráficos de diagnóstico
plot(ajustados_sd, residuos_sd, main = "Resíduos vs Ajustados")
abline(h = 0, col = "red")

hist(residuos_sd, main = "Histograma dos Resíduos", xlab = "Resíduos")

qqnorm(residuos_sd)
qqline(residuos_sd, col = "red")

plot(density(residuos_sd, na.rm = TRUE), main = "Densidade dos Resíduos")

# Fechar o dispositivo gráfico para salvar o arquivo
dev.off()
