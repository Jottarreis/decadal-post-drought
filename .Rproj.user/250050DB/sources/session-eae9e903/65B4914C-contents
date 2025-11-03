## _____ 03 - H3 - Os regenerantes do tratamento de seca irão apresentar estratégias mais aquisitivas de uso dos recursos durante a fase de recuperação comparado ao controle por meio dos ajustes positivos dos atributos funcionais (Conduntância epidérmica mínima (gmin), Área Foliar Específica (sla), Densidade de Estomâtos (SD) e Concentrações de Nutrientes (Nutrients))? _____ ##

##### _____ nutrients _____ #####

# 1. CONFIGURAÇÃO DO ARQUIVO DE TRABALHO
library(here)

library(openxlsx)

library(tidyverse)

# Importação dos dados de sla
nutrients_cax <- readxl::read_xlsx(here("data/cleaning/nutrients.xlsx"))

# Exploração da estrutura dos dados
str(nutrients_cax)



# 2. PROCESSAMENTO DE DADOS
nutrients <- nutrients_cax %>% 
  select("code", "plot", "species", "year", "N", "P", "K", "Ca", "Mg", "S", "Cu", "Fe", "Zn", "Mn", "B")

# Verificação da estrutura do dataset
glimpse(nutrients)

# Analise de correlação entre os nutrientes
if (!require(ggcorrplot)) install.packages("ggcorrplot")
library(ggcorrplot)

# Selecionar apenas as colunas dos nutrientes para a correlação
nutrients_corr <- nutrients %>% 
  select(N, P, K, Ca, Mg, S, Cu, Fe, Zn, Mn, B)

# Calcular matriz de correlação usando método Pearson
cor_matrix <- cor(nutrients_corr, use = "complete.obs", method = "pearson")

# Ver a matriz de correlação numérica
print(cor_matrix)

# Visualizar a matriz de correlação com heatmap
ggcorrplot(cor_matrix, 
           lab = TRUE, 
           lab_size = 3, 
           colors = c("#6D9EC1", "white", "#E46726"),
           title = "Matriz de Correlação dos Nutrientes")


ggcorr <- ggcorrplot(cor_matrix, lab = TRUE, lab_size = 3, colors = c("#6D9EC1", "white", "#E46726"), title = "Nutrient Correlation Matrix")

ggsave(here("output/figures/03_nutrients_correlation_matrix.png"),
       ggcorr, width = 10, height = 6, dpi = 300)



# 3. VISUALIZAÇÃO EXPLORATÓRA DO GSMIN POR TRATAMENTO E ANO

# Seleção do nutrientes N, P,K e Mg para avaliação
nutrients_npkm <- nutrients %>% 
  select(code, plot, species, year, N, P, K, Mg)


# Seleção de todos os nutrientes para comparação
nutrients_all <- nutrients %>% 
  select(code, plot, species, year, N, P, K, Ca, Mg, S, Cu, Fe, Zn, Mn, B)

library(ggplot2)

library(viridis)


# Utilizando os nutrientes N, P, K, Mg

# Transformar para formato longo ("long")
nutrients_long_npkm <- nutrients_npkm %>%
  pivot_longer(
    cols = c(N, P, K, Mg),
    names_to = "nutrient",
    values_to = "value"
  )

# Painel de boxplots
figure_nutrients_npkm <- ggplot(nutrients_long_npkm, aes(x = factor(year), y = value, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~nutrient, scales = "free_y") +
  scale_fill_viridis_d(option = "viridis", name = "Plot") +
  labs(
    title = "Distribution of nutrients by year and plot",
    x = "Year",
    y = "dag/kg"
  ) +
  theme_classic() +
  theme(
    text = element_text(size = 12),
    axis.text = element_text(color = "black"),
    strip.background = element_blank()
  )

print(figure_nutrients_npkm)

# Salvar o painel
ggsave("output/figures/03_nutrients_exploratory_analysis_npkm_boxplots.png", plot = figure_nutrients_npkm, width = 12, height = 8)


# Utilizando os todos os nutrientes

# Transformar para formato longo ("long")
nutrients_long_all <- nutrients_all %>%
  pivot_longer(
    cols = c(N, P, K, Ca, Mg, S, Cu, Fe, Zn, Mn, B),
    names_to = "nutrient",
    values_to = "value"
  )

# Painel de boxplots
figure_nutrients_all <- ggplot(nutrients_long_all, aes(x = factor(year), y = value, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~nutrient, scales = "free_y") +
  scale_fill_viridis_d(option = "viridis", name = "Plot") +
  labs(
    title = "Distribution of nutrients by year and plot",
    x = "Year",
    y = "dag/kg ou mg/kg"
  ) +
  theme_classic() +
  theme(
    text = element_text(size = 12),
    axis.text = element_text(color = "black"),
    strip.background = element_blank()
  )

print(figure_nutrients_all)

# Salvar o painel
ggsave("output/figures/03_nutrients_exploratory_analysis_all_boxplots.png", plot = figure_nutrients_all, width = 12, height = 8)


# 4. TESTES DE PRESSUPOSTOS ESTATÍSTICOS

# Transformação logarítmica
gsmin_log <- gsmin_mean %>%
  mutate(log_gsmin_axis = log(gsmin_axis_mean + 1),
         log_gsmin_mean = log(gsmin_mean_mean + 1))

# Teste de normalidade Shapiro-Wilk por grupo feitos para os dois grupos de nutrientes
library(dplyr)

shapiro_results_npkm <- nutrients_long_npkm %>%
  group_by(plot, year) %>%
  summarise(
    p_value = shapiro.test(value)$p.value,
    normal = ifelse(p_value > 0.05, "Yes", "No"),
    .groups = "drop"
  )

shapiro_results_all <- nutrients_long_all %>%
  group_by(plot, year) %>%
  summarise(
    p_value = shapiro.test(value)$p.value,
    normal = ifelse(p_value > 0.05, "Yes", "No"),
    .groups = "drop"
  )

print(shapiro_results_npkm)
print(shapiro_results_all)


# Teste de homogeneidade de variâncias (Levene) 
library(car)

##### NPKM #########
# Testa se a variância é igual entre plots
gsmin_log %>%
  group_by(plot) %>%
  summarise(
    p_value = leveneTest(log_gsmin_mean ~ year, data = cur_data())$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"),
    .groups = "drop"
  )

# Teste de homogeneidade de variâncias (Levene) para variância por ano
gsmin_log %>%
  group_by(year) %>%
  summarise(
    p_value = leveneTest(log_gsmin_mean ~ plot, data = cur_data())$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"),
    .groups = "drop"
  )

# Teste de homogeneidade de variâncias (Levene) para interação ano x plot
gsmin_log %>%
  summarise(
    p_value = leveneTest(log_gsmin_mean ~ interaction(year, plot), data = gsmin_mean)$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"
    )
  )

# Visualização dos QQ-plots para normalidade
# Função para criar QQ plot com título incluindo valor-p formatado
create_qq_plot <- function(df, group_plot, group_year, p_val) {
  ggplot(df, aes(sample = log_gsmin_mean)) +
    stat_qq() +
    stat_qq_line() +
    ggtitle(paste0("Q-Q Plot: ", group_plot, " ", group_year, "\n(p = ", format(p_val, scientific = FALSE, digits = 4), ")")) +
    theme_minimal()
}

# Lista para armazenar os QQ-plots
qq_plots <- list()

# Loop por combinações de plot e year para criar gráficos
for(i in 1:nrow(shapiro_results_m)) {
  grp_plot <- shapiro_results_m$plot[i]
  grp_year <- shapiro_results_m$year[i]
  p_val <- shapiro_results_m$p_value[i]
  
  df_sub <- gsmin_mean %>% filter(plot == grp_plot, year == grp_year)
  
  qq_plots[[length(qq_plots)+1]] <- create_qq_plot(df_sub, grp_plot, grp_year, p_val)
}

# Combinar todos os QQ-plots em uma grade (2 colunas)
figure_test_gsmin <- gridExtra::grid.arrange(grobs = qq_plots, ncol = 2)

# Exibir figura
print(figure_test_gsmin)

# Salvar figura
ggsave("output/figures/03_gsmin_normality_test_qqplot.png", figure_test_gsmin, width = 10, height = 8)


# 5. PRESSUPOSTOS ESTATISTICOS NÃO FORAM ATENDIDOS - Para o gsmin axis os dados não foram normais e não homogeneos; para o gsmin mean os dados foram normais e não homogeneos - TESTE NÃO PARAMÉTRICO

# Teste de WILCOXON-MANN-WHITNEY para até 2 grupos (controle e tratamento)
library(rstatix)

wilcox_result_gsmin <- wilcox_test(log_gsmin_mean ~ plot, 
                                   data = gsmin_log,
                                   exact = TRUE)  # Calcular teste exato


# Tamanho de efeito r de Wilcoxon para interpretar magnitude da diferença
library(coin)

effect_size_gsmin <- wilcox_effsize(log_gsmin_mean ~ plot, 
                                    data = gsmin_log,
                                    conf.int = TRUE)

print(wilcox_result_gsmin)
print(effect_size_gsmin)  

# Extração para anotação do gráfico
z_stat <- wilcox_result_gsmin@statistic@teststatistic  # estatística do teste
p_value <- wilcox_result_gsmin@statistic@teststatistic  # valor-p
effect_r <- as.numeric(effect_size_gsmin$effsize)
p_formatted <- ifelse(p_value < 0.001, 
                      "P < 0.001", 
                      paste("P =", round(p_value, 3)))

# Formatar texto para exibir
p_text <- paste0("Mann-Whitney U test",
                 "\nZ = ", round(z_stat, 2), 
                 "\n", p_formatted,
                 "\nEffect size r = ", round(effect_r, 3))

# 6. FIGURAS FINAIS COM TEST ESTATISTICOS

# Boxplot final do Gsmin não logaritimizado entre tratamento e ano

library(ggplot2)

library(viridis)

figure_gsmin <- ggplot(gsmin_log, aes(x = factor(year), y = gsmin_mean_mean, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~plot) +
  scale_fill_viridis_d(option = "viridis") +
  labs(
    title = "Gsmin by Treatment and Year (gsmin_mean)",
    x = "Year",
    y = "Gsmin (g mmol m² s)",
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

print(figure_gsmin)

# Adicionar texto com valores p no lado do eixo y, fora das facetas
library(gridExtra)
library(grid)  # carregar para poder usar grid.text()

# Supondo que p_text e parâmetros x, y estejam definidos
grid.text(p_text, x = unit(0.09, "npc"), y = unit(0.85, "npc"),
          just = c("left", "top"), gp = gpar(fontsize = 10))


# Criar uma "grob" do gráfico
g <- ggplotGrob(figure_gsmin)

# Criar texto como grob
text_grob <- textGrob(p_text,
                      x = unit(0.09, "npc"),
                      y = unit(0.80, "npc"),
                      just = c("left", "top"),
                      gp = gpar(fontsize = 10))

# Combinar gráfico e texto na mesma página
combined <- arrangeGrob(g, top = NULL)

# Salvar no arquivo, incluindo texto, desenhando com grid
png("output/figures/03_gsmin_boxplot.png", width = 10, height = 6, units = "in", res = 300)
grid.draw(combined)
grid.draw(text_grob)
dev.off()

