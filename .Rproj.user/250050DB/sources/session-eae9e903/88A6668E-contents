## _____ 03 - H3 - Os regenerantes do tratamento de seca irão apresentar estratégias mais aquisitivas de uso dos recursos durante a fase de recuperação comparado ao controle por meio dos ajustes positivos dos atributos funcionais (Conduntância epidérmica mínima (gmin), Área Foliar Específica (sla), Densidade de Estomâtos (SD) e Concentrações de Nutrientes (Nutrients))? _____ ##

##### _____ SLA _____ #####
# 1. CONFIGURAÇÃO DO ARQUIVO DE TRABALHO
library(here)

library(openxlsx)

library(tidyverse)

# Importação dos dados de sla
sla_cax <- readxl::read_xlsx(here("data/cleaning//sla.xlsx"))

# Exploração da estrutura dos dados
View(sla_cax)


# 2. PROCESSAMENTO DE DADOS
sla <- sla_cax %>% 
  select("code", "plot", "species", "leaf", "month", "year", "sla")

# Calcular a média do SLA por indivíduo e data
sla_mean_time <- sla %>%
  group_by(plot, code,species, year, month) %>%
  summarise(mean_sla = mean(sla, na.rm = TRUE), .groups = "drop")

# Explorar a estrutura dos dados calculados
glimpse(sla_mean_time)

# Definição correta dos valores e seus respectivos vetores
sla_mean_time$plot <- as.factor(sla_mean_time$plot)
sla_mean_time$year <- as.factor(sla_mean_time$year)

# Salvar dataset preparado
write.csv(sla_mean_time, here("data/processed/sla_mean.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")


# 3. VISUALIZAÇÃO EXPLORATÓRA DO SLA POR TRATAMENTO E ANO

library(viridis)

figure_sla_time <- ggplot(sla_mean_time, aes(x = factor(year), y = mean_sla, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~plot) + # separa gráficos por tratamento
  scale_fill_viridis_d(option = "viridis") +
  labs(title = "SLA by Treatment and Year",
       x = "Year",
       y = "SLA (cm²/g)") +
  theme_classic() +
  theme(
    legend.position = "none",
    text = element_text(size = 12),
    axis.text = element_text(color = "black"),
    strip.background = element_blank()  # Remove retângulo fundo do título facet
  )

print(figure_sla_time)



# 4. TESTES DE PRESSUPOSTOS ESTATÍSTICOS

# Transformação logarítmica
sla_mean_time <- sla_mean_time %>%
  mutate(log_mean_sla = log(mean_sla + 1))  

# Teste de normalidade Shapiro-Wilk por grupo
library(dplyr)

shapiro_results_sla <- sla_mean_time %>%
  group_by(plot, year) %>%
  summarise(
    p_value = shapiro.test(log_mean_sla)$p.value,
    normal = ifelse(p_value > 0.05, "Yes", "No"),
    .groups = "drop"
  )

print(shapiro_results_sla)

# Teste de homogeneidade de variâncias (Levene)
library(car)

# Teste de homogeneidade de variâncias (Levene) para variância por plot
sla_mean_time %>%
  group_by(plot) %>%
  summarise(
    p_value = leveneTest(log_mean_sla ~ year, data = cur_data())$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"),
    .groups = "drop"
  )

# Teste de homogeneidade de variâncias (Levene) para variância por ano
sla_mean_time %>%
  group_by(year) %>%
  summarise(
    p_value = leveneTest(log_mean_sla ~ plot, data = cur_data())$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"),
    .groups = "drop"
  )

# Teste de homogeneidade de variâncias (Levene) para interação ano x plot
sla_mean_time %>%
  summarise(
    p_value = leveneTest(log_mean_sla ~ interaction(year, plot), data = sla_mean_time)$`Pr(>F)`[1],
    homogeneo = ifelse(p_value > 0.05, "Sim", "Não"
    )
  )


# Visualização dos QQ-plots para normalidade
# Função para criar QQ plot com título incluindo valor-p formatado
create_qq_plot <- function(df, group_plot, group_year, p_val) {
  ggplot(df, aes(sample = log_mean_sla)) +
    stat_qq() +
    stat_qq_line() +
    ggtitle(paste0("Q-Q Plot: ", group_plot, " ", group_year, "\n(p = ", format(p_val, scientific = FALSE, digits = 4), ")")) +
    theme_minimal()
}

# Lista para armazenar os QQ-plots
qq_plots <- list()

# Loop por combinações de plot e year para criar gráficos
for(i in 1:nrow(shapiro_results_sla)) {
  grp_plot <- shapiro_results_sla$plot[i]
  grp_year <- shapiro_results_sla$year[i]
  p_val <- shapiro_results_sla$p_value[i]
  
  df_sub <- sla_mean_time %>% filter(plot == grp_plot, year == grp_year)
  
  qq_plots[[length(qq_plots)+1]] <- create_qq_plot(df_sub, grp_plot, grp_year, p_val)
}

# Combinar todos os QQ-plots em uma grade (2 colunas)
figure_test_sla <- gridExtra::grid.arrange(grobs = qq_plots, ncol = 2)

# Exibir figura
print(figure_test_sla)

# Salvar figura
ggsave("output/figures/03_sla_normality_test_qqplot.png", figure_test_sla, width = 10, height = 8)



# 5. PRESSUPOSTOS ESTATISTICOS FORAM ATENDIDOS
# Esses dados foram coletados duas nos mesmos indivíduos em diferentes momentos; portanto, será realizado o teste de ANOVA para medidas repetidas.

if (!require(afex)) install.packages("afex")
library(afex)

# Converter fatores caso necessário
sla_mean <- sla_mean_time %>%
  mutate(
    year = as.factor(year),
    plot = as.factor(plot),
    code = as.factor(code)  # identifica sujeito/repetição
  )

# Rodar ANOVA de medidas repetidas com afex::aov_ez
anova_result_sla <- aov_ez(
  id = "code",            # identificador da unidade repetida
  dv = "log_mean_sla",  # variável resposta transformada
  data = sla_mean,
  within = "year",      # fator intra-sujeito (medidas repetidas em anos)
  between = "plot"      # fator entre-sujeitos (tratamento)
)

# Houveram individuos que não foram medidas repetidamente sendo retirados automaticamente pelo teste concluindo o teste

# Resumo dos resultados
print(anova_result_sla)

# Para efeitos principais e interação
summary(anova_result_sla)

# Extrair tabela ANOVA
anova_table_sla <- anova_result_sla$anova_table

# Extrair valores p dos fatores
p_value_plot <- anova_table_sla["plot", "Pr(>F)"]
p_value_year <- anova_table_sla["year", "Pr(>F)"]
p_value_interaction <- anova_table_sla["plot:year", "Pr(>F)"]

# Formatar texto para exibir
p_text <- paste0(
  "ANOVA p-values:\n",
  "Plot: ", signif(p_value_plot, 3), "\n",
  "Year: ", signif(p_value_year, 3), "\n",
  "Interaction: ", signif(p_value_interaction, 3)
)



# 6. FIGURAS FINAIS COM TEST ESTATISTICOS

# Boxplot final do SLA entre tratamento e ano

library(ggplot2)

library(viridis)

figure_sla <- ggplot(sla_mean, aes(x = factor(year), y = log_mean_sla, fill = plot)) +
  geom_boxplot(alpha = 0.8) +
  facet_wrap(~plot) +
  scale_fill_viridis_d(option = "viridis") +
  labs(
    title = "SLA by Treatment and Year",
    x = "Year",
    y = "SLA (log)",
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

print(figure_sla_time)

# Adicionar texto com valores p no lado do eixo y, fora das facetas
library(gridExtra)
library(grid)  # carregar para poder usar grid.text()

# Supondo que p_text e parâmetros x, y estejam definidos
grid.text(p_text, x = unit(0.09, "npc"), y = unit(0.80, "npc"),
          just = c("left", "top"), gp = gpar(fontsize = 10))


# Criar uma "grob" do gráfico
g <- ggplotGrob(figure_sla_time)

# Criar texto como grob
text_grob <- textGrob(p_text,
                      x = unit(0.09, "npc"),
                      y = unit(0.80, "npc"),
                      just = c("left", "top"),
                      gp = gpar(fontsize = 10))

# Combinar gráfico e texto na mesma página
combined <- arrangeGrob(g, top = NULL)

# Salvar no arquivo, incluindo texto, desenhando com grid
png("output/figures/03_sla_boxplot.png", width = 10, height = 6, units = "in", res = 300)
grid.draw(combined)
grid.draw(text_grob)
dev.off()

#Verificação dos resíduos do modelo ANOVA de medidas repetidas

# Extrair resíduos e valores ajustados
residuos_sla <- residuals(anova_result_sla$lm)
ajustados_sla <- fitted(anova_result_sla$lm)

# Gráficos de diagnóstico baseados no modelo linear interno
par(mfrow = c(2, 2))
plot(ajustados_sla, residuos_sla, main = "Resíduos vs Ajustados")
abline(h = 0, col = "red")
hist(residuos_sla, main = "Histograma dos Resíduos", xlab = "Resíduos")
qqnorm(residuos_sla)
qqline(residuos_sla, col = "red")
plot(density(residuos_sla, na.rm = TRUE), main = "Densidade dos Resíduos")


# Defina o caminho e o nome do arquivo para salvar
png("output/figures/03_sla_anova_diagnostics_waste.png", width = 800, height = 800, res = 100)

# Definir layout 2x2 para os gráficos
par(mfrow = c(2, 2))

# Plotagem dos gráficos de diagnóstico
plot(ajustados_sla, residuos_sla, main = "Resíduos vs Ajustados")
abline(h = 0, col = "red")

hist(residuos_sla, main = "Histograma dos Resíduos", xlab = "Resíduos")

qqnorm(residuos_sla)
qqline(residuos_sla, col = "red")

plot(density(residuos_sla, na.rm = TRUE), main = "Densidade dos Resíduos")

# Fechar o dispositivo gráfico para salvar o arquivo
dev.off()




