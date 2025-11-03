# Script para testar a Hipotese 2: Maiores taxas de status hidríco

# 1. CONFIGURAÇÃO DO ARQUIVO DE TRABALHO
library(here)

library(openxlsx)

library(tidyverse)

# Importação dos dados de sla
wp_data <- read.xlsx(here("data/cleaning/pote_ntial_wp.xlsx"))

# Exploração da estrutura dos dados
str(wp_data) 
names(wp_data)


# 2. PROCESSAMENTO DE DADOS
wp <- wp_data %>% 
  select(code, plot, species, month, year, leaf, period, time, potential)

# Inversão do sinal positivo do potencial
wp_negativo <- wp %>%
  mutate(potential = -potential)

# Criação da variável data para os graficos
wp_date <- wp_negativo %>% 
  mutate(date = make_date(year, month),
         month_year = format(date,"%b/%y"))

# Criação da variavel media_potential (média do potencial para as folhas 1 e 2 e para as folhas 3 e 4)

          




wp_negativo <- wp_delta %>%
  mutate(delta_potential = -abs(delta_potential))

# Transformar a coluna de interesse em fator
wp_date$plot <- as.factor(wp_date$plot)
wp_date$date <- as.factor(wp_date$date)
wp_date$period <- factor(wp_date$period, levels = c("predawn", "midday"))

# Verificação da estrutura do dataset
glimpse(wp_date)

# Salvar dataset preparado
write.csv(sd_mean_time, here("data/processed/wp_data.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")


# 3. VISUALIZAÇÃO EXPLORATÓRA DO SLA POR TRATAMENTO E ANO


# Boxplot
if (!require(viridis)) install.packages("viridis")
library(viridis)  # Paleta de cores acessivel

ggplot(dados_wp, aes(x = factor(month_year, levels = unique(month_year)), y = potential, fill = plot)) +
  geom_boxplot(position = position_dodge(width = 0.8), alpha = 0.7) +
  stat_summary(
    fun = median,
    geom = "line",
    aes(group = plot, color = plot),
    position = position_dodge(width = 0.8),
    size = 0.5  # Linha de tendência mais fina
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    aes(group = plot, color = plot),
    position = position_dodge(width = 0.8),
    size = 2
  ) +
  labs(
    title = "Leaf Water Potential",
    x = "Month/Year",
    y = "Ψ (MPa)",
    fill = "Plot",
    color = "Plot"
  ) +
  scale_y_continuous(limits = c(-5, 0)) +
  scale_fill_viridis_d(option = "D") +   # Paleta viridis para preenchimento (D)
  scale_color_viridis_d(option = "D") +  # Paleta viridis para linhas/pontos
  theme_minimal() +
  theme(
    panel.grid.major = element_blank(),   # Remove grade principal
    panel.grid.minor = element_blank(),   # Remove grade secundária
    axis.line = element_line(size = 1, color = "black"),  # Linhas dos eixos mais demarcadas
    axis.ticks.x = element_line(size = 1, color = "black"), # Ticks do eixo x mais visíveis
    axis.ticks.length = unit(0.2, "cm")  # Tamanho dos traços dos ticks
  ) +
  facet_wrap(~period, ncol = 1)


# Salva novo arquivo
openxlsx::write.xlsx(dados_wp,
                     "wp_new.xlsx",
                     rowNames = FALSE, quote = FALSE)

