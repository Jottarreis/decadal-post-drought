## _____ 01 - H1 - Incremento do DAP é maior no tratamento de seca ? _____ ##


# 1. CONFIGURAÇÃO DO ARQUIVO DE TRABALHO
library(here)
library(openxlsx)
library(tidyverse)

# Importação dos dados de cap
cbh_data <- read_csv(here("data/cleaning//cax_info.csv"))

# Exploração da estrutura dos dados
glimpse(cbh_data)


# 2. PROCESSAMENTO DO DADO
cbh <- cbh_data %>% 
  select("code", "plot", "species", "cbh_set_24", "cbh_set_25")

# Calculo do incremento do CAP
cbh_increse <- cbh %>%
  mutate(delta_cbh = cbh_set_25 - cbh_set_24)

# Padronização dos valores do CAP
data_cbh <- cbh_increse %>%
  mutate(delta_cbh_z = scale(delta_cbh))

# Definição correta dos valores e seus respectivos vetores
data_cbh$delta_cbh_z <- as.numeric(data_cbh$delta_cbh_z)
data_cbh$plot <- as.factor(data_cbh$plot)

# Verificação da estrutura do dataset
str(data_cbh)

# Salvar dataset pronto
write.csv(data_cbh, here("data/processed/cbh_increment.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")


# 3. VISUALIZAÇÃO EXPLORATÓRA DO INCREMENTO DE CAP
# Para paleta de cores daltônicos-friendly e perceptualmente uniformes
if (!require(viridis)) install.packages("viridis")  
library(viridis)

# Boxplot do incremento por tratamento padronizado
figure_cbh_z <- ggplot(data_cbh, aes(x = plot, y = delta_cbh_z)) +
  geom_boxplot(aes(fill = plot), alpha = 0.8, lwd = 0.5) +
  scale_fill_viridis_d(option = "viridis") +
  scale_color_viridis_d(option = "viridis") +
  labs(
    title = "CBH increment",
    x = NULL, 
    y = "CBH Increment (cm)") +
  theme_classic() +
  theme(
    legend.position = "none",
    text = element_text(size = 12),
    axis.text = element_text(color = "black")
  )

print(figure_cbh_z)


# 4. TESTES DE PRESSUPOSTOS ESTATÍSTICOS
# Teste de normalidade Shapiro-Wilk por grupo
library(dplyr)

shapiro_results_cbh <- data_cbh %>%
  group_by(plot) %>%
  summarise(
    p_value = shapiro.test(delta_cbh_z)$p.value,
    normal = ifelse(p_value > 0.05, "Yes", "No")
  )

print(shapiro_results_cbh)

# Teste de homogeneidade de variâncias (Levene) para a variável padronizada
if (!require(car)) install.packages("car")
library(car)

if ((p_cbh <- leveneTest(delta_cbh_z ~ plot, data = data_cbh)$`Pr(>F)`[1]) > 0.05) print("Sim, há homogeneidade das variâncias.") else print("Não, as variâncias não são homogêneas.")

# Visualização dos QQ-plots para normalidade
# Obter valores-p para os gráficos com formatação dos valores-p para evitar notação científica
p_control_cbh <- shapiro_results_cbh %>% 
  filter(plot == "Control") %>% 
  pull(p_value) %>% 
  format(scientific = FALSE, digits = 4)

p_treatment_cbh <- shapiro_results_cbh %>% 
  filter(plot == "Treatment") %>% 
  pull(p_value) %>% 
  format(scientific = FALSE, digits = 4)

# Verificar resultado
print(p_control_cbh)
print(p_treatment_cbh)

# Elaboraçãp dos graficos com testes estastiticos
if (!require(ggplot2)) install.packages("ggplot2") 
library(ggplot2)

# para combinar gráficos
if (!require(patchwork)) install.packages("patchwork")
library(patchwork)

qq_control <- ggplot(data_cbh %>% filter(plot == "Control"), 
                     aes(sample = delta_cbh_z)) +
  stat_qq() +
  stat_qq_line() +
  ggtitle(paste("Q-Q Plot: Control\n(p =", p_control, ")")) +
  theme_minimal()

qq_treatment <- ggplot(data_cbh %>% filter(plot == "Treatment"), 
                       aes(sample = delta_cbh_z)) +
  stat_qq() +
  stat_qq_line() +
  ggtitle(paste("Q-Q Plot: Treatment\n(p =", p_treatment, ")")) +
  theme_minimal()

hist_control <- ggplot(data_cbh %>% filter(plot == "Control"), aes(x = delta_cbh_z)) + 
  geom_histogram(binwidth = 0.3, alpha = 0.5) + 
  theme_minimal()

hist_treatment <- ggplot(data_cbh %>% filter(plot == "Treatment"), aes(x = delta_cbh_z)) + 
  geom_histogram(binwidth = 0.3, alpha = 0.5) + 
  theme_minimal()


# Combinar e salvar
figure_test_cbh <- qq_control + qq_treatment + hist_control + hist_treatment

print(figure_test_cbh)

ggsave(here("output/figures/01_cbh_normality_test_qqplot.png"), figure_test_cbh, width = 10, height = 6)



# 5. PRESSUPOSTOS ESTATISTICOS NÃO FORAM ATENDIDOS (os dados não são normais para o control)- TESTE NÃO PARAMÉTRICO

# Teste de WILCOXON-MANN-WHITNEY para até 2 grupos (controle e tratamento)
if (!require(rstatix)) install.packages("rstatix")
library(rstatix)

wilcox_result_cbh <- wilcox_test(delta_cbh_z ~ plot, 
                             data = data_cbh,
                             exact = TRUE)  # Calcular teste exato


# Tamanho de efeito r de Wilcoxon para interpretar magnitude da diferença
if (!require(coin)) install.packages("coin")
library(coin)

effect_size_cbh <- wilcox_effsize(delta_cbh_z ~ plot, 
                              data = data_cbh,
                              conf.int = TRUE,
                              conf.level = 0.95)

print(wilcox_result_cbh)
print(effect_size_cbh)  

# Extração para anotação do gráfico
z_stat <- wilcox_result_cbh$statistic  # estatística do teste
p_value <- wilcox_result_cbh$p          # valor-p
effect_r <- as.numeric(effect_size_cbh$effsize)
p_formatted <- ifelse(p_value < 0.001, 
                      "P < 0.001", 
                      paste("P =", round(p_value, 3)))



# 6. FIGURAS FINAIS COM TEST ESTATISTICOS

# Boxplot final do incremento de CBH (em cm)
figure_cbh <- ggplot(data_cbh, aes(x = plot, y = delta_cbh_z)) +
  
  geom_boxplot(aes(fill = plot), alpha = 0.8, width = 0.3, outlier.shape = NA) +
  geom_jitter(aes(color = plot), width = 0.1, alpha = 0.6, size = 1.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  annotate("text", x = 0.5, y = max(data_cbh$delta_cbh_z) * 0.85,
           label = paste0("Mann-Whitney U test",
                          "\nZ = ", round(z_stat, 2), 
                          "\n", p_formatted,
                          "\nEffect size r = ", round(effect_r, 3)),
           size = 3.5, hjust = 0) +
  
  scale_fill_viridis_d() +
  scale_color_viridis_d() +
  labs(title = "CBH Growth Comparison",
       x = NULL,
       y = "CBH increase (cm) (z-score)") +
  theme_classic() +
  theme(legend.position = "none")

print(figure_cbh)

# Salvar gráfico final em alta resolução
ggsave(here("output/figures/01_cbh_increment_boxplot.png"),
       figure_cbh_final, width = 10, height = 6, dpi = 300)

