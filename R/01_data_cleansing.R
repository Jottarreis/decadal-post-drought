# _____ 01 - Importação, limpeza e pré-processamento de dados no Ambiente R _____ ##

# Função para processar dados brutos e salvar arquivos

process_traits <- function(name_file) {
  
  message("Iniciando processamento do arquivo: ", name_file)
  
  # Pacote para definir diretórios de saída de dados
  if (!require(here)) install.packages("here")
  library(here)
  
  # Pacote principal para manipulação e visualização de dados
  if (!require(tidyverse)) install.packages("tidyverse")  
  library(tidyverse)
  
  # Para ler e editar documento em excel
  if (!require(openxlsx)) install.packages("openxlsx")  
  library(openxlsx)
  
  message("Pacotes carregados com sucesso.")
  
  # Importa dados de identificação
  ident_new <- readxl::read_xlsx(here("data/raw/cax_species_id.xlsx"))
  message("Dados de identificação importados.")
  
  # Importa dados de atributos
  data_trait <- readxl::read_xlsx(here(paste0("data/raw/", name_file)))
  message("Dados de atributos importados.")
  
  # Junta bases
  data_joined <- ident_new %>%
    left_join(data_trait, by = c("plot", "subplot", "id"))
  message("Dados unidos pela chave comum: plot, subplot e id.")
  
  # Filtragem de dados por colunas de atributos: gs - Curvas diárias de condutância, potential - Potencial hidrico, gsmin_mean - Condutância epidermica minima, sla - Área especifica foliar, sd_20x - Densidade estomática, cbh_set_24 - CAP dos individuos e N & P - para nutrientes
  cols_filter <- c("gsmin_mean", "sla", "sd_20x", "cbh_set_24", "N", "P", "potential", "gs")
  
  # Para cada coluna, verificar se existe e, se existir, aplicar o filtro removendo NAs
  for (col in cols_filter) {
    if (col %in% colnames(data_joined)) {
      data_joined <- data_joined %>%
        filter(!is.na(.data[[col]]))
      message(paste("Filtragem aplicada na coluna:", col))
    }
  }
  message("Filtragem de dados concluída.")
  
  # Renomear plots
  data_renome <- data_joined %>%
    mutate(plot = recode_factor(plot, "A" = "Control", "B" = "Treatment"))
  message("Renomeação dos plots concluída.")
  
  # Criar código identificador
  encoded_data <- data_renome %>%
    mutate(code = paste0(subplot, "_", id)) %>%
    select(code, everything())
  message("Código identificador criado.")
  
  # Salvar arquivos
  write.csv(encoded_data, here(paste0("data/cleaning//", tools::file_path_sans_ext(name_file), ".csv")), 
            row.names = FALSE, fileEncoding = "UTF-8")
  openxlsx::write.xlsx(encoded_data, here(paste0("data/cleaning//", tools::file_path_sans_ext(name_file), ".xlsx")))
  message("Arquivos salvos em CSV e XLSX.")
  
  message("Processamento do arquivo ", name_file, " concluído com sucesso.")
  
  return(encoded_data)
}

# Processamento dos arquivos
sla_data <- process_traits("sla.xlsx")
gsmin_data <- process_traits("gsmin.xlsx")
sd_data <- process_traits("sd.xlsx")
cbh_data <- process_traits("cax_info.xlsx")
nutrients_data <- process_traits("nutrients.xlsx")
gs_data <- process_traits("daily_curves_gs.xlsx")
wp_data <- process_traits("pote_ntial_wp.xlsx")
