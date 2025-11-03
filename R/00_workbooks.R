# _____ 00 - Organização das pastas de trabalho no Ambiente R _____ ##

# GERENCIAMENTO DE DEPENDÊNCIAS COM O PACOTE RENV

# Inicializar, digitar y e Enter (uma vez por projeto): renv::init()

# Salvar estado atual dos pacotes: renv::snapshot()

# Restaurar ambiente em outra máquina: renv::restore()



# CRIAÇÃO DE PASTAS DE TRABALHO

# Define caminho do projeto
project_path <- "C:/Users/joaor/Downloads/cax_post_drought/"

# Pastas essenciais
essential_folders <- c(
  "data/raw",          # Dados brutos
  "data/cleaning",     # Dados limpos
  "data/processed",    # Dados processados
  "R",                 # Scripts de código
  "tests",             # Scripts de testes automatizados
  "docs",              # Documentações e notas como README
  "output/figures",    # Gráficos e figuras
  "output/tables",     # Tabelas
  "output/models",     # Modelos
  "output/reports",    # Relatórios em RMarkdown
  "results"            # Resultados finais e sumarizados
)

# Criar todas as pastas
for (pasta in essential_folders) {
  full_path <- file.path(project_path, pasta)
  if (!dir.exists(full_path)) {
    dir.create(full_path, recursive = TRUE)
    cat("Folder created:", full_path, "\n")
  }
}

# Verificar criação
cat("\nStructure created:\n")
list.dirs(project_path, recursive = TRUE, full.names = FALSE)

