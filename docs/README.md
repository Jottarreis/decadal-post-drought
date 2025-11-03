# Análise de variáveis ecofisiológicos de árvores pequenas ao restabelecimento da chuva após 23 anos de exclusão de chuva experimental

## Descrição
Este projeto consiste na análise de dados ecológicos com foco em variáveis funcionais de plantas na região Amazônica, utilizando R para processamento, modelagem e visualização dos dados.


## Objetivo Científico
- Comparar um conjunto de variáveis relacionadas ao crescimento, características morfológicas, estruturais e nutricionais de plantas entre após seca decadal


## Organização do Projeto
- `/R/` : Scripts em linguagem R para análise e processamento dos dados
- `/data/` : Dados em diferentes etapas de uso no projeto
- `/data/raw` : Dados brutos e/ou processados usados no projeto
- `/data/cleaning` : Dados limpos e convertidos adequadamento para uso no projeto
- `/data/processed` : Dados processados usados no projeto
- `/output/figures` : Gráficos e figuras gerados
- `/output/tables` : Tabelas geradas
- `/output/models` : Modelos gerados
- `/output/reports` : Relatórios finais gerados
- `/output/results` : Resultados finais e sumarizados
- `/docs/` : Documentação adicional e notas do projeto
- `/tests/` : Scripts de testes automatizados
- `/renv/` : Gerenciamento de dependências do Pacote RENV
- `cax_post_drought.Rproj` : Arquivo do projeto RStudio


## Instruções para executar

1. Abra o arquivo o arquivo `cax_post_drought.Rproj` usando o RStudio para garantir o diretório de trabalho correto.
2. Para configurar o ambiente de pacotes, rode renv::restore() após abrir o projeto.
3. Execute os scripts na pasta `/R` na ordem para preprocessamento, análise e geração de gráficos.


## Dependências

- `renv`: Gestão de ambientes virtuais e controle de versões de pacotes
- `here`: Gestão de caminhos de arquivos para reprodutibilidade
- `tidyverse`: anipulação e visualização de dados (inclui dplyr, ggplot2)
- `openxlsx`: Leitura/escrita de arquivos Excel
- `viridis`: Paletas de cores acessíveis para gráficos científicos
- `car`: Testes de pressupostos estatísticos (ANOVA, normalidade)
- `ggplot2`: Criação de gráficos para publicação
- `patchwork`: Combinação de múltiplos gráficos em painéis
- `rstatix`: Estatística no pipe do tidyverse
- `coin`: Testes não-paramétricos robustos
- `afex`: ANOVA com medidas repetidas
- `gridExtra` e `grid`: Layout e ajustes finos em figuras


## Descrição das Variáveis

- `plot`: Parcela monitorada 	
- `subplot`: Subparcela da parcela monitorada
- `id`: Identificação do individuos
- `day`: Dia da coleta de dado
- `month`: Mês da coleta de dados
- `year`: Ano da coleta de dados
- `time`: Hora da coleta de dados
- `leaf`: Número da folha que foi feito a mensuração
- `gs`: Condutância estomática foliar (mol m⁻² s⁻¹)
- `potential`: Potencial hidrico foliar (MPa)
- `gsmin_mean`: Condutância epidermica minima (mol m⁻² s⁻¹)
- `sla`: Área especifica foliar (cm²/g)
- `sd_20x`: Densidade estomática (estomatos/mm²)
- `cbh_set_24`: Diametro na altura do peito dos individuos em 2024 (cm)
- `cbh_set_25`: Diametro na altura do peito dos individuos em 2025 (cm0)
- `N`: Nitrogênio (dag/kg)
- `P`: Potásio (dag/kg)


## Descrição dos Scripts

01_data_cleansing.R
- Importanção dos dados brutos
- Padroniza nomes de colunas
- Remove dados faltantes nas colunas de interesse
- Salva versão limpa em data/cleaning/

02_exploratory_analysis.R
_ Gera graficos iniciais de analise
_ Gera estatisticas descritivas

03_analysis_models.R
- Executar testes de normalidade e homocedasticidade
- Executa ANOVA com medidas repetidas para comparação entre tratamentos e tempo
- Executa correlações entre variáveis

04_Publication_graphics.R
- Gera figuras em alta resolução
- Aplica tema consistente para publicações
- Exporta em PNG (300 dpi) e PDF



## Contato

Para dúvidas ou colaboração, entre em contato pelo e-mail pauloreisj0@gmail.com


