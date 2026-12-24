# 🏫 Indicadores Escolares: escolas públicas x privadas no RJ

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![tidyverse](https://img.shields.io/badge/tidyverse-dplyr%20%7C%20tidyr%20%7C%20readr-1A162D)
![Dados](https://img.shields.io/badge/dados-Censo%20Escolar%202024%20(Inep)-green)

Trabalho da disciplina **Prática Estatística I** (Bacharelado em Estatística, UFF). A partir dos **microdados do Censo Escolar 2024** do Inep, construímos indicadores que comparam **recursos pedagógicos e de saúde** entre escolas **públicas** e **privadas** em cada um dos **92 municípios do estado do Rio de Janeiro**.

## 🎯 Objetivo

O Censo Escolar é uma pesquisa anual e obrigatória para todas as escolas de educação básica do Brasil. Usamos esses dados para mostrar onde a oferta de recursos é desigual entre redes, apoiando o planejamento de políticas públicas para a educação básica.

As escolas **municipais**, **estaduais** e **federais** (`TP_DEPENDENCIA` = 3, 2 e 1) foram somadas na categoria **Pública**, e as escolas com `TP_DEPENDENCIA` = 4 formam a categoria **Privada**.

## 📊 Indicadores

Todos são proporções por município $j$, calculadas separadamente para escolas públicas (`_PUB`) e privadas (`_PRIV`):

| Grupo | Indicador | Descrição |
|---|---|---|
| Vínculo | `EPUB`, `EPRIV` | Proporção de escolas públicas e privadas no município |
| Recursos pedagógicos | `PEQ` | Quadra de esportes ou parque infantil |
| | `CAI` | Computadores com acesso à internet |
| | `BS` | Biblioteca ou sala de leitura |
| | `PEL` | Laboratório de ciências ou de informática |
| | `PMS` | Material pedagógico bilíngue para surdos |
| Saúde | `PAP` | Água potável |
| | `PFS` | Profissionais de saúde |
| | `PNP` | Nutricionista ou psicólogo(a) |

Por exemplo, a proporção de escolas públicas no município $j$ é:

$$
EPUB_j = \frac{\sum_{i=1}^{n_j} I(\text{Publica}_{ij} = 1)}{n_j}
$$

em que:

- $j$ é o município;
- $i = 1, 2, \dots, n_j$ indexa as escolas do município $j$;
- $n_j$ é o número total de escolas no município $j$;
- $I(\cdot)$ é a função indicadora, que vale 1 se a escola $i$ do município $j$ é pública e 0 caso contrário.

Os indicadores de recursos seguem a mesma ideia: o numerador conta as escolas de uma rede que têm o recurso, e o denominador é o total de escolas daquela rede no município. As fórmulas de todos estão no relatório.

## 📁 Arquivos

| Arquivo | Conteúdo |
|---|---|
| `Relatorio Indicadores.pdf` | Relatório com a definição, a fórmula e o objetivo de cada indicador |
| `indicadores_escolas_final.R` | Script que lê os microdados, recodifica as variáveis e calcula os indicadores |
| `base_final.xlsx` | Base final: uma linha por município, com o número de escolas de cada rede e os 18 indicadores |
| `dicionario_indicadoresEscolar_final (1).xlsx` | Dicionário das variáveis |

## 🚀 Como reproduzir

1. Baixe os **microdados da educação básica 2024** no [portal do Inep](https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/microdados/censo-escolar) e coloque o arquivo `microdados_ed_basica_2024.csv` na pasta do projeto (ele não está no repositório por ser muito grande).
2. Abra `Pratica-Estatistica.Rproj` no RStudio.
3. Instale os pacotes, se precisar:

   ```r
   install.packages(c("readr", "dplyr", "tidyr"))
   ```

4. Rode `indicadores_escolas_final.R`. O objeto `base_final` gerado no fim do script é a base com os indicadores.

## 🛠️ Tecnologias

R, RStudio, `readr`, `dplyr`, `tidyr`.

## 👥 Autores

- André Moreno Ribeiro Gomes
- Ederson Macedo de Carvalho Moraes
- Gabriel Luis Alves Gonçalves de Souza
- Lorena Neiva Torres
- Milena Branco Labre de Oliveira Rodrigues
- Olga Guimarães Grichtchouk
